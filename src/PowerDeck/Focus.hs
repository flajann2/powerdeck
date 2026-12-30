{-# LANGUAGE OverloadedStrings #-}
-- | Which application has the focus.
--
-- Wayland has no common way to ask, so this speaks to the desktop: Hyprland by
-- its sockets, KDE by a protocol of its own, Sway by @swaymsg@, and X11 by
-- @xprop@.
module PowerDeck.Focus
  ( Desktop (..)
  , findDesktop
  , watchFocus
  , openApplications
    -- * What they say
  , hyprlandEvent
  , hyprlandClients
  , swayEvent
  , swayApps
  , x11Class
  ) where

import Control.Applicative ((<|>))
import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Data.Aeson
import Data.Aeson.Types (Parser, parseMaybe)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as B
import Data.Foldable (asum)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set qualified as S
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import Network.Socket
import System.Directory (doesFileExist, findExecutable)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO
import System.Process

import PowerDeck.Command (forHost)
import PowerDeck.KDE

data Desktop
  = Hyprland FilePath     -- ^ The folder with its sockets
  | Sway
  | KDE                   -- ^ In a Wayland session
  | X11
  deriving (Eq, Show)

-- | Nothing if it is one that does not say.
findDesktop :: IO (Maybe Desktop)
findDesktop = do
  sandboxed <- doesFileExist "/.flatpak-info"
  hypr <- set "HYPRLAND_INSTANCE_SIGNATURE"
  runtime <- fromMaybe "/tmp" <$> set "XDG_RUNTIME_DIR"
  let folders = [ root </> "hypr" </> h | Just h <- [hypr], root <- [runtime, "/tmp"] ]
  here <- filterM (fmap (either (\e -> const False (e :: IOException)) id) . try . exists . (</> ".socket2.sock")) folders
  sway <- set "SWAYSOCK"
  wayland <- set "WAYLAND_DISPLAY"
  x11 <- set "DISPLAY"
  kde <- if wayland == Nothing then pure False else kdeWatchable
  let has program = if sandboxed then pure True else (/= Nothing) <$> findExecutable program
  swaymsg <- has "swaymsg"
  xprop <- has "xprop"
  pure $ case (here, sway, wayland, x11) of
    (folder : _, _, _, _) -> Just (Hyprland folder)
    (_, Just _, _, _) | swaymsg -> Just Sway
    _ | kde -> Just KDE
    (_, _, Nothing, Just _) | xprop -> Just X11
    _ -> Nothing
  where
    set v = (>>= \s -> if null s then Nothing else Just s) <$> lookupEnv v
    exists path = bracket (connected path) close (const (pure True))

-- | Tells of the application that has the focus now, and of each that gets it
-- from then on, or an empty name when none has. Goes on until stopped, also if
-- the desktop goes away for a while.
watchFocus :: Desktop -> (Text -> IO ()) -> IO a
watchFocus desktop tell = do
  heard <- newTQueueIO
  let listening = forever $ do
        _ <- try (watch (atomically . writeTQueue heard)) :: IO (Either IOException ())
        threadDelay 3000000
      go said = do
        app <- atomically (readTQueue heard)
        -- On the way from one window to another there is often none for a moment.
        passing <- if T.null app then followed else pure False
        if passing || Just app == said then go said else tell app >> go (Just app)
      followed = do
        time <- registerDelay 400000
        atomically ((False <$ (readTVar time >>= check)) `orElse` (True <$ peekTQueue heard))
  withAsync listening $ \_ -> go Nothing
  where
    watch heard = case desktop of
      Hyprland folder -> bracket (connected (folder </> ".socket2.sock") >>= (`socketToHandle` ReadMode)) hClose $ \h -> do
        -- Asked after listening has begun, so that no change is missed.
        now <- askHyprland folder "j/activewindow"
        mapM_ heard (decodeStrict now >>= parseMaybe (withObject "window" (.: "class")))
        eachLine h (mapM_ heard . hyprlandEvent)
      Sway -> do
        let look = answer "swaymsg" ["-t", "get_tree", "-r"] >>= \tree ->
              heard (fromMaybe "" (decodeStrict tree >>= swayFocused))
        look
        -- It says which window gets the focus, but not that there is none left.
        following "swaymsg" ["-r", "-m", "-t", "subscribe", "[\"window\", \"workspace\"]"] $ \line ->
          maybe (when (swayMayLeaveNone line) look) heard (swayEvent line)
      KDE -> watchKDE heard
      X11 -> following "xprop" ["-root", "-spy", "_NET_ACTIVE_WINDOW"] $ \line ->
        forM_ (listToMaybe [w | w <- B.words line, "0x" `B.isPrefixOf` w]) $ \w -> if w == "0x0" then heard "" else do
          said <- try (answer "xprop" ["-id", B.unpack (B.filter (/= ',') w), "WM_CLASS"])
          mapM_ heard (either (\e -> const Nothing (e :: IOException)) x11Class said)

    following program args act = withProgram program args (`eachLine` act)
    eachLine h act = hIsEOF h >>= \done -> unless done (B.hGetLine h >>= act >> eachLine h act)

-- | The applications that have windows now, on any workspace or virtual desktop,
-- shown or not.
openApplications :: Desktop -> IO [Text]
openApplications desktop = fmap (either (\e -> const [] (e :: IOException)) (S.toList . S.delete "" . S.fromList)) . try $
  case desktop of
    Hyprland folder -> hyprlandClients <$> askHyprland folder "j/clients"
    Sway -> maybe [] swayApps . decodeStrict <$> answer "swaymsg" ["-t", "get_tree", "-r"]
    KDE -> openInKDE
    X11 -> do
      list <- answer "xprop" ["-root", "_NET_CLIENT_LIST"]
      fmap concat . forM [w | w <- B.words (B.filter (/= ',') list), "0x" `B.isPrefixOf` w] $ \w ->
        foldMap (: []) . x11Class <$> answer "xprop" ["-id", B.unpack w, "WM_CLASS"]

-- | Hyprland waits until this is closed, so it is not kept open.
askHyprland :: FilePath -> ByteString -> IO ByteString
askHyprland folder what = bracket (connected (folder </> ".socket.sock") >>= (`socketToHandle` ReadWriteMode)) hClose $ \c ->
  B.hPut c what >> hFlush c >> B.hGetContents c

answer :: FilePath -> [String] -> IO ByteString
answer program args = withProgram program args B.hGetContents

withProgram :: FilePath -> [String] -> (Handle -> IO a) -> IO a
withProgram program args act = do
  sandboxed <- doesFileExist "/.flatpak-info"
  case forHost sandboxed (program : args) of
    p : as -> bracket (openFile "/dev/null" ReadWriteMode) hClose $ \nothing ->
      withCreateProcess (proc p as) { std_in = UseHandle nothing, std_out = CreatePipe, std_err = NoStream } $
        \_ out _ _ -> maybe (ioError (userError "no output")) act out
    [] -> ioError (userError "nothing to run")

connected :: FilePath -> IO Socket
connected path = bracketOnError (socket AF_UNIX Stream defaultProtocol) close $ \s ->
  s <$ connect s (SockAddrUnix path)

text :: ByteString -> Text
text = decodeUtf8With lenientDecode

-- | @activewindow>>class,title@. Both are empty when nothing has the focus.
hyprlandEvent :: ByteString -> Maybe Text
hyprlandEvent line = text . B.takeWhile (/= ',') <$> B.stripPrefix "activewindow>>" line

-- | The answer to @j/clients@: every window there is.
hyprlandClients :: ByteString -> [Text]
hyprlandClients said = [app | Just windows <- [decodeStrict said], Just app <- map (parseMaybe (withObject "window" (.: "class"))) (windows :: [Value])]

swayEvent :: ByteString -> Maybe Text
swayEvent line = decodeStrict line >>= parseMaybe (withObject "event" $ \o -> do
  change <- o .: "change"
  guard (change == ("focus" :: Text))
  o .: "container") >>= swayApp

-- | A window closed, or another workspace came up, which may be an empty one.
swayMayLeaveNone :: ByteString -> Bool
swayMayLeaveNone line = fromMaybe False $ decodeStrict line >>= parseMaybe (withObject "event" $ \o -> do
  change <- o .: "change"
  workspace <- o .:? "current" :: Parser (Maybe Value)
  pure (change == ("close" :: Text) || change == "focus" && workspace /= Nothing))

-- | Wayland's name for it, or X11's if it is an X11 application.
swayApp :: Value -> Maybe Text
swayApp v = parseMaybe (withObject "window" (.: "app_id")) v
  <|> parseMaybe (withObject "window" $ \o -> o .: "window_properties" >>= (.: "class")) v

-- | Every application in the tree.
swayApps :: Value -> [Text]
swayApps v = maybe id (:) (swayApp v) (concatMap swayApps (inside v))

-- | Looks through the tree of everything on screen.
swayFocused :: Value -> Maybe Text
swayFocused v = (guard (parseMaybe (withObject "window" (.: "focused")) v == Just True) >> swayApp v)
  <|> asum (map swayFocused (inside v))

inside :: Value -> [Value]
inside v = under "nodes" <> under "floating_nodes"
  where under k = fromMaybe [] (parseMaybe (withObject "window" (.: k)) v)

-- | @WM_CLASS(STRING) = "instance", "Class"@
x11Class :: ByteString -> Maybe Text
x11Class said = case drop 1 (B.split '"' said) of
  [] -> Nothing
  parts -> listToMaybe (reverse [text c | (c, n) <- zip parts [0 :: Int ..], even n, not (B.null c), c /= "\n"])
