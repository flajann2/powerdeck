{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}
-- | Pressing keys and typing text in whichever application has the focus.
--
-- Keys are written as streamdeck-ui writes them: @ctrl+shift+t@ are held
-- together, @ctrl+k,ctrl+c@ come one after the other, and @delay 2@ waits two
-- seconds.
module PowerDeck.Keystrokes
  ( -- * Reading them
    Part (..)
  , Modifier (..)
  , parseKeys
    -- * Writing them down as they are pressed
  , Recorder
  , idle
  , Touch (..)
  , record
  , keyName
    -- * Sending them
  , Typing (..)
  , send
    -- ** With which program
  , Tool (..)
  , commands
  ) where

import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.Char (isAscii, isAsciiLower, isAsciiUpper, isDigit, isPrint, isSpace, ord, toLower, toUpper)
import Data.List (find, intercalate)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.IO
import System.IO.Unsafe (unsafePerformIO)
import System.Process
import System.Timeout (timeout)
import Text.Printf (printf)
import Text.Read (readMaybe)

import PowerDeck.Command (forHost)
import PowerDeck.KDE

data Modifier = Ctrl | Alt | AltGr | Shift | Super
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | What one of the names between plusses means.
data Part
  = Hold Modifier
  | Tap String      -- ^ By its XKB name, such as @Return@
  | Pause Int       -- ^ Milliseconds
  deriving (Eq, Show)

-- | Groups to be pressed one after the other, each held together.
parseKeys :: Text -> Either String [[Part]]
parseKeys = fmap (filter (not . null)) . mapM (fmap finish . mapM part . names) . T.splitOn "," . T.filter (not . isSpace)
  where
    names = map T.unpack . filter (not . T.null) . T.splitOn "+"
    finish ps
      | Hold Shift `elem` ps = map shifted ps
      | otherwise = [if p == besideShift then Tap "less" else p | p <- ps]
    -- Between Shift and Z on European keyboards. It gives < and, with Shift, >.
    besideShift = Tap "102nd"
    -- What a real keyboard makes of a key with Shift held.
    shifted = \case
      p | p == besideShift -> Tap "greater"
      Tap [c] | isAsciiLower c -> Tap [toUpper c]
      Tap k | Just (_, high) <- find ((== k) . symbol . fst) shiftedOnUS -> Tap (symbol high)
      p -> p
    part name = case map toLower name of
      "102nd" -> Right besideShift
      low | Just m <- lookup low modifiers -> Right (Hold m)
          | Just k <- M.lookup low keyNames -> Right (Tap k)
          | ("delay", n) <- splitAt 5 low -> case n of
              "" -> Right (Pause 500)
              _ | Just s <- seconds n, s >= 0, s <= 3600 -> Right (Pause (round (s * 1000)))
              _ -> Left (n <> " is not a number of seconds")
      [c] | isPrint c -> Right (Tap (if isAsciiUpper c then [toLower c] else symbol c))
      -- Anything else that XKB knows, which writes most of them with a capital.
      c : _ | isAsciiUpper c || take 5 name == "dead_", all plainName name -> Right (Tap name)
      _ -> Left ("there is no key called " <> name)
    seconds n = readMaybe (if take 1 n == "." then '0' : n else n) :: Maybe Double
    plainName c = isAscii c && (isAsciiLower c || isAsciiUpper c || isDigit c || c == '_')

modifiers :: [(String, Modifier)]
modifiers =
  [ ("ctrl", Ctrl), ("alt", Alt), ("alt_gr", AltGr), ("shift", Shift), ("super", Super)
  , ("control", Ctrl), ("altgr", AltGr), ("meta", Super), ("win", Super)
  , ("leftctrl", Ctrl), ("rightctrl", Ctrl), ("leftalt", Alt), ("rightalt", AltGr)
  , ("leftshift", Shift), ("rightshift", Shift), ("leftmeta", Super), ("rightmeta", Super) ]

-- | The XKB name of the key that gives a character.
symbol :: Char -> String
symbol c
  | isAsciiLower c || isAsciiUpper c || isDigit c = [c]
  | Just n <- lookup c symbols = n
  | otherwise = printf "U%04X" (ord c)

symbols :: [(Char, String)]
symbols =
  [ (' ', "space"), ('!', "exclam"), ('"', "quotedbl"), ('#', "numbersign"), ('$', "dollar")
  , ('%', "percent"), ('&', "ampersand"), ('\'', "apostrophe"), ('(', "parenleft"), (')', "parenright")
  , ('*', "asterisk"), ('+', "plus"), (',', "comma"), ('-', "minus"), ('.', "period"), ('/', "slash")
  , (':', "colon"), (';', "semicolon"), ('<', "less"), ('=', "equal"), ('>', "greater"), ('?', "question")
  , ('@', "at"), ('[', "bracketleft"), ('\\', "backslash"), (']', "bracketright"), ('^', "asciicircum")
  , ('_', "underscore"), ('`', "grave"), ('{', "braceleft"), ('|', "bar"), ('}', "braceright"), ('~', "asciitilde") ]

-- | streamdeck-ui goes by the US keyboard, so its shift+1 means an
-- exclamation mark.
shiftedOnUS :: [(Char, Char)]
shiftedOnUS = zip "1234567890-=[]\\;',./`" "!@#$%^&*()_+{}|:\"<>?~"

-- | From streamdeck-ui's names to XKB's. Where several mean the same key, the
-- first is the one that recording writes.
named :: [(String, String)]
named =
  [ ("plus", "plus"), ("comma", "comma"), ("space", "space")
  , ("enter", "Return"), ("tab", "Tab"), ("esc", "Escape"), ("backspace", "BackSpace"), ("delete", "Delete"), ("insert", "Insert")
  , ("up", "Up"), ("down", "Down"), ("left", "Left"), ("right", "Right")
  , ("home", "Home"), ("end", "End"), ("pageup", "Prior"), ("pagedown", "Next")
  , ("capslock", "Caps_Lock"), ("numlock", "Num_Lock"), ("scrolllock", "Scroll_Lock")
  , ("sysrq", "Print"), ("pause", "Pause"), ("compose", "Menu")
  , ("mute", "XF86AudioMute"), ("volumedown", "XF86AudioLowerVolume"), ("volumeup", "XF86AudioRaiseVolume")
  , ("micmute", "XF86AudioMicMute"), ("playpause", "XF86AudioPlay"), ("previoussong", "XF86AudioPrev"), ("nextsong", "XF86AudioNext")
  , ("stopcd", "XF86AudioStop")
  , ("brightnessup", "XF86MonBrightnessUp"), ("brightnessdown", "XF86MonBrightnessDown")
  ] ++ [ ("f" <> show n, "F" <> show n) | n <- [1 .. 24 :: Int] ]
    ++ [ ("kp" <> show n, "KP_" <> show n) | n <- [0 .. 9 :: Int] ] ++
  [ ("kpenter", "KP_Enter"), ("kpdot", "KP_Decimal"), ("kpslash", "KP_Divide"), ("kpasterisk", "KP_Multiply")
  , ("kpminus", "KP_Subtract"), ("kpplus", "KP_Add")
  -- Keys that some keyboards have besides, by what Linux makes of them.
  , ("calc", "XF86Calculator"), ("mail", "XF86Mail"), ("www", "XF86WWW"), ("homepage", "XF86HomePage")
  , ("computer", "XF86MyComputer"), ("file", "XF86Explorer"), ("search", "XF86Search"), ("config", "XF86Tools")
  , ("media", "XF86AudioMedia"), ("camera", "XF86WebCam"), ("prog1", "XF86Launch1"), ("prog2", "XF86Launch2")
  , ("back", "XF86Back"), ("forward", "XF86Forward"), ("refresh", "XF86Reload"), ("bookmarks", "XF86Favorites"), ("stop", "Cancel")
  , ("copy", "XF86Copy"), ("cut", "XF86Cut"), ("paste", "XF86Paste"), ("undo", "Undo"), ("redo", "Redo"), ("find", "Find")
  , ("new", "XF86New"), ("open", "XF86Open"), ("save", "XF86Save"), ("close", "XF86Close"), ("help", "Help")
  , ("sleep", "XF86Sleep"), ("power", "XF86PowerOff"), ("screenlock", "XF86ScreenSaver"), ("ejectcd", "XF86Eject")
  , ("touchpad_toggle", "XF86TouchpadToggle")
  , ("kbdillumup", "XF86KbdBrightnessUp"), ("kbdillumdown", "XF86KbdBrightnessDown"), ("kbdillumtoggle", "XF86KbdLightOnOff")
  , ("record", "XF86AudioRecord"), ("rewind", "XF86AudioRewind"), ("fastforward", "XF86AudioForward"), ("pausecd", "XF86AudioPause")
  , ("zoomin", "XF86ZoomIn"), ("zoomout", "XF86ZoomOut"), ("zoomreset", "XF86ZoomReset"), ("kpequal", "KP_Equal")
  -- Other names for some of the same.
  , ("play", "XF86AudioPlay"), ("again", "Redo"), ("cancel", "Cancel"), ("coffee", "XF86ScreenSaver"), ("email", "XF86Mail")
  , ("return", "Return"), ("escape", "Escape"), ("del", "Delete"), ("page_up", "Prior"), ("page_down", "Next")
  , ("printscreen", "Print"), ("print", "Print"), ("menu", "Menu")
  , ("minus", "minus"), ("equal", "equal"), ("leftbrace", "bracketleft"), ("rightbrace", "bracketright")
  , ("semicolon", "semicolon"), ("apostrophe", "apostrophe"), ("grave", "grave"), ("backslash", "backslash")
  , ("dot", "period"), ("slash", "slash")
  , ("caps_lock", "Caps_Lock"), ("num_lock", "Num_Lock"), ("scroll_lock", "Scroll_Lock")
  , ("media_volume_mute", "XF86AudioMute"), ("media_volume_down", "XF86AudioLowerVolume"), ("media_volume_up", "XF86AudioRaiseVolume")
  , ("media_play_pause", "XF86AudioPlay"), ("media_previous_track", "XF86AudioPrev"), ("media_previous", "XF86AudioPrev")
  , ("media_next_track", "XF86AudioNext"), ("media_next", "XF86AudioNext"), ("media_stop", "XF86AudioStop")
  ] ++ [ ("numpad_" <> show n, "KP_" <> show n) | n <- [0 .. 9 :: Int] ] ++
  [ ("numpad_enter", "KP_Enter"), ("numpad_decimal", "KP_Decimal"), ("numpad_divide", "KP_Divide")
  , ("numpad_multiply", "KP_Multiply"), ("numpad_subtract", "KP_Subtract"), ("numpad_add", "KP_Add") ]

keyNames, ourNames :: M.Map String String
keyNames = M.fromList named
ourNames = M.fromListWith (\_ first' -> first') [(xkb, ours) | (ours, xkb) <- named]

-- Recording -------------------------------------------------------------------

-- | Which keys are down, and a modifier that has not been used for anything yet.
data Recorder = Recorder { down :: S.Set Int, alone :: Maybe Modifier }
  deriving (Eq, Show)

idle :: Recorder
idle = Recorder S.empty Nothing

-- | A key going down or coming up: which one it is, by number, its XKB name, the
-- character it gives, if any, and the modifiers held besides.
data Touch
  = Pressed Int String (Maybe Char) [Modifier]
  | Released Int
  deriving (Eq, Show)

-- | Says what to write down, if this completes anything. Keys that repeat while
-- held count once. A modifier counts by itself only if nothing else was pressed.
record :: Touch -> Recorder -> (Recorder, Maybe Text)
record touch r = case touch of
  Pressed code _ _ _ | S.member code (down r) -> (r, Nothing)
  Pressed code xkb char held
    | Just m <- modifierKey xkb -> (now { alone = if null held then Just m else Nothing }, Nothing)
    | otherwise -> (now { alone = Nothing }, Just (T.intercalate "+" (map modifierName (used held) ++ [keyName xkb char])))
    where
      now = r { down = S.insert code (down r) }
      -- The character already says what AltGr did.
      used = filter (\m -> m /= AltGr || not (maybe False isPrint char)) . (\hs -> [m | m <- [minBound ..], m `elem` hs])
  Released code -> (r { down = S.delete code (down r), alone = Nothing }, modifierName <$> alone r)
  where modifierName m = maybe T.empty (T.pack . fst) (find ((== m) . snd) modifiers)

modifierKey :: String -> Maybe Modifier
modifierKey k = lookup k
  [ ("Control_L", Ctrl), ("Control_R", Ctrl), ("Alt_L", Alt), ("Alt_R", Alt), ("Shift_L", Shift), ("Shift_R", Shift)
  , ("Super_L", Super), ("Super_R", Super), ("Meta_L", Alt), ("Meta_R", Alt), ("ISO_Level3_Shift", AltGr) ]

-- | What to call a key, given its XKB name and the character it gives.
keyName :: String -> Maybe Char -> Text
keyName xkb char = T.pack $ case M.lookup plainKey ourNames of
  Just ours -> ours
  Nothing | take 3 xkb /= "KP_", Just c <- char, isPrint c ->
              -- The names of these say more, and some mean something else here.
              if c `elem` (" +," :: String) then M.findWithDefault [c] (symbol c) ourNames else [toLower' c]
          | otherwise -> xkb
  where
    plainKey = case xkb of
      "ISO_Left_Tab" -> "Tab"        -- what Shift makes of it
      "Page_Up" -> "Prior"
      "Page_Down" -> "Next"
      _ -> xkb
    toLower' c = if isAsciiUpper c then toLower c else c

-- Sending ---------------------------------------------------------------------

data Typing = Keys Text | Words Text
  deriving (Eq, Show)

-- | Both are told names and characters rather than places on a keyboard, so what
-- arrives is what was asked for on any layout. Neither needs special rights.
-- KDE's Wayland session takes neither, but has its own way, in "PowerDeck.KDE".
data Tool = Wtype | Xdotool
  deriving (Eq, Show)

-- | There is one keyboard, so everything takes its turn. Holds the end of the queue.
queue :: MVar (MVar ())
queue = unsafePerformIO (newMVar () >>= newMVar)
{-# NOINLINE queue #-}

-- | Returns at once. What is asked for first is typed first.
send :: (String -> IO ()) -> Typing -> IO ()
send complain typing = do
  mine <- newEmptyMVar
  before <- swapMVar queue mine
  void $ forkIO $ (takeMVar before >> type' complain typing) `finally` putMVar mine ()

type' :: (String -> IO ()) -> Typing -> IO ()
type' complain typing = do
  wayland <- there "WAYLAND_DISPLAY"
  x11 <- there "DISPLAY"
  if wayland then withTypist $ \case
      Just kde -> either (pure . Just) (onKDE kde) (steps typing) >>= mapM_ complain
      Nothing  -> with Wtype
    else if x11 then with Xdotool
    else complain "there is no desktop to type on"
  where
    there v = maybe False (not . null) <$> lookupEnv v
    with tool = case commands tool typing of
      Left why -> complain why
      Right calls -> go tool calls
    go _ [] = pure ()
    go tool ((args, input) : rest) = run tool args input >>= maybe (go tool rest) complain

    run tool args input = do
      sandboxed <- doesFileExist "/.flatpak-info"
      let program = case tool of { Wtype -> "wtype"; Xdotool -> "xdotool" }
          ws = forHost sandboxed (program : args)
      try (timeout (patience * 1000000) (feed (head' ws) (drop 1 ws) input)) >>= \case
        Left e -> pure . Just $ if sandboxed || not (missing e) then show (e :: IOException) else
          "this needs " <> program <> ", which is not installed"
        Right Nothing -> pure (Just (program <> " did not finish"))
        Right (Just (code, said))
          | tool == Wtype, "virtual keyboard protocol" `T.isInfixOf` T.pack said -> do
              kde <- maybe False (T.isInfixOf "KDE" . T.pack) <$> lookupEnv "XDG_CURRENT_DESKTOP"
              pure . Just $ if kde
                then "KDE does not let this copy of PowerDeck type. Install PowerDeck, so that its launcher entry says it may, and start it from there"
                else "this desktop does not let programs type. Hyprland, Sway, KDE and X11 do"
          | code /= ExitSuccess || not (all isSpace said) ->
              pure (Just (program <> " says: " <> intercalate "; " (lines said)))
          | otherwise -> pure Nothing
    head' = concat . take 1
    missing e = "does not exist" `T.isInfixOf` T.pack (show e)
    patience = case typing of
      Keys k -> 20 + sum [ms | Right groups <- [parseKeys k], Pause ms <- concat groups] `div` 1000
      Words t -> 20 + T.length t `div` 20

-- | Text goes in by a pipe, so that no one can read it off the process list.
feed :: FilePath -> [String] -> Text -> IO (ExitCode, String)
feed program args input =
  withCreateProcess (proc program args) { std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe } $
    \stdin' stdout' stderr' process -> case (stdin', stdout', stderr') of
      (Just i, Just o, Just e) -> do
        mapM_ (`hSetEncoding` utf8) [i, o, e]
        void $ forkIO (void (try (hGetContents o >>= evaluate . length) :: IO (Either IOException Int)))
        -- It may well have given up by now, and says why.
        (_ :: Either IOException ()) <- try (hPutStr i (T.unpack input) >> hClose i)
        said <- hGetContents e
        _ <- evaluate (length said)
        (\code -> (code, said)) <$> waitForProcess process
      _ -> pure (ExitFailure 1, "")

-- | What is done with the keys, one thing after another. Held together, the
-- first down is the last up.
data Step = Down Part | Up Part | Letter Char | Wait Int
  deriving (Eq, Show)

steps :: Typing -> Either String [[Step]]
steps = \case
  Words t -> Right [concat [[Letter c, Wait 5] | c <- T.unpack t]]
  Keys k -> map group <$> parseKeys k
  where
    group ps = concatMap down' ps ++ [Wait 30] ++ [Up p | p <- reverse ps, not (isPause p)] ++ [Wait 20]
    down' p = case p of { Pause ms -> [Wait ms]; _ -> [Down p] }
    isPause = \case { Pause _ -> True; _ -> False }

onKDE :: Typist -> [[Step]] -> IO (Maybe String)
onKDE kde = go . concat
  where
    go [] = pure Nothing
    go (s : rest) = one s >>= \case
      Nothing -> go rest
      Just (Gone, _) -> pure (Just "KDE has stopped listening")
      Just (NotOnThisLayout, what) -> pure (Just ("your keyboard layout has no key for " <> what))
    one = \case
      Wait ms -> Nothing <$ threadDelay (ms * 1000)
      Letter c -> keyFor c >>= \k -> do
        failed <- keyDown kde k
        maybe (fmap (, [c]) <$> keyUp kde k) (pure . Just . (, [c])) failed
      Down p -> let n = nameOf p in keyNamed n >>= fmap (fmap (, n)) . press n
      Up p -> let n = nameOf p in keyNamed n >>= fmap (fmap (, n)) . keyUp kde
    press _ 0 = pure (Just NotOnThisLayout)
    press _ k = keyDown kde k
    nameOf = \case { Tap k -> k; Hold m -> modifierSym m; Pause _ -> "" }

modifierSym :: Modifier -> String
modifierSym = \case
  Ctrl -> "Control_L"; Alt -> "Alt_L"; AltGr -> "ISO_Level3_Shift"; Shift -> "Shift_L"; Super -> "Super_L"

-- | The arguments to call it with, and what to feed it.
commands :: Tool -> Typing -> Either String [([String], Text)]
commands tool = \case
  Words t | T.null t -> Right []
          | otherwise -> Right [ case tool of
              Wtype   -> (["-d", "5", "-"], t)
              Xdotool -> (["type", "--delay", "12", "--file", "-"], t) ]
  keys -> do
    groups <- steps keys
    -- A program takes only so many arguments, and a recording can be long.
    Right [ (concat gs, "") | gs <- chunks 200 (map (\g -> concatMap (argument (lone g)) g) groups) ]
  where
    -- By themselves, modifiers are keys like any other.
    lone g = null [() | Down (Tap _) <- g]
    argument alone' step = case tool of
      Xdotool -> case step of
        Down p -> ["keydown", name p]
        Up p   -> ["keyup", name p]
        Wait ms -> ["sleep", printf "%.3f" (fromIntegral ms / 1000 :: Double)]
        Letter _ -> []
      Wtype -> case step of
        Down (Hold m) | not alone' -> ["-M", wtypeName m]
        Up (Hold m)   | not alone' -> ["-m", wtypeName m]
        Down p -> ["-P", exactly (name p)]
        Up p   -> ["-p", exactly (name p)]
        Wait ms -> ["-s", show ms]
        Letter _ -> []
    name = \case { Tap k -> k; Hold m -> modifierSym m; Pause _ -> "" }
    -- wtype looks names up without regard to case, and then takes the small letter.
    exactly = \case
      [c] | isAsciiUpper c -> printf "U%04X" (ord c)
      k -> k
    wtypeName = \case { Ctrl -> "ctrl"; Alt -> "alt"; AltGr -> "altgr"; Shift -> "shift"; Super -> "logo" }
    chunks n xs = case splitAt n xs of
      ([], _) -> []
      (a, b)  -> a : chunks n b
