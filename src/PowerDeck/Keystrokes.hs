{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}
-- | Pressing keys and typing text in whichever application has the focus.
--
-- Keys are written as streamdeck-ui writes them: @ctrl+shift+t@ are held
-- together, @ctrl+k,ctrl+c@ come one after the other, and @delay 2@ waits two
-- seconds. @key_q@ is the key where a US keyboard has its Q, whatever is on it.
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
  , Writing (..)
  , keyName
    -- * Sending them
  , Typing (..)
  , send
  , hold
  , settled
  , getReady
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
import Data.Maybe (fromMaybe)
import Data.Set qualified as S
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word32)
import GHC.Clock (getMonotonicTime)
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
  | Exactly Int     -- ^ The key at one place on the keyboard, by the number Linux has for it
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
      'k' : 'e' : 'y' : '_' : place
          | Just n <- M.lookup place placed -> Right (Exactly n)
          | ("code", n) <- splitAt 4 place, not (null n), all isDigit n, length n <= 3, let c = read n, c > 0, c <= 247 -> Right (Exactly c)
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

-- | The keys of a keyboard by their places, with Linux's numbers and names for them.
places :: [(Int, String)]
places = concat
  [ run' 1 "esc 1 2 3 4 5 6 7 8 9 0 minus equal backspace tab q w e r t y u i o p leftbrace rightbrace enter leftctrl"
  , run' 30 "a s d f g h j k l semicolon apostrophe grave leftshift backslash z x c v b n m comma dot slash rightshift"
  , run' 55 "kpasterisk leftalt space capslock f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 numlock scrolllock"
  , run' 71 "kp7 kp8 kp9 kpminus kp4 kp5 kp6 kpplus kp1 kp2 kp3 kp0 kpdot"
  , run' 86 "102nd f11 f12", run' 96 "kpenter rightctrl kpslash sysrq rightalt"
  , run' 102 "home up pageup left right end down pagedown insert delete mute volumedown volumeup"
  , run' 119 "pause", run' 125 "leftmeta rightmeta compose" ]
  where run' n = zip [n ..] . words

placed :: M.Map String Int
placed = M.fromList [(name, n) | (n, name) <- places]

placeName :: Int -> Text
placeName n = T.pack ("key_" <> fromMaybe ("code" <> show n) (lookup n places))

-- Recording -------------------------------------------------------------------

-- | Which keys are down, and a modifier that has not been used for anything yet.
data Recorder = Recorder { down :: S.Set Int, alone :: Maybe (Int, Modifier) }
  deriving (Eq, Show)

idle :: Recorder
idle = Recorder S.empty Nothing

-- | A key going down or coming up: which one it is, by number, its XKB name, the
-- character it gives, if any, and the modifiers held besides.
data Touch
  = Pressed Int String (Maybe Char) [Modifier]
  | Released Int
  deriving (Eq, Show)

-- | What to write down of a key: what is on it, or which one it is.
data Writing = ByName | ByPlace
  deriving (Eq, Show)

-- | Says what to write down, if this completes anything. Keys that repeat while
-- held count once. A modifier counts by itself only if nothing else was pressed.
record :: Writing -> Touch -> Recorder -> (Recorder, Maybe Text)
record writing touch r = case touch of
  Pressed code _ _ _ | S.member code (down r) -> (r, Nothing)
  Pressed code xkb char held
    | Just m <- modifierKey xkb -> (now { alone = if null held then Just (code, m) else Nothing }, Nothing)
    | otherwise -> (now { alone = Nothing }, Just (T.intercalate "+" (map modifierName (used held) ++ [nameOf' code (keyName xkb char)])))
    where
      now = r { down = S.insert code (down r) }
      -- The character already says what AltGr did.
      used = filter (\m -> m /= AltGr || writing == ByPlace || not (maybe False isPrint char)) . (\hs -> [m | m <- [minBound ..], m `elem` hs])
  Released code -> (r { down = S.delete code (down r), alone = Nothing }, (\(c, m) -> nameOf' c (modifierName m)) <$> alone r)
  where
    -- X counts eight higher.
    nameOf' code name = if writing == ByPlace && code > 8 then placeName (code - 8) else name
    modifierName m = maybe T.empty (T.pack . fst) (find ((== m) . snd) modifiers)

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
-- Wtype numbers its keys as they come, and the first gets the number of Escape,
-- which is what a game sees. So in Wayland sessions we press the keys ourselves,
-- with "PowerDeck.KDE", and it is only for what no key of the layout gives.
data Tool = Wtype | Xdotool
  deriving (Eq, Show)

-- | There is one keyboard, so everything takes its turn. Holds the end of the queue.
queue :: MVar (MVar ())
queue = unsafePerformIO (newMVar () >>= newMVar)
{-# NOINLINE queue #-}

-- | Returns at once. What is asked for first is typed first.
send :: (String -> IO ()) -> Typing -> IO ()
send complain = inTurn . type' complain

inTurn :: IO () -> IO ()
inTurn act = do
  mine <- newEmptyMVar
  before <- swapMVar queue mine
  void $ forkIO $ (takeMVar before >> act) `finally` putMVar mine ()

-- | Presses keys, as 'send' does, but they stay down until what this returns is
-- run, for the application to repeat them or whatever it does. That goes for
-- keys that are pressed together. Several one after the other are sent at once.
hold :: (String -> IO ()) -> Text -> IO (IO ())
hold complain keys = case parseKeys keys of
  Right [g] | null [() | Pause _ <- g] -> do
    letGo <- newEmptyMVar
    inTurn $ (pressDown complain keys g >>= putMVar letGo)
      `catch` \e -> putMVar letGo (pure ()) >> complain (show (e :: SomeException))
    pure (inTurn (join (takeMVar letGo)))
  _ -> pure () <$ send complain (Keys keys)

-- | Waits until everything so far has been typed, but not for ever.
settled :: IO ()
settled = do
  done <- newEmptyMVar
  inTurn (putMVar done ())
  void (timeout 1000000 (takeMVar done))

-- | Returns what lets them go again.
pressDown :: (String -> IO ()) -> Text -> [Part] -> IO (IO ())
pressDown complain keys g = do
  session <- sessionHere
  case session of
    Just Wayland -> withTypist $ \case
      Just typist -> ableTo typist [downs] >>= \case
        True -> onWayland typist [downs] >>= \case
          Just why -> pure () <$ complain why
          Nothing -> later $ withTypist (maybe (pure ()) (\t -> onWayland t [ups] >>= mapM_ complain))
        False -> asBefore
      Nothing -> asBefore
    Just X11 -> do
      runTool complain 20 Xdotool [(concatMap (argument Xdotool False) downs, "")]
      later $ runTool complain 20 Xdotool [(concatMap (argument Xdotool False) ups, "")]
    _ -> asBefore
  where
    downs = map Down g
    ups = map Up (reverse g)
    -- Wtype lets go of everything when it ends.
    asBefore = pure () <$ type' complain (Keys keys)
    -- An application has to have the time to notice.
    later act = getMonotonicTime >>= \began -> pure $ do
      now <- getMonotonicTime
      threadDelay (max 0 (ceiling ((began + 0.03 - now) * 1000000)))
      act

-- | Makes what takes a while before the first key, so that this one is as quick
-- as the rest.
getReady :: IO ()
getReady = lookupEnv "WAYLAND_DISPLAY" >>= \d -> unless (maybe True null d) $
  void $ forkIO $ withTypist (const (pure ()))

data Session = Wayland | X11

sessionHere :: IO (Maybe Session)
sessionHere = do
  wayland <- there "WAYLAND_DISPLAY"
  x11 <- there "DISPLAY"
  pure (if wayland then Just Wayland else if x11 then Just X11 else Nothing)
  where there v = maybe False (not . null) <$> lookupEnv v

type' :: (String -> IO ()) -> Typing -> IO ()
type' complain typing = sessionHere >>= \case
  Just Wayland -> withTypist $ \case
    Just typist -> case steps typing of
      Left why -> complain why
      Right groups -> ableTo typist groups >>= \able ->
        if able then onWayland typist groups >>= mapM_ complain else with Wtype
    Nothing -> with Wtype
  Just X11 -> with Xdotool
  Nothing -> complain "there is no desktop to type on"
  where
    with tool = either complain (runTool complain patience tool) (commands tool typing)
    patience = case typing of
      Keys k -> 20 + sum [ms | Right groups <- [parseKeys k], Pause ms <- concat groups] `div` 1000
      Words t -> 20 + T.length t `div` 20

-- | Whether there is a key for all of it.
ableTo :: Typist -> [[Step]] -> IO Bool
ableTo typist groups = and <$> mapM (canType typist <=< symbolOf) [s | s <- concat groups, isDown s, not (isPlace s)]

-- | Calls it once for each of these, for so many seconds at most.
runTool :: (String -> IO ()) -> Int -> Tool -> [([String], Text)] -> IO ()
runTool complain patience tool = go
  where
    go [] = pure ()
    go ((args, input) : rest) = run args input >>= maybe (go rest) complain
    program = case tool of { Wtype -> "wtype"; Xdotool -> "xdotool" }
    run args input = do
      sandboxed <- doesFileExist "/.flatpak-info"
      let ws = forHost sandboxed (program : args)
      try (timeout (patience * 1000000) (feed (concat (take 1 ws)) (drop 1 ws) input)) >>= \case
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
    missing e = "does not exist" `T.isInfixOf` T.pack (show e)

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

isDown :: Step -> Bool
isDown = \case { Down _ -> True; Letter _ -> True; _ -> False }

isPlace :: Step -> Bool
isPlace = \case { Down (Exactly _) -> True; _ -> False }

symbolOf :: Step -> IO Word32
symbolOf = \case
  Letter c -> keyFor c
  Down p -> keyNamed (nameOf p)
  Up p -> keyNamed (nameOf p)
  Wait _ -> pure 0

nameOf :: Part -> String
nameOf = \case { Tap k -> k; Hold m -> modifierSym m; Exactly n -> T.unpack (placeName n); Pause _ -> "" }

onWayland :: Typist -> [[Step]] -> IO (Maybe String)
onWayland typist = go . concat
  where
    go [] = pure Nothing
    go (s : rest) = one s >>= \case
      Nothing -> go rest
      Just (Gone, _) -> pure (Just "the desktop has stopped listening")
      Just (NotOnThisLayout, what) -> pure (Just ("your keyboard layout has no key for " <> what))
    one = \case
      Wait ms -> Nothing <$ threadDelay (ms * 1000)
      Letter c -> keyFor c >>= \k -> do
        failed <- keyDown typist k
        maybe (fmap (, [c]) <$> keyUp typist k) (pure . Just . (, [c])) failed
      Down (Exactly c) -> fmap (, "") <$> codeDown typist (fromIntegral c)
      Up (Exactly c) -> fmap (, "") <$> codeUp typist (fromIntegral c)
      Down p -> let n = nameOf p in keyNamed n >>= fmap (fmap (, n)) . press n
      Up p -> let n = nameOf p in keyNamed n >>= fmap (fmap (, n)) . keyUp typist
    press _ 0 = pure (Just NotOnThisLayout)
    press _ k = keyDown typist k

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
    when (tool == Wtype && any isPlace (concat groups)) $
      Left "this desktop does not let PowerDeck press exact keys. Record them again without that"
    -- A program takes only so many arguments, and a recording can be long.
    Right [ (concat gs, "") | gs <- chunks 200 (map (\g -> concatMap (argument tool (lone g)) g) groups) ]
  where
    -- By themselves, modifiers are keys like any other.
    lone g = null [() | Down p <- g, isKey p]
    isKey = \case { Tap _ -> True; Exactly _ -> True; _ -> False }
    chunks n xs = case splitAt n xs of
      ([], _) -> []
      (a, b)  -> a : chunks n b

-- | What to call it with for one step. Modifiers by themselves are keys to wtype,
-- which has another way to hold them with others.
argument :: Tool -> Bool -> Step -> [String]
argument tool alone' step = case tool of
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
  where
    name = \case
      Tap k -> k
      Hold m -> modifierSym m
      -- A single digit would be the character.
      Exactly n -> printf "%03d" (n + 8)
      Pause _ -> ""
    -- wtype looks names up without regard to case, and then takes the small letter.
    exactly = \case
      [c] | isAsciiUpper c -> printf "U%04X" (ord c)
      k -> k
    wtypeName = \case { Ctrl -> "ctrl"; Alt -> "alt"; AltGr -> "altgr"; Shift -> "shift"; Super -> "logo" }
