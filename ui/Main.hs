{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
-- | The PowerDeck window.
--
-- Everything it shows comes from the same 'View' the deck follows. The window
-- looks at it thirty times a second and redraws what changed, and what is
-- clicked or typed changes the view in turn. So a page turned on the deck turns
-- here, an edit here appears on the deck, and no thread but the main one ever
-- touches GTK.
module Main (main) where

import Codec.Picture (Image, PixelRGB8 (..))
import Control.Concurrent (forkIO, newMVar, putMVar, threadDelay, tryTakeMVar)
import Control.Concurrent.Async
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Data.ByteString.Lazy (toStrict)
import Data.Foldable (toList)
import Data.IORef
import Data.Char (isPrint)
import Data.List (elemIndex, find, partition, sortOn)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Set qualified as S
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import Foreign (nullPtr)
import GHC.Clock (getMonotonicTime)
import GHC.IO.Encoding (setFileSystemEncoding, setForeignEncoding)
import System.Directory (XdgDirectory (XdgData, XdgState), createDirectoryIfMissing, doesFileExist, getXdgDirectory, removePathForcibly)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (dropExtension, takeDirectory, takeFileName, (<.>))
import System.IO
import System.Posix.Signals (Handler (Catch), installHandler, sigHUP, sigINT, sigTERM)

import Gtk
import Icon
import PowerDeck.Autostart
import PowerDeck.Bundle
import PowerDeck.Daemon
import PowerDeck.Focus
import PowerDeck.Gallery
import PowerDeck.Image
import PowerDeck.Image.Cache qualified as Cache
import PowerDeck.Image.Cairo
import PowerDeck.Keystrokes
import PowerDeck.Layout
import PowerDeck.Mirror
import PowerDeck.Model
import PowerDeck.Plugins
import PowerDeck.Settings
import PowerDeck.Station
import PowerDeck.Steam (gamesNamed)

main :: IO ()
main = do
  setForeignEncoding utf8 >> setFileSystemEncoding utf8
  hSetEncoding stderr utf8
  getArgs >>= \case
    []               -> start True
    ["--background"] -> start False
    _ -> hPutStrLn stderr "powerdeck-ui [--background]\n\n  --background   start without the window, only the icon in the status bar" >> exitWith (ExitFailure 2)

-- | Nothing may touch decks or settings before we know we are the only one.
start :: Bool -> IO ()
start showIt = do
  works  <- newIORef (error "not started")
  window <- newIORef Nothing
  -- Being started counts as being activated, which is not to open the window
  -- of one meant for the background.
  quiet  <- newIORef (not showIt)
  let appear app = do
        w <- readIORef works
        readIORef window >>= \case
          Just shown' -> shown'
          Nothing     -> build w app >>= writeIORef window . Just
      activate app = readIORef quiet >>= \q -> writeIORef quiet False >> unless q (appear app)
      startup app = do
        w <- prepare
        writeIORef works w
        bus <- desktopBus app
        look' <- newIORef Nothing
        let refresh = do
              done <- readTVarIO (leaving w)
              lit <- not . M.null <$> readTVarIO (attached (station w))
              before <- readIORef look'
              when (before /= Just lit) $ do
                icons <- mapM (trayIcon lit) [22, 24, 32, 48, 64]
                trayLook (if lit then "Your Stream Deck is connected" else "No Stream Deck connected") [i | Right i <- icons]
                writeIORef look' (Just lit)
              trayDim =<< atomically (resting (station w))
              if done then False <$ quit app else pure True
        _ <- refresh
        when (bus /= nullPtr) $ startTray bus $ \case
          1 -> appear app
          4 -> atomically (dimOrWake (station w))
          _ -> quit app
        every 500 refresh
  code <- runApplication "de.atomlogik.PowerDeck" showIt startup activate $ \run -> do
    w <- readIORef works
    withAsync (attend (tell w) (station w)) $ \_ -> withAsync (keep w) $ \_ -> withAsync (attention w) $ \_ ->
      -- Later, not to get in the way of starting.
      withAsync (threadDelay 60000000 >> Cache.tidy) $ \_ ->
      withPlugins (complain (news w) . T.pack) (station w) run
        `finally` finish w
  when (code /= 0) $ exitWith (ExitFailure code)

-- | What the window and the background share.
data Works = Works
  { station :: Station
  , news    :: TVar (Maybe Text)
  , leaving :: TVar Bool
  , desktop :: Maybe Desktop         -- ^ One that says what has the focus
  , used    :: TVar (S.Set Text)     -- ^ Applications to choose from: those seen so far
  , proper  :: TVar (M.Map Text Text) -- ^ What some of them are really called
  , tell    :: Notice -> IO ()
  , keep    :: IO ()          -- ^ Saves changes, for as long as it runs
  , finish  :: IO ()          -- ^ Saves what was changed in the last moment
  }

-- | Brings each application's page forward along with it.
attention :: Works -> IO ()
attention w = forM_ (desktop w) $ \d -> watchFocus d $ \app ->
  -- Coming here is to change the page that is on show, so it stays.
  unless (app `elem` ourselves) $ do
   learn w [app]
   atomically $ do
    called <- M.lookup app <$> readTVar (proper w)
    unless (T.null app) $ modifyTVar' (used w) (S.insert app)
    follow (station w) (app : maybe [] pure called)

-- | Finds out what games are called that only go by a number.
learn :: Works -> [Text] -> IO ()
learn w apps = do
  known <- readTVarIO (proper w)
  found <- gamesNamed (filter (`M.notMember` known) apps)
  unless (M.null found) $ atomically $ do
    modifyTVar' (proper w) (M.union found)
    readTVar (views (station w)) >>= mapM_ (\v -> modifyTVar' v (nameAfter found))

-- | Takes in the applications that have windows anywhere, for choosing from.
survey :: Works -> IO ()
survey w = forM_ (desktop w) $ \d -> do
  apps <- openApplications d
  -- Also those that have a page, but do not run now.
  owning <- atomically (readTVar (views (station w)) >>= fmap (concatMap (M.elems . pageApps . layout)) . mapM readTVar . M.elems)
  learn w (apps ++ owning)
  atomically $ modifyTVar' (used w) (\before ->
    let now = S.union before (S.fromList (filter (`notElem` ourselves) apps)) in if now == before then before else now)

-- | What desktops call this window.
ourselves :: [Text]
ourselves = ["de.atomlogik.PowerDeck", "powerdeck-ui", "Powerdeck-ui"]

prepare :: IO Works
prepare = do
  own <- ownSettings
  loaded <- load
  let (source, saved, problem) = case loaded of
        Right (from, s) -> (from, s, Nothing)
        Left why        -> (Nowhere, M.empty, Just why)
  fresh <- case source of { Own _ -> catchUp saved; _ -> pure Nothing }
  let settings = fromMaybe saved fresh
  decksNow <- newStation settings
  over <- newTVarIO False
  desktop' <- findDesktop
  apps <- newTVarIO S.empty
  names <- newTVarIO M.empty
  said <- newTVarIO $ case (problem, source) of
    (Just why, _) -> Just ("Your settings could not be read, so nothing will be saved. " <> T.pack why)
    (_, OldProgram f) -> Just (T.pack ("These pages come from " <> takeFileName f
      <> ". Changes are saved there too, so streamdeck-ui stays in step. The file as it is now will be kept as "
      <> takeFileName f <> ".before-powerdeck."))
    _ | isJust fresh -> Just "streamdeck-ui has changed these pages since PowerDeck last ran. Its changes are in."
    _ -> Nothing
  -- GTK owns the main thread, so signals only leave a note for it.
  forM_ [sigINT, sigTERM, sigHUP] $ \s ->
    installHandler s (Catch (atomically (writeTVar over True))) Nothing
  pure Works
    { station = decksNow, news = said, leaving = over, desktop = desktop', used = apps, proper = names
    , tell = \case
        NowShowing _ -> pure ()
        n -> complain said (T.pack (explain n))
    , keep = if isJust problem then forever (threadDelay maxBound)
             else inStep settings (complain said) >> keepSaved own decksNow saved (complain said)
    , finish = unless (isJust problem) $ do
        s <- atomically (settingsNow decksNow)
        kept <- loadFrom own
        when (s /= saved && kept /= Right s) $ save own s
        inStep s (complain said)
    }

complain :: TVar (Maybe Text) -> Text -> IO ()
complain news t = T.hPutStrLn stderr t >> atomically (writeTVar news (Just t))

-- | Puts the old program's settings in step with ours.
inStep :: Settings -> (Text -> IO ()) -> IO ()
inStep s say = try (reflect s) >>= \case
  Left e  -> say ("Could not update streamdeck-ui's settings: " <> T.pack (show (e :: IOException)))
  Right n -> forM_ n (say . T.pack)

-- | Saves shortly after each change, once things settle.
keepSaved :: FilePath -> Station -> Settings -> (Text -> IO ()) -> IO a
keepSaved path station = go
  where
    go saved say = do
      _ <- atomically $ settingsNow station >>= \s -> check (unturned s /= unturned saved)
      threadDelay 500000
      s <- atomically (settingsNow station)
      try (save path s) >>= \case
        Left e   -> say ("Could not save your settings: " <> T.pack (show (e :: IOException)))
        Right () -> pure ()
      inStep s say
      go s say
    -- Pages turn with every change of application. Where they were left is saved
    -- along with the next real change, or at the end.
    unturned = M.map (\l -> l { firstPage = 1, pages = M.mapWithKey (still' l) (pages l) })
    -- Nor is which state a client has its keys in, which may change all the time.
    still' l n p = if M.member n (pageClients l) then M.map (\b -> b { showing = 1 }) p else p

-- What is on show ---------------------------------------------------------------

-- | Everything the widgets depend on. When none of it changes, nor do they.
data Scene = Scene
  { decks    :: [(String, Text)]     -- ^ Serials and what to call them
  , deckNow  :: String
  , specNow  :: Spec
  , live     :: Bool
  , viewNow  :: View
  , keyNow   :: Key
  , newsNow  :: Maybe Text
  , undoNow  :: Maybe Text
  , copyNow  :: Maybe Button         -- ^ The key last copied
  , appsNow  :: [Text]               -- ^ Applications to choose from
  , properNow :: M.Map Text Text     -- ^ What some of them are really called
  } deriving Eq

-- | A look ready for the screen: each frame with the time it ends, and what
-- went wrong, if anything did.
data Reel = Reel { total :: Int, cels :: [(Int, Object)], wrong :: Maybe String }

data Cell = Cell { cellKey :: Key, cellButton, cellPicture :: Object, cellShows :: IORef Object }

-- | Keys are drawn at twice the deck's resolution, for sharp screens.
fineness, cellSize :: Int
fineness = 2
cellSize = 84

style :: String
style = unlines
  [ ".deck { background: #17181b; border-radius: 22px; padding: 22px; box-shadow: 0 1px 2px rgba(0,0,0,.35), inset 0 1px 0 rgba(255,255,255,.07); }"
  , ".key { padding: 0; min-width: 0; min-height: 0; border-radius: 12px; background: #000; border: none; box-shadow: none; outline: 2px solid transparent; outline-offset: 3px; transition: outline-color 120ms; }"
  , ".key:hover { outline-color: rgba(255,255,255,.22); }"
  , ".key.selected { outline-color: #f5a524; }"
  , ".key:focus-visible { outline-color: rgba(245,165,36,.65); }"
  , ".key.unused { background: #212327; }"
  , ".key:drop(active) { outline-color: #f5a524; box-shadow: none; }"
  , ".section { font-weight: 600; margin-top: 10px; }"
  , ".quiet { opacity: .68; font-size: .92em; }"
  , ".big { font-weight: 700; font-size: 1.12em; }"
  , ".notice { background: alpha(#f5a524, .16); padding: 8px 14px; }"
  , ".pages { background: transparent; }"
  , ".pages row { border-radius: 8px; padding: 7px 10px; margin: 1px 6px; }"
  , ".field { padding: 8px; border-radius: 6px; }"
  , ".page-name { font-weight: 600; }"
  , ".review { padding: 18px; }"
  ]

-- | Makes the window. The result shows it again once it has been closed.
build :: Works -> Object -> IO (IO ())
build works@Works { station, news, leaving, tell, desktop, used, proper } app = do
  css style
  window <- applicationWindow app
  windowTitle window "PowerDeck"
  windowSize window 1120 700

  surveyor <- newMVar ()
  picked   <- newIORef Nothing         -- the deck chosen by hand, if any
  selected <- newIORef (Key 0)
  filling  <- newIORef False
  history  <- newIORef []
  copied   <- newIORef Nothing
  lastEdit <- newIORef Nothing
  drawing  <- newIORef =<< screenGallery originalV2
  reels    <- newIORef M.empty
  before   <- newIORef Nothing

  let scene = do
        (known, here, why, said, seen, called) <- atomically $ (,,,,,) <$> readTVar (views station)
          <*> readTVar (attached station) <*> readTVar (trouble station) <*> readTVar news <*> readTVar used <*> readTVar proper
        wanted <- readIORef picked
        let first' = fromMaybe "" (listToMaybe (M.keys here ++ M.keys known))
            serial = case wanted of { Just d | M.member d known -> d; _ -> first' }
        view <- maybe (pure (open blank)) readTVarIO (M.lookup serial known)
        key <- readIORef selected
        held <- readIORef copied
        undo <- fmap (\(what, _, _) -> what) . listToMaybe <$> readIORef history
        let spec = fromMaybe (guessSpec (layout view)) (M.lookup serial here)
            title d = maybe "Deck" (T.pack . specName) (M.lookup d here) <> (if null d then "" else " · " <> T.pack d)
        pure Scene
          { decks = [(d, title d) | d <- M.keys known], deckNow = serial, specNow = spec
          , live = M.member serial here, viewNow = view
          , keyNow = if key `elem` allKeys spec then key else Key 0
          , newsNow = maybe said (Just . T.pack) why, undoNow = undo
          , copyNow = held, appsNow = S.toList seen, properNow = called }

      alter f = do
        s <- scene
        known <- readTVarIO (views station)
        forM_ (M.lookup (deckNow s) known) $ \v -> atomically (modifyTVar' v f)

      -- A change by the user, to be undone in one go with others like it.
      edit :: Text -> (Scene -> View -> View) -> IO ()
      edit what f = do
        busy <- readIORef filling
        unless busy $ do
          s <- scene
          now <- getMonotonicTime
          previous <- readIORef lastEdit
          let v = viewNow s
              same = case previous of { Just (w, at) -> w == what && now - at < 1.5; _ -> False }
          when (layout (f s v) /= layout v) $ do
            unless same $ modifyIORef' history (take 200 . ((what, layout v, page v) :))
            writeIORef lastEdit (Just (what, now))
            alter (f s)
      editKey what f = edit what (\s -> f (keyNow s))
      -- Whole keys, with every state. They keep, so they can go on another page or
      -- another deck, and more than once.
      copyKey = scene >>= \s -> forM_ (buttonAt (keyNow s) (viewNow s)) (writeIORef copied . Just)
      pasteKey = scene >>= \s -> forM_ (copyNow s) $ \b ->
        edit ("pasted on key " <> T.pack (show (let Key k = keyNow s in k + 1))) (\s' -> putButton (keyNow s') b)
      onFace what f = editKey what (\k -> editFace k f)
      onLabel what f = onFace what (\x -> x { look = (look x) { label = f <$> label (look x) } })
      setPicture p = onFace "picture" (\x -> x { look = (look x) { icon = p } })
      -- Moving about is not a change, so there is nothing to undo.
      unlessFilling act = readIORef filling >>= \busy -> unless busy act

  -- Header
  undoButton <- iconButton "edit-undo-symbolic"
  on undoButton "clicked" $ readIORef history >>= \case
    [] -> pure ()
    (_, l, p) : older -> do
      writeIORef history older >> writeIORef lastEdit Nothing
      alter (restore l p)
  deckChoice <- dropDown []
  on1 deckChoice "notify::selected" $ \_ -> unlessFilling $ do
    s <- scene
    n <- getChoice deckChoice
    forM_ (listToMaybe (drop n (decks s))) $ \(d, _) -> writeIORef picked (Just d) >> writeIORef history []
  status <- text "" >>= \l -> l <$ styled ["quiet"] l
  heading <- column 0 [text "PowerDeck" >>= \l -> l <$ (styled ["big"] l >> centred l), status <$ centred status]
  centred heading
  shine <- slider 0 100 1
  request 220 (-1) shine
  on shine "value-changed" $ unlessFilling $ getSlider shine >>= \n -> alter (\v -> v { level = n })
  dimMinutes <- spin 0 600 5
  on dimMinutes "value-changed" $ getSpin dimMinutes >>= \n -> edit "dimming" $ \_ v ->
    v { layout = (layout v) { dimAfter = if n == 0 then Nothing else Just (n * 60) } }
  dimSlider <- slider 0 100 5
  on dimSlider "value-changed" $ getSlider dimSlider >>= \n -> edit "dimming" $ \_ v ->
    v { layout = (layout v) { dimTo = n } }
  deckBox <- column 6
    [ heading' "Brightness", pure shine
    , heading' "Dim after this many minutes", pure dimMinutes, hint "0 keeps it bright."
    , heading' "Dim to this much of the brightness", pure dimSlider ]
  pop <- popover
  setPopoverChild pop deckBox
  deckButton <- menuButton
  with' "Deck" (c_menuLabel deckButton)
  setPopover deckButton pop
  header <- headerBar
  packStart header undoButton
  setTitleWidget header heading
  packEnd header deckButton
  packEnd header deckChoice
  setTitlebar window header

  -- Pages
  pageList <- listBox
  styled ["pages"] pageList
  on1 pageList "row-selected" $ \r -> unless (r == nullPtr) $ unlessFilling $ do
    s <- scene
    n <- rowIndex r
    forM_ (listToMaybe (drop n (M.keys (pages (layout (viewNow s)))))) $ \p ->
      alter (\v -> fromMaybe v (goTo p v))
  pageScroll <- scrolling pageList
  expandY pageScroll
  addPageButton <- textButton "Add Page"
  on addPageButton "clicked" $ edit "new page" (const addPage)
  removePageButton <- textButton "Remove Page"
  on removePageButton "clicked" $ edit "removed page" (\s -> removePage (page (viewNow s)))
  sidebar <- column 6 [pure pageScroll, pure addPageButton, pure removePageButton]
  request 190 (-1) sidebar
  styled ["field"] sidebar

  -- The deck
  pageName <- entry
  styled ["page-name"] pageName
  on pageName "changed" $ getText pageName >>= \t ->
    edit "page name" (\s -> renamePage (page (viewNow s)) t)
  belongs <- dropDown []
  tooltip belongs "When this application gets the focus, this page comes forward. It offers every application with a window open."
  on1 belongs "notify::selected" $ \_ -> unlessFilling $ do
    s <- scene
    n <- getChoice belongs
    forM_ (listToMaybe (drop n (owners s))) $ \(a, _) -> edit "application" $ \s' ->
      -- The page is called after it too. A name given later does not undo the choice.
      let n' = page (viewNow s') in maybe id (renamePage n' . properly s') a . givePage n' a
  belongsRow <- row 10 [text "Comes forward with", pure belongs]
  centred belongsRow
  visible belongsRow (isJust desktop)
  keys <- grid
  gridGaps keys 14
  styled ["deck"] keys
  centred keys
  cells <- newIORef []
  explained <- text "Click a key to change it. Drag one onto another to swap them, or drop a picture file on it. Ctrl+C copies a key and Ctrl+V pastes it, on any page."
  styled ["quiet"] explained
  wrapping 60 explained
  centre <- column 18 [pure pageName, pure belongsRow, pure keys, pure explained]
  centred centre
  expandX centre
  expandY centre

  -- The editor
  keyTitle <- text "" >>= \l -> l <$ styled ["big"] l
  faceChoice <- dropDown []
  on1 faceChoice "notify::selected" $ \_ -> unlessFilling $ do
    s <- scene
    n <- getChoice faceChoice
    forM_ (listToMaybe (drop n (faceNumbers s))) $ \f -> alter (chooseFace (keyNow s) f)
  expandX faceChoice
  moreFaces <- textButton "Add State"
  tooltip moreFaces "Give this key another look and action, to switch between when pressed"
  on moreFaces "clicked" $ editKey "new state" addFace
  fewerFaces <- textButton "Remove"
  on fewerFaces "clicked" $ editKey "removed state" removeFace
  faceRow <- row 6 [pure faceChoice, pure moreFaces, pure fewerFaces]

  pictureButton <- textButton "Choose Picture…"
  expandX pictureButton
  on pictureButton "clicked" $ do
    s <- scene
    let near = fromMaybe "" (icon (look (faceAt (keyNow s) (viewNow s))))
    pickIcon window near (setPicture . Just)
  noPicture <- iconButton "edit-clear-symbolic"
  tooltip noPicture "Remove the picture"
  on noPicture "clicked" $ setPicture Nothing
  pictureRow <- row 6 [pure pictureButton, pure noPicture]
  pictureWrong <- hint ""
  labelView <- textView
  c_acceptsTab labelView 0
  styled ["field"] labelView
  request (-1) 54 labelView
  labelBuffer <- textBuffer labelView
  on labelBuffer "changed" $ getBuffer labelBuffer >>= \t -> onFace "label" $ \x ->
    x { look = (look x) { label = if T.null (T.strip t) then Nothing else
          Just (fromMaybe newLabel (label (look x))) { labelText = t } } }
  font <- fontButton
  expandX font
  on1 font "notify::font-desc" $ \_ -> unlessFilling $ getFont font >>= \f -> onLabel "font" (\l -> l { labelFont = f })
  size <- spin 4 120 1
  on size "value-changed" $ getSpin size >>= \n -> onLabel "text size" (\l -> l { labelPixels = n })
  tooltip size "Text size, in pixels on the deck"
  ink <- colourButton
  tooltip ink "Text colour"
  on1 ink "notify::rgba" $ \_ -> unlessFilling $ getColour ink >>= \c -> onLabel "text colour" (\l -> l { labelColour = c })
  fontRow <- row 6 [pure font, pure size, pure ink]
  down <- dropDown ["Top", "Upper middle", "Middle", "Lower middle", "Bottom"]
  expandX down
  on1 down "notify::selected" $ \_ -> unlessFilling $ getChoice down >>= \n -> onLabel "position" (\l -> l { labelDown = toEnum n })
  across <- dropDown ["Left", "Centre", "Right"]
  expandX across
  on1 across "notify::selected" $ \_ -> unlessFilling $ getChoice across >>= \n -> onLabel "position" (\l -> l { labelAcross = toEnum n })
  placeRow <- row 6 [pure down, pure across]
  paper <- colourButton
  on1 paper "notify::rgba" $ \_ -> unlessFilling $ getColour paper >>= \c ->
    onFace "background" (\x -> x { look = (look x) { background = c } })
  paperRow <- row 6 [text "Background" >>= \l -> l <$ expandX l, pure paper]

  told <- hint ""
  command <- entry
  with' "Command, such as  fish -c \"translate\"" (c_placeholder command)
  on command "changed" $ getText command >>= \t -> onFace "command" $
    setAction (\case { Run _ -> True; _ -> False }) (if T.null (T.strip t) then Nothing else Just (Run t))
  strokes <- entry
  with' "Keys, such as  ctrl+shift+t" (c_placeholder strokes)
  tooltip strokes "Pressed in the application that has the focus. Plus holds keys together, a comma puts one after the other, and  delay 2  waits two seconds."
  expandX strokes
  let setKeys t = onFace "keys" (setAction (\case { PressKeys _ -> True; _ -> False })
        (if T.null (T.strip t) then Nothing else Just (PressKeys t)))
  on strokes "changed" $ getText strokes >>= setKeys
  recordButton <- textButton "Record"
  tooltip recordButton "Press the keys instead of writing them"
  recording <- newIORef Nothing        -- the keys down, and what is written so far
  -- Stays as it is left, for every key and the next start.
  exactFile <- getXdgDirectory XdgState "powerdeck/exact-keys"
  exactText <- text "Record exact keys, for games"
  expandX exactText
  exactSwitch <- switch
  tooltip exactSwitch "Records which key it is, not what is on it. For games that ask for a key by its place, on keyboards with several layouts. Stays on until you turn it off."
  setSwitch exactSwitch =<< doesFileExist exactFile
  on1 exactSwitch "notify::active" $ \_ -> getSwitch exactSwitch >>= \yes ->
    void (try (if yes then createDirectoryIfMissing True (takeDirectory exactFile) >> writeFile exactFile ""
               else removePathForcibly exactFile) :: IO (Either IOException ()))
  exactRow <- row 12 [pure exactText, pure exactSwitch]
  recordHint <- hint "Every key you press is written down, until you click Stop."
  visible recordHint False
  let recordFrom is = do
        writeIORef recording is
        keepShortcuts window (isJust is)
        setButtonText recordButton (if isJust is then "Stop" else "Record")
        setClass recordButton "destructive-action" (isJust is)
        visible recordHint (isJust is)
        sensitive strokes (not (isJust is))
      stopRecording = readIORef recording >>= \r -> when (isJust r) (recordFrom Nothing)
  on recordButton "clicked" $ readIORef recording >>= \case
    Nothing -> recordFrom (Just (idle, []))
    Just _  -> recordFrom Nothing
  onEveryKey window $ \e -> readIORef recording >>= \case
    Nothing -> pure False
    Just (r, sofar) -> do
      let held = [m | (m, True) <- [(Ctrl, withControl e), (Alt, withAlt e), (Shift, withShift e), (Super, withSuper e)]]
      writing <- (\yes -> if yes then ByPlace else ByName) <$> getSwitch exactSwitch
      let (r', new) = record writing (if goesDown e then Pressed (keyCode e) (keySymbol e) (keyCharacter e) held
                                      else Released (keyCode e)) r
          written = sofar ++ toList new
      writeIORef recording (Just (r', written))
      forM_ new $ \_ -> setKeys (T.intercalate "," written)
      pure True
  strokesRow <- row 6 [pure strokes, pure recordButton]
  typedView <- textView
  c_acceptsTab typedView 0
  styled ["field"] typedView
  request (-1) 54 typedView
  tooltip typedView "Typed as it is, line breaks included, in the application that has the focus"
  typedBuffer <- textBuffer typedView
  on typedBuffer "changed" $ getBuffer typedBuffer >>= \t -> onFace "text to type" $
    setAction (\case { TypeText _ -> True; _ -> False }) (if T.null t then Nothing else Just (TypeText t))
  leadsTo <- dropDown []
  expandX leadsTo
  on1 leadsTo "notify::selected" $ \_ -> unlessFilling $ do
    s <- scene
    n <- getChoice leadsTo
    onFace "page to go to" $ setAction (\case { GoTo _ -> True; _ -> False })
      (GoTo <$> join (listToMaybe (drop n (map fst (destinations s)))))
  leadsRow <- row 6 [text "Go to page", pure leadsTo]
  brighter <- spin (-100) 100 5
  on brighter "value-changed" $ getSpin brighter >>= \n -> onFace "brightness change" $
    setAction (\case { Brighten _ -> True; _ -> False }) (if n == 0 then Nothing else Just (Brighten n))
  brighterRow <- row 6 [text "Change brightness by" >>= \l -> l <$ expandX l, pure brighter]
  becomes <- dropDown []
  expandX becomes
  on1 becomes "notify::selected" $ \_ -> unlessFilling $ do
    s <- scene
    n <- getChoice becomes
    onFace "state to switch to" $ setAction (\case { ShowFace _ -> True; _ -> False })
      (ShowFace <$> join (listToMaybe (drop n (Nothing : map Just (faceNumbers s)))))
  becomesRow <- row 6 [text "Switch to", pure becomes]
  unable <- hint ""
  tryIt <- textButton "Try It"
  tooltip tryIt "Do what pressing this key does"
  on tryIt "clicked" $ do
    s <- scene
    known <- readTVarIO (views station)
    forM_ (M.lookup (deckNow s) known) $ \v -> do
      effects <- atomically $ do
        from <- whence (keyNow s) <$> readTVar v
        -- As on the deck, they hear it before anything else happens.
        unless (null (fromTells from)) $ forM_ [Down, Up] $ \way ->
          writeTChan (presses station) (Press way (deckNow s) from (keyNow s))
        stateTVar v ((\(a, b) -> (b, a)) . press (keyNow s))
      -- The focus is here now, so this is where the keys would go.
      let (typing', others) = partition (\case { Perform (PressKeys _) -> True; Perform (TypeText _) -> True; _ -> False }) effects
      mapM_ (carryOut tell) others
      unless (null typing') $ complain news
        "Keystrokes go to the application that has the focus, and now that is PowerDeck. To try them, press the key on the deck."
  clear <- textButton "Clear Key"
  on clear "clicked" $ editKey "cleared key" clearButton
  copyIt <- textButton "Copy Key"
  tooltip copyIt "Copy all of this key, to paste on another, on any page (Ctrl+C)"
  on copyIt "clicked" copyKey
  pasteIt <- textButton "Paste Key"
  on pasteIt "clicked" pasteKey
  copyRow <- row 6 [copyIt <$ expandX copyIt, pasteIt <$ expandX pasteIt]
  finalRow <- row 6 [tryIt <$ expandX tryIt, clear <$ expandX clear]

  fields <- column 8
    -- First, so that they stay put from one key to the next.
    [ pure keyTitle, pure copyRow, pure faceRow
    , heading' "Picture", pure pictureRow, pure pictureWrong, pure paperRow
    , heading' "Label", pure labelView, pure fontRow, pure placeRow
    , heading' "When pressed", pure told, pure command
    , heading' "Send keystrokes", pure strokesRow, pure recordHint, pure exactRow, pure unable
    , heading' "Type text", pure typedView
    , heading' "On the deck", pure leadsRow, pure brighterRow, pure becomesRow
    , pure finalRow ]
  styled ["field"] fields
  editor <- scrolling fields
  request 330 (-1) editor

  -- News
  newsText <- text ""
  wrapping 110 newsText
  expandX newsText
  dismiss <- iconButton "window-close-symbolic"
  tooltip dismiss "Dismiss"
  on dismiss "clicked" $ atomically (writeTVar news Nothing >> writeTVar (trouble station) Nothing)
  newsRow <- row 8 [pure newsText, pure dismiss]
  styled ["notice"] newsRow

  body <- row 0 [pure sidebar, pure centre, pure editor]
  expandY body
  everything <- column 0 [pure newsRow, pure body]
  setWindowChild window everything

  loginText <- text "Start when I log in"
  expandX loginText
  loginSwitch <- switch
  tooltip loginSwitch "Starts in the background, so your deck works straight away"
  -- What it was last found to be. Showing that is not the user changing it.
  atLogin <- newIORef False
  let showLogin = startsAtLogin >>= \yes -> writeIORef atLogin yes >> setSwitch loginSwitch yes
  on pop "map" showLogin
  on1 loginSwitch "notify::active" $ \_ -> do
    wanted <- getSwitch loginSwitch
    was <- readIORef atLogin
    when (wanted /= was) $ do
      writeIORef atLogin wanted
      setStartsAtLogin wanted >>= \case
        Right n  -> forM_ n (complain news . T.pack)
        Left why -> do
          complain news ("Could not change whether PowerDeck starts when you log in: " <> T.pack why)
          showLogin
  append deckBox =<< row 12 [pure loginText, pure loginSwitch]

  importButton <- textButton "Import…"
  tooltip importButton "Take over pages from a file, made here or by streamdeck-ui"
  let bringIn file bundle way = do
        aside <- (<.> "before-import.json") . dropExtension <$> ownSettings
        icons <- getXdgDirectory XdgData "powerdeck/icons"
        old <- atomically (settingsNow station)
        done <- try $ do
          unless (M.null old) $ save aside old
          unpackPictures icons (dropExtension (takeFileName file)) bundle
        case done of
          Left e -> complain news ("Nothing was imported: " <> T.pack (show (e :: IOException)))
          Right new -> do
            s <- scene
            (changed, kept) <- atomically $ case way of
              Add -> addIn (deckNow s) new station
              Replace -> (\ds -> (ds, [])) <$> takeIn (deckNow s) new station
            when (deckNow s `elem` changed) $ do
              modifyIORef' history (take 200 . (("import", layout (viewNow s), page (viewNow s)) :))
              writeIORef lastEdit Nothing
            let named = plainly (T.pack (takeFileName file))
            complain news $ if null changed then "Nothing was imported: the pages in " <> named <> " are all empty." else case way of
              Add -> "The pages in " <> named <> " are in, after yours."
                <> (if null kept then "" else " You already had a page for " <> T.intercalate ", " (map (plainly . properly s) kept)
                    <> ", so yours still comes forward.")
              Replace -> "The pages in " <> named <> " are in"
                <> (if M.null old then "." else ". Those you had are in " <> T.pack aside <> ".")
  on importButton "clicked" $ hidePopover pop >> pickSettings window Nothing (\file -> openPages file >>= \case
    Left why -> complain news ("Nothing was imported. " <> plainly (T.pack why))
    Right bundle
      | M.null (bundlePages bundle) -> complain news ("Nothing was imported: there are no pages in " <> plainly (T.pack (takeFileName file)) <> ".")
      | otherwise -> review window (T.pack (takeFileName file)) bundle (bringIn file bundle))
  exportButton <- textButton "Export…"
  tooltip exportButton "Save all pages of every deck in a file. Pictures are not in it, only where they are."
  on exportButton "clicked" $ hidePopover pop >> pickSettings window (Just "powerdeck-pages.json") (\file -> do
    now <- atomically (settingsNow station)
    try (replaceFile file (encodeSettings now)) >>= \case
      Left e -> complain news ("Could not export your pages: " <> T.pack (show (e :: IOException)))
      Right () -> complain news ("Your pages are saved in " <> T.pack file <> "."))
  bundleButton <- textButton "Export with Pictures…"
  tooltip bundleButton "Save all pages of every deck with their pictures in one .powerdeck file, for another computer or someone else"
  let exportTo file what now also =
        -- There may be a lot of pictures, so not while the window waits.
        void $ forkIO $ try (bundled now >>= \(zip', lost) -> lost <$ replaceFile file (toStrict zip')) >>= \case
          Left e -> complain news ("Could not export " <> what <> ": " <> T.pack (show (e :: IOException)))
          Right lost -> complain news (T.toUpper (T.take 1 what) <> T.drop 1 what <> " and the pictures are in " <> T.pack file
            <> ". So are the commands and texts: look those over before you give it to anyone." <> also
            <> (if null lost then "" else " These pictures could not be read, and are not in it: " <> T.intercalate ", " (map T.pack lost) <> "."))
  on bundleButton "clicked" $ hidePopover pop >> pickSettings window (Just "my-pages.powerdeck") (\file ->
    atomically (settingsNow station) >>= \now -> exportTo file "your pages" now "")
  pageButton <- textButton "Export This Page…"
  tooltip pageButton "Save only the page on show, with its pictures, in a .powerdeck file. For sharing the keys for one game or program."
  on pageButton "clicked" $ hidePopover pop >> scene >>= \s -> do
    let v = viewNow s
        title = pageTitle (layout v) (page v)
        (now, led) = onlyPage (page v) (layout v)
        name = T.dropWhile (== '.') (T.map (\c -> if isPrint c && c `notElem` ("/\\:" :: String) then c else '_') (T.strip title))
    if M.null (current v) then complain news ("There is nothing on " <> title <> " to export yet.") else
      pickSettings window (Just (T.unpack (if T.null name then "page" else name) <> ".powerdeck")) $ \file ->
        exportTo file ("the page " <> title) now $ case led of
          0 -> ""
          1 -> " One key led to another page. In the file it does not, as that page is not in there."
          n -> " " <> T.pack (show n) <> " keys led to other pages. In the file they do not, as those pages are not in there."
  append deckBox =<< row 6 [importButton <$ expandX importButton, exportButton <$ expandX exportButton]
  append deckBox bundleButton
  append deckBox pageButton

  quitButton <- textButton "Quit PowerDeck"
  on quitButton "clicked" $ quit app
  tooltip quitButton "Closing the window leaves the deck working. This stops it."
  append deckBox quitButton

  let picturesOf v = S.fromList (plain : everyLook v)

      -- Draws off the main thread; the textures are made here once it is done.
      reelFor l = M.lookup l <$> readIORef reels >>= \case
        Just r -> pure (Just r)
        Nothing -> readIORef drawing >>= (`art` l) >>= ready >>= \case
          Nothing -> pure Nothing
          Just (why, film) -> do
            let fs = toList (frames film)
            ts <- mapM (texture . frameShown) fs
            let r = Reel (sum (map frameMillis fs)) (zip (drop 1 (scanl (+) 0 (map frameMillis fs))) ts) why
            Just r <$ modifyIORef' reels (M.insert l r)

      celAt ms r = case cels r of
        [(_, t)] -> t
        cs -> maybe (snd (last cs)) snd (find ((> ms `mod` max 1 (total r)) . fst) cs)

      layKeys spec = do
        mapM_ (gridRemove keys . cellButton) =<< readIORef cells
        new <- forM (imageKeys' spec) $ \key@(Key k) -> do
          b <- button
          styled ["key"] b
          clipped b
          p <- picture cellSize
          setButtonChild b p
          shows' <- newIORef nullPtr
          on b "clicked" $ writeIORef selected key
          onKeys b "<Control>c" $ writeIORef selected key >> copyKey
          onKeys b "<Control>v" $ writeIORef selected key >> pasteKey
          draggable b k (M.member key . current . viewNow <$> scene) (readIORef shows')
          onDropNumber b $ \from -> unless (from == k) $ do
            edit "moved key" (const (swapButtons (Key from) key))
            writeIORef selected key
          onDropFile b $ \f -> writeIORef selected key >> setPicture (Just f)
          attach keys b (k `mod` columns spec) (k `div` columns spec)
          pure (Cell key b p shows')
        writeIORef cells new

      -- Shows a scene, touching only what differs from the last one.
      refresh old s = do
        let differs f = maybe True ((/= f s) . f) old
            v = viewNow s
            l = layout v
            face = faceAt (keyNow s) v
        when (differs specNow || differs deckNow) $ do
          startAfresh (specNow s)
          layKeys (specNow s)
        when (differs live || differs specNow) $ setLabel status $
          if live s then T.pack (specName (specNow s)) else "No deck connected"
        when (differs decks || differs deckNow) $ do
          visible deckChoice (length (decks s) > 1)
          setChoices deckChoice (map snd (decks s))
          setChoice deckChoice (fromMaybe 0 (elemIndex (deckNow s) (map fst (decks s))))
        when (differs undoNow) $ do
          sensitive undoButton (isJust (undoNow s))
          tooltip undoButton (maybe "Nothing to undo" ("Undo: " <>) (undoNow s))
        when (differs copyNow) $ do
          sensitive pasteIt (isJust (copyNow s))
          tooltip pasteIt $ case copyNow s of
            Nothing -> "Copy a key first"
            Just _  -> "Replace this key with the one copied (Ctrl+V)"
        when (differs newsNow) $ do
          visible newsRow (isJust (newsNow s))
          setLabel newsText (fromMaybe "" (newsNow s))
        when (differs (level . viewNow)) $ setSlider shine (level v)
        when (differs (\x -> let y = layout (viewNow x) in (dimAfter y, dimTo y))) $ do
          setSpin dimMinutes (maybe 0 (`div` 60) (dimAfter l))
          setSlider dimSlider (dimTo l)

        let titles x = let y = layout (viewNow x) in [(n, pageTitle y n) | n <- M.keys (pages y)]
        when (differs titles) $ do
          let clearRows = rowAt pageList 0 >>= \r -> unless (r == nullPtr) (listRemove pageList r >> clearRows)
          clearRows
          forM_ (titles s) $ \(_, t) -> text t >>= \x -> ellipsized x >> listAppend pageList x
          sensitive removePageButton (length (titles s) > 1)
        when (differs titles || differs (page . viewNow)) $ do
          selectRow pageList =<< rowAt pageList (fromMaybe 0 (elemIndex (page v) (M.keys (pages l))))
        -- Leave a field alone while its own typing is what changed.
        let named x = fromMaybe "" (M.lookup (page (viewNow x)) (pageNames (layout (viewNow x))))
        when (differs (page . viewNow) || differs named || differs deckNow) $ do
          with' ("Page " <> T.pack (show (page v))) (c_placeholder pageName)
          put getText setText pageName (named s)

        when (differs owners || differs (page . viewNow) || differs deckNow) $ do
          setChoices belongs (map snd (owners s))
          setChoice belongs (fromMaybe 0 (elemIndex (M.lookup (page v) (pageApps l)) (map fst (owners s))))
        when (differs keyNow || differs (page . viewNow) || differs deckNow) stopRecording

        when (differs keyNow || differs specNow || differs deckNow) $ readIORef cells >>= mapM_ (\c ->
          setClass (cellButton c) "selected" (cellKey c == keyNow s))
        when (differs keyNow || differs (page . viewNow) || differs titles) $
          setLabel keyTitle ("Key " <> T.pack (show (let Key k = keyNow s in k + 1)) <> " on " <> pageTitle l (page v))
        when (differs (current . viewNow) || differs (around . viewNow) || differs specNow || differs deckNow) $ do
          readIORef cells >>= mapM_ (\c -> do
            let f = faceAt (cellKey c) v
            setClass (cellButton c) "unused" (f == emptyFace)
            tooltip (cellButton c) (describe (cellKey c) f))
          let wanted = picturesOf v
          readIORef drawing >>= \g -> void (keepOnly g wanted)
          forgetReels (`S.member` wanted)

        when (differs faceNumbers || differs keyNow || differs faceShown) $ do
          let ns = faceNumbers s
          setChoices faceChoice ["State " <> T.pack (show n) | n <- ns]
          setChoice faceChoice (fromMaybe 0 (elemIndex (faceShown s) ns))
          visible faceChoice (length ns > 1)
          visible fewerFaces (length ns > 1)
        when (differs keyNow || differs (page . viewNow) || differs deckNow || differs titles
              || differs faceNumbers || differs (around . viewNow) || differs (\x -> faceAt (keyNow x) (viewNow x))) $ do
          let written = label (look face)
              shownLabel = fromMaybe newLabel written
              action pick = listToMaybe [x | Just x <- map pick (actions face)]
          setButtonText pictureButton (maybe "Choose Picture…" (middle 30 . T.pack . takeFileName) (icon (look face)))
          tooltip pictureButton (maybe "Choose a picture. Animated WebP and GIF play on the key." T.pack (icon (look face)))
          visible noPicture (isJust (icon (look face)))
          put getBuffer setBuffer labelBuffer (maybe "" labelText written)
          forM_ [fontRow, placeRow] (`sensitive` isJust written)
          setFont font (labelFont shownLabel)
          setSpin size (labelPixels shownLabel)
          setColour ink (labelColour shownLabel)
          setChoice down (fromEnum (labelDown shownLabel))
          setChoice across (fromEnum (labelAcross shownLabel))
          setColour paper (background (look face))
          put getText setText command (fromMaybe "" (action (\case { Run c -> Just c; _ -> Nothing })))
          let clientsTold = [who <> (if S.member who (around v) then "" else ", which is not connected") <> ": " <> middle 40 c | Tell who c <- actions face]
          visible told (not (null clientsTold))
          setLabel told ("Tells " <> T.intercalate "\n" clientsTold)
          let places = destinations s
              target = action (\case { GoTo n -> Just n; _ -> Nothing })
          setChoices leadsTo (map snd places)
          setChoice leadsTo (fromMaybe 0 (elemIndex target (map fst places)))
          setSpin brighter (fromMaybe 0 (action (\case { Brighten n -> Just n; _ -> Nothing })))
          setChoices becomes ("Same state" : ["State " <> T.pack (show n) | n <- faceNumbers s])
          setChoice becomes (fromMaybe 0 (elemIndex (action (\case { ShowFace n -> Just n; _ -> Nothing }))
                                                     (Nothing : map Just (faceNumbers s))))
          visible becomesRow (length (faceNumbers s) > 1)
          let pressed = fromMaybe "" (action (\case { PressKeys k -> Just k; _ -> Nothing }))
              wrongKeys = either Just (const Nothing) (parseKeys pressed)
          put getText setText strokes pressed
          put getBuffer setBuffer typedBuffer (fromMaybe "" (action (\case { TypeText t -> Just t; _ -> Nothing })))
          visible unable (isJust wrongKeys)
          forM_ wrongKeys $ \why -> setLabel unable ("These cannot be sent: " <> T.pack why <> ".")
          sensitive clear (face /= emptyFace)
          sensitive copyIt (isJust (buttonAt (keyNow s) v))
          sensitive tryIt (not (null (actions face)))

      startAfresh spec = do
        readIORef drawing >>= \g -> void (keepOnly g S.empty)
        writeIORef drawing =<< screenGallery spec
        forgetReels (const False)

      forgetReels keep' = do
        (stay, go) <- M.partitionWithKey (\l _ -> keep' l) <$> readIORef reels
        forM_ go (mapM_ (unref . snd) . cels)
        writeIORef reels stay

      tick = do
        done <- readTVarIO leaving
        up <- isVisible window
        if done || not up then pure False else do
          s <- scene
          old <- readIORef before
          when (old /= Just s) $ do
            writeIORef filling True
            refresh old s `finally` writeIORef filling False
            writeIORef before (Just s)
          ms <- floor . (* 1000) <$> getMonotonicTime
          readIORef cells >>= mapM_ (\c -> do
            let f = faceAt (cellKey c) (viewNow s)
            reel <- if f == emptyFace then pure Nothing else reelFor (lookOn (page (viewNow s)) (viewNow s) f)
            let next = maybe nullPtr (celAt ms) reel
            now <- readIORef (cellShows c)
            -- Until a new look is ready the old one stays, so nothing flickers.
            when (next /= now && (isJust reel || f == emptyFace)) $ do
              setPaintable (cellPicture c) next
              writeIORef (cellShows c) next)
          problem <- maybe Nothing wrong . M.lookup (lookOn (page (viewNow s)) (viewNow s) (faceAt (keyNow s) (viewNow s))) <$> readIORef reels
          visible pictureWrong (isJust problem)
          forM_ problem (setLabel pictureWrong . T.pack)
          pure True

      -- Pictures that have been changed since they were read.
      renewing = do
        up <- isVisible window
        when up $ readIORef drawing >>= renewed >>= \files ->
          unless (S.null files) $ forgetReels (maybe True (`S.notMember` files) . icon)
        pure up

      -- Elsewhere, since a desktop may take its time to answer.
      surveying = do
        up <- isVisible window
        when up $ do
          idle' <- tryTakeMVar surveyor
          forM_ idle' $ \_ -> forkIO (survey works `finally` putMVar surveyor ())
        pure up

      appear = do
        up <- isVisible window
        present window
        unless up $ do
          every 33 tick >> every 2000 renewing
          surveying >> every 3000 surveying

  -- Closed, the window costs nothing: no timer, and no pictures kept.
  hidesOnClose window $ do
    stopRecording
    scene >>= startAfresh . specNow
    readIORef cells >>= mapM_ (\c -> writeIORef (cellShows c) nullPtr)
    seen <- trayShown
    unless seen $ notify app "PowerDeck is still running"
      "Your deck keeps working. Start PowerDeck again to see the window, or quit it from the Deck menu there."
  appear
  _ <- tick
  pure appear


-- | What becomes of the pages there are when others are imported.
data Way = Add | Replace

-- | Shows what pages from elsewhere can do, before any of it is taken over.
review :: Object -> Text -> Bundle -> (Way -> IO ()) -> IO ()
review window file bundle goAhead = do
  w <- dialogOver window "Import Pages" 640 (if null things then 260 else 620)
  trust <- text "Only import pages if you trust where they come from." >>= \l -> l <$ (styled ["big"] l >> wrapping 60 l)
  why <- text ("The keys in " <> plainly file <> " can do anything on this computer that you can: run programs, and press keys and type in your applications.")
  wrapping 70 why
  what <- text $ if null things then "None of these keys do, though. They only change what the deck shows."
    else "This is everything they do outside of the deck. If there is anything here that you do not understand, do not import it."
  wrapping 70 what
  shown' <- readOnly listing
  styled ["field"] shown'
  list <- scrolling shown'
  expandY list
  visible list (not (null things))
  undoable <- hint ("Add puts them after your pages, which stay as they are. Replace puts them in place of those you have for the same deck, which are kept in a file."
    <> (if M.null (bundlePictures bundle) then "" else case M.size (bundlePictures bundle) of { 1 -> " One picture comes with the new ones."; n -> " " <> T.pack (show n) <> " pictures come with the new ones." }))
  wrapping 70 undoable
  cancel' <- textButton "Cancel"
  replace' <- textButton "Replace My Pages"
  styled ["destructive-action"] replace'
  yes <- textButton "Add to My Pages"
  on cancel' "clicked" $ destroyWindow w
  on replace' "clicked" $ destroyWindow w >> goAhead Replace
  on yes "clicked" $ destroyWindow w >> goAhead Add
  onKeys w "Escape" $ destroyWindow w
  buttons <- row 8 [pure cancel', pure replace', pure yes]
  atEnd buttons
  all' <- column 12 [pure trust, pure why, pure what, pure list, pure undoable, pure buttons]
  styled ["review"] all'
  setWindowChild w all'
  present w
  void (grabFocus cancel')
  where
    things = doings (bundlePages bundle)
    listing = T.intercalate "\n\n" (filter (not . T.null)
      [ part "COMMANDS THAT ARE RUN" [(d, c) | d <- things, Run c <- [doingWhat d]]
      , part "TEXT THAT IS TYPED" [(d, c) | d <- things, TypeText c <- [doingWhat d]]
      , part "KEYS THAT ARE PRESSED" [(d, c) | d <- things, PressKeys c <- [doingWhat d]]
      , part "COMMANDS FOR CONNECTED PROGRAMS" [(d, who <> ": " <> c) | d <- things, Tell who c <- [doingWhat d]] ])
    part title ds | null ds = ""
                  | otherwise = T.intercalate "\n" ((title <> " (" <> T.pack (show (length ds)) <> ")") : concatMap one ds)
    one (d, c) = [ "", (if M.size (bundlePages bundle) > 1 then "Deck " <> plainly (T.pack (doingDeck d)) <> ", " else "")
        <> plainly (doingPage d) <> ", key " <> T.pack (show (doingKey d))
        <> maybe "" (\n -> ", state " <> T.pack (show n)) (doingState d) <> ":"
      , "    " <> plainly c ]

-- Pieces ------------------------------------------------------------------------

heading', hint :: Text -> IO Object
heading' t = text t >>= \l -> l <$ styled ["section"] l
hint t = text t >>= \l -> l <$ (styled ["quiet"] l >> wrapping 36 l)

-- | Only sets what is not already there, so that the cursor stays put.
put :: (Object -> IO Text) -> (Object -> Text -> IO ()) -> Object -> Text -> IO ()
put get set w t = get w >>= \now -> when (now /= t) (set w t)

newLabel :: Label
newLabel = Label "" "" 14 (PixelRGB8 255 255 255) Centred Bottom

-- | Every key can be given something to do, with or without a display.
imageKeys' :: Spec -> [Key]
imageKeys' spec = take (columns spec * rows spec) (allKeys spec)

faceNumbers :: Scene -> [Int]
faceNumbers s = maybe [1] (M.keys . faces) (M.lookup (keyNow s) (current (viewNow s)))

faceShown :: Scene -> Int
faceShown s = maybe 1 showing (M.lookup (keyNow s) (current (viewNow s)))

-- | Where a key can lead. A page that has gone is still listed if it is where
-- this one leads now.
destinations :: Scene -> [(Maybe Int, Text)]
destinations s = (Nothing, "Stay here") : [(Just n, pageTitle l n) | n <- M.keys (pages l)]
  ++ [ (Just n, "Page " <> T.pack (show n) <> " (missing)")
     | GoTo n <- actions (faceAt (keyNow s) (viewNow s)), M.notMember n (pages l) ]
  where l = layout (viewNow s)

-- | What the page on show can come forward with. An application that has not been
-- used yet is still listed if the page is its own.
owners :: Scene -> [(Maybe Text, Text)]
owners s = (Nothing, "An application called the same") : sortOn (T.toCaseFold . snd)
  [(Just a, properly s a) | a <- S.toList (S.fromList (appsNow s ++ M.elems (pageApps (layout (viewNow s)))))]

properly :: Scene -> Text -> Text
properly s a = M.findWithDefault a a (properNow s)

-- | Replaces the one action of a kind, keeping the order they run in.
setAction :: (Action -> Bool) -> Maybe Action -> Face -> Face
setAction kind new f = f { actions = sorted (maybe id (:) new (filter (not . kind) (actions f))) }
  where
    sorted as = [a | n <- [0 .. 6 :: Int], a <- as, order a == n]
    order = \case { Run _ -> 0; PressKeys _ -> 1; TypeText _ -> 2; Brighten _ -> 3; GoTo _ -> 4; ShowFace _ -> 5; Tell _ _ -> 6 }

describe :: Key -> Face -> Text
describe (Key k) f = T.intercalate "\n" $ ("Key " <> T.pack (show (k + 1))) :
  [T.unwords (T.lines (labelText l)) | Just l <- [label (look f)]] ++
  concat [case a of { Run c -> [c]; PressKeys ks -> [ks]; TypeText t -> [T.unwords (T.lines (middle 40 t))]; Tell who c -> ["For " <> who <> ": " <> middle 40 c]; _ -> [] } | a <- actions f]

middle :: Int -> Text -> Text
middle n t | T.length t <= n = t
           | otherwise = T.take (n `div` 2) t <> "…" <> T.takeEnd (n `div` 2 - 1) t

-- | Pictures for the screen, with what was wrong with them.
screenGallery :: Spec -> IO (Gallery (Maybe String, Animation (Image PixelRGB8)))
screenGallery spec = newGallery fineness (fromMaybe 72 (keyPixels spec)) (curry pure)
