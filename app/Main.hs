module Main (main) where

import Codec.Picture
import Control.Concurrent (forkIO)
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.STM
import Control.Exception (Exception (..), IOException, SomeAsyncException, SomeException, catch, throwIO, try)
import Control.Monad (forM_, forever, when)
import Data.ByteString qualified as B
import Data.List (intercalate)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.Exit (ExitCode, die)
import System.FilePath (takeFileName, (</>))
import System.IO
import Text.Read (readMaybe)

import PowerDeck
import PowerDeck.Daemon
import PowerDeck.Focus
import PowerDeck.Image (Animation (..), Frame (..), Native (..), drawLook)
import PowerDeck.Image.Cairo (Label (..))
import PowerDeck.Layout
import PowerDeck.HID (withTransport)
import PowerDeck.Model (Wire (..), originalV2)
import PowerDeck.Protocol
import PowerDeck.Settings
import PowerDeck.Mirror
import PowerDeck.Transport
    ( Transport(readInput, readFeature, writeFeature), send )

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  mapM_ (`hSetEncoding` utf8) [stdout, stderr]   -- labels may be in any language
  stoppingCleanly (getArgs >>= run) `catch` \e -> case fromException e of
    Just a  -> throwIO (a :: SomeAsyncException)
    Nothing -> report e
  where
    report :: SomeException -> IO ()
    report e | Just h <- fromException e = die (displayException (h :: HIDError))
             | Just d <- fromException e = die (displayException (d :: DeckError))
             | Just x <- fromException e = throwIO (x :: ExitCode)
             | otherwise = throwIO e

run :: [String] -> IO ()
run = \case
  ["list"] -> findDecks >>= \case
    []    -> putStrLn "No supported Stream Deck found."
    found -> forM_ found $ \f -> putStrLn (specName (foundSpec f) <> "  serial " <> foundSerial f)
  ["doctor"] -> findDecks >>= \case
    []    -> die "No supported Stream Deck found."
    d : _ -> doctor d
  ["inspect", file] -> loadKeyArt originalV2 file >>= either die describe
  "play" : args | Right (percent, pairs@(_ : _)) <- parse args -> play percent pairs
  "run" : args | Just o <- options args -> runDeckFrom o
  "pages" : args | Just o <- options args, pageWanted o == Nothing -> listPages o
  _ -> die usage

data Options = Options
  { settings   :: Maybe FilePath
  , serial     :: Maybe String
  , pageWanted :: Maybe Int
  , pictures   :: Maybe FilePath
  }

options :: [String] -> Maybe Options
options = go (Options Nothing Nothing Nothing Nothing)
  where
    go o = \case
      [] -> Just o
      "--settings" : f : rest -> go o { settings = Just f } rest
      "--deck" : d : rest     -> go o { serial = Just d } rest
      "--page" : n : rest | Just p <- readMaybe n -> go o { pageWanted = Just p } rest
      "--pictures" : d : rest -> go o { pictures = Just d } rest
      _ -> Nothing

choose :: Options -> IO Settings
choose o = do
  (path, found) <- case settings o of
    Just f  -> (,) f <$> (loadFrom f >>= either die pure)
    Nothing -> load >>= either die pure >>= \case
      (Own f, s)        -> (,) f . fromMaybe s <$> catchUp s
      (OldProgram f, s) -> pure (f, s)
      (Nowhere, _)      -> die "There are no settings yet. Make some with powerdeck-ui."
  putStrLn ("Using " <> path)
  case serial o of
    Just d | Just l <- M.lookup d found -> pure (M.singleton d l)
           | otherwise -> die ("No deck " <> d <> " in " <> path <> ". It has: " <> unwords (M.keys found))
    Nothing | M.null found -> die ("No decks in " <> path)
            | otherwise -> pure found

-- | Uses the settings saved for this very deck, or the only ones there are.
runDeckFrom :: Options -> IO ()
runDeckFrom o = do
  known <- choose o
  decks <- findDecks
  let matches = [ (d, l) | d <- decks, Just l <- [M.lookup (foundSerial d) known] ]
  case (matches, decks, M.elems known) of
    (_, [], _)              -> die "No supported Stream Deck found."
    ((d, l) : _, _, _)      -> go d l
    ([], d : _, [l])        -> go d l
    _ -> die ("None of the decks in the settings is attached. Choose one with --deck: " <> unwords (M.keys known))
  where
    go found l = withDeck found $ \deck -> do
      let numbers = M.keys (pages l)
          start = fromMaybe (firstPage l) (pageWanted o)
      when (start `notElem` numbers) $ die ("There is no page " <> show start <> ", only " <> unwords (map show numbers))
      putStrLn (specName (foundSpec found) <> " ready with " <> show (length numbers) <> " page(s).")
      putStrLn "Enter shows the next page, a number shows that page, Ctrl-C stops."
      view <- newTVarIO (open l) { page = start }
      _ <- forkIO (typed view)
      desktop <- findDesktop
      let following = maybe id (\d act -> withAsync (watchFocus d (atomically . modifyTVar' view . forApplication)) (const act)) desktop
      following (serve (putStrLn . explain) view deck)
    typed view = do
      line <- try getLine
      case line of
        Left e -> let _ = e :: IOException in pure ()    -- no terminal: fine
        Right s -> do
          case (words s, readMaybe s) of
            ([], _)     -> atomically (modifyTVar' view nextPage)
            (_, Just n) -> atomically (modifyTVar' view (\v -> fromMaybe v (goTo n v)))
            _           -> pure ()
          typed view

listPages :: Options -> IO ()
listPages o = do
  known <- choose o
  forM_ (M.toList known) $ \(name, l) -> do
    putStrLn ("Deck " <> name <> ": " <> show (M.size (pages l)) <> " page(s), starts on page "
              <> show (firstPage l) <> ", brightness " <> show (brightnessLevel l) <> "%")
    forM_ (M.toList (pages l)) $ \(n, p) -> do
      let used = M.filter (any inUse . faces) p
      putStrLn ("\nPage " <> show n <> maybe "" ((": " <>) . T.unpack) (M.lookup n (pageNames l))
        <> maybe "" (\a -> ", for " <> T.unpack a) (M.lookup n (pageApps l)) <> if M.null used then " (empty)" else "")
      forM_ (M.toList used) $ \(k, b) -> forM_ (M.toList (M.filter inUse (faces b))) $ \(s, f) ->
        putStrLn ("  key " <> show k <> (if M.size (faces b) > 1 then ", state " <> show s else "") <> ": " <> summary f)
      forM_ (pictures o) $ \dir -> do
        createDirectoryIfMissing True dir
        let file = dir </> (name <> "-page-" <> show n <> ".png")
        savePage (guessSpec l) file p
        putStrLn ("  drawn to " <> file)
    putStrLn ""

inUse :: Face -> Bool
inUse f = look f /= plain || not (null (actions f))

summary :: Face -> String
summary (Face l as) = intercalate " | " (concat
  [ [ "\"" <> T.unpack (T.intercalate (T.pack " / ") (T.lines (labelText t))) <> "\"" | Just t <- [label l] ]
  , [ takeFileName i | Just i <- [icon l] ]
  , map (\case
      Run c       -> "runs " <> T.unpack c
      PressKeys k -> "presses " <> T.unpack k
      TypeText _  -> "types text"
      Brighten n  -> "brightness " <> (if n > 0 then "+" else "") <> show n
      GoTo n      -> "goes to page " <> show n
      ShowFace n  -> "switches to state " <> show n
      Tell who c  -> "tells " <> T.unpack who <> " " <> show (T.unpack c)) as ])

-- | A picture of a whole page, first frames only.
savePage :: Spec -> FilePath -> Page -> IO ()
savePage spec file p = do
  drawn <- M.traverseWithKey (\k l -> drawLook side l >>= \case
    Right a  -> pure (frameShown (NE.head (frames a)))
    Left why -> do
      putStrLn ("  key " <> show k <> " cannot show its picture: " <> why)
      either (const (generateImage (\_ _ -> PixelRGB8 120 20 20) side side)) (frameShown . NE.head . frames)
        <$> drawLook side (withoutPicture l)) (looks p)
  let pixel x y
        | gx >= gap, gy >= gap, Just i <- M.lookup (Key (row * cols + col)) drawn = pixelAt i (gx - gap) (gy - gap)
        | otherwise = PixelRGB8 40 40 44
        where (col, gx) = x `divMod` (side + gap)
              (row, gy) = y `divMod` (side + gap)
  writePng file (generateImage pixel (cols * (side + gap) + gap) (rowCount * (side + gap) + gap))
  where
    gap = 10
    (cols, rowCount, side) = (columns spec, rows spec, fromMaybe 72 (keyPixels spec))

usage :: String
usage = unlines
  [ "powerdeck run [--page N]                    put your pages on the deck"
  , "powerdeck pages [--pictures DIR]            list every page, and draw each as a PNG; needs no deck"
  , "powerdeck list                              show attached decks"
  , "powerdeck play [--brightness N] KEY=FILE…   show pictures and print key presses"
  , "powerdeck doctor                            try each kind of message and say what fails"
  , "powerdeck inspect FILE                      describe a picture; needs no deck"
  , ""
  , "run and pages use the settings made in the window, powerdeck-ui, or else those of"
  , "streamdeck-ui. Use --settings FILE for another file, and --deck SERIAL if it holds"
  , "several decks."
  , "Keys count from 0 at the top left. WebP and GIF files may be animated." ]

parse :: [String] -> Either () (Maybe Int, [(Key, FilePath)])
parse ("--brightness" : n : rest) | Just p <- readMaybe n = (,) (Just p) <$> mapM pair rest
parse rest = (,) Nothing <$> mapM pair rest

pair :: String -> Either () (Key, FilePath)
pair s = case break (== '=') s of
  (k, '=' : file) | Just n <- readMaybe k, not (null file) -> Right (Key n, file)
  _ -> Left ()

-- | One step at a time, so that a failure points at its cause.
doctor :: Found -> IO ()
doctor found = do
  putStrLn (specName spec <> ", serial " <> foundSerial found)
  withTransport found $ \t -> do
    attempt "open" (pure "ok")
    attempt "read firmware version" (answer (firmwareQuery spec) <$> ask t (firmwareQuery spec))
    attempt "read serial number" (answer (serialQuery spec) <$> ask t (serialQuery spec))
    attempt "start image stream" ("ok" <$ mapM_ (send t) (resetKeyStream spec))
    when (wire spec == WireV2) $ forM_ [32, 33] $ \n ->
      attempt ("brightness, " <> show (n :: Int) <> " bytes")
        ("ok" <$ writeFeature t (B.pack (take n ([3, 8, 70] <> repeat 0))))
    attempt "orange on the top left key"
      ("ok, is it there?" <$ forM_ (frames (solid spec (PixelRGB8 255 120 0)))
        (mapM_ (send t) . keyImage spec (Key 0) . nativeBytes . frameShown))
    attempt "listen for a key" (maybe "ok, none pressed" (const "ok, one pressed") <$> readInput t)
  where
    spec = foundSpec found
    ask t q = readFeature t (queryId q) (queryLength q)
    attempt what act = do
      result <- try act
      putStrLn ("  " <> what <> ": " <> either (\e -> "FAILED, " <> displayException (e :: HIDError)) id result)

describe :: KeyArt -> IO ()
describe (Animation l fs) = do
  putStrLn (show (NE.length fs) <> " frame(s), " <> show (sum (frameMillis <$> fs)) <> " ms, plays " <> show l)
  putStrLn ("Largest frame on an MK.2 key: "
    <> show (maximum (fmap (B.length . nativeBytes . frameShown) fs)) <> " bytes")

play :: Maybe Int -> [(Key, FilePath)] -> IO ()
play percent pairs = findDecks >>= \case
  [] -> die "No supported Stream Deck found."
  found : _ -> do
    let spec = foundSpec found
    art <- mapM (\(k, file) -> (,) k <$> (loadKeyArt spec file >>= either die pure)) pairs
    withDeck found $ \deck -> do
      mapM_ (setBrightness deck) percent
      mapM_ (clearKey deck) (imageKeys spec)
      mapM_ (uncurry (setKey deck)) art
      putStrLn (specName spec <> " ready. Ctrl-C to stop.")
      forever (atomically (nextEvent deck) >>= print)
