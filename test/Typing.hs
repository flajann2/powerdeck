{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
-- | That keys arrive at a Wayland desktop as from a keyboard, and how soon. The
-- desktop is a stand-in, in @test/desktop.c@.
module Main (main) where

import Control.Concurrent
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Data.ByteString qualified as B
import Data.Char (chr)
import Data.Map.Strict qualified as M
import Foreign hiding (void)
import Foreign.C
import System.Directory
import System.Environment
import System.IO
import System.Timeout (timeout)
import Test.Hspec

import PowerDeck.Daemon (Notice (..), serve)
import PowerDeck.Deck (runDeck)
import PowerDeck.Keystrokes
import PowerDeck.Layout
import PowerDeck.Model
import PowerDeck.Transport (Transport (..))
#ifdef LATENCY
import Data.List (sort)
import GHC.Clock (getMonotonicTime)
import Text.Printf (printf)
#endif

foreign import ccall safe "desktop_start" c_start :: CString -> IO CString
foreign import ccall safe "desktop_stop" c_stop :: IO ()
foreign import ccall safe "desktop_layouts" c_layouts :: CString -> IO ()
foreign import ccall unsafe "desktop_stroke" c_stroke :: CInt -> Ptr Double -> Ptr Int32 -> Ptr Int32 -> Ptr Word32 -> IO CInt
foreign import ccall unsafe "desktop_boards" c_boards :: IO CInt

data Stroke = Stroke { at :: Double, code, way :: Int, character :: Char }
  deriving (Eq, Show)

-- | On a desktop whose keyboard has these layouts. Has a folder of its own.
onDesktop :: String -> IO a -> IO a
onDesktop layouts act = do
  tmp <- getTemporaryDirectory
  let folder = tmp <> "/powerdeck-typing"
  bracket_ (createDirectoryIfMissing True folder >> setPermissions folder private >> setEnv "XDG_RUNTIME_DIR" folder)
           (removePathForcibly folder) $
    bracket_ (withCString layouts c_start >>= peekCString >>= setEnv "WAYLAND_DISPLAY") c_stop act
  where private = setOwnerSearchable True (setOwnerWritable True (setOwnerReadable True emptyPermissions))

nth :: Int -> IO (Maybe Stroke)
nth n = alloca $ \a -> alloca $ \c -> alloca $ \d -> alloca $ \u -> c_stroke (fromIntegral n) a c d u >>= \case
  0 -> pure Nothing
  _ -> Just <$> (Stroke <$> peek a <*> (fromIntegral <$> peek c) <*> (fromIntegral <$> peek d) <*> (chr . fromIntegral <$> peek u))

-- | The first so many, once they are there.
strokes :: Int -> IO [Stroke]
strokes n = mapM wait [0 .. n - 1]
  where wait i = maybe (fail ("only " <> show i <> " key strokes came")) pure =<< timeout 5000000 (soon i)
        soon i = nth i >>= maybe (threadDelay 1000 >> soon i) pure

typed :: Typing -> IO ()
typed = send (\why -> hPutStrLn stderr ("could not type: " <> why))

-- | Two pages, the first with these keys, and moving pictures on them.
pageOf :: [(Int, [Action])] -> Layout
pageOf ks = Layout (M.fromList [(1, M.fromList [(Key k, button as) | (k, as) <- ks]), (2, M.empty)]) M.empty 1 80 Nothing 10 M.empty M.empty
  where button as = Button 1 (M.singleton 1 (Face (plain { icon = Just "test/fixtures/moving.gif" }) as))

-- | Runs a deck with this on it, and gives a way to hold down one key, or none.
withDeckOf :: Layout -> ((Maybe Int -> IO ()) -> IO a) -> IO a
withDeckOf l act = do
  reports <- newTChanIO
  let report k = B.pack ([1, 0, 15, 0] ++ [if Just i == k then 1 else 0 | i <- [0 .. 14 :: Int]])
      deck = Transport
        { writeOutput = \_ -> threadDelay 500, writeFeature = \_ -> pure (), readFeature = \_ n -> pure (B.replicate n 0)
        , readInput = registerDelay 100000 >>= \late ->
            atomically ((Just <$> readTChan reports) `orElse` (Nothing <$ (readTVar late >>= check))) }
      complain = \case
        CouldNotType why -> hPutStrLn stderr ("could not type: " <> why)
        _ -> pure ()
  view <- newTVarIO (open l)
  runDeck originalV2 deck $ \d -> withAsync (serve complain view d) $ \_ ->
    threadDelay 1000000 >> act (atomically . writeTChan reports . report)

main :: IO ()
main = hspec $ do
  describe "typing in a Wayland session" $ do
    let downs ss = [(code s, character s) | s <- ss, way s == 1]
        codes ss = [(code s, way s) | s <- ss]
    it "presses the keys a keyboard has, by their numbers" $ onDesktop "us" $ do
      -- Escape is 1, and what a game takes the first key of wtype's for.
      typed (Keys "q,shift+1,esc")
      codes <$> strokes 8 `shouldReturn` [(16, 1), (16, 0), (42, 1), (2, 1), (2, 0), (42, 0), (1, 1), (1, 0)]
    it "gives the characters asked for, from whichever layout has them" $ onDesktop "us,de,es" $ do
      typed (Words "zZ@\246\241\n")
      -- Shift comes before Z and before @.
      (\ss -> [c | (n, c) <- downs ss, n /= 42]) <$> strokes 16 `shouldReturn` "zZ@\246\241\r"
    it "finds them where the layout puts them" $ onDesktop "de" $ do
      typed (Words "z@")
      (filter ((/= '\0') . snd) . downs <$> strokes 6) `shouldReturn` [(21, 'z'), (16, '@')]
    it "presses exact keys, whatever is on them" $ onDesktop "de" $ do
      typed (Keys "key_z,ctrl+key_102nd")
      codes <$> strokes 6 `shouldReturn` [(44, 1), (44, 0), (29, 1), (86, 1), (86, 0), (29, 0)]
      map character . take 1 <$> strokes 1 `shouldReturn` "y"
    it "holds a key long enough to be seen" $ onDesktop "us" $ do
      typed (Keys "q")
      strokes 2 >>= \case
        [a, b] -> (at b - at a) `shouldSatisfy` (> 0.025)
        _ -> expectationFailure "not two"
    it "holds keys until told, and lets go of each once nothing wants it" $ onDesktop "us" $ do
      let complain = hPutStrLn stderr
      first <- hold complain "ctrl+q"
      second <- hold complain "ctrl+key_w"
      codes <$> strokes 3 `shouldReturn` [(29, 1), (16, 1), (17, 1)]
      threadDelay 200000
      nth 3 `shouldReturn` Nothing
      first
      codes . drop 3 <$> strokes 4 `shouldReturn` [(16, 0)]
      second
      codes . drop 4 <$> strokes 6 `shouldReturn` [(17, 0), (29, 0)]
    it "holds what a character takes as well, so that it repeats" $ onDesktop "us" $ do
      letGo <- hold (hPutStrLn stderr) "!"
      codes <$> strokes 2 `shouldReturn` [(42, 1), (2, 1)]
      letGo
      codes . drop 2 <$> strokes 4 `shouldReturn` [(2, 0), (42, 0)]
    it "lets go where a key went down, though the layout has changed" $ onDesktop "us" $ do
      letGo <- hold (hPutStrLn stderr) "z"
      _ <- strokes 1
      withCString "de" c_layouts >> threadDelay 50000
      letGo
      codes <$> strokes 2 `shouldReturn` [(44, 1), (44, 0)]
    it "keeps one keyboard, and follows a change of layout" $ onDesktop "us" $ do
      replicateM_ 3 (typed (Keys "z"))
      _ <- strokes 6
      withCString "de" c_layouts
      threadDelay 50000
      typed (Keys "z")
      map code . drop 6 <$> strokes 8 `shouldReturn` [21, 21]
      c_boards `shouldReturn` 1
    it "carries on when the desktop has been restarted" $ do
      onDesktop "us" $ typed (Keys "a") >> void (strokes 2)
      onDesktop "us" $ typed (Keys "b") >> ((map code <$> strokes 2) `shouldReturn` [48, 48])
    it "holds a key for as long as the one on the deck is, and lets go if the deck goes" $ onDesktop "us" $ do
      let l = pageOf [(0, [PressKeys "q"]), (1, [PressKeys "w", GoTo 2]), (2, [PressKeys "a,b"])]
      withDeckOf l $ \press' -> do
        press' (Just 0) >> threadDelay 300000
        codes <$> strokes 1 `shouldReturn` [(16, 1)]
        nth 1 `shouldReturn` Nothing
        press' Nothing
        codes <$> strokes 2 `shouldReturn` [(16, 1), (16, 0)]
        press' (Just 2)          -- one after the other cannot be held
        codes . drop 2 <$> strokes 6 `shouldReturn` [(30, 1), (30, 0), (48, 1), (48, 0)]
        press' Nothing
        press' (Just 1) >> void (strokes 7)
      codes . drop 6 <$> strokes 8 `shouldReturn` [(17, 1), (17, 0)]
#ifdef LATENCY
  describe "latency" $
    it "is a few milliseconds, from the deck to the game, with moving pictures on every key" $ onDesktop "us" $ do
      let l = pageOf [(k, [PressKeys (if even k then "q" else "key_w")]) | k <- [0 .. 14]]
      withDeckOf l $ \press' -> do
        delays <- forM [0 .. 49] $ \n -> do
          began <- getMonotonicTime
          press' (Just (n `mod` 15))
          s <- last <$> strokes (2 * n + 1)
          press' Nothing
          threadDelay 70000
          pure (1000 * (at s - began))
        let inOrder = sort delays
            typical = inOrder !! 25
        printf "      first %.1f ms, typical %.1f ms, slowest %.1f ms\n" (head delays) typical (last inOrder)
        typical `shouldSatisfy` (< 5)
        -- Machines that test for many at once stop now and then.
        (inOrder !! 45) `shouldSatisfy` (< 20)
#endif
