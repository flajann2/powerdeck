{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
-- | That keys arrive at a Wayland desktop as from a keyboard, and how soon. The
-- desktop is a stand-in, in @test/desktop.c@.
module Main (main) where

import Control.Concurrent
import Control.Exception
import Control.Monad
import Data.Char (chr)
import Foreign hiding (void)
import Foreign.C
import System.Directory
import System.Environment
import System.IO
import System.Timeout (timeout)
import Test.Hspec
#ifdef LATENCY
import Control.Concurrent.Async (withAsync)
import Control.Concurrent.STM
import Data.ByteString qualified as B
import Data.List (sort)
import Data.Map.Strict qualified as M
import GHC.Clock (getMonotonicTime)
import Text.Printf (printf)
#endif

import PowerDeck.Keystrokes
#ifdef LATENCY
import PowerDeck.Daemon (serve)
import PowerDeck.Deck (runDeck)
import PowerDeck.Layout
import PowerDeck.Model
import PowerDeck.Transport (Transport (..))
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
#ifdef LATENCY
  describe "latency" $
    it "is a few milliseconds, from the deck to the game, with moving pictures on every key" $ onDesktop "us" $ do
      reports <- newTChanIO
      let face k = Face (plain { icon = Just "test/fixtures/moving.gif" }) [PressKeys (if even k then "q" else "key_w")]
          l = Layout (M.fromList [(1, M.fromList [(Key k, Button 1 (M.singleton 1 (face k))) | k <- [0 .. 14]])]) M.empty 1 80 Nothing 10 M.empty
          report k = B.pack ([1, 0, 15, 0] ++ [if i == k then 1 else 0 | i <- [0 .. 14 :: Int]])
          deck = Transport
            { writeOutput = \_ -> threadDelay 500, writeFeature = \_ -> pure (), readFeature = \_ n -> pure (B.replicate n 0)
            , readInput = registerDelay 100000 >>= \late ->
                atomically ((Just <$> readTChan reports) `orElse` (Nothing <$ (readTVar late >>= check))) }
      view <- newTVarIO (open l)
      runDeck originalV2 deck $ \d -> withAsync (serve (\_ -> pure ()) view d) $ \_ -> do
        threadDelay 1000000
        delays <- forM [0 .. 49] $ \n -> do
          began <- getMonotonicTime
          atomically (writeTChan reports (report (n `mod` 15)))
          s <- last <$> strokes (2 * n + 1)
          atomically (writeTChan reports (report (-1)))
          threadDelay 70000
          pure (1000 * (at s - began))
        let inOrder = sort delays
            typical = inOrder !! 25
        printf "      first %.1f ms, typical %.1f ms, slowest %.1f ms\n" (head delays) typical (last inOrder)
        typical `shouldSatisfy` (< 5)
        -- Machines that test for many at once stop now and then.
        (inOrder !! 45) `shouldSatisfy` (< 20)
#endif
