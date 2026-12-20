module Main (main) where

import Codec.Picture
import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Foldable (toList)
import Data.IORef
import Data.Map.Strict qualified as M
import Data.Word (Word8)
import System.Timeout (timeout)
import Test.Hspec hiding (Spec)
import Text.Printf (printf)

import PowerDeck
import PowerDeck.Deck
import PowerDeck.Image
import PowerDeck.Image.Resize
import PowerDeck.Model
import PowerDeck.Protocol
import PowerDeck.Transport

main :: IO ()
main = do
  golden <- lines <$> readFile (fixture "protocol.txt")
  hspec $ do
    describe "reports match the Python library, byte for byte" $
      forM_ (M.toList (M.fromListWith (flip (<>)) [((w !! 0, w !! 1), [unwords (drop 2 w)]) | l <- golden, let w = words l])) $
        \((pid, what), expected) -> it (pid <> " " <> what) $ do
          let spec = maybe (error "unknown deck") id (specFor (read pid))
          map render (perform spec what) `shouldBe` map tidied expected

    describe "input" $ do
      it "reports only what changed" $ do
        let press ks = B.pack ([1, 0, 15, 0] ++ [if k `elem` ks then 1 else 0 | k <- [0 .. 14 :: Int]])
            (a, e1) = step originalV2 (released originalV2) (press [2])
            (b, e2) = step originalV2 a (press [2, 7])
            (_, e3) = step originalV2 b (press [7])
        (e1, e2, e3) `shouldBe` ([KeyDown (Key 2)], [KeyDown (Key 7)], [KeyUp (Key 2)])
      it "un-mirrors the original's columns" $
        snd (step original (released original) (B.pack (1 : 1 : replicate 14 0))) `shouldBe` [KeyDown (Key 4)]
      it "reads dials and the touch strip" $ do
        let ev = snd . step plus (released plus) . B.pack . take 14 . (++ repeat 0)
        ev [1, 3, 5, 0, 1, 0, 0xfe, 3] `shouldBe` [DialTurn 1 (-2), DialTurn 2 3]
        ev [1, 3, 5, 0, 0, 0, 0, 0, 1] `shouldBe` [DialDown 3]
        ev [1, 2, 14, 0, 1, 0, 0x2c, 1, 50, 0] `shouldBe` [Touch 300 50 Tap]
      it "ignores short reports" $
        snd (step xl (released xl) (B.pack [1, 0, 1])) `shouldBe` []

    describe "pictures" $ do
      forM_ [("v2", originalV2), ("mini", mini), ("plus", plus)] $ \(name, spec) ->
        it ("turns them as the Python library does: " <> name) $ do
          from <- rgb "corner.png"
          to   <- rgb ("corner-" <> name <> ".png")
          same (orient spec from) to
      forM_ ["webp", "gif"] $ \kind ->
        it ("composites every frame of an animated " <> kind) $ do
          a <- decode id <$> B.readFile (fixture ("moving." <> kind)) >>= (>>= either fail pure)
          map frameMillis (toList (frames a)) `shouldBe` [40, 80, 120, 200, 60]
          loops a `shouldBe` (if kind == "gif" then Forever else Times 3)
          forM_ (zip [0 :: Int ..] (toList (frames a))) $ \(i, f) -> do
            want <- readImage (fixture (printf "moving-%s-%d.png" kind i)) >>= either fail (pure . convertRGBA8)
            alphaSame (frameShown f) want
      it "treats a still WebP as one frame" $ do
        a <- decode id <$> B.readFile (fixture "still.webp") >>= (>>= either fail pure)
        fmap (\f -> pixelAt (frameShown f) 3 3) (toList (frames a)) `shouldBe` [PixelRGBA8 200 100 50 128]
      it "reports damage instead of crashing" $ do
        b <- B.readFile (fixture "moving.webp")
        forM_ [B.take n b | n <- [0, 12, 40, B.length b - 20]] $ \cut ->
          (either (const True) (const False) <$> decode imageWidth cut) `shouldReturn` True
      it "keeps proportions and blends alpha over the background" $ do
        let wide = generateImage (\_ _ -> PixelRGBA8 200 100 0 128) 200 100
            out  = fitSquare (PixelRGB8 0 0 0) 72 wide
        (pixelAt out 36 5, pixelAt out 36 36, pixelAt out 36 66)
          `shouldBe` (PixelRGB8 0 0 0, PixelRGB8 100 50 0, PixelRGB8 0 0 0)
      it "makes files of the size the original's firmware expects" $
        map (B.length . nativeBytes . frameShown) (toList (frames (solid original (PixelRGB8 1 2 3)))) `shouldBe` [15606]

      it "writes JPEGs with a JFIF header" $
        map (B.take 4 . nativeBytes . frameShown) (toList (frames (solid xl (PixelRGB8 1 2 3))))
          `shouldBe` [B.pack [0xff, 0xd8, 0xff, 0xe0]]

    describe "a running deck" $ do
      it "plays to time and stops on the last frame" $ do
        (t, sent, _) <- fake 0
        runDeck originalV2 t $ \d -> do
          setKey d (Key 1) (Animation (Times 2) (fmap (\i -> Frame 50 (Native (B.pack [i]))) (pure 1 <> pure 2 <> pure 3)))
          threadDelay 450000
        got <- images <$> readIORef sent
        map snd got `shouldBe` [1, 2, 3, 1, 2, 3]
      it "drops frames, not time, when USB is slow" $ do
        (t, sent, _) <- fake 40000
        runDeck originalV2 t $ \d -> do
          setKey d (Key 0) (Animation (Times 1) (fmap (\i -> Frame 10 (Native (B.pack [i]))) (foldr1 (<>) (map pure [1 .. 40]))))
          setKey d (Key 5) (still (Native (B.pack [99])))
          threadDelay 600000
        got <- images <$> readIORef sent
        length got `shouldSatisfy` (< 20)
        last [v | (0, v) <- got] `shouldBe` 40
        take 3 got `shouldSatisfy` elem (5, 99)
      it "replaces an animation cleanly" $ do
        (t, sent, _) <- fake 0
        runDeck originalV2 t $ \d -> do
          setKey d (Key 0) (Animation Forever (pure (Frame 10 (Native (B.pack [1]))) <> pure (Frame 10 (Native (B.pack [2])))))
          threadDelay 60000
          setKey d (Key 0) (still (Native (B.pack [9])))
          threadDelay 100000
        (snd . last . images <$> readIORef sent) `shouldReturn` 9
      it "delivers events" $ do
        (t, _, input) <- fake 0
        got <- runDeck originalV2 t $ \d -> do
          putMVar input (Just (B.pack ([1, 0, 15, 0, 1] ++ replicate 14 0)))
          timeout 1000000 (atomically (nextEvent d))
        got `shouldBe` Just (KeyDown (Key 0))
      it "stops the action when the deck is unplugged" $ do
        (t, _, input) <- fake 0
        r <- timeout 2000000 . try $ runDeck originalV2 t (\_ -> putMVar input Nothing >> threadDelay 10000000)
        case r of
          Just (Left (Disconnected _)) -> pure ()
          _ -> expectationFailure "expected Disconnected"
      it "refuses keys that are not there" $ do
        (t, _, _) <- fake 0
        runDeck mini t (\d -> clearKey d (Key 6)) `shouldThrow` (\(NoSuchKey k) -> k == Key 6)

-- On some models the Python library's brightness report is 33 bytes long, because
-- it assigns three bytes to a two-byte slice. The report is 32 bytes.
tidied :: String -> String
tidied r = case words r of
  ["f", "33", bytes] -> unwords ["f", "32", bytes]
  _ -> r

fixture :: FilePath -> FilePath
fixture = ("test/fixtures/" <>)

render :: Report -> String
render r = unwords [kind, show (B.length b), concatMap (printf "%02x") (B.unpack (B.dropWhileEnd (== 0) b))]
  where (kind, b) = case r of { Output x -> ("o", x); Feature x -> ("f", x) }

perform :: Spec -> String -> [Report]
perform spec what = case words (map (\c -> if c == ',' then ' ' else c) what) of
  ["brightness", n] -> brightness spec (read n)
  ["reset", _]      -> resetDeck spec
  ["stream", _]     -> resetKeyStream spec
  ["image", k, n]   -> keyImage spec (Key (read k)) (B.pack [fromIntegral (i * 7 `mod` 251 + 1) | i <- [0 .. read n - 1 :: Int]])
  _                 -> error what

rgb :: FilePath -> IO (Image PixelRGB8)
rgb f = readImage (fixture f) >>= either fail (pure . convertRGB8)

same :: Image PixelRGB8 -> Image PixelRGB8 -> Expectation
same a b = unless (imageWidth a == imageWidth b && imageData a == imageData b) $ expectationFailure "pictures differ"

-- Colour under full transparency is meaningless, so it may differ.
alphaSame :: Image PixelRGBA8 -> Image PixelRGBA8 -> Expectation
alphaSame a b = [(x, y, p, q) | y <- [0 .. imageHeight b - 1], x <- [0 .. imageWidth b - 1]
                , let { p = pixelAt a x y; q = pixelAt b x y }, vis p /= vis q] `shouldBe` []
  where vis p@(PixelRGBA8 _ _ _ o) = if o == 0 then PixelRGBA8 0 0 0 0 else p

-- | A deck that records what it is sent, taking a while over each write.
-- Putting Nothing in its input unplugs it.
fake :: Int -> IO (Transport, IORef [ByteString], MVar (Maybe ByteString))
fake micros = do
  sent  <- newIORef []
  input <- newEmptyMVar
  pure ( Transport
    { writeOutput  = \b -> threadDelay micros >> modifyIORef' sent (b :)
    , writeFeature = const (pure ())
    , readFeature  = \_ n -> pure (B.replicate n 0)
    , readInput    = timeout 20000 (takeMVar input) >>= \case
        Just Nothing  -> throwIO (Disconnected "read")
        Just (Just b) -> pure (Just b)
        Nothing       -> pure Nothing
    }, sent, input )

-- | Key and first image byte, in the order sent.
images :: [ByteString] -> [(Word8, Word8)]
images bs = [(B.index b 2, B.index b 8) | b <- reverse bs, B.index b 1 == 7]
