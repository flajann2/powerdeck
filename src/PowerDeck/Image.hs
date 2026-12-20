-- | From a picture file to bytes a deck can show.
--
-- WebP goes through libwebp; GIF, PNG, JPEG, BMP, TIFF, TGA and the rest
-- through JuicyPixels. Stills are just animations with one frame.
module PowerDeck.Image
  ( -- * Animations
    Animation (..)
  , Frame (..)
  , Loops (..)
  , still
    -- * Key art
  , KeyArt
  , Native (..)
  , loadKeyArt
  , keyArt
  , solid
    -- * The stages
  , decode
  , toNative
  , orient
  ) where

import Codec.Picture
import Codec.Picture.Gif (getDelaysGifImages)
import Codec.Picture.Jpg (encodeDirectJpegAtQualityWithMetadata)
import Codec.Picture.Metadata (mkDpiMetadata)
import Codec.Picture.Types (convertImage)
import Control.Exception (IOException, evaluate, try)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Maybe (fromMaybe)

import PowerDeck.Image.Resize
import PowerDeck.Image.WebP
import PowerDeck.Model

data Loops = Forever | Times Int
  deriving (Eq, Show)

data Frame a = Frame
  { frameMillis :: !Int
  , frameShown  :: !a
  } deriving (Eq, Show, Functor)

data Animation a = Animation
  { loops  :: Loops
  , frames :: NonEmpty (Frame a)
  } deriving (Eq, Show, Functor)

still :: a -> Animation a
still a = Animation (Times 1) (Frame 0 a :| [])

-- | Bytes in a particular deck's own format.
newtype Native = Native { nativeBytes :: ByteString }
  deriving newtype (Eq, Show)

type KeyArt = Animation Native

-- | Reads, scales and encodes a picture for the keys of a deck.
loadKeyArt :: Spec -> FilePath -> IO (Either String KeyArt)
loadKeyArt spec path = try (B.readFile path) >>= \case
  Left e  -> pure (Left (show (e :: IOException)))
  Right b -> first ((path <> ": ") <>) <$> keyArt spec b

keyArt :: Spec -> ByteString -> IO (Either String KeyArt)
keyArt spec = case keyPixels spec of
  Nothing   -> const (pure (Left (specName spec <> " has no key displays")))
  Just side -> decode (toNative spec . fitSquare (PixelRGB8 0 0 0) side)

-- | One colour across the whole key.
solid :: Spec -> PixelRGB8 -> KeyArt
solid spec colour = still . toNative spec $ generateImage (\_ _ -> colour) side side
  where side = fromMaybe 1 (keyPixels spec)

-- | Decodes any supported format, passing each full-size frame through a
-- function straight away so that only its result is kept.
decode :: (Image PixelRGBA8 -> a) -> ByteString -> IO (Either String (Animation a))
decode f bytes
  | isWebP bytes = (>>= fromWebP) <$> decodeWebP f bytes
  | isGif bytes  = traverse (traverseFrames (evaluate . f)) (animatedGif bytes)
  | otherwise    = traverse (fmap still . evaluate . f . convertRGBA8)
                     (first (const "not a picture in a format I can read") (decodeImage bytes))
  where
    fromWebP w = case webpFrames w of
      []       -> Left "WebP file without any frames"
      [(_, a)] -> Right (still a)
      (x : xs) -> Right (Animation (if webpLoops w == 0 then Forever else Times (webpLoops w))
                                   (timed <$> (x :| xs)))
    timed (ms, a) = Frame (sensible ms) a

-- 'Animation' is lazy in its list, so walk it in order and force as we go.
traverseFrames :: (a -> IO b) -> Animation a -> IO (Animation b)
traverseFrames g (Animation l fs) = Animation l <$> traverse one fs
  where one (Frame ms a) = Frame ms <$> g a

isGif :: ByteString -> Bool
isGif b = B.take 4 b == BC.pack "GIF8"

animatedGif :: ByteString -> Either String (Animation (Image PixelRGBA8))
animatedGif bytes = do
  images <- decodeGifImages bytes
  delays <- getDelaysGifImages bytes
  case map convertRGBA8 images of
    []     -> Left "GIF file without any frames"
    [i]    -> Right (still i)
    i : is -> Right (Animation (gifLoops bytes)
                (NE.zipWith (Frame . sensible . (* 10)) (padded delays) (i :| is)))
  where padded ds = NE.fromList (ds ++ repeat 10)

-- | The count lives in a Netscape extension, which JuicyPixels does not expose.
-- Without one the GIF plays once; the count is of repeats after the first.
gifLoops :: ByteString -> Loops
gifLoops bytes = case B.unpack (B.take 4 (B.drop 11 found)) of
  [3, 1, l, h] -> case fromIntegral l + 256 * fromIntegral h of
    0 -> Forever
    n -> Times (n + 1)
  _ -> Times 1
  where (_, found) = B.breakSubstring (BC.pack "NETSCAPE2.0") bytes

-- | Browsers show frames that ask for 10 ms or less for 100 ms, and files in
-- the wild depend on it.
sensible :: Int -> Int
sensible ms = if ms <= 10 then 100 else ms

-- | Turns the picture the way the deck's panel expects, and encodes it.
toNative :: Spec -> Image PixelRGB8 -> Native
toNative spec = Native . BL.toStrict . encode . orient spec
  where
    encode = case encoding spec of
      BMP  -> encodeBitmap
      -- The resolution is there only to make JuicyPixels write a JFIF header,
      -- which every JPEG known to work on a deck has.
      JPEG -> encodeDirectJpegAtQualityWithMetadata 95 (mkDpiMetadata 72)
                . (convertImage :: Image PixelRGB8 -> Image PixelYCbCr8)

orient :: Spec -> Image PixelRGB8 -> Image PixelRGB8
orient spec = flipped . turned
  where
    turned i
      | quarterTurn spec = generateImage (\x y -> pixelAt i (imageWidth i - 1 - y) x)
                                         (imageHeight i) (imageWidth i)
      | otherwise = i
    flipped i
      | flipX spec || flipY spec = generateImage
          (\x y -> pixelAt i (if flipX spec then imageWidth i - 1 - x else x)
                             (if flipY spec then imageHeight i - 1 - y else y))
          (imageWidth i) (imageHeight i)
      | otherwise = i
