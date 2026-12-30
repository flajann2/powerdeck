-- | From a picture file to bytes a deck can show.
--
-- WebP goes through libwebp and SVG through librsvg; GIF, PNG, JPEG, BMP, TIFF, TGA and the rest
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
  , drawLook
  , drawLookAt
  , letter
  , solid
    -- * The stages
  , decode
  , toNative
  , traverseFrames
  , orient
  ) where

import Codec.Picture
import Codec.Picture.Gif (getDelaysGifImages)
import Codec.Picture.Jpg (encodeDirectJpegAtQualityWithMetadata)
import Codec.Picture.Metadata (mkDpiMetadata)
import Codec.Picture.Types (convertImage, pixelMapXY)
import Control.Exception (IOException, evaluate, try)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Maybe (fromMaybe)

import System.IO.Error (isDoesNotExistError, isPermissionError, isUserError, ioeGetErrorString)
import System.Posix.Files (fileSize, getFileStatus, isRegularFile)

import PowerDeck.Image.Cairo
import PowerDeck.Image.Resize
import PowerDeck.Image.WebP
import PowerDeck.Layout (Look (..))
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
  Left e  -> pure (Left (unreadable path e))
  Right b -> first ((path <> ": ") <>) <$> keyArt spec b

keyArt :: Spec -> ByteString -> IO (Either String KeyArt)
keyArt spec = case keyPixels spec of
  Nothing   -> const (pure (Left (specName spec <> " has no key displays")))
  Just side -> decode side (toNative spec . fitSquare (PixelRGB8 0 0 0) side)

-- | Draws a button as it should look to someone holding the deck: background,
-- then picture, then label.
drawLook :: Int -> Look -> IO (Either String (Animation (Image PixelRGB8)))
drawLook = drawLookAt 1

-- | The same for screens sharper than the deck: everything this many times
-- larger, lettering included. The side is still the deck's own.
drawLookAt :: Int -> Int -> Look -> IO (Either String (Animation (Image PixelRGB8)))
drawLookAt scale deckSide l = do
  let side = scale * deckSide
  bare <- case icon l of
    Nothing   -> pure (Right (still (generateImage (\_ _ -> background l) side side)))
    Just path -> try (readPicture path) >>= \case
      Left e  -> pure (Left (unreadable path e))
      Right b -> first ((path <> ": ") <>) <$> decode side (fitSquare (background l) side) b
  traverse (letter scale deckSide l) bare

-- | Puts the label of a look on a picture drawn without it, and then fades it if it is
-- to be faded.
letter :: Int -> Int -> Look -> Animation (Image PixelRGB8) -> IO (Animation (Image PixelRGB8))
letter scale deckSide l film = dulled =<< case label l of
  Nothing -> pure film
  Just t  -> do
    written <- drawLabel scale (scale * deckSide) t
    traverseFrames (evaluate . over written) film
  where
    -- Only the first frame, as nothing is going on.
    dulled a | faded l = still <$> evaluate (pixelMap grey (frameShown (NE.head (frames a))))
             | otherwise = pure a
    grey (PixelRGB8 r g b) = PixelRGB8 n n n
      where n = fromIntegral (24 + (77 * int r + 150 * int g + 29 * int b) `div` 640)
            int = fromIntegral :: Pixel8 -> Int

-- | Settings may come from anyone, and so name anything: only files will do, not
-- devices, which can go on for ever.
readPicture :: FilePath -> IO ByteString
readPicture path = do
  s <- getFileStatus path
  if not (isRegularFile s) then ioError (userError (path <> " is not a file"))
    else if fileSize s > 200 * 1000 * 1000 then ioError (userError (path <> " is too large for a picture"))
    else B.readFile path

unreadable :: FilePath -> IOException -> String
unreadable path e
  | isDoesNotExistError e = "there is no file " <> path
  | isPermissionError e   = "not allowed to read " <> path
  | isUserError e         = ioeGetErrorString e
  | otherwise             = show e

-- | Lays one picture over another of the same size.
over :: Image PixelRGBA8 -> Image PixelRGB8 -> Image PixelRGB8
over top = pixelMapXY $ \x y (PixelRGB8 r g b) ->
  let PixelRGBA8 r' g' b' a = pixelAt top x y
      mix o n = fromIntegral ((fromIntegral n * alpha + fromIntegral o * (255 - alpha) + 127) `div` 255)
        where alpha = fromIntegral a :: Int
  in PixelRGB8 (mix r r') (mix g g') (mix b b')

-- | One colour across the whole key.
solid :: Spec -> PixelRGB8 -> KeyArt
solid spec colour = still . toNative spec $ generateImage (\_ _ -> colour) side side
  where side = fromMaybe 1 (keyPixels spec)

-- | Decodes any supported format, passing each full-size frame through a
-- function straight away so that only its result is kept. SVG has no size of its
-- own here, so it is drawn at the one given.
decode :: Int -> (Image PixelRGBA8 -> a) -> ByteString -> IO (Either String (Animation a))
decode side f bytes
  | isWebP bytes = (>>= fromWebP) <$> decodeWebP f bytes
  | isGif bytes  = traverse (traverseFrames (evaluate . f)) (animatedGif bytes)
  | isSvg bytes  = traverse (fmap still . evaluate . f) =<< drawSvg side bytes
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
