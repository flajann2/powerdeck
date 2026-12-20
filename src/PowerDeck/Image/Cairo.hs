-- | Text labels and SVG pictures, through Pango and librsvg.
module PowerDeck.Image.Cairo
  ( Label (..)
  , Across (..)
  , Down (..)
  , drawLabel
  , isSvg
  , drawSvg
  , parseColour
  , fontFile
  ) where

import Codec.Picture (Image (..), PixelRGB8 (..), PixelRGBA8)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Unsafe qualified as BU
import Data.Text (Text)
import Data.Text.Encoding qualified as T
import Data.Text.Encoding.Error qualified as T
import Data.Vector.Storable qualified as V
import Data.Vector.Storable.Mutable qualified as MV
import Foreign
import Foreign.C
import System.IO.Unsafe (unsafePerformIO)

foreign import ccall safe "pd_svg"
  c_svg :: Ptr Word8 -> CSize -> CInt -> Ptr Word8 -> IO CInt
foreign import ccall unsafe "pd_colour"
  c_colour :: CString -> Ptr Word8 -> IO CInt
foreign import ccall safe "pd_text"
  c_text :: CString -> CString -> CInt -> Ptr Word8 -> CInt -> CInt -> CInt -> CInt -> Ptr Word8 -> IO CInt

foreign import ccall safe "pd_font_file"
  c_fontFile :: CString -> IO CString

data Across = AtLeft | Centred | AtRight
  deriving (Eq, Ord, Show, Enum)

data Down = Top | MiddleTop | Middle | MiddleBottom | Bottom
  deriving (Eq, Ord, Show, Enum)

data Label = Label
  { labelText   :: Text
  , labelFont   :: Text      -- ^ A font file, a family name, or empty for the default
  , labelPixels :: Int
  , labelColour :: PixelRGB8
  , labelAcross :: Across
  , labelDown   :: Down
  } deriving (Eq, Ord, Show)

-- | Draws a label on a transparent square, with its lettering so many times
-- larger than it asks for.
drawLabel :: Int -> Int -> Label -> IO (Image PixelRGBA8)
drawLabel scale side l =
  B.useAsCString (T.encodeUtf8 (labelText l)) $ \text ->
  B.useAsCString (T.encodeUtf8 (labelFont l)) $ \font ->
  withArray [r, g, b] $ \colour -> fmap snd . square side $
    c_text text font (int (scale * max 1 (labelPixels l))) colour
      (int (fromEnum (labelAcross l) - 1)) (int (fromEnum (labelDown l))) (int (4 * scale)) (int side)
  where
    PixelRGB8 r g b = labelColour l
    int = fromIntegral :: Int -> CInt

isSvg :: ByteString -> Bool
isSvg b = BC.pack "<svg" `B.isInfixOf` B.take 4096 b

-- | Draws an SVG to fit a square, keeping its proportions.
drawSvg :: Int -> ByteString -> IO (Either String (Image PixelRGBA8))
drawSvg side bytes = BU.unsafeUseAsCStringLen bytes $ \(p, n) -> do
  (ok, image) <- square side (c_svg (castPtr p) (fromIntegral n) (fromIntegral side))
  pure (if ok /= 0 then Right image else Left "not a valid SVG file")

square :: Int -> (Ptr Word8 -> IO CInt) -> IO (CInt, Image PixelRGBA8)
square side draw = do
  pixels <- MV.replicate (side * side * 4) 0
  ok <- MV.unsafeWith pixels draw
  (,) ok . Image side side <$> V.unsafeFreeze pixels

-- | @#rrggbb@, @#rgb@ or a CSS colour name.
parseColour :: Text -> Maybe PixelRGB8
parseColour t = unsafePerformIO $ B.useAsCString (T.encodeUtf8 t) $ \s ->
  allocaArray 3 $ \out -> do
    ok <- c_colour s out
    if ok == 0 then pure Nothing else
      (\case { [r, g, b] -> Just (PixelRGB8 r g b); _ -> Nothing }) <$> peekArray 3 out

-- | The file that holds a font, given by name.
fontFile :: Text -> IO (Maybe Text)
fontFile t = B.useAsCString (T.encodeUtf8 t) $ \s -> do
  p <- c_fontFile s
  if p == nullPtr then pure Nothing else
    Just . T.decodeUtf8With T.lenientDecode <$> B.packCString p <* free p
