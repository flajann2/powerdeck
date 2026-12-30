-- | Fits a picture onto a square key.
module PowerDeck.Image.Resize (fitSquare) where

import Codec.Picture
import Control.Exception (throw)
import Data.Vector.Storable qualified as V
import Data.Vector.Storable.Mutable qualified as MV
import Data.Word (Word8)
import Foreign.C (CInt (..))
import Foreign.Ptr (Ptr)
import GHC.IO.Exception (IOErrorType (ResourceExhausted), IOException (..))
import System.IO.Unsafe (unsafePerformIO)

foreign import ccall safe "pd_fit"
  c_fit :: Ptr Word8 -> CInt -> CInt -> CInt -> CInt -> CInt -> CInt -> CInt -> Ptr Word8 -> IO CInt

-- | Scales the picture to fit a square of the given side, keeping its
-- proportions, and centres it on a background colour.
--
-- A triangle filter, widened when shrinking, works on premultiplied alpha, so
-- large pictures do not alias and transparent edges do not pick up halos.
fitSquare :: PixelRGB8 -> Int -> Image PixelRGBA8 -> Image PixelRGB8
fitSquare bg@(PixelRGB8 r g b) side (Image w h from)
  | w <= 0 || h <= 0 || V.length from < w * h * 4 = generateImage (\_ _ -> bg) side side
  | dw == side && dh == side = scaledTo
  | otherwise = generateImage pixel side side
  where
    biggest = max w h
    scaled n = max 1 ((n * side * 2 + biggest) `div` (2 * biggest))
    (dw, dh) = (scaled w, scaled h)
    (ox, oy) = ((side - dw) `div` 2, (side - dh) `div` 2)

    pixel x y
      | dx < 0 || dy < 0 || dx >= dw || dy >= dh = bg
      | otherwise = pixelAt scaledTo dx dy
      where (dx, dy) = (x - ox, y - oy)

    scaledTo = unsafePerformIO $ do
      to <- MV.new (dw * dh * 3)
      ok <- V.unsafeWith from $ \p -> MV.unsafeWith to $ \q ->
        c_fit p (int w) (int h) (int dw) (int dh) (int r) (int g) (int b) q
      if ok == 0 then throw noMemory else Image dw dh <$> V.unsafeFreeze to
    int :: Integral n => n -> CInt
    int = fromIntegral
    noMemory = IOError Nothing ResourceExhausted "fitSquare" "no memory to scale a picture" Nothing Nothing
