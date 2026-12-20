-- | Fits a picture onto a square key.
module PowerDeck.Image.Resize (fitSquare) where

import Codec.Picture
import Data.Vector qualified as BV
import Data.Vector.Storable qualified as V
import Data.Vector.Unboxed qualified as U
import Data.Word (Word8)

-- | Scales the picture to fit a square of the given side, keeping its
-- proportions, and centres it on a background colour.
--
-- A triangle filter, widened when shrinking, works on premultiplied alpha, so
-- large pictures do not alias and transparent edges do not pick up halos.
fitSquare :: PixelRGB8 -> Int -> Image PixelRGBA8 -> Image PixelRGB8
fitSquare bg@(PixelRGB8 br bg' bb) side (Image w h src)
  | w <= 0 || h <= 0 = generateImage (\_ _ -> bg) side side
  | otherwise = generateImage pixel side side
  where
    biggest = max w h
    scaled n = max 1 ((n * side * 2 + biggest) `div` (2 * biggest))
    (dw, dh) = (scaled w, scaled h)
    (ox, oy) = ((side - dw) `div` 2, (side - dh) `div` 2)

    premultiplied :: U.Vector Float
    premultiplied = U.generate (w * h * 4) $ \i ->
      let v = fromIntegral (V.unsafeIndex src i)
          a = fromIntegral (V.unsafeIndex src (i - i `rem` 4 + 3)) / 255
      in if i `rem` 4 == 3 then a else v * a

    across = resample w dw (\x y -> (y * w + x) * 4) dw h (\x _ -> x) premultiplied
    result = resample h dh (\y x -> (y * dw + x) * 4) dw dh (\_ y -> y) across

    pixel x y
      | dx < 0 || dy < 0 || dx >= dw || dy >= dh = bg
      | otherwise = PixelRGB8 (over 0 br) (over 1 bg') (over 2 bb)
      where
        (dx, dy) = (x - ox, y - oy)
        at c = U.unsafeIndex result ((dy * dw + dx) * 4 + c)
        over c under = toByte (at c + (1 - at 3) * fromIntegral under)

toByte :: Float -> Word8
toByte v = truncate (max 0 (min 255 v) + 0.5)

-- | One pass of a separable filter. @place along other@ finds a source pixel.
resample
  :: Int -> Int -> (Int -> Int -> Int) -> Int -> Int -> (Int -> Int -> Int)
  -> U.Vector Float -> U.Vector Float
resample from to place outW outH along src = U.generate (outW * outH * 4) $ \i ->
  let (p, c) = i `quotRem` 4
      (y, x) = p `quotRem` outW
      a      = along x y
      other  = x + y - a
      (start, weights) = BV.unsafeIndex taps a
  in U.ifoldl' (\acc k weight ->
        acc + weight * U.unsafeIndex src (place (start + k) other + c)) 0 weights
  where
    scale   = fromIntegral from / fromIntegral to :: Float
    support = max 1 scale
    taps = BV.generate to $ \d ->
      let centre = (fromIntegral d + 0.5) * scale - 0.5
          first  = max 0 (ceiling (centre - support))
          final  = min (from - 1) (floor (centre + support))
          raw    = U.generate (final - first + 1) $ \k ->
                     max 0 (1 - abs (fromIntegral (first + k) - centre) / support)
          total  = U.sum raw
      in if total > 0 then (first, U.map (/ total) raw)
         else (max 0 (min (from - 1) (round centre)), U.singleton 1)
{-# INLINE resample #-}
