{-# LANGUAGE CApiFFI #-}
-- | Still and animated WebP, through libwebp's animation decoder.
module PowerDeck.Image.WebP (WebP (..), isWebP, decodeWebP) where

import Codec.Picture (Image (..), PixelRGBA8)
import Control.Exception (bracket, evaluate)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Unsafe qualified as BU
import Data.Vector.Storable qualified as V
import Data.Vector.Storable.Mutable qualified as MV
import Foreign
import Foreign.C

data Decoder

foreign import ccall safe "sd_webp_open"
  c_open :: Ptr Word8 -> CSize -> Ptr Word32 -> IO (Ptr Decoder)
foreign import capi safe "webp/demux.h WebPAnimDecoderGetNext"
  c_next :: Ptr Decoder -> Ptr (Ptr Word8) -> Ptr CInt -> IO CInt
foreign import capi unsafe "webp/demux.h WebPAnimDecoderDelete"
  c_delete :: Ptr Decoder -> IO ()

data WebP a = WebP
  { webpLoops  :: Int          -- ^ 0 means for ever
  , webpFrames :: [(Int, a)]   -- ^ Milliseconds on screen, and the frame
  }

isWebP :: ByteString -> Bool
isWebP b = B.take 4 b == BC.pack "RIFF" && B.take 4 (B.drop 8 b) == BC.pack "WEBP"

-- | Decodes every frame, fully composited. Each is handed to the given function
-- and then dropped, so a long animation never sits in memory at full size.
decodeWebP :: forall a. (Image PixelRGBA8 -> a) -> ByteString -> IO (Either String (WebP a))
decodeWebP f bytes =
  BU.unsafeUseAsCStringLen bytes $ \(p, n) ->    -- the decoder borrows these
  allocaArray 4 $ \info ->
  bracket (c_open (castPtr p) (fromIntegral n) info) free' $ \dec ->
    if dec == nullPtr then pure (Left "not a valid WebP file") else do
      [w, h, loops, count] <- map fromIntegral <$> peekArray 4 info
      frames <- collect dec w h count 0
      pure $ case frames of
        Left e   -> Left e
        Right [] -> Left "WebP file without any frames"
        Right fs -> Right (WebP loops fs)
  where
    free' d = if d == nullPtr then pure () else c_delete d

    collect :: Ptr Decoder -> Int -> Int -> Int -> Int -> IO (Either String [(Int, a)])
    collect _ _ _ 0 _ = pure (Right [])
    collect dec w h left shownUntil =
      alloca $ \pixelsP -> alloca $ \untilP -> do
        ok <- c_next dec pixelsP untilP
        if ok == 0 then pure (Left "damaged WebP frame") else do
          pixels <- peek pixelsP
          until' <- fromIntegral <$> peek untilP
          let size = w * h * 4
          copy <- MV.unsafeNew size
          MV.unsafeWith copy $ \to -> copyBytes to pixels size
          frame <- evaluate . f . Image w h =<< V.unsafeFreeze copy
          fmap ((until' - shownUntil, frame) :) <$> collect dec w h (left - 1) until'
