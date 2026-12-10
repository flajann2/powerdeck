
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module StreamDeck where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.Word
import System.HIDAPI
import Control.Monad
import Control.Exception
import Data.Bits
import Foreign.Ptr
import Foreign.Marshal.Array
import Foreign.Storable

-- Stream Deck device information
streamDeckVendorId :: Word16
streamDeckVendorId = 0x0fd9

streamDeckProductIds :: [Word16]
streamDeckProductIds = [
    0x0060, -- Stream Deck (original)
    0x0063, -- Stream Deck Mini
    0x006c, -- Stream Deck XL
    0x006d  -- Stream Deck V2
  ]

-- Stream Deck configuration
data StreamDeckConfig = StreamDeckConfig
  { keyCount :: Int
  , imageSize :: Int
  , imageFormat :: ImageFormat
  , flipDescription :: FlipDescription
  } deriving (Show)

data ImageFormat = BMP | JPEG deriving (Show, Eq)

data FlipDescription = FlipDescription
  { horizontalFlip :: Bool
  , verticalFlip :: Bool
  } deriving (Show)

-- Get configuration for different Stream Deck models
getStreamDeckConfig :: Word16 -> StreamDeckConfig
getStreamDeckConfig productId = case productId of
  0x0060 -> StreamDeckConfig 15 72 BMP (FlipDescription True True)   -- Original
  0x0063 -> StreamDeckConfig 6  80 BMP (FlipDescription False True)  -- Mini
  0x006c -> StreamDeckConfig 32 96 JPEG (FlipDescription True True)  -- XL
  0x006d -> StreamDeckConfig 15 72 JPEG (FlipDescription True True)  -- V2
  _      -> StreamDeckConfig 15 72 BMP (FlipDescription True True)   -- Default

-- Stream Deck handle wrapper
data StreamDeck = StreamDeck
  { handle :: Device
  , config :: StreamDeckConfig
  , productId :: Word16
  }

-- Initialize Stream Deck connection
initStreamDeck :: IO (Maybe StreamDeck)
initStreamDeck = do
  result <- hidInit
  case result of
    0 -> findAndOpenStreamDeck
    _ -> do
      putStrLn "Failed to initialize HIDAPI"
      return Nothing

-- Find and open the first available Stream Deck
findAndOpenStreamDeck :: IO (Maybe StreamDeck)
findAndOpenStreamDeck = do
  devices <- hidEnumerate streamDeckVendorId 0
  case findStreamDeckDevice devices of
    Just (vendorId, productId, serialNumber, path) -> do
      putStrLn $ "Found Stream Deck: " ++ show productId
      device <- hidOpenPath path
      case device of
        Nothing -> return Nothing
        Just dev -> return $ Just $ StreamDeck dev (getStreamDeckConfig productId) productId
    Nothing -> do
      putStrLn "No Stream Deck devices found"
      return Nothing

-- Find Stream Deck device in the enumerated devices
findStreamDeckDevice :: [DeviceInfo] -> Maybe (Word16, Word16, Maybe String, String)
findStreamDeckDevice [] = Nothing
findStreamDeckDevice (dev:devs)
  | deviceInfoVendorId dev == streamDeckVendorId &&
    deviceInfoProductId dev `elem` streamDeckProductIds =
      Just (deviceInfoVendorId dev, deviceInfoProductId dev, 
            deviceInfoSerialNumber dev, deviceInfoPath dev)
  | otherwise = findStreamDeckDevice devs

-- Close Stream Deck connection
closeStreamDeck :: StreamDeck -> IO ()
closeStreamDeck StreamDeck{..} = do
  hidClose handle
  hidExit

-- Reset Stream Deck (clear all keys)
resetStreamDeck :: StreamDeck -> IO Bool
resetStreamDeck StreamDeck{..} = do
  let resetCommand = BS.pack [0x0B, 0x63, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]
  result <- hidSendFeatureReport handle resetCommand
  return $ result >= 0

-- Set brightness (0-100)
setBrightness :: StreamDeck -> Int -> IO Bool
setBrightness StreamDeck{..} brightness = do
  let clampedBrightness = max 0 (min 100 brightness)
      brightnessCommand = BS.pack [0x05, 0x55, 0xaa, 0xd1, 0x01, fromIntegral clampedBrightness, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]
  result <- hidSendFeatureReport handle brightnessCommand
  return $ result >= 0

-- Set key color (RGB)
setKeyColor :: StreamDeck -> Int -> Word8 -> Word8 -> Word8 -> IO Bool
setKeyColor streamDeck@StreamDeck{..} keyIndex r g b = do
  if keyIndex >= 0 && keyIndex < keyCount config
    then do
      let imageData = createSolidColorImage config r g b
      setKeyImage streamDeck keyIndex imageData
    else return False

-- Create a solid color image for the key
createSolidColorImage :: StreamDeckConfig -> Word8 -> Word8 -> Word8 -> BS.ByteString
createSolidColorImage StreamDeckConfig{..} r g b =
  let pixelCount = imageSize * imageSize
      pixel = case imageFormat of
        BMP -> BS.pack [b, g, r] -- BMP uses BGR format
        JPEG -> BS.pack [r, g, b] -- JPEG uses RGB format
      pixelData = BS.concat $ replicate pixelCount pixel
  in case imageFormat of
       BMP -> createBMPHeader imageSize imageSize `BS.append` pixelData
       JPEG -> pixelData -- For JPEG, you'd need a proper JPEG encoder

-- Create BMP header
createBMPHeader :: Int -> Int -> BS.ByteString
createBMPHeader width height =
  let headerSize = 54
      imageSize = width * height * 3
      fileSize = headerSize + imageSize
  in BS.pack [
    -- BMP file header
    0x42, 0x4D, -- "BM" signature
    fromIntegral (fileSize .&. 0xFF),
    fromIntegral ((fileSize `shiftR` 8) .&. 0xFF),
    fromIntegral ((fileSize `shiftR` 16) .&. 0xFF),
    fromIntegral ((fileSize `shiftR` 24) .&. 0xFF),
    0x00, 0x00, 0x00, 0x00, -- Reserved
    0x36, 0x00, 0x00, 0x00, -- Offset to image data
    -- DIB header
    0x28, 0x00, 0x00, 0x00, -- Header size
    fromIntegral (width .&. 0xFF),
    fromIntegral ((width `shiftR` 8) .&. 0xFF),
    fromIntegral ((width `shiftR` 16) .&. 0xFF),
    fromIntegral ((width `shiftR` 24) .&. 0xFF),
    fromIntegral (height .&. 0xFF),
    fromIntegral ((height `shiftR` 8) .&. 0xFF),
    fromIntegral ((height `shiftR` 16) .&. 0xFF),
    fromIntegral ((height `shiftR` 24) .&. 0xFF),
    0x01, 0x00, -- Planes
    0x18, 0x00, -- Bits per pixel (24)
    0x00, 0x00, 0x00, 0x00, -- Compression
    fromIntegral (imageSize .&. 0xFF),
    fromIntegral ((imageSize `shiftR` 8) .&. 0xFF),
    fromIntegral ((imageSize `shiftR` 16) .&. 0xFF),
    fromIntegral ((imageSize `shiftR` 24) .&. 0xFF),
    0x00, 0x00, 0x00, 0x00, -- X pixels per meter
    0x00, 0x00, 0x00, 0x00, -- Y pixels per meter
    0x00, 0x00, 0x00, 0x00, -- Colors used
    0x00, 0x00, 0x00, 0x00  -- Important colors
  ]

-- Set key image from raw image data
setKeyImage :: StreamDeck -> Int -> BS.ByteString -> IO Bool
setKeyImage StreamDeck{..} keyIndex imageData = do
  if keyIndex >= 0 && keyIndex < keyCount config
    then do
      -- For Stream Deck V1, we need to send the image in chunks
      case productId of
        0x0060 -> setKeyImageV1 handle keyIndex imageData -- Original Stream Deck
        0x0063 -> setKeyImageV1 handle keyIndex imageData -- Mini
        _ -> setKeyImageV2 handle keyIndex imageData       -- V2 and XL
    else return False

-- Set key image for Stream Deck V1 (original and mini)
setKeyImageV1 :: Device -> Int -> BS.ByteString -> IO Bool
setKeyImageV1 device keyIndex imageData = do
  let chunks = chunkImage imageData 7749 -- Max payload size for V1
  results <- mapM (sendImageChunk device keyIndex) (zip [0..] chunks)
  return $ all (>= 0) results

-- Set key image for Stream Deck V2 and XL
setKeyImageV2 :: Device -> Int -> BS.ByteString -> IO Bool
setKeyImageV2 device keyIndex imageData = do
  let chunks = chunkImage imageData 1024 -- Max payload size for V2
  results <- mapM (sendImageChunkV2 device keyIndex) (zip [0..] chunks)
  return $ all (>= 0) results

-- Chunk image data
chunkImage :: BS.ByteString -> Int -> [BS.ByteString]
chunkImage bs chunkSize
  | BS.null bs = []
  | otherwise = 
      let (chunk, rest) = BS.splitAt chunkSize bs
      in chunk : chunkImage rest chunkSize

-- Send image chunk for V1
sendImageChunk :: Device -> Int -> (Int, BS.ByteString) -> IO Int
sendImageChunk device keyIndex (chunkIndex, chunk) = do
  let header = BS.pack [0x02, 0x01, fromIntegral chunkIndex, 0x00, 
                       if BS.length chunk < 7749 then 1 else 0, -- Last chunk flag
                       fromIntegral keyIndex, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]
      packet = header `BS.append` chunk
      paddedPacket = BS.take 8192 (packet `BS.append` BS.replicate 8192 0)
  hidWrite device paddedPacket

-- Send image chunk for V2
sendImageChunkV2 :: Device -> Int -> (Int, BS.ByteString) -> IO Int
sendImageChunkV2 device keyIndex (chunkIndex, chunk) = do
  let header = BS.pack [0x02, 0x07, fromIntegral keyIndex, 
                       if BS.length chunk < 1024 then 1 else 0, -- Last chunk flag
                       fromIntegral (BS.length chunk .&. 0xFF),
                       fromIntegral ((BS.length chunk `shiftR` 8) .&. 0xFF),
                       fromIntegral (chunkIndex .&. 0xFF),
                       fromIntegral ((chunkIndex `shiftR` 8) .&. 0xFF)]
      packet = header `BS.append` chunk
      paddedPacket = BS.take 1024 (packet `BS.append` BS.replicate 1024 0)
  hidWrite device paddedPacket

-- Read key states
readKeys :: StreamDeck -> IO (Maybe [Bool])
readKeys StreamDeck{..} = do
  result <- hidRead handle 32 -- Read up to 32 bytes with timeout
  case result of
    Just bs | BS.length bs >= 4 -> do
      let keyStates = parseKeyStates (keyCount config) bs
      return $ Just keyStates
    _ -> return Nothing

-- Parse key states from raw data
parseKeyStates :: Int -> BS.ByteString -> [Bool]
parseKeyStates keyCount bs =
  let bytes = BS.unpack bs
      keyBytes = drop 4 bytes -- Skip header
  in map (/= 0) (take keyCount keyBytes)

-- Example usage function
exampleUsage :: IO ()
exampleUsage = do
  putStrLn "Initializing Stream Deck..."
  maybeStreamDeck <- initStreamDeck
  case maybeStreamDeck of
    Nothing -> putStrLn "Failed to initialize Stream Deck"
    Just streamDeck -> do
      putStrLn "Stream Deck initialized successfully!"
      
      -- Reset the device
      _ <- resetStreamDeck streamDeck
      
      -- Set brightness to 50%
      _ <- setBrightness streamDeck 50
      
      -- Set some keys to different colors
      _ <- setKeyColor streamDeck 0 255 0 0   -- Red
      _ <- setKeyColor streamDeck 1 0 255 0   -- Green  
      _ <- setKeyColor streamDeck 2 0 0 255   -- Blue
      
      putStrLn "Press keys on the Stream Deck (Ctrl+C to exit)..."
      
      -- Read key states in a loop
      forever $ do
        maybeKeys <- readKeys streamDeck
        case maybeKeys of
          Just keys -> do
            let pressedKeys = [i | (i, pressed) <- zip [0..] keys, pressed]
            unless (null pressedKeys) $
              putStrLn $ "Pressed keys: " ++ show pressedKeys
          Nothing -> return ()
      
      -- Clean up
      closeStreamDeck streamDeck
