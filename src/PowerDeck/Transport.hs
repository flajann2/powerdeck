-- | How reports reach a deck. A record of functions, so that tests (and, later,
-- a virtual deck in the GUI) can stand in for the hardware.
module PowerDeck.Transport (Transport (..), send) where

import Data.ByteString (ByteString)
import Data.Word (Word8)

import PowerDeck.Protocol (Report (..))

data Transport = Transport
  { writeOutput  :: ByteString -> IO ()
  , writeFeature :: ByteString -> IO ()
  , readFeature  :: Word8 -> Int -> IO ByteString
  , readInput    :: IO (Maybe ByteString)
    -- ^ Waits a moment for a report; 'Nothing' if none came. Must return
    -- regularly, so that a reader can be stopped.
  }

send :: Transport -> Report -> IO ()
send t = \case
  Output b  -> writeOutput t b
  Feature b -> writeFeature t b
