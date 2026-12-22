{-# LANGUAGE CApiFFI #-}
-- | Finding and opening real decks, through hidapi.
module PowerDeck.HID
  ( Found (..)
  , HIDError (..)
  , findDecks
  , withTransport
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (Exception (..), bracket, catch, throwIO)
import Control.Monad (when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Internal qualified as BI
import Data.ByteString.Unsafe qualified as BU
import Foreign
import Foreign.C

import PowerDeck.Model
import PowerDeck.Transport

#include <hidapi.h>

data HidDevice
data HidInfo

foreign import capi safe "hidapi.h hid_enumerate"
  c_enumerate :: CUShort -> CUShort -> IO (Ptr HidInfo)
foreign import capi unsafe "hidapi.h hid_free_enumeration"
  c_freeEnumeration :: Ptr HidInfo -> IO ()
foreign import capi safe "hidapi.h hid_open_path"
  c_open :: CString -> IO (Ptr HidDevice)
foreign import capi safe "hidapi.h hid_close"
  c_close :: Ptr HidDevice -> IO ()
foreign import capi safe "hidapi.h hid_write"
  c_write :: Ptr HidDevice -> Ptr CUChar -> CSize -> IO CInt
foreign import capi safe "hidapi.h hid_send_feature_report"
  c_sendFeature :: Ptr HidDevice -> Ptr CUChar -> CSize -> IO CInt
foreign import capi safe "hidapi.h hid_get_feature_report"
  c_getFeature :: Ptr HidDevice -> Ptr CUChar -> CSize -> IO CInt
foreign import capi safe "hidapi.h hid_read_timeout"
  c_readTimeout :: Ptr HidDevice -> Ptr CUChar -> CSize -> CInt -> IO CInt

foreign import ccall unsafe "hid_error"   -- capi would object to the const
  c_error :: Ptr HidDevice -> IO (Ptr CWchar)

data HIDError
  = CannotOpen ByteString String
  | Refused String String   -- ^ Which operation failed, and hidapi's reason
  deriving Show

instance Exception HIDError where
  displayException = \case
    CannotOpen path why -> "Cannot open the deck at " <> show path <> " (" <> why
      <> "). If another Stream Deck program is running, quit it. Otherwise your system probably"
      <> " lacks the udev rule that lets you open the deck. How to add it:"
      <> " https://github.com/flajann2/powerdeck#if-the-deck-cannot-be-opened"
    Refused what why -> "The deck stopped responding: " <> what <> " failed (" <> why
      <> "). If it is still plugged in, unplug it, wait a moment and plug it back in. Decks can"
      <> " get stuck like this when a program using them is killed."

data Found = Found
  { foundPath   :: ByteString
  , foundSpec   :: Spec
  , foundSerial :: String
  } deriving (Eq, Show)

-- | Every attached deck that this library knows how to drive.
findDecks :: IO [Found]
findDecks = bracket (c_enumerate (fromIntegral vendorId) 0) c_freeEnumeration (go [])
  where
    go _ p | p == nullPtr = pure []
    go seen p = do
      path    <- B.packCString =<< #{peek struct hid_device_info, path} p
      product' <- #{peek struct hid_device_info, product_id} p :: IO Word16
      serialP <- #{peek struct hid_device_info, serial_number} p
      serial  <- if serialP == nullPtr then pure "" else peekCWString serialP
      rest    <- go (path : seen) =<< #{peek struct hid_device_info, next} p
      pure $ case specFor product' of
        Just spec | path `notElem` seen -> Found path spec serial : rest
        _ -> rest

withTransport :: Found -> (Transport -> IO a) -> IO a
withTransport found use = bracket open c_close (use . transport)
  where
    open = do
      h <- B.useAsCString (foundPath found) c_open
      when (h == nullPtr) $ throwIO . CannotOpen (foundPath found) =<< reason nullPtr
      pure h

transport :: Ptr HidDevice -> Transport
transport h = Transport
  { writeOutput  = out "write" c_write
  , writeFeature = patiently . out "feature write" c_sendFeature
  , readFeature  = \ident n -> do
      (b, got) <- BI.createUptoN' n $ \p -> do
        fillBytes p 0 n
        poke p (ident :: Word8)
        r <- c_getFeature h (castPtr p) (fromIntegral n)
        pure (max 0 (fromIntegral r), r)
      b <$ check "feature read" got
  , readInput = do
      (b, got) <- BI.createUptoN' 1024 $ \p -> do
        r <- c_readTimeout h (castPtr p) 1024 100
        pure (max 0 (fromIntegral r), r)
      check "read" got
      pure (if got == 0 then Nothing else Just b)
  }
  where
    out what f b = BU.unsafeUseAsCStringLen b $ \(p, n) ->
      check what =<< f h (castPtr p) (fromIntegral n)
    check what r = when (r < 0) $ throwIO . Refused what =<< reason h

-- | A deck that is busy can turn a feature report down, so ask again briefly.
patiently :: IO a -> IO a
patiently act = go (3 :: Int)
  where go n = act `catch` \case
          Refused _ _ | n > 1 -> threadDelay 50000 >> go (n - 1)
          e -> throwIO e

reason :: Ptr HidDevice -> IO String
reason h = do
  p <- c_error h
  why <- if p == nullPtr then pure "" else peekCWString p
  -- The libusb backend only ever says this, up to at least 0.15.
  pure (if null why || why == "hid_error is not implemented yet" then "no reason given" else why)
