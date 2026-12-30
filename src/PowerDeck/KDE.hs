-- | Typing in a Wayland session, and what else KWin, the compositor of KDE, can do
-- for us there. See @cbits/kde.c@.
module PowerDeck.KDE
  ( Typist
  , withTypist
  , canType
  , keyDown
  , keyUp
  , codeDown
  , codeUp
  , keyFor
  , keyNamed
  , Trouble (..)
  , kdeWatchable
  , watchKDE
  , openInKDE
  ) where

import Control.Concurrent (MVar, newMVar, putMVar, takeMVar, threadWaitRead)
import Control.Exception
import Control.Monad
import Data.ByteString qualified as B
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Word (Word32)
import Foreign (Ptr, nullPtr)
import Foreign.C
import System.IO.Unsafe (unsafePerformIO)
import System.Posix.Types (Fd (..))

data C_Typist
data C_Watcher
newtype Typist = Typist (Ptr C_Typist)

foreign import ccall safe "pd_typist_new" c_typist :: IO (Ptr C_Typist)
foreign import ccall safe "pd_typist_free" c_typistFree :: Ptr C_Typist -> IO ()
foreign import ccall safe "pd_typist_key" c_key :: Ptr C_Typist -> Word32 -> CInt -> IO CInt
foreign import ccall safe "pd_typist_ready" c_ready :: Ptr C_Typist -> IO CInt
foreign import ccall safe "pd_typist_code" c_code :: Ptr C_Typist -> Word32 -> CInt -> IO CInt
foreign import ccall unsafe "pd_typist_can" c_can :: Ptr C_Typist -> Word32 -> IO CInt
foreign import ccall unsafe "pd_symbol_named" c_named :: CString -> IO Word32
foreign import ccall unsafe "pd_symbol_for" c_for :: Word32 -> IO Word32
foreign import ccall safe "pd_watcher_new" c_watcher :: IO (Ptr C_Watcher)
foreign import ccall safe "pd_watcher_free" c_watcherFree :: Ptr C_Watcher -> IO ()
foreign import ccall unsafe "pd_watcher_fd" c_fd :: Ptr C_Watcher -> IO CInt
foreign import ccall safe "pd_watcher_read" c_read :: Ptr C_Watcher -> IO CInt
foreign import ccall unsafe "pd_watcher_nth" c_nth :: Ptr C_Watcher -> CInt -> IO CString
foreign import ccall unsafe "pd_watcher_app" c_app :: Ptr C_Watcher -> IO CString

-- | Presses the keys that a keyboard would, by number too, which is what games go
-- by. Nothing if this desktop has no way to, or does not let us. What is
-- needed for it is kept for the next time, since a game does not wait. If this is
-- cut short, whatever is still held is let go.
withTypist :: (Maybe Typist -> IO a) -> IO a
withTypist act = mask $ \restore -> do
  had <- takeMVar kept
  p <- (do
    good <- if had == nullPtr then pure False else (/= 0) <$> c_ready had
    if good then pure had else c_typistFree had >> c_typist) `onException` putMVar kept nullPtr
  a <- restore (act (if p == nullPtr then Nothing else Just (Typist p)))
    `onException` (c_typistFree p >> putMVar kept nullPtr)
  a <$ putMVar kept p

kept :: MVar (Ptr C_Typist)
kept = unsafePerformIO (newMVar nullPtr)
{-# NOINLINE kept #-}

-- | Whether some key gives this.
canType :: Typist -> Word32 -> IO Bool
canType (Typist p) k = (/= 0) <$> c_can p k

data Trouble = NotOnThisLayout | Gone
  deriving (Eq, Show)

keyDown, keyUp :: Typist -> Word32 -> IO (Maybe Trouble)
keyDown = stroke c_key 1
keyUp = stroke c_key 0

-- | A key by its number, as Linux counts them, whatever is on it.
codeDown, codeUp :: Typist -> Word32 -> IO (Maybe Trouble)
codeDown = stroke c_code 1
codeUp = stroke c_code 0

stroke :: (Ptr C_Typist -> Word32 -> CInt -> IO CInt) -> CInt -> Typist -> Word32 -> IO (Maybe Trouble)
stroke with way (Typist p) k = with p k way >>= \r -> pure (case r of { 0 -> Nothing; 1 -> Just NotOnThisLayout; _ -> Just Gone })

keyFor :: Char -> IO Word32
keyFor = c_for . fromIntegral . fromEnum

-- | By its XKB name. 0 if there is none.
keyNamed :: String -> IO Word32
keyNamed n = withCString n c_named

kdeWatchable :: IO Bool
kdeWatchable = bracket c_watcher c_watcherFree (pure . (/= nullPtr))

-- | The applications that have windows, on any virtual desktop.
openInKDE :: IO [Text]
openInKDE = bracket c_watcher c_watcherFree $ \p -> if p == nullPtr then pure [] else
  let go n = c_nth p n >>= \app -> if app == nullPtr then pure [] else
        (:) . decodeUtf8With lenientDecode <$> B.packCString app <*> go (n + 1)
  in go 0

-- | Tells of the application with the focus, now and after anything changes, or
-- an empty name if there is none.
-- Returns when KWin has gone.
watchKDE :: (Text -> IO ()) -> IO ()
watchKDE tell = bracket c_watcher c_watcherFree $ \p -> unless (p == nullPtr) $ do
  fd <- Fd <$> c_fd p
  let go = do
        app <- c_app p
        tell . decodeUtf8With lenientDecode =<< if app == nullPtr then pure B.empty else B.packCString app
        threadWaitRead fd
        well <- c_read p
        when (well >= 0) go
  go
