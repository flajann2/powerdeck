-- | What KWin, the compositor of KDE, can do for us in a Wayland session. See
-- @cbits/kde.c@.
module PowerDeck.KDE
  ( Typist
  , withTypist
  , keyDown
  , keyUp
  , keyFor
  , keyNamed
  , Trouble (..)
  , kdeWatchable
  , watchKDE
  , openInKDE
  ) where

import Control.Concurrent (threadWaitRead)
import Control.Exception
import Control.Monad
import Data.ByteString qualified as B
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Word (Word32)
import Foreign (Ptr, nullPtr)
import Foreign.C
import System.Posix.Types (Fd (..))

data C_Typist
data C_Watcher
newtype Typist = Typist (Ptr C_Typist)

foreign import ccall safe "pd_typist_new" c_typist :: IO (Ptr C_Typist)
foreign import ccall safe "pd_typist_free" c_typistFree :: Ptr C_Typist -> IO ()
foreign import ccall safe "pd_typist_key" c_key :: Ptr C_Typist -> Word32 -> CInt -> IO CInt
foreign import ccall unsafe "pd_symbol_named" c_named :: CString -> IO Word32
foreign import ccall unsafe "pd_symbol_for" c_for :: Word32 -> IO Word32
foreign import ccall safe "pd_watcher_new" c_watcher :: IO (Ptr C_Watcher)
foreign import ccall safe "pd_watcher_free" c_watcherFree :: Ptr C_Watcher -> IO ()
foreign import ccall unsafe "pd_watcher_fd" c_fd :: Ptr C_Watcher -> IO CInt
foreign import ccall safe "pd_watcher_read" c_read :: Ptr C_Watcher -> IO CInt
foreign import ccall unsafe "pd_watcher_nth" c_nth :: Ptr C_Watcher -> CInt -> IO CString
foreign import ccall unsafe "pd_watcher_app" c_app :: Ptr C_Watcher -> IO CString

-- | Nothing if this is not KDE, or it does not let us. Whatever is still held at
-- the end is let go.
withTypist :: (Maybe Typist -> IO a) -> IO a
withTypist act = bracket c_typist c_typistFree $ \p -> act (if p == nullPtr then Nothing else Just (Typist p))

data Trouble = NotOnThisLayout | Gone
  deriving (Eq, Show)

keyDown, keyUp :: Typist -> Word32 -> IO (Maybe Trouble)
keyDown = stroke 1
keyUp = stroke 0

stroke :: CInt -> Typist -> Word32 -> IO (Maybe Trouble)
stroke way (Typist p) k = c_key p k way >>= \r -> pure (case r of { 0 -> Nothing; 1 -> Just NotOnThisLayout; _ -> Just Gone })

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
