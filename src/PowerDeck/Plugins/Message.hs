{-# LANGUAGE DeriveAnyClass #-}
-- | What PowerDeck and its plugins say to each other.
--
-- PowerDeck is the router and each plugin a dealer, both from Postillon. The
-- payload of every 'Data' is one of these, in CBOR: an array of the number of
-- the constructor, counted from 0, and then its fields. So only ever add
-- constructors at the end.
module PowerDeck.Plugins.Message
  ( Happened (..)
  , Wish (..)
  , pack
  , unpack
  , whereToMeet
  ) where

import Codec.Serialise (Serialise, deserialiseOrFail, serialise)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as BL
import Data.Text (Text)
import GHC.Generics (Generic)
import System.Environment (lookupEnv)

import Data.Flow.Zio.Common (Endpoint)

-- | From PowerDeck to every plugin.
data Happened
  = Pressed Text Int Text Int
    -- ^ Serial number, the page it was on, by number and by name, and the key. A
    -- page without a name is called @Page 2@ or the like, as in the window.
  | Released Text Int Text Int
    -- ^ The same as when it was pressed, whatever page is on show by now
  deriving stock (Eq, Show, Generic)
  deriving anyclass Serialise

-- | From a plugin to PowerDeck. An empty serial number means every deck.
data Wish
  = ShowPage Text Int        -- ^ Serial number and page
  | ShowState Text Int Int Int -- ^ Serial number, page, key and state
  deriving stock (Eq, Show, Generic)
  deriving anyclass Serialise

pack :: Serialise a => a -> ByteString
pack = BL.toStrict . serialise

unpack :: Serialise a => ByteString -> Either String a
unpack = first show . deserialiseOrFail . BL.fromStrict

-- | The endpoint, or 'Nothing' if there is to be none. It is a socket only you
-- can open, unless @POWERDECK_PLUGINS@ names another, or says @off@.
whereToMeet :: IO (Maybe Endpoint)
whereToMeet = lookupEnv "POWERDECK_PLUGINS" >>= \case
  Just "off"          -> pure Nothing
  Just e | e /= ""    -> pure (Just e)
  _ -> fmap (\dir -> "ipc://" <> dir <> "/powerdeck.sock") <$> lookupEnv "XDG_RUNTIME_DIR"
