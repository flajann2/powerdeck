{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE OverloadedStrings #-}
-- | What PowerDeck and its plugins say to each other.
--
-- PowerDeck is the router and each plugin a dealer, both from Postillon. The
-- payload of every 'Data' is one of these, in CBOR: an array of the number of
-- the constructor, counted from 0, and then its fields. So only ever add
-- constructors at the end. The records further down are written the same way, so
-- each begins with a 0.
--
-- Any plugin can follow the keys. A client is a plugin that also has pages of its own:
--
-- > client  Attach 1               PowerDeck  Decks 1 [..]
-- > client  Resume mark            PowerDeck  Welcome, or else SendPages
-- > client  Offer mark [..] [..]   PowerDeck  Welcome, or else Refused why
-- > client  StillHere, every second
--
-- The mark stands for all the client sends, so it has to differ whenever that does.
-- PowerDeck keeps the pages. While the client is away they are grey, and with the
-- same mark they come back to life without being sent again.
module PowerDeck.Plugins.Message
  ( Happened (..)
  , Wish (..)
    -- * Pages
  , DeckShape (..)
  , Sheet (..)
  , Pad (..)
  , Next (..)
  , PadFace (..)
  , Picture (..)
  , pad
  , padFace
  , protocolVersion
  , patience
    -- * On the wire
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

-- | From PowerDeck to a plugin.
data Happened
  = Pressed Text Int Text Int
    -- ^ Serial number, the page it was on, by number and by name, and the key. A
    -- page without a name is called @Page 2@ or the like, as in the window.
  | Released Text Int Text Int
    -- ^ The same as when it was pressed, whatever page is on show by now
  | Decks Int [DeckShape]
    -- ^ The version of all this that PowerDeck speaks, and the decks there are. Comes in
    -- answer to 'Attach', and again whenever the decks change. Answer with 'Resume'.
  | Welcome
    -- ^ Your pages are in place
  | SendPages
    -- ^ They are not, or not with that mark: send an 'Offer'
  | Refused Text
    -- ^ Why your last wish cannot be
  | WhoAreYou
    -- ^ PowerDeck has been restarted, or thought you had gone: 'Attach' again
  | CommandDown Text Text Int Int
    -- ^ A key of yours goes down: the command it has, the deck, the page and the key.
    -- These come instead of 'Pressed', and only to you.
  | CommandUp Text Text Int Int
    -- ^ And up again, always with what it said going down
  deriving stock (Eq, Show, Generic)
  deriving anyclass Serialise

-- | From a plugin to PowerDeck. An empty serial number means every deck.
data Wish
  = ShowPage Text Int        -- ^ Serial number and page
  | ShowState Text Int Int Int -- ^ Serial number, page, key and state
  | Attach Int
    -- ^ I have pages. With the 'protocolVersion' the client speaks.
  | Resume Text
    -- ^ The mark of what I would send
  | Offer Text [Sheet] [Picture]
    -- ^ The mark, all pages, and the pictures on them. This replaces what was sent
    -- before, and can be done at any time: only keys that differ are drawn again.
  | StillHere
    -- ^ For every second in which the client has nothing else to say
  | Leave
    -- ^ Goodbye. The pages stay, and go grey at once.
  | ShowSheet Text Text
    -- ^ Serial number, and a page of yours by the name you gave it
  | ShowFaceOf Text Text Int Int
    -- ^ Serial number, a page of yours, key and state
  deriving stock (Eq, Show, Generic)
  deriving anyclass Serialise

-- | A deck, as much as it takes to design a page for it.
data DeckShape = DeckShape
  { deckSerial  :: Text
  , deckColumns :: Int
  , deckRows    :: Int
  , deckPixels  :: Int    -- ^ Side of the picture on a key, 0 if it has none
  , deckHere    :: Bool   -- ^ Connected now. If not, the shape may be a guess.
  } deriving stock (Eq, Show, Generic)
    deriving anyclass Serialise

-- | A page of a client.
data Sheet = Sheet
  { sheetDeck  :: Text    -- ^ Serial number, or empty for every deck
  , sheetId    :: Text    -- ^ What you call it. The user does not see this.
  , sheetTitle :: Text
  , sheetPads  :: [Pad]
  } deriving stock (Eq, Show, Generic)
    deriving anyclass Serialise

-- | A key on it.
data Pad = Pad
  { padKey     :: Int       -- ^ From 0 at the top left
  , padCommand :: Text      -- ^ What to tell you when it is pressed, in words of your own. Empty for nothing.
  , padNext    :: Next      -- ^ What the deck does by itself
  , padShows   :: Int       -- ^ The state it starts in, from 1
  , padFaces   :: [PadFace] -- ^ One for each state
  } deriving stock (Eq, Show, Generic)
    deriving anyclass Serialise

-- | What a press changes on the deck, without waiting for the client.
data Next
  = Stay
  | NextFace        -- ^ The next state, and after the last the first
  | ToSheet Text    -- ^ Another page of yours
  | Home            -- ^ The first page that is not a client's
  deriving stock (Eq, Show, Generic)
  deriving anyclass Serialise

-- | Colours are as in CSS, such as @#ff8800@. Empty ones are white on black.
data PadFace = PadFace
  { padText    :: Text
  , padSize    :: Int     -- ^ Of the text, in pixels. 0 for the usual.
  , padInk     :: Text
  , padPaper   :: Text
  , padPicture :: Text    -- ^ The name of one of the pictures sent along, or empty
  } deriving stock (Eq, Show, Generic)
    deriving anyclass Serialise

-- | In any format that PowerDeck can show, animated ones too.
data Picture = Picture
  { pictureName  :: Text
  , pictureBytes :: ByteString
  } deriving stock (Eq, Show, Generic)
    deriving anyclass Serialise

-- | A key with one state that says its command and nothing else.
pad :: Int -> Text -> PadFace -> Pad
pad key command f = Pad key command Stay 1 [f]

-- | Only text.
padFace :: Text -> PadFace
padFace t = PadFace t 0 "" "" ""

protocolVersion :: Int
protocolVersion = 1

-- | A client or PowerDeck that has said nothing for this many seconds has gone.
patience :: Double
patience = 3.5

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
