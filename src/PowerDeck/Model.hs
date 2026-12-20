-- | What each Stream Deck is, as plain data. Supporting a new deck that speaks
-- a known protocol means adding one 'Spec' and its product IDs.
module PowerDeck.Model
  ( Spec (..)
  , Wire (..)
  , Encoding (..)
  , Key (..)
  , keyCount
  , allKeys
  , imageKeys
  , vendorId
  , specFor
  , original, originalV2, mini, xl, neo, plus, pedal
  ) where

import Data.Word (Word16)

-- | A key, counted from 0 at the top left, left to right.
newtype Key = Key Int
  deriving newtype (Eq, Ord, Show)

-- | The report layouts in use across the product line.
data Wire
  = WireV1     -- ^ 2017 original: BMP in two 8 KB reports, columns mirrored
  | WireMini   -- ^ Mini: BMP in 1 KB reports
  | WireV2     -- ^ Everything newer: JPEG in 1 KB reports
  deriving (Eq, Show)

data Encoding = BMP | JPEG
  deriving (Eq, Show)

data Spec = Spec
  { specName    :: String
  , wire        :: Wire
  , columns     :: Int
  , rows        :: Int
  , touchKeys   :: Int          -- ^ Extra keys without a display (Neo)
  , dials       :: Int
  , keyPixels   :: Maybe Int    -- ^ Side of the square key image, if any
  , encoding    :: Encoding
  , quarterTurn :: Bool         -- ^ Rotate 90° counter-clockwise, before flipping
  , flipX       :: Bool
  , flipY       :: Bool
  } deriving (Eq, Show)

keyCount :: Spec -> Int
keyCount s = columns s * rows s + touchKeys s

allKeys :: Spec -> [Key]
allKeys s = Key <$> [0 .. keyCount s - 1]

-- | The keys that can show a picture.
imageKeys :: Spec -> [Key]
imageKeys s = case keyPixels s of
  Nothing -> []
  Just _  -> Key <$> [0 .. columns s * rows s - 1]

originalV2, original, mini, xl, neo, plus, pedal :: Spec
originalV2 = Spec
  { specName = "Stream Deck MK.2 / Original V2", wire = WireV2
  , columns = 5, rows = 3, touchKeys = 0, dials = 0
  , keyPixels = Just 72, encoding = JPEG
  , quarterTurn = False, flipX = True, flipY = True
  }
original = originalV2 { specName = "Stream Deck Original", wire = WireV1, encoding = BMP }
mini = Spec
  { specName = "Stream Deck Mini", wire = WireMini
  , columns = 3, rows = 2, touchKeys = 0, dials = 0
  , keyPixels = Just 80, encoding = BMP
  , quarterTurn = True, flipX = False, flipY = True
  }
xl   = originalV2 { specName = "Stream Deck XL", columns = 8, rows = 4, keyPixels = Just 96 }
neo  = originalV2 { specName = "Stream Deck Neo", columns = 4, rows = 2, touchKeys = 2, keyPixels = Just 96 }
plus = originalV2 { specName = "Stream Deck +", columns = 4, rows = 2, dials = 4
                  , keyPixels = Just 120, flipX = False, flipY = False }
pedal = originalV2 { specName = "Stream Deck Pedal", columns = 3, rows = 1, keyPixels = Nothing }

vendorId :: Word16
vendorId = 0x0fd9

specFor :: Word16 -> Maybe Spec
specFor = flip lookup
  [ (0x0060, original)
  , (0x006d, originalV2), (0x0080, originalV2), (0x00a5, originalV2), (0x00b9, originalV2)
  , (0x0063, mini), (0x0090, mini), (0x00b3, mini), (0x00b8, mini)
  , (0x006c, xl), (0x008f, xl), (0x00ba, xl)
  , (0x009a, neo)
  , (0x0084, plus)
  , (0x0086, pedal)
  ]
