-- | The Stream Deck wire protocol, as pure functions from intent to reports
-- and from reports to events. No IO here, so all of it can be tested.
module PowerDeck.Protocol
  ( -- * Sending
    Report (..)
  , keyImage
  , brightness
  , resetDeck
  , resetKeyStream
    -- * Asking
  , Query (..)
  , serialQuery
  , firmwareQuery
  , answer
    -- * Receiving
  , Event (..)
  , Gesture (..)
  , Controls
  , released
  , step
  ) where

import Data.Bits (shiftL, shiftR, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.Word (Word8)

import PowerDeck.Model

data Report
  = Output ByteString
  | Feature ByteString
  deriving (Eq, Show)

pad :: Int -> ByteString -> ByteString
pad n b = b <> B.replicate (n - B.length b) 0

lo, hi :: Int -> Word8
lo = fromIntegral
hi = fromIntegral . (`shiftR` 8)

-- | Reports that put an already encoded image on a key.
keyImage :: Spec -> Key -> ByteString -> [Report]
keyImage spec key image = case wire spec of
  WireV1   -> pages 8191 (max 1 (B.length image `div` 2)) (bmpHeader 1)
  WireMini -> pages 1024 (1024 - 16) (bmpHeader 0)
  WireV2   -> pages 1024 (1024 - 8) $ \page final body ->
    [2, 7, k, final, lo (B.length body), hi (B.length body), lo page, hi page]
  where
    k = fromIntegral (physical spec key)
    bmpHeader first page final _ = [2, 1, lo (page + first), 0, final, k + 1] ++ replicate 10 0
    pages size room header =
      [ Output (pad size (B.pack (header page (if B.null rest then 1 else 0) body) <> body))
      | (page, (body, rest)) <- zip [0 ..] (chunks room image) ]

chunks :: Int -> ByteString -> [(ByteString, ByteString)]
chunks n b
  | B.null b  = []
  | otherwise = let c@(_, rest) = B.splitAt n b in c : chunks n rest

-- | The first generation counts each row from the right.
physical :: Spec -> Key -> Int
physical spec (Key k) = case wire spec of
  WireV1 -> let (r, c) = k `divMod` columns spec in r * columns spec + (columns spec - 1 - c)
  _      -> k

-- | Brightness as a percentage, clamped to 0-100.
brightness :: Spec -> Int -> [Report]
brightness spec percent
  | noDisplay spec = []
  -- The Python library sends one byte more than the report holds to all of
  -- these but the +. It is what is known to work, so it stays.
  | wire spec == WireV2 = [Feature (pad (if dials spec > 0 then 32 else 33) (B.pack [3, 8, p]))]
  | otherwise = [Feature (pad 17 (B.pack [5, 0x55, 0xaa, 0xd1, 1, p]))]
  where p = fromIntegral (max 0 (min 100 percent))

-- | Back to the standby logo.
resetDeck :: Spec -> [Report]
resetDeck spec
  | noDisplay spec = []
  | wire spec == WireV2 = [Feature (pad 32 (B.pack [3, 2]))]
  | otherwise = [Feature (pad 17 (B.pack [0x0b, 0x63]))]

-- | Abandons any half-sent image left behind by a program that died.
resetKeyStream :: Spec -> [Report]
resetKeyStream spec
  | noDisplay spec = []
  | otherwise = [Output (pad (if wire spec == WireV1 then 8191 else 1024) (B.pack [2]))]

noDisplay :: Spec -> Bool
noDisplay = (== Nothing) . keyPixels

-- | A feature report to ask for: its ID, length, and where the text starts.
data Query = Query { queryId :: Word8, queryLength :: Int, queryOffset :: Int }
  deriving (Eq, Show)

serialQuery, firmwareQuery :: Spec -> Query
serialQuery spec = case wire spec of
  WireV1   -> Query 3 17 5
  WireMini -> Query 3 32 5
  WireV2   -> Query 6 32 (if dials spec > 0 then 5 else 2)
firmwareQuery spec = case wire spec of
  WireV2 -> Query 5 32 (if dials spec > 0 then 5 else 6)
  _      -> Query 4 17 5

answer :: Query -> ByteString -> String
answer q = BC.unpack . BC.strip . B.takeWhile (/= 0) . B.drop (queryOffset q)

data Gesture = Tap | Hold | DragTo Int Int
  deriving (Eq, Show)

data Event
  = KeyDown Key
  | KeyUp Key
  | DialDown Int
  | DialUp Int
  | DialTurn Int Int          -- ^ Dial, then clicks; clockwise is positive
  | Touch Int Int Gesture     -- ^ Where on the touch strip, and what
  deriving (Eq, Show)

-- | What is currently held down.
data Controls = Controls { heldKeys :: [Bool], heldDials :: [Bool] }
  deriving (Eq, Show)

released :: Spec -> Controls
released s = Controls (replicate (keyCount s) False) (replicate (dials s) False)

-- | Decks report the state of every control; this finds what changed.
-- Reports that are too short or of an unknown kind change nothing.
step :: Spec -> Controls -> ByteString -> (Controls, [Event])
step spec now report = case (dials spec > 0, at 1, at 4) of
  (True, 2, gesture) | B.length report >= 10 -> (now, touch gesture)
  (True, 3, 0) | Just bs <- field 5 (dials spec) ->
    let new = map (/= 0) bs
    in (now { heldDials = new }, changes DialDown DialUp (heldDials now) new)
  (True, 3, 1) | Just bs <- field 5 (dials spec) ->
    (now, [DialTurn i (signed b) | (i, b) <- zip [0 ..] bs, b /= 0])
  (True, kind, _) | kind /= 0 -> (now, [])
  _ | Just bs <- field keysAt (keyCount spec) ->
      let new = [bs !! physical spec k /= 0 | k <- allKeys spec]
      in (now { heldKeys = new }, changes (KeyDown . Key) (KeyUp . Key) (heldKeys now) new)
    | otherwise -> (now, [])
  where
    keysAt = if wire spec == WireV2 then 4 else 1
    at i = if i < B.length report then B.index report i else 0
    field off n
      | B.length report >= off + n = Just (B.unpack (B.take n (B.drop off report)))
      | otherwise = Nothing
    word i = fromIntegral (at i) .|. (fromIntegral (at (i + 1)) `shiftL` 8) :: Int
    signed b = if b < 0x80 then fromIntegral b else fromIntegral b - 0x100
    touch = \case
      1 -> [Touch (word 6) (word 8) Tap]
      2 -> [Touch (word 6) (word 8) Hold]
      3 | B.length report >= 14 -> [Touch (word 6) (word 8) (DragTo (word 10) (word 12))]
      _ -> []
    changes down up old new =
      [if n then down i else up i | (i, o, n) <- zip3 [0 ..] old new, o /= n]
