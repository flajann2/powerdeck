-- | Just enough of the zip format to write files that any program can open, and
-- to read those that any program makes, short of encryption and of files beyond
-- 4 GB.
module PowerDeck.Zip (zipped, unzipped, isZip) where

import Codec.Compression.Zlib.Internal qualified as Z
import Control.Monad
import Data.Array.Unboxed
import Data.Bits
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Builder qualified as BB
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.List (find, mapAccumL)
import Data.Text qualified as T
import Data.Text.Encoding (decodeLatin1, decodeUtf8', encodeUtf8)
import Data.Word

isZip :: ByteString -> Bool
isZip b = B.take 4 b == BC.pack "PK\3\4"

-- | Files by name, with @/@ between folders. Those marked are compressed.
-- Pictures are so already.
zipped :: [(FilePath, Bool, ByteString)] -> BL.ByteString
zipped files = BB.toLazyByteString (foldMap fst entries <> foldMap snd entries <> end)
  where
    (size, entries) = mapAccumL entry 0 files
    directory = built (foldMap snd entries)
    built = fromIntegral . BL.length . BB.toLazyByteString
    end = BB.string7 "PK\5\6" <> w16 0 <> w16 0 <> w16 count <> w16 count <> w32 directory <> w32 size <> w16 0
    count = length files

    entry at (name, small, bytes) =
      (at + built local + B.length body, (local <> BB.byteString body, central))
      where
        name' = encodeUtf8 (T.pack name)
        body = if small then BL.toStrict (Z.compress Z.rawFormat Z.defaultCompressParams (BL.fromStrict bytes)) else bytes
        -- Version 2.0, names in UTF-8, how it is packed, and 1 January 1980.
        common = w16 20 <> w16 0x0800 <> w16 (if small then 8 else 0) <> w16 0 <> w16 0x21
          <> BB.word32LE (crc32 bytes) <> w32 (B.length body) <> w32 (B.length bytes) <> w16 (B.length name') <> w16 0
        local = BB.string7 "PK\3\4" <> common <> BB.byteString name'
        central = BB.string7 "PK\1\2" <> w16 20 <> common <> w16 0 <> w16 0 <> w16 0 <> w32 0 <> w32 at <> BB.byteString name'

    w16, w32 :: Int -> BB.Builder
    w16 = BB.word16LE . fromIntegral
    w32 = BB.word32LE . fromIntegral

-- | The files in it, each to be unpacked when wanted, which fails if it is
-- damaged, or more than it says.
unzipped :: ByteString -> Either String [(FilePath, Int, Either String ByteString)]
unzipped whole = do
  -- At the end, but for a comment of any length.
  let candidates = [i | i <- [B.length whole - 22, B.length whole - 23 .. max 0 (B.length whole - 22 - 65535)], i >= 0
                      , B.take 4 (B.drop i whole) == BC.pack "PK\5\6"]
  at <- maybe (Left "not a whole zip file") Right (find (const True) candidates)
  count <- w16 (at + 10)
  start <- w32 (at + 16)
  when (count == 0xffff || start == 0xffffffff) $ Left "a zip file of a kind I cannot read"
  go count start
  where
    go :: Int -> Int -> Either String [(FilePath, Int, Either String ByteString)]
    go 0 _ = Right []
    go n at = do
      unless (B.take 4 (B.drop at whole) == BC.pack "PK\1\2") $ Left "a damaged zip file"
      flags <- w16 (at + 8)
      method <- w16 (at + 10)
      crc <- w32 (at + 16)
      packed <- w32 (at + 20)
      size <- w32 (at + 24)
      nameLength <- w16 (at + 28)
      extra <- w16 (at + 30)
      comment <- w16 (at + 32)
      local <- w32 (at + 42)
      let raw = B.take nameLength (B.drop (at + 46) whole)
          name = T.unpack (either (const (decodeLatin1 raw)) id (decodeUtf8' raw))
          content = do
            when (testBit flags 0) $ Left "it is encrypted"
            unless (B.take 4 (B.drop local whole) == BC.pack "PK\3\4") $ Left "it is damaged"
            skip <- (+) <$> w16 (local + 26) <*> w16 (local + 28)
            let body = B.take packed (B.drop (local + 30 + skip) whole)
            when (B.length body /= packed) $ Left "it is cut short"
            bytes <- case method of
              0 -> Right body
              8 -> inflate size body
              _ -> Left "it is packed in a way I do not know"
            when (B.length bytes /= size || fromIntegral (crc32 bytes) /= crc) $ Left "it is damaged"
            Right bytes
      ((name, size, content) :) <$> go (n - 1) (at + 46 + nameLength + extra + comment)

    w16, w32 :: Int -> Either String Int
    w16 = number 2
    w32 = number 4
    number k at | at < 0 || at + k > B.length whole = Left "a damaged zip file"
                | otherwise = Right (B.foldr' (\w n -> n * 256 + fromIntegral w) 0 (B.take k (B.drop at whole)))

-- | Never makes more than one block beyond what there should be.
inflate :: Int -> ByteString -> Either String ByteString
inflate size body = go 0 [] (BL.toChunks unpacked)
  where
    -- Errors come in place, as an empty end that leaves it too short.
    unpacked = Z.foldDecompressStreamWithInput (\chunk rest -> BL.fromStrict chunk <> rest) (const BL.empty) (const BL.empty)
      (Z.decompressST Z.rawFormat Z.defaultDecompressParams) (BL.fromStrict body)
    go got so = \case
      [] -> if got == size then Right (B.concat (reverse so)) else Left "it is damaged"
      chunk : rest | got + B.length chunk > size -> Left "it is larger than it says"
                   | otherwise -> go (got + B.length chunk) (chunk : so) rest

crc32 :: ByteString -> Word32
crc32 = complement . B.foldl' (\c b -> (table ! (fromIntegral c `xor` b)) `xor` (c `shiftR` 8)) 0xffffffff

table :: UArray Word8 Word32
table = listArray (0, 255) [iterate step n !! 8 | n <- [0 .. 255]]
  where step c = if testBit c 0 then 0xedb88320 `xor` (c `shiftR` 1) else c `shiftR` 1
