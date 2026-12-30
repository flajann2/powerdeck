-- | Pictures already scaled for a key, kept on disk so that the next start does
-- not have to do it again. Losing any of it costs only time, so nothing here
-- ever fails: what cannot be read or written is simply not there.
module PowerDeck.Image.Cache
  ( Source
  , source
  , Stamp
  , stamp
  , recall
  , keep
  , tidy
  , cacheFolder
  ) where

import Codec.Compression.Zlib qualified as Z
import Codec.Compression.Zlib.Internal (DecompressError)
import Codec.Picture
import Control.Exception
import Control.Monad
import Data.Bits
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Builder qualified as BB
import Data.ByteString.Internal qualified as BI
import Data.ByteString.Lazy qualified as BL
import Data.List (sortOn)
import Data.List.NonEmpty qualified as NE
import Data.Ord (Down (..))
import Data.Time.Clock
import Data.Vector.Storable qualified as V
import Data.Word (Word64)
import System.Directory
import System.FilePath (takeExtension, (<.>), (</>))
import System.IO (hClose, openBinaryTempFile)
import System.Posix.Files (fileID, fileSize, getFileStatus, modificationTimeHiRes, statusChangeTimeHiRes)
import Text.Printf (printf)

import PowerDeck.Image

-- | All that decides how a picture turns out: the file as it is now, the
-- background, and the size.
data Source = Source { place :: ByteString, said :: ByteString, side :: Int }

-- | Differs whenever a file has been written to or replaced, even by one of the
-- same size and date.
type Stamp = String

-- | Nothing if there is no such file.
stamp :: FilePath -> IO (Maybe Stamp)
stamp path = quietly $ do
  s <- getFileStatus path
  pure (show (fileID s, fileSize s, modificationTimeHiRes s, statusChangeTimeHiRes s))

-- | Bump this when the same file should give another result.
format :: String
format = "powerdeck picture 1"

cacheFolder :: IO FilePath
cacheFolder = (</> "pictures") <$> getXdgDirectory XdgCache "powerdeck"

-- | Nothing if there is no such file.
source :: FilePath -> PixelRGB8 -> Int -> IO (Maybe Source)
source path (PixelRGB8 r g b) n = fmap named <$> stamp path
  where
    named t = Source (bytes what) (bytes (show (what, t))) n
    what = show (format, path, (r, g, b), n)
    bytes = BL.toStrict . BB.toLazyByteString . BB.stringUtf8

-- | The same after the picture has changed, so that the new one replaces the old.
-- FNV-1a: it only has to spread, as the file says itself what it is of.
name :: Source -> FilePath
name s = printf "%016x" (B.foldl' (\h b -> (h `xor` fromIntegral b) * 1099511628211) 14695981039346656037 (place s) :: Word64) <.> "film"

recall :: Source -> IO (Maybe (Animation (Image PixelRGB8)))
recall s = fmap join . quietly $ do
  file <- (</> name s) <$> cacheFolder
  bytes <- B.readFile file
  case unpack s bytes of
    Nothing -> pure Nothing
    Just film -> do
      _ <- evaluate film
      -- So that tidying knows it is in use.
      Just film <$ quietly (getCurrentTime >>= setModificationTime file)

-- | Written under another name first, so that nobody sees half of one.
keep :: Source -> Animation (Image PixelRGB8) -> IO ()
keep s film = void . quietly $ do
  folder <- cacheFolder
  createDirectoryIfMissing True folder
  bracketOnError (openBinaryTempFile folder "new.part") (\(part, h) -> hClose h >> removeFile part) $ \(part, h) -> do
    BL.hPut h (pack s film)
    hClose h
    renameFile part (folder </> name s)

-- | Removes what has not been used for 60 days, and the longest unused beyond
-- 500 MB.
tidy :: IO ()
tidy = void . quietly $ do
  folder <- cacheFolder
  now <- getCurrentTime
  files <- listDirectory folder
  known <- forM [folder </> f | f <- files, takeExtension f `elem` [".film", ".part"]] $ \f ->
    (,,) f <$> getModificationTime f <*> getFileSize f
  let newest = sortOn (\(_, t, _) -> Down t) known
      upTo = drop 1 (scanl (\n (_, _, size) -> n + size) 0 newest)
      stale (f, t, _) total = age > 60 * nominalDay || total > 500 * 1000 * 1000 || (takeExtension f /= ".film" && age > 3600)
        where age = diffUTCTime now t
  forM_ (zip newest upTo) $ \(x@(f, _, _), total) -> when (stale x total) $ void (quietly (removeFile f))

-- | Not being able to is as good as not having it. Being told to stop is not
-- caught.
quietly :: IO a -> IO (Maybe a)
quietly act = (Just <$> act) `catches`
  [ Handler (\e -> const (pure Nothing) (e :: IOException))
  , Handler (\e -> const (pure Nothing) (e :: DecompressError)) ]

-- The file: what it is of, then how it plays, then the frames, compressed.

pack :: Source -> Animation (Image PixelRGB8) -> BL.ByteString
pack s (Animation l fs) = BB.toLazyByteString (sized (said s) <> number (case l of { Forever -> 0; Times n -> max 1 n })
    <> number (length fs) <> foldMap (number . frameMillis) fs) <> Z.compressWith fast (BL.fromChunks (map pixels (NE.toList fs)))
  where
    fast = Z.defaultCompressParams { Z.compressLevel = Z.bestSpeed }
    sized b = number (B.length b) <> BB.byteString b
    number = BB.word32LE . fromIntegral
    pixels f = let (p, n) = V.unsafeToForeignPtr0 (imageData (frameShown f)) in BI.BS p n

unpack :: Source -> ByteString -> Maybe (Animation (Image PixelRGB8))
unpack s bytes = do
  (is, a) <- sized bytes
  guard (is == said s)
  (plays, b) <- number a
  (count, c) <- number b
  guard (count > 0 && count <= B.length c `div` 4)
  let (times, packed) = B.splitAt (4 * count) c
      one = side s * side s * 3
  millis <- NE.nonEmpty =<< mapM (\i -> fst <$> number (B.drop (4 * i) times)) [0 .. count - 1]
  let raw = BL.toStrict (Z.decompress (BL.fromStrict packed))
      frame i ms = Frame ms (Image (side s) (side s) (slice (B.take one (B.drop (i * one) raw))))
  guard (B.length raw == one * count)
  Just (Animation (if plays == 0 then Forever else Times plays) (NE.zipWith frame (0 NE.:| [1 ..]) millis))
  where
    sized b = number b >>= \(n, rest) -> if n > B.length rest then Nothing else Just (B.splitAt n rest)
    number b
      | B.length b < 4 = Nothing
      | otherwise = Just (B.foldr' (\w n -> n * 256 + fromIntegral w) 0 (B.take 4 b), B.drop 4 b)
    slice (BI.BS p n) = V.unsafeFromForeignPtr0 p n
