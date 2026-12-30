{-# LANGUAGE OverloadedStrings #-}
-- | Pages to take elsewhere, with their pictures: a @.powerdeck@ file. Inside it is a
-- zip file with @pages.json@, written like PowerDeck's settings, and a folder of icons.
--
-- Pages can run any command, so nothing here is put in place before someone has
-- had a chance to look: see 'doings'.
module PowerDeck.Bundle
  ( -- * Making one
    bundled
  , onlyPage
    -- * Opening one
  , Bundle (..)
  , openPages
  , unpackPictures
    -- * What pages can do
  , Doing (..)
  , doings
  , plainly
  ) where

import Control.Exception (IOException, try)
import Control.Monad
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as BL
import Data.Char
import Data.List (find, isPrefixOf, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set qualified as S
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory
import System.FilePath
import Text.Printf (printf)

import PowerDeck.Layout
import PowerDeck.Model (Key (..))
import PowerDeck.Settings
import PowerDeck.Zip

-- Pictures --------------------------------------------------------------------

pictures :: Settings -> [FilePath]
pictures s = S.toList (S.fromList [ i | l <- M.elems s, p <- M.elems (pages l), b <- M.elems p, f <- M.elems (faces b), Just i <- [icon (look f)] ])

-- | Has every picture found somewhere else.
relocated :: (FilePath -> FilePath) -> Settings -> Settings
relocated to = M.map (\l -> l { pages = M.map (M.map (\b -> b { faces = M.map moved (faces b) })) (pages l) })
  where moved f = f { look = (look f) { icon = to <$> icon (look f) } }

-- | The zip file, and the pictures that could not be read. Those are still named
-- in it, as they are here.
bundled :: Settings -> IO (BL.ByteString, [FilePath])
bundled s = do
  found <- forM (pictures s) $ \path -> (,) path <$> (try (B.readFile path) :: IO (Either IOException ByteString))
  let there = [(path, bytes) | (path, Right bytes) <- found]
      named = M.fromList (zip (map fst there) (distinct (map (takeFileName . fst) there)))
      inside path = maybe path ("icons/" <>) (M.lookup path named)
      files = [ (inside path, map toLower (takeExtension path) `elem` [".svg", ".bmp", ".tga"], bytes) | (path, bytes) <- there ]
  pure ( zipped (("pages.json", True, encodeSettings (relocated inside s)) : files)
       , [path | (path, Left _) <- found] )

-- | One page of a deck, to share by itself, and how many of its keys led to other
-- pages. Those no longer do, as the others are not there. It is not for any deck in
-- particular, so it does not say which it comes from.
onlyPage :: Int -> Layout -> (Settings, Int)
onlyPage n l = (M.singleton "shared" blank
    { pages = M.map (M.map (\b -> b { faces = M.map stay (faces b) })) mine
    , pageNames = M.filterWithKey (\k _ -> k == n) (pageNames l)
    , pageApps = M.filterWithKey (\k _ -> k == n) (pageApps l)
    , firstPage = n }
  , length [() | p <- M.elems mine, b <- M.elems p, any (any away . actions) (faces b)])
  where
    mine = M.filterWithKey (\k _ -> k == n) (pages l)
    stay f = f { actions = filter (not . away) (actions f) }
    away = \case { GoTo m -> m /= n; _ -> False }

-- | Numbers those that would be the same, to someone who ignores case too.
distinct :: [FilePath] -> [FilePath]
distinct = go S.empty
  where
    go _ [] = []
    go used (n : ns) = free : go (S.insert (map toLower free) used) ns
      where free = fromMaybe n (find ((`S.notMember` used) . map toLower)
                     (n : [dropExtension n <> "-" <> show i <> takeExtension n | i <- [2 :: Int ..]]))

data Bundle = Bundle
  { bundlePages    :: Settings                 -- ^ Pictures in the bundle are named as they are in it
  , bundlePictures :: Map FilePath ByteString  -- ^ Those that are used, by those names
  } deriving (Eq, Show)

-- | Reads a bundle, or a file of settings from PowerDeck or streamdeck-ui. It
-- only reads.
openPages :: FilePath -> IO (Either String Bundle)
openPages path = try (B.readFile path) >>= \case
  Left e -> pure (Left (show (e :: IOException)))
  Right bytes | isZip bytes -> pure (either (Left . ((takeFileName path <> ": ") <>)) Right (fromZip bytes))
              | otherwise -> fmap (`Bundle` M.empty) <$> loadFrom path

fromZip :: ByteString -> Either String Bundle
fromZip bytes = do
  files <- unzipped bytes
  -- Unpacked and packed again by hand, it may be all in one folder.
  let candidates = sortOn length [n | (n, _, _) <- files, takeFileName n == "pages.json"]
  top <- maybe (Left "there are no pages in it") Right (listToMaybe candidates)
  let folder = dropFileName' top
      content = M.fromList [(drop (length folder) n, (size, c)) | (n, size, c) <- files, folder `isPrefixOf` n]
      get n = maybe (Left (n <> " is missing")) (\(size, c) -> if size > 100 * 1000 * 1000 then Left (n <> " is too large")
                                                          else either (Left . ((n <> ": ") <>)) Right c) (M.lookup n content)
  settings <- get "pages.json" >>= decodeSettings
  let wanted = filter (`M.member` content) (pictures settings)
  forM_ wanted $ \n -> unless (map toLower (takeExtension n) `elem` kinds) $ Left (n <> " is not a picture")
  when (sum [size | n <- wanted, Just (size, _) <- [M.lookup n content]] > 1000 * 1000 * 1000) $ Left "its pictures are too large"
  got <- forM wanted $ \n -> (,) n <$> get n
  Right (Bundle settings (M.fromList got))
  where
    dropFileName' n = take (length n - length (takeFileName n)) n
    kinds = [".webp", ".gif", ".png", ".jpg", ".jpeg", ".svg", ".bmp", ".tif", ".tiff", ".tga"]

-- | Puts the pictures in a folder of their own under the one given, and gives the
-- pages as they are with that. Never replaces anything: if there is another
-- folder of that name, this one gets a number. Only the last part of each
-- picture's name is used, so none can end up elsewhere.
unpackPictures :: FilePath -> String -> Bundle -> IO Settings
unpackPictures under called (Bundle s ps)
  | M.null ps = pure s
  | otherwise = do
      let safe = distinct (map (tame . takeFileName) (M.keys ps))
          files = zip3 (M.keys ps) safe (M.elems ps)
          ready folder = and <$> forM files (\(_, n, bytes) -> do
            there <- doesFileExist (folder </> n)
            if there then (== bytes) <$> B.readFile (folder </> n) else pure True)
          free (f : fs) = doesPathExist f >>= \there -> if not there then pure f else
            doesDirectoryExist f >>= \isFolder -> (if isFolder then ready f else pure False) >>= \ok -> if ok then pure f else free fs
          free [] = pure under
      folder <- free [under </> (tame called <> n) | n <- "" : ["-" <> show i | i <- [2 :: Int ..]]]
      createDirectoryIfMissing True folder
      forM_ files $ \(_, n, bytes) -> replaceFile (folder </> n) bytes
      let now = M.fromList [(from, folder </> n) | (from, n, _) <- files]
      pure (relocated (\p -> M.findWithDefault p p now) s)
  where
    tame n = case dropWhile (== '.') (map (\c -> if isPrint c && c `notElem` ("/\\" :: String) then c else '_') n) of
      "" -> "pages"
      n' -> n'

-- What they do ----------------------------------------------------------------

-- | Something a key does outside of the deck.
data Doing = Doing
  { doingDeck  :: String
  , doingPage  :: Text
  , doingKey   :: Int            -- ^ From 1
  , doingState :: Maybe Int      -- ^ If it has several
  , doingWhat  :: Action         -- ^ 'Run', 'PressKeys', 'TypeText' or 'Tell'
  } deriving (Eq, Show)

-- | Everything that pages can do outside of the deck, in every state of every
-- key, also those not on show.
doings :: Settings -> [Doing]
doings s =
  [ Doing serial (pageTitle l n) (k + 1) (if M.size (faces b) > 1 then Just i else Nothing) a
  | (serial, l) <- M.toList s, (n, p) <- M.toList (pages l), (Key k, b) <- M.toList p, (i, f) <- M.toList (faces b)
  , a <- actions f, outside a ]
  where outside = \case { Run _ -> True; PressKeys _ -> True; TypeText _ -> True; Tell _ _ -> True; _ -> False }

-- | Text as it really is: nothing in it can hide the rest, turn it around or pass
-- for a new line.
plainly :: Text -> Text
plainly = T.concatMap $ \c -> case c of
  '\n' -> "⏎"
  '\t' -> "⇥"
  _ | isPrint c, generalCategory c `notElem` [Format, Space] || c == ' ' -> T.singleton c
    | otherwise -> T.pack (printf "\\u{%x}" (ord c))
