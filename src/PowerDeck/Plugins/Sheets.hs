{-# LANGUAGE OverloadedStrings #-}
-- | Turns the pages that a client sends into pages of the deck.
module PowerDeck.Plugins.Sheets
  ( faulty
  , keepPictures
  , dropPictures
  , asPages
  ) where

import Control.Exception
import Control.Monad
import Data.Bits (xor)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Char (isAscii, isAlphaNum)
import Data.List qualified as L
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import Data.Set qualified as S
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Word (Word64)
import System.Directory
import System.FilePath ((</>), (<.>))
import Text.Printf (printf)

import PowerDeck.Image.Cairo
import PowerDeck.Layout
import PowerDeck.Model (Key (..))
import PowerDeck.Plugins.Message
import PowerDeck.Settings (replaceFile)

-- | What is wrong with an offer, if anything is. All of it is taken or none.
faulty :: [Sheet] -> [Picture] -> Maybe Text
faulty sheets pics = listToMaybe $ concat
  [ [ "there are no pages" | null sheets ]
  , [ "there are more than 100 pages" | length sheets > 100 ]
  , [ "two pages are called " <> quoted i | (_, i) <- twice [(sheetDeck s, sheetId s) | s <- sheets] ]
  , [ "two pictures are called " <> quoted n | n <- twice (map pictureName pics) ]
  , [ "the picture " <> quoted (pictureName p) <> " is larger than 20 MB" | p <- pics, B.length (pictureBytes p) > 20 * 1000 * 1000 ]
  , concatMap sheet sheets ]
  where
    named = S.fromList (map pictureName pics)
    twice xs = [x | x : _ : _ <- L.group (L.sort xs)]
    quoted t = "\"" <> t <> "\""
    sheet s = map (("page " <> quoted (sheetId s) <> ": ") <>) $
      [ "it needs a name" | T.null (sheetId s) ]
      <> [ "it has two of key " <> shown k | k <- twice (map padKey (sheetPads s)) ]
      <> concatMap (key s) (sheetPads s)
    -- A page for every deck can lead to those that are for every deck, and one for a
    -- certain deck to that deck's too.
    within s = [sheetId o | o <- sheets, T.null (sheetDeck o) || sheetDeck o == sheetDeck s]
    key s p = map (("key " <> shown (padKey p) <> ": ") <>) $
      [ "keys count from 0 to 255" | padKey p < 0 || padKey p > 255 ]
      <> [ "it needs a state" | null (padFaces p) ]
      <> [ "it has more than 100 states" | length (padFaces p) > 100 ]
      <> [ "there is no state " <> shown (padShows p) | padShows p < 1 || padShows p > length (padFaces p) ]
      <> [ "there is no page " <> quoted i | ToSheet i <- [padNext p], i `notElem` within s ]
      <> [ quoted c <> " is not a colour" | f <- padFaces p, c <- [padInk f, padPaper f], not (T.null c), isNothing (parseColour c) ]
      <> [ "there is no picture " <> quoted (padPicture f) | f <- padFaces p, not (T.null (padPicture f)), S.notMember (padPicture f) named ]
    shown = T.pack . show :: Int -> Text

-- | How to make each page, for 'placeClient'. Needs to know where the pictures are,
-- and the way home.
asPages :: Text -> Map Text FilePath -> Text -> Maybe Int -> [Sheet] -> [(Text, Text, (Text -> Maybe Int) -> Page)]
asPages who files deck home sheets =
  [ (sheetId s, sheetTitle s, \number -> M.fromList [(Key (padKey p), button number p) | p <- sheetPads s])
  | s <- M.elems (M.fromList [(sheetId s, s) | s <- L.sortOn (not . T.null . sheetDeck) here]) `inOrderOf` here ]
  where
    -- One made for this very deck goes before one for every deck.
    here = [s | s <- sheets, T.null (sheetDeck s) || sheetDeck s == deck]
    inOrderOf chosen order = [c | i <- L.nub (map sheetId order), c <- chosen, sheetId c == i]
    button number p = Button (padShows p) (M.fromList (zip [1 ..] (zipWith (face number p) [1 ..] (padFaces p))))
    face number p i f = Face (looking f) $
      [GoTo n | ToSheet to <- [padNext p], Just n <- [number to]]
      <> [GoTo n | Home <- [padNext p], Just n <- [home]]
      <> [ShowFace (i `mod` length (padFaces p) + 1) | NextFace <- [padNext p], length (padFaces p) > 1]
      <> [Tell who (padCommand p) | not (T.null (padCommand p))]
    looking f = plain
      { icon = M.lookup (padPicture f) files
      , background = colour (background plain) (padPaper f)
      , label = if T.null (T.strip (padText f)) then Nothing else Just Label
          { labelText = padText f, labelFont = "", labelPixels = if padSize f < 1 then 14 else min 200 (padSize f)
          , labelColour = colour white (padInk f), labelAcross = Centred
          , labelDown = if T.null (padPicture f) then Middle else Bottom } }
    white = fromMaybe (background plain) (parseColour "#ffffff")
    colour usual t = if T.null t then usual else fromMaybe usual (parseColour t)

folderOf :: Text -> IO FilePath
folderOf who = (</> ("powerdeck/clients/" <> plainName <> "-" <> hashed (encodeUtf8 who))) <$> getXdgDirectory XdgData ""
  where plainName = T.unpack (T.map (\c -> if isAscii c && isAlphaNum c then c else '_') (T.take 40 who))

-- | Puts pictures where they last. Each is called after what is in it, so one that is
-- there already is the same, and one that has changed is another file.
keepPictures :: Text -> [Picture] -> IO (Either Text (Map Text FilePath))
keepPictures who pics = fmap (either (Left . failed) Right) . try $ do
  folder <- folderOf who
  unless (null pics) $ createDirectoryIfMissing True folder
  M.fromList <$> forM pics (\p -> do
    let bytes = pictureBytes p
        file = folder </> hashed bytes <.> (if isSvg bytes then "svg" else "picture")
    there <- doesFileExist file
    size <- if there then getFileSize file else pure (-1)
    when (size /= fromIntegral (B.length bytes)) $ replaceFile file bytes
    pure (pictureName p, file))
  where
    failed e = "the pictures could not be saved: " <> T.pack (show (e :: IOException))

-- | Removes a client's pictures, except for these.
dropPictures :: Text -> S.Set FilePath -> IO ()
dropPictures who wanted = void . (try :: IO () -> IO (Either IOException ())) $ do
  folder <- folderOf who
  there <- doesDirectoryExist folder
  when there $ listDirectory folder >>= mapM_ (\f -> when (S.notMember (folder </> f) wanted) (removeFile (folder </> f)))

-- | FNV-1a. It only has to tell the pictures of one client apart.
hashed :: ByteString -> String
hashed b = printf "%016x" (B.foldl' (\h w -> (h `xor` fromIntegral w) * 1099511628211) 14695981039346656037 b :: Word64)
