{-# LANGUAGE OverloadedStrings #-}
-- | What Steam's games are called. Their windows only give a number, such as
-- @steam_app_620@. Steam keeps a small file for each game that is installed, with
-- its name in it, so nothing has to be asked on the network.
module PowerDeck.Steam
  ( steamGame
  , gamesNamed
    -- * What the files say
  , valuesOf
  ) where

import Control.Exception (IOException, try)
import Control.Monad
import Data.ByteString qualified as B
import Data.Char (isDigit)
import Data.List (nub)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import System.Directory
import System.FilePath

-- | The number of a game, if that is what this application is.
steamGame :: Text -> Maybe Text
steamGame app = case T.stripPrefix "steam_app_" (T.toLower app) of
  Just n | not (T.null n), T.length n <= 10, T.all isDigit n -> Just n
  _ -> Nothing

-- | The names of those applications that are games installed here.
gamesNamed :: [Text] -> IO (Map Text Text)
gamesNamed apps = case [(a, n) | a <- apps, Just n <- [steamGame a]] of
  [] -> pure M.empty
  games -> do
    home <- getHomeDirectory
    let roots = map (home </>)
          [ ".local/share/Steam", ".steam/steam", ".steam/root", ".steam/debian-installation"
          , ".var/app/com.valvesoftware.Steam/.local/share/Steam", ".var/app/com.valvesoftware.Steam/data/Steam"
          , "snap/steam/common/.local/share/Steam" ]
    -- Games can be on other disks too. This says where.
    others <- forM roots $ \r -> maybe [] (valuesOf "path") <$> contents (r </> "steamapps/libraryfolders.vdf")
    let folders = nub (roots <> map T.unpack (concat others))
        look [] _ = pure Nothing
        look (f : fs) n = contents (f </> "steamapps" </> ("appmanifest_" <> T.unpack n <> ".acf")) >>= \said ->
          case said >>= listToMaybe . filter (not . T.null . T.strip) . valuesOf "name" of
            Just name -> pure (Just (T.strip name))
            Nothing -> look fs n
    M.fromList . concat <$> forM games (\(a, n) -> maybe [] (\name -> [(a, name)]) <$> look folders n)
  where
    contents f = doesFileExist f >>= \there -> if not there then pure Nothing else
      either (\e -> const Nothing (e :: IOException)) (Just . decodeUtf8With lenientDecode) <$> try (B.readFile f)

-- | What a key is set to, each time it occurs, in Valve's format: words in quotes,
-- a key and a value to a line, and sections in braces.
valuesOf :: Text -> Text -> [Text]
valuesOf key = concatMap (pick . quoted) . T.lines
  where
    pick = \case
      [k, v] | T.toLower k == key -> [v]
      _ -> []
    quoted t = case T.uncons (T.dropWhile (/= '"') t) of
      Nothing -> []
      Just (_, r) -> let (w, left) = word r in w : quoted left
    word t = case T.uncons t of
      Nothing -> ("", "")
      Just ('"', r) -> ("", r)
      Just ('\\', r) | Just (c, r') <- T.uncons r -> let (w, left) = word r' in (T.cons c w, left)
      Just (c, r) -> let (w, left) = word r in (T.cons c w, left)
