{-# LANGUAGE OverloadedStrings #-}
-- | Keeps streamdeck-ui's settings in step with PowerDeck's, both ways.
--
-- The old program's file can say less than ours: it has no page names, and one
-- action of each kind per button. So it is never simply written out. Only what
-- means something different from before is changed in it, and the rest is left
-- as that program wrote it, to the byte.
module PowerDeck.Mirror
  ( catchUp
  , reflect
  , rewrite
  ) where

import Codec.Picture (PixelRGB8 (..))
import Control.Monad
import Data.Aeson
import Data.Aeson.Key qualified as K
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Builder qualified as BB
import Data.ByteString.Lazy qualified as BL
import Data.Char (ord)
import Data.List (elemIndex, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set qualified as S
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory
import System.FilePath (takeDirectory, (</>))
import Text.Printf (printf)
import Text.Read (readMaybe)

import PowerDeck.Image.Cairo
import PowerDeck.Import
import PowerDeck.Layout
import PowerDeck.Model
import PowerDeck.Settings

-- | The old program's file as we last left it, to tell when it has been changed
-- since by someone else.
lastSeen :: IO FilePath
lastSeen = (</> "streamdeck_ui.last.json") <$> getXdgDirectory XdgState "powerdeck"

readIfThere :: FilePath -> IO (Maybe ByteString)
readIfThere f = doesFileExist f >>= \there -> if there then Just <$> B.readFile f else pure Nothing

remember :: ByteString -> IO ()
remember b = do
  f <- lastSeen
  createDirectoryIfMissing True (takeDirectory f)
  replaceFile f b

-- | Takes over what the old program has changed since we last wrote to it.
-- 'Nothing' if it has changed nothing. Page names and applications are ours alone, so they stay.
catchUp :: Settings -> IO (Maybe Settings)
catchUp ours = do
  home <- getHomeDirectory
  was  <- readIfThere =<< lastSeen
  now  <- readIfThere =<< defaultSettings
  pure $ do
    before <- decks home =<< was
    after  <- decks home =<< now
    let changed = M.differenceWith (\new old -> if new == old then Nothing else Just new) after before
        merged  = M.unionWith const (M.mapWithKey (\k l -> merge (M.lookup k before) l (M.lookup k ours)) changed) ours
    guard (merged /= ours)
    pure merged
  where
    decks home = either (const Nothing) (Just . layouts) . parseSettings home

-- | Three ways: what the old program changed from before is taken, and all else
-- is left as we have it.
merge :: Maybe Layout -> Layout -> Maybe Layout -> Layout
merge (Just before) after (Just ours) = Layout
  { pages = M.fromList [ (n, page' n) | n <- S.toList numbers ]
  , pageNames = M.restrictKeys (pageNames ours) numbers
  , pageApps = M.restrictKeys (pageApps ours) numbers
  , firstPage = pick firstPage, brightnessLevel = pick brightnessLevel
  , dimAfter = pick dimAfter, dimTo = pick dimTo
  , pageClients = M.restrictKeys (pageClients ours) numbers }
  where
    pick :: Eq a => (Layout -> a) -> a
    pick f = if f after == f before then f ours else f after
    numbers = M.keysSet (pages after) <> (M.keysSet (pages ours) S.\\ M.keysSet (pages before))
    page' n = M.mapMaybe id (M.fromSet button' (foldMap (M.keysSet . pageOf n) [after, ours]))
      where button' k = let at = M.lookup k . pageOf n in if at after == at before then at ours else at after
    pageOf n = M.findWithDefault M.empty n . pages
merge _ after _ = after

-- | Brings the old program's file up to date, if there is one. Says something
-- only when there is something the user should know.
reflect :: Settings -> IO (Maybe String)
reflect everything = do
  path <- defaultSettings
  readIfThere path >>= \case
    Nothing  -> pure Nothing
    Just now -> do
      was   <- readIfThere =<< lastSeen
      fonts <- fontFiles
      home  <- getHomeDirectory
      case rewrite home fonts ours now of
        Left why  -> pure (Just ("Left " <> path <> " alone: " <> why))
        Right new -> do
          let clash = maybe False (/= now) was && new /= now
          when clash $ replaceFile (path <> ".conflict") now
          when (new /= now) $ do
            let untouched = path <> ".before-powerdeck"
            kept <- doesFileExist untouched
            unless kept $ replaceFile untouched now
            replaceFile path new
          when (was /= Just new) $ remember new
          pure $ if clash
            then Just ("Another program changed " <> path <> " meanwhile. PowerDeck's version is there now, and the other is in "
                       <> path <> ".conflict")
            else Nothing
  where
    -- It could not do anything with the pages of clients.
    ours = M.map withoutClients everything
    -- It knows fonts only as files.
    fontFiles = M.fromList <$> sequence
      [ (,) f . fromMaybe "" <$> fontFile f
      | f <- S.toList (S.fromList [ labelFont l | d <- M.elems ours, p <- M.elems (pages d), b <- M.elems p
                                               , Just l <- map (label . look) (M.elems (faces b)) ])
      , not (T.null f), not ("/" `T.isPrefixOf` f) ]

-- | The old settings with ours worked in. Given the home directory, and a file
-- for each font name.
rewrite :: FilePath -> Map Text Text -> Settings -> ByteString -> Either String ByteString
rewrite home fonts ours old = do
  file <- eitherDecodeStrict old :: Either String Object
  v <- maybe (Right (0 :: Int)) fromJSON' (KM.lookup "streamdeck_ui_version" file)
  unless (v `elem` [1, 2]) $ Left ("settings version " <> show v <> " is not one I know")
  state <- maybe (Right KM.empty) fromJSON' (KM.lookup "state" file)
  -- What ours would say if it could be no more precise than the old program.
  Imported had <- parseSettings home old
  let deck name l = let k = K.fromString name in
        (k, Object (writeDeck home fonts v l (M.lookup name had) (fromMaybe KM.empty (asObject =<< KM.lookup k state))))
      state' = KM.union (KM.fromList [deck n l | (n, l) <- M.toList ours]) state
  -- Version 1 files are brought up to 2, as the old program does itself. Decks
  -- of which we know nothing must then come along.
      others = if v == 2 then state' else KM.mapWithKey (\k d -> if K.toString k `M.member` ours then d else upgrade d) state'
  pure . BL.toStrict . BB.toLazyByteString . likePython . Object $
    KM.insert "streamdeck_ui_version" (Number 2) (KM.insert "state" (Object others) file)
  where
    fromJSON' x = case fromJSON x of { Success a -> Right a; Error e -> Left e }
    upgrade = overKey "buttons" (each (each single))
    each f = \case { Object o -> Object (KM.map f o); x -> x }
    overKey k f = \case { Object o -> Object (KM.mapWithKey (\k' x -> if k' == k then f x else x) o); x -> x }

-- | A version 1 button has no states.
single :: Value -> Value
single b = object ["state" .= (0 :: Int), "states" .= object ["0" .= b]]

asObject :: Value -> Maybe Object
asObject = \case { Object o -> Just o; _ -> Nothing }

writeDeck :: FilePath -> Map Text Text -> Int -> Layout -> Maybe Layout -> Object -> Object
writeDeck home fonts v l had o = settled "page" (firstPage l - 1) ((subtract 1 . firstPage) <$> had)
  . settled "display_timeout" (fromMaybe 0 (dimAfter l)) (fromMaybe 0 . dimAfter <$> had)
  . settled "brightness" (brightnessLevel l) (brightnessLevel <$> had)
  . settled "brightness_dimmed" (dimTo l) (dimTo <$> had)
  . KM.insertWith (\_ was -> was) "rotation" (Number 0)
  . KM.insert "buttons" (Object (KM.fromList
      [ (number (n - 1), Object (writePage p (fromMaybe KM.empty (asObject =<< KM.lookup (number (n - 1)) buttons))))
      | (n, p) <- M.toList (pages l) ])) $ o
  where
    buttons = fromMaybe KM.empty (asObject =<< KM.lookup "buttons" o)
    settled :: K.Key -> Int -> Maybe Int -> Object -> Object
    settled k new was = if Just new == was then id else KM.insert k (toJSON new)
    -- A new page gets every key, used or not, as the old program would give it.
    count = maximum (length (imageKeys (guessSpec l)) :
      [ n + 1 | Object p <- KM.elems buttons, k <- KM.keys p, Just n <- [readMaybe (K.toString k)] ])
    writePage p was = KM.union (KM.fromList
      [ (number k, Object (writeButton home fonts (M.lookup (Key k) p) (button v =<< KM.lookup (number k) was)))
      | k <- [0 .. count - 1], KM.null was || KM.member (number k) was || M.member (Key k) p ]) was
    button version x = asObject (if version == 1 then single x else x)

number :: Int -> K.Key
number = K.fromString . show

writeButton :: FilePath -> Map Text Text -> Maybe Button -> Maybe Object -> Object
writeButton home fonts ours was = KM.insert "state" (toJSON now) . KM.insert "states" (Object (KM.fromList
    [ (number (n - 1), Object (writeFace home fonts f (asObject =<< KM.lookup (number (n - 1)) states)))
    | (n, f) <- M.toList (faces b) ])) $ fromMaybe KM.empty was
  where
    b = fromMaybe (Button 1 (M.singleton 1 emptyFace)) ours
    states = fromMaybe KM.empty (asObject =<< KM.lookup "states" =<< was)
    now = showing b - 1

-- | Field by field, so that what still means the same keeps its old spelling:
-- a path with a @~@, a colour by name, an empty string for a default.
writeFace :: FilePath -> Map Text Text -> Face -> Maybe Object -> Object
writeFace home fonts f was = KM.union (KM.fromList
    [ (k, if Just (get f) == (get <$> had) then fromMaybe (get f) (KM.lookup k =<< was) else get f)
    | (k, get) <- fields fonts ]) (fromMaybe KM.empty was)
  where had = oldFace home . Object =<< was

-- | Each field the old program has for a state, and what we would put there.
fields :: Map Text Text -> [(K.Key, Face -> Value)]
fields fonts =
  [ ("text",    lettering "" (String . labelText))
  , ("icon",    String . maybe "" T.pack . icon . look)
  , ("keys",    String . fromMaybe "" . action (\case { PressKeys k -> Just k; _ -> Nothing }))
  , ("write",   String . fromMaybe "" . action (\case { TypeText t -> Just t; _ -> Nothing }))
  , ("command", String . fromMaybe "" . action (\case { Run c -> Just c; _ -> Nothing }))
  , ("brightness_change", toJSON . fromMaybe 0 . action (\case { Brighten n -> Just n; _ -> Nothing }))
  , ("switch_page",  toJSON . fromMaybe 0 . action (\case { GoTo n -> Just n; _ -> Nothing }))
  , ("switch_state", toJSON . fromMaybe 0 . action (\case { ShowFace n -> Just n; _ -> Nothing }))
  , ("text_vertical_align", lettering "" (String . down . labelDown))
  , ("text_horizontal_align", lettering "" (String . across . labelAcross))
  , ("font", lettering "" (\l -> String (if "/" `T.isPrefixOf` labelFont l || T.null (labelFont l) then labelFont l
                                         else M.findWithDefault "" (labelFont l) fonts)))
  , ("font_color", lettering "" (String . colour (PixelRGB8 255 255 255) . labelColour))
  , ("font_size", lettering (Number 0) (\l -> toJSON (if labelPixels l == 14 then 0 else labelPixels l)))
  , ("background_color", String . colour (PixelRGB8 0 0 0) . background . look)
  ]
  where
    lettering none g = maybe none g . label . look
    action pick = listToMaybe . foldr (\a -> maybe id (:) (pick a)) [] . actions
    colour usual c = if c == usual then "" else showColour c
    across = \case { AtLeft -> "left"; Centred -> ""; AtRight -> "right" }
    down = \case { Top -> "top"; MiddleTop -> "middle-top"; Middle -> "middle"; MiddleBottom -> "middle-bottom"; Bottom -> "" }

-- | Laid out just as the old program lays it out, so that an unchanged file is
-- unchanged to the byte.
likePython :: Value -> BB.Builder
likePython = go 0
  where
    go n = \case
      Object o | not (KM.null o) -> block n "{" "}"
        [ string (K.toText k) <> ": " <> go (n + 1) x | (k, x) <- sortOn (place . fst) (KM.toList o) ]
      Array a | not (null a) -> block n "[" "]" (map (go (n + 1)) (foldr (:) [] a))
      String t -> string t
      x -> BB.lazyByteString (encode x)
    block :: Int -> BB.Builder -> BB.Builder -> [BB.Builder] -> BB.Builder
    block n start end items = start <> "\n" <> mconcat
      [ indent (n + 1) <> x <> (if i == length items then "\n" else ",\n") | (i, x) <- zip [1 ..] items ] <> indent n <> end
    indent n = mconcat (replicate n "    ")
    string t = "\"" <> foldMap char (T.unpack t) <> "\""
    char c = case c of
      '"' -> "\\\""; '\\' -> "\\\\"; '\n' -> "\\n"; '\r' -> "\\r"; '\t' -> "\\t"; '\b' -> "\\b"; '\f' -> "\\f"
      _ | ord c < 32 || ord c > 126 -> foldMap (BB.string7 . printf "\\u%04x") (utf16 (ord c))
        | otherwise -> BB.char7 c
    utf16 :: Int -> [Int]
    utf16 c | c < 0x10000 = [c]
            | otherwise = let x = c - 0x10000 in [0xd800 + x `div` 0x400, 0xdc00 + x `mod` 0x400]
    place k = (readMaybe (K.toString k) :: Maybe Int, fromMaybe 99 (elemIndex k order), K.toText k)
    order = [ "state", "streamdeck_ui_version", "states"
            , "buttons", "display_timeout", "brightness", "brightness_dimmed", "rotation", "page"
            , "text", "icon", "keys", "write", "command", "brightness_change", "switch_page", "switch_state"
            , "text_vertical_align", "text_horizontal_align", "font", "font_color", "font_size", "background_color" ]
