{-# LANGUAGE OverloadedStrings #-}
-- | PowerDeck's own settings: a JSON file that is meant to be readable.
module PowerDeck.Settings
  ( Settings
  , Source (..)
  , ownSettings
  , load
  , loadFrom
  , save
  , replaceFile
  , encodeSettings
  , decodeSettings
  , showColour
  ) where

import Codec.Picture (PixelRGB8 (..))
import Control.Exception (IOException, try)
import Control.Monad (when)
import Data.Aeson
import Data.Aeson.Key qualified as K
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as BL
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory
import System.FilePath (takeDirectory, (<.>), (</>))
import Text.Printf (printf)
import Text.Read (readMaybe)

import PowerDeck.Image.Cairo
import PowerDeck.Import
import PowerDeck.Layout
import PowerDeck.Model (Key (..))

-- | One layout per deck, by serial number.
type Settings = Map String Layout

data Source = Own FilePath | OldProgram FilePath | Nowhere
  deriving (Eq, Show)

ownSettings :: IO FilePath
ownSettings = (</> "settings.json") <$> getXdgDirectory XdgConfig "powerdeck"

-- | PowerDeck's settings if there are any, or else streamdeck-ui's.
load :: IO (Either String (Source, Settings))
load = do
  own <- ownSettings
  old <- defaultSettings
  haveOwn <- doesFileExist own
  haveOld <- doesFileExist old
  if haveOwn then fmap ((,) (Own own)) <$> loadFrom own
    else if haveOld then fmap ((,) (OldProgram old)) <$> loadFrom old
    else pure (Right (Nowhere, M.empty))

-- | Reads a file written by either program.
loadFrom :: FilePath -> IO (Either String Settings)
loadFrom path = try (B.readFile path) >>= \case
  Left e -> pure (Left (show (e :: IOException)))
  Right b | isOwn b   -> pure (either (Left . ((path <> ": ") <>)) Right (decodeSettings b))
          | otherwise -> fmap layouts <$> readSettings path
  where
    isOwn b = case decodeStrict b of
      Just (Object o) -> KM.member "powerdeck" o
      _ -> False

-- | Keeps the settings before as @settings.json.bak@.
save :: FilePath -> Settings -> IO ()
save path s = do
  createDirectoryIfMissing True (takeDirectory path)
  real <- canonicalizePath path
  there <- doesFileExist real
  when there $ copyFile real (real <.> "bak")
  replaceFile path (encodeSettings s)

-- | Writes in one go, so a crash cannot leave half a file. If the path is a
-- link, into a dotfiles repository perhaps, it stays one.
replaceFile :: FilePath -> ByteString -> IO ()
replaceFile path bytes = do
  real <- canonicalizePath path
  there <- doesFileExist real
  B.writeFile (real <.> "new") bytes
  when there $ copyPermissions real (real <.> "new")
  renameFile (real <.> "new") real

version :: Int
version = 1

encodeSettings :: Settings -> ByteString
encodeSettings s = BL.toStrict . pretty $ object
  [ "powerdeck" .= version, "decks" .= M.map fromLayout s ]

decodeSettings :: ByteString -> Either String Settings
decodeSettings b = eitherDecodeStrict b >>= parseEither (withObject "settings" $ \o -> do
  v <- o .: "powerdeck"
  when (v > version) $ fail ("made by a newer PowerDeck (version " <> show v <> ")")
  traverse toLayout =<< o .: "decks")

-- Writing ---------------------------------------------------------------------

fromLayout :: Layout -> Value
fromLayout l = object
  [ "brightness" .= brightnessLevel l
  , "dim_after_seconds" .= dimAfter l
  , "dim_to_percent" .= dimTo l
  , "first_page" .= firstPage l
  , "pages" .= M.mapWithKey onePage (pages l)
  ]
  where onePage n p = object (catMaybes
          [ ("name" .=) <$> M.lookup n (pageNames l)
          , ("application" .=) <$> M.lookup n (pageApps l)
          , ("client" .=) . fromClaim <$> M.lookup n (pageClients l)
          , Just ("buttons" .= M.map fromButton (M.mapKeysMonotonic (\(Key k) -> k) p)) ])

fromButton :: Button -> Value
fromButton b = object [ "showing" .= showing b, "faces" .= M.map fromFace (faces b) ]

fromFace :: Face -> Value
fromFace (Face l as) = object (catMaybes
  [ ("icon" .=) <$> icon l
  , ("label" .=) . fromLabel <$> label l
  , if background l == background plain then Nothing else Just ("background" .= showColour (background l))
  , if null as then Nothing else Just ("actions" .= map fromAction as)
  ])

fromLabel :: Label -> Value
fromLabel l = object
  [ "text" .= labelText l, "font" .= labelFont l, "size" .= labelPixels l
  , "colour" .= showColour (labelColour l)
  , "across" .= name acrossNames (labelAcross l), "down" .= name downNames (labelDown l) ]

fromAction :: Action -> Value
fromAction = \case
  Run c       -> object ["run" .= c]
  PressKeys k -> object ["press_keys" .= k]
  TypeText t  -> object ["type" .= t]
  Brighten n  -> object ["brightness" .= n]
  GoTo n      -> object ["page" .= n]
  ShowFace n  -> object ["face" .= n]
  Tell who c  -> object ["tell" .= object ["client" .= who, "command" .= c]]

fromClaim :: Claim -> Value
fromClaim c = object ["name" .= claimClient c, "page" .= claimSheet c, "mark" .= claimMark c, "of" .= claimCount c]

showColour :: PixelRGB8 -> Text
showColour (PixelRGB8 r g b) = T.pack (printf "#%02x%02x%02x" r g b)

acrossNames :: [(Across, Text)]
acrossNames = [(AtLeft, "left"), (Centred, "centre"), (AtRight, "right")]

downNames :: [(Down, Text)]
downNames = [(Top, "top"), (MiddleTop, "middle-top"), (Middle, "middle"), (MiddleBottom, "middle-bottom"), (Bottom, "bottom")]

name :: Eq a => [(a, Text)] -> a -> Text
name names a = maybe "" id (lookup a names)

-- Reading ---------------------------------------------------------------------

toLayout :: Value -> Parser Layout
toLayout = withObject "deck" $ \o -> do
  ps <- o .: "pages" :: Parser (Map Int Value)
  when (M.null ps) $ fail "a deck needs at least one page"
  both <- traverse (withObject "page" $ \p -> (,,,) <$> p .:? "name" <*> p .:? "application"
    <*> (traverse toButton =<< p .:? "buttons" .!= M.empty) <*> (traverse toClaim =<< p .:? "client")) ps
  Layout ((\(_, _, bs, _) -> M.mapKeysMonotonic Key bs) <$> both) (M.mapMaybe (\(name', _, _, _) -> name') both)
    <$> o .:? "first_page" .!= 1
    <*> o .:? "brightness" .!= brightnessLevel blank
    <*> o .:? "dim_after_seconds"
    <*> o .:? "dim_to_percent" .!= dimTo blank
    <*> pure (M.mapMaybe (\(_, app, _, _) -> app) both)
    <*> pure (M.mapMaybe (\(_, _, _, c) -> c) both)

toClaim :: Value -> Parser Claim
toClaim = withObject "client" $ \o -> Claim <$> o .: "name" <*> o .: "page" <*> o .: "mark" <*> o .: "of"

toButton :: Value -> Parser Button
toButton = withObject "button" $ \o -> do
  fs <- traverse toFace =<< o .: "faces"
  now <- o .:? "showing" .!= 1
  when (M.null fs) $ fail "a button needs at least one face"
  pure (Button (if M.member now fs then now else fst (M.findMin fs)) fs)

toFace :: Value -> Parser Face
toFace = withObject "face" $ \o -> Face
  <$> (Look <$> o .:? "icon" <*> (traverse toLabel =<< o .:? "label")
            <*> (maybe (pure (background plain)) colour =<< o .:? "background") <*> pure False)
  <*> (traverse toAction =<< o .:? "actions" .!= [])

toLabel :: Value -> Parser Label
toLabel = withObject "label" $ \o -> Label
  <$> o .: "text" <*> o .:? "font" .!= "" <*> o .:? "size" .!= 14
  <*> (maybe (pure (PixelRGB8 255 255 255)) colour =<< o .:? "colour")
  <*> (named acrossNames =<< o .:? "across" .!= "centre")
  <*> (named downNames =<< o .:? "down" .!= "bottom")

toAction :: Value -> Parser Action
toAction = withObject "action" $ \o -> case KM.toList o of
  [(k, v)] -> case K.toText k of
    "run"        -> Run <$> parseJSON v
    "press_keys" -> PressKeys <$> parseJSON v
    "type"       -> TypeText <$> parseJSON v
    "brightness" -> Brighten <$> parseJSON v
    "page"       -> GoTo <$> parseJSON v
    "face"       -> ShowFace <$> parseJSON v
    "tell"       -> withObject "tell" (\t -> Tell <$> t .: "client" <*> t .: "command") v
    other        -> fail ("unknown action " <> show other)
  _ -> fail "an action has exactly one entry, such as {\"run\": \"kitty\"}"

colour :: Text -> Parser PixelRGB8
colour t = maybe (fail ("not a colour: " <> show t)) pure (parseColour t)

named :: [(a, Text)] -> Text -> Parser a
named names t = case [a | (a, n) <- names, n == t] of
  a : _ -> pure a
  [] -> fail (show t <> " is not one of " <> show (map snd names))

-- | Indented, with numbered entries in order, so that it can be read, edited
-- and kept under version control.
pretty :: Value -> BL.ByteString
pretty = (<> "\n") . go 0
  where
    go n = \case
      Object o | not (KM.null o) -> block n "{" "}"
        [ encode (K.toText k) <> ": " <> go (n + 1) v | (k, v) <- sortOn (order . K.toString . fst) (KM.toList o) ]
      Array a | not (null a) -> block n "[" "]" (map (go (n + 1)) (foldr (:) [] a))
      v -> encode v
    block n start end items = start <> "\n"
      <> BL.intercalate ",\n" (map (indent (n + 1) <>) items) <> "\n" <> indent n <> end
    indent n = BL.replicate (2 * n) 32
    order k = (readMaybe k :: Maybe Int, if k == "powerdeck" then "" else k)
