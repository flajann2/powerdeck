{-# LANGUAGE OverloadedStrings #-}
-- | Reads the settings of streamdeck-ui and streamdeck-linux-gui.
-- "PowerDeck.Mirror" writes them.
module PowerDeck.Import
  ( Imported (..)
  , defaultSettings
  , readSettings
  , parseSettings
  , oldFace
  ) where

import Codec.Picture (PixelRGB8 (..))
import Control.Exception (IOException, try)
import Data.Aeson
import Data.Aeson.Types (Parser, parseMaybe)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (getHomeDirectory)
import System.Environment (lookupEnv)
import System.FilePath ((</>))

import PowerDeck.Image.Cairo
import PowerDeck.Layout
import PowerDeck.Model (Key (..))

-- | One layout per deck, by serial number.
newtype Imported = Imported { layouts :: Map String Layout }
  deriving (Eq, Show)

-- | Where the old program keeps its settings.
defaultSettings :: IO FilePath
defaultSettings = lookupEnv "STREAMDECK_UI_CONFIG" >>= \case
  Just path -> pure path
  Nothing   -> (</> ".streamdeck_ui.json") <$> getHomeDirectory

readSettings :: FilePath -> IO (Either String Imported)
readSettings path = try (B.readFile path) >>= \case
  Left e  -> pure (Left (show (e :: IOException)))
  Right b -> do
    home <- getHomeDirectory
    pure (either (Left . ((path <> ": ") <>)) Right (parseSettings home b))

-- | The home directory is for icons given as @~/…@.
parseSettings :: FilePath -> ByteString -> Either String Imported
parseSettings home bytes = getImported <$> eitherDecodeStrict bytes
  where
    getImported (File f) = Imported (expand <$> f)
    expand l = l { pages = fmap (fmap (\b -> b { faces = athome home <$> faces b })) (pages l) }

athome :: FilePath -> Face -> Face
athome home f = f { look = (look f) { icon = tilde <$> icon (look f) } }
  where tilde = \case
          '~' : '/' : rest -> home </> rest
          p -> p

newtype File = File (Map String Layout)

instance FromJSON File where
  parseJSON = withObject "settings" $ \o -> do
    version <- o .:? "streamdeck_ui_version" .!= (0 :: Int)
    button <- case version of
      1 -> pure single
      2 -> pure multi
      _ -> fail ("settings version " <> show version <> " is not one I know (1 or 2)")
    decks <- o .: "state"
    File <$> traverse (deck button) decks

deck :: (Value -> Parser Button) -> Value -> Parser Layout
deck button = withObject "deck" $ \o -> do
  found <- o .:? "buttons" .!= M.empty :: Parser (Map Int (Map Int Value))
  ps    <- traverse (traverse button) found
  level' <- o .:? "brightness" .!= 100
  start  <- o .:? "page" .!= 0
  after  <- o .:? "display_timeout" .!= 0
  dim    <- o .:? "brightness_dimmed" .!= 0
  pure Layout
    { pages = M.mapKeysMonotonic (+ 1) (M.mapKeysMonotonic Key <$> ps)
    , pageNames = M.empty
    , firstPage = start + 1
    , brightnessLevel = level'
    , dimAfter = if after > 0 then Just after else Nothing
    , dimTo = dim
    , pageApps = M.empty, pageClients = M.empty
    }

single, multi :: Value -> Parser Button
single v = Button 1 . M.singleton 1 <$> face v
multi = withObject "button" $ \o -> do
  now    <- o .:? "state" .!= 0
  states <- traverse face =<< (o .:? "states" .!= M.empty :: Parser (Map Int Value))
  let fs = M.mapKeysMonotonic (+ 1) states
      n  = if M.member (now + 1) fs then now + 1 else maybe 1 fst (M.lookupMin fs)
  pure (Button n fs)

-- | One state of a button, as the old program has it.
oldFace :: FilePath -> Value -> Maybe Face
oldFace home = fmap (athome home) . parseMaybe face

face :: Value -> Parser Face
face = withObject "button state" $ \o -> do
  let text k = fromMaybe "" <$> o .:? k :: Parser Text
      number k = fromMaybe 0 <$> o .:? k :: Parser Int
  words'  <- text "text"
  picture <- text "icon"
  font    <- text "font"
  size    <- number "font_size"
  colour  <- text "font_color"
  under   <- text "background_color"
  across  <- text "text_horizontal_align"
  down    <- text "text_vertical_align"
  command <- text "command"
  keys    <- text "keys"
  typed   <- text "write"
  bright  <- number "brightness_change"
  toPage  <- number "switch_page"
  toState <- number "switch_state"
  pure Face
    { look = Look
        { icon = if T.null picture then Nothing else Just (T.unpack picture)
        , label = if T.null (T.strip words') then Nothing else Just Label
            { labelText = words'
            , labelFont = if T.isPrefixOf "/" font then font else ""
            , labelPixels = if size > 0 then size else 14
            , labelColour = fromMaybe (PixelRGB8 255 255 255) (parseColour colour)
            , labelAcross = case across of { "left" -> AtLeft; "right" -> AtRight; _ -> Centred }
            , labelDown = case down of
                "top" -> Top; "middle-top" -> MiddleTop; "middle" -> Middle
                "middle-bottom" -> MiddleBottom; _ -> Bottom
            }
        , background = fromMaybe (PixelRGB8 0 0 0) (parseColour under), faded = False
        }
    , actions = concat
        [ [Run command     | not (T.null (T.strip command))]
        , [PressKeys keys  | not (T.null keys)]
        , [TypeText typed  | not (T.null typed)]
        , [Brighten bright | bright /= 0]
        , [GoTo toPage     | toPage /= 0]
        , [ShowFace toState | toState /= 0]
        ]
    }
