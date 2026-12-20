-- | What is on a deck: pages of buttons, how they look and what they do.
-- Pressing a key is a pure step from one 'View' to the next, plus the effects
-- for the outside world to carry out.
module PowerDeck.Layout
  ( Layout (..)
  , Page
  , Button (..)
  , Face (..)
  , Look (..)
  , Action (..)
  , plain
  , withoutPicture
    -- * Using one
  , View (..)
  , Effect (..)
  , open
  , current
  , looks
  , goTo
  , nextPage
  , press
  ) where

import Codec.Picture (PixelRGB8 (..))
import Control.Applicative ((<|>))
import Data.List qualified as L
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe)
import Data.Text (Text)

import PowerDeck.Image.Cairo (Label)
import PowerDeck.Model (Key)

data Layout = Layout
  { pages      :: Map Int Page    -- ^ Numbered from 1, as people see them
  , firstPage  :: Int
  , brightnessLevel :: Int        -- ^ Percent
  , dimAfter   :: Maybe Int       -- ^ Seconds without a key press
  , dimTo      :: Int             -- ^ Percent of the normal brightness
  } deriving (Eq, Show)

type Page = Map Key Button

-- | A button has one face per state, and shows one of them.
data Button = Button
  { showing :: Int
  , faces   :: Map Int Face
  } deriving (Eq, Show)

data Face = Face
  { look    :: Look
  , actions :: [Action]
  } deriving (Eq, Show)

data Look = Look
  { icon       :: Maybe FilePath
  , label      :: Maybe Label
  , background :: PixelRGB8
  } deriving (Eq, Ord, Show)

plain :: Look
plain = Look Nothing Nothing (PixelRGB8 0 0 0)

-- | What to show when the picture cannot be: the label, on a warning red.
withoutPicture :: Look -> Look
withoutPicture l = l { icon = Nothing, background = PixelRGB8 120 20 20 }

data Action
  = Run Text
  | PressKeys Text
  | TypeText Text
  | Brighten Int
  | GoTo Int
  | ShowFace Int
  deriving (Eq, Show)

data View = View
  { layout :: Layout
  , page   :: Int
  , level  :: Int
  } deriving (Eq, Show)

-- | Things to do outside the layout itself.
data Effect
  = Perform Action        -- ^ 'Run', 'PressKeys' or 'TypeText'
  | Missing Action        -- ^ A jump to a page or face that does not exist
  deriving (Eq, Show)

open :: Layout -> View
open l = View l (if M.member (firstPage l) (pages l) then firstPage l
                 else maybe 1 fst (M.lookupMin (pages l))) (brightnessLevel l)

current :: View -> Page
current v = fromMaybe M.empty (M.lookup (page v) (pages (layout v)))

looks :: Page -> Map Key Look
looks = fmap (maybe plain look . shown)

shown :: Button -> Maybe Face
shown b = M.lookup (showing b) (faces b)

goTo :: Int -> View -> Maybe View
goTo n v
  | M.member n (pages (layout v)) = Just v { page = n }
  | otherwise = Nothing

-- | The following page, going round to the first after the last.
nextPage :: View -> View
nextPage v = maybe v (\(n, _) -> v { page = n }) (following <|> M.lookupMin everyPage)
  where
    everyPage = pages (layout v)
    following = M.lookupGT (page v) everyPage

press :: Key -> View -> (View, [Effect])
press key v = case M.lookup key (current v) >>= shown of
  Nothing   -> (v, [])
  Just face -> L.foldl' act (v, []) (actions face)
  where
    act (now, done) a = case a of
      Brighten n -> (now { level = max 0 (min 100 (level now + n)) }, done)
      GoTo n | Just there <- goTo n now -> (there, done)
      ShowFace n | Just b <- M.lookup key (current v), M.member n (faces b) ->
        (now { layout = reface n (layout now) }, done)
      GoTo _     -> (now, done ++ [Missing a])
      ShowFace _ -> (now, done ++ [Missing a])
      _          -> (now, done ++ [Perform a])
    -- The button pressed, even if an earlier action has left its page.
    reface n l = l { pages = M.adjust (M.adjust (\b -> b { showing = n }) key) (page v) (pages l) }
