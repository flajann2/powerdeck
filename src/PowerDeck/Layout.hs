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
  , Rest (..)
  , Effect (..)
  , open
  , current
  , looks
  , goTo
  , nextPage
  , forApplication
  , forApplicationCalled
  , press
  , remembered
    -- * Changing one
  , blank
  , emptyFace
  , pageTitle
  , addPage
  , removePage
  , renamePage
  , givePage
  , nameAfter
  , addPages
  , faceAt
  , editFace
  , chooseFace
  , addFace
  , removeFace
  , clearButton
  , buttonAt
  , putButton
  , swapButtons
  , guessSpec
  ) where

import Codec.Picture (PixelRGB8 (..))
import Control.Applicative ((<|>))
import Data.List qualified as L
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Set qualified as S
import Data.Text (Text)
import Data.Text qualified as T

import PowerDeck.Image.Cairo (Label)
import PowerDeck.Model

data Layout = Layout
  { pages      :: Map Int Page    -- ^ Numbered from 1, as people see them
  , pageNames  :: Map Int Text    -- ^ Only those that have been given one
  , firstPage  :: Int
  , brightnessLevel :: Int        -- ^ Percent
  , dimAfter   :: Maybe Int       -- ^ Seconds without a key press
  , dimTo      :: Int             -- ^ Percent of the normal brightness
  , pageApps   :: Map Int Text    -- ^ Pages that belong to an application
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
  , lent   :: Maybe (Int, Int)    -- ^ The page an application brought forward, and the one before
  , rest   :: Rest
  } deriving (Eq, Show)

-- | Whether the deck is dimmed.
data Rest
  = Awake
  | Idle        -- ^ For want of anything happening. Anything that does ends it.
  | Asleep      -- ^ Because someone said so. A key press or saying so ends it.
  deriving (Eq, Show)

-- | Things to do outside the layout itself.
data Effect
  = Perform Action        -- ^ 'Run', 'PressKeys' or 'TypeText'
  | Missing Action        -- ^ A jump to a page or face that does not exist
  deriving (Eq, Show)

open :: Layout -> View
open l = View l (if M.member (firstPage l) (pages l) then firstPage l
                 else maybe 1 fst (M.lookupMin (pages l))) (brightnessLevel l) Nothing Awake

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

-- | For when an application gets the focus. Its page comes forward, if it has
-- one: because it has been given to it, or else because it is called the same.
-- If it has none, or nothing has the focus, the page from before comes back.
-- That is not the page of another application, and if someone has turned the
-- page meanwhile, it stays as it is.
forApplication :: Text -> View -> View
forApplication app = forApplicationCalled [app]

-- | The same, for one that goes by several names.
forApplicationCalled :: [Text] -> View -> View
forApplicationCalled names v = fromMaybe back $ do
  n <- listToMaybe (given ++ called)
  there <- goTo n v
  Just there { lent = if n == before then Nothing else Just (n, before) }
  where
    l = layout v
    given = [n | (n, a) <- M.toList (pageApps l), any (sameApp a) names]
    called = [n | (n, t) <- M.toList (pageNames l), M.notMember n (pageApps l), any (sameApp t) names]
    before = ownPage v
    back = (fromMaybe v (goTo before v)) { lent = Nothing }

-- | The page on show, or if that is there for an application, the one before.
ownPage :: View -> Int
ownPage v = case lent v of
  Just (n, before) | n == page v, M.member before (pages (layout v)) -> before
  _ -> page v

-- | Applications go by names such as @firefox@, @Blender@ or @org.kde.kate@,
-- which is also just @kate@.
sameApp :: Text -> Text -> Bool
sameApp a b = not (T.null x || T.null y) && (x == y || final x == y || x == final y)
  where
    (x, y) = (T.toCaseFold (T.strip a), T.toCaseFold (T.strip b))
    final t = case T.splitOn (T.pack ".") t of
      parts@(_ : _ : _ : _) -> last parts
      _ -> t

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

-- | The layout as it should be saved, so it opens again where it was left.
remembered :: View -> Layout
remembered v = (layout v) { firstPage = ownPage v, brightnessLevel = level v }

blank :: Layout
blank = Layout
  { pages = M.singleton 1 M.empty, pageNames = M.empty, firstPage = 1
  , brightnessLevel = 80, dimAfter = Just 1800, dimTo = 10, pageApps = M.empty }

emptyFace :: Face
emptyFace = Face plain []

pageTitle :: Layout -> Int -> Text
pageTitle l n = fromMaybe (T.pack ("Page " <> show n)) (M.lookup n (pageNames l))

overPages :: (Map Int Page -> Map Int Page) -> View -> View
overPages f v = v { layout = (layout v) { pages = f (pages (layout v)) } }

-- | Adds an empty page with the first free number, and shows it.
addPage :: View -> View
addPage v = (overPages (M.insert new M.empty) v) { page = new }
  where new = until (`S.notMember` spoken (layout v)) (+ 1) 1

-- | Numbers a new page cannot have: those of the pages there are, and of pages that
-- have been removed while a key still leads there. It would lead to the new one.
spoken :: Layout -> S.Set Int
spoken l = S.union (M.keysSet (pages l)) (S.fromList
  [n | p <- M.elems (pages l), b <- M.elems p, f <- M.elems (faces b), GoTo n <- actions f])

-- | Removes a page, unless it is the only one. The others keep their numbers,
-- so buttons that lead to them still do.
removePage :: Int -> View -> View
removePage n v
  | M.size (pages (layout v)) < 2 || M.notMember n (pages (layout v)) = v
  | otherwise = gone { page = if page v /= n then page v else
                         maybe 1 fst (M.lookupLT n left <|> M.lookupGT n left) }
  where
    gone = let w = overPages (M.delete n) v
           in w { layout = (layout w) { pageNames = M.delete n (pageNames (layout w))
                                  , pageApps = M.delete n (pageApps (layout w)) } }
    left = pages (layout gone)

-- | An empty name takes it back to its number.
renamePage :: Int -> Text -> View -> View
renamePage n name v = v { layout = l { pageNames = change (pageNames l) } }
  where
    l = layout v
    change | T.null (T.strip name) = M.delete n
           | otherwise = M.insert n name

-- | Has a page come forward with an application. Each has only one page, so any
-- other it had loses it.
givePage :: Int -> Maybe Text -> View -> View
givePage n app v = v { layout = l { pageApps = maybe id (M.insert n) app (M.filterWithKey others (pageApps l)) } }
  where
    l = layout v
    others m a = m /= n && maybe True (not . sameApp a) app

-- | Pages that are still called what their application goes by get its proper name,
-- now that it is known.
nameAfter :: Map Text Text -> View -> View
nameAfter proper v = v { layout = l { pageNames = M.mapWithKey better (pageNames l) } }
  where
    l = layout v
    better n t | M.lookup n (pageApps l) == Just t = M.findWithDefault t t proper
               | otherwise = t

-- | Adds the pages of another layout after those there are, except empty ones, and
-- shows the first of them. They get new numbers, and what leads from one to another
-- still does. A name there is already gets a number. An application that has a page
-- keeps it: those are returned too.
addPages :: Layout -> View -> (View, [Text])
addPages new v = case M.lookupMin arriving of
  Nothing -> (v, [])
  Just (first', _) -> (v { layout = l
    { pages = M.union (pages l) arriving
    , pageNames = M.union (pageNames l) named
    , pageApps = M.union (pageApps l) given }, page = first', lent = Nothing }, kept)
  where
    l = layout v
    wanted = M.filter (not . M.null) (pages new)
    numbers = M.fromList (zip (M.keys wanted) (filter (`S.notMember` spoken l) [after ..]))
    after = case M.lookupMax (pages l) of
      Just (n, _) | n < 1000000 -> n + 1
      _ -> 1
    renumbered = M.mapKeys (\n -> M.findWithDefault n n numbers) . (`M.intersection` numbers)
    arriving = renumbered (M.map (M.map (\b -> b { faces = M.map leading (faces b) })) wanted)
    leading f = f { actions = mapMaybe lead (actions f) }
    -- One that has not come along would be some page of ours.
    lead = \case
      GoTo n -> GoTo <$> M.lookup n numbers
      a -> Just a

    named = snd (L.mapAccumL free (S.fromList (map T.toCaseFold (M.elems (pageNames l)))) (renumbered (pageNames new)))
    free taken t = (S.insert (T.toCaseFold t') taken, t')
      where t' = fromMaybe t (L.find ((`S.notMember` taken) . T.toCaseFold)
                   (t : [t <> T.pack (" (" <> show i <> ")") | i <- [2 :: Int ..]]))

    (given, kept) = M.foldlWithKey' give (M.empty, []) (renumbered (pageApps new))
    give (g, k) n a | any (sameApp a) ours = (g, k ++ [a])
                    | any (sameApp a) (M.elems g) = (g, k)
                    | otherwise = (M.insert n a g, k)
    ours = M.elems (pageApps l) ++ M.elems (M.withoutKeys (pageNames l) (M.keysSet (pageApps l)))

-- | What a key on the current page shows now. Untouched keys have one empty face.
faceAt :: Key -> View -> Face
faceAt key v = fromMaybe emptyFace (M.lookup key (current v) >>= shown)

onButton :: Key -> (Button -> Button) -> View -> View
onButton key f v = overPages (M.adjust (M.alter (Just . f . fromMaybe new) key) (page v)) v
  where new = Button 1 (M.singleton 1 emptyFace)

-- | Changes the face a key shows now.
editFace :: Key -> (Face -> Face) -> View -> View
editFace key f = onButton key (\b -> b { faces = M.adjust f (showing b) (faces b) })

chooseFace :: Key -> Int -> View -> View
chooseFace key n = onButton key (\b -> if M.member n (faces b) then b { showing = n } else b)

-- | Adds a copy of the face being shown, to be changed from there.
addFace :: Key -> View -> View
addFace key = onButton key $ \b ->
  let new = until (`M.notMember` faces b) (+ 1) 1
  in Button new (M.insert new (fromMaybe emptyFace (shown b)) (faces b))

removeFace :: Key -> View -> View
removeFace key = onButton key $ \b ->
  let left = M.delete (showing b) (faces b)
  in if M.null left then b else Button (fst (M.findMin left)) left

clearButton :: Key -> View -> View
clearButton key v = overPages (M.adjust (M.delete key) (page v)) v

-- | All there is to a key on the current page, unless it was never touched.
buttonAt :: Key -> View -> Maybe Button
buttonAt key = M.lookup key . current

-- | Replaces whatever the key was.
putButton :: Key -> Button -> View -> View
putButton key b v = overPages (M.adjust (M.insert key b) (page v)) v

-- | Trades places. Moving onto an empty key is the same thing.
swapButtons :: Key -> Key -> View -> View
swapButtons a b v = overPages (M.adjust (\p -> put a (M.lookup b p) (put b (M.lookup a p) p)) (page v)) v
  where put k new = M.alter (const new) k

-- | Settings do not say which model they are for. This is the smallest deck
-- that has all the keys they mention.
guessSpec :: Layout -> Spec
guessSpec l
  | highest < 6  = mini
  | highest < 8  = neo
  | highest < 15 = originalV2
  | otherwise    = xl
  where highest = maximum (0 : [k | p <- M.elems (pages l), Key k <- M.keys p])
