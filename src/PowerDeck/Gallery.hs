-- | Pictures of buttons, drawn in the background and kept.
--
-- Reading and scaling an animation can take a second or more, lettering it a
-- few milliseconds. So the two are kept apart: changing a label never reads
-- the picture again.
module PowerDeck.Gallery
  ( Gallery
  , newGallery
  , art
  , ready
  , keepOnly
  ) where

import Codec.Picture (Image, PixelRGB8 (..), generateImage)
import Control.Concurrent
import Control.Concurrent.Async
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Set (Set)
import Data.Set qualified as S

import PowerDeck.Image
import PowerDeck.Layout

type Film = Animation (Image PixelRGB8)

data Gallery a = Gallery
  { scale    :: Int
  , side     :: Int
  , finish   :: Maybe String -> Film -> IO a
  , finished :: TVar (Map Look (Async a))
  , unlettered :: TVar (Map Look (Async (Either String Film)))   -- ^ By look without its label
  , places   :: QSem
  }

-- | For keys with the given side, drawn so many times larger. The function
-- turns a drawn button into whatever is wanted of it, and is told when its
-- picture could not be used. Then the button is its label on red.
newGallery :: Int -> Int -> (Maybe String -> Film -> IO a) -> IO (Gallery a)
newGallery scale' side' finish' = do
  cores <- getNumCapabilities
  Gallery scale' side' finish' <$> newTVarIO M.empty <*> newTVarIO M.empty <*> newQSem (max 1 (cores - 1))

-- | The button as it should look, under way if it is not there yet.
art :: Gallery a -> Look -> IO (Async a)
art g l = once (finished g) l $ do
  let bare = l { label = Nothing }
  film <- wait =<< once (unlettered g) bare (inTurn (drawLookAt (scale g) (side g) bare))
  case film of
    Right f  -> finish g Nothing =<< letter (scale g) (side g) l f
    Left why -> do
      let plainly = (withoutPicture l) { label = Nothing }
      red <- either (const black) id <$> drawLookAt (scale g) (side g) plainly
      finish g (Just why) =<< letter (scale g) (side g) l red
  where
    inTurn = bracket_ (waitQSem (places g)) (signalQSem (places g))
    black = still (generateImage (\_ _ -> PixelRGB8 0 0 0) (scale g * side g) (scale g * side g))

-- | Does a thing unless it is done or being done already.
once :: Ord k => TVar (Map k (Async v)) -> k -> IO v -> IO (Async v)
once store k make = mask_ $ M.lookup k <$> readTVarIO store >>= \case
  Just a  -> pure a
  Nothing -> do
    go <- newEmptyMVar
    a <- asyncWithUnmask (\unmask -> takeMVar go >> unmask make)
    kept <- atomically $ stateTVar store $ \m -> case M.lookup k m of
      Just other -> (other, m)
      Nothing    -> (a, M.insert k a m)
    if kept == a then putMVar go () else drop' a
    pure kept

-- | Nothing while it is still being drawn.
ready :: Async a -> IO (Maybe a)
ready a = (>>= either (const Nothing) Just) <$> poll a

-- | Forgets all other looks, and stops work on them. Returns what was finished.
keepOnly :: Gallery a -> Set Look -> IO [a]
keepOnly g wanted = do
  _ <- prune (unlettered g) (S.map (\l -> l { label = Nothing }) wanted)
  prune (finished g) wanted
  where
    prune :: TVar (Map Look (Async v)) -> Set Look -> IO [v]
    prune store these = do
      gone <- atomically $ stateTVar store (\m -> (M.withoutKeys m these, M.restrictKeys m these))
      done <- mapM ready (M.elems gone)
      mapM_ drop' gone
      pure [v | Just v <- done]

-- Cancelling waits for the thread to notice, which nobody should have to.
drop' :: Async v -> IO ()
drop' = void . forkIO . cancel
