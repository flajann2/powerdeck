-- | Pictures of buttons, drawn in the background and kept.
--
-- Reading and scaling an animation can take a while, lettering it a few
-- milliseconds. So the two are kept apart: changing a label never reads
-- the picture again.
module PowerDeck.Gallery
  ( Gallery
  , newGallery
  , art
  , ready
  , keepOnly
  , renewed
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
import Data.List (isSuffixOf)
import Data.Char (toLower)

import PowerDeck.Image
import PowerDeck.Image.Cache qualified as Cache
import PowerDeck.Layout

type Film = Animation (Image PixelRGB8)

data Gallery a = Gallery
  { scale    :: Int
  , side     :: Int
  , finish   :: Maybe String -> Film -> IO a
  , finished :: TVar (Map Look (Async a))
  , unlettered :: TVar (Map Look (Async (Either String Film)))   -- ^ By look without its label
  , places   :: QSem
  , stamps   :: TVar (Map FilePath (Maybe Cache.Stamp))   -- ^ Of the files, as they were when read
  }

-- | For keys with the given side, drawn so many times larger. The function
-- turns a drawn button into whatever is wanted of it, and is told when its
-- picture could not be used. Then the button is its label on red.
newGallery :: Int -> Int -> (Maybe String -> Film -> IO a) -> IO (Gallery a)
newGallery scale' side' finish' = do
  cores <- getNumCapabilities
  Gallery scale' side' finish' <$> newTVarIO M.empty <*> newTVarIO M.empty <*> newQSem (max 1 (cores - 1)) <*> newTVarIO M.empty

-- | The button as it should look, under way if it is not there yet.
art :: Gallery a -> Look -> IO (Async a)
art g l = once (finished g) l $ do
  let bare = unadorned l
  film <- wait =<< once (unlettered g) bare (inTurn (drawn g bare))
  case film of
    Right f  -> finish g Nothing =<< letter (scale g) (side g) l f
    Left why -> do
      let plainly = unadorned (withoutPicture l)
      red <- either (const black) id <$> drawLookAt (scale g) (side g) plainly
      finish g (Just why) =<< letter (scale g) (side g) l red
  where
    inTurn = bracket_ (waitQSem (places g)) (signalQSem (places g))
    black = still (generateImage (\_ _ -> PixelRGB8 0 0 0) (scale g * side g) (scale g * side g))

-- | What the picture is read and scaled for. The rest is added after.
unadorned :: Look -> Look
unadorned l = l { label = Nothing, faded = False }

-- | A picture by itself, from the last time if it was drawn before.
drawn :: Gallery a -> Look -> IO (Either String Film)
drawn g bare = do
  -- Before it is read, so that a change meanwhile is noticed. The first of these
  -- stays: something may have been drawn from the file as it was then.
  forM_ (icon bare) $ \path -> Cache.stamp path >>= \t ->
    atomically (modifyTVar' (stamps g) (M.insertWith (\_ before -> before) path t))
  case icon bare of
    -- Drawing these is quicker than looking them up, and they may draw on others.
    Just path | not (".svg" `isSuffixOf` map toLower path) ->
      Cache.source path (background bare) (scale g * side g) >>= maybe afresh (\s ->
        Cache.recall s >>= maybe (afresh >>= \new -> new <$ mapM_ (Cache.keep s) new) (pure . Right))
    _ -> afresh
  where afresh = drawLookAt (scale g) (side g) bare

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
  atomically $ modifyTVar' (stamps g) (`M.restrictKeys` S.fromList [f | Just f <- map icon (S.toList wanted)])
  _ <- forget (unlettered g) (`S.notMember` S.map unadorned wanted)
  forget (finished g) (`S.notMember` wanted)

-- | Forgets what was drawn from files that have changed since, and says which
-- files those are. One that was missing and is there now has changed too.
renewed :: Gallery a -> IO (Set FilePath)
renewed g = do
  before <- readTVarIO (stamps g)
  now <- M.traverseWithKey (\path _ -> Cache.stamp path) before
  let changed = M.keysSet (M.filter id (M.intersectionWith (/=) before now))
      from l = maybe False (`S.member` changed) (icon l)
  unless (S.null changed) $ do
    atomically $ modifyTVar' (stamps g) (`M.withoutKeys` changed)
    _ <- forget (unlettered g) from
    void (forget (finished g) from)
  pure changed

forget :: TVar (Map Look (Async v)) -> (Look -> Bool) -> IO [v]
forget store unwanted = do
  gone <- atomically $ stateTVar store (M.partitionWithKey (\l _ -> unwanted l))
  done <- mapM ready (M.elems gone)
  mapM_ drop' gone
  pure [v | Just v <- done]

-- Cancelling waits for the thread to notice, which nobody should have to.
drop' :: Async v -> IO ()
drop' = void . forkIO . cancel
