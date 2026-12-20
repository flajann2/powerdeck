-- | Keeps a layout alive on a deck: draws pages, acts on presses, dims when idle.
module PowerDeck.Daemon
  ( Order (..)
  , Notice (..)
  , explain
  , serve
  ) where

import Codec.Picture (PixelRGB8 (..), generateImage)
import Control.Concurrent (getNumCapabilities)
import Control.Concurrent.Async
import Control.Concurrent.QSem
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe)
import Data.Text qualified as T

import PowerDeck.Command
import PowerDeck.Deck
import PowerDeck.HID (HIDError)
import PowerDeck.Image
import PowerDeck.Layout
import PowerDeck.Model
import PowerDeck.Protocol (Event (..))

-- | Requests from outside the deck.
data Order = ShowPage Int | ShowNext
  deriving (Eq, Show)

-- | Things worth telling the user.
data Notice
  = NowShowing Int
  | BadPicture String
  | CommandFailed String String
  | NotYet Action
  | NoSuch Action
  | NoBrightness String
  deriving (Eq, Show)

explain :: Notice -> String
explain = \case
  NowShowing n        -> "Page " <> show n
  BadPicture why      -> "Cannot show a picture: " <> why
  CommandFailed c why -> "Could not run " <> c <> ": " <> why
  NotYet (PressKeys k) -> "PowerDeck cannot press keys yet (" <> T.unpack k <> ")"
  NotYet (TypeText _)  -> "PowerDeck cannot type text yet"
  NotYet a            -> "Not supported yet: " <> show a
  NoSuch (GoTo n)     -> "This button goes to page " <> show n <> ", which does not exist"
  NoSuch (ShowFace n) -> "This button switches to state " <> show n <> ", which does not exist"
  NoBrightness why    -> "Could not change the brightness, carrying on without: " <> why
  NoSuch a            -> "Does not exist: " <> show a

-- | Pictures are drawn once each and kept, in the background, so changing page
-- is instant and a slow picture never holds up the others.
data Gallery = Gallery
  { drawn  :: TVar (Map Look (Async KeyArt))
  , places :: QSem
  }

-- | Runs until the deck goes away or the caller stops it.
serve :: (Notice -> IO ()) -> STM Order -> Int -> Layout -> Deck -> IO a
serve tell orders start l deck = do
  gallery <- Gallery <$> newTVarIO M.empty <*> (newQSem . max 1 . subtract 1 =<< getNumCapabilities)
  let view = fromMaybe (open l) (goTo start (open l))
  shine (level view)
  bracket (async (paint gallery (shown' view))) cancel $ \first' -> do
    painting <- newTVarIO first'
    tell (NowShowing (page view))
    -- Draw the other pages ahead of time.
    forM_ (pages l) $ \p -> forM_ (M.elems (looks p)) (art gallery)
    loop gallery painting view False `finally` (cancel =<< readTVarIO painting)
  where
    spec = deckSpec deck
    -- Brightness is not worth stopping for. If the deck has really gone, the
    -- reader and writer will notice.
    shine n = setBrightness deck n `catch` \e -> tell (NoBrightness (displayException (e :: HIDError)))
    dimmed v = level v * dimTo l `div` 100

    loop gallery painting = go
      where
        go v dim = do
          timer <- case dimAfter l of
            Just s | not dim -> registerDelay (s * 1000000)
            _ -> newTVarIO False
          step' v dim timer
        step' v dim timer =
          atomically ( (Right <$> nextEvent deck) `orElse` (Left . Just <$> orders)
                       `orElse` (Left Nothing <$ (readTVar timer >>= check)) ) >>= \case
            Left Nothing -> shine (dimmed v) >> go v True
            Left (Just order) -> do
              let v' = case order of
                    ShowPage n -> fromMaybe v (goTo n v)
                    ShowNext   -> nextPage v
              when (dim || level v' /= level v) $ shine (level v')
              repaint v v'
              go v' False
            Right (KeyDown key)
              -- Too dark to see what you are pressing, so this only wakes it.
              | dim, dimmed v < 20 -> shine (level v) >> go v False
              | otherwise -> do
                  let (v', effects) = press key v
                  when (dim || level v' /= level v) $ shine (level v')
                  mapM_ carryOut effects
                  repaint v v'
                  go v' False
            Right _ -> step' v dim timer

        repaint v v' = do
          when (page v /= page v') $ tell (NowShowing (page v'))
          when (shown' v /= shown' v') $ do
            -- Leave alone what stays the same, so its animation plays on. But a
            -- painting cut short may have left any key undone.
            done <- poll =<< readTVarIO painting
            cancel =<< readTVarIO painting
            let changed = case done of
                  Just (Right ()) -> M.differenceWith
                    (\new old -> if new == old then Nothing else Just new) (shown' v') (shown' v)
                  _ -> shown' v'
            atomically . writeTVar painting =<< async (paint gallery changed)

    shown' v = M.fromList [ (k, M.findWithDefault plain k there) | k <- imageKeys spec ]
      where there = looks (current v)

    paint gallery these = forConcurrently_ (M.toList these) $ \(key, l') -> do
      picture <- art gallery l'
      ready <- poll picture
      when (maybe True (either (const True) (const False)) ready) $ clearKey deck key
      wait picture >>= setKey deck key

    art gallery l' = do
      known <- M.lookup l' <$> readTVarIO (drawn gallery)
      case known of
        Just a  -> pure a
        Nothing -> do
          a <- async (bracket_ (waitQSem (places gallery)) (signalQSem (places gallery)) (draw l'))
          kept <- atomically $ stateTVar (drawn gallery) $ \m -> case M.lookup l' m of
            Just other -> (other, m)
            Nothing    -> (a, M.insert l' a m)
          when (kept /= a) $ cancel a
          pure kept

    draw l' = do
      result <- drawLook side l'
      case result of
        Right a  -> pure (toNative spec <$> a)
        Left why -> do
          tell (BadPicture why)
          fmap (toNative spec) . either (const black) id <$> drawLook side (withoutPicture l')
    side   = fromMaybe 72 (keyPixels spec)
    black  = still (generateImage (\_ _ -> PixelRGB8 0 0 0) side side)

    carryOut = \case
      Perform (Run c) -> launch (T.unpack c) >>= \case
        Left why -> tell (CommandFailed (T.unpack c) why)
        Right () -> pure ()
      Perform a -> tell (NotYet a)
      Missing a -> tell (NoSuch a)
