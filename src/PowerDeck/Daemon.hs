-- | Keeps a layout alive on a deck: draws pages, acts on presses, dims when idle.
module PowerDeck.Daemon
  ( Notice (..)
  , explain
  , serve
  , serveWith
  , Stroke (..)
  , carryOut
  ) where

import Control.Concurrent.Async
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe, isNothing)
import Data.Set qualified as S
import Data.Text qualified as T

import PowerDeck.Command
import PowerDeck.Deck
import PowerDeck.Gallery
import PowerDeck.HID (HIDError)
import PowerDeck.Image
import PowerDeck.Keystrokes
import PowerDeck.Layout
import PowerDeck.Model
import PowerDeck.Protocol (Event (..))

-- | Things worth telling the user.
data Notice
  = NowShowing Int
  | BadPicture String
  | CommandFailed String String
  | CouldNotType String
  | NoSuch Action
  | NoBrightness String
  deriving (Eq, Show)

explain :: Notice -> String
explain = \case
  NowShowing n        -> "Page " <> show n
  BadPicture why      -> "Cannot show a picture: " <> why
  CommandFailed c why -> "Could not run " <> c <> ": " <> why
  CouldNotType why    -> "Could not send keystrokes: " <> why
  NoSuch (GoTo n)     -> "This button goes to page " <> show n <> ", which does not exist"
  NoSuch (ShowFace n) -> "This button switches to state " <> show n <> ", which does not exist"
  NoBrightness why    -> "Could not change the brightness, carrying on without: " <> why
  NoSuch a            -> "Does not exist: " <> show a

-- | Runs until the deck goes away or the caller stops it.
--
-- The view is shared: presses change it, and so may anyone else, such as the
-- window. The deck simply follows it.
serve :: (Notice -> IO ()) -> TVar View -> Deck -> IO a
serve = serveWith (\_ _ _ -> pure ())

-- | Which way a key went.
data Stroke = Down | Up
  deriving (Eq, Show)

-- | 'serve', and passes on every press and release, with the number and title of
-- the page the key was pressed on. One that only wakes the deck does not count. Each press gets its
-- release, even if the deck goes while a key is held.
serveWith :: (Stroke -> (Int, T.Text) -> Key -> STM ()) -> (Notice -> IO ()) -> TVar View -> Deck -> IO a
serveWith passOn tell shared deck = do
  held <- newTVarIO M.empty
  let release key = readTVar held >>= \h -> forM_ (M.lookup key h) $ \from -> do
        writeTVar held (M.delete key h)
        passOn Up from key
      pressed from key = release key >> modifyTVar' held (M.insert key from) >> passOn Down from key
  serving pressed release tell shared deck
    `finally` atomically (readTVar held >>= mapM_ release . M.keys)

serving :: ((Int, T.Text) -> Key -> STM ()) -> (Key -> STM ()) -> (Notice -> IO ()) -> TVar View -> Deck -> IO a
serving pressed release tell shared deck = do
  gallery <- newGallery 1 (fromMaybe 72 (keyPixels spec)) $ \wrong film -> do
    mapM_ (tell . BadPicture) wrong
    traverseFrames (evaluate . toNative spec) film
  view <- readTVarIO shared
  shine (level view)
  bracket (newTVarIO =<< async (paint gallery True (shown' view))) (cancel <=< readTVarIO) $ \painting -> do
    tell (NowShowing (page view))
    -- Draw the other pages ahead of time.
    mapM_ (art gallery) (everyLook view)
    loop gallery painting view False
  where
    spec = deckSpec deck
    -- Brightness is not worth stopping for. If the deck has really gone, the
    -- reader and writer will notice.
    shine n = setBrightness deck n `catch` \e -> tell (NoBrightness (displayException (e :: HIDError)))
    dimmed v = level v * dimTo (layout v) `div` 100
    everyLook v = concatMap (concatMap (map look . M.elems . faces) . M.elems) (pages (layout v))

    loop gallery painting = go
      where
        go v dim = do
          timer <- case dimAfter (layout v) of
            Just s | not dim -> registerDelay (s * 1000000)
            _ -> newTVarIO False
          step' v dim timer
        step' v dim timer =
          atomically ( (Just . Right <$> nextEvent deck) `orElse` (Just . Left <$> changed v)
                       `orElse` (Nothing <$ (readTVar timer >>= check)) ) >>= \case
            Nothing -> shine (dimmed v) >> go v True
            Just (Left v') -> follow v v' dim
            Just (Right (KeyDown key))
              -- Too dark to see what you are pressing, so this only wakes it.
              | dim, dimmed v < 20 -> shine (level v) >> go v False
              | otherwise -> do
                  (v', effects) <- atomically $ do
                    before <- readTVar shared
                    pressed (page before, pageTitle (layout before) (page before)) key
                    let (v', effects) = press key before
                    (v', effects) <$ writeTVar shared v'
                  mapM_ (carryOut tell) effects
                  follow v v' dim
            Just (Right (KeyUp key)) -> atomically (release key) >> step' v dim timer
            Just (Right _) -> step' v dim timer

        follow v v' dim = do
          when (dim || level v' /= level v) $ shine (level v')
          when (page v /= page v') $ tell (NowShowing (page v'))
          when (layout v /= layout v') $ void (keepOnly gallery (S.fromList (plain : everyLook v')))
          when (shown' v /= shown' v') $ do
            -- Leave alone what stays the same, so its animation plays on. But a
            -- painting cut short may have left any key undone.
            done <- poll =<< readTVarIO painting
            cancel =<< readTVarIO painting
            let different = case done of
                  Just (Right ()) -> M.differenceWith
                    (\new old -> if new == old then Nothing else Just new) (shown' v') (shown' v)
                  _ -> shown' v'
            atomically . writeTVar painting =<< async (paint gallery (page v /= page v') different)
          go v' False

    changed v = do
      v' <- readTVar shared
      v' <$ check (v' /= v)

    shown' v = M.fromList [ (k, M.findWithDefault plain k there) | k <- imageKeys spec ]
      where there = looks (current v)

    -- On a new page, keys that are not ready go dark rather than show what is no
    -- longer true. On the same page the old picture stays until the new is there.
    paint gallery anew these = forConcurrently_ (M.toList these) $ \(key, l) -> do
      picture <- art gallery l
      done <- ready picture
      when (anew && isNothing done) $ clearKey deck key
      wait picture >>= setKey deck key

-- | Does what a press asks for beyond changing the view.
carryOut :: (Notice -> IO ()) -> Effect -> IO ()
carryOut tell = \case
  Perform (Run c) -> launch (T.unpack c) >>= \case
    Left why -> tell (CommandFailed (T.unpack c) why)
    Right () -> pure ()
  Perform (PressKeys k) -> send (tell . CouldNotType) (Keys k)
  Perform (TypeText t)  -> send (tell . CouldNotType) (Words t)
  Perform a -> tell (NoSuch a)
  Missing a -> tell (NoSuch a)
