-- | Keeps a layout alive on a deck: draws pages, acts on presses, dims when idle.
module PowerDeck.Daemon
  ( Notice (..)
  , explain
  , serve
  , serveWith
  , Stroke (..)
  , From (..)
  , whence
  , carryOut
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Data.IORef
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

-- | Where a key was pressed.
data From = From
  { fromPage  :: Int
  , fromTitle :: T.Text
  , fromTells :: [(T.Text, T.Text)]   -- ^ Clients the key is for, and what it says to each
  } deriving (Eq, Show)

whence :: Key -> View -> From
whence key v = From (page v) (pageTitle (layout v) (page v)) (tells key v)

-- | 'serve', and passes on every press and release, with where the key was when it was
-- pressed. One that only wakes the deck does not count. Each press gets its
-- release, even if the deck goes while a key is held.
serveWith :: (Stroke -> From -> Key -> STM ()) -> (Notice -> IO ()) -> TVar View -> Deck -> IO a
serveWith passOn tell shared deck = do
  getReady
  held <- newTVarIO M.empty
  pressing <- newIORef M.empty   -- what lets go of the keys that a key of the deck holds
  let release key = readTVar held >>= \h -> forM_ (M.lookup key h) $ \from -> do
        writeTVar held (M.delete key h)
        passOn Up from key
      pressed from key = release key >> modifyTVar' held (M.insert key from) >> passOn Down from key
  serving pressed release pressing tell shared deck `finally` do
    atomically (readTVar held >>= mapM_ release . M.keys)
    left <- readIORef pressing
    unless (M.null left) $ sequence_ left >> settled

serving :: (From -> Key -> STM ()) -> (Key -> STM ()) -> IORef (M.Map Key (IO ())) -> (Notice -> IO ()) -> TVar View -> Deck -> IO a
serving pressed release pressing tell shared deck = do
  gallery <- newGallery 1 (fromMaybe 72 (keyPixels spec)) $ \wrong film -> do
    mapM_ (tell . BadPicture) wrong
    traverseFrames (evaluate . toNative spec) film
  view <- atomically $ modifyTVar' shared (\v -> if rest v == Idle then v { rest = Awake } else v) >> readTVar shared
  shine (light view)
  -- What is on show comes first, before the other pages get in the queue.
  mapM_ (art gallery) (M.elems (shown' view))
  bracket (newTVarIO =<< asyncWithUnmask (\unmask -> unmask (paint gallery True (shown' view)))) (cancel <=< readTVarIO) $ \painting -> do
    tell (NowShowing (page view))
    -- Draw the other pages ahead of time.
    mapM_ (art gallery) (everyLook view)
    renewals <- newTVarIO S.empty
    -- Pictures may be changed by whoever draws them.
    let watching = forever $ threadDelay 2000000 >> renewed gallery >>= \files ->
          unless (S.null files) $ atomically (modifyTVar' renewals (files <>))
    withAsync watching $ \_ -> loop gallery painting renewals view
  where
    spec = deckSpec deck
    -- Brightness is not worth stopping for. If the deck has really gone, the
    -- reader and writer will notice.
    shine n = setBrightness deck n `catch` \e -> tell (NoBrightness (displayException (e :: HIDError)))
    dimmed v = level v * dimTo (layout v) `div` 100
    light v = if rest v == Awake then level v else dimmed v

    loop gallery painting renewals = go
      where
        go v = do
          timer <- case dimAfter (layout v) of
            Just s | rest v == Awake -> registerDelay (s * 1000000)
            _ -> newTVarIO False
          step' v timer
        step' v timer =
          atomically ( (Just . Right <$> nextEvent deck) `orElse` (Just . Left . Right <$> changed v)
                       `orElse` (Just . Left . Left <$> (swapTVar renewals S.empty >>= \fs -> fs <$ check (not (S.null fs))))
                       `orElse` (Nothing <$ (readTVar timer >>= check)) ) >>= \case
            Nothing -> do
              atomically $ modifyTVar' shared (\w -> if rest w == Awake then w { rest = Idle } else w)
              shine (dimmed v) >> go v { rest = Idle }
            Just (Left (Left files)) -> do
              repaint False v (M.filter (maybe False (`S.member` files) . icon) (shown' v))
              mapM_ (art gallery) (everyLook v)
              step' v timer
            Just (Left (Right v')) -> follow v v'
            Just (Right (KeyDown key))
              -- Too dark to see what you are pressing, so this only wakes it.
              | rest v /= Awake, dimmed v < 20 -> do
                  atomically $ modifyTVar' shared (\w -> w { rest = Awake })
                  follow v v { rest = Awake }
              | otherwise -> do
                  (v', effects) <- atomically $ do
                    before <- (\w -> w { rest = Awake }) <$> readTVar shared
                    pressed (whence key before) key
                    let (v', effects) = press key before
                    (v', effects) <$ writeTVar shared v'
                  letGo key
                  forM_ effects $ \case
                    Perform (PressKeys k) -> do
                      up <- hold (tell . CouldNotType) k
                      modifyIORef' pressing (M.insertWith (flip (>>)) key up)
                    effect -> carryOut tell effect
                  follow v v'
            Just (Right (KeyUp key)) -> letGo key >> atomically (release key) >> step' v timer
            Just (Right _) -> step' v timer

        follow v changedTo = do
          -- Something else has changed too, so someone is there. A program coming or
          -- going is no one.
          let v' = if rest changedTo == Idle && changedTo { rest = rest v, around = around v } /= v then changedTo { rest = Awake } else changedTo
          when (v' /= changedTo) $ atomically $ modifyTVar' shared (\w -> if rest w == Idle then w { rest = Awake } else w)
          when (light v' /= light v) $ shine (light v')
          when (page v /= page v') $ tell (NowShowing (page v'))
          when (layout v /= layout v' || around v /= around v') $ void (keepOnly gallery (S.fromList (plain : everyLook v')))
          when (shown' v /= shown' v') $
            -- Leave alone what stays the same, so its animation plays on.
            repaint (page v /= page v') v' $ M.differenceWith
              (\new old -> if new == old then Nothing else Just new) (shown' v') (shown' v)
          go v'

        -- A painting cut short may have left any key undone.
        repaint anew v these = do
          done <- poll =<< readTVarIO painting
          cancel =<< readTVarIO painting
          let undone = case done of { Just (Right ()) -> these; _ -> shown' v }
          atomically . writeTVar painting =<< async (paint gallery anew undone)

    letGo key = do
      up <- M.lookup key <$> readIORef pressing
      modifyIORef' pressing (M.delete key)
      sequence_ up

    changed v = do
      v' <- readTVar shared
      v' <$ check (v' /= v)

    shown' v = M.fromList [ (k, M.findWithDefault plain k there) | k <- imageKeys spec ]
      where there = looksOn (page v) v

    -- On a new page, keys that are not ready go dark rather than show what is no
    -- longer true. On the same page the old picture stays until the new is there.
    paint gallery anew these = forConcurrently_ (M.toList these) $ \(key, l) -> do
      picture <- art gallery l
      done <- ready picture
      when (anew && isNothing done) $ clearKey deck key
      wait picture >>= setKey deck key

-- | Does what a press asks for beyond changing the view. Keys are pressed and let
-- go at once.
carryOut :: (Notice -> IO ()) -> Effect -> IO ()
carryOut tell = \case
  Perform (Run c) -> launch (T.unpack c) >>= \case
    Left why -> tell (CommandFailed (T.unpack c) why)
    Right () -> pure ()
  Perform (PressKeys k) -> send (tell . CouldNotType) (Keys k)
  Perform (TypeText t)  -> send (tell . CouldNotType) (Words t)
  Perform a -> tell (NoSuch a)
  Missing a -> tell (NoSuch a)
