-- | A running deck: pictures go in, events come out.
--
-- Three kinds of thread share it. One reader turns input reports into events.
-- Each animated key has a player that keeps time. One writer owns the USB
-- pipe. Players never queue frames: each key has a single slot holding the
-- newest one, so when USB cannot keep up, frames are dropped and the
-- animations stay on time rather than lagging further and further behind.
module PowerDeck.Deck
  ( Deck
  , DeckError (..)
  , deckSpec
  , withDeck
  , runDeck
  , stoppingCleanly
  , setKey
  , clearKey
  , setBrightness
  , serialNumber
  , firmwareVersion
  , nextEvent
  ) where

import Codec.Picture (PixelRGB8 (..))
import Control.Concurrent (myThreadId, threadDelay)
import Control.Concurrent.Async
import Control.Concurrent.MVar
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import GHC.Clock (getMonotonicTime)
import System.Posix.Signals (Handler (Catch), installHandler, sigHUP, sigTERM)

import PowerDeck.HID (Found (..), withTransport)
import PowerDeck.Image
import PowerDeck.Model
import PowerDeck.Protocol
import PowerDeck.Transport

data Deck = Deck
  { deckSpec  :: Spec
  , transport :: Transport
  , pipe      :: MVar ()                       -- ^ Held while sending
  , slots     :: TVar (Map Key Native)         -- ^ Newest unsent frame per key
  , players   :: MVar (Map Key (Async ()))
  , events    :: TQueue Event
  }

newtype DeckError = NoSuchKey Key
  deriving Show

instance Exception DeckError where
  displayException (NoSuchKey (Key k)) = "This deck has no display on key " <> show k

-- | Opens a deck for as long as the action runs. If the deck is unplugged, the
-- action is stopped and 'PowerDeck.HID.Refused' is thrown.
withDeck :: Found -> (Deck -> IO a) -> IO a
withDeck found use = withTransport found $ \t -> runDeck (foundSpec found) t use

-- | 'withDeck' over any transport.
runDeck :: Spec -> Transport -> (Deck -> IO a) -> IO a
runDeck spec t use = do
  deck <- Deck spec t <$> newMVar () <*> newTVarIO M.empty <*> newMVar M.empty <*> newTQueueIO
  transmit deck (resetKeyStream spec)
  let workers = race_ (reader deck) (writer deck)
      tidy = do
        mapM_ cancel =<< readMVar (players deck)
        -- The deck may be gone already; the first error is the one that matters.
        void (try @SomeException (transmit deck (resetDeck spec)))
  -- The workers only ever end by throwing, which 'race' passes on.
  either (\() -> error "PowerDeck.Deck: workers stopped") id
    <$> race workers (use deck) `finally` tidy

-- | Lets a program be told to stop, or lose its terminal, and still put its
-- deck in order first. One killed outright can leave a deck refusing feature
-- reports until it is unplugged. Ctrl-C already works this way in GHC.
stoppingCleanly :: IO a -> IO a
stoppingCleanly act = do
  me <- myThreadId
  let handler = Catch (throwTo me UserInterrupt)
      during signal = bracket (installHandler signal handler Nothing)
                              (\old -> installHandler signal old Nothing) . const
  during sigTERM (during sigHUP act)

transmit :: Deck -> [Report] -> IO ()
transmit deck rs = withMVar (pipe deck) $ \_ -> mapM_ (send (transport deck)) rs

reader :: Deck -> IO ()
reader deck = go (released (deckSpec deck))
  where
    go held = readInput (transport deck) >>= \case
      Nothing -> go held
      Just r  -> do
        let (held', news) = step (deckSpec deck) held r
        atomically (mapM_ (writeTQueue (events deck)) news)
        go held'

-- | Takes turns between keys, so a fast animation cannot starve the others.
writer :: Deck -> IO ()
writer deck = go (Key (-1))
  where
    go previous = do
      (key, image) <- atomically $ do
        waiting <- readTVar (slots deck)
        case M.lookupGT previous waiting of
          Just next -> takeSlot next
          Nothing   -> maybe retry takeSlot (M.lookupMin waiting)
      transmit deck (keyImage (deckSpec deck) key (nativeBytes image))
      go key
    takeSlot next = next <$ modifyTVar' (slots deck) (M.delete (fst next))

-- | Shows a picture on a key, replacing whatever was there.
setKey :: Deck -> Key -> KeyArt -> IO ()
setKey deck key art = do
  unless (key `elem` imageKeys (deckSpec deck)) $ throwIO (NoSuchKey key)
  modifyMVar_ (players deck) $ \running -> do
    mapM_ cancel (M.lookup key running)
    if length (frames art) == 1
      then M.delete key running <$ mapM_ (offer . frameShown) (frames art)
      else (\p -> M.insert key p running) <$> asyncWithUnmask (\unmask -> unmask (play offer art))
  where offer image = atomically (modifyTVar' (slots deck) (M.insert key image))

-- | Plays to an absolute schedule, so timing errors do not add up.
play :: (Native -> IO ()) -> KeyArt -> IO ()
play offer (Animation l fs) = getMonotonicTime >>= go schedule
  where
    schedule = case l of
      Forever -> cycle (toList fs)
      Times n -> concat (replicate (max 1 n) (toList fs))
    go [] _ = pure ()
    go (Frame ms image : rest) due = do
      now <- getMonotonicTime
      let until' = due + fromIntegral ms / 1000
          late = now >= until' && not (null rest)
      unless late (offer image)
      let left = until' - now
      when (left > 0) $ threadDelay (ceiling (left * 1e6))
      -- After a long stall, carry on from here instead of racing to catch up.
      go rest (if left < -1 then now else until')

clearKey :: Deck -> Key -> IO ()
clearKey deck key = setKey deck key (solid (deckSpec deck) (PixelRGB8 0 0 0))

-- | As a percentage.
setBrightness :: Deck -> Int -> IO ()
setBrightness deck = transmit deck . brightness (deckSpec deck)

serialNumber, firmwareVersion :: Deck -> IO String
serialNumber    = ask serialQuery
firmwareVersion = ask firmwareQuery

ask :: (Spec -> Query) -> Deck -> IO String
ask query deck = withMVar (pipe deck) $ \_ ->
  answer q <$> readFeature (transport deck) (queryId q) (queryLength q)
  where q = query (deckSpec deck)

-- | Waits for the next event. It is an 'STM' action, so it composes with
-- timeouts and other sources.
nextEvent :: Deck -> STM Event
nextEvent = readTQueue . events
