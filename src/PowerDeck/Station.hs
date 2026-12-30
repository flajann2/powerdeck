-- | Looks after every deck: opens those that are plugged in, gives each its
-- view, and lets go of those that leave.
module PowerDeck.Station
  ( Station (..)
  , Press (..)
  , newStation
  , attend
  , settingsNow
  , follow
  , resting
  , dimOrWake
  , takeIn
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Maybe (isJust)
import Data.Text (Text)

import PowerDeck.Daemon
import PowerDeck.Deck
import PowerDeck.HID
import PowerDeck.Layout
import PowerDeck.Model
import PowerDeck.Settings (Settings)

data Station = Station
  { views    :: TVar (Map String (TVar View))   -- ^ By serial number
  , attached :: TVar (Map String Spec)          -- ^ Those working now
  , trouble  :: TVar (Maybe String)             -- ^ Why a deck could not be used
  , presses  :: TChan Press                     -- ^ And releases. To be read from a copy, see 'dupTChan'
  }

-- | A key going down, or coming up again.
data Press = Press
  { stroke      :: Stroke
  , pressedOn   :: String   -- ^ Serial number
  , pressedPage :: Int      -- ^ Where it was, before the press led elsewhere
  , pressedTitle :: Text    -- ^ And what that page was called
  , pressedKey  :: Key
  } deriving (Eq, Show)

newStation :: Settings -> IO Station
newStation s = Station
  <$> (newTVarIO =<< traverse (newTVarIO . open) (if M.null s then M.singleton "" blank else s))
  <*> newTVarIO M.empty <*> newTVarIO Nothing <*> newBroadcastTChanIO

-- | Keeps at it until stopped.
attend :: (Notice -> IO ()) -> Station -> IO a
attend tell station = bracket (newTVarIO M.empty) (mapM_ cancel <=< readTVarIO) $ \running -> forever $ do
  -- Forget the decks that have gone.
  alive <- M.traverseMaybeWithKey (\_ a -> maybe (Just a) (const Nothing) <$> poll a) =<< readTVarIO running
  atomically $ writeTVar running alive
  found <- findDecks
  when (null found && M.null alive) $ atomically (writeTVar (trouble station) Nothing)
  forM_ [d | d <- found, M.notMember (foundPath d) alive] $ \d -> do
    a <- async (look' d)
    atomically $ modifyTVar' running (M.insert (foundPath d) a)
  threadDelay (if null found then 2000000 else 5000000)
  where
    look' d = handle (complain d) $
      withDeck d $ \deck ->
        bracket (atomically (claim d)) (\(serial, _) -> atomically (modifyTVar' (attached station) (M.delete serial))) $
          \(serial, view) -> serveWith (\s (p, title) k -> writeTChan (presses station) (Press s serial p title k)) tell view deck

    -- Being unplugged is nothing to complain about.
    complain d e = do
      threadDelay 700000
      still <- any ((== foundPath d) . foundPath) <$> findDecks
      when still $ atomically (writeTVar (trouble station) (Just (displayException (e :: HIDError))))

    -- Its own view, or the only one if no deck has that, or a new one.
    claim d = do
      known <- readTVar (views station)
      busy  <- readTVar (attached station)
      let serial = foundSerial d
          use name v = do
            modifyTVar' (attached station) (M.insert name (foundSpec d))
            writeTVar (trouble station) Nothing
            pure (name, v)
      case (M.lookup serial known, M.toList known) of
        (Just v, _) -> use serial v
        (_, [("", v)]) -> writeTVar (views station) (M.singleton serial v) >> use serial v
        (_, [(name, v)]) | M.notMember name busy -> use name v
        _ -> do
          v <- newTVar (open blank)
          writeTVar (views station) (M.insert serial v known)
          use serial v

-- | Everything as it stands, for saving.
settingsNow :: Station -> STM Settings
settingsNow station = traverse (fmap remembered . readTVar) . M.delete "" =<< readTVar (views station)

-- | Has every deck show what goes with the application that has the focus now.
-- Empty is for none.
follow :: Station -> Text -> STM ()
follow station app = readTVar (views station) >>= mapM_ (\v -> do
  before <- readTVar v
  let after = forApplication app before
  when (after /= before) $ writeTVar v after)

-- | Nothing if no deck is connected, or else whether all that are have been dimmed.
resting :: Station -> STM (Maybe Bool)
resting station = connected station >>= \vs ->
  if null vs then pure Nothing else Just . all ((/= Awake) . rest) <$> mapM readTVar vs

-- | Dims every deck there is, or wakes them all if they are dimmed.
dimOrWake :: Station -> STM ()
dimOrWake station = resting station >>= \dark -> connected station >>= mapM_ (\v ->
  modifyTVar' v (\w -> w { rest = if dark == Just True then Awake else Asleep }))

connected :: Station -> STM [TVar View]
connected station = (\vs here -> M.elems (M.intersection vs here)) <$> readTVar (views station) <*> readTVar (attached station)

-- | Takes over pages from elsewhere: each layout for the deck it was made for,
-- replacing what that had. If there is just one, made for a deck that is not
-- known here, it goes to the deck given. Says which decks have new pages now.
takeIn :: String -> Settings -> Station -> STM [String]
takeIn here new station = do
  -- The nameless one stands in for a deck while there are none.
  known <- M.delete "" <$> readTVar (views station)
  let strangers = M.null (M.intersection known new)
      meant = case M.elems new of
        [l] | strangers, isJust (M.lookup here known) -> M.singleton here l
        _ -> new
  added <- flip M.traverseWithKey meant $ \serial l -> case M.lookup serial known of
    Just v  -> v <$ writeTVar v (open l)
    Nothing -> newTVar (open l)
  unless (M.null meant) $ writeTVar (views station) (M.union added known)
  pure (M.keys meant)
