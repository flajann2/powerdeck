-- | Looks after every deck: opens those that are plugged in, gives each its
-- view, and lets go of those that leave.
module PowerDeck.Station
  ( Station (..)
  , Press (..)
  , newStation
  , attend
  , welcome
  , settingsNow
  , follow
  , resting
  , attendance
  , dimOrWake
  , takeIn
  , addIn
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Maybe (isJust)
import Data.Set qualified as S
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
  , clients  :: TVar (S.Set Text)               -- ^ Other programs that are connected and have pages
  , presses  :: TChan Press                     -- ^ And releases. To be read from a copy, see 'dupTChan'
  }

-- | A key going down, or coming up again.
data Press = Press
  { stroke      :: Stroke
  , pressedOn   :: String   -- ^ Serial number
  , pressedFrom :: From     -- ^ Where it was, before the press led elsewhere
  , pressedKey  :: Key
  } deriving (Eq, Show)

newStation :: Settings -> IO Station
newStation s = Station
  <$> (newTVarIO =<< traverse (newTVarIO . open) (if M.null s then M.singleton "" blank else s))
  <*> newTVarIO M.empty <*> newTVarIO Nothing <*> newTVarIO S.empty <*> newBroadcastTChanIO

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
          \(serial, view) -> serveWith (\s from k -> writeTChan (presses station) (Press s serial from k)) tell view deck

    -- Being unplugged is nothing to complain about.
    complain d e = do
      threadDelay 700000
      still <- any ((== foundPath d) . foundPath) <$> findDecks
      when still $ atomically (writeTVar (trouble station) (Just (displayException (e :: HIDError))))

    claim d = welcome (foundSerial d) (foundSpec d) station

-- | Finds the view for a deck that has been plugged in: its own, or for one that is new
-- here a view to start from. If there is just one other deck, and that is not connected,
-- this may be instead of it, so it starts with a copy of the same pages.
welcome :: String -> Spec -> Station -> STM (String, TVar View)
welcome serial spec station = do
  known <- readTVar (views station)
  busy  <- readTVar (attached station)
  v <- case (M.lookup serial known, M.toList known) of
    (Just v, _) -> pure v
    (_, [("", v)]) -> v <$ writeTVar (views station) (M.singleton serial v)
    (_, [(name, other)]) | M.notMember name busy -> add known =<< remembered <$> readTVar other
    _ -> add known blank
  modifyTVar' (attached station) (M.insert serial spec)
  writeTVar (trouble station) Nothing
  pure (serial, v)
  where
    add known l = do
      v <- newTVar =<< opened station l
      v <$ writeTVar (views station) (M.insert serial v known)

-- | Everything as it stands, for saving.
settingsNow :: Station -> STM Settings
settingsNow station = traverse (fmap remembered . readTVar) . M.delete "" =<< readTVar (views station)

-- | Opened for the clients that are here.
opened :: Station -> Layout -> STM View
opened station l = (\here -> (open l) { around = here }) <$> readTVar (clients station)

-- | Says which clients are here from now on. The keys of the others are faded.
attendance :: S.Set Text -> Station -> STM ()
attendance here station = readTVar (clients station) >>= \before -> when (here /= before) $ do
  writeTVar (clients station) here
  readTVar (views station) >>= mapM_ (\v -> modifyTVar' v (\w -> w { around = here }))

-- | Has every deck show what goes with the application that has the focus now.
-- Empty is for none. It may go by several names.
follow :: Station -> [Text] -> STM ()
follow station names = readTVar (views station) >>= mapM_ (\v -> do
  before <- readTVar v
  let after = forApplicationCalled names before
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
    Just v  -> v <$ (writeTVar v =<< opened station l)
    Nothing -> newTVar =<< opened station l
  unless (M.null meant) $ writeTVar (views station) (M.union added known)
  pure (M.keys meant)

-- | Adds pages from elsewhere to those there are, with 'addPages'. They go to the
-- decks they were made for. If none of those is known here, they all go to the deck
-- given. Says which decks have more pages now, and which applications already had
-- one.
addIn :: String -> Settings -> Station -> STM ([String], [Text])
addIn here new station = do
  known <- M.delete "" <$> readTVar (views station)
  if M.null known then (\ds -> (ds, [])) <$> takeIn here new station else do
    let strangers = M.null (M.intersection known new)
    said <- forM (M.toList new) $ \(serial, l) -> do
      let to = if strangers && M.member here known then here else serial
      M.lookup to <$> readTVar (views station) >>= \case
        Nothing -> do
          v <- newTVar =<< opened station l
          ([to], []) <$ modifyTVar' (views station) (M.insert to v)
        Just v -> do
          before <- readTVar v
          let (after, kept) = addPages l before
          if after == before then pure ([], []) else ([to], kept) <$ writeTVar v after
    pure (S.toList (S.fromList (concatMap fst said)), concatMap snd said)
