{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
-- | The router that plugins connect to: tells them about key presses and
-- releases, does what they ask for, and looks after the pages of clients.
module PowerDeck.Plugins.Router (withPlugins, grant) where

import Control.Concurrent.Async
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Data.IORef
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Set qualified as S
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Clock (getMonotonicTime)
import System.IO (hPutStrLn, stderr)
import System.Timeout (timeout)

import Data.Flow.Zio.Common
import Data.Flow.Zio.Socket hiding (Attach)

import PowerDeck.Daemon (From (..), Stroke (..))
import PowerDeck.Layout
import PowerDeck.Model
import PowerDeck.Plugins.Message
import PowerDeck.Plugins.Sheets
import PowerDeck.Station

-- | Plugins can connect for as long as the action runs. If that cannot be, the
-- user is told and everything else goes on.
withPlugins :: (String -> IO ()) -> Station -> IO a -> IO a
withPlugins say station act = whereToMeet >>= \case
  Nothing -> act
  Just endpoint -> do
    news <- atomically (dupTChan (presses station))
    -- Closing waits up to a second for messages on their way. This is in case it
    -- ever takes longer: a plugin that no longer reads is no reason not to stop.
    -- Unmasked, as bracket would have it deaf to being cancelled.
    bracket (asyncWithUnmask (\unmask -> unmask (listen endpoint news))) (timeout 2000000 . cancel) (const act)
  where
    listen endpoint news = handleJust unlessStopped
      (\e -> say ("Plugins cannot connect at " <> endpoint <> ": " <> displayException e))
      (withRouter endpoint (route station news)) `finally` atomically (attendance S.empty station)
    unlessStopped e = case fromException e of
      Just stopped -> let _ = stopped :: SomeAsyncException in Nothing
      Nothing -> Just e

-- | A client, from 'Attach' on.
data Client = Client
  { lastHeard :: Double
  , settled   :: Bool     -- ^ Its pages are in place
  }

-- | All on one thread, as ZeroMQ sockets must be.
route :: Station -> TChan Press -> Socket 'Router -> IO ()
route station news router = do
  plugins <- newIORef S.empty
  guests  <- newIORef (M.empty :: Map UniqueID Client)
  shapes  <- newIORef =<< atomically (shapesOf station)
  count   <- newIORef 0
  let tellTo who what = do
        n <- readIORef count
        writeIORef count (n + 1)
        send router (who, Data (BSPayload n (pack what)))
      meet who = modifyIORef' plugins (S.insert who)

      broadcast p = do
        let Key k = pressedKey p
            from = pressedFrom p
            deck = T.pack (pressedOn p)
            told = [(who, c) | (name, c) <- fromTells from, Right who <- [uniqueIDFromString (T.unpack name)]]
            command = case stroke p of { Down -> CommandDown; Up -> CommandUp }
            what = case stroke p of { Down -> Pressed; Up -> Released }
        -- First those whose key it is, as they may be playing music.
        forM_ told $ \(who, c) -> tellTo who (command c deck (fromPage from) k)
        others <- S.filter (`notElem` map fst told) <$> readIORef plugins
        forM_ others $ \who -> tellTo who (what deck (fromPage from) (fromTitle from) k)

      hear = getMonotonicTime >>= \now -> receive router >>= \case
        Left why -> wrong why
        Right (who, message) -> do
          modifyIORef' guests (M.adjust (\c -> c { lastHeard = now }) who)
          case message of
            Hello -> meet who >> send router (who, Ack)
            Data wish -> do
              meet who
              -- Before anything it leads to.
              send router (who, Ack)
              either (from' who) (serve now who) (unpack (bs wish))
            other -> from' who ("did not expect " <> show other)
      from' who why = wrong (displayUniqueID who <> ": " <> why)
      wrong why = hPutStrLn stderr ("plugin: " <> why)
      refuse who why = tellTo who (Refused why) >> from' who (T.unpack why)

      nameOf who = case uniqueIDFromString (displayUniqueID who) of
        Right same | same == who -> Just (T.pack (displayUniqueID who))
        _ -> Nothing
      settle who yes = do
        modifyIORef' guests (M.adjust (\c -> c { settled = yes }) who)
        present'
      present' = do
        here <- M.keys . M.filter settled <$> readIORef guests
        atomically (attendance (S.fromList (mapMaybe nameOf here)) station)
      goodbye who = modifyIORef' guests (M.delete who) >> modifyIORef' plugins (S.delete who) >> present'

      serve now who wish = readIORef guests >>= \known -> case wish of
        Attach version
          | version /= protocolVersion -> refuse who ("this is version " <> number protocolVersion
              <> " of the protocol, and you speak " <> number version)
          | isJust (nameOf who) -> do
              modifyIORef' guests (M.insertWith (\_ before -> before { lastHeard = now }) who (Client now False))
              readIORef shapes >>= tellTo who . Decks protocolVersion
          | otherwise -> refuse who "the name of a client has to be text that can be shown"
        _ | needsPlace wish, M.notMember who known -> tellTo who WhoAreYou
        StillHere -> pure ()
        Leave -> goodbye who
        Resume mark -> whole who $ \name -> do
          there <- atomically (inPlace station name mark)
          if there then settle who True >> tellTo who Welcome else tellTo who SendPages
        Offer mark sheets pics -> whole who $ \name -> case faulty sheets pics of
          Just why -> refuse who why
          Nothing -> keepPictures name pics >>= \case
            Left why -> refuse who why
            Right files -> do
              used <- atomically (place station name mark files sheets)
              dropPictures name used
              settle who True >> tellTo who Welcome
        ShowSheet deck i -> whole who $ \name -> atomically (onSheet station name deck i (\n v -> goTo n v)) >>= mapM_ (refuse who)
        ShowFaceOf deck i k n -> whole who $ \name -> atomically (onSheet station name deck i (stateOn (Key k) n)) >>= mapM_ (refuse who)
        _ -> atomically (grant station wish) >>= mapM_ (from' who)
      whole who act = mapM_ act (nameOf who)

      -- As many as are waiting, but not so many that presses have to wait.
      hearAll :: Int -> IO ()
      hearAll 0 = pure ()
      hearAll n = waitReadable router 0 >>= \more -> when more (hear >> passOn >> hearAll (n - 1))
      passOn = atomically (flushed news) >>= mapM_ broadcast

      -- Who has gone, and what has changed for the others.
      look' = do
        now <- getMonotonicTime
        silent <- M.keys . M.filter (\c -> now - lastHeard c > patience) <$> readIORef guests
        mapM_ goodbye silent
        before <- readIORef shapes
        after <- atomically (shapesOf station)
        when (after /= before) $ do
          writeIORef shapes after
          readIORef guests >>= mapM_ (`tellTo` Decks protocolVersion after) . M.keys

      go next = do
        passOn
        -- This cannot wait for a socket and for a press at once, so how long it waits
        -- for the one is how late the other can be. A client may be an instrument.
        -- Without plugins there is no hurry.
        playing <- not . M.null <$> readIORef guests
        alone <- S.null <$> readIORef plugins
        ready <- waitReadable router (if playing then 1 else if alone then 250 else 10)
        when ready (hearAll 100)
        now <- getMonotonicTime
        if now < next then go next else look' >> go (now + 0.25)
  go 0

number :: Int -> Text
number = T.pack . show

-- | What only those can ask for who have attached.
needsPlace :: Wish -> Bool
needsPlace = \case
  ShowPage _ _ -> False
  ShowState {} -> False
  Attach _     -> False
  Leave        -> False
  _            -> True

flushed :: TChan a -> STM [a]
flushed c = tryReadTChan c >>= maybe (pure []) (\x -> (x :) <$> flushed c)

-- | The decks there are. Before any has been connected there is a nameless one, whose
-- pages the first will take over.
shapesOf :: Station -> STM [DeckShape]
shapesOf station = do
  here <- readTVar (attached station)
  known <- readTVar (views station)
  forM (M.toList known) $ \(serial, v) -> do
    l <- layout <$> readTVar v
    let spec = fromMaybe (if M.null (M.filter (not . M.null) (pages l)) then originalV2 else guessSpec l) (M.lookup serial here)
    pure (DeckShape (T.pack serial) (columns spec) (rows spec) (fromMaybe 0 (keyPixels spec)) (M.member serial here))

-- | Whether every deck has the pages that go with this mark.
inPlace :: Station -> Text -> Text -> STM Bool
inPlace station name mark = readTVar (views station) >>= fmap (all (placedAs name mark . layout)) . mapM readTVar . M.elems

-- | Puts a client's pages on the decks they are for. Returns all its pictures that are
-- in use anywhere, also on keys that have been copied.
place :: Station -> Text -> Text -> Map Text FilePath -> [Sheet] -> STM (S.Set FilePath)
place station name mark files sheets = do
  known <- readTVar (views station)
  after <- forM (M.toList known) $ \(serial, var) -> do
    v <- readTVar var
    let v' = placeClient name mark (asPages name files (T.pack serial) (homePage (layout v)) sheets) v
    v' <$ when (v' /= v) (writeTVar var v')
  pure (S.fromList (M.elems files <> mapMaybe icon (concatMap everyLook after)))

-- | Does something with a page of a client, or says why not.
onSheet :: Station -> Text -> Text -> Text -> (Int -> View -> Maybe View) -> STM (Maybe Text)
onSheet station name deck i change = fmap T.pack <$> onDecks station deck "there is no such page, key or state" (\v ->
  case [n | (n, c) <- M.toList (pageClients (layout v)), claimClient c == name, claimSheet c == i] of
    n : _ -> change n v
    [] -> Nothing)

-- | Does it, or says why not.
grant :: Station -> Wish -> STM (Maybe String)
grant station = \case
  ShowPage serial n -> onDecks station serial ("there is no page " <> show n) (goTo n)
  ShowState serial p k n -> onDecks station serial
    ("there is no state " <> show n <> " on key " <> show k <> " of page " <> show p)
    (stateOn (Key k) n p)
  _ -> pure (Just "only a client can ask for that")

onDecks :: Station -> Text -> String -> (View -> Maybe View) -> STM (Maybe String)
onDecks station serial why change = do
  known <- readTVar (views station)
  let wanted | T.null serial = known
             | otherwise = M.filterWithKey (\s _ -> s == T.unpack serial) known
  done <- forM (M.elems wanted) $ \v ->
    change <$> readTVar v >>= maybe (pure False) ((True <$) . writeTVar v)
  pure $ if M.null wanted then Just ("there is no deck " <> T.unpack serial)
         else if or done then Nothing else Just why

-- | Switches a key to a state, on a page that need not be on show.
stateOn :: Key -> Int -> Int -> View -> Maybe View
stateOn key n p v = do
  there <- M.lookup p (pages (layout v)) >>= M.lookup key
  guard (M.member n (faces there))
  pure (chooseFace key n v { page = p }) { page = page v }
