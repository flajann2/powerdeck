{-# LANGUAGE DataKinds #-}
-- | The router that plugins connect to: tells them about key presses and
-- releases, and does
-- what they ask for.
module PowerDeck.Plugins.Router (withPlugins, grant) where

import Control.Concurrent.Async
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Data.IORef
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Text qualified as T
import System.IO (hPutStrLn, stderr)
import System.Timeout (timeout)

import Data.Flow.Zio.Common
import Data.Flow.Zio.Socket

import PowerDeck.Daemon (Stroke (..))
import PowerDeck.Layout
import PowerDeck.Model (Key (..))
import PowerDeck.Plugins.Message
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
      (withRouter endpoint (route station news))
    unlessStopped e = case fromException e of
      Just stopped -> let _ = stopped :: SomeAsyncException in Nothing
      Nothing -> Just e

-- | All on one thread, as ZeroMQ sockets must be.
route :: Station -> TChan Press -> Socket 'Router -> IO ()
route station news router = do
  plugins <- newIORef S.empty
  count <- newIORef 0
  let meet who = modifyIORef' plugins (S.insert who)
      broadcast p = do
        n <- readIORef count
        writeIORef count (n + 1)
        let Key k = pressedKey p
            what = case stroke p of { Down -> Pressed; Up -> Released }
            told = Data (BSPayload n (pack (what (T.pack (pressedOn p)) (pressedPage p) (pressedTitle p) k)))
        readIORef plugins >>= mapM_ (\who -> send router (who, told))

      hear = receive router >>= \case
        Left why -> wrong why
        Right (who, Hello) -> meet who >> send router (who, Ack)
        Right (who, Data wish) -> do
          meet who
          either (from who) (atomically . grant station >=> mapM_ (from who)) (unpack (bs wish))
          send router (who, Ack)
        Right (who, other) -> from who ("did not expect " <> show other)
      from who why = wrong (displayUniqueID who <> ": " <> why)
      wrong why = hPutStrLn stderr ("plugin: " <> why)

      -- As many as are waiting, but not so many that presses have to wait.
      hearAll :: Int -> IO ()
      hearAll 0 = pure ()
      hearAll n = waitReadable router 0 >>= \more -> when more (hear >> hearAll (n - 1))

  forever $ do
    atomically (flushed news) >>= mapM_ broadcast
    -- Without plugins there is no hurry.
    alone <- S.null <$> readIORef plugins
    ready <- waitReadable router (if alone then 250 else 10)
    when ready (hearAll 100)

flushed :: TChan a -> STM [a]
flushed c = tryReadTChan c >>= maybe (pure []) (\x -> (x :) <$> flushed c)

-- | Does it, or says why not.
grant :: Station -> Wish -> STM (Maybe String)
grant station = \case
  ShowPage serial n -> on serial ("there is no page " <> show n) (goTo n)
  ShowState serial p k n -> on serial
    ("there is no state " <> show n <> " on key " <> show k <> " of page " <> show p)
    (stateOn p (Key k) n)
  where
    on serial why change = do
      known <- readTVar (views station)
      let wanted | T.null serial = known
                 | otherwise = M.filterWithKey (\s _ -> s == T.unpack serial) known
      done <- forM (M.elems wanted) $ \v ->
        change <$> readTVar v >>= maybe (pure False) ((True <$) . writeTVar v)
      pure $ if M.null wanted then Just ("there is no deck " <> T.unpack serial)
             else if or done then Nothing else Just why

    stateOn p key n v = do
      there <- M.lookup p (pages (layout v)) >>= M.lookup key
      guard (M.member n (faces there))
      pure (chooseFace key n v { page = p }) { page = page v }
