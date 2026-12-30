{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
-- | A small plugin to start from. It says which keys are pressed and released, and a number
-- typed here shows that page.
module Main (main) where

import Control.Concurrent (forkIO)
import Control.Concurrent.Async
import Control.Concurrent.STM
import Control.Monad
import Data.Text qualified as T
import System.Exit (die)
import System.IO
import Text.Read (readMaybe)

import Data.Flow.Zio.Common
import Data.Flow.Zio.Socket

import PowerDeck.Plugins.Message

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  endpoint <- whereToMeet >>= maybe (die "Set POWERDECK_PLUGINS to where PowerDeck listens.") pure
  me <- either die pure (uniqueIDFromString "example")
  typed <- newTQueueIO
  _ <- forkIO (forever (getLine >>= atomically . writeTQueue typed))
  putStrLn ("Connecting to " <> endpoint <> ". Press a key on the deck, or type the number of a page.")
  -- Not on the main thread, so that Ctrl-C works even if PowerDeck is not there.
  wait =<< async (withDealer endpoint me (talk typed))

talk :: TQueue String -> Socket 'Dealer -> IO ()
talk typed powerdeck = send powerdeck Hello >> go 0
  where
    go n = do
      ready <- waitReadable powerdeck 10
      when ready $ receive powerdeck >>= \case
        Right Ack      -> pure ()
        Right (Data p) -> either (hPutStrLn stderr) heard (unpack (bs p))
        other          -> hPutStrLn stderr ("Did not expect " <> show other)
      atomically (tryReadTQueue typed) >>= \case
        Just line | Just page <- readMaybe line -> do
          send powerdeck (Data (BSPayload n (pack (ShowPage "" page))))
          go (n + 1)
        _ -> go n

heard :: Happened -> IO ()
heard = \case
  Pressed deck page name key  -> say "pressed" deck page name key
  Released deck page name key -> say "released" deck page name key
  _ -> pure ()   -- the rest is for clients: see PowerDeck.Plugins.Client
  where say what deck page name key = putStrLn
          ("Key " <> show key <> " " <> what <> ", page " <> show page <> " (" <> T.unpack name <> ") of deck " <> T.unpack deck)
