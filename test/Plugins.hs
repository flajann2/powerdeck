{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Talks to the router as a plugin would, over a real socket. Needs no deck.
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async
import Control.Concurrent.STM
import Control.Exception (bracket)
import Control.Monad
import Data.IORef
import Data.Map.Strict qualified as M
import GHC.Clock (getMonotonicTime)
import System.Directory
import System.Environment
import System.Timeout
import Test.Hspec

import Data.Flow.Zio.Common
import Data.Flow.Zio.Socket

import PowerDeck.Daemon (Stroke (..))
import PowerDeck.Layout
import PowerDeck.Model (Key (..))
import PowerDeck.Plugins
import PowerDeck.Plugins.Message
import PowerDeck.Station

main :: IO ()
main = hspec $ describe "plugins" $ do
  it "are told of presses and releases, every one of them" $ meeting $ \station -> do
    a <- async (joined "a" (replicateM 2 . listenOnce))
    b <- async (joined "b" (replicateM 2 . listenOnce))
    threadDelay 500000
    atomically (forM_ [Down, Up] $ \s -> writeTChan (presses station) (Press s "A1" 2 "Musik für später" (Key 7)))
    let both = [Right (Pressed "A1" 2 "Musik für später" 7), Right (Released "A1" 2 "Musik für später" 7)]
    (,) <$> wait a <*> wait b `shouldReturn` (both, both)
  it "can show a page, and one that is not there changes nothing" $ meeting $ \station -> joined "a" $ \d -> do
    ask' d (ShowPage "A1" 2)
    page <$> viewOf station `shouldReturn` 2
    ask' d (ShowPage "" 1)
    page <$> viewOf station `shouldReturn` 1
    ask' d (ShowPage "A1" 9)
    ask' d (ShowPage "B2" 2)
    page <$> viewOf station `shouldReturn` 1
  it "can show a state, on a page that is not on show too" $ meeting $ \station -> joined "a" $ \d -> do
    first' <- viewOf station
    ask' d (ShowState "A1" 2 0 5)
    ask' d (ShowState "A1" 2 3 1)
    viewOf station `shouldReturn` first'
    ask' d (ShowState "A1" 2 0 2)
    later <- viewOf station
    page later `shouldBe` 1
    (showing <$> (M.lookup 2 (pages (layout later)) >>= M.lookup (Key 0))) `shouldBe` Just 2
  it "that send nonsense do no harm" $ meeting $ \station -> joined "a" $ \d -> do
    send d (Data (BSPayload 0 "nonsense"))
    receive d `shouldReturn` Right Ack
    ask' d (ShowPage "" 2)
    page <$> viewOf station `shouldReturn` 2
  it "are no longer heard once it is over, and that takes no time" $ do
    before <- newStation settings
    dir <- getTemporaryDirectory
    setEnv "POWERDECK_PLUGINS" ("ipc://" <> dir <> "/powerdeck-test.sock")
    began <- withPlugins (expectationFailure . ("said: " <>)) before $
      joined "a" (\d -> ask' d (ShowPage "A1" 2)) >> getMonotonicTime
    ended <- getMonotonicTime
    -- Cancelling it once did nothing, and gave up after two seconds.
    (ended - began) `shouldSatisfy` (< 1.9)
    timeout 500000 (joined "a" (\d -> ask' d (ShowPage "A1" 1))) `shouldReturn` Nothing
    page <$> viewOf before `shouldReturn` 2
  it "that cannot connect are no reason to stop" $ do
    station <- newStation settings
    said <- newIORef ""
    bracket (setEnv "POWERDECK_PLUGINS" "ipc:///no/such/place") (const (unsetEnv "POWERDECK_PLUGINS")) $ \_ ->
      withPlugins (writeIORef said) station (threadDelay 300000)
    readIORef said >>= (`shouldContain` "ipc:///no/such/place")

settings :: M.Map String Layout
settings = M.singleton "A1" blank { pages = M.fromList
  [ (1, M.empty)
  , (2, M.singleton (Key 0) (Button 1 (M.fromList [(1, emptyFace), (2, emptyFace)]))) ] }

viewOf :: Station -> IO View
viewOf station = readTVarIO (views station) >>= readTVarIO . (M.! "A1")

meeting :: (Station -> IO ()) -> IO ()
meeting act = do
  dir <- getTemporaryDirectory
  setEnv "POWERDECK_PLUGINS" ("ipc://" <> dir <> "/powerdeck-test.sock")
  station <- newStation settings
  timeout 10000000 (withPlugins (expectationFailure . ("said: " <>)) station (act station)) `shouldReturn` Just ()

-- | As a plugin, once PowerDeck has answered.
joined :: String -> (Socket 'Dealer -> IO a) -> IO a
joined name act = do
  Just endpoint <- whereToMeet
  Right me <- pure (uniqueIDFromString name)
  withDealer endpoint me $ \d -> do
    send d Hello
    receive d >>= (`shouldBe` Right Ack)
    act d

ask' :: Socket 'Dealer -> Wish -> IO ()
ask' d wish = send d (Data (BSPayload 0 (pack wish))) >> receive d >>= (`shouldBe` Right Ack)

listenOnce :: Socket 'Dealer -> IO (Either String Happened)
listenOnce d = receive d >>= \case
  Right (Data p) -> pure (unpack (bs p))
  other -> pure (Left (show other))
