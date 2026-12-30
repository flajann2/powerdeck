{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Talks to the router as a plugin would, over a real socket. Needs no deck.
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async
import Control.Concurrent.STM
import Control.Exception (bracket)
import Control.Monad
import Data.ByteString qualified as B
import Data.IORef
import Data.List (sort)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Clock (getMonotonicTime)
import System.Directory
import System.Environment
import System.Timeout
import Test.Hspec hiding (Spec, around)

import Data.Flow.Zio.Common
import Data.Flow.Zio.Socket

import PowerDeck.Daemon (From (..), Stroke (..), serveWith)
import PowerDeck.Deck (runDeck)
import PowerDeck.Layout
import PowerDeck.Model hiding (Spec)
import PowerDeck.Plugins
import PowerDeck.Plugins.Client (Client, Design (..), Heard (..), Place (..), redesign, showFace, showSheet, withClient)
import PowerDeck.Plugins.Message
import PowerDeck.Settings
import PowerDeck.Station
import PowerDeck.Transport (Transport (..))

main :: IO ()
main = do
  makeAbsolute "dist-newstyle/data-home" >>= setEnv "XDG_DATA_HOME"
  hspec (plugins >> clients')

clients' :: SpecWith ()
clients' = describe "clients" $ do
  it "get a page of what they send, with pictures, and hear their keys, and nobody else does" $ meeting $ \station -> do
    other <- async (joined "other" (replicateM 2 . listenOnce))
    threadDelay 500000
    asClient "music" (\_ -> pure piano) $ \heard _ -> do
      next heard `shouldReturn` Ready
      v <- viewOf station
      M.elems (pageNames (layout v)) `shouldBe` ["Piano", "Scores"]
      page v `shouldBe` 1
      let k = keyOn 3 0 v
      [actions f | f <- M.elems (faces k)] `shouldBe` [[Tell "music" "note 60"]]
      Just file <- pure (icon . look =<< M.lookup 1 (faces k))
      B.readFile file `shouldReturn` "<svg/>"
      -- What leads from one page to another, and home.
      [actions f | n <- [1, 2], f <- M.elems (faces (keyOn 3 n v))] `shouldBe` [[GoTo 4], [GoTo 1, Tell "music" "bye"]]
      pressing' station 3 (Key 0) Down >> pressing' station 3 (Key 0) Up
      next heard `shouldReturn` KeyDown "note 60" (Place "A1" 3 0)
      next heard `shouldReturn` KeyUp "note 60" (Place "A1" 3 0)
    wait other `shouldReturn` [Right (Pressed "A1" 3 "Piano" 0), Right (Released "A1" 3 "Piano" 0)]
  it "that go leave their page behind in grey, and need not send it again" $ meeting $ \station -> do
    let greys = (\v -> [faded l | l <- M.elems (looksOn 3 v)]) <$> viewOf station
    asClient "music" (\_ -> pure piano) $ \heard _ -> (next heard `shouldReturn` Ready) >> (greys `shouldReturn` [False, False, False])
    threadDelay 100000
    -- The one that only leads to the other page still does that.
    greys `shouldReturn` [True, False, True]
    v <- viewOf station
    (tells (Key 0) v { page = 3 }, snd (press (Key 0) v { page = 3 })) `shouldBe` ([], [])
    page (fst (press (Key 2) v { page = 3 })) `shouldBe` 1
    -- The user has given the page another name, which would be lost if it came again.
    changeView station (renamePage 3 "Klavier")
    said <- rawClient "music" $ \d -> do
      wish' d (Attach protocolVersion)
      decks' <- answer d
      wish' d (Resume "something else")
      no <- answer d
      let mark = maybe "" claimMark (M.lookup 3 (pageClients (layout v)))
      wish' d (Resume mark)
      (,,) decks' no <$> answer d
    said `shouldBe` (Decks 1 [DeckShape "A1" 3 2 80 False], SendPages, Welcome)
    pageTitle . layout <$> viewOf station <*> pure 3 `shouldReturn` "Klavier"
  it "find their page again after PowerDeck has been restarted, with its settings read from a file" $ do
    before' <- newStation settings
    _ <- setPlace
    _ <- withPlugins fine before' (asClient "music" (\_ -> pure piano) (\heard _ -> next heard))
    kept <- atomically (settingsNow before')
    decodeSettings (encodeSettings kept) `shouldBe` Right kept
    later <- newStation kept
    around <$> viewOf later `shouldReturn` S.empty
    heard <- newTQueueIO
    -- This one is there first, and waits.
    withClient "music" (\_ -> pure piano) (atomically . writeTQueue heard) $ \_ -> do
      threadDelay 300000
      withPlugins fine later $ do
        timeout 5000000 (next heard) `shouldReturn` Just Ready
        around <$> viewOf later `shouldReturn` S.singleton "music"
        atomically (settingsNow later) `shouldReturn` kept
      timeout 6000000 (next heard) `shouldReturn` Just Gone
      again <- newStation kept
      withPlugins fine again $ timeout 5000000 (next heard) `shouldReturn` Just Ready
  it "that fall silent count as gone, until they say something" $ meeting $ \station -> rawClient "quiet" $ \d -> do
    wish' d (Attach protocolVersion) >> void (answer d)
    wish' d (Offer "1" [Sheet "" "p" "" [pad 0 "x" (padFace "X")]] [])
    answer d `shouldReturn` Welcome
    around <$> viewOf station `shouldReturn` S.singleton "quiet"
    threadDelay 4200000
    around <$> viewOf station `shouldReturn` S.empty
    wish' d StillHere
    answer d `shouldReturn` WhoAreYou
  it "can change their pages, which keep their place" $ meeting $ \station -> do
    octave <- newIORef (4 :: Int)
    let design _ = readIORef octave >>= \o -> pure (Design ([Sheet "" "keys" "Keys" [pad 0 (T.pack (show (12 * o + 12))) (padFace (T.pack ("C" <> show o)))]]
                                                             <> [Sheet "" "more" "More" [] | o == 4]) [])
    asClient "music" design $ \heard c -> do
      next heard `shouldReturn` Ready
      changeView station (\v -> v { page = 3 })
      M.keys . pages . layout <$> viewOf station `shouldReturn` [1, 2, 3, 4]
      writeIORef octave 5 >> redesign c
      next heard `shouldReturn` Ready
      v <- viewOf station
      (page v, M.keys (pages (layout v))) `shouldBe` (3, [1, 2, 3])
      tells (Key 0) v `shouldBe` [("music", "72")]
  it "are told the size of each deck, and again when that changes, to lay their pages out for it" $ meeting $ \station -> do
    -- As many keys as there are, on each deck.
    let filled ds = pure (Design [Sheet (deckSerial d) "all" "All" [pad k (T.pack (show k)) (padFace "x") | k <- [0 .. deckColumns d * deckRows d - 1]] | d <- ds] [])
        attach' f = atomically (modifyTVar' (attached station) f)
        keysOn serial = readTVarIO (views station) >>= mapM readTVarIO . M.lookup serial >>= \v ->
          pure (sum . map M.size . M.elems . pages . layout <$> v)
        plugIn serial = atomically $ newTVar (open blank) >>= \v -> modifyTVar' (views station) (M.insert serial v)
    attach' (M.insert "A1" mini)
    asClient "music" filled $ \heard _ -> do
      next heard `shouldReturn` Ready
      keysOn "A1" `shouldReturn` Just 7     -- with the one on page 2
      -- An XL in its place, which takes over its pages.
      attach' (M.insert "A1" xl)
      next heard `shouldReturn` Ready
      keysOn "A1" `shouldReturn` Just 33
      -- And others beside it.
      forM_ [("B2", plus, 8), ("C3", originalV2, 15)] $ \(serial, spec, n) -> do
        plugIn serial >> attach' (M.insert serial spec)
        let settled' = next heard >> keysOn serial >>= \k -> unless (k == Just n) settled'
        timeout 3000000 settled' `shouldReturn` Just ()
      keysOn "A1" `shouldReturn` Just 33
      -- One that is unplugged keeps them.
      attach' (M.delete "A1")
      next heard `shouldReturn` Ready
      keysOn "A1" `shouldReturn` Just 33
  it "can show a page of theirs and switch a state" $ meeting $ \station -> do
    let two' = Design [Sheet "" "a" "A" [Pad 4 "go" NextFace 1 [padFace "Off", padFace "On"]]] []
    asClient "music" (\_ -> pure two') $ \heard c -> do
      next heard `shouldReturn` Ready
      showSheet c "" "a" >> threadDelay 50000
      page <$> viewOf station `shouldReturn` 3
      changeView station (fst . press (Key 4))
      showing . keyOn 3 4 <$> viewOf station `shouldReturn` 2
      showFace c "A1" "a" 4 1 >> threadDelay 50000
      showing . keyOn 3 4 <$> viewOf station `shouldReturn` 1
      showFace c "" "a" 4 9
      next heard >>= (`shouldSatisfy` \case { Trouble _ -> True; _ -> False })
  it "are told what is wrong with a page, and nothing of it is used" $ meeting $ \station -> rawClient "bad" $ \d -> do
    before' <- viewOf station
    wish' d (Offer "1" [] [])
    answer d `shouldReturn` WhoAreYou
    wish' d (Attach 99)
    answer d >>= (`shouldSatisfy` \case { Refused _ -> True; _ -> False })
    wish' d (Attach protocolVersion) >> void (answer d)
    forM_ [ [], [Sheet "" "a" "" [pad 300 "x" (padFace "")]], [Sheet "" "a" "" [(pad 0 "x" (padFace "")) { padNext = ToSheet "b" }]]
          , [Sheet "" "a" "" [pad 0 "x" (padFace "") { padPicture = "none" }]], [Sheet "" "a" "" [pad 0 "x" (padFace "") { padPaper = "octarine" }]]
          , [Sheet "" "a" "" [Pad 0 "x" Stay 1 []]], [Sheet "" "a" "" [], Sheet "" "a" "" []] ] $ \sheets -> do
      wish' d (Offer "1" sheets [])
      answer d >>= (`shouldSatisfy` \case { Refused why -> not (T.null why); _ -> False })
    viewOf station `shouldReturn` before'
  it "hear a press within a few milliseconds, also in a flurry with keys that change" $ meeting $ \station -> do
    let notes = Design [Sheet "" "keys" "Keys" [Pad k (T.pack (show k)) NextFace 1 [padFace "a", padFace "b"] | k <- [0 .. 14]]] []
    arrived <- newTQueueIO
    input <- newTQueueIO
    ready' <- newEmptyTMVarIO
    withClient "music" (\_ -> pure notes) (\case
        Ready -> atomically (writeTMVar ready' ())
        KeyDown _ _ -> getMonotonicTime >>= atomically . writeTQueue arrived
        _ -> pure ()) $ \_ -> do
      atomically (takeTMVar ready')
      changeView station (\v -> v { page = 3 })
      Just view <- M.lookup "A1" <$> readTVarIO (views station)
      let transport = Transport (const (pure ())) (const (pure ())) (\_ n -> pure (B.replicate n 0))
            (timeout 50000 (atomically (readTQueue input)))
          held ks = B.pack ([1, 0, 15, 0] ++ [if k `elem` ks then 1 else 0 | k <- [0 .. 14 :: Int]])
          passed s from k = writeTChan (presses station) (Press s "A1" from k)
      late <- runDeck originalV2 transport $ \deck -> withAsync (serveWith passed (\_ -> pure ()) view deck) $ \_ -> do
        threadDelay 500000
        forM [0 .. 199 :: Int] $ \i -> do
          began <- getMonotonicTime
          atomically (writeTQueue input (held [i `mod` 15]))
          Just at <- timeout 1000000 (atomically (readTQueue arrived))
          threadDelay 9000
          pure ((at - began) * 1000)
      let sorted = sort late
      putStrLn ("      " <> concat [n <> " " <> show (fromIntegral (round (x * 100) :: Int) / 100 :: Double) <> " ms  "
        | (n, x) <- [("median", sorted !! 100), ("95%", sorted !! 190), ("worst", last sorted)]])
      sorted !! 100 `shouldSatisfy` (< 5)

plugins :: SpecWith ()
plugins = describe "plugins" $ do
  it "are told of presses and releases, every one of them" $ meeting $ \station -> do
    a <- async (joined "a" (replicateM 2 . listenOnce))
    b <- async (joined "b" (replicateM 2 . listenOnce))
    threadDelay 500000
    atomically (forM_ [Down, Up] $ \s -> writeTChan (presses station) (Press s "A1" (From 2 "Musik für später" []) (Key 7)))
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

-- | Two pages: a key with a picture, one that leads to the other, and one home.
piano :: Design
piano = Design
  [ Sheet "" "piano" "Piano" [ pad 0 "note 60" (padFace "C") { padPicture = "c" }, Pad 1 "" (ToSheet "scores") 1 [padFace "Scores"]
                             , Pad 2 "bye" Home 1 [padFace "Home"] ]
  , Sheet "" "scores" "Scores" [] ] [Picture "c" "<svg/>"]

keyOn :: Int -> Int -> View -> Button
keyOn p k v = pages (layout v) M.! p M.! Key k

changeView :: Station -> (View -> View) -> IO ()
changeView station f = readTVarIO (views station) >>= \vs -> atomically (modifyTVar' (vs M.! "A1") f)

-- | As the deck would, with that page on show.
pressing' :: Station -> Int -> Key -> Stroke -> IO ()
pressing' station p k s = viewOf station >>= \v ->
  atomically (writeTChan (presses station) (Press s "A1" (From p (pageTitle (layout v) p) (tells k v { page = p })) k))

next :: TQueue Heard -> IO Heard
next = atomically . readTQueue

asClient :: Text -> ([DeckShape] -> IO Design) -> (TQueue Heard -> Client -> IO a) -> IO a
asClient name design act = newTQueueIO >>= \heard -> withClient name design (atomically . writeTQueue heard) (act heard)

-- | One that says exactly what it is told to.
rawClient :: String -> (Socket 'Dealer -> IO a) -> IO a
rawClient = joined

wish' :: Socket 'Dealer -> Wish -> IO ()
wish' d w = send d (Data (BSPayload 0 (pack w)))

-- | The next that is not only to say that something has arrived.
answer :: Socket 'Dealer -> IO Happened
answer d = receive d >>= \case
  Right (Data p) -> either fail pure (unpack (bs p))
  _ -> answer d

fine :: String -> IO ()
fine = expectationFailure . ("said: " <>)

setPlace :: IO String
setPlace = do
  dir <- getTemporaryDirectory
  let at = "ipc://" <> dir <> "/powerdeck-test.sock"
  at <$ setEnv "POWERDECK_PLUGINS" at

meeting :: (Station -> IO ()) -> IO ()
meeting act = do
  dir <- getTemporaryDirectory
  setEnv "POWERDECK_PLUGINS" ("ipc://" <> dir <> "/powerdeck-test.sock")
  station <- newStation settings
  timeout 20000000 (withPlugins (expectationFailure . ("said: " <>)) station (act station)) `shouldReturn` Just ()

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
