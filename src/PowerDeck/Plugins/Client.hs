{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
-- | For programs that want pages of their own on the deck. They say what is on
-- them, and hear when a key there is pressed. All else is done here: finding
-- PowerDeck, now or whenever it starts, sending the pages only if it does not have
-- them, and picking up again after either side has been away.
--
-- > main = withClient "lamp" design heard (\_ -> forever (threadDelay maxBound))
-- >   where
-- >     design _ = pure (Design [Sheet "" "main" "Lamp" [pad 0 "on" (padFace "On"), pad 1 "off" (padFace "Off")]] [])
-- >     heard (KeyDown command _) = putStrLn ("Lamp " <> show command)
-- >     heard _ = pure ()
module PowerDeck.Plugins.Client
  ( withClient
  , Design (..)
  , Heard (..)
  , Place (..)
  , Client
  , redesign
  , showSheet
  , showFace
    -- * What a design is made of
  , module PowerDeck.Plugins.Message
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async
import Control.Concurrent.STM
import Control.Exception
import Control.Monad
import Data.Bits (xor)
import Data.ByteString qualified as B
import Data.IORef
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)
import GHC.Clock (getMonotonicTime)
import Text.Printf (printf)

import Data.Flow.Zio.Common
import Data.Flow.Zio.Socket hiding (Attach)

import PowerDeck.Plugins.Message
  ( DeckShape (..), Next (..), Pad (..), PadFace (..), Picture (..), Sheet (..), pad, padFace )
import PowerDeck.Plugins.Message qualified as W

-- | All pages, and the pictures on them.
data Design = Design [Sheet] [Picture]

data Heard
  = KeyDown Text Place     -- ^ The command of a key that goes down
  | KeyUp Text Place       -- ^ And up. Every key that goes down comes up, unless PowerDeck itself goes.
  | Ready                  -- ^ The pages are there. Keys are in the state they were left in, unless the design has changed.
  | Gone                   -- ^ PowerDeck is no longer there. Any keys that were down count as up.
  | Trouble Text           -- ^ Something PowerDeck would not do, and why
  deriving (Eq, Show)

-- | Where a key is: the deck, the number of the page and the key, from 0.
data Place = Place { onDeck :: Text, onPage :: Int, onKey :: Int }
  deriving (Eq, Show)

data Client = Client (TQueue Order)

data Order = Again | Ask W.Wish

-- | Has the pages made anew and sent, if they turn out differently.
redesign :: Client -> IO ()
redesign (Client q) = atomically (writeTQueue q Again)

-- | Brings one of the pages to the front, on the deck with this serial number, or on
-- every deck if that is empty.
showSheet :: Client -> Text -> Text -> IO ()
showSheet (Client q) deck i = atomically (writeTQueue q (Ask (W.ShowSheet deck i)))

-- | Puts a key in one of its states: the deck, the page, the key and the state, from 1.
showFace :: Client -> Text -> Text -> Int -> Int -> IO ()
showFace (Client q) deck i k n = atomically (writeTQueue q (Ask (W.ShowFaceOf deck i k n)))

-- | Is a client of PowerDeck for as long as the action runs. It needs a name that no
-- other has, always the same, as the pages are kept under it. The design may depend on
-- the decks there are, and is asked for again when those change. What is heard is dealt
-- with in turn on a thread of its own, so that should not take long.
withClient :: Text -> ([DeckShape] -> IO Design) -> (Heard -> IO ()) -> (Client -> IO a) -> IO a
withClient name design heard act = do
  me <- either (ioError . userError . ("the name of a client: " <>)) pure (uniqueIDFromString (T.unpack name))
  endpoint <- W.whereToMeet >>= maybe (ioError (userError "set POWERDECK_PLUGINS to where PowerDeck listens")) pure
  orders <- newTQueueIO
  news <- newTQueueIO
  let telling = forever (atomically (readTQueue news) >>= heard)
      talking = asyncWithUnmask $ \unmask -> unmask (withDealer endpoint me (\d -> talk design orders (atomically . writeTQueue news) d))
  -- Whatever goes wrong with either is a reason to stop.
  bracket talking cancel $ \t -> withAsync telling $ \h -> do
    link h
    r <- race (waitCatch t) (act (Client orders))
    case r of
      Right a -> pure a
      Left (Left e) -> throwIO e
      Left (Right ()) -> forever (threadDelay maxBound)

talk :: ([DeckShape] -> IO Design) -> TQueue Order -> (Heard -> IO ()) -> Socket 'Dealer -> IO ()
talk design orders heard d = do
  count <- newIORef 0
  spoke <- newIORef 0
  asked <- newIORef (-10)            -- when it last introduced itself
  heardAt <- newIORef Nothing        -- when PowerDeck last said anything, if it is there
  knocks <- newIORef (0 :: Int)      -- how often it has tried since
  decks <- newIORef Nothing
  puzzled <- newIORef False          -- whether it has said that nobody understands it
  offered <- newIORef Nothing        -- the mark that PowerDeck has, or is about to
  let say wish = do
        n <- readIORef count
        writeIORef count (n + 1 :: Int)
        send d (Data (BSPayload n (W.pack wish)))
        getMonotonicTime >>= writeIORef spoke
      introduce = do
        now <- getMonotonicTime
        before <- readIORef asked
        when (now - before > 0.5) $ writeIORef asked now >> say (W.Attach W.protocolVersion)

      made = readIORef decks >>= mapM (\ds -> (\(Design s p) -> (markOf s p, s, p)) <$> design ds)

      hear = receive d >>= \case
        Left why -> heard (Trouble (T.pack why))
        Right message -> do
          getMonotonicTime >>= writeIORef heardAt . Just
          writeIORef knocks 0
          case message of
            Data p -> either (heard . Trouble . T.pack) answer (W.unpack (bs p))
            _ -> pure ()

      answer = \case
        W.CommandDown c deck page k -> heard (KeyDown c (Place deck page k))
        W.CommandUp c deck page k   -> heard (KeyUp c (Place deck page k))
        W.Decks _ ds -> do
          writeIORef decks (Just ds)
          made >>= mapM_ (\(mark, _, _) -> writeIORef offered (Just mark) >> say (W.Resume mark))
        W.SendPages -> made >>= mapM_ (\(mark, s, p) -> writeIORef offered (Just mark) >> say (W.Offer mark s p))
        W.Welcome     -> heard Ready
        W.WhoAreYou   -> introduce
        W.Refused why -> heard (Trouble why)
        W.Pressed {}  -> pure ()
        W.Released {} -> pure ()

      obey = \case
        Again -> made >>= mapM_ (\(mark, s, p) -> readIORef offered >>= \before ->
          when (before /= Just mark) $ writeIORef offered (Just mark) >> say (W.Offer mark s p))
        Ask wish -> say wish

      go = do
        -- What comes in is noticed at once, whatever this says. It is how late an order
        -- can go out.
        ready <- waitReadable d 5
        when ready hear
        now <- getMonotonicTime
        there <- readIORef heardAt
        when (maybe False (\t -> now - t > W.patience) there) $ do
          writeIORef heardAt Nothing
          heard Gone
        -- Messages to one who is not there would pile up, so then it only knocks.
        known <- isJust <$> readIORef heardAt
        when known $ atomically (flushTQueue orders) >>= mapM_ obey
        -- One from before there were clients says that it has heard, and nothing else.
        strange <- (\ds at said -> isNothing ds && known && not said && now - at > 3) <$> readIORef decks <*> readIORef asked <*> readIORef puzzled
        when strange $ do
          writeIORef puzzled True
          heard (Trouble "This PowerDeck cannot take pages from other programs. It needs a newer version.")
        last' <- readIORef spoke
        tried <- readIORef knocks
        -- What is said to one who is not there waits until it is, so a few are enough.
        when (now - last' > (if known || tried < 5 then 1 else 30) && tried < 500) $ do
          unless known $ writeIORef knocks (tried + 1)
          say W.StillHere
        go
      goodbye = readIORef heardAt >>= \there -> when (isJust there) (say W.Leave)
  introduce
  go `finally` goodbye

-- | Differs whenever anything in the pages does.
markOf :: [Sheet] -> [Picture] -> Text
markOf s p = T.pack (printf "%016x" (B.foldl' (\h w -> (h `xor` fromIntegral w) * 1099511628211) 14695981039346656037 (W.pack (s, p)) :: Word64))
