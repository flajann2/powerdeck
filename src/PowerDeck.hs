-- | Drive Elgato Stream Decks.
--
-- > main = findDecks >>= \case
-- >   found : _ -> withDeck found $ \deck -> do
-- >     loadKeyArt (deckSpec deck) "nyan.webp" >>= either fail (setKey deck (Key 0))
-- >     forever (atomically (nextEvent deck) >>= print)
-- >   [] -> putStrLn "No deck"
module PowerDeck
  ( Found (..), HIDError (..), findDecks
  , Deck, DeckError (..), withDeck, stoppingCleanly, deckSpec
  , Key (..), Spec (..), keyCount, imageKeys
  , setKey, clearKey, setBrightness, serialNumber, firmwareVersion
  , KeyArt, loadKeyArt, solid
  , Event (..), Gesture (..), nextEvent
  ) where

import PowerDeck.Deck
import PowerDeck.HID
import PowerDeck.Image
import PowerDeck.Model
import PowerDeck.Protocol
