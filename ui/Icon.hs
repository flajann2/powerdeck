{-# LANGUAGE OverloadedStrings #-}
-- | PowerDeck's icon for the status bar. The one for launchers, a little larger
-- in detail, is packaging/de.atomlogik.PowerDeck.svg.
module Icon (trayIcon) where

import Codec.Picture (Image (..), PixelRGBA8)
import Data.ByteString (ByteString)

import PowerDeck.Image.Cairo (drawSvg)

-- | Six keys, one of them lit while a deck is there.
trayIcon :: Bool -> Int -> IO (Either String (Image PixelRGBA8))
trayIcon lit side = drawSvg side (drawing (if lit then "#f5a524" else "#6d727c"))

drawing :: ByteString -> ByteString
drawing sixth = mconcat
  [ "<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 24 24'>"
  , "<rect x='0.5' y='3.5' width='23' height='17' rx='3.5' fill='#2b2d33' stroke='#ffffff' stroke-opacity='.45'/>"
  , "<g fill='#e4e6ea'><rect x='3.5' y='6.5' width='5' height='5' rx='1'/><rect x='9.5' y='6.5' width='5' height='5' rx='1'/>"
  , "<rect x='3.5' y='12.5' width='5' height='5' rx='1'/><rect x='9.5' y='12.5' width='5' height='5' rx='1'/>"
  , "<rect x='15.5' y='12.5' width='5' height='5' rx='1'/></g>"
  , "<rect x='15.5' y='6.5' width='5' height='5' rx='1' fill='", sixth, "'/></svg>" ]
