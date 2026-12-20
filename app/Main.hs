module Main (main) where

import Control.Concurrent.STM (atomically)
import Control.Exception (Exception (..), SomeAsyncException, SomeException, catch, fromException, throwIO)
import Control.Monad (forM_, forever)
import Data.ByteString qualified as B
import Data.List.NonEmpty qualified as NE
import System.Environment (getArgs)
import System.Exit (die)
import System.IO
import Text.Read (readMaybe)

import PowerDeck
import PowerDeck.Image (Animation (..), Frame (..), Native (..))
import PowerDeck.Model (originalV2)

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  (getArgs >>= run) `catch` \e -> case fromException e of
    Just a  -> throwIO (a :: SomeAsyncException)
    Nothing -> report e
  where
    report :: SomeException -> IO ()
    report e | Just h <- fromException e = die (displayException (h :: HIDError))
             | Just d <- fromException e = die (displayException (d :: DeckError))
             | otherwise = throwIO e

run :: [String] -> IO ()
run = \case
  ["list"] -> findDecks >>= \case
    []    -> putStrLn "No supported Stream Deck found."
    found -> forM_ found $ \f -> putStrLn (specName (foundSpec f) <> "  serial " <> foundSerial f)
  ["inspect", file] -> loadKeyArt originalV2 file >>= either die describe
  "play" : args | Right (percent, pairs@(_ : _)) <- parse args -> play percent pairs
  _ -> die usage

usage :: String
usage = unlines
  [ "powerdeck list                              show attached decks"
  , "powerdeck play [--brightness N] KEY=FILE…   show pictures and print key presses"
  , "powerdeck inspect FILE                      describe a picture; needs no deck"
  , ""
  , "Keys count from 0 at the top left. WebP and GIF files may be animated." ]

parse :: [String] -> Either () (Maybe Int, [(Key, FilePath)])
parse ("--brightness" : n : rest) | Just p <- readMaybe n = (,) (Just p) <$> mapM pair rest
parse rest = (,) Nothing <$> mapM pair rest

pair :: String -> Either () (Key, FilePath)
pair s = case break (== '=') s of
  (k, '=' : file) | Just n <- readMaybe k, not (null file) -> Right (Key n, file)
  _ -> Left ()

describe :: KeyArt -> IO ()
describe (Animation l fs) = do
  putStrLn (show (NE.length fs) <> " frame(s), " <> show (sum (frameMillis <$> fs)) <> " ms, plays " <> show l)
  putStrLn ("Largest frame on an MK.2 key: "
    <> show (maximum (fmap (B.length . nativeBytes . frameShown) fs)) <> " bytes")

play :: Maybe Int -> [(Key, FilePath)] -> IO ()
play percent pairs = findDecks >>= \case
  [] -> die "No supported Stream Deck found."
  found : _ -> do
    let spec = foundSpec found
    art <- mapM (\(k, file) -> (,) k <$> (loadKeyArt spec file >>= either die pure)) pairs
    withDeck found $ \deck -> do
      mapM_ (setBrightness deck) percent
      mapM_ (clearKey deck) (imageKeys spec)
      mapM_ (uncurry (setKey deck)) art
      putStrLn (specName spec <> " ready. Ctrl-C to stop.")
      forever (atomically (nextEvent deck) >>= print)
