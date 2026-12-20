-- | Running the command on a button.
module PowerDeck.Command (splitCommand, forHost, launch) where

import Control.Concurrent (forkIO)
import Control.Exception (IOException, try)
import Control.Monad (void)
import Data.Char (isSpace)
import System.Directory (doesFileExist)
import System.IO (IOMode (ReadMode), openFile)
import System.Process

-- | Splits a command the way a POSIX shell would split words, quotes and
-- backslashes included, but expands nothing: no variables, globs or pipes.
splitCommand :: String -> Either String [String]
splitCommand = start
  where
    start s = case dropWhile isSpace s of
      "" -> Right []
      s' -> word "" s'
    word acc = \case
      "" -> Right [reverse acc]
      c : s | isSpace c -> (reverse acc :) <$> start s
      '\'' : s -> case break (== '\'') s of
        (inside, _ : rest) -> word (reverse inside <> acc) rest
        _ -> Left "a ' is never closed"
      '"' : s -> double acc s
      "\\" -> Left "it ends in a backslash"
      '\\' : c : s -> word (c : acc) s
      c : s -> word (c : acc) s
    double acc = \case
      "" -> Left "a \" is never closed"
      '"' : s -> word acc s
      '\\' : c : s | c `elem` "\"\\" -> double (c : acc) s
      c : s -> double (c : acc) s

-- | From inside a Flatpak, the programs people mean are outside of it.
forHost :: Bool -> [String] -> [String]
forHost sandboxed ws = if sandboxed then "flatpak-spawn" : "--host" : ws else ws

-- | Starts a program and leaves it running on its own. 'Left' says why it
-- could not start.
launch :: String -> IO (Either String ())
launch command = case splitCommand command of
  Left why -> pure (Left why)
  Right [] -> pure (Right ())
  Right ws -> do
    sandboxed <- doesFileExist "/.flatpak-info"
    try (start (forHost sandboxed ws)) >>= \case
      Left e   -> pure (Left (show (e :: IOException)))
      Right () -> pure (Right ())
    where
      start [] = pure ()
      start (program : arguments) = do
        nothing <- openFile "/dev/null" ReadMode
        (_, _, _, process) <- createProcess (proc program arguments)
          { std_in = UseHandle nothing, new_session = True, close_fds = True }
        -- Someone has to collect it when it ends.
        void (forkIO (void (waitForProcess process)))
