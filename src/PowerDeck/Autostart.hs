{-# LANGUAGE OverloadedStrings #-}
-- | Starting when the user logs in.
--
-- This is an entry in the desktop's own autostart folder, which works the same
-- however PowerDeck was installed. The systemd service that comes with it does
-- the same job, so having that enabled counts too, and turning this off turns
-- that off as well.
module PowerDeck.Autostart
  ( startsAtLogin, setStartsAtLogin
    -- * The entry itself
  , entryIn, entryStarts, entryFor, commandLine
  ) where

import Control.Exception (IOException, try)
import Control.Monad (when)
import Data.ByteString qualified as B
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8With, encodeUtf8)
import Data.Text.Encoding.Error (lenientDecode)
import System.Directory
import System.Environment (getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)

import PowerDeck.Command (forHost)

-- | Whether PowerDeck will start at the next login.
startsAtLogin :: IO Bool
startsAtLogin = do
  file <- entryIn <$> autostartFolder
  there <- doesFileExist file
  -- One that cannot be read starts nothing either.
  listed <- if there then either none entryStarts <$> try (decodeUtf8With lenientDecode <$> B.readFile file)
            else pure False
  if listed then pure True else serviceEnabled
  where
    none :: IOException -> Bool
    none _ = False

-- | Turns it on or off. 'Left' says why it could not. 'Right' may still have
-- something the user should know.
setStartsAtLogin :: Bool -> IO (Either String (Maybe String))
setStartsAtLogin yes = try change >>= \case
  Left e -> pure (Left (show (e :: IOException)))
  Right () -> do
    now <- startsAtLogin
    if now /= yes then pure (Left "something else on this system starts it") else
      if yes then Right <$> caution else pure (Right Nothing)
  where
    change = do
      folder <- autostartFolder
      if yes then do
        words' <- startCommand
        createDirectoryIfMissing True folder
        B.writeFile (entryIn folder) (encodeUtf8 (entryFor words'))
      else do
        there <- doesPathExist (entryIn folder)
        when there $ removeFile (entryIn folder)
        enabled <- serviceEnabled
        when enabled $ () <$ systemctl ["disable", service]

    -- Bare compositors, Hyprland for one, do not look in the folder.
    caution = do
      desktop <- fromMaybe "" <$> lookupEnv "XDG_CURRENT_DESKTOP"
      let known = any (`elem` looksThere) (T.splitOn ":" (T.toLower (T.pack desktop)))
      handled <- if known then pure True else systemctl ["--quiet", "is-active", "xdg-desktop-autostart.target"]
      command <- T.unpack . commandLine <$> startCommand
      pure $ if handled then Nothing else Just $
        "Your desktop may not start programs by itself. If PowerDeck is not running after you next log in, have your compositor run: " <> command
    looksThere = [ "gnome", "kde", "xfce", "x-cinnamon", "cinnamon", "mate", "lxqt", "lxde", "budgie", "pantheon"
                 , "unity", "deepin", "dde", "cosmic", "enlightenment" ]

service :: String
service = "powerdeck.service"

-- | The service belongs to an installed PowerDeck, not to the Flatpak.
serviceEnabled :: IO Bool
serviceEnabled = inFlatpak >>= \case
  True  -> pure False
  False -> systemctl ["--quiet", "is-enabled", service]

-- | Whether it went well. Without systemd it does not.
systemctl :: [String] -> IO Bool
systemctl arguments = do
  sandboxed <- inFlatpak
  case forHost sandboxed ("systemctl" : "--user" : arguments) of
    [] -> pure False
    program : rest -> try (readProcessWithExitCode program rest "") >>= \case
      Left e -> const (pure False) (e :: IOException)
      Right (code, _, _) -> pure (code == ExitSuccess)

inFlatpak :: IO Bool
inFlatpak = doesFileExist "/.flatpak-info"

-- | Inside a Flatpak, the usual folder is its own rather than the desktop's.
autostartFolder :: IO FilePath
autostartFolder = (</> "autostart") <$> (inFlatpak >>= \case
  False -> getXdgDirectory XdgConfig ""
  True  -> lookupEnv "HOST_XDG_CONFIG_HOME" >>= maybe ((</> ".config") <$> getHomeDirectory) pure)

startCommand :: IO [Text]
startCommand = inFlatpak >>= \case
  True  -> pure ["flatpak", "run", "de.atomlogik.PowerDeck", "--background"]
  False -> do
    path <- T.pack <$> getExecutablePath
    -- What Linux adds once an update has replaced the running program.
    pure [fromMaybe path (T.stripSuffix " (deleted)" path), "--background"]

-- | The entry's file, in the autostart folder.
entryIn :: FilePath -> FilePath
entryIn = (</> "de.atomlogik.PowerDeck.desktop")

-- | Whether an entry is in force. Desktops switch one off by marking it.
entryStarts :: Text -> Bool
entryStarts t = not (any off (T.lines t))
  where
    off l = case T.breakOn "=" l of
      (key, value) -> (T.strip key, T.toLower (T.strip (T.drop 1 value)))
        `elem` [("Hidden", "true"), ("X-GNOME-Autostart-enabled", "false")]

-- | An entry that runs a command, for as long as its program is installed.
entryFor :: [Text] -> Text
entryFor command = T.unlines $
  [ "[Desktop Entry]"
  , "Type=Application"
  , "Name=PowerDeck"
  , "Comment=Run a Stream Deck in the background"
  , "Icon=de.atomlogik.PowerDeck" ]
  <> [ "TryExec=" <> T.replace "\\" "\\\\" program | program <- take 1 command ]
  <> [ "Exec=" <> commandLine command ]

-- | Quoted as desktop entries want it, where it needs to be.
commandLine :: [Text] -> Text
commandLine = T.unwords . map quoted
  where
    quoted w | not (T.null w) && T.all plain w = w
             | otherwise = "\"" <> T.concatMap escaped w <> "\""
    plain c = c `elem` ("/._-+:@," :: String) || c `elem` ['a' .. 'z'] || c `elem` ['A' .. 'Z'] || c `elem` ['0' .. '9']
    -- Backslashes are read twice: once in any value, once in quotes.
    escaped = \case
      '\\' -> "\\\\\\\\"
      '%'  -> "%%"
      c | c `elem` ("\"`$" :: String) -> "\\\\" <> T.singleton c
        | otherwise -> T.singleton c
