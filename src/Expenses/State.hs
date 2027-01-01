{- | The state that the server keeps in `state.yaml`, in the app dir.

It contains secrets (Gmail refresh tokens), so it's not in the db: the db is copied to the backups
and to the dev app dir. See `docs/plans/email-description-suggestions.md`.
-}
module Expenses.State (
  AppState (..),
  GmailConnection (..),
  loadState,
  upsertGmailConnection,
  deleteGmailConnection,
) where

import Control.Concurrent.MVar qualified as MVar
import CustomPrelude
import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Time (UTCTime)
import Data.Yaml qualified as Y
import Expenses.Effects.Gmail (RefreshToken (..))
import GHC.IO (unsafePerformIO)
import System.Directory qualified as Dir
import System.FilePath qualified as Path
import System.IO qualified as IO

data AppState = AppState
  { gmailConnections :: Map Text GmailConnection
  -- ^ The connected Gmail accounts, by address.
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON, ToJSON)

data GmailConnection = GmailConnection
  { refreshToken :: RefreshToken
  , connectedAt :: UTCTime
  }
  deriving stock (Eq, Show)

-- NOTE: `RefreshToken` has no JSON instances on purpose, so that it can't end up in a response or in a log by accident.
instance FromJSON GmailConnection where
  parseJSON = withObject "GmailConnection" \o -> do
    refreshToken <- RefreshToken <$> o .: "refreshToken"
    connectedAt <- o .: "connectedAt"
    pure GmailConnection{refreshToken, connectedAt}

instance ToJSON GmailConnection where
  toJSON GmailConnection{refreshToken = RefreshToken refreshToken, connectedAt} =
    object ["refreshToken" .= refreshToken, "connectedAt" .= connectedAt]

-- | Held during each update, so that two updates can't overwrite each other.
{-# NOINLINE updateLock #-}
updateLock :: MVar ()
updateLock =
  -- See: https://wiki.haskell.org/index.php?oldid=64612
  unsafePerformIO $ MVar.newMVar ()

-- | Returns an empty state if the file doesn't exist. Throws if the file is not valid.
loadState :: (MonadIO m) => FilePath -> m AppState
loadState path = liftIO do
  ifM
    (Dir.doesFileExist path)
    (Y.decodeFileThrow path)
    (pure AppState{gmailConnections = Map.empty})

upsertGmailConnection :: (MonadIO m) => FilePath -> Text -> GmailConnection -> m ()
upsertGmailConnection path email connection =
  updateGmailConnections path $ Map.insert email connection

deleteGmailConnection :: (MonadIO m) => FilePath -> Text -> m ()
deleteGmailConnection path email =
  updateGmailConnections path $ Map.delete email

updateGmailConnections :: (MonadIO m) => FilePath -> (Map Text GmailConnection -> Map Text GmailConnection) -> m ()
updateGmailConnections path f =
  liftIO $ MVar.withMVar updateLock \() -> do
    AppState{gmailConnections} <- loadState path
    writeState path AppState{gmailConnections = f gmailConnections}

{- | Writes to a temporary file and then renames it, so that a crash can't leave a partial file.
`openBinaryTempFile` creates the file with mode 0600.
-}
writeState :: FilePath -> AppState -> IO ()
writeState path st =
  bracketOnError
    (IO.openBinaryTempFile (Path.takeDirectory path) "state.yaml.tmp")
    (\(tmpPath, handle) -> IO.hClose handle >> Dir.removeFile tmpPath)
    \(tmpPath, handle) -> do
      BS.hPut handle $ Y.encode st
      IO.hClose handle
      Dir.renameFile tmpPath path
