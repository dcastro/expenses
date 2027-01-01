module Expenses.StateSpec where

import CustomPrelude
import Data.Map.Strict qualified as Map
import Data.Time (UTCTime (..), fromGregorian)
import Expenses.Effects.Gmail (RefreshToken (..))
import Expenses.State
import System.Directory qualified as Dir
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files qualified as Posix
import Test.Syd (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "State" do
  it "is empty when the file does not exist" $ withStatePath \path -> do
    st <- loadState path
    st `shouldBe` AppState{gmailConnections = Map.empty}

  it "adds and replaces connections" $ withStatePath \path -> do
    upsertGmailConnection path "a@gmail.com" (connection "token-1")
    upsertGmailConnection path "b@gmail.com" (connection "token-2")
    upsertGmailConnection path "a@gmail.com" (connection "token-3")
    st <- loadState path
    st.gmailConnections
      `shouldBe` Map.fromList [("a@gmail.com", connection "token-3"), ("b@gmail.com", connection "token-2")]

  it "deletes a connection" $ withStatePath \path -> do
    upsertGmailConnection path "a@gmail.com" (connection "token-1")
    upsertGmailConnection path "b@gmail.com" (connection "token-2")
    deleteGmailConnection path "a@gmail.com"
    -- It does nothing if there is no connection.
    deleteGmailConnection path "c@gmail.com"
    st <- loadState path
    st.gmailConnections `shouldBe` Map.fromList [("b@gmail.com", connection "token-2")]

  it "writes a file that only the owner can read, and leaves no temporary files" $ withStatePath \path -> do
    upsertGmailConnection path "a@gmail.com" (connection "token-1")
    status <- Posix.getFileStatus path
    Posix.intersectFileModes Posix.accessModes (Posix.fileMode status) `shouldBe` 0o600
    files <- Dir.listDirectory (takeDirectory path)
    files `shouldBe` ["state.yaml"]
 where
  withStatePath :: (FilePath -> IO a) -> IO a
  withStatePath act = withSystemTempDirectory "expenses-state" \dir -> act (dir </> "state.yaml")

  connection :: Text -> GmailConnection
  connection token =
    GmailConnection{refreshToken = RefreshToken token, connectedAt = UTCTime (fromGregorian 2026 11 2) 0}
