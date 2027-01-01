-- | Fake `Gmail` and `Claude` interpreters, and an environment, to test the suggestions in the sync job.
module Expenses.Test.Suggestions where

import Config (AppConfig (..), SuggestionsConfig (..))
import CustomPrelude
import Data.Aeson (Value, object, (.=))
import Data.Time (UTCTime (..), fromGregorian)
import Effectful
import Effectful.Concurrent (Concurrent, runConcurrent)
import Effectful.Dispatch.Dynamic (interpret)
import Effectful.FileSystem (FileSystem, runFileSystem)
import Effectful.Log (Log, runLog)
import Effectful.Reader.Static (Reader, runReader)
import Effectful.SQLite.Simple (Connection, SQLite)
import Effectful.SQLite.Simple qualified as SQL
import Effectful.Time (Time)
import Effectful.Time qualified as Time
import Expenses.Effects.Claude (Claude (..), ClaudeRequest)
import Expenses.Effects.EventLog (EventLog, runEventLog)
import Expenses.Effects.Gmail (AccessToken (..), Gmail (..), GmailError (..), RefreshToken (..))
import Expenses.Server.Env (Env (..))
import Expenses.State (GmailConnection (..), upsertGmailConnection)
import Expenses.Test.Util qualified as Util
import Gmail (GmailMessage (..), MessageHeader (..), MessageList (..), MessagePart (..), MessageRef (..))
import Log (LogLevel (..), LogMessage (..), mkLogger, waitForLogger)
import System.Directory qualified as Dir
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

now :: UTCTime
now = UTCTime (fromGregorian 2026 11 2) 0

{- | A temporary app dir, where "a@gmail.com" and "b@gmail.com" are connected, and "c@gmail.com" is not.
See `runFakeGmail`.
-}
withEnv :: (Env -> IO a) -> IO a
withEnv act =
  withSystemTempDirectory "expenses-suggestions" \dir -> do
    env <- Util.mkTestEnv
    let
      statePath = dir </> "state.yaml"
      logsDir = dir </> "logs"
      suggestions =
        SuggestionsConfig
          { gmailAccounts = ["a@gmail.com", "b@gmail.com", "c@gmail.com"]
          , gmailOAuthCallbackUrl = ""
          , gmailQuery = "-category:social"
          , lookbackDays = 14
          , maxEmailsPerAccount = 200
          , claudeModel = "sonnet"
          }
    Dir.createDirectory logsDir
    upsertGmailConnection statePath "a@gmail.com" GmailConnection{refreshToken = RefreshToken "a", connectedAt = now}
    upsertGmailConnection statePath "b@gmail.com" GmailConnection{refreshToken = RefreshToken "b", connectedAt = now}
    act env{statePath, logsDir, eventLogPath = dir </> "eventlog.jsonl", config = env.config{suggestions = Just suggestions}}

type Effects = '[Gmail, Claude, SQLite, Time, EventLog, Reader Env, FileSystem, Concurrent, Log, IOE]

-- | Runs an action with the fakes. Returns its result and the log messages with the level "attention".
run :: Env -> MVar Connection -> (ClaudeRequest -> IO Value) -> Eff Effects a -> IO (a, [Text])
run env conn claude act = do
  logs <- newIORef []
  logger <- mkLogger "test" \msg -> modifyIORef' logs (<> [msg.lmMessage])
  result <-
    act
      & runFakeGmail
      & interpret (\_ -> \case AskClaude request -> liftIO $ claude request)
      & SQL.runSQLiteSync conn
      & Time.runFrozenTime now
      & runEventLog
      & runReader env
      & runFileSystem
      & runConcurrent
      & runLog "test" logger LogAttention
      & runEff
  -- The logger writes the messages in another thread.
  waitForLogger logger
  (result,) <$> readIORef logs

{- | "a@gmail.com" has one recent e-mail, with the ID "m1", and one older e-mail from Amazon, with the ID "m2".
All the requests for "b@gmail.com" fail.
-}
runFakeGmail :: Eff (Gmail ': es) a -> Eff es a
runFakeGmail = interpret \_ -> \case
  GetAccessToken (RefreshToken "a") -> pure $ AccessToken "a"
  GetAccessToken _ -> throwM $ GmailError "The token was revoked."
  ListMessages (AccessToken "a") "newer_than:14d -category:social" Nothing ->
    pure MessageList{messages = Just [MessageRef "m1"], nextPageToken = Nothing}
  ListMessages (AccessToken "a") "newer_than:93d -category:social (from:amazon)" Nothing ->
    pure MessageList{messages = Just [MessageRef "m2"], nextPageToken = Nothing}
  GetMessage (AccessToken "a") messageId ->
    pure
      GmailMessage
        { id = messageId
        , payload =
            MessagePart
              "text/plain"
              ""
              [ MessageHeader "From" "Amazon.es <confirmar-envio@amazon.es>"
              , MessageHeader "Subject" "Chega amanhã"
              , MessageHeader "Date" "Tue, 28 Oct 2026 18:12:04 +0000"
              ]
              (Just "SGk")
              []
        }
  _ -> error "Unexpected call to Gmail"

-- | Claude's response: one match, between the given transaction and the e-mail "m1".
mkResponse :: Text -> [Text] -> Value
mkResponse transactionId items =
  object
    [ "matches"
        .= [ object
               [ "transactionId" .= transactionId
               , "emailId" .= ("a@gmail.com/m1" :: Text)
               , "items" .= items
               ]
           ]
    ]
