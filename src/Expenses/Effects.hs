module Expenses.Effects (
  AppM,
  naturalTransformation,
  CronM,
  runCronM,

  -- * Effects
  NextUUID,
  Error,
  ServerError,
  SQLite,
  Time,
  EventLog,
  Nordigen,
  Ntfy,
  Gmail,
  Claude,
  Reader,
  Env (..),
  FileSystem,
  Concurrent,
  Log,

  -- * Utils
  die,
  SQL.useConnection,
  loggerName,
) where

import Control.Monad.Except (liftEither)
import CustomPrelude
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Effectful
import Effectful.Concurrent
import Effectful.Dispatch.Static (unsafeEff_)
import Effectful.Error.Static
import Effectful.FileSystem (FileSystem, runFileSystem)
import Effectful.Log
import Effectful.Reader.Static
import Effectful.SQLite.Simple (Connection, SQLite)
import Effectful.SQLite.Simple qualified as SQL
import Effectful.Time (Time)
import Effectful.Time qualified as Time
import Expenses.Effects.Claude (Claude, ClaudeSettings (..))
import Expenses.Effects.Claude qualified as Claude
import Expenses.Effects.EventLog (EventLog)
import Expenses.Effects.EventLog qualified as EventLog
import Expenses.Effects.Gmail (Gmail, GmailSettings (..))
import Expenses.Effects.Gmail qualified as Gmail
import Expenses.Effects.NextUUID (NextUUID)
import Expenses.Effects.NextUUID qualified as Uuid
import Expenses.Effects.Nordigen (Nordigen)
import Expenses.Effects.Nordigen qualified as N
import Expenses.Effects.Ntfy (Ntfy)
import Expenses.Effects.Ntfy qualified as Ntfy
import Expenses.Server.Env (Env (..))
import Servant.Server (Handler, ServerError)
import System.Exit qualified as Exit

loggerName :: Text
loggerName = "expenses-server"

type AppM = Eff '[NextUUID, Error ServerError, SQLite, Time, EventLog, Nordigen, Ntfy, Gmail, Claude, Reader Env, FileSystem, Concurrent, Log, IOE]

naturalTransformation :: forall a. Bool -> MVar Connection -> Env -> Logger -> AppM a -> Handler a
naturalTransformation isVerbose conn env logger app = do
  let io :: IO (Either ServerError a) =
        app
          & Uuid.runNextUUID
          & runErrorNoCallStack @ServerError
          & SQL.runSQLiteSync conn
          & runTime
          & EventLog.runEventLog
          & N.runNordigen
          & Ntfy.runNtfy
          & Gmail.runGmail (gmailSettings env)
          & Claude.runClaude (claudeSettings env)
          & runReader env
          & runFileSystem
          & runConcurrent
          & runLog
            loggerName
            logger
            (if isVerbose then LogTrace else LogInfo)
          & runEff

  either <- liftIO io
  liftEither either
 where
  runTime :: forall es a. (IOE :> es) => Eff (Time ': es) a -> Eff es a
  runTime =
    -- When we run in "demo mode", we only have data up to Oct 2025.
    -- So we set the current time to be in Oct 2025 as well, to make sure the budget calculations include the demo data.
    if env.demoMode
      then Time.runFrozenTime (UTCTime (fromGregorian 2025 10 23) (secondsToDiffTime 0))
      else Time.runTime

type CronM = Eff '[SQLite, Time, EventLog, Nordigen, Ntfy, Gmail, Claude, Reader Env, FileSystem, Concurrent, Log, IOE]

runCronM :: forall a. MVar Connection -> Env -> Logger -> CronM a -> IO a
runCronM conn env logger app = do
  app
    & SQL.runSQLiteSync conn
    & Time.runTime
    & EventLog.runEventLog
    & N.runNordigen
    & Ntfy.runNtfy
    & Gmail.runGmail (gmailSettings env)
    & Claude.runClaude (claudeSettings env)
    & runReader env
    & runFileSystem
    & runConcurrent
    & runLog
      loggerName
      logger
      LogTrace
    & runEff

----------------------------------------------------------------------------
-- Utils
----------------------------------------------------------------------------

gmailSettings :: Env -> GmailSettings
gmailSettings env =
  GmailSettings{clientId = env.googleClientId, clientSecret = env.googleClientSecret}

claudeSettings :: Env -> ClaudeSettings
claudeSettings env =
  ClaudeSettings
    { executable = "claude"
    , oauthToken = env.claudeOAuthToken
    , workDir = env.claudeWorkDir
    , timeoutSeconds = 10 * 60
    }

die :: Text -> Eff es a
die = unsafeEff_ . Exit.die . T.unpack
