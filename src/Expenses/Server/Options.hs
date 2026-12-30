module Expenses.Server.Options where

import CustomPrelude
import Data.Text qualified as T
import Log (MonadLog, logAttention_)
import Log.Class (logInfo_)
import Options.Applicative
import System.Directory qualified as Dir
import System.Environment (getEnv)
import System.Environment qualified as Env
import System.FilePath ((</>))
import System.FilePath qualified as Path
import Types (Username (..), mkUsername)

data RawServerOptions = RawServerOptions
  { port :: Int
  , appDir :: FilePath
  , runCron :: Bool
  , demoMode :: Bool
  , user :: Maybe Username
  , isVerbose :: Bool
  }
  deriving stock (Show, Generic)

data ServerOptions = ServerOptions
  { port :: Int
  , dbPath :: FilePath
  , eventLogPath :: FilePath
  , configPath :: FilePath
  , statePath :: FilePath
  -- ^ Path to the file that the server uses to store the Gmail tokens. See `Expenses.State`.
  , runCron :: Bool
  -- ^ Whether to run cron jobs.
  , demoMode :: Bool
  {- ^ Whether to run in demo mode: https://expenses-demo.diogocastro.com/
  In this mode:
    * we use fake data instead of syncing with Nordigen.
    * we don't send push notifications via nfty.sh
    * we set the current date to Oct 2025.
  -}
  , user :: Maybe Username
  {- ^ If set, and if the auth header is missing, the server authenticate the request as this user.
  For development and testing only.
  -}
  , resourcesDir :: FilePath
  -- ^ Path to the directory containing static resources (e.g. the frontend bundle).
  , logsDir :: FilePath
  , isVerbose :: Bool
  , nordigenSecretId :: Text
  , nordigenSecretKey :: Text
  , ntfyTopic :: Text
  , googleClientId :: Text
  , googleClientSecret :: Text
  , claudeOAuthToken :: Text
  -- ^ The output of `claude setup-token`.
  , claudeWorkDir :: FilePath
  -- ^ The working directory of the `claude` process. See `Expenses.Effects.Claude`.
  }
  deriving stock (Show, Generic)

mkServerOptions :: (MonadIO m, MonadLog m) => m ServerOptions
mkServerOptions = do
  nordigenSecretId <- liftIO $ getEnv "EXPENSES_NORDIGEN_SECRET_ID"
  nordigenSecretKey <- liftIO $ getEnv "EXPENSES_NORDIGEN_SECRET_KEY"
  ntfyTopic <- liftIO $ getEnv "EXPENSES_NTFY_TOPIC"
  googleClientId <- liftIO $ getEnv "EXPENSES_GOOGLE_CLIENT_ID"
  googleClientSecret <- liftIO $ getEnv "EXPENSES_GOOGLE_CLIENT_SECRET"
  claudeOAuthToken <- liftIO $ getEnv "EXPENSES_CLAUDE_CODE_OAUTH_TOKEN"
  RawServerOptions{port, appDir, runCron, demoMode, user, isVerbose} <- liftIO parseRawServerOptions

  appDir <- liftIO $ Dir.canonicalizePath appDir

  let
    dbPath = appDir </> "expenses.db"
    eventLogPath = appDir </> "eventlog.jsonl"
    configPath = appDir </> "config.yaml"
    statePath = appDir </> "state.yaml"
    logsDir = appDir </> "logs"
    claudeWorkDir = appDir </> "claude-workdir"

  liftIO $ Dir.createDirectoryIfMissing True logsDir

  resourcesDir <- getResourcesDir

  let fallbackUserLog = maybe "None" (\u -> u.unUsername.getNonEmptyText) user
  logInfo_ [i|----------------------------------------------------------------------|]
  logInfo_ [i|Starting server on port #{port}|]
  logInfo_ [i|Fallback user: #{fallbackUserLog}|]
  logInfo_ [i|Cron job enabled: #{runCron}|]
  logInfo_ [i|Demo mode: #{demoMode}|]
  logInfo_ [i|DB path: #{dbPath}|]
  logInfo_ [i|Config: #{configPath}|]
  logInfo_ [i|State: #{statePath}|]
  logInfo_ [i|Event log path: #{eventLogPath}|]
  logInfo_ [i|Logs: #{logsDir}|]
  logInfo_ [i|Verbose logging: #{isVerbose}|]
  logInfo_ [i|Static resources: #{resourcesDir}|]
  logInfo_ [i|----------------------------------------------------------------------|]

  pure
    ServerOptions
      { port
      , dbPath
      , eventLogPath
      , configPath
      , statePath
      , runCron
      , demoMode
      , user
      , resourcesDir
      , logsDir
      , isVerbose
      , nordigenSecretId = T.pack nordigenSecretId
      , nordigenSecretKey = T.pack nordigenSecretKey
      , ntfyTopic = T.pack ntfyTopic
      , googleClientId = T.pack googleClientId
      , googleClientSecret = T.pack googleClientSecret
      , claudeOAuthToken = T.pack claudeOAuthToken
      , claudeWorkDir
      }

parseRawServerOptions :: IO RawServerOptions
parseRawServerOptions = execParser opts
 where
  opts =
    info
      (serverOptionsParser <**> helper)
      ( fullDesc
          <> progDesc "Run the expenses server"
          <> header "expenses-server - a simple expenses server"
      )

  serverOptionsParser :: Parser RawServerOptions
  serverOptionsParser =
    RawServerOptions
      <$> option
        auto
        ( long "port"
            <> metavar "PORT"
            <> help "Port to run the server on"
            <> showDefault
            <> value 8081
        )
      <*> strOption
        ( long "app-dir"
            <> metavar "DIR"
            <> help "Base directory for the application data files"
            <> showDefault
            <> value "./resources/test-app-dir/"
        )
      <*> switch
        ( long "cron"
            <> help "Run the Nordigen cron job"
        )
      <*> switch
        ( long "demo-mode"
            <> help "Run in demo mode (use fake data instead of syncing with Nordigen)"
        )
      <*> optional
        ( option
            (eitherReader parseUsernameOption)
            ( long "user"
                <> metavar "USERNAME"
                <> help "Fallback username when the auth header is missing"
            )
        )
      <*> switch
        ( long "verbose"
            <> help "Enable verbose logging"
        )

  parseUsernameOption :: String -> Either String Username
  parseUsernameOption raw = do
    let input = T.pack raw
    mkUsername input
      & maybe (Left "--user must be a non-empty username") Right

getResourcesDir :: (MonadLog m, MonadIO m) => m FilePath
getResourcesDir = do
  exeDir <- liftIO Env.getExecutablePath <&> (\p -> Path.takeDirectory p </> "resources")
  workingDir <- liftIO Dir.getCurrentDirectory <&> (</> "frontend" </> "prod")

  {- If we're running from the nix store, we should be able to find the static files relative to the executable directory.

            $ nix build .#expenses-manager-bundle-native ; tree result
            result
            └── bin
                ├── expenses-manager-server
                └── resources
                    ├── bundle.2f098c4a.js
                    ├── bundle.2f098c4a.js.map
                    └── index.html
  -}
  ifM
    (liftIO $ Dir.doesDirectoryExist exeDir)
    do
      pure exeDir
    ( -- If we're running in "dev mode", we should be able to find the static files relative to the project's working directory.
      ifM
        (liftIO $ Dir.doesDirectoryExist workingDir)
        do
          pure workingDir
        do
          logAttention_
            [i|
            Failed to find resources directory in:
              * #{exeDir}
              * #{workingDir}
          |]
          exitFailure
    )
