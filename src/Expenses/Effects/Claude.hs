{-# OPTIONS_GHC -Wno-unticked-promoted-constructors #-}

{- | Asks Claude a question, with the user's Claude subscription.

We run the Claude Code CLI (`claude -p`) in a child process, and give it the token from
`claude setup-token` in the `CLAUDE_CODE_OAUTH_TOKEN` env var.
See `docs/plans/email-description-suggestions.md`.
-}
module Expenses.Effects.Claude (
  Claude (..),
  askClaude,
  ClaudeRequest (..),
  ClaudeSettings (..),
  ClaudeError (..),
  CliOutput (..),
  Quota (..),
  runClaude,
  claudeArgs,
  claudeEnv,
  parseCliOutput,
) where

import CustomPrelude
import Data.Aeson (Object, Value (..), decode, (.:))
import Data.Aeson.Encode.Pretty qualified as J
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Text qualified as J
import Data.Aeson.Types (Parser, parseMaybe)
import Data.ByteString.Lazy qualified as BSL
import Data.Text qualified as T
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Effectful
import Effectful.Dispatch.Dynamic
import Effectful.Log (Log)
import Effectful.TH (makeEffect)
import Log (logInfo_)
import System.Directory qualified as Dir
import System.Environment (getEnvironment)
import System.Process qualified as Process
import System.Process.Typed qualified as P
import System.Timeout qualified as Timeout

data ClaudeRequest = ClaudeRequest
  { model :: Text
  -- ^ The value of `--model`, e.g. "sonnet".
  , systemPrompt :: Text
  , prompt :: Text
  , jsonSchema :: Value
  -- ^ The schema of the response.
  }
  deriving stock (Show, Eq)

data Claude :: Effect where
  -- | Returns Claude's response, which matches the request's `jsonSchema`.
  AskClaude :: ClaudeRequest -> Claude m Value

makeEffect ''Claude

data ClaudeSettings = ClaudeSettings
  { executable :: FilePath
  -- ^ Usually "claude", found in the `PATH`. The tests use a fake one.
  , oauthToken :: Text
  -- ^ The output of `claude setup-token`.
  , workDir :: FilePath
  -- ^ An empty directory, so that Claude Code doesn't find a `CLAUDE.md` or project settings.
  , timeoutSeconds :: Int
  }

newtype ClaudeError = ClaudeError Text
  deriving stock (Show)
  deriving anyclass (Exception)

-- | How much of one of the subscription's usage limits is used.
data Quota = Quota
  { utilization :: Double
  -- ^ From 0 to 1.
  , resetsAt :: UTCTime
  }
  deriving stock (Show, Eq)

-- | The parts of `claude`'s output that we use.
data CliOutput = CliOutput
  { structuredOutput :: Value
  , durationMs :: Maybe Value
  , usage :: Maybe Value
  , fiveHourQuota :: Maybe Quota
  -- ^ NOTE: Claude Code's docs don't describe this part of the output, so it can be missing in other versions.
  }
  deriving stock (Show, Eq)

runClaude :: (IOE :> es, Log :> es) => ClaudeSettings -> Eff (Claude : es) a -> Eff es a
runClaude settings = interpret \_ -> \case
  AskClaude request -> do
    let
      ClaudeRequest{model, prompt} = request
      ClaudeSettings{timeoutSeconds} = settings
    liftIO $ Dir.createDirectoryIfMissing True settings.workDir
    env <- liftIO getEnvironment
    let
      config =
        P.proc settings.executable (claudeArgs request)
          & P.setStdin (P.byteStringInput $ BSL.fromStrict $ encodeUtf8 request.prompt)
          & P.setWorkingDir settings.workDir
          & P.setEnv (claudeEnv settings.oauthToken env)
          & P.setStdout P.byteStringOutput
          & P.setStderr P.byteStringOutput

    logInfo_ [i|[Claude] Asking Claude (model: #{model}, prompt: #{T.length prompt} chars).|]
    result <- liftIO $ P.withProcessTerm config \process -> do
      result <-
        Timeout.timeout (timeoutSeconds * 1_000_000)
          $ atomically
          $ (,,)
          <$> P.waitExitCodeSTM process
          <*> P.getStdout process
          <*> P.getStderr process
      {- NOTE: on a timeout, we must send SIGTERM ourselves.
      `withProcessTerm`'s cleanup only sends it after it cancels the thread that waits for the process.
      With the threaded runtime, that thread is blocked in a foreign call (`waitForProcess`),
      so cancelling it would wait until `claude` exits on its own.
      -}
      when (isNothing result) do
        Process.terminateProcess (P.unsafeProcessHandle process)
      pure result
    case result of
      Nothing ->
        throwM $ ClaudeError [i|`claude` did not finish within #{timeoutSeconds} seconds.|]
      Just (P.ExitFailure code, stdout, stderr) -> do
        -- E.g. with an invalid token, `claude` exits with 1, and the reason is in stdout's JSON (`is_error: true`).
        let reason = either id (\_ -> cut stdout) (parseCliOutput stdout)
        throwM $ ClaudeError [i|`claude` exited with code #{code}: #{reason} #{cut stderr}|]
      Just (P.ExitSuccess, stdout, _) ->
        case parseCliOutput stdout of
          Left err -> throwM $ ClaudeError err
          Right CliOutput{structuredOutput, durationMs, usage, fiveHourQuota} -> do
            logInfo_ [i|[Claude] Done. Duration (ms): #{renderMaybe durationMs}. Usage: #{renderMaybe usage}|]
            logInfo_ [i|[Claude] Used #{maybe "an unknown part" renderQuota fiveHourQuota} of the 5-hour quota.|]
            pure structuredOutput
 where
  cut :: LByteString -> Text
  cut = T.take 2000 . decodeUtf8 . BSL.toStrict

  renderQuota :: Quota -> Text
  renderQuota Quota{utilization, resetsAt} =
    [i|#{round @Double @Int (utilization * 100)}% (resets at #{resetsAt})|]

  renderMaybe :: Maybe Value -> Text
  renderMaybe = maybe "?" (toStrict . J.encodeToLazyText)

{- | The CLI arguments.

  * `--output-format stream-json`: unlike `json`, it includes the subscription's quota. It requires `--verbose`.
  * `--tools ""`: Claude gets no tools. An e-mail can try to give Claude instructions (prompt injection).
    Without tools, the worst outcome is a bad suggestion, which the user must approve anyway.
  * `--setting-sources ""`, `--strict-mcp-config`, `--no-session-persistence`: ignore the machine's
    Claude Code settings and MCP servers, and don't save the session.
-}
claudeArgs :: ClaudeRequest -> [String]
claudeArgs request =
  [ "-p"
  , "--model"
  , toString request.model
  , "--output-format"
  , "stream-json"
  , "--verbose"
  , "--json-schema"
  , toString $ decodeUtf8 @Text $ BSL.toStrict $ J.encodePretty' J.defConfig{J.confIndent = J.Spaces 0} request.jsonSchema
  , "--system-prompt"
  , toString request.systemPrompt
  , "--tools"
  , ""
  , "--setting-sources"
  , ""
  , "--strict-mcp-config"
  , "--no-session-persistence"
  ]

{- | The env of the child process: the server's env, plus the subscription token.

We remove `ANTHROPIC_API_KEY`, so that Claude Code always uses the subscription
and never bills an API key.
-}
claudeEnv :: Text -> [(String, String)] -> [(String, String)]
claudeEnv oauthToken env =
  filter (\(name, _) -> name `notElem` overridden) env
    <> [ ("CLAUDE_CODE_OAUTH_TOKEN", toString oauthToken)
       , ("CLAUDE_CODE_DISABLE_AUTO_MEMORY", "1")
       , ("DISABLE_AUTOUPDATER", "1")
       ]
 where
  overridden =
    [ "ANTHROPIC_API_KEY"
    , "CLAUDE_CODE_OAUTH_TOKEN"
    , "CLAUDE_CODE_DISABLE_AUTO_MEMORY"
    , "DISABLE_AUTOUPDATER"
    ]

{- | Parses the stdout of `claude -p --output-format stream-json --verbose --json-schema ...`.

There is one JSON object ("event") per line. The last one has the type "result".
-}
parseCliOutput :: LByteString -> Either Text CliOutput
parseCliOutput stdout =
  case lastEvent "result" of
    Nothing -> Left "The output of `claude` has no `result` event."
    Just result
      | KM.lookup "is_error" result == Just (Bool True) ->
          Left [i|`claude` returned an error: #{maybe "?" (toStrict . J.encodeToLazyText) (KM.lookup "result" result)}|]
      | otherwise ->
          case KM.lookup "structured_output" result of
            Nothing -> Left "The output of `claude` has no `structured_output`."
            Just Null -> Left "The output of `claude` has no `structured_output`."
            Just structuredOutput ->
              Right
                CliOutput
                  { structuredOutput
                  , durationMs = KM.lookup "duration_ms" result
                  , usage = KM.lookup "usage" result
                  , fiveHourQuota = parseMaybe parseQuota =<< lastEvent "rate_limit_event"
                  }
 where
  events :: [Object]
  events = mapMaybe decode $ BSL.split (fromIntegral $ ord '\n') stdout

  lastEvent :: Text -> Maybe Object
  lastEvent eventType =
    safeHead $ reverse $ filter (\event -> KM.lookup "type" event == Just (String eventType)) events

  parseQuota :: Object -> Parser Quota
  parseQuota event = do
    fiveHour <- event .: "rate_limit_info" >>= (.: "unifiedWindows") >>= (.: "five_hour")
    utilization <- fiveHour .: "utilization"
    resetsAt <- posixSecondsToUTCTime <$> fiveHour .: "resetsAt"
    pure Quota{utilization, resetsAt}
