{- | The last step of the sync job: finds the e-mails about the new transactions,
and suggests a description for them.

See `docs/plans/email-description-suggestions.md`.
-}
module Expenses.Server.CronJobs.Sync.Suggestions (
  suggestDetails,
) where

import Config (AppConfig (..), SuggestionsConfig (..))
import Config qualified
import CustomPrelude
import Data.Aeson (Value, fromJSON)
import Data.Aeson qualified as J
import Data.Aeson.Encode.Pretty qualified as J
import Data.ByteString.Lazy qualified as BSL
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Database qualified as Db
import Effectful
import Effectful.Exception qualified as Eff
import Effectful.FileSystem qualified as FS
import Effectful.FileSystem.IO.ByteString.Lazy qualified as FS
import Effectful.Reader.Static (asks)
import Effectful.Time qualified as Time
import Expenses.Effects
import Expenses.Effects.Claude (ClaudeRequest (..), askClaude)
import Expenses.Effects.EventLog qualified as EventLog
import Expenses.Email (Email (..), emailId)
import Expenses.Gmail (defaultRetryPolicy, fetchEmails)
import Expenses.Server.EventLog qualified as EventLog
import Expenses.State (AppState (..), GmailConnection (..), loadState)
import Expenses.Suggestions
import Log
import System.FilePath ((</>))
import Types (toFE)

-- | The maximum number of e-mails that we read from each Gmail account.
maxEmailsPerAccount :: Int
maxEmailsPerAccount = 200

{- | Asks Claude for a description of each transaction, based on the user's e-mails,
and stores the answers as suggestions.

It never throws: in the sync job, the new transactions are already in the db, so a failure here must not fail the job.

NOTE: don't call this inside `useConnection`. Claude can take minutes to answer,
and all the other requests would have to wait for the db connection.
-}
suggestDetails ::
  forall es.
  (Reader Env :> es, FileSystem :> es, Gmail :> es, Claude :> es, Log :> es, Time :> es, EventLog :> es, SQLite :> es, Concurrent :> es, IOE :> es) =>
  [Db.TransactionJoinedRow] ->
  Eff es ()
suggestDetails txs =
  Eff.handleSync logFailure do
    config <- asks @Env (.config)
    whenJust config.suggestions \suggestionsConfig ->
      unless (null txs) do
        emails <- fetchAllEmails suggestionsConfig
        if null emails
          then logInfo_ "[Suggestions] There are no e-mails."
          else do
            suggestions <- askForSuggestions suggestionsConfig.claudeModel (map toSuggestionTx txs) emails
            for_ suggestions $ saveSuggestion descriptions
            logInfo_
              [i|[Suggestions] Done. Transactions: #{length txs}. E-mails: #{length emails}. Suggestions: #{length suggestions}.|]
 where
  logFailure :: SomeException -> Eff es ()
  logFailure err =
    logAttention_ [i|[Suggestions] Failed: #{displayException err}|]

  -- The bank's description of each transaction, by transaction ID.
  descriptions :: Map Text Text
  descriptions = Map.fromList $ map (\tx -> (tx.transactionId, tx.desc)) txs

toSuggestionTx :: Db.TransactionJoinedRow -> SuggestionTx
toSuggestionTx tx =
  SuggestionTx
    { transactionId = tx.transactionId
    , account = tx.account
    , date = tx.date
    , desc = tx.desc
    , amountCents = toFE tx.totalAmountCents
    }

-- | Fetches the recent e-mails from all the connected accounts. If one account fails, it continues with the others.
fetchAllEmails ::
  (Reader Env :> es, Gmail :> es, Concurrent :> es, Log :> es, IOE :> es) =>
  SuggestionsConfig ->
  Eff es [Email]
fetchAllEmails SuggestionsConfig{gmailAccounts, gmailQuery, lookbackDays} = do
  AppState{gmailConnections} <- loadState =<< asks @Env (.statePath)
  let query = T.strip [i|newer_than:#{lookbackDays}d #{gmailQuery}|]
  join <$> forM gmailAccounts \account ->
    case Map.lookup account gmailConnections of
      Nothing -> do
        logAttention_ [i|[Suggestions] Skipping #{account}: it is not connected. Connect it on the Accounts page.|]
        pure []
      Just GmailConnection{refreshToken} ->
        fetchEmails defaultRetryPolicy account refreshToken query maxEmailsPerAccount
          `Eff.catchSync` \err -> do
            logAttention_ [i|[Suggestions] Failed to fetch the e-mails of #{account}: #{displayException err}|]
            pure []

askForSuggestions ::
  (Reader Env :> es, FileSystem :> es, Claude :> es, Log :> es, Time :> es) =>
  Text ->
  [SuggestionTx] ->
  [Email] ->
  Eff es [Suggestion]
askForSuggestions model txs emails = do
  now <- Time.currentTime
  let prompt = mkPrompt txs emails
  logToFile now "prompt.md" $ BSL.fromStrict $ encodeUtf8 prompt
  response <- askClaude ClaudeRequest{model, systemPrompt, prompt, jsonSchema = responseSchema}
  logToFile now "response.json" $ J.encodePretty @Value response

  case fromJSON @Matches response of
    J.Error err -> do
      logAttention_ [i|[Suggestions] Failed to decode Claude's response: #{err}|]
      pure []
    J.Success Matches{matches} -> do
      let (suggestions, warnings) = validateMatches txs emails matches
      for_ warnings \warning -> logAttention_ [i|[Suggestions] #{warning}|]
      pure suggestions

-- | Writes to `<logsDir>/suggestions/`, to help us find the cause of bad suggestions.
logToFile :: (Reader Env :> es, FileSystem :> es) => UTCTime -> FilePath -> LByteString -> Eff es ()
logToFile now name contents = do
  dir <- asks @Env \env -> env.logsDir </> "suggestions"
  FS.createDirectoryIfMissing True dir
  FS.writeFile (dir </> show now <> "-" <> name) contents

-- | Stores a suggestion in all the items of the transaction, and appends an event for each item.
saveSuggestion ::
  (Time :> es, EventLog :> es, SQLite :> es) =>
  Map Text Text ->
  Suggestion ->
  Eff es ()
saveSuggestion descriptions Suggestion{transactionId, email, suggestion} = do
  now <- Time.currentTime
  -- The user can split the transaction while Claude works, so there can be more than one item.
  itemIndexes <- useConnection \conn -> Db.setDetailsSuggestion conn transactionId suggestion
  for_ itemIndexes \itemIndex ->
    EventLog.appendEvent
      EventLog.Action
        { username = Config.cronUser
        , ts = now
        , transactionId
        , transactionDesc = Map.findWithDefault "" transactionId descriptions
        , itemIndex
        , actionType =
            EventLog.AddSuggestion
              EventLog.MkAddedSuggestion
                { suggestion
                , emailAccount = email.account
                , emailId = emailId email
                , emailFrom = email.from
                , emailSubject = email.subject
                , emailDate = email.date
                }
        }
