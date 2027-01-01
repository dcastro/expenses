module Expenses.Server.CronJobs.Sync.SuggestionsSpec where

import Config (AppConfig (..), SuggestionsConfig (..))
import Control.Concurrent.MVar (isEmptyMVar)
import CustomPrelude
import Data.Aeson (Value, eitherDecode, object, (.=))
import Data.Aeson qualified as J
import Data.ByteString.Lazy qualified as BSL
import Data.List (isSuffixOf)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (fromGregorian)
import Database qualified as Db
import Effectful.SQLite.Simple qualified as SQL
import Expenses.Effects.Claude (ClaudeError (..), ClaudeRequest (..))
import Expenses.Server.CronJobs.Sync.Suggestions (suggestDetails)
import Expenses.Server.Env (Env (..))
import Expenses.Test.Suggestions
import Expenses.Test.Util qualified as Util
import System.Directory qualified as Dir
import System.FilePath ((</>))
import Test.Syd (Spec, describe, expectationFailure, it, shouldBe, shouldSatisfy)
import Types

spec :: Spec
spec = describe "suggestDetails" do
  it "stores the suggestion, and appends an event with the e-mail's data" $ withEnv \env -> do
    (suggestion, _) <- suggest env [newTx] \_ -> pure $ mkResponse "tx1" ["Item A", "Item B"]
    suggestion `shouldBe` Just "Item A\nItem B"

    events <- BSL.readFile env.eventLogPath
    eitherDecode @Value events
      `shouldBe` Right
        ( object
            [ "ts" .= now
            , "user" .= ("cron" :: Text)
            , "type" .= ("AddSuggestion" :: Text)
            , "desc" .= newTx.desc
            , "tx" .= ("tx1" :: Text)
            , "idx" .= (0 :: Int)
            , "suggestion" .= ("Item A\nItem B" :: Text)
            , "emailAccount" .= ("a@gmail.com" :: Text)
            , "emailId" .= ("a@gmail.com/m1" :: Text)
            , "emailFrom" .= ("Amazon.es <confirmar-envio@amazon.es>" :: Text)
            , "emailSubject" .= ("Chega amanhã" :: Text)
            , "emailDate" .= ("Tue, 28 Oct 2026 18:12:04 +0000" :: Text)
            ]
        )

  it "asks Claude with the model from the config, and logs the prompt and the response" $ withEnv \env -> do
    requestVar <- newIORef Nothing
    let response = mkResponse "tx1" ["Item A"]
    void $ suggest env [newTx] \request -> writeIORef requestVar (Just request) $> response

    request <- readIORef requestVar >>= maybe (expectationFailure "Claude was not called") pure
    request.model `shouldBe` "sonnet"
    -- An expense is negative in the db, and positive in the prompt.
    request.prompt `shouldSatisfy` T.isInfixOf "| tx1 | Black | 2026-10-30 | COMPRA AMAZON | 59.98 |"
    request.prompt `shouldSatisfy` T.isInfixOf "<email id=\"a@gmail.com/m1\">"

    let dir = env.logsDir </> "suggestions"
    files <- Dir.listDirectory dir
    prompts <- traverse (\file -> TIO.readFile (dir </> file)) $ filter ("-prompt.md" `isSuffixOf`) files
    prompts `shouldBe` [request.prompt]
    responses <- traverse (\file -> J.decodeFileStrict @Value (dir </> file)) $ filter ("-response.json" `isSuffixOf`) files
    responses `shouldBe` [Just response]

  it "warns about the accounts that fail or are not connected, and uses the others" $ withEnv \env -> do
    (suggestion, logs) <- suggest env [newTx] \_ -> pure $ mkResponse "tx1" ["Item A"]
    suggestion `shouldBe` Just "Item A"
    logs
      `shouldBe` [ "[Suggestions] Failed to fetch the e-mails of b@gmail.com: GmailError \"The token was revoked.\""
                 , "[Suggestions] Skipping c@gmail.com: it is not connected. Connect it on the Accounts page."
                 ]

  it "reads at most `maxEmailsPerAccount` e-mails from each account" $ withEnv \env -> do
    let suggestions = env.config.suggestions <&> \s -> s{maxEmailsPerAccount = 0}
    (_, logs) <- suggest env{config = env.config{suggestions}} [newTx] \_ -> throwM $ ClaudeError "Unexpected call to Claude"
    safeHead logs `shouldSatisfy` maybe False (T.isPrefixOf "[Gmail] More than 0 e-mails in a@gmail.com")

  it "does not lock the db while Claude works" $ withEnv \env -> do
    conn <- Util.mkInMemoryDbConn
    isLocked <- newIORef Nothing
    let
      claude :: ClaudeRequest -> IO Value
      claude _ = do
        isEmptyMVar conn >>= writeIORef isLocked . Just
        pure $ mkResponse "tx1" ["Item A"]
    void $ run env conn claude $ suggestDetails [newTx]
    readIORef isLocked >>= (`shouldBe` Just False)

  it "logs the error when Claude fails" $ withEnv \env -> do
    (suggestion, logs) <- suggest env [newTx] \_ -> throwM $ ClaudeError "Out of tokens"
    suggestion `shouldBe` Nothing
    safeHead (reverse logs) `shouldBe` Just "[Suggestions] Failed: ClaudeError \"Out of tokens\""

  it "logs the error when Claude's response is not valid" $ withEnv \env -> do
    (suggestion, logs) <- suggest env [newTx] \_ -> pure $ object []
    suggestion `shouldBe` Nothing
    safeHead (reverse logs) `shouldSatisfy` maybe False (T.isInfixOf "Failed to decode Claude's response")

  describe "does not ask Claude" do
    it "when the suggestions are off" $ withEnv \env -> do
      (_, logs) <- suggest env{config = env.config{suggestions = Nothing}} [newTx] unexpectedCall
      logs `shouldBe` []

    it "when there are no new transactions" $ withEnv \env -> do
      (_, logs) <- suggest env [] unexpectedCall
      logs `shouldBe` []

    it "when there are no e-mails" $ withEnv \env -> do
      let suggestions = env.config.suggestions <&> \s -> s{gmailAccounts = ["c@gmail.com"]}
      (_, logs) <- suggest env{config = env.config{suggestions}} [newTx] unexpectedCall
      logs `shouldBe` ["[Suggestions] Skipping c@gmail.com: it is not connected. Connect it on the Accounts page."]
 where
  -- `suggestDetails` would log this error.
  unexpectedCall :: ClaudeRequest -> IO Value
  unexpectedCall _ = throwM $ ClaudeError "Unexpected call to Claude"

{- | Inserts `newTx` in an empty db, and runs `suggestDetails` for the given transactions.
Returns the suggestion for `newTx` in the db, and the log messages.
-}
suggest :: Env -> [Db.TransactionJoinedRow] -> (ClaudeRequest -> IO Value) -> IO (Maybe Text, [Text])
suggest env newTxs claude = do
  conn <- Util.mkInMemoryDbConn
  (row, logs) <- run env conn claude do
    SQL.useConnection \c -> Db.insertTransactionJoinedRow c newTx
    suggestDetails newTxs
    SQL.useConnection \c -> Db.getTransactionItemById c newTx.transactionId 0
  pure (row >>= (.detailsSuggestion), logs)

newTx :: Db.TransactionJoinedRow
newTx =
  Db.TransactionJoinedRow
    { transactionId = "tx1"
    , account = "Black"
    , date = fromGregorian 2026 10 30
    , desc = "COMPRA AMAZON"
    , totalAmountCents = BECents (-59_98)
    , isExpense = True
    , itemIndex = 0
    , itemAmountCents = BECents (-59_98)
    , tag = Nothing
    , details = ""
    , detailsSuggestion = Nothing
    }
