module Expenses.Server.RunSuggestionsSpec where

import Config (AppConfig (..))
import CustomPrelude
import Data.Aeson (Value)
import Data.Text qualified as T
import Data.Time (Day, fromGregorian)
import Database qualified as Db
import Effectful.Error.Static (runErrorNoCallStack)
import Effectful.SQLite.Simple qualified as SQL
import Expenses.Effects.Claude (ClaudeRequest (..))
import Expenses.Server.Env (Env (..))
import Expenses.Server.Routes.RunSuggestions (runSuggestionsHandler)
import Expenses.Test.Suggestions
import Expenses.Test.Util qualified as Util
import Servant (ServerError (..))
import Test.Syd (Spec, describe, it, shouldBe)
import Types

spec :: Spec
spec = describe "runSuggestionsHandler" do
  it "asks Claude once about each transaction from the last `lookbackDays` days" $ withEnv \env -> do
    -- `now` is 2026-11-02, and `lookbackDays` is 14.
    (status, txIds) <-
      runSuggestions
        env
        False
        [ mkRow "today" (fromGregorian 2026 11 2)
        , mkRow "split" (fromGregorian 2026 10 30)
        , mkRow "first-day" (fromGregorian 2026 10 19)
        , mkRow "too-old" (fromGregorian 2026 10 18)
        ]
    status `shouldBe` Right ()
    txIds `shouldBe` ["today", "split", "first-day"]

  describe "when some transactions already have a suggestion" do
    let
      day = fromGregorian 2026 11 2
      rows = [mkRow "without" day, mkRowWithSuggestion (Just "Old") "with" day]

    it "skips them by default" $ withEnv \env -> do
      (_, txIds) <- runSuggestions env False rows
      txIds `shouldBe` ["without"]

    it "includes them with `overwrite`" $ withEnv \env -> do
      (_, txIds) <- runSuggestions env True rows
      txIds `shouldBe` ["without", "with"]

  it "fails when the suggestions are off" $ withEnv \env -> do
    (status, txIds) <- runSuggestions env{config = env.config{suggestions = Nothing}} False [mkRow "today" (fromGregorian 2026 11 2)]
    status `shouldBe` Left 400
    txIds `shouldBe` []

  it "does nothing in demo mode" $ withEnv \env -> do
    (status, txIds) <- runSuggestions env{demoMode = True} False [mkRow "today" (fromGregorian 2026 11 2)]
    status `shouldBe` Right ()
    txIds `shouldBe` []

{- | Runs the handler with the given transactions in the db. The transaction "split" gets a second item.
Returns the HTTP error code, and the IDs of the transactions in the prompts, in the order of the given transactions.
-}
runSuggestions :: Env -> Bool -> [Db.TransactionJoinedRow] -> IO (Either Int (), [Text])
runSuggestions env overwrite rows = do
  conn <- Util.mkInMemoryDbConn
  prompts <- newIORef []
  let
    claude :: ClaudeRequest -> IO Value
    claude request = modifyIORef' prompts (<> [request.prompt]) $> mkResponse "today" ["Item A"]
  (result, _) <- run env conn claude do
    SQL.useConnection \c -> do
      for_ rows $ Db.insertTransactionJoinedRow c
      whenJustM (Db.getTransactionById c "split") \TransactionRecord{transactionId, account, date, desc, totalAmountCents, items} ->
        Db.updateExistingRecord c TransactionRecord{transactionId, account, date, desc, totalAmountCents, items = items <> items}
    runErrorNoCallStack @ServerError $ runSuggestionsHandler overwrite
  promptLines <- concatMap lines <$> readIORef prompts
  let
    -- One entry for each row in the prompt's table.
    occurrences :: Db.TransactionJoinedRow -> [Text]
    occurrences row = row.transactionId <$ filter (T.isPrefixOf ("| " <> row.transactionId <> " |")) promptLines
  pure (bimap (.errHTTPCode) (const ()) result, concatMap occurrences rows)

mkRow :: Text -> Day -> Db.TransactionJoinedRow
mkRow = mkRowWithSuggestion Nothing

mkRowWithSuggestion :: Maybe Text -> Text -> Day -> Db.TransactionJoinedRow
mkRowWithSuggestion detailsSuggestion transactionId date =
  Db.TransactionJoinedRow
    { transactionId
    , account = "Black"
    , date
    , desc = "COMPRA AMAZON"
    , totalAmountCents = BECents (-59_98)
    , isExpense = True
    , itemIndex = 0
    , itemAmountCents = BECents (-59_98)
    , tag = Nothing
    , details = ""
    , detailsSuggestion
    }
