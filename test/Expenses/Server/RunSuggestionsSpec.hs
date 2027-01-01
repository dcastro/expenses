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
    (status, txIds, _) <-
      runSuggestions
        env
        defaultParams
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
      (_, txIds, _) <- runSuggestions env defaultParams rows
      txIds `shouldBe` ["without"]

    it "includes them with `overwrite`" $ withEnv \env -> do
      (_, txIds, _) <- runSuggestions env defaultParams{overwrite = True} rows
      txIds `shouldBe` ["without", "with"]

  it "uses `lookbackDays` and the filters from the request" $ withEnv \env -> do
    (status, txIds, emailIds) <-
      runSuggestions
        env
        defaultParams{lookbackDays = Just 93, emailFilter = Just "from:amazon", txDescriptionFilter = Just "amazon"}
        [ mkRow "recent" (fromGregorian 2026 11 2)
        , mkRow "first-day" (fromGregorian 2026 8 1)
        , mkRow "too-old" (fromGregorian 2026 7 31)
        , mkRowWith "COMPRA LIDL" Nothing "other-shop" (fromGregorian 2026 11 2)
        ]
    status `shouldBe` Right ()
    txIds `shouldBe` ["recent", "first-day"]
    -- The fake Gmail only returns this e-mail for the query with the filter and the 93 days.
    emailIds `shouldBe` ["a@gmail.com/m2"]

  it "fails when the suggestions are off" $ withEnv \env -> do
    (status, txIds, _) <- runSuggestions env{config = env.config{suggestions = Nothing}} defaultParams [mkRow "today" (fromGregorian 2026 11 2)]
    status `shouldBe` Left 400
    txIds `shouldBe` []

  it "does nothing in demo mode" $ withEnv \env -> do
    (status, txIds, _) <- runSuggestions env{demoMode = True} defaultParams [mkRow "today" (fromGregorian 2026 11 2)]
    status `shouldBe` Right ()
    txIds `shouldBe` []

-- | The query parameters of the request.
data Params = Params
  { overwrite :: Bool
  , lookbackDays :: Maybe Natural
  , emailFilter :: Maybe Text
  , txDescriptionFilter :: Maybe Text
  }

defaultParams :: Params
defaultParams = Params{overwrite = False, lookbackDays = Nothing, emailFilter = Nothing, txDescriptionFilter = Nothing}

{- | Runs the handler with the given transactions in the db. The transaction "split" gets a second item.
Returns the HTTP error code, the IDs of the transactions in the prompts (in the order of the given transactions),
and the IDs of the e-mails in the prompts.
-}
runSuggestions :: Env -> Params -> [Db.TransactionJoinedRow] -> IO (Either Int (), [Text], [Text])
runSuggestions env Params{overwrite, lookbackDays, emailFilter, txDescriptionFilter} rows = do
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
    runErrorNoCallStack @ServerError $ runSuggestionsHandler overwrite lookbackDays emailFilter txDescriptionFilter
  promptLines <- concatMap lines <$> readIORef prompts
  let
    -- One entry for each row in the prompt's table.
    occurrences :: Db.TransactionJoinedRow -> [Text]
    occurrences row = row.transactionId <$ filter (T.isPrefixOf ("| " <> row.transactionId <> " |")) promptLines
    emailIds = map (T.takeWhile (/= '"')) $ mapMaybe (T.stripPrefix "<email id=\"") promptLines
  pure (bimap (.errHTTPCode) (const ()) result, concatMap occurrences rows, emailIds)

mkRow :: Text -> Day -> Db.TransactionJoinedRow
mkRow = mkRowWithSuggestion Nothing

mkRowWithSuggestion :: Maybe Text -> Text -> Day -> Db.TransactionJoinedRow
mkRowWithSuggestion = mkRowWith "COMPRA AMAZON"

mkRowWith :: Text -> Maybe Text -> Text -> Day -> Db.TransactionJoinedRow
mkRowWith desc detailsSuggestion transactionId date =
  Db.TransactionJoinedRow
    { transactionId
    , account = "Black"
    , date
    , desc
    , totalAmountCents = BECents (-59_98)
    , isExpense = True
    , itemIndex = 0
    , itemAmountCents = BECents (-59_98)
    , tag = Nothing
    , details = ""
    , detailsSuggestion
    }
