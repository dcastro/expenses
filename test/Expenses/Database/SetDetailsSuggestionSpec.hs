module Expenses.Database.SetDetailsSuggestionSpec where

import CustomPrelude
import Data.Time (fromGregorian)
import Database qualified as Db
import Effectful
import Effectful.Concurrent (runConcurrent)
import Effectful.SQLite.Simple qualified as SQL
import Expenses.Test.Util qualified as Util
import Test.Syd (Spec, describe, it, shouldBe)
import Types

spec :: Spec
spec = describe "setDetailsSuggestion" do
  it "changes all the items of the transaction, and only that transaction" do
    conn <- Util.mkInMemoryDbConn
    (indexes, tx1, tx2) <-
      runEff $ runConcurrent $ SQL.runSQLiteSync conn $ SQL.useConnection \c -> do
        Db.insertTransactionJoinedRow c $ mkRow "tx1"
        Db.insertTransactionJoinedRow c $ mkRow "tx2"
        splitInTwo c "tx1"
        indexes <- Db.setDetailsSuggestion c "tx1" "Item A\nItem B"
        (indexes,,) <$> Db.getTransactionById c "tx1" <*> Db.getTransactionById c "tx2"

    indexes `shouldBe` [0, 1]
    suggestions tx1 `shouldBe` Just [Just "Item A\nItem B", Just "Item A\nItem B"]
    suggestions tx2 `shouldBe` Just [Nothing]

  it "returns no indexes when the transaction does not exist" do
    conn <- Util.mkInMemoryDbConn
    indexes <- runEff $ runConcurrent $ SQL.runSQLiteSync conn $ SQL.useConnection \c -> Db.setDetailsSuggestion c "unknown" "Item"
    indexes `shouldBe` []
 where
  suggestions :: Maybe TransactionRecord -> Maybe [Maybe Text]
  suggestions = fmap \tx -> map (.detailsSuggestion) tx.items

mkRow :: Text -> Db.TransactionJoinedRow
mkRow transactionId =
  Db.TransactionJoinedRow
    { transactionId
    , account = "bank"
    , date = fromGregorian 2026 10 30
    , desc = "COMPRA AMAZON EU SARL LUXEMBOURG"
    , totalAmountCents = BECents (-20_00)
    , isExpense = True
    , itemIndex = 0
    , itemAmountCents = BECents (-20_00)
    , tag = Nothing
    , details = ""
    , detailsSuggestion = Nothing
    }

-- | Replaces the items of a transaction with two copies of them.
splitInTwo :: (SQL.SQLite :> es) => SQL.Connection -> Text -> Eff es ()
splitInTwo conn txId =
  whenJustM (Db.getTransactionById conn txId) \TransactionRecord{transactionId, account, date, desc, totalAmountCents, items} ->
    Db.updateExistingRecord conn
      $ TransactionRecord{transactionId, account, date, desc, totalAmountCents, items = items <> items}
