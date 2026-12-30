module Expenses.Server.CronJobs.SyncSpec where

import Config (AppConfig (..))
import CustomPrelude
import Data.Aeson (Value, toJSON)
import Data.Time (fromGregorian)
import Database qualified as Db
import Effectful
import Effectful.Dispatch.Dynamic (interpret)
import Effectful.SQLite.Simple qualified as SQL
import Expenses.Effects.Claude (ClaudeError (..), ClaudeRequest)
import Expenses.Effects.Nordigen (Nordigen (..))
import Expenses.Server.CronJobs.Sync (nordigenJob)
import Expenses.Server.Env (Env (..))
import Expenses.Test.Suggestions
import Expenses.Test.Util qualified as Util
import Servant.Auth.Client qualified as SA
import Test.Syd (Spec, describe, it, shouldBe)
import Types

spec :: Spec
spec = describe "nordigenJob" do
  it "inserts the new transactions, and suggests a description for them" $ withEnv \env -> do
    tx <- sync env \_ -> pure $ mkResponse "black-id--1" ["Item A"]
    (tx <&> (.desc)) `shouldBe` Just "COMPRA AMAZON"
    (tx <&> (.detailsSuggestion)) `shouldBe` Just (Just "Item A")

  it "inserts the new transactions when Claude fails" $ withEnv \env -> do
    tx <- sync env \_ -> throwM $ ClaudeError "Out of tokens"
    (tx <&> (.desc)) `shouldBe` Just "COMPRA AMAZON"
    (tx <&> (.detailsSuggestion)) `shouldBe` Just Nothing

  it "asks Claude only about new transactions" $ withEnv \env -> do
    calls <- newIORef (0 :: Int)
    conn <- Util.mkInMemoryDbConn
    void $ run env{config = withAccount env.config} conn (\_ -> modifyIORef' calls (+ 1) $> mkResponse "black-id--1" ["Item A"]) do
      runFakeNordigen nordigenJob
      runFakeNordigen nordigenJob
    readIORef calls >>= (`shouldBe` 1)

-- | Runs the sync job with an empty db, and returns the new transaction.
sync :: Env -> (ClaudeRequest -> IO Value) -> IO (Maybe Db.TransactionJoinedRow)
sync env claude = do
  conn <- Util.mkInMemoryDbConn
  fst <$> run env{config = withAccount env.config} conn claude do
    runFakeNordigen nordigenJob
    SQL.useConnection \c -> Db.getTransactionItemById c "black-id--1" 0

withAccount :: AppConfig -> AppConfig
withAccount config =
  config{institutions = [InstitutionInfo{institutionId = "BANK", accounts = [account]}]}
 where
  account :: InstitutionAccountInfo
  account = InstitutionAccountInfo{accountName = "Black", accountId = "black-id", flipSign = False, notifyBalance = False}

-- | The account has one transaction.
runFakeNordigen :: Eff (Nordigen ': es) a -> Eff es a
runFakeNordigen = interpret \_ -> \case
  Login -> pure $ SA.Token "token"
  GetTransactions _ "black-id" -> pure $ toJSON TransactionResponse{transactions = TransactionObj{booked = [apiTx]}}
  _ -> error "Unexpected call to Nordigen"
 where
  apiTx :: ApiTransaction
  apiTx =
    ApiTransaction
      { bookingDate = fromGregorian 2026 10 30
      , internalTransactionId = "1"
      , remittanceInformationUnstructured = "COMPRA AMAZON"
      , transactionAmount = Amount{amount = "-59.98", currency = "EUR"}
      , transactionId = Nothing
      , entryReference = Nothing
      , valueDate = fromGregorian 2026 10 30
      }
