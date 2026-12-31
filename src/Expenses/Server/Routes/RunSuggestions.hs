module Expenses.Server.Routes.RunSuggestions where

import Config (AppConfig (..), SuggestionsConfig (..))
import CustomPrelude
import Data.Time (addDays, utctDay)
import Database qualified as Db
import Effectful
import Effectful.Log
import Effectful.Reader.Static qualified as R
import Effectful.Time qualified as Time
import Expenses.Effects
import Expenses.Server.CronJobs.Sync.Suggestions (suggestDetails)
import Expenses.Server.Utils (throwJsonError)
import Servant (NoContent (..), err400)

{- | Suggests descriptions for the transactions from the last `lookbackDays` days, without a sync.

It includes the transactions that already have details.
Like in the sync job, failures are only logged.
-}
runSuggestionsHandler ::
  (Reader Env :> es, FileSystem :> es, Gmail :> es, Claude :> es, Log :> es, Time :> es, EventLog :> es, SQLite :> es, Concurrent :> es, Error ServerError :> es, IOE :> es) =>
  {- | `overwrite`: whether to include the transactions that already have a suggestion.
  A new suggestion replaces the old one.
  -}
  Bool ->
  Eff es NoContent
runSuggestionsHandler overwrite = do
  env <- R.ask @Env
  if env.demoMode
    then
      -- Don't use the Claude subscription from the public demo server.
      pure NoContent
    else do
      SuggestionsConfig{lookbackDays} <-
        env.config.suggestions
          & maybe (throwJsonError @Text err400 "There is no `suggestions` section in the config.") pure
      today <- utctDay <$> Time.currentTime
      let
        startDate = addDays (negate $ fromIntegral @Int @Integer lookbackDays) today
        -- `getTransactionsByDate` excludes the end date.
        endDate = addDays 1 today
      rows <- useConnection \conn -> Db.getTransactionsByDate conn startDate endDate
      -- There is one row for each item. Keep one row for each transaction.
      -- All the items of a transaction have the same suggestion.
      let txs = filter (\row -> row.itemIndex == 0 && (overwrite || isNothing row.detailsSuggestion)) rows
      logInfo_ [i|[Suggestions] Running for #{length txs} transactions, from #{startDate} to #{today}. Overwrite: #{overwrite}.|]
      suggestDetails txs
      pure NoContent
