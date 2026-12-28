module Expenses.Server.Routes.GetGmailAccounts where

import Config (AppConfig (..), SuggestionsConfig (..))
import CustomPrelude
import Data.Aeson.TH (defaultOptions, deriveToJSON)
import Data.Map.Strict qualified as Map
import Data.Time (UTCTime)
import Effectful
import Effectful.Reader.Static qualified as R
import Expenses.Effects
import Expenses.State qualified as State

data GmailAccount = GmailAccount
  { email :: Text
  , connectedAt :: Maybe UTCTime
  -- ^ `Nothing` if the user has not connected the account.
  }
  deriving stock (Show, Eq, Generic)

$(deriveToJSON defaultOptions ''GmailAccount)

-- | Returns the Gmail accounts in the config. The list is empty if the suggestions are off.
getGmailAccountsHandler :: (Reader Env :> es, IOE :> es) => Eff es [GmailAccount]
getGmailAccountsHandler = do
  env <- R.ask @Env
  st <- State.loadState env.statePath
  let
    toAccount :: Text -> GmailAccount
    toAccount email =
      GmailAccount{email, connectedAt = Map.lookup email st.gmailConnections <&> (.connectedAt)}
  pure $ maybe [] (map toAccount . (.gmailAccounts)) env.config.suggestions
