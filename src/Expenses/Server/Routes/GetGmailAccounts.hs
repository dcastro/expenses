module Expenses.Server.Routes.GetGmailAccounts where

import Config (AppConfig (..))
import CustomPrelude
import Data.Aeson.TH (defaultOptions, deriveToJSON)
import Data.Map.Strict qualified as Map
import Data.Time (UTCTime)
import Effectful
import Effectful.Reader.Static qualified as R
import Expenses.Effects
import Expenses.State (AppState (..), GmailConnection (..))
import Expenses.State qualified as State

data GmailAccount = GmailAccount
  { email :: Text
  , connectedAt :: UTCTime
  }
  deriving stock (Show, Eq, Generic)

data GetGmailAccountsResponse = GetGmailAccountsResponse
  { enabled :: Bool
  -- ^ Whether the description suggestions are on. If they are off, the user can't connect an account.
  , accounts :: [GmailAccount]
  }
  deriving stock (Show, Eq, Generic)

$( mconcat
     [ deriveToJSON defaultOptions ''GmailAccount
     , deriveToJSON defaultOptions ''GetGmailAccountsResponse
     ]
 )

-- | Returns the Gmail accounts that the users have connected.
getGmailAccountsHandler :: (Reader Env :> es, IOE :> es) => Eff es GetGmailAccountsResponse
getGmailAccountsHandler = do
  env <- R.ask @Env
  st <- State.loadState env.statePath
  let
    toAccount :: (Text, State.GmailConnection) -> GmailAccount
    toAccount (email, connection) = GmailAccount{email, connectedAt = connection.connectedAt}
  pure
    GetGmailAccountsResponse
      { enabled = isJust env.config.suggestions
      , accounts = map toAccount $ Map.toList st.gmailConnections
      }
