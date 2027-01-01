-- | Starts the OAuth flow that gives the server read-only access to a Gmail account.
module Expenses.Server.Routes.ConnectGmail (
  ConnectGmailBody (..),
  ConnectGmailResponse (..),
  connectGmailHandler,

  -- * Pending connections
  PendingConnection (..),
  takePendingConnection,
) where

import Config (AppConfig (..), SuggestionsConfig (..))
import Control.Concurrent.MVar qualified as MVar
import CustomPrelude
import Data.Aeson.TH (defaultOptions, deriveFromJSON, deriveToJSON)
import Data.Map.Strict qualified as Map
import Data.UUID (UUID)
import Effectful
import Effectful.Reader.Static qualified as R
import Expenses.Effects
import Expenses.Effects.NextUUID qualified as NextUUID
import Expenses.Server.Utils (throwJsonError)
import GHC.IO (unsafePerformIO)
import Network.HTTP.Types (renderSimpleQuery)
import Servant (err400)
import Types (Admin)

data ConnectGmailBody = ConnectGmailBody
  { redirect :: Text
  -- ^ The frontend URL to return to at the end of the flow.
  , email :: Maybe Text
  -- ^ The account to connect again. If it's `Nothing`, Google asks the user to choose an account.
  }
  deriving stock (Show, Eq, Generic)

data ConnectGmailResponse = ConnectGmailResponse
  { link :: Text
  -- ^ The Google page where the user approves the access.
  }
  deriving stock (Show, Eq, Generic)

$( mconcat
     [ deriveFromJSON defaultOptions ''ConnectGmailBody
     , deriveToJSON defaultOptions ''ConnectGmailResponse
     ]
 )

-- | A connection that waits for the user to approve the access in Google's page.
data PendingConnection = PendingConnection
  { redirect :: Text
  , callbackUrl :: Text
  -- ^ Google requires the same URL in the authorization request and in the token request.
  }
  deriving stock (Show, Eq)

-- | The pending connections, by the `state` parameter of the authorization request.
{-# NOINLINE pendingConnectionsVar #-}
pendingConnectionsVar :: MVar (Map UUID PendingConnection)
pendingConnectionsVar =
  -- See: https://wiki.haskell.org/index.php?oldid=64612
  unsafePerformIO $ MVar.newMVar Map.empty

-- | Finds and removes a pending connection, so that each `state` can be used only once.
takePendingConnection :: (MonadIO m) => UUID -> m (Maybe PendingConnection)
takePendingConnection oauthState =
  liftIO $ MVar.modifyMVar pendingConnectionsVar \pending ->
    pure (Map.delete oauthState pending, Map.lookup oauthState pending)

connectGmailHandler ::
  (NextUUID :> es, Error ServerError :> es, Reader Env :> es, IOE :> es) =>
  Admin ->
  ConnectGmailBody ->
  Eff es ConnectGmailResponse
connectGmailHandler _admin ConnectGmailBody{redirect, email} = do
  env <- R.ask @Env
  SuggestionsConfig{gmailOAuthCallbackUrl = callbackUrl} <-
    env.config.suggestions
      & maybe (throwJsonError @Text err400 "There is no `suggestions` section in the config.") pure

  oauthState <- NextUUID.nextRandom
  liftIO $ MVar.modifyMVar_ pendingConnectionsVar $ pure . Map.insert oauthState PendingConnection{redirect, callbackUrl}
  pure ConnectGmailResponse{link = authorizationUrl env.googleClientId callbackUrl oauthState email}

-- | https://developers.google.com/identity/protocols/oauth2/web-server#creatingclient
authorizationUrl :: Text -> Text -> UUID -> Maybe Text -> Text
authorizationUrl clientId callbackUrl oauthState mbEmail =
  "https://accounts.google.com/o/oauth2/v2/auth" <> decodeUtf8 (renderSimpleQuery True params)
 where
  params :: [(ByteString, ByteString)]
  params =
    [ ("client_id", encodeUtf8 clientId)
    , ("redirect_uri", encodeUtf8 callbackUrl)
    , ("response_type", "code")
    , ("scope", "https://www.googleapis.com/auth/gmail.readonly")
    , -- Without `access_type=offline` and `prompt=consent`, Google doesn't always return a refresh token.
      ("access_type", "offline")
    , ("state", encodeUtf8 (NextUUID.toText oauthState))
    ]
      <> case mbEmail of
        Just email -> [("prompt", "consent"), ("login_hint", encodeUtf8 email)]
        -- Without `select_account`, Google can use the account of the current session, without asking.
        Nothing -> [("prompt", "select_account consent")]
