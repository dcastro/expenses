-- | Google sends the browser here at the end of the OAuth flow that `ConnectGmail` starts.
module Expenses.Server.Routes.GmailCallback where

import CustomPrelude
import Data.Text qualified as T
import Data.UUID (UUID)
import Effectful
import Effectful.Log
import Effectful.Reader.Static qualified as R
import Effectful.Time qualified as Time
import Expenses.Effects
import Expenses.Effects.Gmail qualified as Gmail
import Expenses.Server.Routes.ConnectGmail (PendingConnection (..), takePendingConnection)
import Expenses.Server.Utils (throwJsonError)
import Expenses.State (GmailConnection (..))
import Expenses.State qualified as State
import Servant (Header, Headers, NoContent (..), addHeader, err400)
import Types (Admin)

gmailCallbackHandler ::
  (Gmail :> es, Time :> es, Log :> es, Error ServerError :> es, Reader Env :> es, IOE :> es) =>
  Admin ->
  -- | `state`
  UUID ->
  -- | `code`: present when the user approves the access.
  Maybe Text ->
  -- | `error`: present when the user doesn't approve the access.
  Maybe Text ->
  Eff es (Headers '[Header "Location" Text] NoContent)
gmailCallbackHandler _admin oauthState mbCode mbError = do
  pending@PendingConnection{email} <-
    takePendingConnection oauthState
      >>= maybe (throwJsonError @Text err400 "Unknown `state`. Connect the Gmail account again.") pure

  case mbCode of
    Just code -> connect pending code
    Nothing -> logAttention_ [i|[Gmail] #{email} was not connected. Google's error: #{fromMaybe "none" mbError}|]

  pure $ addHeader @"Location" pending.redirect NoContent

connect ::
  (Gmail :> es, Time :> es, Log :> es, Error ServerError :> es, Reader Env :> es, IOE :> es) =>
  PendingConnection ->
  Text ->
  Eff es ()
connect PendingConnection{email, callbackUrl} code = do
  refreshToken <- Gmail.exchangeAuthCode callbackUrl code
  accessToken <- Gmail.getAccessToken refreshToken

  -- `login_hint` is only a hint: the user can choose a different account in Google's page.
  actualEmail <- Gmail.getProfileEmail accessToken
  when (T.toCaseFold actualEmail /= T.toCaseFold email) do
    throwJsonError @Text err400 [i|Expected the account #{email}, but Google connected #{actualEmail}|]

  env <- R.ask @Env
  connectedAt <- Time.currentTime
  State.upsertGmailConnection env.statePath email GmailConnection{refreshToken, connectedAt}
  logInfo_ [i|[Gmail] Connected #{email}|]
