module Expenses.Server.Routes.DisconnectGmail where

import CustomPrelude
import Effectful
import Effectful.Log
import Effectful.Reader.Static qualified as R
import Expenses.Effects
import Expenses.State qualified as State
import Servant (NoContent (..))
import Types (Admin)

{- | Deletes the refresh token of a Gmail account, so that the server stops reading its e-mails.
It does nothing if the account is not connected.

NOTE: we don't revoke the token at Google. That would remove the access of all the clients in the
Google Cloud project, so a "disconnect" in the dev server would also disconnect the prod server.
See: https://developers.google.com/identity/protocols/oauth2/web-server#tokenrevoke
-}
disconnectGmailHandler :: (Log :> es, Reader Env :> es, IOE :> es) => Admin -> Text -> Eff es NoContent
disconnectGmailHandler _admin email = do
  env <- R.ask @Env
  State.deleteGmailConnection env.statePath email
  logInfo_ [i|[Gmail] Disconnected #{email}|]
  pure NoContent
