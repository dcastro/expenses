{-# OPTIONS_GHC -Wno-orphans #-}

module Expenses.Server.Routes where

import Config (AppConfig)
import Config qualified
import Control.Concurrent.MVar qualified as M
import CustomPrelude
import Data.List qualified as List
import Data.Time.Calendar.Month (Month)
import Data.UUID (UUID)
import Effectful.Reader.Static qualified as R
import Effectful.SQLite.Simple (Connection)
import Effectful.SQLite.Simple qualified as SQL
import Expenses.Effects (AppM)
import Expenses.Effects qualified as Effects
import Expenses.Server.CronJobs qualified as CronJob
import Expenses.Server.Env (Env (..))
import Expenses.Server.Options (ServerOptions (..))
import Expenses.Server.Options qualified as Opt
import Expenses.Server.Routes.AllAccounts qualified as AllAccounts
import Expenses.Server.Routes.AllTags qualified as AllTags
import Expenses.Server.Routes.ConnectGmail qualified as ConnectGmail
import Expenses.Server.Routes.DisconnectGmail qualified as DisconnectGmail
import Expenses.Server.Routes.GetAvailableDateRange (DateRange)
import Expenses.Server.Routes.GetAvailableDateRange qualified as GetAvailableDateRange
import Expenses.Server.Routes.GetBudget qualified as GetBudget
import Expenses.Server.Routes.GetGmailAccounts qualified as GetGmailAccounts
import Expenses.Server.Routes.GetReviewTransactions qualified as GetReviewTransactions
import Expenses.Server.Routes.GetSyncStatus qualified as GetSyncStatus
import Expenses.Server.Routes.GetTransactionItems qualified as GetTransactionItems
import Expenses.Server.Routes.GetTransactions qualified as GetTransactions
import Expenses.Server.Routes.GmailCallback qualified as GmailCallback
import Expenses.Server.Routes.InsertNew qualified as InsertNew
import Expenses.Server.Routes.ModifyTransaction qualified as ModifyTransaction
import Expenses.Server.Routes.RenewRequisition qualified as RenewRequisition
import Expenses.Server.Routes.RunBalanceCheck qualified as RunBalanceCheck
import Expenses.Server.Routes.RunSuggestions qualified as RunSuggestions
import Expenses.Server.Routes.RunSync qualified as RunSync
import Expenses.Server.Routes.Search qualified as Search
import Expenses.Server.Routes.SplitTransactionItems qualified as SplitTransactionItems
import Expenses.Server.Utils (throwJsonError')
import Log
import Log.Backend.StandardOutput (withStdOutLogger)
import Network.HTTP.Types (hAuthorization, hContentType)
import Network.Wai qualified as Wai
import Network.Wai.Application.Static qualified as Wai
import Network.Wai.Handler.Warp (run)
import Network.Wai.Middleware.Cors qualified as Cors
import Network.Wai.Middleware.RequestLogger qualified as RequestLogger
import Servant.API
import Servant.Server
import Servant.Server.Experimental.Auth qualified as SS
import Servant.Server.Generic (AsServerT)
import Servant.Server.StaticFiles qualified as S
import System.IO qualified as IO
import Types (Admin (..), TagName, Username (..), mkUsername)
import Util qualified

type RequiredParam = QueryParam' '[Required, Strict]

type MyAPI = NamedRoutes API

-- See:
--  * https://docs.servant.dev/en/inserting_doc_namedroutes/cookbook/namedRoutes/NamedRoutes.html
--  * https://docs.servant.dev/en/latest/cookbook/using-custom-monad/UsingCustomMonad.html
--  * https://docs.servant.dev/en/latest/cookbook/hoist-server-with-context/HoistServerWithContext.html
--  * https://docs.servant.dev/en/latest/tutorial/Authentication.html
--  * https://docs.servant.dev/en/latest/cookbook/jwt-and-basic-auth/JWTAndBasicAuth.html
type API :: forall k. k -> Type
data API mode = API
  { private :: mode :- AuthProtect "cloudflare-auth" :> NamedRoutes PrivateAPI
  , admin :: mode :- AuthProtect "admin" :> NamedRoutes AdminAPI
  , health :: mode :- "health" :> Get '[JSON] Text
  , static :: mode :- Raw
  }
  deriving stock (Generic)

type PrivateAPI :: forall k. k -> Type
data PrivateAPI mode = PrivateAPI
  { transactions ::
      mode
        :- "transactions"
          :> RequiredParam "start" Month
          :> RequiredParam "end" Month
          :> Get '[JSON] GetTransactions.GetTransactions
  , reviewTransactions ::
      mode
        :- "transactions"
          :> "review"
          :> Get '[JSON] [GetTransactions.TransactionItem]
  , getTransactionItems ::
      mode
        :- "transactions"
          :> Capture "transactionId" Text
          :> "items"
          :> Get '[JSON] [GetTransactions.ShortTransactionItem]
  , isAdmin :: mode :- "is-admin" :> Get '[JSON] Bool
  , search ::
      mode
        :- "search"
          :> ReqBody '[JSON] Search.RawSearchParams
          :> Post '[JSON] (Vector GetTransactions.TransactionItem)
  , allTags :: mode :- "tags" :> Get '[JSON] (Set TagName)
  , allAccounts :: mode :- "accounts" :> Get '[JSON] [Text]
  , syncStatus :: mode :- "sync-status" :> Get '[JSON] GetSyncStatus.SyncStatusResponse
  , getAvailableDateRange :: mode :- "dates" :> Get '[JSON] DateRange
  , budget :: mode :- "budget" :> RequiredParam "month" Month :> Get '[JSON] GetBudget.BudgetInfo
  , gmailAccounts :: mode :- "gmail" :> "accounts" :> Get '[JSON] GetGmailAccounts.GetGmailAccountsResponse
  }
  deriving stock (Generic)

type AdminAPI :: forall k. k -> Type
data AdminAPI mode = AdminAPI
  { modifyTransaction ::
      mode
        :- "transactions"
          :> ReqBody '[JSON] ModifyTransaction.ModifyTransaction
          :> Put '[JSON] GetTransactions.TransactionItem
  , insertTransaction ::
      mode
        :- "transactions"
          :> ReqBody '[JSON] InsertNew.NewTransactionItem
          :> Post '[JSON] GetTransactions.TransactionItem
  , splitTransactionItems ::
      mode
        :- "transactions"
          :> Capture "transactionId" Text
          :> "split"
          :> ReqBody '[JSON] [GetTransactions.NewShortTransactionItem]
          :> PostNoContent
  , runSync :: mode :- "sync" :> PostNoContent
  , runBalanceCheck :: mode :- "balance-check" :> PostNoContent
  , runSuggestions ::
      mode
        :- "suggestions"
          :> QueryFlag "overwrite"
          :> QueryParam "lookbackDays" Natural
          :> QueryParam "emailFilter" Text
          :> QueryParam "txDescriptionFilter" Text
          :> PostNoContent
  , renewRequisition ::
      mode
        :- "institutions"
          :> Capture "institutionId" Text
          :> "renew-requisition"
          :> ReqBody '[JSON] RenewRequisition.RenewRequisitionBody
          :> Post '[JSON] RenewRequisition.RenewRequisitionResponse
  , connectGmail ::
      mode
        :- "gmail"
          :> "connect"
          :> ReqBody '[JSON] ConnectGmail.ConnectGmailBody
          :> Post '[JSON] ConnectGmail.ConnectGmailResponse
  , disconnectGmail :: mode :- "gmail" :> "accounts" :> Capture "email" Text :> DeleteNoContent
  , gmailCallback ::
      mode
        :- "gmail"
          :> "callback"
          :> RequiredParam "state" UUID
          :> QueryParam "code" Text
          :> QueryParam "error" Text
          :> Verb 'GET 302 '[JSON] (Headers '[Header "Location" Text] NoContent)
  }
  deriving stock (Generic)

main :: IO ()
main = do
  -- Disable buffering, so output appears immediately in systemd's journal (journalctl).
  IO.hSetBuffering stdout IO.NoBuffering

  withStdOutLogger \stdout -> do
    opts@ServerOptions{port, user, resourcesDir, runCron, isVerbose} <-
      runLogger True stdout $
        Opt.mkServerOptions

    runLogger isVerbose stdout do
      conn <- mkDbConn opts stdout
      env <- mkEnv opts

      let ctx = mkAuthContext env.config user

      when runCron do
        CronJob.startCronJobs conn env stdout

      liftIO $
        run port $
          mkApp ctx isVerbose conn env stdout resourcesDir
            & requestLogger isVerbose
            & corsMiddleware
 where
  requestLogger :: Bool -> Application -> Application
  requestLogger isVerbose =
    if isVerbose
      then RequestLogger.logStdout
      else id

  corsMiddleware :: Application -> Application
  corsMiddleware = Cors.cors $ \_req ->
    let
      dflt = Cors.simpleCorsResourcePolicy
     in
      Just
        dflt
          { Cors.corsRequestHeaders = dflt.corsRequestHeaders <> [hContentType, hAuthorization]
          , Cors.corsMethods = dflt.corsMethods <> ["PUT", "DELETE"]
          }

  mkEnv :: (MonadIO m) => ServerOptions -> m Env
  mkEnv ServerOptions{eventLogPath, logsDir, demoMode, nordigenSecretId, nordigenSecretKey, ntfyTopic, googleClientId, googleClientSecret, claudeOAuthToken, claudeWorkDir, configPath, statePath} = do
    config <- Config.loadAppConfig configPath
    pure Env{eventLogPath, logsDir, demoMode, nordigenSecretId, nordigenSecretKey, ntfyTopic, googleClientId, googleClientSecret, claudeOAuthToken, claudeWorkDir, statePath, config}

  mkDbConn :: (MonadIO m, MonadLog m) => ServerOptions -> Logger -> m (MVar Connection)
  mkDbConn ServerOptions{dbPath, isVerbose} logger = do
    Util.checkDbExists dbPath
    dbConn <- liftIO $ SQL.open dbPath
    liftIO $ SQL.setTrace dbConn $ Just \t ->
      runLogger isVerbose logger do
        logTrace_ [i|SQL:\n#{t}|]
    liftIO $ M.newMVar dbConn

  mkAuthContext :: AppConfig -> Maybe Username -> Context '[SS.AuthHandler Wai.Request Username, SS.AuthHandler Wai.Request Admin]
  mkAuthContext config fallbackUser =
    userAuthHandler fallbackUser
      :. adminAuthHandler config fallbackUser
      :. EmptyContext

  userAuthHandler :: Maybe Username -> SS.AuthHandler Wai.Request Username
  userAuthHandler = SS.mkAuthHandler . authHandler'

  adminAuthHandler :: AppConfig -> Maybe Username -> SS.AuthHandler Wai.Request Admin
  adminAuthHandler config fallbackUser = SS.mkAuthHandler \request -> do
    user <- authHandler' fallbackUser request
    case Config.tryMkAdmin config user of
      Just admin -> pure admin
      Nothing -> throwJsonError' err403 [i|User is not an admin: #{user}|]

  runLogger :: Bool -> Logger -> LogT m a -> m a
  runLogger isVerbose logger action =
    runLogT
      Effects.loggerName
      logger
      (if isVerbose then LogTrace else LogInfo)
      action

-- This type instance binds together the `AuthHandler Request Username` and `AuthProtect` endpoints.
-- It tells the `HasServer` instance that our `Context` will supply a `Username` (via `AuthHandler`)
-- and that downstream combinators will have access to this `Username` value.
type instance SS.AuthServerData (AuthProtect "cloudflare-auth") = Username

type instance SS.AuthServerData (AuthProtect "admin") = Admin

-- We're using Cloudflare's Access for authentication.
-- When a user successfully authenticates, Cloudflare Access will pass through:
--  * `Cf-Access-Jwt-Assertion`: the JWT token
--  * `Cf-Access-Authenticated-User-Email`: the user's e-mail address.
--
-- Cloudflare docs:
--  * https://developers.cloudflare.com/cloudflare-one/identity/authorization-cookie/
--  * https://developers.cloudflare.com/cloudflare-one/identity/authorization-cookie/validating-json/
--  * https://developers.cloudflare.com/cloudflare-one/identity/authorization-cookie/application-token/
authHandler' :: Maybe Username -> Wai.Request -> Handler Username
authHandler' fallbackUser request = do
  let username =
        request
          & Wai.requestHeaders
          & List.lookup "Cf-Access-Authenticated-User-Email"

  case username of
    Nothing ->
      fallbackUser
        & throw401 "Missing header: `Cf-Access-Authenticated-User-Email`"
    Just username -> do
      username
        & decodeUtf8
        & mkUsername
        & throw401 [i|Invalid username: '#{username}'|]
 where
  throw401 :: Text -> Maybe a -> Handler a
  throw401 errMsg = \case
    Just a -> pure a
    Nothing -> throwJsonError' err401 errMsg

api :: Proxy MyAPI
api = Proxy

mkApp ::
  Context '[SS.AuthHandler Wai.Request Username, SS.AuthHandler Wai.Request Admin] ->
  Bool ->
  MVar Connection ->
  Env ->
  Logger ->
  FilePath ->
  Application
mkApp ctx isVerbose conn env logger resourcesDir =
  mkServer resourcesDir
    & serveWithContextT api ctx (Effects.naturalTransformation isVerbose conn env logger)

mkServer :: FilePath -> API (AsServerT AppM)
-- mkServer :: Logger -> FilePath -> ServerT MyAPI AppM
mkServer resourcesDir =
  API
    { private = \username ->
        PrivateAPI
          { transactions = GetTransactions.getTransactionsHandler
          , reviewTransactions = GetReviewTransactions.getReviewTransactionsHandler
          , getTransactionItems = GetTransactionItems.getTransactionItemsHandler
          , search = Search.searchHandler
          , isAdmin = isAdminHandler username
          , allTags = AllTags.allTagsHandler
          , allAccounts = AllAccounts.allAccountsHandler
          , syncStatus = GetSyncStatus.getSyncStatusHandler
          , getAvailableDateRange = GetAvailableDateRange.getAvailableDateRangeHandler
          , budget = GetBudget.getBudgetHandler
          , gmailAccounts = GetGmailAccounts.getGmailAccountsHandler
          }
    , admin = \admin ->
        AdminAPI
          { modifyTransaction = ModifyTransaction.modifyTransactionHandler admin
          , insertTransaction = InsertNew.insertTransactionHandler admin
          , splitTransactionItems = SplitTransactionItems.splitTransactionItemsHandler admin
          , runSync = RunSync.runSyncHandler
          , runBalanceCheck = RunBalanceCheck.runBalanceCheckHandler
          , runSuggestions = RunSuggestions.runSuggestionsHandler
          , renewRequisition = RenewRequisition.renewRequisitionHandler admin
          , connectGmail = ConnectGmail.connectGmailHandler admin
          , disconnectGmail = DisconnectGmail.disconnectGmailHandler admin
          , gmailCallback = GmailCallback.gmailCallbackHandler admin
          }
    , health = pure "OK"
    , static = getStaticHandler resourcesDir
    }

getStaticHandler :: FilePath -> Tagged AppM Application
getStaticHandler resourcesDir = do
  S.serveDirectoryWith $
    Wai.defaultFileServerSettings resourcesDir

isAdminHandler :: Username -> AppM Bool
isAdminHandler username = do
  config <- R.asks @Env (.config)
  pure $ isJust $ Config.tryMkAdmin config username
