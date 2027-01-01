-- | Tests the whole "Connect Gmail" flow, with a fake `Gmail`.
module Expenses.Server.ConnectGmailSpec where

import Config (AppConfig (..), SuggestionsConfig (..))
import Config qualified
import CustomPrelude
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian)
import Data.UUID (UUID)
import Data.UUID qualified as UUID
import Effectful
import Effectful.Dispatch.Dynamic (interpret)
import Effectful.Error.Static (runErrorNoCallStack)
import Effectful.Log (runLog)
import Effectful.Reader.Static (runReader)
import Effectful.Time qualified as Time
import Expenses.Effects (Env (..), Error, Gmail, Log, NextUUID, Reader, Time)
import Expenses.Effects.Gmail (AccessToken (..), Gmail (..), RefreshToken (..))
import Expenses.Effects.NextUUID (runNextUUID)
import Expenses.Server.Routes.ConnectGmail
import Expenses.Server.Routes.DisconnectGmail (disconnectGmailHandler)
import Expenses.Server.Routes.GetGmailAccounts (GetGmailAccountsResponse (..), GmailAccount (..), getGmailAccountsHandler)
import Expenses.Server.Routes.GmailCallback (gmailCallbackHandler)
import Expenses.State (AppState (..), GmailConnection (..), loadState)
import Expenses.Test.Util qualified as Util
import Log (LogLevel (..))
import Network.HTTP.Types (parseSimpleQuery)
import Servant (ServerError (..), getHeaders)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Syd (Spec, describe, expectationFailure, it, shouldBe)

spec :: Spec
spec = describe "Connect Gmail" do
  it "links to Google's authorization page" $ withEnv \env -> do
    params <- run env (connect Nothing) >>= expectRight
    Map.delete "state" params
      `shouldBe` Map.fromList
        [ ("client_id", "google-client-id")
        , ("redirect_uri", "https://example.com/gmail/callback")
        , ("response_type", "code")
        , ("scope", "https://www.googleapis.com/auth/gmail.readonly")
        , ("access_type", "offline")
        , ("prompt", "select_account consent")
        ]

  it "asks Google for the account that the user wants to connect again" $ withEnv \env -> do
    params <- run env (connect (Just "someone@gmail.com")) >>= expectRight
    Map.lookup "login_hint" params `shouldBe` Just "someone@gmail.com"
    Map.lookup "prompt" params `shouldBe` Just "consent"

  it "fails when the suggestions are off" $ withEnv \env -> do
    result <- run env{config = env.config{suggestions = Nothing}} (connect Nothing)
    statusOf result `shouldBe` Left 400

  it "tells the frontend when the suggestions are off" $ withEnv \env -> do
    rsp <- expectRight =<< run env{config = env.config{suggestions = Nothing}} getGmailAccountsHandler
    rsp `shouldBe` GetGmailAccountsResponse{enabled = False, accounts = []}

  it "stores the connection, and returns to the frontend" $ withEnv \env -> do
    (location, rsp) <-
      expectRight =<< run env do
        oauthState <- connectAndGetState
        rsp <- gmailCallbackHandler Config.cronUser oauthState (Just "good-code") Nothing
        (getHeaders rsp,) <$> getGmailAccountsHandler
    location `shouldBe` [("Location", frontendUrl)]
    rsp `shouldBe` GetGmailAccountsResponse{enabled = True, accounts = [GmailAccount{email = "someone@gmail.com", connectedAt = now}]}
    st <- loadState env.statePath
    st.gmailConnections
      `shouldBe` Map.fromList
        [("someone@gmail.com", GmailConnection{refreshToken = RefreshToken "refresh", connectedAt = now})]

  it "connects more than one account, and stores each account once" $ withEnv \env -> do
    void $ expectRight =<< run env do
      for_ ["good-code", "other-code", "good-code"] \code -> do
        oauthState <- connectAndGetState
        gmailCallbackHandler Config.cronUser oauthState (Just code) Nothing
    st <- loadState env.statePath
    Map.keys st.gmailConnections `shouldBe` ["someone.else@gmail.com", "someone@gmail.com"]

  it "disconnects an account" $ withEnv \env -> do
    rsp <-
      expectRight =<< run env do
        oauthState <- connectAndGetState
        void $ gmailCallbackHandler Config.cronUser oauthState (Just "good-code") Nothing
        void $ disconnectGmailHandler Config.cronUser "someone@gmail.com"
        getGmailAccountsHandler
    rsp `shouldBe` GetGmailAccountsResponse{enabled = True, accounts = []}

  it "rejects an unknown `state`" $ withEnv \env -> do
    result <- run env $ gmailCallbackHandler Config.cronUser UUID.nil (Just "good-code") Nothing
    statusOf result `shouldBe` Left 400

  it "accepts each `state` only once" $ withEnv \env -> do
    result <- run env do
      oauthState <- connectAndGetState
      void $ gmailCallbackHandler Config.cronUser oauthState (Just "good-code") Nothing
      gmailCallbackHandler Config.cronUser oauthState (Just "good-code") Nothing
    statusOf result `shouldBe` Left 400

  it "returns to the frontend without a connection when the user does not approve" $ withEnv \env -> do
    location <-
      expectRight =<< run env do
        oauthState <- connectAndGetState
        getHeaders <$> gmailCallbackHandler Config.cronUser oauthState Nothing (Just "access_denied")
    location `shouldBe` [("Location", frontendUrl)]
    st <- loadState env.statePath
    st.gmailConnections `shouldBe` Map.empty

frontendUrl :: (IsString s) => s
frontendUrl = "https://example.com/#/accounts"

now :: UTCTime
now = UTCTime (fromGregorian 2026 11 2) 0

withEnv :: (Env -> IO a) -> IO a
withEnv act =
  withSystemTempDirectory "expenses-gmail" \dir -> do
    env <- Util.mkTestEnv
    let suggestions =
          SuggestionsConfig
            { gmailQuery = ""
            , lookbackDays = 14
            , maxEmailsPerAccount = 200
            , claudeModel = "sonnet"
            , gmailOAuthCallbackUrl = "https://example.com/gmail/callback"
            }
    act env{statePath = dir </> "state.yaml", config = env.config{suggestions = Just suggestions}}

type Effects = '[Gmail, NextUUID, Time, Error ServerError, Reader Env, Log, IOE]

run :: Env -> Eff Effects a -> IO (Either ServerError a)
run env act =
  act
    & interpret
      ( \_ -> \case
          ExchangeAuthCode "https://example.com/gmail/callback" "good-code" -> pure $ RefreshToken "refresh"
          GetAccessToken (RefreshToken "refresh") -> pure $ AccessToken "access"
          -- Google keeps the case that the user chose for the address.
          GetProfileEmail (AccessToken "access") -> pure "Someone@gmail.com"
          ExchangeAuthCode "https://example.com/gmail/callback" "other-code" -> pure $ RefreshToken "other-refresh"
          GetAccessToken (RefreshToken "other-refresh") -> pure $ AccessToken "other-access"
          GetProfileEmail (AccessToken "other-access") -> pure "someone.else@gmail.com"
          _ -> error "Unexpected call"
      )
    & runNextUUID
    & Time.runFrozenTime now
    & runErrorNoCallStack @ServerError
    & runReader env
    & runLog "test" mempty LogAttention
    & runEff

-- | Starts the flow, and returns the query parameters of the link to Google.
connect :: Maybe Text -> Eff Effects (Map ByteString ByteString)
connect email = do
  rsp <- connectGmailHandler Config.cronUser ConnectGmailBody{redirect = frontendUrl, email}
  let (url, query) = T.breakOn "?" rsp.link
  liftIO $ url `shouldBe` "https://accounts.google.com/o/oauth2/v2/auth"
  pure $ Map.fromList $ parseSimpleQuery $ encodeUtf8 query

connectAndGetState :: Eff Effects UUID
connectAndGetState = fromMaybe (error "No valid `state`") . (UUID.fromASCIIBytes <=< Map.lookup "state") <$> connect Nothing

statusOf :: Either ServerError a -> Either Int ()
statusOf = bimap (.errHTTPCode) (const ())

expectRight :: (Show e) => Either e a -> IO a
expectRight = \case
  Right a -> pure a
  Left err -> expectationFailure (show err)
