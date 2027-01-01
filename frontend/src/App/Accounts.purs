module App.Accounts where

import Prelude

import App.Routes as Routes
import Core.API as API
import Core.APITypes as API
import Core.Display (display)
import Data.Array as Arr
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Effect (Effect)
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import HtmlUtils (classes')
import HtmlUtils as HtmlUtils
import Routing.Duplex as RouteDuplex

type Slot id = forall query. H.Slot query Output id

type Input =
  { isAdmin :: Boolean
  }

data Output = SyncCompleted API.SyncAccountStatusResponse

type State =
  { isAdmin :: Boolean
  , institutions :: Array API.InstitutionSyncStatus
  -- Accounts that the user has connected to, but are missing from their config.
  , missingAccounts :: Array API.MissingInstitutionAccounts
  , gmail :: API.GetGmailAccountsResponse
  , loading :: Boolean -- Whether the account statuses are currently being loaded from the server
  , renewing :: Boolean -- Whether a requisition renewal is currently in progress
  , updatingGmail :: Boolean -- Whether we're currently connecting or disconnecting a Gmail account
  , syncing :: Boolean -- Whether we're currently syncing accounts
  -- Set of account IDs for which the sync error details are currently expanded in the UI
  , expandedErrors :: Set String
  }

data Action
  = Initialize
  | RenewRequisition String
  | ConnectGmail (Maybe String) -- The account to connect again, or `Nothing` to connect a new one
  | DisconnectGmail String
  | SyncNow
  | ToggleError String

component :: forall q m. MonadAff m => H.Component q Input Output m
component =
  H.mkComponent
    { initialState: \{ isAdmin } ->
        { isAdmin
        , institutions: []
        , missingAccounts: []
        , gmail: { enabled: false, accounts: [] }
        , loading: false
        , renewing: false
        , updatingGmail: false
        , syncing: false
        , expandedErrors: Set.empty
        }
    , render
    , eval: H.mkEval H.defaultEval
        { handleAction = handleAction
        , initialize = Just Initialize
        }
    }

render :: forall m. MonadAff m => State -> H.ComponentHTML Action () m
render state =
  HH.section []
    [ HH.section [ classes' "section is-fullheight" ]
        [ HH.h4 [ classes' "title is-4 has-text-centered" ]
            [ HH.text "Accounts" ]
        , renderMissingAccountsWarning state
        , if state.loading then
            HH.p [ classes' "has-text-grey" ] [ HH.text "Loading account statuses..." ]
          else
            HH.div [] (state.institutions <#> renderInstitution state)
        , if state.isAdmin then
            HH.div [ classes' "mt-4" ]
              [ HH.button
                  [ classes' $ "button is-primary" # HtmlUtils.addClassIf state.syncing "is-loading"
                  , HP.disabled (state.loading || state.renewing || state.syncing)
                  , HE.onClick \_ -> SyncNow
                  ]
                  [ HH.text "Sync now" ]
              ]
          else HH.text ""
        , renderGmailAccounts state
        ]
    ]

renderMissingAccountsWarning :: forall w. State -> HH.HTML w Action
renderMissingAccountsWarning state =
  if Arr.null state.missingAccounts then
    HH.text ""
  else
    HH.article [ classes' "message is-warning" ]
      [ HH.div [ classes' "message-header" ]
          [ HH.text "Missing configured accounts" ]
      -- NOTE: the `content` class sets the style for the `ul` lists.
      , HH.div [ classes' "message-body content" ]
          [ HH.p [] [ HH.text "You have successfully connected to these accounts, you can now add them to the config file:" ]
          , HH.ul [] (state.missingAccounts <#> renderMissingInstitution)
          ]
      ]
  where
  renderMissingInstitution :: API.MissingInstitutionAccounts -> HH.HTML w Action
  renderMissingInstitution missingInstitution =
    HH.li []
      [ HH.p []
          [ HH.text "Institution: "
          , HH.span [ classes' "is-family-monospace" ] [ HH.text missingInstitution.institutionName ]
          ]
      , HH.ul []
          ( missingInstitution.missingAccountIds
              <#> \accountId ->
                HH.li [ classes' "is-family-monospace" ] [ HH.text accountId ]
          )
      ]

renderInstitution :: forall w. State -> API.InstitutionSyncStatus -> HH.HTML w Action
renderInstitution state institution =
  HH.div [ classes' "box" ]
    -- NOTE: `is-justify-content-space-between`: put the "Renew" button on the right, separated from the institution name and requisition status tag.
    [ HH.div [ classes' "is-flex is-justify-content-space-between mb-3" ]
        [ HH.div
            -- NOTE: `is-flex` on this div allows the institution name and requisition status tag to be on the same line,
            -- and for the institution name to take up all available space while the tag takes up only as much space as it needs.
            -- NOTE: `min-width: 0` is necessary for the institution name to
            -- properly truncate with an ellipsis when it's too long for the available space.
            [ classes' "is-flex"
            , HP.style "min-width: 0; flex: 1; margin-right: 1rem"
            ]
            [ HH.span
                [ classes' "has-text-weight-semibold is-size-6 is-family-monospace mr-2"
                , HP.style "overflow: hidden; text-overflow: ellipsis; white-space: nowrap; min-width: 0"
                , HP.title institution.institutionId
                ]
                [ HH.text institution.institutionId ]
            , HH.span
                [ classes' $ "tag " <> requisitionStatusTagClass institution.requisitionStatus
                , HP.style "flex-shrink: 0"
                ]
                [ HH.text $ fromMaybe "UNKNOWN" institution.requisitionStatus ]
            ]
        , if state.isAdmin then
            HH.button
              [ classes' "button is-small"
              , HP.style "flex-shrink: 0"
              , HP.disabled (state.loading || state.renewing || state.syncing)
              , HE.onClick \_ -> RenewRequisition institution.institutionId
              ]
              [ HH.text "Renew" ]
          else
            HH.text ""
        ]
    , HH.div [] $ Arr.intersperse (HH.hr [ classes' "my-2" ])
        (institution.accountStatuses <#> renderAccount state)
    ]

renderGmailAccounts :: forall w. State -> HH.HTML w Action
renderGmailAccounts state =
  if not state.gmail.enabled then
    HH.text ""
  else
    HH.div [ classes' "mt-6" ]
      [ HH.h5 [ classes' "title is-5 has-text-centered" ] [ HH.text "Email accounts" ]
      , if Arr.null state.gmail.accounts then
          HH.p [ classes' "has-text-grey" ] [ HH.text "No Gmail account is connected." ]
        else
          HH.div [ classes' "box" ]
            $ Arr.intersperse (HH.hr [ classes' "my-2" ]) (state.gmail.accounts <#> renderGmailAccount state)
      , if state.isAdmin then
          HH.div [ classes' "mt-4" ]
            [ HH.button
                [ classes' "button"
                , HP.disabled (state.updatingGmail || state.renewing || state.syncing)
                , HE.onClick \_ -> ConnectGmail Nothing
                ]
                [ HH.text "Connect a Gmail account" ]
            ]
        else
          HH.text ""
      ]

renderGmailAccount :: forall w. State -> API.GmailAccount -> HH.HTML w Action
renderGmailAccount state account =
  -- NOTE: without `is-mobile`, the buttons go below the address on small screens.
  HH.div [ classes' "columns is-vcentered" ]
    [ HH.div [ classes' "column" ]
        [ HH.p [ HP.style "overflow-wrap: anywhere" ] [ HH.text account.email ]
        , HH.p [ classes' "is-size-7 has-text-grey" ]
            [ HH.text $ "Connected on " <> display account.connectedAt ]
        ]
    , if state.isAdmin then
        HH.div [ classes' "column is-narrow" ]
          [ HH.div [ classes' "buttons are-small" ]
              [ HH.button
                  [ classes' "button"
                  , HP.disabled (state.updatingGmail || state.renewing || state.syncing)
                  , HE.onClick \_ -> ConnectGmail (Just account.email)
                  ]
                  [ HH.text "Reconnect" ]
              , HH.button
                  [ classes' "button is-danger is-outlined"
                  , HP.disabled (state.updatingGmail || state.renewing || state.syncing)
                  , HE.onClick \_ -> DisconnectGmail account.email
                  ]
                  [ HH.text "Disconnect" ]
              ]
          ]
      else
        HH.text ""
    ]

requisitionStatusTagClass :: Maybe String -> String
requisitionStatusTagClass = case _ of
  Just "LINKED" -> "is-success"
  Just "EXPIRED" -> "is-danger"
  Just "REJECTED" -> "is-danger"
  Just _ -> "is-warning"
  Nothing -> "is-light"

renderAccount :: forall w. State -> API.AccountSyncStatus -> HH.HTML w Action
renderAccount state account =
  HH.div []
    [ HH.div [ classes' "is-flex is-justify-content-space-between is-align-items-center" ]
        [ HH.span []
            [ HH.text account.accountName
            , HH.span [ classes' "is-family-monospace is-size-7 has-text-grey ml-2" ]
                [ HH.text $ "(" <> account.accountId <> ")" ]
            ]
        , renderSyncStatus state account
        ]
    , case account.lastSyncError of
        Just err | Set.member account.accountId state.expandedErrors ->
          HH.p [ classes' "is-size-7 has-text-danger mt-1" ]
            [ HH.pre [] [ HH.text err ] ]
        _ -> HH.text ""
    ]

renderSyncStatus :: forall w. State -> API.AccountSyncStatus -> HH.HTML w Action
renderSyncStatus state account =
  case account.lastSyncStatus of
    Nothing ->
      HH.span [ classes' "has-text-grey is-size-7" ] [ HH.text "Never synced" ]
    Just API.SyncSuccess ->
      HH.span [ classes' "tag is-success is-light" ] [ HH.text "Success" ]
    Just API.SyncError ->
      HH.span
        [ classes' "tag is-danger is-light is-clickable"
        , HE.onClick \_ -> ToggleError account.accountId
        ]
        [ HH.text $
            if Set.member account.accountId state.expandedErrors then "Error ▲"
            else "Error ▼"
        ]

handleAction :: forall m. MonadAff m => Action -> H.HalogenM State Action () Output m Unit
handleAction = case _ of
  Initialize -> do
    H.modify_ _ { loading = true }
    -- NOTE: load these first. This is fast, and it works also when Nordigen is not available.
    gmail <- H.liftAff API.getGmailAccounts
    H.modify_ _ { gmail = gmail }
    syncStatus <- H.liftAff API.getSyncAccountStatus
    H.modify_ _ { institutions = syncStatus.institutions, missingAccounts = syncStatus.missingAccounts, loading = false }

  RenewRequisition institutionId -> do
    H.modify_ _ { renewing = true }
    redirectUrl <- H.liftEffect accountsPageUrl
    response <- H.liftAff $ API.renewRequisition institutionId { redirect: redirectUrl }
    H.liftEffect $ HtmlUtils.redirectTo response.link

  ConnectGmail email -> do
    H.modify_ _ { updatingGmail = true }
    redirectUrl <- H.liftEffect accountsPageUrl
    response <- H.liftAff $ API.connectGmail { redirect: redirectUrl, email }
    H.liftEffect $ HtmlUtils.redirectTo response.link

  DisconnectGmail email -> do
    H.modify_ _ { updatingGmail = true }
    H.liftAff $ API.disconnectGmail email
    gmail <- H.liftAff API.getGmailAccounts
    H.modify_ _ { gmail = gmail, updatingGmail = false }

  SyncNow -> do
    H.modify_ _ { syncing = true }
    H.liftAff API.triggerSync
    syncStatus <- H.liftAff API.getSyncAccountStatus
    H.modify_ _ { institutions = syncStatus.institutions, missingAccounts = syncStatus.missingAccounts, syncing = false }
    H.raise $ SyncCompleted syncStatus

  ToggleError accountId ->
    H.modify_ \s -> s
      { expandedErrors =
          if Set.member accountId s.expandedErrors then Set.delete accountId s.expandedErrors
          else Set.insert accountId s.expandedErrors
      }

-- | The full URL of this page, for the external pages that must send the user back here.
accountsPageUrl :: Effect String
accountsPageUrl = do
  baseUrl <- HtmlUtils.frontendBaseUrl
  pure $ baseUrl <> "#" <> RouteDuplex.print Routes.routeCodec (Routes.Accounts Routes.defaultModalFlag)
