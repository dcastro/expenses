module Config where

import Control.Lens (classIdFields, makeLensesWith)
import CustomPrelude
import Data.Aeson (FromJSON (..), withObject, (.:))
import Data.Aeson.TH (defaultOptions, deriveFromJSON)
import Data.Aeson.Types (Parser)
import Data.HashMap.Strict qualified as HM
import Data.Set qualified as Set
import Data.Yaml qualified as Y
import Expenses.NonEmptyText qualified as NET
import Text.Regex.TDFA ((=~))
import Types

cronUser :: Admin
cronUser = Admin $ Username $ NET.unsafeFromText "cron"

data BudgetTagGroup = BudgetTagGroup
  { name :: TagGroupName
  , tags :: [TagName]
  , limitCents :: FECents
  }
  deriving stock (Eq, Show)

instance FromJSON BudgetTagGroup where
  parseJSON = withObject "BudgetTagGroup" \o -> do
    name <- o .: "name"
    tags <- o .: "tags"
    limitEur <- o .: "limit" :: Parser Double
    let limitCents = FECents $ round (limitEur * 100)
    pure BudgetTagGroup{name, tags, limitCents}

data PushNotificationsConfig = PushNotificationsConfig
  { cronSchedule :: Text
  , openUrl :: Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON)

data BudgetConfig = BudgetConfig
  { tagGroups :: [BudgetTagGroup]
  , includeAllTxsFromAccounts :: Set Text
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON)

-- | Description suggestions from the user's e-mails. See `docs/plans/email-description-suggestions.md`.
data SuggestionsConfig = SuggestionsConfig
  { gmailAccounts :: [Text]
  -- ^ The server reads e-mails only from these accounts.
  , gmailQuery :: Text
  -- ^ A Gmail search query, to select the e-mails that can be about a purchase.
  , lookbackDays :: Int
  -- ^ The server reads only the e-mails from the last `lookbackDays` days.
  , maxEmailsPerAccount :: Int
  -- ^ The maximum number of e-mails that the server reads from each Gmail account, each time. It reads the newest ones.
  , claudeModel :: Text
  -- ^ The value of `claude --model`.
  , gmailOAuthCallbackUrl :: Text
  -- ^ Google sends the OAuth response to this URL. It must be registered in Google Cloud.
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON)

data AppConfig = AppConfig
  { institutions :: [InstitutionInfo]
  , admins :: [Text]
  , allTagGroups :: HashMap TagGroupName [TagName]
  , -- These tags will show up in the tag selection dropdown in the UI, even if there aren't any transactions with those tags in the db (yet).
    -- The user can use this field to add new tags to the application.
    ungroupedTags :: [TagName]
  , cronSchedule :: Text
  , tagPatterns :: [TagPatternEntry]
  , notExpenses :: [TagName]
  , budget :: BudgetConfig
  , pushNotifications :: PushNotificationsConfig
  , suggestions :: Maybe SuggestionsConfig
  -- ^ If it's not in the config file, the suggestions are off.
  }
  deriving stock (Eq, Show)

data TagPatternEntry = TagPatternEntry
  { tag :: TagName
  , -- For this tag to be assigned to a transaction,
    --  all the substrings in at least one of the entries in `contains` must be present in the transaction description.
    contains :: [Substrings]
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (FromJSON)

-- The tx description must contain all these substrings for the tag to be assigned.
type Substrings = [Substring]

type Substring = Text

$( mconcat
     [ deriveFromJSON defaultOptions ''AppConfig
     , makeLensesWith classIdFields ''AppConfig
     ]
 )
loadAppConfig :: (MonadIO m) => FilePath -> m AppConfig
loadAppConfig path = do
  Y.decodeFileThrow path

allAccountInfos :: AppConfig -> [InstitutionAccountInfo]
allAccountInfos AppConfig{institutions} =
  institutions >>= (.accounts)

allGroupedTags :: AppConfig -> Set.Set TagName
allGroupedTags AppConfig{allTagGroups} =
  Set.fromList $ concat $ HM.elems allTagGroups

allKnownTags :: AppConfig -> Set.Set TagName
allKnownTags config =
  allGroupedTags config `Set.union` Set.fromList config.ungroupedTags

tryMkAdmin :: AppConfig -> Username -> Maybe Admin
tryMkAdmin config user =
  if config.admins & any \regex -> user.unUsername.getNonEmptyText =~ regex
    then Just $ Admin user
    else Nothing
