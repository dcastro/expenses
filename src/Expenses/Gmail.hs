-- | Fetches e-mails with the `Gmail` effect, and converts them to plain text.
module Expenses.Gmail (
  fetchEmails,
  RetryPolicy (..),
  defaultRetryPolicy,
  toEmail,
  htmlToText,
  normalizeText,
  maxBodyChars,
) where

import CustomPrelude
import Data.ByteString.Base64.URL qualified as Base64
import Data.Char qualified as Char
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Effectful
import Effectful.Concurrent (Concurrent, threadDelay)
import Effectful.Exception qualified as Eff
import Effectful.Log (Log)
import Expenses.Effects.Gmail (AccessToken, Gmail, GmailError (..), RefreshToken)
import Expenses.Effects.Gmail qualified as Gmail
import Expenses.Email (Email (..))
import Gmail (GmailMessage (..), MessageHeader (..), MessageId (..), MessageList (..), MessagePart (..), MessageRef (..))
import Log (logAttention_, logInfo_)
import Text.HTML.TagSoup (Tag (..), parseTags)

-- | E-mails' bodies are cut to this length, so that a long e-mail doesn't take up the whole prompt.
maxBodyChars :: Int
maxBodyChars = 10_000

-- | What to do when we exceed Gmail's rate limit.
data RetryPolicy = RetryPolicy
  { maxRetries :: Int
  -- ^ The maximum number of retries for each request.
  , delaySeconds :: Int
  -- ^ How long to wait before each retry.
  }

{- | Gmail's limit is 6000 "quota units" per user per minute, and reading an e-mail costs 60 units,
i.e. we can read about 100 e-mails per minute. So we wait for one minute.

https://developers.google.com/workspace/gmail/api/guides/quotas
-}
defaultRetryPolicy :: RetryPolicy
defaultRetryPolicy = RetryPolicy{maxRetries = 3, delaySeconds = 60}

{- | Fetches the e-mails that match a Gmail search query, newest first.

Fetches at most `maxMessages` e-mails, and logs a warning when there are more.
If it can't read one of the e-mails, it stops, logs a warning, and returns the e-mails that it already read.
-}
fetchEmails ::
  forall es.
  (Gmail :> es, Concurrent :> es, Log :> es) =>
  RetryPolicy ->
  -- | The Gmail address.
  Text ->
  RefreshToken ->
  -- | The Gmail search query, e.g. "newer_than:14d".
  Text ->
  -- | The maximum number of e-mails.
  Int ->
  Eff es [Email]
fetchEmails RetryPolicy{maxRetries, delaySeconds} account refreshToken query maxMessages = do
  token <- Gmail.getAccessToken refreshToken
  (messageIds, hasMore) <- listIds token Nothing []
  when hasMore do
    logAttention_ [i|[Gmail] More than #{maxMessages} e-mails in #{account} match '#{query}'. Only the newest #{maxMessages} are used.|]
  readEmails token (length messageIds) messageIds []
 where
  -- `acc` has the e-mails that we already read, in reverse order.
  readEmails :: AccessToken -> Int -> [MessageId] -> [Email] -> Eff es [Email]
  readEmails token total messageIds acc =
    case messageIds of
      [] -> pure $ reverse acc
      messageId : rest ->
        Eff.trySync (withRetries $ Gmail.getMessage token messageId) >>= \case
          Right message -> readEmails token total rest (toEmail account message : acc)
          Left err -> do
            logAttention_ [i|[Gmail] Read only #{length acc} of the #{total} e-mails of #{account}: #{displayException err}|]
            pure $ reverse acc

  -- Runs a request again, after a delay, when it exceeds the rate limit.
  withRetries :: forall a. Eff es a -> Eff es a
  withRetries request = go maxRetries
   where
    go :: Int -> Eff es a
    go retriesLeft =
      Eff.try request >>= \case
        Right a -> pure a
        Left (GmailRateLimitError _) | retriesLeft > 0 -> do
          logInfo_ [i|[Gmail] Exceeded the rate limit for #{account}. Trying again in #{delaySeconds} seconds.|]
          threadDelay $ delaySeconds * 1_000_000
          go (retriesLeft - 1)
        Left err -> throwM err

  -- Follows the pages until there are no more, or until we have `maxMessages` ids.
  -- Returns the ids, and whether there are more.
  listIds :: AccessToken -> Maybe Text -> [MessageId] -> Eff es ([MessageId], Bool)
  listIds token pageToken acc = do
    page <- withRetries $ Gmail.listMessages token query pageToken
    let ids = acc <> maybe [] (map (.id)) page.messages
    if
      | length ids > maxMessages -> pure (take maxMessages ids, True)
      | length ids == maxMessages -> pure (ids, isJust page.nextPageToken)
      | otherwise -> case page.nextPageToken of
          Nothing -> pure (ids, False)
          Just next -> listIds token (Just next) ids

{- | Converts a message to an `Email`.

The body is the first "text/plain" part. If there is none, it is the first "text/html" part,
converted to text. Attachments are ignored.
-}
toEmail :: Text -> GmailMessage -> Email
toEmail account GmailMessage{id = messageId, payload} =
  Email
    { account
    , messageId = messageId.getMessageId
    , from = header "From"
    , subject = header "Subject"
    , date = header "Date"
    , body = T.take maxBodyChars $ normalizeText bodyText
    }
 where
  header :: Text -> Text
  header name = fromMaybe "" $ findHeader name payload

  bodyText :: Text
  bodyText =
    case findPart "text/plain" payload of
      Just part -> decodePart part
      Nothing -> maybe "" (htmlToText . decodePart) (findPart "text/html" payload)

findHeader :: Text -> MessagePart -> Maybe Text
findHeader name part =
  part.headers
    & find (\h -> T.toCaseFold h.name == T.toCaseFold name)
    <&> (.value)

-- | Finds the first part with the given MIME type, depth-first. Ignores attachments.
findPart :: Text -> MessagePart -> Maybe MessagePart
findPart mimeType part
  | not (T.null part.filename) = Nothing
  | T.toCaseFold part.mimeType == mimeType && isJust part.bodyData = Just part
  | otherwise = asum (map (findPart mimeType) part.parts)

-- | Decodes a part's base64url data, using the charset in its "Content-Type" header.
decodePart :: MessagePart -> Text
decodePart part =
  case T.toCaseFold <$> charset of
    Just cs | cs `elem` ["iso-8859-1", "latin1", "windows-1252", "us-ascii"] -> TE.decodeLatin1 bytes
    _ -> TE.decodeUtf8With lenientDecode bytes
 where
  bytes = Base64.decodeBase64Lenient $ encodeUtf8 $ fromMaybe "" part.bodyData

  -- E.g. `text/plain; charset="ISO-8859-1"`
  charset :: Maybe Text
  charset = do
    contentType <- findHeader "Content-Type" part
    param <- contentType & T.splitOn ";" & map T.strip & find (T.isPrefixOf "charset=" . T.toCaseFold)
    pure $ T.dropAround (== '"') $ T.drop (T.length "charset=") param

{- | Converts HTML to text: keeps the text, ends a line at each block element,
and drops `<head>`, `<script>` and `<style>`. `tagsoup` decodes the HTML entities.
-}
htmlToText :: Text -> Text
htmlToText = T.concat . go . parseTags
 where
  go :: [Tag Text] -> [Text]
  go = \case
    [] -> []
    TagOpen name _ : rest
      | lower name `elem` ["head", "script", "style", "title"] ->
          go $ drop 1 $ dropWhile (not . isClose name) rest
    TagOpen name _ : rest | isBlock name -> "\n" : go rest
    TagClose name : rest | isBlock name -> "\n" : go rest
    TagOpen name _ : rest | isCell name -> " " : go rest
    TagText text : rest -> text : go rest
    _ : rest -> go rest

  isClose :: Text -> Tag Text -> Bool
  isClose name = \case
    TagClose closeName -> lower closeName == lower name
    _ -> False

  isBlock name = lower name `elem` ["br", "p", "div", "tr", "li", "table", "ul", "ol", "h1", "h2", "h3", "h4", "h5", "h6"]
  isCell name = lower name `elem` ["td", "th"]
  lower = T.toLower

{- | Makes the text shorter, without changing its meaning:
  * replaces non-breaking spaces with spaces, and removes invisible characters
    (e.g. the zero-width characters that some e-mails use to hide their preview text),
  * removes the URLs,
  * collapses whitespace in each line,
  * collapses consecutive empty lines, and removes empty lines at the start and end.
-}
normalizeText :: Text -> Text
normalizeText text =
  text
    & T.map (\c -> if c == '\xA0' then ' ' else c)
    & T.filter (not . isInvisible)
    & removeUrls
    & T.lines
    & map (T.unwords . T.words)
    & collapseEmptyLines
    & T.intercalate "\n"
 where
  isInvisible c = c `elem` ['\x200B', '\x200C', '\x200D', '\xFEFF', '\x034F', '\x00AD'] || Char.generalCategory c == Char.Control && c /= '\n'

  collapseEmptyLines :: [Text] -> [Text]
  collapseEmptyLines =
    dropWhileEnd T.null . dropWhile T.null . dedup
   where
    dedup = \case
      "" : "" : rest -> dedup ("" : rest)
      line : rest -> line : dedup rest
      [] -> []

  dropWhileEnd p = reverse . dropWhile p . reverse

{- | Removes the URLs, and the brackets or quotes around them.

Many e-mails have long tracking URLs. They can be almost half of the text, and they don't help Claude.
-}
removeUrls :: Text -> Text
removeUrls = T.concat . go
 where
  go :: Text -> [Text]
  go text
    | T.null match = [before]
    | any (`T.isPrefixOf` match) ["http://", "https://"] =
        let (before', after') = dropBrackets before (T.dropWhile isUrlChar match)
         in before' : " " : go after'
    | otherwise = before : T.take 4 match : go (T.drop 4 match)
   where
    (before, match) = T.breakOn "http" text

  isUrlChar :: Char -> Bool
  isUrlChar c = not (Char.isSpace c) && c `notElem` ['<', '>', '[', ']', ')', '"']

  dropBrackets :: Text -> Text -> (Text, Text)
  dropBrackets before after = fromMaybe (before, after) do
    (before', open) <- T.unsnoc before
    (close, after') <- T.uncons after
    guard $ (open, close) `elem` [('<', '>'), ('(', ')'), ('[', ']'), ('"', '"')]
    pure (before', after')
