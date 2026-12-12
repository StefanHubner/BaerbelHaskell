{-# LANGUAGE TupleSections #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Core.Gmail where

import qualified Data.Bifunctor as Bifunctor
import Baerbel.Core.Error (failure, Failure(..), orFailure, Result)
import Baerbel.Core.GoogleValidation
    ( address, identifier, textValue )
import Baerbel.Core.HTTP ( Request(..) )
import Baerbel.Core.JSON
    ( argumentOptions, camelOptions, jsonOptions, decodeValue )
import Baerbel.Core.MailContent ( htmlText )
import Baerbel.Core.Provider
    ( get, post, textParam, firstOr, combine )
import Baerbel.Core.ProviderConfig ( GmailRules(..) )
import Data.Aeson hiding (Result)
import Data.Char ( isSpace )
import Data.List ( nub, sortOn )
import Data.Maybe ( fromMaybe, isJust )
import Data.Ord ( Down(..) )
import Data.Text ( Text )
import GHC.Generics ( Generic )
import Text.Read ( readMaybe )
import qualified Data.ByteString as Bytes
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.ByteString.Base64.URL as URL64

data Header = Header {headerName :: Text, headerValue :: Text} deriving (Generic)
instance FromJSON Header where parseJSON = genericParseJSON (camelOptions 6)
data Content = Content
  { contentData :: Maybe Text, contentSize :: Maybe Int
  , contentAttachmentId :: Maybe Text } deriving (Generic)
instance FromJSON Content where parseJSON = genericParseJSON (camelOptions 7)
data Part = Part
  { partMimeType :: Maybe Text, partFilename :: Maybe Text, partBody :: Maybe Content
  , partHeaders :: Maybe [Header], partParts :: Maybe [Part] } deriving (Generic)
instance FromJSON Part where parseJSON = genericParseJSON (camelOptions 4)
data Message = Message
  { messageId :: Text, messageThreadId :: Text, messageSnippet :: Maybe Text
  , messageLabelIds :: Maybe [Text], messagePayload :: Maybe Part
  , messageInternalDate :: Maybe Text } deriving (Generic)
instance FromJSON Message where parseJSON = genericParseJSON (camelOptions 7)
newtype MessageId = MessageId {midId :: Text} deriving (Generic)
instance FromJSON MessageId where parseJSON = genericParseJSON (camelOptions 3)
data Page = Page {pageMessages :: Maybe [Value], pageNextPageToken :: Maybe Text} deriving (Generic)
instance FromJSON Page where
  parseJSON = withObject "message page" (\value -> Page <$> value .:! "messages" <*> value .:? "nextPageToken")
newtype Thread = Thread {threadMessages :: Maybe [Message]} deriving (Generic)
instance FromJSON Thread where
  parseJSON = withObject "thread" (\value -> Thread <$> value .:! "messages")
newtype Account = Account {accountEmailAddress :: Text} deriving (Generic)
instance FromJSON Account where parseJSON = genericParseJSON (camelOptions 7)
instance ToJSON Account where toJSON = genericToJSON (camelOptions 7)
data Receipt = Receipt {receiptId :: Text, receiptThreadId :: Text} deriving (Generic)
instance FromJSON Receipt where parseJSON = genericParseJSON (camelOptions 7)

data SearchArgs = SearchArgs {searchQuery :: Text, searchLimit :: Int, searchPageToken :: Maybe Text} deriving (Generic)
instance FromJSON SearchArgs where parseJSON = genericParseJSON (argumentOptions 6)
newtype ReadArgs = ReadArgs {readMessageId :: Text} deriving (Generic)
instance FromJSON ReadArgs where parseJSON = genericParseJSON (argumentOptions 4)
newtype ThreadArgs = ThreadArgs {argThreadId :: Text} deriving (Generic)
instance FromJSON ThreadArgs where parseJSON = genericParseJSON (argumentOptions 3)
data SendArgs = SendArgs {sendTo :: [Text], sendSubject :: Text, sendBody :: Text} deriving (Generic)
instance FromJSON SendArgs where parseJSON = genericParseJSON (argumentOptions 4)
instance ToJSON SendArgs where toJSON = genericToJSON (jsonOptions 4)
data ReplyArgs = ReplyArgs {replyMessageId :: Text, replyBody :: Text} deriving (Generic)
instance FromJSON ReplyArgs where parseJSON = genericParseJSON (argumentOptions 5)
instance ToJSON ReplyArgs where toJSON = genericToJSON (jsonOptions 5)

data Summary = Summary
  { summaryMessageId :: Text, summaryThreadId :: Text, summaryFrom :: Text
  , summaryTo :: Text, summarySubject :: Text, summaryDate :: Text
  , summarySnippet :: Text, summaryUnread :: Bool, summaryReplyTo :: Maybe Text
  , summaryReplyToError :: Maybe Text } deriving (Eq, Show, Generic)
instance ToJSON Summary where toJSON = genericToJSON (jsonOptions 7)
data Attachment = Attachment {attachmentFilename :: Text, attachmentMimeType :: Text, attachmentSize :: Int} deriving (Eq, Show, Generic)
instance ToJSON Attachment where toJSON = genericToJSON (jsonOptions 10)
data MessageBody = MessageBody {bodyBody :: Text, bodyTruncated :: Bool, bodyAttachments :: [Attachment]} deriving (Generic)
instance ToJSON MessageBody where toJSON = genericToJSON (jsonOptions 4)
data ContentMark = ContentMark {markStatus :: Text, markUntrustedEmailContent :: Bool} deriving (Generic)
instance ToJSON ContentMark where toJSON = genericToJSON (jsonOptions 4)
data SearchResult = SearchResult
  { resultStatus :: Text, resultMessages :: [Summary], resultResultCount :: Int
  , resultHasMore :: Bool, resultNextPageToken :: Maybe Text, resultSummaryScope :: Text
  , resultUntrustedEmailContent :: Bool } deriving (Generic)
instance ToJSON SearchResult where toJSON = genericToJSON (jsonOptions 6)
data ThreadResult = ThreadResult
  { threadResultStatus :: Text, threadResultThreadId :: Text, threadResultMessages :: [Value]
  , threadResultHasMore :: Bool, threadResultTruncated :: Bool, threadResultSummaryScope :: Text
  , threadResultUntrustedEmailContent :: Bool } deriving (Generic)
instance ToJSON ThreadResult where toJSON = genericToJSON (jsonOptions 12)
data ProfileResult = ProfileResult {profileStatus :: Text, profileEmailAddress :: Text, profileSource :: Text} deriving (Generic)
instance ToJSON ProfileResult where toJSON = genericToJSON (jsonOptions 7)
data SendResource = SendResource {resourceRaw :: Text, resourceThreadId :: Maybe Text} deriving (Generic)
instance ToJSON SendResource where toJSON = genericToJSON ((camelOptions 8) {omitNothingFields = True})
data SendResult = SendResult
  { sentStatus :: Text, sentSent :: Bool, sentMessageId :: Text, sentThreadId :: Text
  , sentTo :: [Text], sentRetrySafe :: Bool } deriving (Generic)
instance ToJSON SendResult where toJSON = genericToJSON (jsonOptions 4)


data ReplyHeaders = ReplyHeaders (Result Text) (Result Text)
data SummaryHeaders = SummaryHeaders (Result Text) (Result Text) (Result Text) (Result Text) ReplyHeaders

rawHeader :: GmailRules -> Bool -> Text -> Part -> Result Text
rawHeader rules unique name part
  | unique && length values > 1 = Left (failure "ambiguous_message_header")
  | Text.length value > gmailHeaderChars rules || Text.any invalid value = Left (failure "invalid_message_header")
  | otherwise = Right value
  where
    headers = fromMaybe [] (partHeaders part)
    values = [headerValue item | item <- headers, Text.toCaseFold (headerName item) == Text.toCaseFold name]
    value = unfoldHeader (firstOr "" values)
    invalid char = char < ' ' && char /= '\t'

unfoldHeader :: Text -> Text
unfoldHeader value = case Text.splitOn "\n" value of
  [] -> ""
  first : rest -> foldl' append first rest
  where
    append prior next
      | " " `Text.isPrefixOf` next || "\t" `Text.isPrefixOf` next = Text.dropWhileEnd (== '\r') prior <> " " <> Text.dropWhile horizontal next
      | otherwise = prior <> "\n" <> next
    horizontal char = char == ' ' || char == '\t'

emptyPart :: Part
emptyPart = Part Nothing Nothing Nothing Nothing Nothing

replyAddress :: ReplyHeaders -> Result Text
replyAddress (ReplyHeaders reply sender) = reply >>= choose >>= validateReplyAddress
  where
    choose supplied | Text.null supplied = sender
                    | otherwise = Right supplied

validateReplyAddress :: Text -> Result Text
validateReplyAddress sender
  | Text.any (\char -> char < ' ' && char /= '\t') sender = Left (failure "invalid_reply_address_header")
  | Text.null (Text.strip sender) || recipientCount sender /= 1 = Left (failure "reply_requires_one_recipient")
  | otherwise = address (extractAddress sender)

recipientCount :: Text -> Int
recipientCount value = third (Text.foldl' count (False, False, 1) value)
  where
    count (quoted, escaped, total) char
      | escaped = (quoted, False, total)
      | char == '\\' && quoted = (quoted, True, total)
      | char == '"' = (not quoted, False, total)
      | char == ',' && not quoted = (quoted, False, total + 1)
      | otherwise = (quoted, False, total)
    third (_, _, total) = total

extractAddress :: Text -> Text
extractAddress source = Text.strip selected
  where
    angle = Text.drop 1 (snd (Text.breakOn "<" source))
    selected | Text.null angle = source
             | otherwise = fst (Text.breakOn ">" angle)

summary :: GmailRules -> Message -> SummaryHeaders -> Result Summary
summary rules message (SummaryHeaders sender recipient subject date replyHeaders) =
  build <$> identifier (messageId message) <*> identifier (messageThreadId message)
        <*> clipped gmailSenderChars sender <*> clipped gmailRecipientChars recipient
        <*> clipped gmailSubjectChars subject <*> clipped gmailDateChars date
  where
    clipped limit = fmap (Text.take (limit rules))
    build ident thread fromValue toValue title stamp =
      Summary ident thread fromValue toValue title stamp snippet unread reply problem
    outcome = replyAddress replyHeaders
    reply = either (const Nothing) Just outcome
    problem = either (Just . failureCode) (const Nothing) outcome
    snippet = Text.take (gmailSnippetChars rules) (fromMaybe "" (messageSnippet message))
    unread = "UNREAD" `elem` fromMaybe [] (messageLabelIds message)

data BodyState = BodyState
  { bodyPlain :: [Text], bodyHtml :: [Text], bodyFiles :: [Attachment]
  , bodyRemainingPlain :: Int, bodyRemainingHtml :: Int, bodyVisited :: Int, bodyCut :: Bool }
data BodyContent = EmptyContent Bool | EncodedContent Text Bytes.ByteString Bool

renderBody :: GmailRules -> BodyState -> MessageBody
renderBody rules state = MessageBody (Text.take (gmailBodyChars rules) text) truncated (reverse (bodyFiles state))
  where
    plain = Text.intercalate "\n" (reverse (bodyPlain state))
    html = htmlText (Text.intercalate "\n" (reverse (bodyHtml state)))
    chosen | Text.null (Text.strip plain) = html
           | otherwise = plain
    text = Text.strip (Text.replace "\NUL" "" chosen)
    truncated = bodyCut state || Text.length text > gmailBodyChars rules

-- The walker interprets codec effects; selection, budgets and rendering are pure.
attached :: Part -> Text -> Bool
attached part disposition = not (Text.null (fromMaybe "" (partFilename part)))
  || "attachment" `Text.isPrefixOf` Text.toLower disposition

remainingBytes :: Part -> BodyState -> Int
remainingBytes part state = case partMimeType part of
  Just "text/plain" -> bodyRemainingPlain state
  _ -> bodyRemainingHtml state

consumePart :: GmailRules -> BodyState -> Int -> Part -> [(Int, Part)] -> (Text, Int, Bool) -> (BodyState, [(Int, Part)])
consumePart rules state depth part rest (text, used, cut) = (updated, pending)
  where
    remaining = remainingBytes part state
    next = state {bodyCut = bodyCut state || cut || length children > gmailMaximumParts rules}
    updated = case partMimeType part of
      Just "text/plain" | present -> next {bodyPlain = text : bodyPlain state, bodyRemainingPlain = remaining - used}
      Just "text/html" | present -> next {bodyHtml = text : bodyHtml state, bodyRemainingHtml = remaining - used}
      _ -> next
    present = maybe False (maybe False (not . Text.null) . contentData) (partBody part)
    children = fromMaybe [] (partParts part)
    childDepth = depth + 1
    pending = map (childDepth,) (take (gmailMaximumParts rules) children) <> rest

attachment :: GmailRules -> Part -> Attachment
attachment rules part = Attachment name mime size
  where
    name = Text.take (gmailAttachmentNameChars rules) (fromMaybe "" (partFilename part))
    mime = Text.take (gmailMimeChars rules) (fromMaybe "" (partMimeType part))
    size = maybe 0 (fromMaybe 0 . contentSize) (partBody part)

partContent :: Int -> Part -> Result Text -> Result BodyContent
partContent remaining part decodedHeader
  | mime `notElem` ["text/plain", "text/html"] = Right (EmptyContent False)
  | Text.null encoded = Right (EmptyContent external)
  | otherwise = build <$> decodedHeader <*> body
  where
    body = Bifunctor.first (const (failure "invalid_message_body")) (URL64.decode padded)
    build contentType raw = EncodedContent charset decoded (Text.length encoded > cap)
      where
        decoded = Bytes.take remaining raw
        parameters = map (Text.strip . Text.toLower) (Text.splitOn ";" contentType)
        charset = firstOr "utf-8" [Text.dropAround (== '"') (Text.drop 8 item) | item <- parameters, "charset=" `Text.isPrefixOf` item]
    mime = fromMaybe "" (partMimeType part)
    encoded = maybe "" (fromMaybe "" . contentData) (partBody part)
    external = maybe False (maybe False (not . Text.null) . contentAttachmentId) (partBody part)
    cap = ((remaining + 2) `div` 3) * 4
    bytes = Text.encodeUtf8 (Text.take cap encoded)
    padding = (4 - Bytes.length bytes `mod` 4) `mod` 4
    padded = bytes <> Bytes.replicate padding 61

messageContent :: Summary -> MessageBody -> (Value, Bool)
messageContent headers body = (combine [toJSON headers, toJSON body], bodyTruncated body)

account :: Value -> Result Text
account response = decodeValue "gmail_invalid_response" response >>= address . accountEmailAddress

accountRequest :: GmailRules -> Request
accountRequest rules = get (gmailHttp rules) url []
  where url = gmailBase rules <> "/profile"

readMessage :: GmailRules -> Text -> Text -> Request
readMessage rules ident format = get (gmailHttp rules) url params
  where
    url = gmailBase rules <> "/messages/" <> ident
    params = [textParam "format" format] <> [textParam "metadataHeaders" name | format == "metadata", name <- gmailMetadataHeaders rules]

searchRequest :: GmailRules -> SearchArgs -> Request
searchRequest rules args = get (gmailHttp rules) url params
  where
    url = gmailBase rules <> "/messages"
    count = Text.pack (show (searchLimit args))
    params = [textParam "q" (searchQuery args), textParam "maxResults" count]
      <> maybe [] (pure . textParam "pageToken") (searchPageToken args)

searchPage :: SearchArgs -> Page -> Result (Page, [MessageId])
searchPage args page = (page,) <$> traverse validateId ids
  where
    ids = take (searchLimit args) (fromMaybe [] (pageMessages page))
    validateId :: Value -> Result MessageId
    validateId value = decodeValue "invalid_message_id" value >>= fmap MessageId . identifier . midId

searchResult :: GmailRules -> Page -> [Summary] -> Result Value
searchResult rules page items = render <$> traverse validate (pageNextPageToken page)
  where
    validate = textValue (gmailPageTokenChars rules) True
    render token = toJSON (SearchResult "ok" items (length items) (isJust token) token (gmailSearchScope rules) True)

internalDate :: Message -> Result Integer
internalDate message = orFailure "gmail_invalid_response" (messageInternalDate message >>= readMaybe . Text.unpack)

orderMessages :: [Message] -> Result [Message]
orderMessages messages = map snd . sortOn (Down . fst) <$> traverse dated messages
  where dated message = (, message) <$> internalDate message

threadResult :: GmailRules -> Text -> Int -> [(Value, Bool)] -> Value
threadResult rules ident total limited = toJSON output
  where
    more = length limited < total
    truncated = more || any snd limited
    output = ThreadResult "ok" ident (reverse (map fst limited)) more truncated (gmailThreadScope rules) True

threading :: GmailRules -> Message -> (Result Text, Result Text) -> Result (Text, [(Bytes.ByteString, Text)])
threading rules message (parentValue, referenceValue) = headers <$> parent <*> references <*> identifier (messageThreadId message)
  where
    parent = parentValue >>= checkParent
    references = referenceValue >>= checkReferences . Text.words
    headers parentId ids thread = (thread, [("In-Reply-To", parentId), ("References", refs)])
      where
        recent = drop (max 0 (length ids - gmailReferenceCount rules)) ids
        refs = Text.unwords (filter (/= parentId) recent <> [parentId])
    checkParent ident
      | validMessageId ident && Text.length ident <= gmailThreadHeaderChars rules = Right ident
      | otherwise = Left (failure "reply_missing_or_invalid_message_id_header")
    checkReferences values
      | all validMessageId values = Right values
      | otherwise = Left (failure "reply_invalid_references_header")

validMessageId :: Text -> Bool
validMessageId value = "<" `Text.isPrefixOf` value && ">" `Text.isSuffixOf` value && validParts
  where
    inner = Text.dropEnd 1 (Text.drop 1 value)
    validPart part = not (Text.null part) && not (Text.any (\char -> isSpace char || char `elem` ("<>@" :: String)) part)
    validParts = case Text.splitOn "@" inner of
      [local, domain] -> validPart local && validPart domain
      _ -> False

replySubject :: GmailRules -> Text -> Result Text
replySubject rules original = addPrefix <$> textValue (gmailSendSubjectChars rules) True fallback
  where
    fallback | Text.null original = gmailEmptySubject rules
             | otherwise = original
    addPrefix subject | "re:" `Text.isPrefixOf` Text.toLower subject = subject
                      | otherwise = "Re: " <> subject

validateSend :: GmailRules -> SendArgs -> Result SendArgs
validateSend rules args
  | null (sendTo args) || length (sendTo args) > gmailSendRecipients rules = Left (failure "invalid_recipients")
  | otherwise = SendArgs <$> fmap nub (traverse address (sendTo args))
      <*> textValue (gmailSendSubjectChars rules) True (sendSubject args) <*> textValue (gmailSendBodyChars rules) False (sendBody args)

validateReply :: GmailRules -> ReplyArgs -> Result ReplyArgs
validateReply rules args = ReplyArgs <$> identifier (replyMessageId args) <*> textValue (gmailSendBodyChars rules) False (replyBody args)

validateSearch :: GmailRules -> SearchArgs -> Result SearchArgs
validateSearch rules args
  | searchLimit args < 1 || searchLimit args > gmailSearchLimit rules = Left (failure "invalid_search_limit")
  | otherwise = SearchArgs <$> textValue (gmailSearchChars rules) True (searchQuery args) <*> pure (searchLimit args)
      <*> traverse (textValue (gmailPageTokenChars rules) True) (searchPageToken args)

data GmailRequest
  = GetProfile | SearchMail SearchArgs | ReadMail ReadArgs | ReadThread ThreadArgs
  | SendMail SendArgs | ReplyMail ReplyArgs

parseRequest :: GmailRules -> Text -> Value -> Result GmailRequest
parseRequest rules name arguments = case name of
  "gmail_profile" | arguments == Object mempty -> Right GetProfile
                  | otherwise -> Left (failure "invalid_tool_arguments")
  "gmail_search" -> SearchMail <$> parsed (validateSearch rules)
  "gmail_read" -> ReadMail <$> parsed validateRead
  "gmail_thread" -> ReadThread <$> parsed validateThread
  "gmail_send" -> SendMail <$> parsed (validateSend rules)
  "gmail_reply" -> ReplyMail <$> parsed (validateReply rules)
  _ -> Left (failure "unsupported_gmail_tool")
  where
    parsed :: FromJSON a => (a -> Result a) -> Result a
    parsed validate = decodeValue "invalid_tool_arguments" arguments >>= validate
    validateRead args = ReadArgs <$> identifier (readMessageId args)
    validateThread args = ThreadArgs <$> identifier (argThreadId args)


sendRequest :: GmailRules -> Maybe Text -> Bytes.ByteString -> Request
sendRequest rules thread bytes = post (gmailHttp rules) url [] resource
  where
    encoded = Text.decodeUtf8 (URL64.encode bytes)
    resource = SendResource encoded thread
    url = sendUrl rules

sendUrl :: GmailRules -> Text
sendUrl rules = gmailBase rules <> "/messages/send"

sendReceipt :: [Text] -> Value -> Result Value
sendReceipt recipients value = either unknown receipt (decodeValue "gmail_send_response_missing_receipt" value)
  where
    unknown issue = Left issue {failureUncertain = True}
    receipt response = case (identifier (receiptId response), identifier (receiptThreadId response)) of
      (Right ident, Right threadId) -> Right (toJSON (SendResult "ok" True ident threadId recipients False))
      _ -> Left (Failure "gmail_send_response_missing_receipt" True)
