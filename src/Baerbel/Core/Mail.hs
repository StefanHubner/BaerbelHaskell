module Baerbel.Core.Mail where

import Baerbel.Core.Config (fillTemplate)
import Baerbel.Core.Error (Result, failure)
import Baerbel.Core.CallTranscript (Speaker(Caller), speechFrom)
import Baerbel.Core.JSON (decodeBytes, encodeBytes, field, textField, numberField)
import Baerbel.Core.MailContent (htmlTextWith)
import Baerbel.Core.MIME (File)
import Baerbel.Core.Notes (normalize)
import Control.Monad (guard)
import Data.Aeson (FromJSON(..), Value(..), object, withObject, withText, (.:), (.:?), (.!=), (.=))
import qualified Data.ByteString.Base64 as Base64
import Data.Foldable (traverse_)
import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe)
import Data.Char (isAscii, isAlphaNum, isControl)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Time (UTCTime)
import qualified Data.Vector as V

-- Hide a received notification until the task deadline plus time to acknowledge.
queueVisibilitySeconds :: Int
queueVisibilitySeconds = 960

data Notification = Notification
  { mailId :: Text, mailBucket :: Text, mailKey :: Text, mailTime :: UTCTime
  , mailRecipients :: [Text], mailFrom :: Text, mailSubject :: Text
  , mailAuthenticatedFrom :: Maybe Text
  , mailReplyTo :: Maybe Text, mailSenderName :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON Notification where
  parseJSON = withObject "SES notification" parse
    where
      parse n = (n .: "notificationType" >>= guard . (== ("Received" :: Text))) *>
        ((,) <$> n .: "mail" <*> n .: "receipt" >>= uncurry readMail)
      readMail mail receipt = receipt .: "action" >>= fromAction
        where
          fromAction action = (action .: "type" >>= guard . (== ("S3" :: Text))) *>
            traverse_ (passed receipt) ["spamVerdict", "virusVerdict"] *>
            (mail .:? "commonHeaders" .!= mempty >>= fields action)
          fields action headers = build <$> mail .: "messageId" <*> action .: "bucketName"
            <*> action .: "objectKey" <*> mail .: "timestamp" <*> receipt .: "recipients"
            <*> mail .:? "source" .!= "" <*> headers .:? "subject" .!= "" <*> headers .:? "from" .!= []
            <*> verdict receipt "dmarcVerdict" <*> verdict receipt "spfVerdict"
      build ident bucket key time recipients sender subject from dmarc spf =
        Notification ident bucket key time recipients (metadata sender) (metadata subject) owner replyTo senderName
        where
          owner = authenticatedFrom dmarc spf sender from
          single = case from of
            [header] -> Just header
            _ -> Nothing
          replyTo = single >>= nonempty (T.any (== '@')) . metadata . headerMailbox
          senderName = single >>= nonempty (not . T.null) . metadata . headerName
          nonempty check value = value <$ guard (check value)
      passed receipt key = verdict receipt key >>= guard . (== "PASS")
      verdict receipt key = receipt .:? key .!= mempty >>= (\result -> result .:? "status" .!= ("" :: Text))

authenticatedFrom :: Text -> Text -> Text -> [Text] -> Maybe Text
authenticatedFrom dmarc spf envelope [header]
  | aligned && plain == source && T.any (== '@') source = Just source
  where
    -- SES can return GRAY for an authenticated domain without an enforcing DMARC policy.
    -- A passing SPF verdict is aligned here when the envelope and From mailboxes match.
    aligned = dmarc == "PASS" || (dmarc == "GRAY" && spf == "PASS")
    source = T.toCaseFold (T.strip envelope)
    plain = T.toCaseFold (headerMailbox header)
authenticatedFrom _ _ _ _ = Nothing

-- The display name of a From header such as "Name <name@example.org>", without quotes.
headerName :: Text -> Text
headerName header
  | T.null angle = ""
  | otherwise = T.strip (T.dropAround (== '"') (T.strip name))
  where (name, angle) = T.breakOn "<" header

-- The mailbox of a From header such as "Name <name@example.org>".
headerMailbox :: Text -> Text
headerMailbox header = T.strip mailbox
  where
    (_, angle) = T.breakOn "<" header
    mailbox = if T.null angle then header else fromMaybe "" (T.stripSuffix ">" (T.drop 1 angle))

metadata :: Text -> Text
metadata = T.take 240 . T.unwords . T.words . T.filter (not . isControl)

notification :: Text -> Text -> Result Notification
notification bucket body = decodeBytes code (T.encodeUtf8 body) >>= check
  where
    code = "mail_notification_rejected"
    check message
      | mailBucket message == bucket && mailKey message == mailId message && safeKey (mailKey message) = Right message
      | otherwise = Left (failure code)

safeKey :: Text -> Bool
safeKey key = not (T.null key) && T.length key <= 128 && T.all valid key
  where valid char = isAscii char && (isAlphaNum char || char == '-' || char == '_')

emailAddress :: Text -> Text -> Text
emailAddress domain prefix = prefix <> "@" <> domain

recipientPrefixes :: Text -> Notification -> [Text]
recipientPrefixes domain mail =
  [ prefix | address <- mailRecipients mail
  , Just prefix <- [T.stripSuffix suffix (T.toLower address)]
  , not (T.null prefix) ]
  where suffix = "@" <> T.toLower domain

-- Usernames among the recipients whose mail is forwarded.
forwardedPrefixes :: [Text] -> Text -> Notification -> [Text]
forwardedPrefixes names domain mail = filter (`elem` names) (recipientPrefixes domain mail)

-- A received message re-sent as text to the forwarding address; replies go to its sender.
forwardDraft :: Text -> Notification -> Text -> Draft
forwardDraft target mail body = Draft target (mailSubject mail) body Nothing (mailReplyTo mail) []

baerbelSender :: Text -> Text -> Text
baerbelSender = namedSender "Bärbel"

-- A forward comes from the address written to, under the original sender's name.
forwardSender :: Text -> Text -> Notification -> Text
forwardSender domain alias mail = namedSender name domain alias
  where name = fromMaybe (fromMaybe (mailFrom mail) (mailReplyTo mail)) (mailSenderName mail)

-- "Name <prefix@domain>" with the name as a MIME encoded word unless it already is one.
namedSender :: Text -> Text -> Text -> Text
namedSender name domain prefix = encodedName <> " <" <> emailAddress domain prefix <> ">"
  where
    encodedName
      | "=?" `T.isPrefixOf` name = name
      | otherwise = "=?UTF-8?B?" <> T.decodeUtf8 (Base64.encode (T.encodeUtf8 name)) <> "?="

mailHTMLText :: Text -> Text
mailHTMLText = T.strip . htmlTextWith ["head", "script", "style", "blockquote"] ("br" : blocks) blocks
  where
    blocks = ["p", "div", "li", "tr"]

-- A task arrives by email or phone, may place a call, and reports by email or
-- phone. A missing report channel means "the channel the request came in on".
data ReportChannel = ReportByEmail | ReportByPhone deriving (Eq, Show)

instance FromJSON ReportChannel where
  parseJSON = withText "report channel" choose
    where
      choose "email" = pure ReportByEmail
      choose "phone" = pure ReportByPhone
      choose _ = fail "report must be email or phone"

reportChannel :: ReportChannel -> Maybe ReportChannel -> ReportChannel
reportChannel = fromMaybe

data MailTurn = MailReply (Maybe ReportChannel) (Maybe Text) | MailCall Text CallBrief deriving (Eq, Show)

data CallBrief = CallBrief
  { briefNumber :: Maybe Text, briefContact :: Maybe Text, briefText :: Text
  , briefLanguage :: Maybe Text, briefReport :: Maybe ReportChannel }
  deriving (Eq, Show)

mailInput :: Text -> Maybe Text -> Value
mailInput subject body = object ["role" .= ("user" :: Text), "content" .= content]
  where
    content = T.decodeUtf8 (encodeBytes (object ["subject" .= subject, "body" .= body]))

mailReplyFormat :: Value
mailReplyFormat = object ["format" .= format]
  where
    format = object ["type" .= ("json_schema" :: Text), "name" .= ("mail_reply" :: Text), "strict" .= True, "schema" .= schema]
    schema = object ["type" .= ("object" :: Text), "additionalProperties" .= False,
      "required" .= (["reply", "report"] :: [Text]), "properties" .= object
        [ "reply" .= object ["type" .= (["string", "null"] :: [Text])]
        , "report" .= object ["type" .= (["string", "null"] :: [Text]), "enum" .= [String "email", String "phone", Null]] ]]

mailTurn :: Value -> Result ([Value], MailTurn)
mailTurn response = items >>= interpret
  where
    interpret output = (,) output <$> turn output
    turn output = case filter (isType "function_call") output of
      [] -> reply output
      [call] -> parseCall call
      _ -> invalid
    code = "mail_model_response_invalid"
    invalid = Left (failure code)
    required = maybe invalid Right
    items = case field "output" response of
      Just (Array values) | textField "status" response == Just "completed" -> Right (V.toList values)
      _ -> invalid
    isType kind value = textField "type" value == Just kind
    decodeField key value = required (textField key value) >>= decodeBytes code . T.encodeUtf8
    parseCall call
      | textField "name" call == Just "mail_call" = MailCall <$> required (textField "call_id" call) <*> decodeField "arguments" call
      | otherwise = invalid
    reply output = case [part | item <- output, isType "message" item, Just (Array parts) <- [field "content" item], part <- V.toList parts] of
      [part] | isType "refusal" part -> MailReply Nothing . Just <$> required (textField "refusal" part)
      [part] | isType "output_text" part -> toReply <$> decodeField "text" part
      _ -> invalid
    toReply (Reply value channel) = MailReply channel value
instance FromJSON CallBrief where
  parseJSON = withObject "mail call brief" $ \args ->
    CallBrief <$> args .: "number" <*> args .:? "contact" <*> args .: "brief"
      <*> args .:? "language" <*> args .:? "report"

data Reply = Reply (Maybe Text) (Maybe ReportChannel)
instance FromJSON Reply where
  parseJSON = withObject "mail reply" $ \o -> Reply <$> o .: "reply" <*> o .:? "report" .!= Nothing

data Draft = Draft
  { draftRecipient :: Text, draftSubject :: Text, draftBody :: Text, draftHTML :: Maybe Text
  , draftReplyTo :: Maybe Text, draftFiles :: [File] }
  deriving (Eq, Show)

-- The task reply mail's plain text, HTML page and HTML paragraph (integrations.mail.reply).
data ReplyLayout = ReplyLayout {layoutText :: Text, layoutHtml :: Text, layoutParagraph :: Text}
instance FromJSON ReplyLayout where
  parseJSON = withObject "reply layout" (\fields -> ReplyLayout <$> fields .: "text" <*> fields .: "html" <*> fields .: "paragraph")

-- `language` is the configured language id (used as the HTML lang) and
-- `untitled` the configured subject for a request without one.
taskReply :: ReplyLayout -> Text -> Text -> Text -> Text -> Text -> Draft
taskReply layout language untitled recipient subject message = Draft recipient replySubject plain (Just html) Nothing []
  where
    title | T.null subject = untitled
          | otherwise = T.take 155 subject
    replySubject = "Re: " <> title
    plain = fillTemplate [("message", message)] (layoutText layout)
    languageAttribute
      | T.null language = ""
      | otherwise = " lang=\"" <> escapeHTML language <> "\""
    html = fillTemplate [("lang", languageAttribute), ("title", escapeHTML title), ("paragraphs", paragraphs)] (layoutHtml layout)
    paragraphs = T.concat (map paragraph (T.splitOn "\n\n" message))
    paragraph block = fillTemplate [("lines", linesOfText)] (layoutParagraph layout)
      where linesOfText = T.intercalate "<br>" (map escapeHTML (T.lines block))

escapeHTML :: Text -> Text
escapeHTML = T.concatMap escape
  where
    escape '<' = "&lt;"
    escape '>' = "&gt;"
    escape '&' = "&amp;"
    escape char = T.singleton char

instance FromJSON Draft where
  parseJSON = withObject "outgoing email" parse
    where
      parse o = ((,,) <$> o .: "recipient" <*> o .: "subject" <*> o .: "body") >>= checked
      checked (recipient, subject, body) = Draft recipient subject body Nothing Nothing [] <$ guard valid
        where
          (local, domain) = T.breakOn "@" recipient
          valid = validRecipient local domain && validSubject subject && validBody body
      validRecipient local domain = not (T.null local) && T.length local <= 64 && T.all localChar local
        && T.length domain <= 190 && T.any (== '.') domain && all validLabel (T.splitOn "." (T.drop 1 domain))
      localChar char = alpha char || char `elem` (".!#$%&'*+-/=?^_`{|}~" :: String)
      validLabel label = not (T.null label) && T.all (\c -> alpha c || c == '-') label
      alpha char = isAscii char && isAlphaNum char
      validSubject subject = not (T.null (T.strip subject)) && T.length subject <= 160 && T.all (not . isControl) subject
      validBody body = not (T.null (T.strip body)) && T.length body <= 4000
        && T.all (\c -> not (isControl c) || c == '\n' || c == '\t') body

data Speech = Speech {speechText :: Text, speechEnd :: Double, speechUsed :: Bool}

initialSpeech :: Speech
initialSpeech = Speech "" 0 False

observeSpeech :: Value -> Speech -> Speech
observeSpeech event speech
  | Just chunk <- speechFrom Caller event
  , Just begin <- numberField "start_ms" event
  , Just end <- numberField "end_ms" event
  , begin < end && end > speechEnd speech =
      if begin - speechEnd speech > 1200
        then Speech (T.take 4000 chunk) end False
        else speech {speechText = T.take 4000 (speechText speech <> chunk), speechEnd = end}
  | otherwise = speech

useInstruction :: Instruction -> Text -> Speech -> (Bool, Speech)
useInstruction instruction quote speech
  | authorizes instruction quote speech = (True, speech {speechUsed = True})
  | otherwise = (False, speech)

-- The model cites a prefix of the current owner-audio instruction. Email text
-- and earlier spoken instructions cannot authorize another submission.
data Instruction = SendMail | DelegateTask

authorizes :: Instruction -> Text -> Speech -> Bool
authorizes action quote speech =
  not (speechUsed speech) && wordsQuoted `isPrefixOf` normalize (speechText speech) && directs action command
  where
    wordsQuoted = normalize quote
    command = dropWhile (`elem` ["please", "could", "can", "would", "you", "now", "baerbel", "bärbel"]) wordsQuoted
    directs SendMail ("email" : _ : _) = True
    directs SendMail ("send" : next : _) | next `elem` ["mail", "to", "it", "that"] = True
    directs SendMail ("send" : rest) = any (`elem` rest) ["email", "message"]
    directs SendMail (verb : _ : _) = verb `elem` ["reply", "forward"]
    directs DelegateTask (verb : _ : _) = verb `elem` ["find", "look", "check", "ask", "call", "ring", "book", "arrange"]
    directs _ _ = False
