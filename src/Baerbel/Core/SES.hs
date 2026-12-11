module Baerbel.Core.SES (Credentials(..), AwsLimits(..), Mailer(..), awsCredentials, mailer, sendEmailRequest) where

import Baerbel.Core.Config (Settings, requiredSetting, rule, setting)
import Baerbel.Core.Error (Result)
import Baerbel.Core.HTTP (Auth(Aws), Body(..), Credentials(..), HttpPolicy, Request(..), authorize, httpRequest)
import Baerbel.Core.JSON (jsonOptions)
import GHC.Generics (Generic)
import Baerbel.Core.Mail (Draft(..))
import Baerbel.Core.MIME (File(..))
import Data.Aeson (FromJSON(..), genericParseJSON, object, (.=))
import Data.Text (Text)
import qualified Data.ByteString.Base64 as Base64
import qualified Data.Text as Text
import qualified Data.Text.Encoding as T
import Data.Time (UTCTime)

awsCredentials :: Settings -> Result Credentials
awsCredentials settings = keys <$> requiredSetting settings "AWS_ACCESS_KEY_ID" <*> requiredSetting settings "AWS_SECRET_ACCESS_KEY"
  where
    keys access secret = Credentials (T.encodeUtf8 access) (T.encodeUtf8 secret) session
    token = setting settings "AWS_SESSION_TOKEN"
    session = if Text.null token then Nothing else Just (T.encodeUtf8 token)

-- Sending through SES, read once at startup.
data Mailer = Mailer { mailerRegion :: Text, mailerSender :: Text, mailerAuth :: Credentials, mailerLimits :: AwsLimits }

-- Answer size and time per AWS service, from rules.mail.aws.
data AwsLimits = AwsLimits {sesHttp :: HttpPolicy, sqsHttp :: HttpPolicy, s3Http :: HttpPolicy} deriving (Generic)
instance FromJSON AwsLimits where parseJSON = genericParseJSON (jsonOptions 0)

mailer :: Settings -> Result Mailer
mailer settings = Mailer <$> requiredSetting settings "AWS_REGION" <*> requiredSetting settings "BAERBEL_MAIL_FROM" <*> awsCredentials settings
  <*> rule settings "mail" "aws"

sendEmailRequest :: HttpPolicy -> Text -> Credentials -> UTCTime -> Text -> Draft -> Request
sendEmailRequest policy region auth now sender draft =
  authorize (Aws region "ses" auth now) request
  where
    url = "https://email." <> region <> ".amazonaws.com/v2/email/outbound-emails"
    request = (httpRequest policy "POST" url (JsonBody payload)) {requestHeaders = [("content-type", "application/json")]}
    payload = object
      ([ "FromEmailAddress" .= sender, "Destination" .= object ["ToAddresses" .= [draftRecipient draft]]
      , "Content" .= object ["Simple" .= object simple] ]
      <> ["ReplyToAddresses" .= [address] | Just address <- [draftReplyTo draft]])
    bodies = ["Text" .= content (draftBody draft)] <> ["Html" .= content html | Just html <- [draftHTML draft]]
    simple = ["Subject" .= content (draftSubject draft), "Body" .= object bodies] <> attachments (draftFiles draft)
    attachments [] = []
    attachments files = ["Attachments" .= map attachment files]
    attachment file = object ["FileName" .= fileName file, "ContentType" .= fileMime file, "RawContent" .= bytes
      , "ContentDisposition" .= ("ATTACHMENT" :: Text), "ContentTransferEncoding" .= ("BASE64" :: Text)]
      where bytes = T.decodeUtf8 (Base64.encode (fileBytes file))
    content value = object ["Data" .= value, "Charset" .= ("UTF-8" :: Text)]
