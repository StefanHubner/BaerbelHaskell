module Baerbel.Core.SES (Credentials(..), Mailer(..), awsCredentials, mailer, awsRequest, sendEmailRequest) where

import Baerbel.Core.Config (Settings, setting)
import Baerbel.Core.HTTP (Body(..), Request(..))
import Baerbel.Core.JSON (encodeBytes)
import Baerbel.Core.Mail (Draft(..))
import Control.Monad (guard)
import Crypto.Hash (Digest, SHA256, hash)
import Crypto.MAC.HMAC (HMAC, hmac)
import Data.Aeson (object, (.=))
import Data.ByteArray (convert)
import Data.ByteArray.Encoding (Base(Base16), convertToBase)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as B
import Data.List (sortOn)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as T
import Data.Time (UTCTime, defaultTimeLocale, formatTime)

data Credentials = Credentials ByteString ByteString (Maybe ByteString)

awsCredentials :: Settings -> Maybe Credentials
awsCredentials settings = do
  guard (not (Text.null access || Text.null secret))
  pure (Credentials (T.encodeUtf8 access) (T.encodeUtf8 secret) session)
  where
    access = setting settings "AWS_ACCESS_KEY_ID"
    secret = setting settings "AWS_SECRET_ACCESS_KEY"
    token = setting settings "AWS_SESSION_TOKEN"
    session = if Text.null token then Nothing else Just (T.encodeUtf8 token)

-- Sending through SES, read once at startup; none without credentials, sender and region.
data Mailer = Mailer { mailerRegion :: Text, mailerSender :: Text, mailerAuth :: Credentials }

mailer :: Settings -> Maybe Mailer
mailer settings = Mailer region sender <$> (guard configured *> awsCredentials settings)
  where
    sender = setting settings "BAERBEL_MAIL_FROM"
    region = setting settings "AWS_REGION"
    configured = not (Text.null sender || Text.null region)

sendEmailRequest :: Text -> Credentials -> UTCTime -> Text -> Draft -> Request
sendEmailRequest region auth now sender draft =
  awsRequest region "ses" auth now request
  where
    url = "https://email." <> region <> ".amazonaws.com/v2/email/outbound-emails"
    request = Request "POST" url [("content-type", "application/json")] [] (JsonBody payload) 8192 10
    payload = object
      ([ "FromEmailAddress" .= sender, "Destination" .= object ["ToAddresses" .= [draftRecipient draft]]
      , "Content" .= object ["Simple" .= object ["Subject" .= content (draftSubject draft), "Body" .= object bodies]] ]
      <> ["ReplyToAddresses" .= [address] | Just address <- [draftReplyTo draft]])
    bodies = ["Text" .= content (draftBody draft)] <> ["Html" .= content html | Just html <- [draftHTML draft]]
    content value = object ["Data" .= value, "Charset" .= ("UTF-8" :: Text)]

-- AWS requests here use a fixed HTTPS origin and an already escaped path, with no query.
awsRequest :: Text -> ByteString -> Credentials -> UTCTime -> Request -> Request
awsRequest region service (Credentials access secret token) now request =
  request {requestHeaders = ("Authorization", authorization) : headers}
  where
    (host, path) = Text.breakOn "/" (Text.drop 8 (requestUrl request))
    datum = B.pack (formatTime defaultTimeLocale "%Y%m%dT%H%M%SZ" now)
    day = B.take 8 datum
    payloadHash = sha256 (bodyBytes (requestBody request))
    headers = requestHeaders request <> [("x-amz-date", datum)]
      <> [("x-amz-content-sha256", payloadHash) | service == "s3"]
      <> [("x-amz-security-token", value) | Just value <- [token]]
    signed = sortOn fst (("host", T.encodeUtf8 host) : headers)
    names = B.intercalate ";" (map fst signed)
    canonicalHeaders = B.unlines [key <> ":" <> value | (key, value) <- signed]
    canonical = B.intercalate "\n" [requestMethod request, T.encodeUtf8 path, "", canonicalHeaders, names, payloadHash]
    scopeParts = [day, T.encodeUtf8 region, service, "aws4_request"]
    scope = B.intercalate "/" scopeParts
    algorithm = "AWS4-HMAC-SHA256"
    toSign = B.intercalate "\n" [algorithm, datum, scope, sha256 canonical]
    signingKey = foldl sign ("AWS4" <> secret) scopeParts
    signature = convertToBase Base16 (sign signingKey toSign)
    authorization = algorithm <> " Credential=" <> access <> "/" <> scope
      <> ", SignedHeaders=" <> names <> ", Signature=" <> signature

bodyBytes :: Body -> ByteString
bodyBytes (JsonBody payload) = encodeBytes payload
bodyBytes _ = ""

sha256 :: ByteString -> ByteString
sha256 bytes = convertToBase Base16 (hash bytes :: Digest SHA256)

sign :: ByteString -> ByteString -> ByteString
sign key bytes = convert (hmac key bytes :: HMAC SHA256)
