module Baerbel.Runtime.MailAWS where

import Baerbel.Core.Error (Result, failure)
import Baerbel.Core.HTTP (Auth(Aws), authorize, Body(..), HttpPolicy, Request(..), Response(..), httpRequest)
import Baerbel.Core.JSON (decodeBytes)
import Baerbel.Core.Mail (Draft, queueVisibilitySeconds, safeKey)
import Baerbel.Core.SES (AwsLimits(..), Credentials)
import Baerbel.Runtime.Port.HTTP (RawSend, responseStatusResult)
import Baerbel.Core.Usage (Usage(..))
import Baerbel.Runtime.Store.Database (AccountStore)
import Baerbel.Runtime.Usage (record)
import Baerbel.Runtime.Logging (Report)
import Baerbel.Runtime.SES (deliverEmail)
import Control.Monad (void)
import Data.Aeson (FromJSON(..), Value, object, withObject, (.:), (.:?), (.!=), (.=))
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Time (getCurrentTime)

data QueueMessage = QueueMessage {queueReceipt :: Text, queueBody :: Text} deriving (Eq, Show)
instance FromJSON QueueMessage where
  parseJSON = withObject "queue message" $ \o -> QueueMessage <$> o .: "ReceiptHandle" <*> o .: "Body"

newtype QueueMessages = QueueMessages [QueueMessage]
instance FromJSON QueueMessages where
  parseJSON = withObject "receive messages" $ \o -> QueueMessages <$> (o .:? "Messages" .!= [])

data MailAWS = MailAWS
  { receiveMail :: IO (Result [QueueMessage])
  , acknowledgeMail :: Text -> IO (Result ())
  , fetchMail :: Text -> IO (Result ByteString)
  , submitMail :: Text -> Draft -> IO (Result Text)
  }

submitAccountMail :: Report -> AccountStore -> MailAWS -> Text -> Draft -> IO (Result Text)
submitAccountMail report store aws sender draft = submitMail aws sender draft >>= traverse accepted
  where accepted messageId = messageId <$ record report store (Usage "email_sent" Nothing 0)

mailAWS :: RawSend -> AwsLimits -> Text -> Credentials -> Text -> Text -> MailAWS
mailAWS deliver limits region auth bucket queue = MailAWS receive acknowledge fetch submit
  where
    receive = parse <$> exchange "ReceiveMessage" options
    options = ["WaitTimeSeconds" .= (20 :: Int), "MaxNumberOfMessages" .= (1 :: Int),
      "VisibilityTimeout" .= queueVisibilitySeconds]
    parse response = unpack <$> (response >>= decodeBytes "mail_queue_response_invalid")
    unpack (QueueMessages messages) = messages
    acknowledge receipt = fmap void (exchange "DeleteMessage" ["ReceiptHandle" .= receipt])
    exchange command fields = send "sqs" req
      where
        payload = object (("QueueUrl" .= queue) : fields)
        req = queueRequest (sqsHttp limits) region command payload
    fetch key
      | safeKey key = send "s3" (objectRequest (s3Http limits) region bucket key)
      | otherwise = pure (Left (failure "mail_message_unavailable"))
    submit = deliverEmail deliver (sesHttp limits) region auth
    send service req = (>>= responseBytes service) <$> (getCurrentTime >>= deliver . signed)
      where signed now = authorize (Aws region service auth now) req

queueRequest :: HttpPolicy -> Text -> ByteString -> Value -> Request
queueRequest policy region command payload = (httpRequest policy "POST" url (JsonBody payload)) {requestHeaders = headers}
  where
    url = "https://sqs." <> region <> ".amazonaws.com/"
    headers = [("content-type", "application/x-amz-json-1.0"), ("x-amz-target", "AmazonSQS." <> command)]

objectRequest :: HttpPolicy -> Text -> Text -> Text -> Request
objectRequest policy region bucket key = httpRequest policy "GET" url EmptyBody
  where url = "https://" <> bucket <> ".s3." <> region <> ".amazonaws.com/" <> key

responseBytes :: ByteString -> Response -> Result ByteString
responseBytes "s3" response | responseStatus response `elem` [403, 404] = Left (failure "mail_message_unavailable")
responseBytes _ response = responseBody response <$ responseStatusResult (const False) (responseStatus response)
