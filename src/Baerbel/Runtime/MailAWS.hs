module Baerbel.Runtime.MailAWS where

import Baerbel.Core.Error (Result, failure)
import Baerbel.Core.HTTP (Body(..), Request(..), Response(..))
import Baerbel.Core.JSON (decodeBytes)
import Baerbel.Core.Mail (Draft, safeKey)
import Baerbel.Core.SES (Credentials, awsRequest)
import Baerbel.Runtime.HTTP (RawSend, responseStatusResult)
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

mailAWS :: RawSend -> Text -> Credentials -> Text -> Text -> MailAWS
mailAWS deliver region auth bucket queue = MailAWS receive acknowledge fetch submit
  where
    receive = do
      response <- exchange "ReceiveMessage" ["WaitTimeSeconds" .= (20 :: Int), "MaxNumberOfMessages" .= (1 :: Int),
        "VisibilityTimeout" .= (240 :: Int)]
      pure (unpack <$> (response >>= decodeBytes "mail_queue_response_invalid"))
    unpack (QueueMessages messages) = messages
    acknowledge receipt = fmap void (exchange "DeleteMessage" ["ReceiptHandle" .= receipt])
    exchange command fields = do
      let payload = object (("QueueUrl" .= queue) : fields)
          req = queueRequest region command payload
      send "sqs" req
    fetch key
      | safeKey key = send "s3" (objectRequest region bucket key)
      | otherwise = pure (Left (failure "mail_message_unavailable"))
    submit = deliverEmail deliver region auth
    send service req = do
      now <- getCurrentTime
      result <- deliver (awsRequest region service auth now req)
      pure (result >>= responseBytes service)

queueRequest :: Text -> ByteString -> Value -> Request
queueRequest region command payload = Request "POST" url headers [] (JsonBody payload) 262144 30
  where
    url = "https://sqs." <> region <> ".amazonaws.com/"
    headers = [("content-type", "application/x-amz-json-1.0"), ("x-amz-target", "AmazonSQS." <> command)]

objectRequest :: Text -> Text -> Text -> Request
objectRequest region bucket key = Request "GET" url [] [] EmptyBody 524288 10
  where url = "https://" <> bucket <> ".s3." <> region <> ".amazonaws.com/" <> key

responseBytes :: ByteString -> Response -> Result ByteString
responseBytes "s3" response | responseStatus response `elem` [403, 404] = Left (failure "mail_message_unavailable")
responseBytes _ response = responseBody response <$ responseStatusResult (const False) (responseStatus response)
