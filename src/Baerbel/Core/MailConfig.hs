module Baerbel.Core.MailConfig (MailConfig(..), mailConfig) where

import Baerbel.Core.Config (Settings, booleanSetting, integerSetting, requiredSetting, rule)
import Baerbel.Core.Error (Result)
import Baerbel.Core.SES (AwsLimits, Credentials, awsCredentials)
import Data.Text (Text)

-- The mail service, read once at startup: the inbox (domain, S3 bucket, SQS queue),
-- the daily send limit, the AWS keys, the forwarded usernames with their target, and
-- how long a mailed or phoned task may take.
data MailConfig = MailConfig
  { inboxDomain :: Text, inboxBucket :: Text, inboxRegion :: Text, inboxQueue :: Text
  , dailySends :: Int, awsKeys :: Credentials, forwardTo :: Text, forwardNames :: [Text]
  , taskSeconds :: Int, phoneTaskSeconds :: Int, awsLimits :: AwsLimits }

-- Nothing when mail is off; when it is on, every part is required.
mailConfig :: Settings -> Result (Maybe MailConfig)
mailConfig settings = booleanSetting settings "BAERBEL_MAIL_ENABLED" >>= enabled
  where
    enabled False = Right Nothing
    enabled True = Just <$> parsed
    parsed = MailConfig <$> required "BAERBEL_MAIL_DOMAIN" <*> required "BAERBEL_MAIL_BUCKET" <*> required "AWS_REGION"
      <*> required "BAERBEL_MAIL_QUEUE_URL" <*> integerSetting settings "BAERBEL_MAIL_MAX_SENDS_PER_DAY"
      <*> awsCredentials settings <*> rule settings "mail_forwarding" "to" <*> rule settings "mail_forwarding" "usernames"
      <*> rule settings "mail" "taskSeconds" <*> rule settings "mail" "phoneTaskSeconds" <*> rule settings "mail" "aws"
    required = requiredSetting settings
