module Baerbel.Runtime.SES (sendEmail, deliverEmail) where

import Baerbel.Core.Config (Settings, setting)
import Baerbel.Core.Error (Failure(..), Result, failure)
import Baerbel.Core.HTTP (Response(..), decodeBody)
import Baerbel.Core.JSON (textField)
import Baerbel.Core.Mail (Draft(..))
import Baerbel.Core.SES (Credentials, awsCredentials, sendEmailRequest)
import Baerbel.Runtime.HTTP (RawSend, newRawSender)
import Control.Monad (void)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (getCurrentTime)

sendEmail :: Settings -> Draft -> IO (Result ())
sendEmail settings draft = send (awsCredentials settings)
  where
    sender = setting settings "BAERBEL_MAIL_FROM"
    region = setting settings "AWS_REGION"
    send (Just auth) | not (T.null sender || T.null region) = do
      deliver <- newRawSender
      fmap void (deliverEmail deliver region auth sender draft)
    send _ = pure (Left (failure "ses_not_configured"))

deliverEmail :: RawSend -> Text -> Credentials -> Text -> Draft -> IO (Result Text)
deliverEmail deliver region auth sender draft = do
  now <- getCurrentTime
  let req = sendEmailRequest region auth now sender draft
  response <- deliver req
  pure (either (const uncertain) accepted response)
  where
    uncertain = Left (Failure "ses_send_uncertain" True)
    accepted response
      | responseStatus response == 200 =
          case decodeBody (responseBody response) >>= messageId of
            Left _ -> uncertain
            Right ident -> Right ident
      | responseStatus response >= 500 = uncertain
      | otherwise = Left (rejection response)
    messageId value = maybe (Left (failure "ses_response_invalid")) Right (textField "MessageId" value)

rejection :: Response -> Failure
rejection response
  | unverified = failure "ses_identity_unverified"
  | responseStatus response `elem` [401, 403] = failure "ses_access_denied"
  | otherwise = failure "ses_send_rejected"
  where
    body = decodeBody (responseBody response)
    detail = either (const Nothing) (textField "message") body
    matches message = any (`T.isInfixOf` T.toLower message)
      ["email address is not verified", "email address not verified", "mail from domain is not verified"]
    unverified = any matches detail
