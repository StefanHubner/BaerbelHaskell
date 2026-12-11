module Baerbel.Runtime.SES (sendEmail, deliverEmail) where

import Baerbel.Core.Error (failure, Failure(..), orFailure, Result)
import Baerbel.Core.HTTP (HttpPolicy, Response(..), decodeBody)
import Baerbel.Core.JSON (textField)
import Baerbel.Core.Mail (Draft(..))
import Baerbel.Core.SES (AwsLimits(..), Credentials, Mailer(..), sendEmailRequest)
import Baerbel.Runtime.Port.HTTP (RawSend)
import Control.Monad (void)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (getCurrentTime)

sendEmail :: RawSend -> Mailer -> Draft -> IO (Result ())
sendEmail deliver (Mailer region sender auth limits) draft = void <$> deliverEmail deliver (sesHttp limits) region auth sender draft

deliverEmail :: RawSend -> HttpPolicy -> Text -> Credentials -> Text -> Draft -> IO (Result Text)
deliverEmail deliver policy region auth sender draft = do
  now <- getCurrentTime
  let req = sendEmailRequest policy region auth now sender draft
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
    messageId value = orFailure "ses_response_invalid" (textField "MessageId" value)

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
