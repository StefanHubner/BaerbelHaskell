{-# LANGUAGE OverloadedStrings #-}
-- Sign-up and sign-in codes read out by a phone call, for landlines (and for
-- anyone who asks). Asterisk's [baerbel-code-dial] places the call on the
-- shared line and [baerbel-code-say] reads the digits; no assistant session.
module Baerbel.Runtime.CodeCall (callCode, callable, codeCallFields) where

import Baerbel.Core.Config (Settings)
import Baerbel.Core.Error (Result, failure)
import Baerbel.Core.SMS (Delivery(..))
import Baerbel.Core.Session (telephonyConfiguration)
import Baerbel.Core.Telephony (TelephonyConfig(..))
import Baerbel.Runtime.AMI (AMI(..), connectAMI)
import Baerbel.Runtime.Effects (continue, withResult)
import Data.Char (isDigit)
import Data.Text (Text)
import qualified Data.Text as T

-- UK landline and mobile numbers; the dialplan checks the same.
callable :: Text -> Bool
callable phone = case T.stripPrefix "+44" phone of
  Just national -> T.length national `elem` [9, 10] && T.all isDigit national && T.take 1 national `elem` ["1", "2", "3", "7"]
  Nothing -> False

callCode :: Settings -> Text -> Text -> IO (Result Delivery)
callCode settings phone code
  | not (callable phone) = pure (Left (failure "code_call_unavailable"))
  | otherwise = continue originate (telephonyConfiguration settings)
  where
    originate cfg = withResult (connectAMI (amiRules cfg) (amiUsername cfg) (amiPassword cfg) (const (pure ()))) amiClose $ \client -> do
      -- Async: Asterisk accepts the call and dials on; whether it is answered is not known here.
      accepted <- amiAction client "Originate" (codeCallFields phone code) Nothing
      pure (Right (either (const Uncertain) (const Sent) accepted))

codeCallFields :: Text -> Text -> [(Text, Text)]
codeCallFields phone code =
  [ ("Channel", "Local/s@baerbel-code-dial/n"), ("Context", "baerbel-code-say"), ("Exten", "s"), ("Priority", "1")
  , ("Timeout", "35000"), ("Async", "true"), ("Variable", "__PA_CODE_NUMBER=" <> phone), ("Variable", "__PA_CODE=" <> code) ]
