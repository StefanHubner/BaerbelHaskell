{-# LANGUAGE OverloadedStrings #-}
-- Sign-up and sign-in codes read out by a phone call, for anyone who asks for
-- one. Asterisk's [baerbel-code-dial] places the call on the shared line and
-- [baerbel-code-say] reads the digits; no assistant session.
module Baerbel.Runtime.CodeCall (callCode, codeCallFields) where

import Baerbel.Core.Asterisk (codeDialContext, codeSayContext)
import Baerbel.Core.Error (Result)
import Baerbel.Core.SMS (Delivery(..))
import Baerbel.Core.Telephony (TelephonyConfig(..))
import Baerbel.Runtime.Port.AMI (AMI(..), connectAMI)
import Baerbel.Runtime.Effects (withResult)
import Data.Text (Text)
import qualified Data.Text as T

callCode :: TelephonyConfig -> Int -> Text -> Text -> IO (Result Delivery)
callCode cfg ring phone code = withResult connect amiClose $ \client -> do
  -- Async: Asterisk accepts the call and dials on; whether it is answered is not known here.
  accepted <- amiAction client "Originate" (codeCallFields ring phone code) Nothing
  pure (Right (either (const Uncertain) (const Sent) accepted))
  where connect = connectAMI (amiRules cfg) (amiUsername cfg) (amiPassword cfg) (const (pure ()))

-- Asterisk takes the ring time in milliseconds.
codeCallFields :: Int -> Text -> Text -> [(Text, Text)]
codeCallFields ring phone code =
  [ ("Channel", "Local/s@" <> codeDialContext <> "/n"), ("Context", codeSayContext), ("Exten", "s"), ("Priority", "1")
  , ("Timeout", T.pack (show (ring * 1000))), ("Async", "true"), ("Variable", "__PA_CODE_NUMBER=" <> phone), ("Variable", "__PA_CODE=" <> code) ]
