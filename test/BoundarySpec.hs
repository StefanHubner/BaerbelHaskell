module BoundarySpec (spec) where

import Control.Monad (void)
import Baerbel.Runtime.Config (rule)
import Baerbel.Core.Events (Event(..), EventRules, parseEvent)
import Baerbel.Core.HTTP (Response(..))
import Baerbel.Core.JSON (jsonOptions)
import Baerbel.Runtime.Ledger (accountLedger, durable, lookupExisting)
import Baerbel.Runtime.SMS
import Control.Concurrent (newEmptyMVar, takeMVar, putMVar)
import Control.Concurrent.Async (withAsync, cancel)
import Data.Aeson (FromJSON(..), Value, object, (.=), genericParseJSON)
import qualified Data.ByteString.Base64 as Base64
import qualified Data.IORef
import Data.IORef (newIORef, modifyIORef', readIORef)
import Data.Text (Text)
import qualified Data.Text.Encoding as Text
import GHC.Generics (Generic)
import Test.Hspec
import TestDatabase (withTestAccount)
import TestSupport (examplesFrom, withLocalSettings, expectResult)

data SMSCase = SMSCase {smsCaseInput :: Text, smsCaseOutput :: Maybe Text} deriving (Generic)
instance FromJSON SMSCase where parseJSON = genericParseJSON (jsonOptions 7)
data EventCase = EventCase {eventCaseRaw :: Text, eventCaseExpected :: Maybe Value} deriving (Generic)
instance FromJSON EventCase where parseJSON = genericParseJSON (jsonOptions 9)

spec :: Spec
spec = sequence_
  [ describe "SMS and PBX Python compatibility" $ sequence_
      [ it "matches UTF-16 truncation and external text rejection" $ withLocalSettings $ \settings ->
          expectResult (examplesFrom "test/fixtures/sms.json" . verifySMS) (rule settings "sms" "transport")
      , it "matches CSV validation and private caller suppression" $ withLocalSettings $ \settings ->
          expectResult (examplesFrom "test/fixtures/events.json" . verifyEvent) (rule settings "incoming_events" "reader")
      , it "does not resend an uncertain message as an outcome" $ withSMSFixture Uncertain $ \sender counter ->
          let first = sender "incoming:42.1" "original message" Message
              second = sender "incoming:42.1" "call outcome" Outcome
              outcome receipt = (receiptStatus receipt, receiptDuplicate receipt)
          in sequence_
            [ receiptStatus <$> first `shouldReturn` Uncertain
            , outcome <$> second `shouldReturn` (Uncertain, Just True)
            , readIORef counter `shouldReturn` 1
            ]
      , it "allows exactly one outcome after a definitively rejected message" $ withSMSFixture Failed $ \sender counter -> sequence_
          [ void (sender "incoming:42.2" "original message" Message)
          , void (sender "incoming:42.2" "call outcome" Outcome)
          , receiptDuplicate <$> sender "incoming:42.2" "call outcome" Outcome `shouldReturn` Just True
          , readIORef counter `shouldReturn` 2
          ]
      ]
  , describe "durable mutation boundaries" $ sequence_
      [ it "preserves Unicode receipts across restart" unicodeReceipt
      , it "keeps an interrupted reservation and never starts a second send" interruptedReservation
      ]
  ]

verifySMS :: SMSRules -> SMSCase -> IO ()
verifySMS rules item = either (const Nothing) Just (boundedSMS rules (smsCaseInput item)) `shouldBe` smsCaseOutput item

verifyEvent :: EventRules -> EventCase -> IO ()
verifyEvent rules item = case Base64.decode (Text.encodeUtf8 (eventCaseRaw item)) of
  Left reason -> expectationFailure reason
  Right raw -> fmap projection (parseEvent rules raw) `shouldBe` eventCaseExpected item
  where
  projection value = object ["event_id" .= eventIdentifier value, "reason" .= eventReason value,
    "callback_number" .= eventCallback value, "answered" .= eventAnswered value]

withSMSFixture :: Delivery -> (SMS -> Data.IORef.IORef Int -> IO ()) -> IO ()
withSMSFixture status action = withLocalSettings $ \settings -> expectResult prepare (rule settings "sms" "transport")
  where
  credentials = SMSCredentials "+441234567890" "synthetic" "+447700900123"
  prepare rules = withTestAccount $ \store _ ->
    newIORef 0 >>= \count ->
      let response | status == Failed = Response 200 [] "ERR: rejected"
                   | otherwise = Response 502 [] ""
          sender _ = modifyIORef' count (+ 1) >> pure (Right response)
      in action (accountSMS rules credentials sender store) count

unicodeReceipt :: IO ()
unicodeReceipt = withTestAccount $ \store _ ->
  let ledger = accountLedger store "gmail"
      arguments = object ["subject" .= ("Bärbel 😀" :: Text)]
      receipt = object ["status" .= ("ok" :: Text), "text" .= ("Grüße 😀" :: Text)]
      duplicate = object ["status" .= ("ok" :: Text), "text" .= ("Grüße 😀" :: Text), "duplicate" .= True]
  in sequence_
    [ durable ledger "test-1" "gmail_send" arguments (pure (Right receipt)) `shouldReturn` Right receipt
    , lookupExisting ledger "test-1" "gmail_send" arguments `shouldReturn` Right (Just duplicate)
    ]

interruptedReservation :: IO ()
interruptedReservation = withTestAccount $ \store _ -> setup >>= run (accountLedger store "gmail")
  where
    setup = (,,) <$> newEmptyMVar <*> newEmptyMVar <*> newIORef (0 :: Int)
    run ledger (started, blocked, count) = withAsync submit interrupt *> verify
      where
        operation = modifyIORef' count (+ 1) *> putMVar started () *> takeMVar blocked
        submit = durable ledger "test-2" "gmail_send" (object []) operation
        interrupt task = takeMVar started *> cancel task
        verify = (submit `shouldReturn` Right expected) *> (readIORef count `shouldReturn` 1)
    expected = object ["status" .= ("unknown" :: Text), "error" .= ("send_in_progress_or_interrupted" :: Text),
      "retry_safe" .= False, "duplicate" .= True]
