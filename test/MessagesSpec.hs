module MessagesSpec (spec) where

import Baerbel.Runtime.Config (rule)
import Baerbel.Core.Incoming (Decision(..))
import Baerbel.Runtime.Logging (Report)
import Baerbel.Runtime.Messages (Messages(..), MessageRules(..), Context, withMessages)
import Baerbel.Runtime.SMS (SMS, Receipt(..), Delivery(Sent, Failed), Kind(Message, Outcome))
import Control.Concurrent.MVar (newMVar, modifyMVar_, readMVar, newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.Async (withAsync, wait, cancel)
import Control.Monad (void, when)
import System.Timeout (timeout)
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import Test.Hspec hiding (context)
import TestSupport (withLocalSettings)

spec :: Spec
spec = describe "Incoming context retention" $ sequence_
  [ it "evicts the oldest inactive insertion, independent of key order or reactivation" $ withFixture $ \rules ->
      let exercise service = sequence_
            [ remembered service "z-first" "Zed"
            , remembered service "a-second" "Ada"
            , withContext service "z-first" (const (pure ()))
            , remembered service "m-third" "Mia"
            , outcome service "a-second" "NOANSWER"
            , outcome service "z-first" "NOANSWER"
            ]
      in withSent rules exercise $ \messages -> sequence_
        [ lookup "incoming:a-second" messages `shouldSatisfy` maybe False ("Ada" `T.isInfixOf`)
        , lookup "incoming:z-first" messages `shouldSatisfy` maybe False (not . ("Zed" `T.isInfixOf`))
        ]
  , it "marks known forwarding and preserves facts when a later decision has empty fields" $ withFixture $ \rules ->
      let exercise service = sequence_
            [ remembered service "known" "Ada"
            , outcome service "known" "BUSY"
            , withContext service "preserved" $ \value ->
                knownContext service value "Bob" *> decideContext service value (Decline "caller_declined" "" "")
            , outcome service "preserved" "DECLINED"
            ]
      in withSent rules exercise $ \messages -> sequence_
        [ map snd messages `shouldSatisfy` any ("I tried to put them through" `T.isInfixOf`)
        , map snd messages `shouldSatisfy` any ("Bob called." `T.isInfixOf`)
        ]
  , it "retains bounded message facts for a later missed-call outcome" $ withFixture $ \rules ->
      let name = T.replicate 50 "n"
          body = T.replicate 200 "x" <> "\nextra"
          retainedName = T.take (messageNameChars rules) name
          retainedSummary = T.take (messageSummaryChars rules) body
          leave service value = decideContext service value (LeaveMessage name body)
          exercise service = withContext service "message" (leave service) *> outcome service "message" "MESSAGE_FAILED"
      in withSent rules exercise $ \messages -> case lookup "incoming:message" messages of
        Nothing -> expectationFailure "missing message"
        Just rendered -> sequence_
          [ rendered `shouldSatisfy` T.isPrefixOf (retainedName <> " called.")
          , rendered `shouldSatisfy` T.isInfixOf (retainedSummary <> ".")
          , rendered `shouldSatisfy` (not . T.isInfixOf name)
          ]
  , it "does not report an already-started outcome as delivery of a new caller message" $ withFixture $ \rules ->
      withBlockedDelivery $ \block started release ->
        let sender _ _ kind = sentReceipt <$ when (kind == Outcome) block
            check service task = sequence_
              [ started
              , let message = fmap receiptStatus <$> timeout 1000000 (deliverMessage service "started" "call" "Name" "Message" Nothing)
                    completed = release *> (receiptStatus <$> wait task)
                in ((,) <$> message <*> completed)
                     `shouldReturn` (Just Failed, Sent)
              ]
        in runService rules silent sender $ \service ->
          withAsync (deliverOutcome service "started" "BUSY" Nothing False) (check service)
  , it "finishes and reports an accepted delivery after the caller task is cancelled" $ withFixture $ \rules ->
      withBlockedDelivery $ \block started release -> newMVar [] >>= \reported ->
        let sender _ _ _ = sentReceipt <$ block
            report event _ = modifyMVar_ reported (pure . (event:))
            exercise service = sequence_
              [ withAsync (deliverMessage service "cancelled" "call" "Ada" "Hello" Nothing) $ \task -> started *> cancel task
              , release
              ]
        in runService rules report sender exercise *> (readMVar reported `shouldReturn` ["incoming_message_delivery"])
  , it "sends the missed-call outcome when the replacement caller message fails" $ withFixture $ \rules ->
      newMVar [] >>= \sent ->
        let receipt Outcome = sentReceipt
            receipt _ = Receipt Failed Nothing Nothing
            sender _ _ kind = receipt kind <$ modifyMVar_ sent (pure . (kind:))
            exercise service = beginContext service "replacement" >>= \context ->
              withAsync (deliverOutcome service "replacement" "MESSAGE_FAILED" Nothing False) $ \task -> sequence_
                [ receiptStatus <$> deliverMessage service "replacement" "call" "Ada" "Hello" Nothing `shouldReturn` Failed
                , mapM_ (finishContext service) context
                , receiptStatus <$> wait task `shouldReturn` Sent
                ]
        in runService rules silent sender exercise *> (reverse <$> readMVar sent `shouldReturn` [Message, Outcome])
  , it "retains active contexts and refuses capacity when all entries are active" $ withFixture $ \rules ->
      runService rules silent (\_ _ _ -> pure sentReceipt) $ \service ->
        traverse (beginContext service) ["first", "second"] >>= \active ->
          (isNothing <$> beginContext service "third" `shouldReturn` True) *> mapM_ (mapM_ (finishContext service)) active
  ]

withFixture :: (MessageRules -> Expectation) -> Expectation
withFixture action = withLocalSettings $ \settings ->
  case rule settings "incoming_messages" "service" of
    Left problem -> expectationFailure (show problem)
    Right rules -> action rules {messageContextLimit = 2}

sentReceipt :: Receipt
sentReceipt = Receipt Sent Nothing Nothing

silent :: Report
silent _ _ = pure ()

runService :: MessageRules -> Report -> SMS -> (Messages -> Expectation) -> Expectation
runService rules report sender exercise =
  withMessages rules report sender (fmap Right . exercise) `shouldReturn` Right ()

withSent :: MessageRules -> (Messages -> Expectation) -> ([(Text, Text)] -> Expectation) -> Expectation
withSent rules exercise check = newMVar [] >>= \sent ->
  let sender key body _ = sentReceipt <$ modifyMVar_ sent (pure . ((key, body):))
  in runService rules silent sender exercise *> readMVar sent >>= check

withBlockedDelivery :: (IO () -> IO () -> IO () -> Expectation) -> Expectation
withBlockedDelivery check = ((,) <$> newEmptyMVar <*> newEmptyMVar) >>= \(started, release) ->
  check (putMVar started () *> takeMVar release) (takeMVar started) (putMVar release ())

outcome :: Messages -> Text -> Text -> Expectation
outcome service key status = void (deliverOutcome service key status Nothing False)

withContext :: Messages -> Text -> (Context -> Expectation) -> Expectation
withContext service key exercise = beginContext service key >>= maybe (expectationFailure "missing context") use
  where use value = exercise value *> finishContext service value

remembered :: Messages -> Text -> Text -> IO ()
remembered service identifier name = withContext service identifier (\value -> knownContext service value name)
