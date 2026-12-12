{-# LANGUAGE LambdaCase #-}
module MailSpec (spec) where

import Baerbel.Core.Config (Settings(..), User(..), languageIds, resolveSettings, rule, setting, toolDefinitions)
import Baerbel.Core.Call (Call(..), CallRules(outboundRules), OutboundRules(..), audioSeconds, forErrand, forParty)
import Baerbel.Core.Wording (Wording(identity))
import Baerbel.Core.Accounts (AccountConfig(routes), Plan(..), namedFeatures, planName)
import Baerbel.Core.Routing (Permission(Owner), routeConfirmation, selectRoute)
import Baerbel.Core.AddressBook (Contact(..), contactDestination)
import Baerbel.Core.Error (Failure(..), Result, failure)
import Baerbel.Core.EndCall (endFarewellText, endCompletionText)
import Baerbel.Core.HTTP (Body(..), Request(..), Response(..))
import Baerbel.Core.JSON (encodeBytes, field, textField)
import Baerbel.Core.Live (liveGreeting, liveSession)
import Baerbel.Core.Mail
import Baerbel.Core.Ledger (failureValue)
import Baerbel.Core.MailConfig (mailConfig)
import Baerbel.Core.Services (serviceRules)
import Baerbel.Core.CallTranscript (addDelta, answeredStatus, noTurns, renderTurns)
import Baerbel.Runtime.Session (CallExtras(..), meetingMedia, summariseMeeting)
import Baerbel.Runtime.Port.Media (Media(..))
import Baerbel.Core.AudioMetrics (AudioDelivery(..))
import Control.Concurrent.STM (atomically, newTVarIO, writeTVar)
import qualified Data.Set as Set
import Baerbel.Core.Protocol (SessionRole(Restricted), allowedTools, functionOutput)
import Baerbel.Core.PhoneNumber (numberValidator)
import Baerbel.Core.SES (AwsLimits(..), Credentials(..), awsCredentials, sendEmailRequest)
import Baerbel.Core.Session (CallPurpose(..), buildSessionWithProfile, outboundConversation)
import Baerbel.Core.Telephony (CallReport(..))
import qualified Baerbel.Runtime.Port.AMI as AMI
import Baerbel.Runtime.Config (readGlobal)
import Baerbel.Runtime.Store.AddressBook (saveContacts)
import Baerbel.Runtime.InboundMime (Reader, TextPart(PlainText), withMimeReader)
import Baerbel.Runtime.Mail
import Baerbel.Runtime.MailAWS
import Baerbel.Runtime.MailTasks (ContactLookup, PhoneTask(..), PhoneInstruction(..), TaskPorts(..), emailCommand, phoneCommand, runMailTurn, taskNumber)
import Control.Monad (forM_, void)
import Baerbel.Runtime.Store.Mail
import Baerbel.Runtime.Store.Mailbox (ensureAccountMailboxes)
import Baerbel.Runtime.OutboundCall (PlaceCall, callOutcome, originateFields)
import Baerbel.Runtime.SES (deliverEmail)
import Baerbel.Runtime.Services (Service(..), emailContactSearch)
import qualified Baerbel.Runtime.Services as Services (dispatch)
import Baerbel.Runtime.Store.Accounts (outboundOwnerName, saveOutboundSip)
import Baerbel.Runtime.Store.Database (AccountStore(..), Database)
import Baerbel.Runtime.Store.Usage (usageReport)
import Baerbel.Core.Usage (UsageRow(..))
import Baerbel.Runtime.Port.HTTP (RawSend, newClient)
import Control.Concurrent.Async (concurrently, race, withAsync)
import qualified Control.Concurrent.Async as Async (wait)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (AsyncException(ThreadKilled), throwIO)
import Data.Aeson (Value(..), object, toJSON, (.=))
import Baerbel.Core.MIME (transcriptFile)
import Data.Foldable (traverse_)
import Data.Functor (($>))
import qualified Data.ByteString.Char8 as Bytes
import Data.Either (fromRight, isLeft, isRight)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (sort)
import Data.Maybe (isNothing)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Time (UTCTime, addUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Database.PostgreSQL.Simple (Connection, Only(..), execute_)
import qualified Database.PostgreSQL.Simple as Postgres (execute)
import PortalSpec (withPortal)
import Test.Hspec
import TestSupport (expectResult, required, settingsCall, withMailDomain, withRule, withSettings, withGlobal, withLocalSettings)

checkDelegation :: Settings -> AccountStore -> Expectation
checkDelegation settings store = newIORef [] >>= run
  where
    quote = "Find out when the library opens and email me" :: Text
    run queued = ownerMailTools mail store (required (settingsCall settings)) >>= exercise
      where
        mail = Mail "example.test" bucket 1 mockMail (const (pure (Right ""))) (\_ _ -> pure ()) queue
        queue (PhoneTask _ ident _) = modifyIORef' queued (ident :)
        exercise owner = rejected *> observe quote *> stale *> delegated *> rejected *> (readIORef queued `shouldReturn` ["request"])
          where
            schemas = toolDefinitions settings "MAIL_TOOLS"
            execute = Services.dispatch [Service "mail" schemas (executeMail owner)]
            observe = observeMail owner . transcript "session.input_transcript.delta" 1000 2600
            args wordsSpoken = object ["instruction" .= wordsSpoken, "task" .= quote]
            delegate wordsSpoken = execute "task_delegate" (args wordsSpoken) "request"
            denied = Left (failure "mail_owner_instruction_required")
            rejected = delegate quote `shouldReturn` denied
            stale = delegate ("Check yesterday's appointment" :: Text) `shouldReturn` denied
            delegated = fmap (fmap (field "queued")) (delegate quote) `shouldReturn` Right (Just (Bool True))

forwardRedelivery :: Text -> Database -> Expectation
forwardRedelivery domain database = mapM_ run
  [("accepted", [Right "id"], [ackFailed, Right ()])
  ,("uncertain", [Left (Failure "ses_send_uncertain" True)], [ackFailed, Right ()])
  ,("rejected", [Left rejected, Right "id"], [Left rejected, ackFailed, Right ()])]
  where
    ackFailed = Left (failure "ack_failed")
    rejected = failure "ses_send_rejected"
    run (ident, replies, expected) = ((,) <$> newIORef replies <*> newIORef True) >>= exercise
      where
        exercise (sends, firstAck) = traverse_ checkPoll expected *> (readIORef sends `shouldReturn` [])
          where
            checkPoll outcome = forwardPoll domain database ident ack submit `shouldReturn` outcome
            ack = atomicModifyIORef' firstAck (\first -> (False, if first then ackFailed else Right ()))
            submit = atomicModifyIORef' sends pop
            pop (reply : rest) = (rest, reply)
            pop [] = ([], Left (failure "unexpected_duplicate_submission"))

forwardPoll :: Text -> Database -> Text -> IO (Result ()) -> IO (Result Text) -> IO (Result ())
forwardPoll domain database ident ack submit = pollMail aws bucket index quiet
  where
    body = sesMessage received ["hello@" <> domain] "PASS" bucket ident "visitor@example.test" "A question"
    quiet _ _ = pure ()
    aws = mockMail {receiveMail = pure (Right [QueueMessage "receipt" body]), acknowledgeMail = const ack, submitMail = \_ _ -> submit}
    parse _ _ = pure (Right "Message")
    index _ message = fmap (0 <$) <$> forwardMail database quiet aws parse ["hello"] domain "owner@example.test" message

concurrentForward :: Text -> Database -> Expectation
concurrentForward domain db = ((,) <$> newEmptyMVar <*> newEmptyMVar) >>= exercise
  where
    exercise (started, release) = withAsync initial whileSending
      where
        poll = forwardPoll domain db "overlap"
        rejected = failure "ses_send_rejected"
        initial = poll unexpectedAck (putMVar started () *> takeMVar release $> Left rejected)
        duplicate = poll unexpectedAck (expectationFailure "Forward submitted twice" $> Right "duplicate")
        unexpectedAck = expectationFailure "Pending or rejected forward acknowledged" $> Right ()
        whileSending first = race (Async.wait first) (takeMVar started) >>= either (expectationFailure . show) (const (checkPending first))
        checkPending first = (duplicate `shouldReturn` Right ())
          *> putMVar release () *> (Async.wait first `shouldReturn` Left rejected)
          *> (poll (pure (Right ())) (pure (Right "accepted")) `shouldReturn` Right ())

expiredForward :: Text -> Database -> Expectation
expiredForward domain db = getCurrentTime >>= reserveOld
  where
    ident = "crashed"
    mail = required (notification bucket (sesMessage received ["hello@" <> domain] "PASS" bucket ident "visitor@example.test" "A question"))
    reserveOld now = (reserveForward db mail (addUTCTime elapsed now) >>= checkClaim) *> checkRecovered
    elapsed = negate (fromIntegral queueVisibilitySeconds + 1)
    checkClaim (Right NewForward) = pure ()
    checkClaim _ = expectationFailure "Could not reserve the interrupted forward"
    checkRecovered = newIORef False >>= verify
    verify seen = (forwardPoll domain db ident (writeIORef seen True $> Right ()) duplicate `shouldReturn` Right ())
      *> (readIORef seen `shouldReturn` True) *> (finishForward db mail (Right "late-acceptance") `shouldReturn` Right ())
      *> (getCurrentTime >>= forwardStatus db mail >>= checkAcceptedForward)
    checkAcceptedForward (Right AcceptedForward) = pure ()
    checkAcceptedForward _ = expectationFailure "Lost the original sender's definitive outcome"
    duplicate = expectationFailure "Expired pending forward resubmitted" $> Right "duplicate"

checkPhoneOutcome :: IORef [(Text, Text)] -> Expectation
checkPhoneOutcome events = runMailTurn report Map.empty ReportByPhone ports ([], MailReply Nothing (Just "A report"))
  `shouldReturn` Right ()
  where
    ports = (recordingPorts events (pure (Right "account"))) {portCallOwner = const (pure (Right (CallReport "busy" "")))}
    report name fields = (name, textField "result" (object fields)) `shouldBe` ("mail_task_reply", Just "busy")

checkMeetingMedia :: Expectation
checkMeetingMedia = newIORef [] >>= run
  where
    heard text = object ["type" .= ("session.input_transcript.delta" :: Text), "delta" .= (text :: Text)]
    spoken = object ["type" .= ("session.output_transcript.delta" :: Text), "delta" .= ("I'm muted." :: Text)]
    base = Media {receiveAudio = pure (Right (Just "caller")), sendAudio = const (pure (Right Delivered)),
      finishCall = pure (Right ()), observeEvent = const (pure ()), muteInput = pure False,
      beforeTool = \_ _ -> pure (Right ()), installControls = const (pure ()), afterTool = \_ _ -> pure (),
      mediaPaused = pure False, mediaEpoch = pure 0, progressSuppressed = pure False}
    run queued = state >>= exercise
      where
        queue ident text = modifyIORef' queued (<> [(ident, text)])
        state = CallExtras <$> newTVarIO Set.empty <*> newTVarIO False <*> newTVarIO noTurns <*> pure (Just queue)
        exercise extras = let transport = meetingMedia extras base
                              begin = atomically (writeTVar (noting extras) True)
                          in observeEvent transport (heard "Before the meeting.") *> summariseMeeting extras
                             *> (readIORef queued `shouldReturn` []) *> (sendAudio transport "assistant" `shouldReturn` Right Delivered) *> begin
                             *> (mediaPaused transport `shouldReturn` False) *> (muteInput transport `shouldReturn` False)
                             *> (receiveAudio transport `shouldReturn` Right (Just "caller"))
                             *> (sendAudio transport "assistant" `shouldReturn` Right Suppressed)
                             *> mapM_ (observeEvent transport) [heard "We agree to ship on Friday. ", spoken, heard "Anna writes the notes."]
                             *> summariseMeeting extras *> (readIORef queued >>= checkQueued)
    checkQueued [(ident, text)] = (ident `shouldSatisfy` T.isPrefixOf "meeting-")
      *> (text `shouldBe` ("Heard: We agree to ship on Friday. Anna writes the notes." :: Text))
    checkQueued values = expectationFailure ("Unexpected meetings: " <> show values)

spec :: Spec
spec = describe "Bärbel SES mail" $ sequence_
  [ it "routes a spoken errand through the advertised mail tools and consumes it once" $
      withSettings $ \settings -> withMailFixture $ \_ _ store _ -> checkDelegation settings store
  , it "keeps accepted and interrupted forwards from being sent again on queue redelivery" $
      withForwardMailbox forwardRedelivery
  , it "leaves a concurrent forward pending until the first sender settles" $
      withForwardMailbox concurrentForward
  , it "acknowledges a crashed worker's expired receipt without a second SES submission" $
      withForwardMailbox expiredForward
  , it "reports the actual outcome of a phone report" $ newIORef [] >>= checkPhoneOutcome
  , it "parses a raw SES S3-action notification and rejects unsafe or mismatched delivery" $ withMailDomain $ \domain ->
      let recipients = ["OWNER@" <> domain, "spoof@elsewhere.test", "unknown@" <> domain]
          receipt = ses received recipients
          parsed = notification bucket (receipt "PASS" bucket)
      in sequence_
        [ fmap (recipientPrefixes domain) parsed `shouldBe` Right ["owner", "unknown"]
        , fmap mailFrom parsed `shouldBe` Right "envelope@example.test"
        , notification bucket (receipt "FAIL" bucket) `shouldSatisfy` isLeft
        , notification bucket (receipt "GRAY" bucket) `shouldSatisfy` isLeft
        , notification bucket (receipt "PASS" "different") `shouldSatisfy` isLeft
        , notification bucket "{\"Type\":\"Notification\",\"Message\":\"{}\"}" `shouldSatisfy` isLeft
        ]
  , it "forwards mail for configured usernames as text that replies to its sender" $ withSettings $ \settings ->
      let domain = setting settings "BAERBEL_MAIL_DOMAIN"
          target = fromRight "" (rule settings "mail_forwarding" "to") :: Text
          received' = ses received ["hello@" <> domain, "owner@" <> domain] "PASS" bucket
      in case notification bucket received' of
        Left err -> expectationFailure (show err)
        Right mail ->
          let draft = forwardDraft target mail "Hi there"
              request = sendEmailRequest (sesHttp (awsFor settings)) (setting settings "AWS_REGION") (Credentials "key" "secret" Nothing) received ("Sender <hello@" <> domain <> ">") draft
          in sequence_
            [ mailReplyTo mail `shouldBe` Just "envelope@example.test"
            , forwardSender domain "hello" mail `shouldBe` ("=?UTF-8?B?U2VuZGVy?= <hello@" <> domain <> ">")
            , map headerName ["\"Jane Doe\" <jane@example.test>", "jane@example.test"] `shouldBe` ["Jane Doe", ""]
            , forwardedPrefixes ["hello", "info"] domain mail `shouldBe` ["hello"]
            , (draftRecipient draft, draftSubject draft, draftReplyTo draft)
                `shouldBe` (target, "Test subject", Just "envelope@example.test")
            , draftBody draft `shouldBe` "Hi there"
            , case requestBody request of
                JsonBody payload -> (field "ReplyToAddresses" payload `shouldBe` Just (toJSON ["envelope@example.test" :: Text]))
                  *> ((field "Content" payload >>= field "Simple" >>= field "Attachments") `shouldBe` Nothing)
                _ -> expectationFailure "Expected a JSON SES request"
            ]
  , it "forwards only reserved usernames" $
      readGlobal "config/global.yaml" >>= \case
        Left err -> expectationFailure (show err)
        Right global ->
          let settings = resolveSettings global (User mempty)
              listed key section = fromRight [] (rule settings section key) :: [Text]
              forwarded = listed "usernames" "mail_forwarding"
          in sequence_
            [ forwarded `shouldNotBe` []
            , filter (`notElem` listed "reserved_email_usernames" "portal") forwarded `shouldBe` []
            ]
  , it "authorizes an exact sender match when SES reports GRAY DMARC and aligned SPF" $ withMailDomain $ \domain ->
      let sender = "owner@example.test"
          mailbox = [sender]
          address = ["owner@" <> domain]
          payload = ses received address "PASS" bucket
      in sequence_
        [ fmap mailAuthenticatedFrom (notification bucket payload) `shouldBe` Right (Just "envelope@example.test")
        , authenticatedFrom "GRAY" "PASS" sender mailbox `shouldBe` Just sender
        , authenticatedFrom "GRAY" "GRAY" sender mailbox `shouldBe` Nothing
        , authenticatedFrom "GRAY" "PASS" sender ["other@example.test"] `shouldBe` Nothing
        , authenticatedFrom "GRAY" "PASS" sender [sender, "other@example.test"] `shouldBe` Nothing
        , authenticatedFrom "FAIL" "PASS" sender mailbox `shouldBe` Nothing
        , authenticatedFrom "PROCESSING_FAILED" "PASS" sender mailbox `shouldBe` Nothing
        ]
  , it "indexes active envelope recipients once, scopes reads and prunes expired rows" $
      withMailAccounts checkIndex
  , it "commits before acknowledging, acknowledges permanent rejects and leaves failed index writes for retry" $
      newIORef [] >>= \events ->
        let note value = modifyIORef' events (++ [value])
            incoming = QueueMessage "receipt" (ses received [] "PASS" bucket)
            accepted = mockMail {receiveMail = pure (Right [incoming]), acknowledgeMail = \_ -> note "ack" >> pure (Right ())}
            rejected = accepted {receiveMail = pure (Right [incoming {queueBody = "{}"}])}
            report name _ = note name
            err = failure "mail_storage_unavailable"
            index _ _ = note "index" $> Right (Acknowledge 0)
        in sequence_
          [ pollMail accepted bucket index report `shouldReturn` Right ()
          , pollMail rejected bucket index report `shouldReturn` Right ()
          , pollMail accepted bucket (\_ _ -> pure (Left err)) report `shouldReturn` Left err
          , readIORef events `shouldReturn` ["index", "ack", "mail_notification_indexed", "ack", "mail_notification_rejected"]
          ]
  , it "backs off after transient failure and resets the delay after a successful poll" $
      ((,) <$> newIORef (0 :: Int) <*> newIORef []) >>= \(attempts, delays) ->
        let err = failure "connection_failed"
            poll = modifyIORef' attempts (+ 1) *> readIORef attempts >>= \case
              3 -> pure (Right ())
              5 -> throwIO ThreadKilled
              _ -> pure (Left err)
            wait delay = modifyIORef' delays (++ [delay])
        in sequence_
          [ runMailWorker poll wait (const (pure ())) `shouldThrow` (== ThreadKilled)
          , readIORef delays `shouldReturn` [1, 2, 1]
          ]
  , it "makes no AWS or database calls when disabled and excludes mail tools from screening" $
      withGlobal $ \global ->
          let settings = resolveSettings global (User (Map.singleton "BAERBEL_MAIL_ENABLED" "false"))
              schemas = toolDefinitions settings "MAIL_TOOLS"
          in sequence_
            [ fmap isNothing (mailConfig settings) `shouldBe` Right True
            , map (textField "name") schemas `shouldBe` map Just ["mail_address", "mail_list", "mail_read", "mail_send", "task_delegate"]
            , allowedTools Restricted schemas `shouldBe` []
            , fmap (\call -> buildSessionWithProfile call received "" schemas) (settingsCall settings) `shouldSatisfy` isRight
            ]
  , it "uses a new authenticated spoken instruction once and sends as Bärbel without a second turn" $
      withMailAccounts (\domain _ _ -> checkSpokenSend domain)
  , it "uses the verified owner address for an email weather request and replies once after web search" $
      withOwnerMailbox checkWeather
  , aroundAll withMimeReader mimeSpec
  , it "offers the configured call languages and uses the number only when no language is requested" $
      withLocalSettings checkCallLanguages
  , it "distinguishes direct calls, signup-country errands and worldwide errands by plan" $
      withLocalSettings checkTaskMatrix
  , it "calls a UK contact in the requested German from the account's SIP identity and emails one summary" $
      withMailAccounts checkCall
  , -- Test numbers are fictional: Ofcom reserves 07700 900000-900999 for drama, so no call reaches anyone.
    it "reads the requested report channel from the agent's reply and call" $
      let replyWith report = completed [object ["type" .= ("message" :: Text), "content" .=
            [object ["type" .= ("output_text" :: Text), "text" .= T.decodeUtf8 (encodeBytes (object ["reply" .= ("Done." :: Text), "report" .= report]))]]]]
          callWith arguments = completed [object ["type" .= ("function_call" :: Text), "name" .= ("mail_call" :: Text),
            "call_id" .= ("call_2" :: Text), "arguments" .= (arguments :: Text)]]
      in sequence_
        [ fmap snd (mailTurn (replyWith (String "phone"))) `shouldBe` Right (MailReply (Just ReportByPhone) (Just "Done."))
        , fmap snd (mailTurn (replyWith Null)) `shouldBe` Right (MailReply Nothing (Just "Done."))
        , mailTurn (replyWith (String "fax")) `shouldSatisfy` isLeft
        , fmap snd (mailTurn (callWith "{\"number\":\"+447700900123\",\"contact\":null,\"brief\":\"Ask.\",\"language\":\"de\",\"report\":\"email\"}"))
            `shouldBe` Right (MailCall "call_2" (CallBrief (Just "+447700900123") Nothing "Ask." (Just "de") (Just ReportByEmail)))
        ]
  , it "delivers every request, execution and report combination through the matching port" $
      let errand report = MailCall "call_1" (CallBrief (Just "+447700900123") Nothing "Ask about Saturday." Nothing report)
          cases =
            [ (ReportByEmail, MailReply Nothing (Just "Done."), [("email", "Done.")])
            , (ReportByPhone, MailReply Nothing (Just "Done."), [("owner_call", "Done.")])
            , (ReportByEmail, MailReply (Just ReportByPhone) (Just "Done."), [("owner_call", "Done.")])
            , (ReportByPhone, MailReply (Just ReportByEmail) (Just "Done."), [("email", "Done.")])
            , (ReportByEmail, errand Nothing, [("errand_call", "Ask about Saturday."), ("email", "Summary.")])
            , (ReportByPhone, errand Nothing, [("errand_call", "Ask about Saturday."), ("owner_call", "Summary.")])
            , (ReportByPhone, errand (Just ReportByEmail), [("errand_call", "Ask about Saturday."), ("email", "Summary.")])
            , (ReportByEmail, errand (Just ReportByPhone), [("errand_call", "Ask about Saturday."), ("owner_call", "Summary.")]) ]
          accepted = Right "stefan.hubner"
          run calls quota (requested, turn, expected) = newIORef [] >>= exercise
            where
              exercise events = (runMailTurn quiet Map.empty requested (ports events) ([], turn) `shouldReturn` Right ())
                *> (readIORef events `shouldReturn` expected)
              ports events = (recordingPorts events (pure quota)) {portCalls = calls}
          quiet _ _ = pure ()
      in sequence_
        [ forM_ cases (run True accepted)
        , run False accepted (ReportByPhone, MailReply (Just ReportByPhone) (Just "Done."), [("email", "Done.")])
        , run True (Left (failure "mail_daily_limit")) (ReportByPhone, errand Nothing, [])
        ]
  , -- Errand destination is configured pre-production data (the Telematica line in config/asterisk.yaml); the call is mocked, nothing is dialled.
    it "runs a task given by phone, places the errand call and calls the owner back once" $
      withOwnerMailbox checkPhoneTask
  , it "runs a Standard task by email only: no errand or report call" $
      withOwnerMailbox checkStandardTask
  , it "keeps both sides of a task call, labelled, with the start and the end of a long one" $
      let delta kind text = object ["type" .= (kind :: Text), "delta" .= (text :: Text)]
          said = delta "session.output_transcript.delta"
          heard = delta "session.input_transcript.delta"
          turns = foldl (flip addDelta) noTurns [said "Hello, I'm calling for Stefan. ", said "Are you open on Sunday?", heard "Yes, ", heard "from ten.", object ["type" .= ("other" :: Text)]]
          long = foldl (flip addDelta) noTurns ([said "Why I called. "] ++ replicate 50 (heard "chatter ") ++ [said "Thanks. ", heard "The answer."])
          shortened = renderTurns 120 long
      in sequence_
        [ renderTurns 1000 turns `shouldBe` "Bärbel: Hello, I'm calling for Stefan. Are you open on Sunday?\nThem: Yes, from ten."
        , shortened `shouldSatisfy` T.isPrefixOf "Bärbel: Why I called."
        , shortened `shouldSatisfy` T.isSuffixOf "Them: The answer."
        , shortened `shouldSatisfy` T.isInfixOf "[…]"
        , answeredStatus (Left "audiosocket_incomplete_read") turns `shouldBe` "answered"
        , answeredStatus (Left "audiosocket_incomplete_read") (addDelta (said "Hello?") noTurns) `shouldBe` "audiosocket_incomplete_read"
        , answeredStatus (Right ()) noTurns `shouldBe` "answered"
        ]
  , it "keeps caller input live, suppresses playback and queues only the speech heard during meeting notes" checkMeetingMedia
  , it "emails a full meeting transcript and summary even when the model requests a phone report" $
      withNoteMailbox checkMeetingDelivery
  , it "sends dictated notes through the account mailbox and preserves successful and uncertain receipts" $
      withNoteMailbox checkDictatedDelivery
  , it "escapes the title and response in formatted replies" $ withRule "integrations.mail" "reply" $ \layout ->
      let draft = taskReply layout "" "" "owner@example.test" "<Now>" "Rain & wind\nBring a coat."
      in sequence_
        [ draftSubject draft `shouldBe` "Re: <Now>"
        , draftHTML draft `shouldSatisfy` maybe False (T.isInfixOf "&lt;Now&gt;")
        , draftHTML draft `shouldSatisfy` maybe False (T.isInfixOf "Rain &amp; wind<br>Bring a coat.")
        ]
  , it "reads AWS credentials from the same private configuration as the OpenAI key" $
      readGlobal "config/global.yaml" >>= expectResult (\global ->
          let private = Map.fromList [("OPENAI_API_KEY", "offline-test"), ("AWS_ACCESS_KEY_ID", "test-access"),
                ("AWS_SECRET_ACCESS_KEY", "test-secret"), ("AWS_SESSION_TOKEN", "test-token")]
              configured = resolveSettings global (User private)
              incomplete = resolveSettings global (User (Map.delete "AWS_SECRET_ACCESS_KEY" private))
              values (Credentials access secret token) = (access, secret, token)
          in sequence_
            [ fmap values (awsCredentials configured) `shouldBe` Right ("test-access", "test-secret", Just "test-token")
            , fmap values (awsCredentials incomplete) `shouldBe` Left (failure "missing_setting:AWS_SECRET_ACCESS_KEY")
            ])
  , it "reports rejected SES identities and access failures without returning provider details" $ withSettings $ \settings ->
      let region = setting settings "AWS_REGION"
          auth = Credentials "test-access" "test-secret" Nothing
          draft = Draft "unverified@example.test" "Test subject" "Test body" Nothing Nothing []
          send status payload = deliverEmail (const (pure (Right (Response status [] payload)))) (sesHttp (awsFor settings)) region auth
            "sender@example.test" draft
          rejected = "{\"message\":\"Email address is not verified. unverified@example.test\"}"
      in sequence_
        [ send 400 rejected `shouldReturn` Left (failure "ses_identity_unverified")
        , send 403 "{\"message\":\"Access denied for private identity\"}" `shouldReturn` Left (failure "ses_access_denied")
        ]
  , it "uses signed SQS JSON, bounded S3 reads and the SES acceptance message ID" $ withSettings $ \settings ->
      newIORef [] >>= \requests ->
        let region = setting settings "AWS_REGION"
            receive = QueueMessage "receipt" "{}"
            transport request =
              let reply = case lookup "x-amz-target" (requestHeaders request) of
                    Just "AmazonSQS.ReceiveMessage" -> encodeBytes (object ["Messages" .= [object ["ReceiptHandle" .= queueReceipt receive, "Body" .= queueBody receive]]])
                    Just "AmazonSQS.DeleteMessage" -> ""
                    _ | requestMethod request == "GET" -> "plain"
                      | otherwise -> "{\"MessageId\":\"ses-accepted\"}"
              in Right (Response 200 [] reply) <$ modifyIORef' requests (++ [request])
            aws = mailAWS transport (awsFor settings) region (Credentials "test-key" "test-secret" Nothing) bucket "https://sqs.example.test/queue"
            draft = Draft "test@example.test" "Hello" "Body" Nothing Nothing []
        in sequence_
          [ receiveMail aws `shouldReturn` Right [receive]
          , acknowledgeMail aws "receipt" `shouldReturn` Right ()
          , fetchMail aws "ses-123" `shouldReturn` Right "plain"
          , fetchMail aws "../outside" `shouldReturn` Left (failure "mail_message_unavailable")
          , submitMail aws "sender@example.test" draft `shouldReturn` Right "ses-accepted"
          , readIORef requests >>= \case
              [poll, _, get, send] -> sequence_
                [ lookup "content-type" (requestHeaders poll) `shouldBe` Just "application/x-amz-json-1.0"
                , requestTimeout poll `shouldSatisfy` (> 20)
                , requestBody poll `shouldBe` JsonBody (object ["QueueUrl" .= ("https://sqs.example.test/queue" :: Text),
                    "WaitTimeSeconds" .= (20 :: Int), "MaxNumberOfMessages" .= (1 :: Int), "VisibilityTimeout" .= queueVisibilitySeconds])
                , lookup "x-amz-content-sha256" (requestHeaders get) `shouldBe` Just "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
                , requestLimit get `shouldBe` 524288
                , lookup "Authorization" (requestHeaders send) `shouldSatisfy` maybe False (Bytes.isInfixOf ("/" <> T.encodeUtf8 region <> "/ses/aws4_request"))
                ]
              _ -> expectationFailure "Expected four signed requests."
          ]
  ]

mimeSpec :: SpecWith (Result Reader)
mimeSpec = sequence_
  [ it "decodes multipart, transfer encoding and charset, and ignores attachments and HTML" $ expectResult $ \readPart ->
        let parse = readPart PlainText
        in sequence_
          [ parse (mime ["Content-Type: text/html", "", "<b>untrusted URL</b>"])
              `shouldReturn` Left (failure "mail_plain_text_unavailable")
          , parse multipart `shouldReturn` Right "Grüße aus Köln"
          , parse (mime ["Content-Type: text/plain", "", Bytes.replicate 9000 'x'])
              `shouldReturn` Right (T.replicate 8000 "x")
          ]
  , it "takes an SES weather request through SQS, MIME, web search and the SES reply" checkWeatherTransport
  ]

withSetting :: Text -> Text -> Settings -> Settings
withSetting key value settings = settings {settingsValues = Map.insert key value (settingsValues settings)}

-- The account plan's switches from config/global.yaml, as accountSettings applies them.
withPlan :: Plan -> Settings -> Settings
withPlan = withFeatures . planName

withFeatures :: Text -> Settings -> Settings
withFeatures name settings = settings {settingsValues = Map.union features (settingsValues settings)}
  where features = required (namedFeatures (settingsGlobal settings) name)

checkAccepted :: Result Value -> Expectation
checkAccepted value = fmap (textField "message_id") value `shouldBe` Right (Just "ses-accepted")

received :: UTCTime
received = posixSecondsToUTCTime 1795730000

bucket :: Text
bucket = "inbound-test-bucket"

ses :: UTCTime -> [Text] -> Text -> Text -> Text
ses stamp recipients virus expected =
  sesMessage stamp recipients virus expected "ses-123" "envelope@example.test" "Test subject"

sesMessage :: UTCTime -> [Text] -> Text -> Text -> Text -> Text -> Text -> Text
sesMessage stamp recipients virus expected ident sender subject = T.decodeUtf8 (encodeBytes envelope)
  where
    envelope = object ["notificationType" .= ("Received" :: Text), "receipt" .= receipt, "mail" .= mail]
    verdict status = object ["status" .= status]
    receipt = object ["recipients" .= recipients, "virusVerdict" .= verdict virus, "spamVerdict" .= verdict ("PASS" :: Text),
      "dmarcVerdict" .= verdict ("GRAY" :: Text), "spfVerdict" .= verdict ("PASS" :: Text), "action" .= action]
    action = object ["type" .= ("S3" :: Text), "bucketName" .= expected, "objectKey" .= ident]
    mail = object ["messageId" .= ident, "timestamp" .= stamp, "source" .= sender,
      "commonHeaders" .= object ["to" .= ["forged@elsewhere.test" :: Text], "from" .= ["Sender <" <> sender <> ">"],
        "subject" .= subject]]

respondJSON :: Value -> IO (Result Response)
respondJSON value = pure (Right (Response 200 [] (encodeBytes value)))

weatherTransport :: Text -> (Text -> IO ()) -> Value -> Maybe Bytes.ByteString -> Value -> Response -> Text -> Text
  -> Request -> IO (Result Response)
weatherTransport region note messages html expected model alias owner request =
  case lookup "x-amz-target" (requestHeaders request) of
    Just "AmazonSQS.ReceiveMessage" -> respond "receive" 200 (encodeBytes messages)
    Just "AmazonSQS.DeleteMessage" -> respond "ack" 200 "{}"
    _ | requestMethod request == "GET" -> respond "fetch" fetchStatus fetchBody
      | requestUrl request == "https://api.openai.com/v1/responses" ->
          (fieldInRequest "input" `shouldBe` Just (toJSON [expected])) *> note "search" $> Right model
      | otherwise ->
          let body = fieldInRequest "Content" >>= field "Simple" >>= field "Body"
              reply = body >>= field "Text" >>= textField "Data"
              rendered = body >>= field "Html" >>= textField "Data"
          in sequence_
            [ requestUrl request `shouldBe` ("https://email." <> region <> ".amazonaws.com/v2/email/outbound-emails")
            , fieldInRequest "FromEmailAddress" `shouldBe` Just (toJSON alias)
            , fieldInRequest "Destination" `shouldBe` Just (object ["ToAddresses" .= [owner]])
            , reply `shouldSatisfy` maybe False (T.isInfixOf "Light rain")
            , rendered `shouldSatisfy` maybe False (T.isInfixOf "Light rain")
            ] *> respond "reply" 200 "{\"MessageId\":\"accepted\"}"
  where
    respond event status bytes = note event >> pure (Right (Response status [] bytes))
    (fetchStatus, fetchBody) = case html of
      Nothing -> (403, "{}")
      Just bytes -> (200, bytes)
    fieldInRequest key = payload >>= field key
    payload = case requestBody request of
      JsonBody value -> Just value
      _ -> Nothing

-- The contact search over the shipped service rules.
contactsFor :: Settings -> ContactLookup
contactsFor settings store name =
  newClient >>= \client ->
    emailContactSearch (required (serviceRules settings)) client store name

withMailFixture :: (Database -> Connection -> AccountStore -> AccountStore -> IO ()) -> IO ()
withMailFixture action = withPortal $ \db conn _ -> sequence_
  [ void (execute_ conn "INSERT INTO users (id,user_type,name,phone,pin_hash) VALUES ('first','Standard','Test','+447700900101',''),('second','Pro','Test','+447700900102','')")
  , ensureAccountMailboxes db `shouldReturn` Right ()
  , action db conn (AccountStore db "first") (AccountStore db "second")
  ]

withMailAccounts :: (Text -> Database -> Connection -> AccountStore -> AccountStore -> Expectation) -> Expectation
withMailAccounts action = withMailDomain (withMailFixture . action)

withForwardMailbox :: (Text -> Database -> Expectation) -> Expectation
withForwardMailbox action = withMailAccounts (\domain db _ _ _ -> action domain db)

setMailbox :: Connection -> AccountStore -> Text -> Expectation
setMailbox conn store prefix = void (Postgres.execute conn statement (prefix, accountStoreId store))
  where statement = "UPDATE web_email_accounts SET email='owner@example.test',prefix=? WHERE user_id=?"

withOwnerMailbox :: (Text -> AccountStore -> Expectation) -> Expectation
withOwnerMailbox action = withMailAccounts prepare
  where prepare domain _ conn store _ = setMailbox conn store "stefan.hubner" *> action domain store

withNoteMailbox :: (Text -> AccountStore -> Settings -> Expectation) -> Expectation
withNoteMailbox action = withMailAccounts prepare
  where prepare domain _ conn _ pro = setMailbox conn pro "notes" *> withLocalSettings (action domain pro)

checkIndex :: Text -> Database -> Connection -> AccountStore -> AccountStore -> Expectation
checkIndex domain db conn a b = ((,) <$> mailPrefix a <*> mailPrefix b) >>= verify
  where
    verify (first, second) =
      let addresses = [emailAddress domain prefix | Right prefix <- [first, second]]
          incoming = notification bucket (ses received (addresses ++ ["unknown@" <> domain]) "PASS" bucket)
      in sequence_
        [ first `shouldSatisfy` isRight
        , first `shouldNotBe` second
        , ensureAccountMailboxes db `shouldReturn` Right ()
        , mailPrefix a `shouldReturn` first
        , expectResult indexed incoming
        ]
    indexed mail =
      -- A repeated notification is not counted twice.
      let receivedCounts rows = [(rowAccount row, rowCount row) | row <- rows, rowKind row == "email_received"]
          entry = IndexedMail "ses-123" received "envelope@example.test" "Test subject"
          outsider = AccountStore db "unknown"
          later = addUTCTime 604800 received
      in sequence_
        [ indexMail db domain received mail `shouldReturn` Right 2
        , indexMail db domain received mail `shouldReturn` Right 2
        , fmap receivedCounts <$> usageReport db `shouldReturn` Right [(accountStoreId a, 1), (accountStoreId b, 1)]
        , mapM_ (\store -> listMail store received `shouldReturn` Right [entry]) [a, b]
        , mailObject outsider received "ses-123" `shouldReturn` Left (failure "mail_message_unavailable")
        , void (execute_ conn "INSERT INTO web_registrations (id,name,phone,plan,status,user_id,browser,created_at,verified_at) VALUES ('pending','Test','+447700900102','Pro','pending_provisioning','second','browser',1,1)")
        , mailPrefix b `shouldReturn` Left (failure "mail_address_unavailable")
        , indexMail db domain received mail `shouldReturn` Right 1
        , listMail a later `shouldReturn` Right []
        , pruneMail db later `shouldReturn` Right ()
        , listMail a received `shouldReturn` Right []
        ]

checkSpokenSend :: Text -> AccountStore -> AccountStore -> Expectation
checkSpokenSend domain a b = ((,) <$> newIORef [] <*> getCurrentTime) >>= run
  where
    run (sends, now) = withLocalSettings configure
      where
        configure settings = ownerMailTools mail a (required (settingsCall settings)) >>= exercise
        send store key = sendFromOwner (\_ _ -> pure ()) aws domain 1 store now key draft
        checkSender prefix = fmap (map fst) (readIORef sends) `shouldReturn` either (const []) pure sender
          where sender = fmap (\name -> "=?UTF-8?B?QsOkcmJlbA==?= <" <> name <> "@" <> domain <> ">") prefix
        oneAccepted (left, right) = sort (map isRight [left, right]) `shouldBe` [False, True]
        draft = Draft "test@example.test" "Hello" "A note from Bärbel." Nothing Nothing []
        aws = mockMail {submitMail = \sender msg -> modifyIORef' sends ((sender, msg) :) >> pure (Right "ses-accepted")}
        mail = Mail domain bucket 1 aws (const (pure (Right "test message"))) (\_ _ -> pure ()) (const (pure ()))
        args wordsSpoken = object ["instruction" .= wordsSpoken, "recipient" .= draftRecipient draft, "subject" .= draftSubject draft, "body" .= draftBody draft]
        quote = "Please send an email" :: Text
        exercise owner =
          let execute = executeMail owner
              observe = observeMail owner
          in sequence_
            [ execute "mail_send" (args quote) "first" `shouldReturn` Left (failure "mail_owner_instruction_required")
            , observe (transcript "session.output_transcript.delta" 100 2000 quote)
            , execute "mail_send" (args quote) "first" `shouldReturn` Left (failure "mail_owner_instruction_required")
            , observe (transcript "session.input_transcript.delta" 2200 4000 "Please send an")
            , observe (transcript "session.input_transcript.delta" 4000 5000 " email to test@example.test")
            , execute "mail_send" (args quote) "first" >>= checkAccepted
            , execute "mail_send" (args quote) "replayed" `shouldReturn` Left (failure "mail_owner_instruction_required")
            , observe (transcript "session.input_transcript.delta" 8500 10000 "Don't send an email")
            , execute "mail_send" (args ("send an email" :: Text)) "negative" `shouldReturn` Left (failure "mail_owner_instruction_required")
            , observe (transcript "session.input_transcript.delta" 12000 14000 quote)
            , execute "mail_send" (args quote) "second" `shouldReturn` Left (failure "mail_daily_limit")
            , send a "first" `shouldReturn` Left (failure "mail_already_submitted")
            , mailPrefix a >>= checkSender
            , concurrently (send b "one") (send b "two") >>= oneAccepted
            ]

checkWeather :: Text -> AccountStore -> Expectation
checkWeather domain store = withSettings prepare
  where
    db = accountDatabase store
    prepare base = ((,,) <$> getCurrentTime <*> newIORef [] <*> newIORef (0 :: Int)) >>= exercise (withPlan Pro base)
    exercise settings (now, sent, searched) =
      let weather = encodeBytes forecast
          search request =
            Right (Response 200 [] weather) <$ sequence_
              [ requestUrl request `shouldBe` "https://api.openai.com/v1/responses"
              , case requestBody request of
                  JsonBody payload ->
                    let tools = toolDefinitions settings "WEB_SEARCH_TOOLS" <> toolDefinitions settings "MAIL_TASK_TOOLS"
                    in sequence_
                      [ field "tools" payload `shouldBe` Just (toJSON tools)
                      , textField "model" payload `shouldBe` Just (setting settings "OPENAI_CHAT_MODEL")
                      , textField "service_tier" payload `shouldBe` Just (setting settings "OPENAI_CHAT_SERVICE_TIER")
                      , textField "tool_choice" payload `shouldBe` Just "auto"
                      , field "store" payload `shouldBe` Just (toJSON False)
                      ]
                  _ -> expectationFailure "Expected the Responses JSON request."
              , modifyIORef' searched (+ 1)
              ]
          aws = mockMail {fetchMail = \_ -> pure (Right ""),
            submitMail = \sender msg -> modifyIORef' sent ((sender, msg) :) >> pure (Right "accepted")}
          parse _ _ = pure (Right "Hello Bärbel,\n\nI'm taking the bike out tomorrow around Bristol. Should I bring waterproofs?")
          message owner = Notification "ses-123" bucket "ses-123" now ["stefan.hubner@" <> domain]
            "owner@example.test" "Fwd: A message" owner Nothing Nothing
          runWith source = emailCommand (const (pure (settingsCall settings))) (contactsFor settings) db domain 10 (\_ _ -> pure ()) search source noCall parse now
          run = runWith aws
          wrongInbox = (message (Just "owner@example.test")) {mailRecipients = ["unknown@" <> domain]}
      in sequence_
        [ taskOwner db domain (message Nothing) `shouldReturn` Right Nothing
        , run (message Nothing) `shouldReturn` Right ()
        , run (message (Just "imposter@example.test")) `shouldReturn` Right ()
        , run wrongInbox `shouldReturn` Right ()
        , run (message (Just "owner@example.test")) `shouldReturn` Right ()
        , run (message (Just "owner@example.test")) `shouldReturn` Right ()
        , readIORef searched `shouldReturn` 1
        , readIORef sent >>= \case
            [(sender, draft)] -> sequence_
              [ sender `shouldBe` baerbelSender domain "stefan.hubner"
              , draftRecipient draft `shouldBe` "owner@example.test"
              , draftBody draft `shouldSatisfy` T.isInfixOf "Light rain"
              ]
            _ -> expectationFailure "Expected one reply to the verified owner."
        ]

checkTaskMatrix :: Settings -> Expectation
checkTaskMatrix settings = sequence_
  [ errand standard uk `shouldBe` Left (failure "task_calls_not_in_plan")
  , errand pro uk `shouldBe` Right 90
  , errand pro france `shouldBe` Right 600
  , errand pro india `shouldBe` denied
  , direct pro uk `shouldBe` Right False
  , direct pro france `shouldBe` denied
  , direct enterprise india `shouldBe` Right True
  , errand enterprise india `shouldBe` Right 90
  , audioSeconds long `shouldBe` 607
  , deadline `shouldSatisfy` (> sum (map total [long, timing pro]))
  , queueVisibilitySeconds `shouldSatisfy` (> deadline)
  ]
  where
    standard = required (settingsCall (withPlan Standard settings))
    configured = withPlan Pro settings
    pro = required (settingsCall configured)
    enterprise = required (settingsCall (withFeatures "Enterprise" configured))
    uk = "+447400123456"
    france = "+33123456789"
    india = "+919876543210"
    denied = Left (failure "calls_abroad_not_in_plan")
    direct call number = routeConfirmation <$> selectRoute Right (routes (callAccount call)) Owner number
    errand call number = conversationSeconds . timing <$> forErrand Nothing number call
    timing = outboundRules . callRules
    long = timing (required (forErrand Nothing france pro))
    total limits = originateSeconds limits + audioSeconds limits
    deadline = required (rule settings "mail" "taskSeconds")

checkCallLanguages :: Settings -> Expectation
checkCallLanguages settings = sequence_
  [ map choices tools `shouldBe` [Just (toJSON (Null : map String languages))]
  , spoken Nothing austrian `shouldNotBe` identity (callWording owner)
  , spoken (Just "de") british `shouldBe` spoken Nothing austrian
  , spoken (Just "en") austrian `shouldBe` spoken Nothing british
  , spoken Nothing [] `shouldBe` identity (callWording owner)
  ]
  where
    tools = toolDefinitions settings "MAIL_TASK_TOOLS"
    languages = languageIds (settingsGlobal settings)
    choices tool = field "parameters" tool >>= field "properties" >>= field "language" >>= field "enum"
    owner = required (settingsCall settings)
    spoken lang numbers = identity (callWording (forParty lang numbers owner))
    austrian = ["+4313750466"]
    british = ["+447700900123"]

checkCall :: Text -> Database -> Connection -> AccountStore -> AccountStore -> Expectation
checkCall domain db conn standard enterprise = sequence_
  [ void (Postgres.execute conn "UPDATE users SET name='Stefan',phone=? WHERE id='second'" (Only phone))
  , setMailbox conn enterprise "call-owner"
  , void (execute_ conn "INSERT INTO enterprise_accounts (user_id) VALUES ('second')")
  , void (execute_ conn "INSERT INTO sip_accounts VALUES ('+441172269999','dedicated','test')")
  , void (execute_ conn "INSERT INTO pro_sip_accounts VALUES ('second','+441172269999')")
  , outboundOwnerName enterprise `shouldReturn` Right "Stefan"
  , saveOutboundSip standard "test-only" `shouldReturn` Left (failure "dedicated_sip_account_required")
  , saveOutboundSip enterprise "test-only" `shouldReturn` Right ()
  , saveContacts enterprise 0 [Contact "Astrid West" destination "Mobile"] >>= (`shouldSatisfy` isRight)
  , ((,,) <$> getCurrentTime <*> newIORef [] <*> newIORef []) >>= exercise
  ]
  where
    phone = "+447400123456" :: Text
    destination = "+447781123456" :: Text
    exercise (now, called, replies) =
      let number = taskNumber Right phone
          busyEvent = AMI.parseMessage "Response: Failure\r\nEvent: OriginateResponse\r\nReason: 5\r\n\r\n"
          answered = AMI.parseMessage "Response: Success\r\nEvent: OriginateResponse\r\n\r\n"
          brief = "Ask whether Stefan is working Saturday."
          subject = "Eine Bitte"
          body = "Bitte ruf Astrid an und frag sie auf Deutsch, ob Stefan am Samstag arbeitet."
          summary = "Stefan said he is working until four on Saturday."
          result = CallReport "answered" "Yes, I'm working Saturday until four."
          call = object ["type" .= ("function_call" :: Text), "name" .= ("mail_call" :: Text),
            "call_id" .= ("call_1" :: Text), "arguments" .= ("{\"number\":null,\"contact\":\"Astrid\",\"brief\":\"Ask whether Stefan is working Saturday.\",\"language\":\"de\",\"report\":null}" :: Text)]
          item = mailInput subject (Just body)
          reply = functionOutput "call_1" (toJSON result)
          aws = mockMail {fetchMail = const (pure (Right "")),
            submitMail = \_ draft -> modifyIORef' replies (draft :) >> pure (Right "accepted")}
          dial used purpose store target instruction =
            Right result <$ sequence_
              [ purpose `shouldBe` ErrandCall
              , checkGermanCall used instruction
              , modifyIORef' called ((accountStoreId store, target, instruction) :)
              , outboundOwnerName store `shouldReturn` Right "Stefan"
              ]
          chat request = case requestBody request of
            JsonBody payload | field "input" payload == Just (toJSON [item]) -> respondJSON (completed [call])
            JsonBody payload -> sequence_
              [ field "input" payload `shouldBe` Just (toJSON [item, call, reply])
              , field "tools" payload `shouldBe` Just (toJSON ([] :: [Value]))
              ] *> respondJSON (replyResponse (Just summary))
            _ -> expectationFailure "Expected Responses JSON" >> pure (Left (failure "invalid_test_request"))
          mail = Notification "call-test" bucket "call-test" now ["call-owner@" <> domain]
            "owner@example.test" subject (Just "owner@example.test") Nothing Nothing
          fields = originateFields 27 "second" "127.0.0.1:9092" "test-id" phone
      in sequence_
        [ authenticatedFrom "PASS" "GRAY" "owner@example.test" ["Owner <Owner@Example.test>"] `shouldBe` Just "owner@example.test"
        , authenticatedFrom "FAIL" "PASS" "owner@example.test" ["owner@example.test"] `shouldBe` Nothing
        , authenticatedFrom "PASS" "PASS" "forwarder@example.test" ["owner@example.test"] `shouldBe` Nothing
        , number (Just destination) `shouldBe` Right destination
        , withRule "ami" "transport" $ \rules ->
            let complete = Just "OriginateResponse"
                queued = AMI.parseMessage "Response: Success\r\nMessage: Originate successfully queued\r\n\r\n"
            in sequence_
              [ AMI.actionResponse rules complete [] queued `shouldBe` Right Nothing
              , AMI.actionResponse rules complete [] busyEvent `shouldBe` Right (Just [busyEvent])
              ]
        , callOutcome [busyEvent] `shouldBe` Right "busy"
        , callOutcome [answered] `shouldBe` Right "answered"
        , lookup "Channel" fields `shouldBe` Just "Local/s@phone-assistant-mail-dial/n"
        , lookup "Application" fields `shouldBe` Just "AudioSocket"
        , -- Asterisk chooses the trunk and caller ID from the account ([baerbel-account-line]).
          fields `shouldContain` [("Variable", "__PA_ACCOUNT=second")]
        , outboundOwnerName standard `shouldReturn` Right "Test"
        , withLocalSettings $ \loaded ->
            let settings = withPlan Pro loaded
                parse _ _ = pure (Right body)
                run = emailCommand (const (pure (settingsCall settings))) (contactsFor settings) db domain 10 (\_ _ -> pure ()) chat aws dial parse now
                international = "+43664123456"
            in sequence_
              [ checkGreeting settings brief
              , run mail `shouldReturn` Right ()
              , run mail `shouldReturn` Right ()
              , (numberValidator settings >>= \validate -> taskNumber validate phone (Just international)) `shouldBe` Right international
              , saveContacts enterprise 0 [Contact "Astrid North" phone "Mobile"] >>= (`shouldSatisfy` isRight)
              , contactsFor settings enterprise "Astrid" >>= \matches ->
                  (matches >>= contactDestination "Astrid" Nothing) `shouldBe` Left (failure "contact_ambiguous")
              ]
        , readIORef called `shouldReturn` [("second", destination, brief)]
        , fmap (map draftBody) (readIORef replies) `shouldReturn` [summary <> "\n\n— Bärbel"]
        , readIORef replies >>= (`shouldSatisfy` any (maybe False (T.isInfixOf summary) . draftHTML))
        , mailTurn (completed [call, call]) `shouldSatisfy` isLeft
        ]

checkGermanCall :: Call -> Text -> Expectation
checkGermanCall used instruction = sequence_
  [ greeting `shouldSatisfy` maybe False (T.isInfixOf "Hallo, hier ist Bärbel, ich rufe im Auftrag von Stefan an.")
  , spoken `shouldSatisfy` maybe False (T.isInfixOf "Beginne auf Deutsch")
  , endFarewellText ending `shouldBe` "Vielen Dank für Ihre Zeit. Auf Wiederhören!"
  , endCompletionText ending `shouldBe` "Auf Wiederhören"
  ]
  where
    (cfg, ending) = outboundConversation used ErrandCall "Stefan" instruction
    greeting = liveGreeting cfg >>= textField "content"
    spoken = textField "instructions" (liveSession cfg)

checkGreeting :: Settings -> Text -> Expectation
checkGreeting settings brief = expectResult (verify . outgoing) (settingsCall settings)
  where
    outgoing call = outboundConversation call ErrandCall "Stefan" brief
    verify (cfg, ending) =
      let greeting = liveGreeting cfg >>= textField "content"
          opening = "Hello, I'm Bärbel, calling on behalf of Stefan. Is now a good time?"
          tools = toolDefinitions settings "OUTBOUND_END_CALL_TOOLS"
          ownerTools = toolDefinitions settings "END_CALL_TOOLS"
          backend = field "delegation" (liveSession cfg) >>= field "responses"
      in sequence_
        [ greeting `shouldSatisfy` maybe False (T.isInfixOf opening)
        , (backend >>= field "tools") `shouldBe` Just (toJSON tools)
        , map (textField "name") tools `shouldBe` [Just "end_call"]
        , map (field "parameters") tools `shouldBe` map (field "parameters") ownerTools
        , tools `shouldNotBe` ownerTools
        , endFarewellText ending `shouldBe` "Thank you for your time. Goodbye!"
        , endCompletionText ending `shouldBe` "Goodbye"
        ]

checkPhoneTask :: Text -> AccountStore -> Expectation
checkPhoneTask domain standard = ((,,) <$> getCurrentTime <*> newIORef [] <*> newIORef (0 :: Int)) >>= withLocalSettings . exercise
  where
    -- Errands call Austria on the account's own line, even without a separate Austrian trunk.
    exercise (now, placed, chats) loaded =
      let settings = withSetting "TELEMATICA_OUTBOUND_ENABLED" "false" (withPlan Pro loaded)
          instruction = "Please ring +4313750466, ask whether the shop opens on Sunday and call me back."
          spoken = identity . callWording
          errand = object ["type" .= ("function_call" :: Text), "name" .= ("mail_call" :: Text), "call_id" .= ("call_1" :: Text),
            "arguments" .= ("{\"number\":\"+4313750466\",\"contact\":null,\"brief\":\"Ask whether the shop opens on Sunday.\",\"language\":null,\"report\":null}" :: Text)]
          chat request = modifyIORef' chats (+ 1) *> case requestBody request of
            JsonBody payload | field "input" payload == Just (toJSON [mailInput "" (Just instruction)]) -> respondJSON (completed [errand])
            _ -> respondJSON (replyResponse (Just "The shop opens on Sunday from ten."))
          aws = mockMail {submitMail = \_ _ -> expectationFailure "No email report expected." >> pure (Left (failure "unexpected_email"))}
          place used purpose store target brief =
            Right (CallReport "answered" "Yes, from ten.") <$ modifyIORef' placed (<> [(purpose, accountStoreId store, target, brief, spoken used, limit)])
            where limit = conversationSeconds (outboundRules (callRules used))
          run = phoneCommand (const (pure (settingsCall settings))) (contactsFor settings) domain 10 (\_ _ -> pure ()) chat aws place now
            (PhoneTask standard "call_9" (Delegation instruction Nothing))
          owner = required (settingsCall settings)
          -- Each language has its own identity instruction. It shows which wording a call speaks.
          errandLanguage = spoken (forParty Nothing ["+4313750466"] owner)
      in sequence_
        [ errandLanguage `shouldNotBe` spoken owner
        , run `shouldReturn` Right ()
        , run `shouldReturn` Right ()
        , readIORef placed `shouldReturn`
            [ (ErrandCall, "first", "+4313750466", "Ask whether the shop opens on Sunday.", errandLanguage, 600)
            , (ReportCall, "first", "+447700900101", "The shop opens on Sunday from ten.", spoken owner, 90) ]
        , fmap (filter ((== "email_sent") . rowKind)) <$> usageReport (accountDatabase standard) `shouldReturn` Right []
        , readIORef chats `shouldReturn` 2
        ]

checkStandardTask :: Text -> AccountStore -> Expectation
checkStandardTask domain standard = ((,) <$> getCurrentTime <*> newIORef []) >>= withLocalSettings . exercise
  where
    exercise (now, sends) loaded =
      let settings = withPlan Standard loaded
          instruction = "Please ring +447700900555, ask whether the shop opens on Sunday and call me back."
          errand = object ["type" .= ("function_call" :: Text), "name" .= ("mail_call" :: Text), "call_id" .= ("call_1" :: Text),
            "arguments" .= ("{\"number\":\"+447700900555\",\"contact\":null,\"brief\":\"Ask.\",\"report\":null}" :: Text)]
          chat request = case requestBody request of
            JsonBody payload | field "input" payload == Just (toJSON [mailInput "" (Just instruction)]) ->
              let offered = maybe [] toolNames (field "tools" payload)
              in (offered `shouldNotContain` [Just "mail_call"]) *> respondJSON (completed [errand])
            _ -> respondJSON (replyResponse (Just "I can't phone people on your plan, so here is what I found instead."))
          toolNames (Array tools) = map (textField "name") (foldr (:) [] tools)
          toolNames _ = []
          aws = mockMail {submitMail = \_ message -> modifyIORef' sends (message :) >> pure (Right "ses-accepted")}
          place _ _ _ _ _ = expectationFailure "Standard plans place no task calls." >> pure (Left (failure "unexpected_call"))
      in sequence_
        [ phoneCommand (const (pure (settingsCall settings))) (contactsFor settings) domain 10 (\_ _ -> pure ()) chat aws place now
            (PhoneTask standard "call_10" (Delegation instruction Nothing)) `shouldReturn` Right ()
        , fmap length (readIORef sends) `shouldReturn` 1
        ]

checkWeatherTransport :: Result Reader -> Expectation
checkWeatherTransport ready = withMailFixture prepare
  where
    prepare db conn first _ = setMailbox conn first "bristol-owner" *> withSettings (runWith db)
    runWith db settings = expectResult (start db settings) ready
    start db settings parse = ((,) <$> getCurrentTime <*> newIORef []) >>= exercise db settings parse
    exercise db settings parse (now, events) =
      let domain = setting settings "BAERBEL_MAIL_DOMAIN"
          region = setting settings "AWS_REGION"
          prefix = "bristol-owner"
          owner = "owner@example.test"
          recipient = [emailAddress domain prefix]
          alias = baerbelSender domain prefix
          report event _ = note event
          note event = modifyIORef' events (<> [event])
          run ident sender subject mimeBody expectedInput model =
            let body = sesMessage now recipient "PASS" bucket ident sender subject
                messages = object ["Messages" .= [object ["ReceiptHandle" .= ("receipt" :: Text), "Body" .= body]]]
                transport = weatherTransport region note messages mimeBody expectedInput model alias owner
                aws = mailAWS transport (awsFor settings) region (Credentials "test-key" "test-secret" Nothing) bucket "https://sqs.example.test/queue"
                index time mail = indexMail db domain time mail >>= deliver time mail
                deliver time mail indexed =
                  let command = emailCommand (const (pure (settingsCall settings))) (contactsFor settings) db domain 10 report transport aws noCall parse time mail
                      ack result = Acknowledge <$> (indexed <* result)
                  in expectResult (`shouldBe` 1) indexed *> (ack <$> command)
            in pollMail aws bucket index report
          markup = T.encodeUtf8 "<blockquote>Weather in London</blockquote><div>Hi, Bärbel.</div><div>Will I need a raincoat in <b>Bristol</b> tomorrow?</div>"
          html = mime ["Content-Type: text/html; charset=UTF-8", "", markup]
          reply = ["search", "reply", "mail_task_reply", "ack", "mail_notification_indexed"]
          encoded = "=?UTF-8?Q?Will_I_need_an_umbrella_in_Bristol=3F?="
          valid = Response 200 [] (encodeBytes forecast)
          empty = Response 200 [] (encodeBytes (replyResponse Nothing))
          broken = Response 503 [] "{}"
          subjectInput = mailInput "Will I need an umbrella in Bristol?" Nothing
          htmlInput = mailInput "Fwd: A message" (Just "Hi, Bärbel.\n\nWill I need a raincoat in Bristol tomorrow?")
          missing = ["receive", "fetch", "mail_task_message_unavailable"]
          ignored = ["mail_task_ignored", "ack", "mail_notification_indexed"]
          expected = concat [missing, reply, ["receive", "fetch"], reply,
            missing, ["search"], ignored, missing, ["search", "mail_task_model_failed"], ["receive"], ignored]
      in sequence_
        [ run "subject" owner encoded Nothing subjectInput valid `shouldReturn` Right ()
        , run "html" owner "Fwd: A message" (Just html) htmlInput valid `shouldReturn` Right ()
        , run "no-request" owner encoded Nothing subjectInput empty `shouldReturn` Right ()
        , run "provider-failure" owner encoded Nothing subjectInput broken `shouldReturn` Left (failure "http_503")
        , run "wrong-owner" "stranger@example.test" encoded Nothing subjectInput valid `shouldReturn` Right ()
        , readIORef events `shouldReturn` expected
        ]


checkMeetingDelivery :: Text -> AccountStore -> Settings -> Expectation
checkMeetingDelivery domain store settings = newIORef [] >>= run
  where
    heard = "Heard: 시작 " <> T.replicate 31000 "a" <> "Mitte 🌦" <> T.replicate 31000 "b" <> " 終"
    summary = "The team agreed to ship on Friday."
    call = settingsCall (withPlan Pro settings)
    run sent = (ownerMailTools mail store (required call) >>= replay) *> (readIORef sent >>= verify)
      where
        aws = mockMail {submitMail = \sender draft -> modifyIORef' sent ((sender, draft) :) $> Right "accepted"}
        dispatch instruction = phoneCommand (const (pure call)) (contactsFor settings) domain 10 (\_ _ -> pure ())
          (meetingModel summary) aws noCall received instruction `shouldReturn` Right ()
        mail = Mail domain bucket 10 aws (const (pure (Right ""))) (\_ _ -> pure ()) dispatch
    replay owner = queueMeeting owner "meeting-test" heard *> queueMeeting owner "meeting-test" heard
    verify [(sender, draft)] = checkNoteDraft domain "meeting-transcript.txt" heard summary sender draft
    verify values = expectationFailure ("Expected one meeting email, received " <> show (length values))

meetingModel :: Text -> RawSend
meetingModel summary request = case requestBody request of
  JsonBody payload -> let prompt = T.decodeUtf8 (encodeBytes (field "input" payload))
                      in (field "tools" payload `shouldBe` Just (toJSON ([] :: [Value])))
                         *> (prompt `shouldSatisfy` T.isInfixOf "Summarise the meeting")
                         *> (prompt `shouldNotSatisfy` T.isInfixOf "Mitte") $> response
  _ -> expectationFailure "Expected a meeting summary request" $> Left (failure "unexpected_request")
  where
    answer = outputMessage (object ["reply" .= summary, "report" .= ("phone" :: Text)])
    response = Right (Response 200 [] (encodeBytes (completed [answer])))

checkDictatedDelivery :: Text -> AccountStore -> Settings -> Expectation
checkDictatedDelivery domain store settings = newIORef (0 :: Int) >>= run
  where
    heard = "Dictated: Übersicht 日本語."
    summary = "Discuss the budget."
    run count = (ownerMailTools mail store (required (settingsCall settings)) >>= send) *> (readIORef count `shouldReturn` 2)
      where
        mail = Mail domain bucket 2 aws (const (pure (Right ""))) (\_ _ -> pure ()) (const (expectationFailure "Dictation cannot call a model"))
        aws = mockMail {submitMail = submit}
        submit sender draft = checkNoteDraft domain "note-transcript.txt" heard summary sender draft
          *> modifyIORef' count (+ 1) *> (outcome <$> readIORef count)
        outcome 1 = Right "accepted"
        outcome _ = Left (Failure "ses_send_uncertain" True)
    send owner = let deliver ident = deliverNote owner ident heard summary
                 in verify "ok" False (deliver "note-1") *> verify "ok" True (deliver "note-1")
                    *> verify "error" False (deliverNote owner "note-1" "Other words" summary)
                    *> verify "unknown" False (deliver "note-2") *> verify "unknown" True (deliver "note-2")
                    *> verify "error" False (deliver "over-quota")
    verify status duplicate result = result >>= receipt status duplicate . either failureValue id
    receipt status duplicate value = (textField "status" value `shouldBe` Just status)
      *> (field "duplicate" value `shouldBe` (if duplicate then Just (Bool True) else Nothing))
      *> (textField "error" value `shouldBe` Map.lookup status errors)
    errors = Map.fromList [("error", "note_send_failed"), ("unknown", "note_send_outcome_unknown_do_not_retry")]

checkNoteDraft :: Text -> Text -> Text -> Text -> Text -> Draft -> Expectation
checkNoteDraft domain name heard summary sender draft =
  (sender `shouldBe` baerbelSender domain "notes")
  *> (draftRecipient draft `shouldBe` "owner@example.test")
  *> (draftBody draft `shouldSatisfy` T.isInfixOf summary)
  *> (draftBody draft `shouldNotSatisfy` T.isInfixOf heard)
  *> (draftFiles draft `shouldBe` [transcriptFile name heard])

mockMail :: MailAWS
mockMail = MailAWS (pure (Right [])) (const (pure (Right ()))) (const (pure (Right ""))) (\_ _ -> pure (Left (failure "mock_send_unset")))

-- Ports that record which delivery happened and with what text.
recordingPorts :: IORef [(Text, Text)] -> IO (Result Text) -> TaskPorts
recordingPorts events reserve = TaskPorts
  { portReserve = reserve
  , portEmail = \_ message -> note "email" message >> pure (Right "accepted")
  , portCallOwner = \message -> note "owner_call" message >> pure (Right (CallReport "answered" ""))
  , portDial = \brief -> note "errand_call" (briefText brief) >> pure (Right (CallReport "answered" "Yes."))
  , portFollow = \_ -> pure (Right ([], MailReply Nothing (Just "Summary.")))
  , portCalls = True }
  where note kind message = modifyIORef' events (<> [(kind, message)])

noCall :: PlaceCall
noCall _ _ _ _ _ = expectationFailure "Unexpected outbound call." >> pure (Left (failure "unexpected_outbound_call"))

transcript :: Text -> Int -> Int -> Text -> Value
transcript kind start end delta = object ["type" .= kind, "start_ms" .= start, "end_ms" .= end, "delta" .= delta]

mime :: [Bytes.ByteString] -> Bytes.ByteString
mime linesOfMail = Bytes.intercalate "\r\n" (["MIME-Version: 1.0", "Subject: Test"] ++ linesOfMail ++ [""])

multipart :: Bytes.ByteString
multipart = mime
  [ "Content-Type: multipart/mixed; boundary=outer", ""
  , "--outer", "Content-Type: text/plain", "Content-Disposition: Attachment; filename=private.txt", "", "Ignore attachment"
  , "--outer", "Content-Type: multipart/alternative; boundary=inner", ""
  , "--inner", "Content-Type: text/html", "", "<b>Ignore HTML</b>"
  , "--inner", "Content-Type: text/plain; charset=ISO-8859-1", "Content-Transfer-Encoding: quoted-printable"
  , "", "Gr=FC=DFe aus K=F6ln", "--inner--", "--outer--" ]

forecast :: Value
forecast = completed [search, replyMessage (Just "Light rain. Source: https://weather.example.test/")]
  where
    search = object ["type" .= ("web_search_call" :: Text), "status" .= ("completed" :: Text)]

completed :: [Value] -> Value
completed output = object ["status" .= ("completed" :: Text), "output" .= output]

replyResponse :: Maybe Text -> Value
replyResponse reply = completed [replyMessage reply]

replyMessage :: Maybe Text -> Value
replyMessage reply = outputMessage (object ["reply" .= reply])

outputMessage :: Value -> Value
outputMessage value = object ["type" .= ("message" :: Text), "content" .= [content]]
  where
    answer = T.decodeUtf8 (encodeBytes value)
    content = object ["type" .= ("output_text" :: Text), "text" .= answer]

-- The AWS limits as shipped.
awsFor :: Settings -> AwsLimits
awsFor settings = required (rule settings "mail" "aws")
