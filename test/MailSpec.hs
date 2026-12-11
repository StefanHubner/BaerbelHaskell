module MailSpec (spec) where

import Baerbel.Core.Config (Settings(..), User(..), resolveSettings, rule, setting, toolDefinitions)
import Baerbel.Core.Call (Call(..), forParty)
import Baerbel.Core.Wording (Wording(identity))
import Baerbel.Core.Accounts (Plan(..), planFeatures)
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
import Baerbel.Runtime.Config (loadGlobal, loadSettings, readGlobal)
import Baerbel.Runtime.Store.AddressBook (saveContacts)
import Baerbel.Runtime.InboundMime (Reader, TextPart(PlainText), withMimeReader)
import Baerbel.Runtime.Mail
import Baerbel.Runtime.MailAWS
import Baerbel.Runtime.MailTasks (ContactLookup, PhoneTask(..), PhoneInstruction(..), TaskPorts(..), emailCommand, phoneCommand, runMailTurn, taskNumber)
import Control.Monad (forM_, void)
import Baerbel.Runtime.Store.Mail
import Baerbel.Runtime.Store.Portal (initializePortal)
import Baerbel.Runtime.OutboundCall (PlaceCall, callOutcome, originateFields)
import Baerbel.Runtime.SES (deliverEmail)
import Baerbel.Runtime.Services (emailContactSearch)
import Baerbel.Runtime.Store.Accounts (outboundOwnerName, saveOutboundSip)
import Baerbel.Runtime.Store.Database (AccountStore(..), Database)
import Baerbel.Runtime.Store.Usage (monthlyUsage)
import Baerbel.Core.Usage (UsageTotal(..))
import Baerbel.Runtime.Port.HTTP (RawSend, newClient)
import Control.Concurrent.Async (concurrently)
import Control.Exception (AsyncException(ThreadKilled), throwIO)
import Data.Aeson (Value(..), object, toJSON, (.=))
import Baerbel.Core.MIME (transcriptFile)
import Data.Functor (($>))
import qualified Data.ByteString.Char8 as Bytes
import Data.Either (fromRight, isLeft, isRight)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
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
import TestSupport (required, settingsCall, withMailDomain, withRule, withSettings)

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
spec = describe "Bärbel SES mail" $ do
  it "parses a raw SES S3-action notification and rejects unsafe or mismatched delivery" $ withMailDomain $ \domain -> do
    let recipients = ["OWNER@" <> domain, "spoof@elsewhere.test", "unknown@" <> domain]
        receipt = ses received recipients
        parsed = notification bucket (receipt "PASS" bucket)
    fmap (recipientPrefixes domain) parsed `shouldBe` Right ["owner", "unknown"]
    fmap mailFrom parsed `shouldBe` Right "envelope@example.test"
    notification bucket (receipt "FAIL" bucket) `shouldSatisfy` isLeft
    notification bucket (receipt "GRAY" bucket) `shouldSatisfy` isLeft
    notification bucket (receipt "PASS" "different") `shouldSatisfy` isLeft
    notification bucket "{\"Type\":\"Notification\",\"Message\":\"{}\"}" `shouldSatisfy` isLeft

  it "forwards mail for configured usernames as text that replies to its sender" $ withSettings $ \settings -> do
    let domain = setting settings "BAERBEL_MAIL_DOMAIN"
        target = fromRight "" (rule settings "mail_forwarding" "to") :: Text
        received' = ses received ["hello@" <> domain, "owner@" <> domain] "PASS" bucket
    case notification bucket received' of
      Left err -> expectationFailure (show err)
      Right mail -> do
        mailReplyTo mail `shouldBe` Just "envelope@example.test"
        forwardSender domain "hello" mail `shouldBe` ("=?UTF-8?B?U2VuZGVy?= <hello@" <> domain <> ">")
        map headerName ["\"Jane Doe\" <jane@example.test>", "jane@example.test"] `shouldBe` ["Jane Doe", ""]
        forwardedPrefixes ["hello", "info"] domain mail `shouldBe` ["hello"]
        let draft = forwardDraft target mail "Hi there"
        (draftRecipient draft, draftSubject draft, draftReplyTo draft)
          `shouldBe` (target, "Test subject", Just "envelope@example.test")
        draftBody draft `shouldBe` "Hi there"
        let request = sendEmailRequest (sesHttp (awsFor settings)) (setting settings "AWS_REGION") (Credentials "key" "secret" Nothing) received ("Sender <hello@" <> domain <> ">") draft
        case requestBody request of
          JsonBody payload -> (field "ReplyToAddresses" payload `shouldBe` Just (toJSON ["envelope@example.test" :: Text]))
            *> ((field "Content" payload >>= field "Simple" >>= field "Attachments") `shouldBe` Nothing)
          _ -> expectationFailure "Expected a JSON SES request"

  it "forwards only reserved usernames" $ do
    loaded <- readGlobal "config/global.yaml"
    case loaded of
      Left err -> expectationFailure (show err)
      Right global -> do
        let settings = resolveSettings global (User mempty)
            listed key section = fromRight [] (rule settings section key) :: [Text]
            forwarded = listed "usernames" "mail_forwarding"
        forwarded `shouldNotBe` []
        filter (`notElem` listed "reserved_email_usernames" "portal") forwarded `shouldBe` []

  it "authorizes an exact sender match when SES reports GRAY DMARC and aligned SPF" $ withMailDomain $ \domain -> do
    let sender = "owner@example.test"
        mailbox = [sender]
        address = ["owner@" <> domain]
        payload = ses received address "PASS" bucket
    fmap mailAuthenticatedFrom (notification bucket payload) `shouldBe` Right (Just "envelope@example.test")
    authenticatedFrom "GRAY" "PASS" sender mailbox `shouldBe` Just sender
    authenticatedFrom "GRAY" "GRAY" sender mailbox `shouldBe` Nothing
    authenticatedFrom "GRAY" "PASS" sender ["other@example.test"] `shouldBe` Nothing
    authenticatedFrom "GRAY" "PASS" sender [sender, "other@example.test"] `shouldBe` Nothing
    authenticatedFrom "FAIL" "PASS" sender mailbox `shouldBe` Nothing
    authenticatedFrom "PROCESSING_FAILED" "PASS" sender mailbox `shouldBe` Nothing

  it "indexes active envelope recipients once, scopes reads and prunes expired rows" $ withMailDomain $ \domain -> withMailFixture $ \db conn a b -> do
    first <- mailPrefix a
    second <- mailPrefix b
    first `shouldSatisfy` isRight
    first `shouldNotBe` second
    initializePortal db `shouldReturn` Right ()
    mailPrefix a `shouldReturn` first
    let addresses = [emailAddress domain prefix | Right prefix <- [first, second]]
        incoming = notification bucket (ses received (addresses ++ ["unknown@" <> domain]) "PASS" bucket)
    check incoming $ \mail -> do
      indexMail db domain received mail `shouldReturn` Right 2
      indexMail db domain received mail `shouldReturn` Right 2
      -- A repeated notification is not counted twice.
      mapM_ (\store -> fmap (fmap (map totalCount)) (monthlyUsage store) `shouldReturn` Right [1]) [a, b]
      let entry = IndexedMail "ses-123" received "envelope@example.test" "Test subject"
      mapM_ (\store -> listMail store received `shouldReturn` Right [entry]) [a, b]
      let outsider = AccountStore db "unknown"
      mailObject outsider received "ses-123" `shouldReturn` Left (failure "mail_message_unavailable")
      void (execute_ conn "INSERT INTO web_registrations (id,name,phone,plan,status,user_id,browser,created_at,verified_at) VALUES ('pending','Test','+447700900102','Pro','pending_provisioning','second','browser',1,1)")
      mailPrefix b `shouldReturn` Left (failure "mail_address_unavailable")
      indexMail db domain received mail `shouldReturn` Right 1
      let later = addUTCTime 604800 received
      listMail a later `shouldReturn` Right []
      pruneMail db later `shouldReturn` Right ()
      listMail a received `shouldReturn` Right []

  it "commits before acknowledging, acknowledges permanent rejects and leaves failed index writes for retry" $ do
    events <- newIORef []
    let note value = modifyIORef' events (++ [value])
        incoming = QueueMessage "receipt" (ses received [] "PASS" bucket)
        accepted = mockMail {receiveMail = pure (Right [incoming]), acknowledgeMail = \_ -> note "ack" >> pure (Right ())}
        rejected = accepted {receiveMail = pure (Right [incoming {queueBody = "{}"}])}
        report name _ = note name
        err = failure "mail_storage_unavailable"
        index _ _ = note "index" >> pure (Right 0)
    pollMail accepted bucket index report `shouldReturn` Right ()
    pollMail rejected bucket index report `shouldReturn` Right ()
    pollMail accepted bucket (\_ _ -> pure (Left err)) report `shouldReturn` Left err
    readIORef events `shouldReturn` ["index", "ack", "mail_notification_indexed", "ack", "mail_notification_rejected"]

  it "backs off after transient failure and resets the delay after a successful poll" $ do
    attempts <- newIORef (0 :: Int)
    delays <- newIORef []
    let err = failure "connection_failed"
        poll = do
          modifyIORef' attempts (+ 1)
          current <- readIORef attempts
          case current of
            3 -> pure (Right ())
            5 -> throwIO ThreadKilled
            _ -> pure (Left err)
        wait delay = modifyIORef' delays (++ [delay])
    runMailWorker poll wait (const (pure ())) `shouldThrow` (== ThreadKilled)
    readIORef delays `shouldReturn` [1, 2, 1]

  it "makes no AWS or database calls when disabled and excludes mail tools from screening" $ do
    loaded <- loadGlobal "config/global.yaml"
    check loaded $ \global -> do
      let settings = resolveSettings global (User (Map.singleton "BAERBEL_MAIL_ENABLED" "false"))
          schemas = toolDefinitions settings "MAIL_TOOLS"
      fmap isNothing (mailConfig settings) `shouldBe` Right True
      map (textField "name") schemas `shouldBe` map Just ["mail_address", "mail_list", "mail_read", "mail_send", "task_delegate"]
      allowedTools Restricted schemas `shouldBe` []
      fmap (\call -> buildSessionWithProfile call received "" schemas) (settingsCall settings) `shouldSatisfy` isRight

  it "uses a new authenticated spoken instruction once and sends as Bärbel without a second turn" $ withMailDomain $ \domain -> withMailFixture $ \_ _ a b -> do
    sends <- newIORef []
    now <- getCurrentTime
    let draft = Draft "test@example.test" "Hello" "A note from Bärbel." Nothing Nothing []
        aws = mockMail {submitMail = \sender msg -> modifyIORef' sends ((sender, msg) :) >> pure (Right "ses-accepted")}
        mail = Mail domain bucket 1 aws (const (pure (Right "test message"))) (const (pure ()))
        args wordsSpoken = object ["instruction" .= wordsSpoken, "recipient" .= draftRecipient draft, "subject" .= draftSubject draft, "body" .= draftBody draft]
        quote = "Please send an email" :: Text
    configured <- loadSettings "config/global.yaml" "test/fixtures/local-user.json"
    owner <- ownerMailTools mail a (required (configured >>= settingsCall))
    let execute = executeMail owner
        observe = observeMail owner
    execute "mail_send" (args quote) "first" `shouldReturn` Left (failure "mail_owner_instruction_required")
    observe (transcript "session.output_transcript.delta" 100 2000 quote)
    execute "mail_send" (args quote) "first" `shouldReturn` Left (failure "mail_owner_instruction_required")
    observe (transcript "session.input_transcript.delta" 2200 4000 "Please send an")
    observe (transcript "session.input_transcript.delta" 4000 5000 " email to test@example.test")
    execute "mail_send" (args quote) "first" >>= checkAccepted
    execute "mail_send" (args quote) "replayed" `shouldReturn` Left (failure "mail_owner_instruction_required")
    observe (transcript "session.input_transcript.delta" 8500 10000 "Don't send an email")
    execute "mail_send" (args ("send an email" :: Text)) "negative" `shouldReturn` Left (failure "mail_owner_instruction_required")
    observe (transcript "session.input_transcript.delta" 12000 14000 quote)
    execute "mail_send" (args quote) "second" `shouldReturn` Left (failure "mail_daily_limit")
    sendFromOwner aws domain 1 a now "first" draft `shouldReturn` Left (failure "mail_already_submitted")
    prefix <- mailPrefix a
    let sender = fmap (\name -> "=?UTF-8?B?QsOkcmJlbA==?= <" <> name <> "@" <> domain <> ">") prefix
    fmap (map fst) (readIORef sends) `shouldReturn` either (const []) pure sender
    (firstResult, secondResult) <- concurrently (sendFromOwner aws domain 1 b now "one" draft)
                                  (sendFromOwner aws domain 1 b now "two" draft)
    sort (map isRight [firstResult, secondResult]) `shouldBe` [False, True]

  it "uses the verified owner address for an email weather request and replies once after web search" $ withMailDomain $ \domain -> withMailFixture $ \db conn _ _ -> do
    void (execute_ conn "UPDATE web_email_accounts SET email='owner@example.test',prefix='stefan.hubner' WHERE user_id='first'")
    now <- getCurrentTime
    sent <- newIORef []
    searched <- newIORef (0 :: Int)
    loaded <- loadGlobal "config/global.yaml"
    check loaded $ \global -> do
      let settings = withPlan Pro (resolveSettings global (User Map.empty))
          weather = encodeBytes forecast
          search request = do
            requestUrl request `shouldBe` "https://api.openai.com/v1/responses"
            case requestBody request of
              JsonBody payload -> do
                let tools = toolDefinitions settings "WEB_SEARCH_TOOLS" <> toolDefinitions settings "MAIL_TASK_TOOLS"
                field "tools" payload `shouldBe` Just (toJSON tools)
                textField "model" payload `shouldBe` Just (setting settings "OPENAI_CHAT_MODEL")
                textField "service_tier" payload `shouldBe` Just (setting settings "OPENAI_CHAT_SERVICE_TIER")
                textField "tool_choice" payload `shouldBe` Just "auto"
                field "store" payload `shouldBe` Just (toJSON False)
              _ -> expectationFailure "Expected the Responses JSON request."
            modifyIORef' searched (+ 1)
            pure (Right (Response 200 [] weather))
          aws = mockMail {fetchMail = \_ -> pure (Right ""),
            submitMail = \sender msg -> modifyIORef' sent ((sender, msg) :) >> pure (Right "accepted")}
          parse _ _ = pure (Right "Hello Bärbel,\n\nI'm taking the bike out tomorrow around Bristol. Should I bring waterproofs?")
          message owner = Notification "ses-123" bucket "ses-123" now ["stefan.hubner@" <> domain]
            "owner@example.test" "Fwd: A message" owner Nothing Nothing
          runWith source = emailCommand (const (pure (settingsCall settings))) (contactsFor settings) db domain 10 (\_ _ -> pure ()) search source noCall parse now
          run = runWith aws
      taskOwner db domain (message Nothing) `shouldReturn` Right Nothing
      run (message Nothing) `shouldReturn` Right ()
      run (message (Just "imposter@example.test")) `shouldReturn` Right ()
      let wrongInbox = (message (Just "owner@example.test")) {mailRecipients = ["unknown@" <> domain]}
      run wrongInbox `shouldReturn` Right ()
      run (message (Just "owner@example.test")) `shouldReturn` Right ()
      run (message (Just "owner@example.test")) `shouldReturn` Right ()
      readIORef searched `shouldReturn` 1
      replies <- readIORef sent
      case replies of
        [(sender, draft)] -> do
          sender `shouldBe` baerbelSender domain "stefan.hubner"
          draftRecipient draft `shouldBe` "owner@example.test"
          draftBody draft `shouldSatisfy` T.isInfixOf "Light rain"
        _ -> expectationFailure "Expected one reply to the verified owner."

  aroundAll withMimeReader mimeSpec

  it "calls a saved contact from the account's SIP identity and emails one summary" $ withMailDomain $ \domain -> withMailFixture $ \db conn standard enterprise -> do
    let phone = "+447400123456" :: Text
        destination = "+447781123456" :: Text
    void (Postgres.execute conn "UPDATE users SET name='Stefan',phone=? WHERE id='second'" (Only phone))
    void (execute_ conn "UPDATE web_email_accounts SET email='owner@example.test',prefix='call-owner' WHERE user_id='second'")
    void (execute_ conn "INSERT INTO enterprise_accounts (user_id) VALUES ('second')")
    void (execute_ conn "INSERT INTO sip_accounts VALUES ('+441172269999','dedicated','test')")
    void (execute_ conn "INSERT INTO pro_sip_accounts VALUES ('second','+441172269999')")
    outboundOwnerName enterprise `shouldReturn` Right "Stefan"
    saveOutboundSip standard "test-only" `shouldReturn` Left (failure "dedicated_sip_account_required")
    saveOutboundSip enterprise "test-only" `shouldReturn` Right ()
    saved <- saveContacts enterprise 0 [Contact "Astrid West" destination "Mobile"]
    saved `shouldSatisfy` isRight
    now <- getCurrentTime
    called <- newIORef []
    replies <- newIORef []
    loaded <- loadSettings "config/global.yaml" "test/fixtures/local-user.json"
    let number = taskNumber Right phone
        busyEvent = AMI.parseMessage "Response: Failure\r\nEvent: OriginateResponse\r\nReason: 5\r\n\r\n"
        answered = AMI.parseMessage "Response: Success\r\nEvent: OriginateResponse\r\n\r\n"
        brief = "Ask whether Stefan is working Saturday."
        subject = "A favour"
        body = "Please ring Astrid and check if Stefan is working Saturday."
        summary = "Stefan said he is working until four on Saturday."
        result = CallReport "answered" "Yes, I'm working Saturday until four."
        call = object ["type" .= ("function_call" :: Text), "name" .= ("mail_call" :: Text),
          "call_id" .= ("call_1" :: Text), "arguments" .= ("{\"number\":null,\"contact\":\"Astrid\",\"brief\":\"Ask whether Stefan is working Saturday.\"}" :: Text)]
        item = mailInput subject (Just body)
        reply = functionOutput "call_1" (toJSON result)
        aws = mockMail {fetchMail = const (pure (Right "")),
          submitMail = \_ draft -> modifyIORef' replies (draft :) >> pure (Right "accepted")}
        dial _ purpose store target instruction = do
          purpose `shouldBe` ErrandCall
          modifyIORef' called ((accountStoreId store, target, instruction) :)
          outboundOwnerName store `shouldReturn` Right "Stefan"
          pure (Right result)
        chat request = case requestBody request of
          JsonBody payload | field "input" payload == Just (toJSON [item]) -> respond (completed [call])
          JsonBody payload -> do
            field "input" payload `shouldBe` Just (toJSON [item, call, reply])
            field "tools" payload `shouldBe` Just (toJSON ([] :: [Value]))
            respond (replyResponse (Just summary))
          _ -> expectationFailure "Expected Responses JSON" >> pure (Left (failure "invalid_test_request"))
        respond value = pure (Right (Response 200 [] (encodeBytes value)))
        mail = Notification "call-test" bucket "call-test" now ["call-owner@" <> domain]
          "owner@example.test" subject (Just "owner@example.test") Nothing Nothing
    authenticatedFrom "PASS" "GRAY" "owner@example.test" ["Owner <Owner@Example.test>"] `shouldBe` Just "owner@example.test"
    authenticatedFrom "FAIL" "PASS" "owner@example.test" ["owner@example.test"] `shouldBe` Nothing
    authenticatedFrom "PASS" "PASS" "forwarder@example.test" ["owner@example.test"] `shouldBe` Nothing
    number (Just destination) `shouldBe` Right destination
    withRule "ami" "transport" $ \rules -> do
      let complete = Just "OriginateResponse"
          queued = AMI.parseMessage "Response: Success\r\nMessage: Originate successfully queued\r\n\r\n"
      AMI.actionResponse rules complete [] queued `shouldBe` Right Nothing
      AMI.actionResponse rules complete [] busyEvent `shouldBe` Right (Just [busyEvent])
    callOutcome [busyEvent] `shouldBe` Right "busy"
    callOutcome [answered] `shouldBe` Right "answered"
    let fields = originateFields 27 "second" "127.0.0.1:9092" "test-id" phone
    lookup "Channel" fields `shouldBe` Just "Local/s@phone-assistant-mail-dial/n"
    lookup "Application" fields `shouldBe` Just "AudioSocket"
    -- Asterisk chooses the trunk and caller ID from the account ([baerbel-account-line]).
    fields `shouldContain` [("Variable", "__PA_ACCOUNT=second")]
    outboundOwnerName standard `shouldReturn` Right "Test"
    check (fmap (withPlan Pro) loaded) $ \settings -> do
      check (fmap (\errandCall -> outboundConversation errandCall ErrandCall "Stefan" brief) (settingsCall settings)) $ \(cfg, ending) -> do
        let greeting = liveGreeting cfg >>= textField "content"
            opening = "Hello, I'm Bärbel, calling on behalf of Stefan. Is now a good time?"
            tools = toolDefinitions settings "OUTBOUND_END_CALL_TOOLS"
            ownerTools = toolDefinitions settings "END_CALL_TOOLS"
            backend = field "delegation" (liveSession cfg) >>= field "responses"
        greeting `shouldSatisfy` maybe False (T.isInfixOf opening)
        (backend >>= field "tools") `shouldBe` Just (toJSON tools)
        map (textField "name") tools `shouldBe` [Just "end_call"]
        map (field "parameters") tools `shouldBe` map (field "parameters") ownerTools
        tools `shouldNotBe` ownerTools
        endFarewellText ending `shouldBe` "Thank you for your time. Goodbye!"
        endCompletionText ending `shouldBe` "Goodbye"
      let parse _ _ = pure (Right body)
          run = emailCommand (const (pure (settingsCall settings))) (contactsFor settings) db domain 10 (\_ _ -> pure ()) chat aws dial parse now
      run mail `shouldReturn` Right ()
      run mail `shouldReturn` Right ()
      let international = "+43664123456"
      (numberValidator settings >>= \validate -> taskNumber validate phone (Just international)) `shouldBe` Right international
      duplicate <- saveContacts enterprise 0 [Contact "Astrid North" phone "Mobile"]
      duplicate `shouldSatisfy` isRight
      matches <- contactsFor settings enterprise "Astrid"
      (matches >>= contactDestination "Astrid" Nothing) `shouldBe` Left (failure "contact_ambiguous")
    readIORef called `shouldReturn` [("second", destination, brief)]
    fmap (map draftBody) (readIORef replies) `shouldReturn` [summary <> "\n\n— Bärbel"]
    html <- fmap (map draftHTML) (readIORef replies)
    html `shouldSatisfy` any (maybe False (T.isInfixOf summary))
    mailTurn (completed [call, call]) `shouldSatisfy` isLeft

  -- Test numbers are fictional: Ofcom reserves 07700 900000-900999 for drama, so no call reaches anyone.
  it "reads the requested report channel from the agent's reply and call" $ do
    let replyWith report = completed [object ["type" .= ("message" :: Text), "content" .=
          [object ["type" .= ("output_text" :: Text), "text" .= T.decodeUtf8 (encodeBytes (object ["reply" .= ("Done." :: Text), "report" .= report]))]]]]
        callWith arguments = completed [object ["type" .= ("function_call" :: Text), "name" .= ("mail_call" :: Text),
          "call_id" .= ("call_2" :: Text), "arguments" .= (arguments :: Text)]]
    fmap snd (mailTurn (replyWith (String "phone"))) `shouldBe` Right (MailReply (Just ReportByPhone) (Just "Done."))
    fmap snd (mailTurn (replyWith Null)) `shouldBe` Right (MailReply Nothing (Just "Done."))
    mailTurn (replyWith (String "fax")) `shouldSatisfy` isLeft
    fmap snd (mailTurn (callWith "{\"number\":\"+447700900123\",\"contact\":null,\"brief\":\"Ask.\",\"report\":\"email\"}"))
      `shouldBe` Right (MailCall "call_2" (CallBrief (Just "+447700900123") Nothing "Ask." (Just ReportByEmail)))

  it "delivers every request, execution and report combination through the matching port" $ do
    let errand report = MailCall "call_1" (CallBrief (Just "+447700900123") Nothing "Ask about Saturday." report)
        cases =
          [ (ReportByEmail, MailReply Nothing (Just "Done."), [("email", "Done.")])
          , (ReportByPhone, MailReply Nothing (Just "Done."), [("owner_call", "Done.")])
          , (ReportByEmail, MailReply (Just ReportByPhone) (Just "Done."), [("owner_call", "Done.")])
          , (ReportByPhone, MailReply (Just ReportByEmail) (Just "Done."), [("email", "Done.")])
          , (ReportByEmail, errand Nothing, [("errand_call", "Ask about Saturday."), ("email", "Summary.")])
          , (ReportByPhone, errand Nothing, [("errand_call", "Ask about Saturday."), ("owner_call", "Summary.")])
          , (ReportByPhone, errand (Just ReportByEmail), [("errand_call", "Ask about Saturday."), ("email", "Summary.")])
          , (ReportByEmail, errand (Just ReportByPhone), [("errand_call", "Ask about Saturday."), ("owner_call", "Summary.")]) ]
    forM_ cases $ \(requested, turn, expected) -> do
      events <- newIORef []
      let ports = recordingPorts events (pure (Right "stefan.hubner"))
      runMailTurn (\_ _ -> pure ()) Map.empty requested ports ([], turn) `shouldReturn` Right ()
      readIORef events `shouldReturn` (expected :: [(Text, Text)])
    emailOnly <- newIORef []
    runMailTurn (\_ _ -> pure ()) Map.empty ReportByPhone ((recordingPorts emailOnly (pure (Right "stefan.hubner"))) {portCalls = False})
      ([], MailReply (Just ReportByPhone) (Just "Done.")) `shouldReturn` Right ()
    readIORef emailOnly `shouldReturn` [("email", "Done.")]
    stopped <- newIORef []
    runMailTurn (\_ _ -> pure ()) Map.empty ReportByPhone (recordingPorts stopped (pure (Left (failure "mail_daily_limit"))))
      ([], errand Nothing) `shouldReturn` Right ()
    readIORef stopped `shouldReturn` []

  -- Errand destination is configured pre-production data (the Telematica line in config/asterisk.yaml); the call is mocked, nothing is dialled.
  it "runs a task given by phone, places the errand call and calls the owner back once" $ withMailDomain $ \domain -> withMailFixture $ \_ conn standard _ -> do
    void (execute_ conn "UPDATE web_email_accounts SET email='owner@example.test',prefix='stefan.hubner' WHERE user_id='first'")
    now <- getCurrentTime
    placed <- newIORef []
    chats <- newIORef (0 :: Int)
    loaded <- loadSettings "config/global.yaml" "test/fixtures/local-user.json"
    -- Pro with the Austrian line switched on, as on the pre-production account.
    check (fmap (withSetting "TELEMATICA_OUTBOUND_ENABLED" "true" . withPlan Pro) loaded) $ \settings -> do
      let instruction = "Please ring +4313750466, ask whether the shop opens on Sunday and call me back."
          spoken = identity . callWording
          errand = object ["type" .= ("function_call" :: Text), "name" .= ("mail_call" :: Text), "call_id" .= ("call_1" :: Text),
            "arguments" .= ("{\"number\":\"+4313750466\",\"contact\":null,\"brief\":\"Ask whether the shop opens on Sunday.\",\"report\":null}" :: Text)]
          chat request = do
            modifyIORef' chats (+ 1)
            case requestBody request of
              JsonBody payload | field "input" payload == Just (toJSON [mailInput "" (Just instruction)]) -> respond (completed [errand])
              _ -> respond (replyResponse (Just "The shop opens on Sunday from ten."))
          respond value = pure (Right (Response 200 [] (encodeBytes value)))
          aws = mockMail {submitMail = \_ _ -> expectationFailure "No email report expected." >> pure (Left (failure "unexpected_email"))}
          place used purpose store target brief = do
            modifyIORef' placed (<> [(purpose, accountStoreId store, target, brief, spoken used)])
            pure (Right (CallReport "answered" "Yes, from ten."))
          run = phoneCommand (const (pure (settingsCall settings))) (contactsFor settings) domain 10 (\_ _ -> pure ()) chat aws place now
            (PhoneTask standard "call_9" (Delegation instruction Nothing))
      -- Each language has its own identity instruction: it shows which wording a call speaks.
      let owner = required (settingsCall settings)
          errandLanguage = spoken (forParty ["+4313750466"] owner)
      errandLanguage `shouldNotBe` spoken owner
      run `shouldReturn` Right ()
      run `shouldReturn` Right ()
      readIORef placed `shouldReturn`
        [ (ErrandCall, "first", "+4313750466", "Ask whether the shop opens on Sunday.", errandLanguage)
        , (ReportCall, "first", "+447700900101", "The shop opens on Sunday from ten.", spoken owner) ]
      readIORef chats `shouldReturn` 2

  it "runs a Standard task by email only: no errand or report call" $ withMailDomain $ \domain -> withMailFixture $ \_ conn standard _ -> do
    void (execute_ conn "UPDATE web_email_accounts SET email='owner@example.test',prefix='stefan.hubner' WHERE user_id='first'")
    now <- getCurrentTime
    sends <- newIORef []
    loaded <- loadSettings "config/global.yaml" "test/fixtures/local-user.json"
    check (fmap (withPlan Standard) loaded) $ \settings -> do
      let instruction = "Please ring +447700900555, ask whether the shop opens on Sunday and call me back."
          errand = object ["type" .= ("function_call" :: Text), "name" .= ("mail_call" :: Text), "call_id" .= ("call_1" :: Text),
            "arguments" .= ("{\"number\":\"+447700900555\",\"contact\":null,\"brief\":\"Ask.\",\"report\":null}" :: Text)]
          chat request = case requestBody request of
            JsonBody payload | field "input" payload == Just (toJSON [mailInput "" (Just instruction)]) -> do
              let offered = maybe [] toolNames (field "tools" payload)
              offered `shouldNotContain` [Just "mail_call"]
              respond (completed [errand])
            _ -> respond (replyResponse (Just "I can't phone people on your plan, so here is what I found instead."))
          toolNames (Array tools) = map (textField "name") (foldr (:) [] tools)
          toolNames _ = []
          respond value = pure (Right (Response 200 [] (encodeBytes value)))
          aws = mockMail {submitMail = \_ message -> modifyIORef' sends (message :) >> pure (Right "ses-accepted")}
          place _ _ _ _ _ = expectationFailure "Standard plans place no task calls." >> pure (Left (failure "unexpected_call"))
      phoneCommand (const (pure (settingsCall settings))) (contactsFor settings) domain 10 (\_ _ -> pure ()) chat aws place now
        (PhoneTask standard "call_10" (Delegation instruction Nothing)) `shouldReturn` Right ()
      fmap length (readIORef sends) `shouldReturn` 1

  it "keeps both sides of a task call, labelled, with the start and the end of a long one" $ do
    let delta kind text = object ["type" .= (kind :: Text), "delta" .= (text :: Text)]
        said = delta "session.output_transcript.delta"
        heard = delta "session.input_transcript.delta"
        turns = foldl (flip addDelta) noTurns [said "Hello, I'm calling for Stefan. ", said "Are you open on Sunday?", heard "Yes, ", heard "from ten.", object ["type" .= ("other" :: Text)]]
    renderTurns 1000 turns `shouldBe` "Bärbel: Hello, I'm calling for Stefan. Are you open on Sunday?\nThem: Yes, from ten."
    let long = foldl (flip addDelta) noTurns ([said "Why I called. "] ++ replicate 50 (heard "chatter ") ++ [said "Thanks. ", heard "The answer."])
        shortened = renderTurns 120 long
    shortened `shouldSatisfy` T.isPrefixOf "Bärbel: Why I called."
    shortened `shouldSatisfy` T.isSuffixOf "Them: The answer."
    shortened `shouldSatisfy` T.isInfixOf "[…]"
    answeredStatus (Left "audiosocket_incomplete_read") turns `shouldBe` "answered"
    answeredStatus (Left "audiosocket_incomplete_read") (addDelta (said "Hello?") noTurns) `shouldBe` "audiosocket_incomplete_read"
    answeredStatus (Right ()) noTurns `shouldBe` "answered"

  it "keeps caller input live, suppresses playback and queues only the speech heard during meeting notes" checkMeetingMedia

  it "emails a full meeting transcript and summary even when the model requests a phone report" $
    withNoteMailbox checkMeetingDelivery

  it "sends dictated notes through the account mailbox and preserves successful and uncertain receipts" $
    withNoteMailbox checkDictatedDelivery

  it "escapes the title and response in formatted replies" $ withRule "integrations.mail" "reply" $ \layout -> do
    let draft = taskReply layout "" "" "owner@example.test" "<Now>" "Rain & wind\nBring a coat."
    draftSubject draft `shouldBe` "Re: <Now>"
    draftHTML draft `shouldSatisfy` maybe False (T.isInfixOf "&lt;Now&gt;")
    draftHTML draft `shouldSatisfy` maybe False (T.isInfixOf "Rain &amp; wind<br>Bring a coat.")

  it "reads AWS credentials from the same private configuration as the OpenAI key" $ do
    loaded <- readGlobal "config/global.yaml"
    check loaded $ \global -> do
      let private = Map.fromList [("OPENAI_API_KEY", "offline-test"), ("AWS_ACCESS_KEY_ID", "test-access"),
            ("AWS_SECRET_ACCESS_KEY", "test-secret"), ("AWS_SESSION_TOKEN", "test-token")]
          configured = resolveSettings global (User private)
          incomplete = resolveSettings global (User (Map.delete "AWS_SECRET_ACCESS_KEY" private))
          values (Credentials access secret token) = (access, secret, token)
      fmap values (awsCredentials configured) `shouldBe` Right ("test-access", "test-secret", Just "test-token")
      fmap values (awsCredentials incomplete) `shouldBe` Left (failure "missing_setting:AWS_SECRET_ACCESS_KEY")

  it "reports rejected SES identities and access failures without returning provider details" $ withSettings $ \settings -> do
    let region = setting settings "AWS_REGION"
        auth = Credentials "test-access" "test-secret" Nothing
        draft = Draft "unverified@example.test" "Test subject" "Test body" Nothing Nothing []
        send status payload = deliverEmail (const (pure (Right (Response status [] payload)))) (sesHttp (awsFor settings)) region auth
          "sender@example.test" draft
        rejected = "{\"message\":\"Email address is not verified. unverified@example.test\"}"
    send 400 rejected `shouldReturn` Left (failure "ses_identity_unverified")
    send 403 "{\"message\":\"Access denied for private identity\"}" `shouldReturn` Left (failure "ses_access_denied")

  it "uses signed SQS JSON, bounded S3 reads and the SES acceptance message ID" $ withSettings $ \settings -> do
    requests <- newIORef []
    let region = setting settings "AWS_REGION"
    let receive = QueueMessage "receipt" "{}"
        transport request = do
          modifyIORef' requests (++ [request])
          let reply = case lookup "x-amz-target" (requestHeaders request) of
                Just "AmazonSQS.ReceiveMessage" -> encodeBytes (object ["Messages" .= [object ["ReceiptHandle" .= queueReceipt receive, "Body" .= queueBody receive]]])
                Just "AmazonSQS.DeleteMessage" -> ""
                _ | requestMethod request == "GET" -> "plain"
                  | otherwise -> "{\"MessageId\":\"ses-accepted\"}"
          pure (Right (Response 200 [] reply))
        aws = mailAWS transport (awsFor settings) region (Credentials "test-key" "test-secret" Nothing) bucket "https://sqs.example.test/queue"
    receiveMail aws `shouldReturn` Right [receive]
    acknowledgeMail aws "receipt" `shouldReturn` Right ()
    fetchMail aws "ses-123" `shouldReturn` Right "plain"
    fetchMail aws "../outside" `shouldReturn` Left (failure "mail_message_unavailable")
    let draft = Draft "test@example.test" "Hello" "Body" Nothing Nothing []
    submitMail aws "sender@example.test" draft `shouldReturn` Right "ses-accepted"
    observed <- readIORef requests
    case observed of
      [poll, _, get, send] -> do
        lookup "content-type" (requestHeaders poll) `shouldBe` Just "application/x-amz-json-1.0"
        requestTimeout poll `shouldSatisfy` (> 20)
        requestBody poll `shouldBe` JsonBody (object ["QueueUrl" .= ("https://sqs.example.test/queue" :: Text),
          "WaitTimeSeconds" .= (20 :: Int), "MaxNumberOfMessages" .= (1 :: Int), "VisibilityTimeout" .= (240 :: Int)])
        lookup "x-amz-content-sha256" (requestHeaders get) `shouldBe` Just "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
        requestLimit get `shouldBe` 524288
        lookup "Authorization" (requestHeaders send) `shouldSatisfy` maybe False (Bytes.isInfixOf ("/" <> T.encodeUtf8 region <> "/ses/aws4_request"))
      _ -> expectationFailure "Expected four signed requests."

mimeSpec :: SpecWith (Result Reader)
mimeSpec = do
  it "decodes multipart, transfer encoding and charset, and ignores attachments and HTML" $ \ready ->
    check ready $ \readPart -> do
      let parse = readPart PlainText
      parse (mime ["Content-Type: text/html", "", "<b>untrusted URL</b>"])
        `shouldReturn` Left (failure "mail_plain_text_unavailable")
      parse multipart `shouldReturn` Right "Grüße aus Köln"
      parse (mime ["Content-Type: text/plain", "", Bytes.replicate 9000 'x'])
        `shouldReturn` Right (T.replicate 8000 "x")
  it "takes an SES weather request through SQS, MIME, web search and the SES reply" $ \ready -> withMailFixture $ \db conn _ _ -> do
    void (execute_ conn "UPDATE web_email_accounts SET email='owner@example.test',prefix='bristol-owner' WHERE user_id='first'")
    loaded <- loadGlobal "config/global.yaml"
    check loaded $ \global -> check ready $ \parse -> do
      now <- getCurrentTime
      events <- newIORef []
      let settings = resolveSettings global (User Map.empty)
          domain = setting settings "BAERBEL_MAIL_DOMAIN"
          region = setting settings "AWS_REGION"
          prefix = "bristol-owner"
          owner = "owner@example.test"
          recipient = [emailAddress domain prefix]
          alias = baerbelSender domain prefix
          report event _ = note event
          note event = modifyIORef' events (<> [event])
          run ident sender subject mimeBody expected model = do
            let body = sesMessage now recipient "PASS" bucket ident sender subject
                messages = object ["Messages" .= [object ["ReceiptHandle" .= ("receipt" :: Text), "Body" .= body]]]
                transport = weatherTransport region note messages mimeBody expected model alias owner
                aws = mailAWS transport (awsFor settings) region (Credentials "test-key" "test-secret" Nothing) bucket "https://sqs.example.test/queue"
                index time mail = do
                  indexed <- indexMail db domain time mail
                  check indexed (`shouldBe` 1)
                  result <- emailCommand (const (pure (settingsCall settings))) (contactsFor settings) db domain 10 report transport aws noCall parse time mail
                  pure (indexed <* result)
            pollMail aws bucket index report
          markup = T.encodeUtf8 "<blockquote>Weather in London</blockquote><div>Hi, Bärbel.</div><div>Will I need a raincoat in <b>Bristol</b> tomorrow?</div>"
          html = mime ["Content-Type: text/html; charset=UTF-8", "", markup]
          reply = ["search", "reply", "mail_task_reply", "ack", "mail_notification_indexed"]
          encoded = "=?UTF-8?Q?Will_I_need_an_umbrella_in_Bristol=3F?="
          valid = Response 200 [] (encodeBytes forecast)
          empty = Response 200 [] (encodeBytes (replyResponse Nothing))
          broken = Response 503 [] "{}"
          subjectInput = mailInput "Will I need an umbrella in Bristol?" Nothing
          htmlInput = mailInput "Fwd: A message" (Just "Hi, Bärbel.\n\nWill I need a raincoat in Bristol tomorrow?")
      run "subject" owner encoded Nothing subjectInput valid `shouldReturn` Right ()
      run "html" owner "Fwd: A message" (Just html) htmlInput valid `shouldReturn` Right ()
      run "no-request" owner encoded Nothing subjectInput empty `shouldReturn` Right ()
      run "provider-failure" owner encoded Nothing subjectInput broken `shouldReturn` Left (failure "http_503")
      run "wrong-owner" "stranger@example.test" encoded Nothing subjectInput valid `shouldReturn` Right ()
      let missing = ["receive", "fetch", "mail_task_message_unavailable"]
          ignored = ["mail_task_ignored", "ack", "mail_notification_indexed"]
          expected = concat [missing, reply, ["receive", "fetch"], reply,
            missing, ["search"], ignored, missing, ["search", "mail_task_model_failed"], ["receive"], ignored]
      readIORef events `shouldReturn` expected

withSetting :: Text -> Text -> Settings -> Settings
withSetting key value settings = settings {settingsValues = Map.insert key value (settingsValues settings)}

-- The account plan's switches from config/global.yaml, as accountSettings applies them.
withPlan :: Plan -> Settings -> Settings
withPlan plan settings = settings {settingsValues = Map.union features (settingsValues settings)}
  where features = fromRight Map.empty (planFeatures (settingsGlobal settings) plan)

check :: Show e => Either e a -> (a -> Expectation) -> Expectation
check value action = either (expectationFailure . show) action value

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

weatherTransport :: Text -> (Text -> IO ()) -> Value -> Maybe Bytes.ByteString -> Value -> Response -> Text -> Text
  -> Request -> IO (Result Response)
weatherTransport region note messages html expected model alias owner request =
  case lookup "x-amz-target" (requestHeaders request) of
    Just "AmazonSQS.ReceiveMessage" -> respond "receive" 200 (encodeBytes messages)
    Just "AmazonSQS.DeleteMessage" -> respond "ack" 200 "{}"
    _ | requestMethod request == "GET" -> respond "fetch" fetchStatus fetchBody
      | requestUrl request == "https://api.openai.com/v1/responses" -> do
          fieldInRequest "input" `shouldBe` Just (toJSON [expected])
          note "search"
          pure (Right model)
      | otherwise -> do
          requestUrl request `shouldBe` ("https://email." <> region <> ".amazonaws.com/v2/email/outbound-emails")
          fieldInRequest "FromEmailAddress" `shouldBe` Just (toJSON alias)
          fieldInRequest "Destination" `shouldBe` Just (object ["ToAddresses" .= [owner]])
          let body = fieldInRequest "Content" >>= field "Simple" >>= field "Body"
              reply = body >>= field "Text" >>= textField "Data"
              rendered = body >>= field "Html" >>= textField "Data"
          reply `shouldSatisfy` maybe False (T.isInfixOf "Light rain")
          rendered `shouldSatisfy` maybe False (T.isInfixOf "Light rain")
          respond "reply" 200 "{\"MessageId\":\"accepted\"}"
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
contactsFor settings store name = do
  client <- newClient
  emailContactSearch (required (serviceRules settings)) client store name

withMailFixture :: (Database -> Connection -> AccountStore -> AccountStore -> IO ()) -> IO ()
withMailFixture action = withPortal $ \db conn _ -> do
  void (execute_ conn "INSERT INTO users (id,user_type,name,phone,pin_hash) VALUES ('first','Standard','Test','+447700900101',''),('second','Pro','Test','+447700900102','')")
  initializePortal db `shouldReturn` Right ()
  action db conn (AccountStore db "first") (AccountStore db "second")

withNoteMailbox :: (Text -> AccountStore -> Settings -> Expectation) -> Expectation
withNoteMailbox action = withMailDomain $ \domain -> withMailFixture $ \_ conn _ pro ->
  let settings = loadSettings "config/global.yaml" "test/fixtures/local-user.json"
      prepare = execute_ conn "UPDATE web_email_accounts SET prefix='notes',email='owner@example.test' WHERE user_id='second'"
  in prepare *> (settings >>= flip check (action domain pro))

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
        mail = Mail domain bucket 10 aws (const (pure (Right ""))) dispatch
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
        mail = Mail domain bucket 2 aws (const (pure (Right ""))) (const (expectationFailure "Dictation cannot call a model"))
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
