{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
module TelephonySpec (spec) where

import qualified Baerbel.Runtime.Port.AMI as A
import Baerbel.Runtime.Port.AudioSocket
import qualified Baerbel.Core.ManagedMedia as Managed
import Baerbel.Core.CallState
import Baerbel.Core.Error (Failure(..), Result, failure)
import Baerbel.Core.Incoming
import Baerbel.Core.IncomingSession (restrictedSettings)
import Baerbel.Core.Config (User(..), Settings(..), resolveSettings, rule, languageIds)
import Baerbel.Runtime.Live (LiveConfig(..))
import Baerbel.Runtime.Port.Media (Media(receiveAudio))
import Baerbel.Runtime.ManagedMedia (ManagedCall(..), newRegistry, withManaged)
import Baerbel.Runtime.Server (socketMedia)
import Baerbel.Runtime.Telephony.Handoff (newHandoffs)
import Baerbel.Runtime.Telephony.Incoming (IncomingControl(..), bindIncoming)
import Control.Monad.Trans.Except (runExceptT)
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Baerbel.Core.PhoneNumber (PhoneMetadata, validateNumber)
import TestSupport (settingsCall, withRule, fixture, expectResult, withSettings)
import qualified Baerbel.Core.Telephony as Native
import qualified Baerbel.Runtime.Telephony.Owner as Native
import Baerbel.Core.Routing
import Baerbel.Runtime.Config (readGlobal)
import Control.Concurrent (MVar, newMVar, readMVar, modifyMVar_, newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.Async (withAsync)
import Control.Monad (forM_, forever, unless, void)
import System.Timeout (timeout)
import Control.Exception (bracket)
import Data.Aeson (Value(..), encode, FromJSON(..), withObject, (.:), object, (.=))
import qualified Data.Aeson.Key
import qualified Data.Vector
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString as B
import qualified Data.Map.Strict as M
import qualified Data.Text.IO as TextIO
import qualified Data.Yaml as Yaml
import Baerbel.Core.Asterisk (ProLine(..), Roster(..), Sip(..), Site(..), screenedForwardContext, outboundProEndpoint, renderSite, templateNames)
import Baerbel.Core.Telephony (homeIdentity)
import Baerbel.Runtime.Asterisk (buildRoster)
import System.FilePath ((</>))
import Data.Maybe (fromMaybe)
import Data.Word (Word8)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8, decodeUtf8)
import Network.Socket (Socket, Family(AF_UNIX, AF_INET), SocketType(Stream), SockAddr(SockAddrInet), SocketOption(ReuseAddr), accept, bind, close, defaultProtocol, listen, setSocketOption, socket, socketPair, tupleToHostAddress, shutdown, ShutdownCmd(ShutdownBoth))
import qualified Network.Socket.ByteString as N
import Test.Hspec
import Test.QuickCheck hiding (Failure, Result, collect)

spec :: Spec
spec = sequence_
  [ describe "AudioSocket" audioSpec
  , describe "AMI isolation and parsing" amiSpec
  , describe "Outbound routing" routingSpec
  , describe "Restricted incoming calls" incomingSpec
  , describe "Public session composition" publicSpec
  , describe "Native call state" callSpec
  , describe "Pure number metadata" phoneSpec
  , describe "Native call interpreter" nativeSpec
  , describe "Managed media boundaries" managedSpec
  ]

audioSpec :: Spec
audioSpec = sequence_
  [ it "round trips arbitrary PCM payloads without changing byte order" $ property $ forAll pcm $ \bytes ->
      let packet = Packet Audio bytes in (encodePacket packet >>= decodePacket) == Right (packet, B.empty)
  , it "preserves the following packet after decoding one frame" $
      let packet = Packet Dtmf "#"
          encoded = encodePacket packet
      in (encoded >>= decodePacket . (<> "tail")) `shouldBe` Right (packet, "tail")
  , it "rejects incomplete, odd PCM, malformed UUID and nonempty hangup" $ sequence_
      [ encodePacket (Packet Audio "x") `shouldBe` Left (failure "audiosocket_invalid_audio")
      , encodePacket (Packet CallId "short") `shouldBe` Left (failure "audiosocket_invalid_uuid")
      , encodePacket (Packet Hangup "x") `shouldBe` Left (failure "audiosocket_invalid_hangup")
      , decodePacket (B.pack [16, 0, 4, 97, 98]) `shouldBe` Left (failure "audiosocket_incomplete_payload")
      ]
  , it "formats UUID identity canonically" $ uuidText (B.pack [0..15]) `shouldBe` Right "00010203-0405-0607-0809-0a0b0c0d0e0f"
  , it "receives a frame fragmented across TCP writes" $ bracket sockets closeSockets $ \(reader, writer) ->
      let fragments = map B.singleton [16, 0, 4, 1, 2, 3, 4]
      in withAsync (mapM_ (N.sendAll writer) fragments) $ \_ ->
        readPacket reader `shouldReturn` Right (Packet Audio (B.pack [1,2,3,4]))
  , it "ends established AudioSocket media cleanly after a complete frame" $ bracket sockets closeSockets $ \(reader, writer) ->
      let rules = SocketRules 1000000 1000000
          media = socketMedia rules reader (const (pure ()))
          pcmBytes = B.pack [1,2,3,4]
      in sequence_
        [ N.sendAll writer (B.pack [16,0,4] <> pcmBytes)
        , shutdown writer ShutdownBoth
        , receiveAudio media `shouldReturn` Right (Just pcmBytes)
        , receiveAudio media `shouldReturn` Right Nothing
        ]
  , it "reports truncated AudioSocket frames as incomplete" $
      let incomplete frames = bracket sockets closeSockets $ \(reader, writer) -> sequence_
            [ N.sendAll writer (B.pack frames)
            , shutdown writer ShutdownBoth
            , readPacketOrEOF reader `shouldReturn` Left (failure "audiosocket_incomplete_read")
            ]
      in mapM_ incomplete [[16,0], [16,0,4,1,2]]
  ]
  where
    sockets :: IO (Socket, Socket)
    sockets = socketPair AF_UNIX Stream defaultProtocol
    closeSockets (left, right) = close left *> close right
    pcm :: Gen B.ByteString
    pcm = chooseInt (1, 1000) >>= samples
    samples size = B.pack <$> vectorOf (size * 2) arbitrary

amiSpec :: Spec
amiSpec = sequence_
  [ it "uses configured action-field and event-count limits" $
      let limited = amiTestRules {A.amiFieldChars = 8, A.amiEventLimit = 1}
          event = A.parseMessage "Event: Status\r\n\r\n"
      in sequence_
        [ A.encodeAction limited "Status" "one" [("Channel", "123456789")] `shouldBe` Left (failure "ami_invalid_action")
        , A.actionResponse limited (Just "StatusComplete") [event] event `shouldBe` Left (failure "ami_event_limit")
        ]
  , it "preserves multiple Variable headers and splits values at the first equals" $
      let message = A.parseMessage "Event: Status\r\nVariable: PA_CALL_ID=one\r\nVariable: A=b=c\r\n\r\n"
      in sequence_
        [ A.variable "PA_CALL_ID" message `shouldBe` "one"
        , A.variable "A" message `shouldBe` "b=c"
        ]
  , it "rejects action field injection before any network write" $
      A.encodeAction amiTestRules "Redirect" "one" [("Channel", "name\r\nAction: Originate")] `shouldBe` Left (failure "ami_invalid_action")
  , it "requires exactly one PBX-authorized owner channel" $
      let owner = status "owner" "1" "phone-assistant-inbound" ""
      in sequence_
        [ A.ownerChannel amiTestRules "call" [owner] `shouldBe` Right channel
        , A.ownerChannel amiTestRules "call" [owner, owner] `shouldBe` Left (failure "ami_call_not_found")
        , A.ownerChannel amiTestRules "call" [status "screening" "0" "phone-assistant-screening" "screening"] `shouldBe` Left (failure "ami_call_not_found")
        ]
  , it "never promotes a public caller into the owner role" $
      let public = status "screening" "0" "phone-assistant-screening" "screening"
      in sequence_
        [ A.incomingChannel "call" [public] `shouldBe` Right channel
        , A.incomingChannel "different" [public] `shouldBe` Left (failure "incoming_call_not_found")
        , A.incomingChannel "call" [status "owner" "1" "phone-assistant-inbound" ""] `shouldBe` Left (failure "incoming_call_not_found")
        ]
  , it "completes status collection in received order" $
      let first = A.parseMessage "Event: Status\r\nChannel: one\r\n"
          second = A.parseMessage "Event: Status\r\nChannel: two\r\n"
          completed = A.parseMessage "Event: StatusComplete\r\n"
      in A.actionResponse amiTestRules (Just "StatusComplete") [second, first] completed `shouldBe` Right (Just [first, second])
  ]

status :: Text -> Text -> Text -> Text -> A.Message
status permission authorized nativeContext mode = A.Message fields variables
  where
    fields :: M.Map Text Text
    fields = M.fromList [("Event", "Status"), ("Context", nativeContext), ("Application", "AudioSocket"), ("Channel", "PJSIP/phone-assistant-aa-000000ab"), ("Uniqueid", "123.4")]
    variables :: M.Map Text Text
    variables = M.fromList [("PA_CALL_ID", "call"), ("PA_PERMISSION", permission), ("PA_OWNER_AUTHORIZED", authorized), ("PA_INCOMING_MODE", mode)]

channel :: A.Channel
channel = A.Channel "PJSIP/phone-assistant-aa-000000ab" "123.4" False

checkIncomingDecision :: Failure -> Bool -> Expectation
checkIncomingDecision issue hangupExpected = ((,) <$> newHandoffs nativeRules <*> newIORef []) >>= open
  where
    open (handoffs, commands) = runExceptT (bindIncoming ami handoffs "call" (pure ())) >>= either (expectationFailure . show) checkCall
      where
        ami = A.AMI action (pure ())
        action name fields _ = reply name fields <$ modifyIORef' commands (<> [(name, fields)])
        checkCall control = (forwardIncoming control "Caller for you" `shouldReturn` Left issue)
          *> (terminateIncoming control Native.Declined `shouldReturn` Right ())
          *> (readIORef commands >>= checkCommands)
    reply "Status" _ = Right [status "screening" "0" "phone-assistant-screening" "screening"]
    reply "Getvar" fields = Right [A.Message (M.singleton "Value" value) M.empty]
      where
        value = case lookup "Variable" fields of
          Just "CHANNEL(endpoint)" -> "phone-assistant-aa"
          Just "TIMEOUT(absolute)" -> "45"
          _ -> ""
    reply "Redirect" _ = Left issue
    reply _ _ = Right []
    checkCommands commands = ([target | ("Redirect", fields) <- commands, Just target <- [lookup "Context" fields]] `shouldBe` [screenedForwardContext])
      *> ([name | (name, _) <- commands, name == "Hangup"] `shouldBe` ["Hangup" | hangupExpected])

routingSpec :: Spec
routingSpec = sequence_
  [ it "normalizes explicit international separators without choosing a country" $ sequence_
      [ normalizeDestination "0044 (20) 7946-0018" `shouldBe` Right "+442079460018"
      , normalizeDestination "02079460018" `shouldBe` Left (failure "international_number_required")
      , normalizeDestination "+44;123" `shouldBe` Left (failure "international_number_required")
      ]
  , it "uses the injected number classification and preserves its rejection" $
      selectRoute (const (Left (failure "destination_class_not_permitted"))) settings Owner "+449001234567" `shouldBe` Left (failure "destination_class_not_permitted")
  , it "routes Austrian calls only through enabled available Telematica" $ sequence_
      [ selectRoute Right settings Owner "+4312345678" `shouldBe` Right (Route "+4312345678" Telematica False)
      , selectRoute Right (settings {telematicaEnabled = False}) Owner "+4312345678" `shouldBe` Left (failure "telematica_unavailable_no_automatic_fallback")
      ]
  , it "requires owner permission and extra confirmation outside UK/Austria" $ sequence_
      [ selectRoute Right settings Screening "+442079460018" `shouldBe` Left (failure "owner_required")
      , selectRoute Right settings Owner "+33123456789" `shouldBe` Right (Route "+33123456789" AA True)
      ]
  , -- Asterisk converts what the home phone dials to E.164, whatever the country.
    it "takes the home phone's number in E.164 from Asterisk" $
      let headers number = M.fromList [("agi_network_script", "home-dial"), ("agi_context", "phone-assistant-home-inbound")
            , ("agi_channel", "PJSIP/phone-assistant-home-00ab"), ("agi_arg_1", number)]
      in sequence_
        [ homeIdentity nativeConfig (headers "+493012345678") `shouldBe` Right "+493012345678"
        , homeIdentity nativeConfig (headers "03012345678") `shouldBe` Left (failure "invalid_home_destination")
        ]
  , it "reads each line's calling code and accepts Pro owners with foreign mobiles" $ withRule "phone_numbers" "metadata" $ \codes ->
      let shared = [("+441170000100", "shared", "secret")]
          pro = [("pro", "+33612345678", Just "+491511234567", Just "pro", Just "secret", Nothing)]
          roster = buildRoster codes (shared, pro)
      in sequence_
        [ fmap (sipCode . standardSip) roster `shouldBe` Right "44"
        , fmap (M.map (sipCode . proLineSip) . proSip) roster `shouldBe` Right (M.singleton "pro" "49")
        ]
  , -- The site file is configured pre-production data (config/asterisk.yaml); the
    -- roster's SIP numbers and credentials are fictional.
    it "chooses every outgoing AA line in the rendered [baerbel-account-line] only" checkDialplan
  , it "speaks only the destination suffix in every configured language" $
      readGlobal "config/global.yaml" >>= \case
        Left err -> expectationFailure (show err)
        Right global -> forM_ (languageIds global) $ \language ->
          let configured = resolveSettings global (User (M.singleton "PHONE_ASSISTANT_DEFAULT_LANGUAGE" language))
          in case rule configured "telephony" "speech" of
            Left err -> expectationFailure (T.unpack language <> ": " <> show err)
            Right phrases ->
              let spoken = announcement phrases (Route "+442079460018" AA False) (Just "Alice")
              in sequence_
                [ spoken `shouldSatisfy` T.isInfixOf "0 1 8"
                , spoken `shouldSatisfy` T.isInfixOf "Alice"
                , spoken `shouldSatisfy` (not . T.isInfixOf "2079460018")
                ]
  ]
  where
    settings :: RouteSettings
    settings = RouteSettings "44" True True True

checkDialplan :: Expectation
checkDialplan = ((,) <$> site <*> templates) >>= check
  where
    site = Yaml.decodeFileEither "config/asterisk.yaml"
    files = M.fromList [(name, "config/asterisk" </> (name <> ".in")) | name <- templateNames]
    templates = traverse TextIO.readFile files
    check (loaded, sources) = either (expectationFailure . show) (checkLines sources) loaded

checkLines :: M.Map FilePath Text -> Site -> Expectation
checkLines templates site = expectResult verify dialplanResult
  where
    local = siteLocalAccount site
    shared = Sip "+441170000100" "44" "shared" "secret"
    ownLine = Sip "+441170000200" "44" "own" "secret"
    otherLine = Sip "+491511234567" "49" "other" "secret"
    roster = Roster shared (M.fromList [(local, ProLine ownLine "+447700900101" (Just "outbound")),
      ("second", ProLine otherLine "+447700900102" Nothing)])
    select account value = " same => n,ExecIf($[\"${PA_ACCOUNT}\"=\"" <> account <> "\"]?Set(" <> value <> "))"
    dialplanResult = renderSite site roster templates >>= maybe (Left (failure "no_dialplan")) Right . M.lookup "extensions.conf"
    verify dialplan = sequence_
      [ dialplan `shouldSatisfy` T.isInfixOf (select local ("PA_LINE_CLI=" <> sipNumber ownLine))
      , dialplan `shouldSatisfy` T.isInfixOf (select local ("PA_LINE_ENDPOINT=" <> outboundProEndpoint local))
      , dialplan `shouldSatisfy` T.isInfixOf (select "second" ("PA_LINE_CLI=" <> sipNumber otherLine))
      , dialplan `shouldNotSatisfy` T.isInfixOf (select "second" ("PA_LINE_ENDPOINT=" <> outboundProEndpoint "second"))
      , T.count "Gosub(baerbel-account-line,s,1)" dialplan `shouldBe` 5
      , -- Each entry converts numbers to E.164 with its own line's calling code.
        dialplan `shouldSatisfy` T.isInfixOf "Set(PA_LINE_CODE=44)"
      , dialplan `shouldSatisfy` T.isInfixOf "[baerbel-pro-second]\nexten => s,1,Set(PA_ENTRY=second)\n same => n,Set(PA_TRACE_ROUTE=pro-second)\n same => n,Set(PA_LINE_CODE=49)"
      , dialplan `shouldNotSatisfy` T.isInfixOf "+44${"
      , -- Portal code calls: any E.164 number and a six-digit code only, read out on answer.
        dialplan `shouldSatisfy` T.isInfixOf "[baerbel-code-dial]"
      , dialplan `shouldSatisfy` T.isInfixOf "${REGEX(\"^[+][1-9][0-9]{6,14}$\" ${PA_CODE_NUMBER})}"
      , dialplan `shouldSatisfy` T.isInfixOf "[baerbel-code-say]"
      , dialplan `shouldNotSatisfy` T.isInfixOf "@phone-assistant-aa-outbound,"
      , dialplan `shouldNotSatisfy` T.isInfixOf "aa-cli^s^1(${GLOBAL(PA_AA_DID)})"
      ]

incomingSpec :: Spec
incomingSpec = sequence_
  [ it "accepts an uncertain legitimate forwarding decision" $
      evaluateDecision False False Nothing "screen_call" screen `shouldBe` Right (Forward "uncertain" "" "")
  , it "forbids forwarding from message-only sessions" $
      evaluateDecision True True Nothing "screen_call" screen `shouldBe` Left (failure "invalid_screening_decision")
  , it "rejects extra recipient fields and unavailable message submission" $ sequence_
      [ evaluateDecision True False Nothing "take_message" injected `shouldBe` Left (failure "invalid_message")
      , evaluateDecision False False Nothing "take_message" message `shouldBe` Left (failure "invalid_message")
      ]
  , it "accepts plain multiline message text and enforces one decision" $
      let decision = LeaveMessage "Alice" "Please call\nwhen free"
      in sequence_
        [ evaluateDecision True False Nothing "take_message" message `shouldBe` Right decision
        , evaluateDecision True False (Just decision) "screen_call" screen `shouldBe` Left (failure "screening_already_decided")
        ]
  , it "uses trusted privacy metadata before exposing a callback" $ sequence_
      [ callbackNumber "allowed" "+442079460018" `shouldBe` Just "+442079460018"
      , callbackNumber "withheld" "+442079460018" `shouldBe` Nothing
      , remainingBudget "61" `shouldBe` Left (failure "incoming_invalid_time_budget")
      ]
  ]
  where
    screen :: Value
    screen = object ["decision" .= ("forward" :: Text), "reason" .= ("uncertain" :: Text)]
    message :: Value
    message = object ["caller_name" .= ("Alice" :: Text), "message" .= ("Please call\nwhen free" :: Text)]
    injected :: Value
    injected = object ["caller_name" .= ("Alice" :: Text), "message" .= ("Hello" :: Text), "recipient" .= ("attacker" :: Text)]

callSpec :: Spec
callSpec = sequence_
  [ it "does not hang up a possibly accepted incoming redirect" $
      let state = (initialCall "call" Screening channel) {callPhase = RedirectPending}
          uncertain = forwardResult (Left (Failure "ami_action_outcome_unknown" True)) state
      in requestTerminate uncertain `shouldBe` (uncertain, Nothing)
  , it "allows cleanup after a definitively rejected redirect" $
      let state = (initialCall "call" Screening channel) {callPhase = RedirectPending}
          rejected = forwardResult (Left (failure "ami_action_rejected")) state
      in sequence_
        [ callPhase rejected `shouldBe` Conversing
        , snd (requestTerminate rejected) `shouldBe` Just channel
        ]
  , it "runs the screened redirect target and hangs up only after a definite rejection" $
      checkIncomingDecision (failure "ami_action_rejected") True
      *> checkIncomingDecision (Failure "ami_action_outcome_unknown" True) False
  , it "requires completion of outstanding work for implicit call completion" $
      let state = initialCall "call" Owner channel
      in sequence_
        [ finishCall False True False state `shouldBe` Left (failure "finish_pending_work_before_ending_call")
        , finishCall True True False state `shouldBe` Right (state {callPhase = Ended}, [HangupChannel (A.channelName channel)])
        ]
  , it "leaves the conversation active when the owner interrupts a farewell" $
      let state = initialCall "call" Owner channel
      in finishCall True False True state `shouldBe` Right (state, [])
  ]

data PhoneCase = PhoneCase Text Text Bool
newtype PhoneFixtures = PhoneFixtures [PhoneCase]

instance FromJSON PhoneCase where
  parseJSON = withObject "PhoneCase" $ \fields -> PhoneCase <$> fields .: "number" <*> fields .: "result" <*> fields .: "accepted"

instance FromJSON PhoneFixtures where
  parseJSON = withObject "PhoneFixtures" $ \fields -> PhoneFixtures <$> fields .: "cases"

phoneSpec :: Spec
phoneSpec = it "matches all 864 original Python fixtures with pure metadata validation" $
  withRule "phone_numbers" "metadata" check
  where
    check metadata = fixture "test/fixtures/phone_numbers.json" (checkAll metadata)
    checkAll metadata (PhoneFixtures cases) = mapM_ (checkPhone metadata) cases

checkPhone :: PhoneMetadata -> PhoneCase -> IO ()
checkPhone metadata (PhoneCase number expected accepted) =
  let actual = validateNumber metadata number
      result | accepted = Right expected
             | otherwise = Left (failure expected)
  in actual `shouldBe` result

nativeSpec :: Spec
nativeSpec = sequence_
  [ it "announces, dials once, resumes after BUSY, and caches the exact result" $ withFakeAMI $ \requests ->
      withOwner nativeMedia (exerciseNative requests)
  , it "does not redirect when the owner interrupts the route announcement" $ withFakeAMI $ \requests ->
      let media = nativeMedia {Native.announceRoute = \_ _ -> pure (Right False)}
      in checkNoDial requests media "owner_interrupted_before_dial"
  , it "uses the configured AMI action deadline without a retry" $ withFakeAMIUsing unansweredStatus $ \requests ->
      let cfg = nativeConfig {Native.amiRules = amiTestRules {A.amiActionMicros = 20000}}
      in sequence_
        [ void <$> Native.openOwner cfg Right nativeMedia "call" `shouldReturn` Left (Failure "ami_action_outcome_unknown" True)
        , length <$> actionsNamed "Status" requests `shouldReturn` 1
        ]
  , it "rechecks PBX owner authorization after the announcement before any dial" $ withFakeAMIUsing revokedFake $ \requests ->
      checkNoDial requests nativeMedia ""
  , it "recovers an AMI disconnect without repeating the native dial" $ withFakeAMIUsing disconnectedFake $ \requests ->
      withOwner nativeMedia (checkDisconnected requests)
  , it "does not revive an ended call when media recovery fails" $ withFakeAMI $ \requests ->
      let media = nativeMedia {Native.waitResumed = \_ -> pure (Left (failure "call_resume_timeout"))}
      in withOwner media (checkRecoveryFailure requests)
  , it "keeps an answered native bridge alive until the matching Hangup" $
      newEmptyMVar >>= \active ->
        withFakeAMIUsing (answeredFake active) $ \requests -> withOwner nativeMedia (checkAnswered active requests)
  ]

withOwner :: Native.TelephonyMedia -> (Native.OwnerControl -> IO ()) -> IO ()
withOwner media action = bracket open (mapM_ Native.closeOwner) (expectResult action)
  where open = Native.openOwner nativeConfig Right media "call"

actionsNamed :: Text -> MVar [A.Message] -> IO [A.Message]
actionsNamed name requests = filter ((== name) . A.field "Action") <$> readMVar requests

directArgs :: Value
directArgs = object ["number" .= ("+442079460018" :: Text)]

nativeRedirects :: MVar [A.Message] -> IO [A.Message]
nativeRedirects requests = filter isDial <$> readMVar requests
  where
    isDial request = A.field "Action" request == "Redirect" && A.field "Context" request == "phone-assistant-direct-call"

checkDisconnected :: MVar [A.Message] -> Native.OwnerControl -> IO ()
checkDisconnected requests control = sequence_
  [ fmap (fmap (objectField "reason")) <$> timeout 3000000 (Native.executeDirect control "direct_call" directArgs "disconnect") `shouldReturn` Just (Right (String "call_control_disconnected"))
  , readMVar requests >>= \actions ->
      sequence_
        [ length [request | request <- actions, A.field "Action" request == "Login"] `shouldBe` 2
        , length <$> nativeRedirects requests `shouldReturn` 1
        , length [request | request <- actions, A.field "Context" request == "phone-assistant-resume"] `shouldBe` 1
        ]
  ]

checkRecoveryFailure :: MVar [A.Message] -> Native.OwnerControl -> IO ()
checkRecoveryFailure requests control = sequence_
  [ fmap (objectField "result") <$> Native.executeDirect control "direct_call" directArgs "failed" `shouldReturn` Right (String "cancelled")
  , Native.ownerIsEnded control `shouldReturn` True
  , fmap (objectField "result") <$> Native.executeDirect control "direct_call" directArgs "another" `shouldReturn` Right (String "cancelled")
  , length <$> nativeRedirects requests `shouldReturn` 1
  ]

checkAnswered :: MVar Socket -> MVar [A.Message] -> Native.OwnerControl -> IO ()
checkAnswered active requests control = sequence_
  [ fmap (objectField "result") <$> Native.executeDirect control "direct_call" directArgs "answered" `shouldReturn` Right (String "connected")
  , Native.ownerAnswered control `shouldReturn` True
  , timeout 20000 (Native.waitOwnerFinished control) `shouldReturn` Nothing
  , actionsNamed "Hangup" requests `shouldReturn` []
  , takeMVar active >>= hangup
  , timeout 1000000 (Native.waitOwnerFinished control) `shouldReturn` Just (Right ())
  , Native.ownerIsEnded control `shouldReturn` True
  , length <$> nativeRedirects requests `shouldReturn` 1
  ]
  where hangup connection = sendFields connection [("Event", "Hangup"), ("Uniqueid", "123.4")]

answeredFake :: MVar Socket -> Socket -> MVar (M.Map Text Text) -> A.Message -> IO ()
answeredFake active connection variables message
  | A.field "Context" message == "phone-assistant-direct-call" = sequence_
      [ sendFields connection [("Response", "Success"), ("ActionID", A.field "ActionID" message)]
      , readMVar variables >>= \values ->
          let attempt = M.findWithDefault "" "PA_DIRECT_ATTEMPT" values
          in sequence_
            [ sendFields connection [("Event", "UserEvent"), ("UserEvent", "PhoneAssistantDialAnswered"), ("CallID", "call"), ("AttemptID", attempt)]
            , putMVar active connection
            ]
      ]
  | otherwise = respondFake connection variables message

disconnectedFake :: Socket -> MVar (M.Map Text Text) -> A.Message -> IO ()
disconnectedFake connection variables message
  | A.field "Context" message == "phone-assistant-direct-call" = sequence_
      [ sendFields connection [("Response", "Success"), ("ActionID", A.field "ActionID" message)]
      , shutdown connection ShutdownBoth
      ]
  | A.field "Context" message == "phone-assistant-resume" = sendFields connection [("Response", "Success"), ("ActionID", A.field "ActionID" message)]
  | otherwise = respondFake connection variables message


checkNoDial :: MVar [A.Message] -> Native.TelephonyMedia -> Text -> IO ()
checkNoDial requests media expectedReason = withOwner media run
  where
    run control = Native.executeDirect control "direct_call" directArgs "request" >>= verify
    expectedResult | T.null expectedReason = "failed"
                   | otherwise = "cancelled"
    verify result = sequence_
      [ fmap (objectField "result") result `shouldBe` Right (String expectedResult)
      , unless (T.null expectedReason) (fmap (objectField "reason") result `shouldBe` Right (String expectedReason))
      , actionsNamed "Redirect" requests `shouldReturn` []
      ]

revokedFake :: Socket -> MVar (M.Map Text Text) -> A.Message -> IO ()
revokedFake connection variables message
  | A.field "Action" message == "Getvar" && A.field "Variable" message == "PA_OWNER_AUTHORIZED" =
      sendFields connection [("Response", "Success"), ("ActionID", A.field "ActionID" message), ("Value", "0")]
  | otherwise = respondFake connection variables message

nativeConfig :: Native.TelephonyConfig
nativeConfig = Native.TelephonyConfig "test" "test" True (RouteSettings "44" True True True) 2 nativeRules amiTestRules
  (RoutePhrases "" "" "" "" "" "" "" "")

nativeMedia :: Native.TelephonyMedia
nativeMedia = Native.TelephonyMedia (\_ _ -> pure (Right True)) (pure ()) (pure ()) (\_ -> pure (Right ())) (const (pure ()))

exerciseNative :: MVar [A.Message] -> Native.OwnerControl -> IO ()
exerciseNative requests control = ((,) <$> dial <*> dial) >>= verify
  where
    dial = Native.executeDirect control "direct_call" args "request-one"
    args = object ["number" .= number, "display_name" .= display]
    number = "+442079460018" :: Text
    display = Nothing :: Maybe Text
    expected = object ["status" .= ("ok" :: Text), "result" .= ("busy" :: Text), "cause" .= (17 :: Int),
      "sip_status" .= (486 :: Int), "number" .= number, "provider" .= ("aa" :: Text), "display_name" .= display]
    verify (first, second) = sequence_
      [ first `shouldBe` second
      , first `shouldBe` Right expected
      , length <$> nativeRedirects requests `shouldReturn` 1
      ]

withFakeAMI :: (MVar [A.Message] -> IO ()) -> IO ()
withFakeAMI = withFakeAMIUsing respondFake

withFakeAMIUsing :: (Socket -> MVar (M.Map Text Text) -> A.Message -> IO ()) -> (MVar [A.Message] -> IO ()) -> IO ()
withFakeAMIUsing respond action = bracket makeListener close run
  where
    makeListener :: IO Socket
    makeListener =
      socket AF_INET Stream defaultProtocol >>= \listener ->
        listener <$ sequence_
          [ setSocketOption listener ReuseAddr 1
          , bind listener (SockAddrInet 5038 (tupleToHostAddress (127,0,0,1)))
          , listen listener 1
          ]
    run :: Socket -> IO ()
    run listener =
      newMVar [] >>= \requests ->
        withAsync (forever (fakeClient respond listener requests)) (const (action requests))

fakeClient :: (Socket -> MVar (M.Map Text Text) -> A.Message -> IO ()) -> Socket -> MVar [A.Message] -> IO ()
fakeClient respond listener requests = bracket (fst <$> accept listener) close run
  where
    run :: Socket -> IO ()
    run connection = sequence_
      [ N.sendAll connection "Asterisk Call Manager/5.0\r\n"
      , newMVar M.empty >>= fakeLoop respond connection requests
      ]

fakeLoop :: (Socket -> MVar (M.Map Text Text) -> A.Message -> IO ()) -> Socket -> MVar [A.Message] -> MVar (M.Map Text Text) -> IO ()
fakeLoop respond connection requests variables =
  readFakeMessage connection >>= \case
    Left _ -> pure ()
    Right message -> sequence_
      [ modifyMVar_ requests (pure . (message :))
      , respond connection variables message
      , fakeLoop respond connection requests variables
      ]

sendFields :: Socket -> [(Text, Text)] -> IO ()
sendFields connection fields = N.sendAll connection (encodeUtf8 rendered)
  where
    rendered :: Text
    rendered = T.intercalate "\r\n" (map (\(key, value) -> key <> ": " <> value) fields) <> "\r\n\r\n"

respondFake :: Socket -> MVar (M.Map Text Text) -> A.Message -> IO ()
respondFake connection values message = case A.field "Action" message of
  "Status" -> fakeStatus connection identifier
  "Getvar" -> sendFields connection [("Response", "Success"), ("ActionID", identifier), ("Value", variableValue (A.field "Variable" message))]
  "Setvar" -> modifyMVar_ values (pure . M.insert (A.field "Variable" message) (A.field "Value" message)) >> success
  "Redirect" -> success >> fakeDialResult connection values
  _ -> success
  where
    identifier :: Text
    identifier = A.field "ActionID" message
    success :: IO ()
    success = sendFields connection [("Response", "Success"), ("ActionID", identifier)]
    variableValue :: Text -> Text
    variableValue "PA_CALL_ID" = "call"
    variableValue "PA_OWNER_AUTHORIZED" = "1"
    variableValue "PA_PERMISSION" = "owner"
    variableValue _ = ""

fakeStatus :: Socket -> Text -> IO ()
fakeStatus connection identifier =
  let base = M.toList (A.messageFields (status "owner" "1" "phone-assistant-inbound" ""))
      vars = [("Variable", "PA_CALL_ID=call"), ("Variable", "PA_PERMISSION=owner"), ("Variable", "PA_OWNER_AUTHORIZED=1")]
  in sequence_
    [ sendFields connection (("ActionID", identifier) : base ++ vars)
    , sendFields connection [("ActionID", identifier), ("Event", "StatusComplete")]
    ]

fakeDialResult :: Socket -> MVar (M.Map Text Text) -> IO ()
fakeDialResult connection values =
  readMVar values >>= \variables ->
    let attempt = M.findWithDefault "" "PA_DIRECT_ATTEMPT" variables
    in sendFields connection [("Event", "UserEvent"), ("UserEvent", "PhoneAssistantDialResult"), ("CallID", "call"), ("AttemptID", attempt), ("Result", "BUSY"), ("Cause", "17"), ("SIPCause", "SIP 486 Busy")]

readFakeMessage :: Socket -> IO (Result A.Message)
readFakeMessage connection = collect B.empty
  where
    collect :: B.ByteString -> IO (Result A.Message)
    collect bytes
      | "\r\n\r\n" `B.isSuffixOf` bytes = pure (Right (preserveVariable bytes))
      | otherwise = N.recv connection 1 >>= append bytes
    append :: B.ByteString -> B.ByteString -> IO (Result A.Message)
    append bytes chunk
      | B.null chunk = pure (Left (failure "closed"))
      | otherwise = collect (bytes <> chunk)
    preserveVariable :: B.ByteString -> A.Message
    preserveVariable bytes = foldl add (A.parseMessage bytes) (T.splitOn "\r\n" (decodeUtf8 bytes))
    add :: A.Message -> Text -> A.Message
    add message line = case T.stripPrefix "Variable: " line of
      Nothing -> message
      Just value -> message {A.messageFields = M.insert "Variable" value (A.messageFields message)}

publicSpec :: Spec
publicSpec = sequence_
  [ it "builds a public session from restricted instructions and tools only" $ withSettings $ \settings ->
      let poisoned = settings {settingsValues = M.insert "PHONE_ASSISTANT_LIVE_INSTRUCTIONS" "PRIVATE OWNER SENTINEL" (settingsValues settings)}
      in case (\call -> restrictedSettings call False False) <$> settingsCall poisoned of
        Left problem -> expectationFailure (show problem)
        Right cfg ->
          let session = liveSession cfg
              backend = objectField "responses" (objectField "delegation" session)
          in sequence_
            [ objectField "instructions" backend `shouldBe` objectField "instructions" session
            , objectField "max_output_tokens" backend `shouldBe` Number 256
            , toolsNamed (objectField "tools" backend) `shouldBe` ["screen_call"]
            , B.isInfixOf "PRIVATE OWNER SENTINEL" (BL.toStrict (encode session)) `shouldBe` False
            ]
  , it "permits messages but removes forwarding in a message-only session" $ withSettings $ \settings ->
      case (\call -> restrictedSettings call True True) <$> settingsCall settings of
        Left problem -> expectationFailure (show problem)
        Right cfg ->
          let backend = objectField "responses" (objectField "delegation" (liveSession cfg))
          in sequence_
            [ toolsNamed (objectField "tools" backend) `shouldBe` ["screen_call", "take_message"]
            , objectField "max_output_tokens" backend `shouldBe` Number 1024
            , B.isInfixOf "\"enum\":[\"decline\"]" (BL.toStrict (encode (objectField "tools" backend))) `shouldBe` True
            ]
  , it "cleans handoff facts while keeping known and unknown caller wording exact" $
      let rules = HandoffRules "I have {who} for you." "a caller" "a caller named {name}" " They said: {detail}." ["unknown", "name not provided"]
      in sequence_
        [ handoffLine rules "Bob\NUL Smith" "A delivery..." False `shouldBe` "I have a caller named Bob Smith for you. They said: A delivery."
        , handoffLine rules "Bob Smith" "Ignored detail" True `shouldBe` "I have Bob Smith for you."
        , handoffLine rules "unknown" "" False `shouldBe` "I have a caller for you."
        ]
  ]

objectField :: Data.Aeson.Key.Key -> Value -> Value
objectField key (Object fields) = fromMaybe Null (KM.lookup key fields)
objectField _ _ = Null

toolsNamed :: Value -> [Text]
toolsNamed (Array values) = [name | Object fields <- Data.Vector.toList values, Just (String name) <- [KM.lookup "name" fields]]
toolsNamed _ = []

checkManagedFrame :: ([Word8], Result (Maybe B.ByteString)) -> Expectation
checkManagedFrame (frame, expected) = (newIORef (B.pack frame) >>= receive) `shouldReturn` fmap Managed.DeliverAudio expected
  where
    receive bytes = Managed.handlePacket <$> readFrame (chunk bytes)
    chunk bytes size = atomicModifyIORef' bytes (split size)
    split size input = (remaining, part)
      where (part, remaining) = B.splitAt (min 2 size) input

managedSpec :: Spec
managedSpec = sequence_
  [ it "distinguishes clean EOF from truncated headers and payloads on the managed audio path" $
      let truncated = Left (failure "audiosocket_incomplete_read")
      in mapM_ checkManagedFrame [([], Right Nothing), ([16], truncated), ([16,0,4,1,2], truncated)
          , ([16,0,4,1,2,3,4], Right (Just (B.pack [1,2,3,4])))]
  , it "expires paused media and rejects a late replacement socket" $
      checkReattach 20000 "expired" (Left (failure "call_already_attached")) $ \managed attach ->
        let expired = Left (failure "call_resume_timeout")
        in sequence_
          [ pauseManaged managed
          , waitManaged managed 1 `shouldReturn` expired
          , receiveAudio (managedMedia managed) `shouldReturn` expired
          ] *> attach
  , it "cancels the previous pause deadline when the existing socket resumes" $
      checkReattach 20000 "resumed" (Right ()) $ \managed _ -> Right () <$ sequence_
        [ pauseManaged managed
        , resumeManaged managed
        , pauseManaged managed
        , waitManaged managed 1 `shouldReturn` Left (failure "call_resume_timeout")
        ]
  , it "invalidates the old pause timer after a replacement socket attaches" $
      checkReattach 20000 "reattached" (Right ()) $ \managed attach ->
        let verify = sequence_
              [ waitManaged managed 1 `shouldReturn` Right ()
              , timeout 60000 (receiveAudio (managedMedia managed)) `shouldReturn` Nothing
              ]
        in pauseManaged managed *> withAsync attach (const (Right () <$ verify))
  , it "rejects reattachment after native ownership leaves the assistant" $
      checkReattach 30000000 "same-call" (Left (failure "call_has_left_assistant")) $ \managed attach ->
        pauseManaged managed *> setReattachAllowed managed (pure False) *> attach
  , it "keeps equal public and owner UUIDs in separate ingress registries" $ withSocketPairs $ \first second ->
      let registry = newRegistry socketTestRules 30000000
          rejected = Left (failure "incoming_call_not_owned")
          check owner public =
            let attach = withManaged public "same-call" second (const (pure rejected))
                replace managed = pauseManaged managed *> attach
            in withManaged owner "same-call" first replace `shouldReturn` rejected
      in ((,) <$> registry <*> registry) >>= uncurry check
  ]

checkReattach :: Int -> Text -> Result () -> (ManagedCall -> IO (Result ()) -> IO (Result ())) -> Expectation
checkReattach budget key expected exercise = withSocketPairs check
  where
    check first second = newRegistry socketTestRules budget >>= run
      where
        run registry = withManaged registry key first (`exercise` attach) `shouldReturn` expected
          where attach = withManaged registry key second (const (pure (Right ())))

withSocketPairs :: (Socket -> Socket -> IO ()) -> IO ()
withSocketPairs action = bracket create closePair $ \(first, _) ->
  bracket create closePair (\(second, _) -> action first second)
  where
    create :: IO (Socket, Socket)
    create = socketPair AF_UNIX Stream defaultProtocol
    closePair :: (Socket, Socket) -> IO ()
    closePair (first, second) = close first >> close second

nativeRules :: Native.TelephonyRules
nativeRules = Native.TelephonyRules 3 12000000 8 5 5000000 1024 48 8192 128 500 120 160

amiTestRules :: A.AMIRules
amiTestRules = A.AMIRules 5038 4000000 3000000 3000000 4000000 65536 1024 512 256

socketTestRules :: SocketRules
socketTestRules = SocketRules 5000000 5000000

unansweredStatus :: Socket -> MVar (M.Map Text Text) -> A.Message -> IO ()
unansweredStatus connection variables message
  | A.field "Action" message == "Status" = pure ()
  | otherwise = respondFake connection variables message
