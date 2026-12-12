{-# LANGUAGE OverloadedStrings #-}
module LiveSpec (spec) where

import Baerbel.Core.Concurrent (hasElapsed)
import Baerbel.Core.Background (BackgroundRules(..), Progress(..), progressStep)
import qualified Data.Set as Set
import qualified Baerbel.Runtime.Config as Config
import qualified Baerbel.Runtime.Ringback as Ring
import qualified Data.Map.Strict as Map
import qualified Baerbel.Runtime.Pin as Pin
import qualified Baerbel.Runtime.EndCall as End
import Control.Concurrent.Async (withAsync, wait)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (finally)
import System.Timeout (timeout)
import Data.IORef (newIORef, readIORef, writeIORef)
import qualified Data.Text as T
import Baerbel.Core.Error (Failure(..), failure)
import Baerbel.Core.JSON (field)
import Baerbel.Runtime.Session (startTakingNotes)
import Control.Concurrent.STM (newTVarIO, readTVarIO)
import Baerbel.Runtime.Live
import Baerbel.Core.Protocol
import Baerbel.Runtime.Speech
import Data.Aeson (Value(..), object, (.=), toJSON)
import qualified Data.ByteString as BS
import Data.Either (fromRight, isLeft)
import Control.Monad (foldM, forM_, when)
import Baerbel.Core.Config (languageIds, baseLanguage)
import Baerbel.Core.Accounts (AccountConfig(greetingText))
import Baerbel.Core.Call (Call(..), partyLanguage)
import Baerbel.Core.Session (buildSessionWithProfile, ownText, salutation)
import Baerbel.Core.Wording (Wording(greetingDefault, identity))
import Data.Text (Text)
import Data.Time (UTCTime(..), fromGregorian, secondsToDiffTime)
import Test.Hspec
import qualified LiveCloseSpec
import qualified PacingSpec
import qualified PinVerificationSpec
import TestSupport (settingsCall, withGlobal, fixture)

limits :: ToolLimits
limits = ToolLimits 8 16 128 16000

event :: Text -> Value -> Value
event delegation inner = object ["delegation_id" .= delegation, "event" .= inner]

created :: Value
created = event "d1" (object ["type" .= ("response.created" :: Text), "response" .= object ["id" .= ("r1" :: Text)]])

callEvent :: Text -> Text -> Value
callEvent name args = event "d1" (object ["type" .= ("response.output_item.done" :: Text),
  "response_id" .= ("r1" :: Text), "item" .= object ["type" .= ("function_call" :: Text),
  "call_id" .= ("c1" :: Text), "name" .= name, "arguments" .= args]])

completed :: Text -> Value
completed kind = event "d1" (object ["type" .= kind, "response" .= object ["id" .= ("r1" :: Text)]])

advance :: [Value] -> Either Failure (ToolState, [ToolBatch])
advance = foldM step (emptyToolState, [])
  where
    step (state, work) item = append <$> stepTools limits item state
      where append (next, added) = (next, work ++ added)

spec :: Spec
spec = sequence_
  [ LiveCloseSpec.spec
  , PacingSpec.spec
  , describe "Live setup classification" $
      it "distinguishes startup, provider failure, closure and unrelated events" $
        let classify kind = observeStarted (object ["type" .= (kind :: Text)])
        in map classify ["session.started", "error", "session.closed", "session.input_transcript.delta"]
          `shouldBe` [Right True, Left (failure "live_setup_rejected"), Left (failure "live_closed_before_start"), Right False]
  , describe "Announcement transcript updates" $ sequence_
      [ it "does not request a state write for unrelated or malformed events" $
          let unrelated = object ["type" .= ("session.started" :: Text), "delta" .= ("ignored" :: Text)]
              malformed = object ["type" .= ("session.output_transcript.delta" :: Text), "delta" .= (1 :: Int)]
          in map (fmap ($ "existing") . appendTranscript) [unrelated, malformed] `shouldBe` [Nothing, Nothing]
      , it "appends valid output while retaining the existing transcript bound" $
          let eventValue = object ["type" .= ("session.output_transcript.delta" :: Text), "delta" .= ("new" :: Text)]
              previous = T.replicate 2000 "x"
              expected = T.replicate 1997 "x" <> "new"
          in fmap ($ previous) (appendTranscript eventValue) `shouldBe` Just expected
      ]
  , describe "Live tool transactions" $ sequence_
      [ it "does not execute a tool until its response completes" $
          let result = advance [created, callEvent "gmail_send" "{}"]
          in fmap (map toolName . concatMap batchCalls . snd) result `shouldBe` Right []
      , it "submits exactly the completed response batch" $
          let result = advance [created, callEvent "gmail_send" "{}", completed "response.completed"]
          in fmap (map toolName . concatMap batchCalls . snd) result `shouldBe` Right ["gmail_send"]
      , it "rejects reuse of a call ID with different arguments" $
          let result = advance [created, callEvent "gmail_send" "{}", callEvent "gmail_send" "{\"changed\":true}"]
          in result `shouldBe` Left (failure "live_tool_id_reused")
      , it "ignores an exact replay after a completed batch" $
          let result = advance [created, callEvent "gmail_send" "{}", completed "response.completed", completed "response.completed"]
          in fmap (length . snd) result `shouldBe` Right 1
      , it "never executes partial actions after response failure" $
          let result = advance [created, callEvent "gmail_send" "{}", completed "response.failed"]
          in sequence_
            [ fmap (length . snd) result `shouldBe` Right 0
            , fmap (cachedOutput "c1" . fst) result `shouldSatisfy` either (const False) (/= Nothing)
            ]
      , it "rejects function calls without an open response" $
          stepTools limits (callEvent "gmail_send" "{}") emptyToolState `shouldSatisfy` isLeft
      , it "retains completed receipts for executor deduplication" $
          let receipt = object ["status" .= ("ok" :: Text)]
              state = rememberOutput "c1" receipt emptyToolState
          in cachedOutput "c1" state `shouldBe` Just receipt
      ]
  , describe "PCM streaming" $ sequence_
      [ it "keeps the remainder when arbitrary packets split a frame" $
          let bytes = BS.replicate 327 1
              (frames, rest) = splitFrames 320 bytes
          in (map BS.length frames `shouldBe` [320]) *> (BS.length rest `shouldBe` 7)
      , it "round trips signed little-endian PCM16 boundaries" $
          let samples = [-32768, -1, 0, 1, 32767]
          in decodePCM (encodePCM samples) `shouldBe` Right samples
      , it "rejects incomplete PCM samples" $ decodePCM (BS.singleton 0) `shouldSatisfy` isLeft
      , it "rejects invalid base64 output audio" $
          decodeAudio (object ["delta" .= ("not base64!" :: Text)]) `shouldSatisfy` isLeft
      , it "distinguishes low noise from audible output" $ sequence_
          [ audiblePCM (encodePCM [0, 20, -20]) `shouldBe` False
          , audiblePCM (encodePCM [0, 1000, -1000]) `shouldBe` True
          ]
      , it "resamples 8 kHz PCM to 24 kHz through native HQ soxr" $
          let pcm = encodePCM (replicate 800 1000)
              stream converter = liftA2 (<>) <$> resample converter pcm False <*> resample converter BS.empty True
          in fmap BS.length <$> withResampler 8000 24000 stream `shouldReturn` Right 4800
      ]
  , describe "session permission boundary" $
      let owner = object ["name" .= ("gmail_search" :: Text)]
          screening = object ["name" .= ("screen_call" :: Text)]
          message = object ["name" .= ("take_message" :: Text)]
          tools = [owner, screening, message, object ["type" .= ("web_search" :: Text)]]
          session = SessionSettings Owner "gpt-live-1" "willow" "voice" "gpt-6.2-sol" "backend" "low" "priority" 100 tools 24000
          responses role = field "delegation" (sessionConfig session {sessionRole = role}) >>= field "responses"
      in sequence_
        [ it "restricts public sessions to screening and messages" $ allowedTools Restricted tools `shouldBe` [screening, message]
        , it "gives announcements no tools" $ allowedTools Announcement tools `shouldBe` []
        , it "preserves owner tool ordering" $ allowedTools Owner tools `shouldBe` tools
        , it "does not inject an empty greeting" $ greetingCommand "Say {greeting}" "" `shouldBe` Nothing
        , it "configures Sol with low reasoning and priority for managed delegation" $
            let backend = responses Owner
            in sequence_
              [ (backend >>= field "model") `shouldBe` Just (String "gpt-6.2-sol")
              , (backend >>= field "reasoning" >>= field "effort") `shouldBe` Just (String "low")
              , (backend >>= field "service_tier") `shouldBe` Just (String "priority")
              ]
        , it "retains the restricted tool boundary when priority is selected" $
            let backend = responses Restricted
            in sequence_
              [ (backend >>= field "service_tier") `shouldBe` Just (String "priority")
              , (backend >>= field "tools") `shouldBe` Just (toJSON [screening, message])
              ]
        , it "keeps announcements on client delegation without a backend tier" $
            let configured = sessionConfig session {sessionRole = Announcement}
                client = object ["type" .= ("client" :: Text)]
            in field "delegation" configured `shouldBe` Just client
        ]
  , it "starts meeting turn collection only after the complete notice" $
      let check active (notice, result, expected) =
            (startTakingNotes active (pure notice) `shouldReturn` result) *> (readTVarIO active `shouldReturn` expected)
          timedOut = Left (failure "announcement_timeout")
          scenarios = [(timedOut, Left (failure "announcement_timeout"), False),
            (Right False, Left (failure "announcement_incomplete"), False), (Right True, Right (), True)]
          run active = mapM_ (check active) scenarios
      in newTVarIO False >>= run
  , describe "local PIN state" $ sequence_
      [ it "clears digits with star and never submits an overlong PIN" $
          let entered = Pin.PinState "12345678" False False
              (overflow, _) = Pin.keypadStep 8 "9" entered
              (_, submitted) = Pin.keypadStep 8 "#" overflow
          in sequence_
            [ submitted `shouldBe` Just BS.empty
            , fst (Pin.keypadStep 8 "*" entered) `shouldBe` Pin.emptyPinState
            ]
      , it "ignores spoken-looking data and non-keypad control bytes" $
          Pin.keypadStep 8 "verified" Pin.emptyPinState `shouldBe` (Pin.emptyPinState, Nothing)
      , it "requires exactly the original PBKDF2 hash format" $
          let uppercase = "pbkdf2_sha256:600000:" <> T.replicate 32 "A" <> ":" <> T.replicate 64 "0"
          in sequence_
            [ isLeft (Pin.parsePinHash "pbkdf2_sha256:1:0000:0000") `shouldBe` True
            , isLeft (Pin.parsePinHash uppercase) `shouldBe` True
            ]
      , it "keeps PIN retry notification off the audio reader and cancels it on close" $
          let hash = "pbkdf2_sha256:600000:" <> T.replicate 32 "0" <> ":" <> T.replicate 64 "0"
              config = Pin.PinConfig (Pin.PinRules ["gmail_"] 60000000 4 8) (String "prompt") (String "incorrect") (String "verified")
              exercise gate = timeout 1000000 (finally (exercisePin gate) (Pin.closePin gate))
              check parsed = (Pin.newPinGate (Just (config parsed)) >>= exercise) `shouldReturn` Just (Left (failure "pin_unavailable"))
          in either (expectationFailure . show) check (Pin.parsePinHash hash)
      ]
  , PinVerificationSpec.spec
  , describe "owner call ending" $
      let ready = End.EndContext True False False False False
          checkHangup result expected = newIORef False >>= \ended ->
            let hangup = Right () <$ writeIORef ended True
                effects = End.EndEffects (\_ _ -> pure result) hangup (pure ())
                config = End.EndConfig "Goodbye" "Goodbye" 100000
                execute = End.executeEndCall config (pure ready) effects End.OwnerRequested
            in execute *> readIORef ended `shouldReturn` expected
          reason value = object ["reason" .= (value :: Text)]
      in sequence_
        [ it "requires an explicit supported reason" $ sequence_
            [ End.parseEndReason (object []) `shouldSatisfy` isLeft
            , (End.parseEndReason (reason "owner_requested") >>= End.checkEndRequest ready) `shouldBe` Right End.OwnerRequested
            ]
        , it "blocks inferred endings while notes or other tools are pending" $
            let busy = ready {End.endNotesPending = True}
            in sequence_
              [ End.checkEndRequest busy End.ConversationComplete `shouldSatisfy` isLeft
              , End.checkEndRequest busy End.OwnerRequested `shouldBe` Right End.OwnerRequested
              ]
        , it "does not end a public or natively bridged call" $ sequence_
            [ End.checkEndRequest (ready {End.endOwner = False}) End.OwnerRequested `shouldSatisfy` isLeft
            , End.checkEndRequest (ready {End.endPaused = True}) End.OwnerRequested `shouldSatisfy` isLeft
            ]
        , it "preserves the call if the owner interrupts the farewell" $
            checkHangup (Right False) False
        , it "still hangs up when the bounded farewell fails" $
            checkHangup (Left (failure "provider_failed")) True
        ]
  , describe "announcement completion" $ sequence_
      [ it "waits for delivered speech to finish and the exact quiet interval to elapse" $
          let ready now = announcementReady False "Goodbye" 600000 now "Goodbye!" (Just 1000000000)
          in sequence_
            [ map ready [999999999, 1000000000, 1599999999, 1600000000]
                `shouldBe` [False, False, False, True]
            , announcementReady False "Goodbye" 600000 1600000000 "Goodbye!" Nothing `shouldBe` False
            ]
      , it "retains different transcript rules for interruptible and one-shot playback" $
          let ready marker = announcementReady marker "Goodbye" 600000 1600000000 "Goodbye. Extra words" (Just 1000000000)
          in map ready [False, True] `shouldBe` [False, True]
      , it "recognizes contractions and normalized accented names" $ sequence_
          [ announcementComplete True "I will connect you now" "I'll connect you now." `shouldBe` True
          , spokenWords "Bärbel, I'm ready" `shouldBe` ["barbel", "i", "am", "ready"]
          ]
      , it "normalizes only complete GPT-Live model names" $ sequence_
          [ spokenWords "G.P.T. Live One" `shouldBe` ["gpt", "live", "1"]
          , spokenWords "Live One" `shouldBe` ["live", "one"]
          ]
      , it "requires the complete ending for one-shot announcements" $ sequence_
          [ announcementComplete False "What can I do for you" "What can I do for you?" `shouldBe` True
          , announcementComplete False "What can I do for you" "What can I do for you? Extra words" `shouldBe` False
          , announcementComplete True "Bye bye" "Okay. Bye bye!" `shouldBe` True
          ]
      ]
  , describe "startup ringback" $
      it "uses the original UK cadence without mixing silence into speech" $
        let rules = Ring.RingRules [400, 450] 1200 160 8000 20000 150 [(0,20),(30,50)]
        in sequence_
          [ map (audiblePCM . Ring.ringFrame rules) [0,19,20,29,30,49,50,149,150] `shouldBe`
              [True,True,False,False,True,True,False,False,True]
          , BS.length (Ring.ringFrame rules 0) `shouldBe` 320
          ]
  , describe "provider handoff recovery" $ sequence_
      [ it "never executes partial tools after an incomplete handoff" $
          let recovered = fmap (abandonUncommitted (maxToolCalls limits) . fst) (advance [created, callEvent "gmail_send" "{}"])
          in fmap (cachedOutput "c1") recovered `shouldSatisfy` either (const False) (/= Nothing)
      , it "preserves already committed work and its existing deduplication state" $
          let recovered = fmap (abandonUncommitted (maxToolCalls limits) . fst) (advance [created, callEvent "gmail_send" "{}", completed "response.completed"])
          in fmap (cachedOutput "c1") recovered `shouldBe` Right Nothing
      , it "recovers only the exact known provider error and never recursive notices" $
          let message ident = object ["error" .= object ["type" .= ("invalid_request_error" :: Text),
                "code" .= ("invalid_request_error" :: Text), "message" .= ("Responses handoff incomplete." :: Text),
                "param" .= Null, "client_event_id" .= (ident :: Text)]]
          in sequence_
            [ recoverable Set.empty (message "server") `shouldBe` True
            , recoverable (Set.singleton "notice") (message "notice") `shouldBe` False
            , recoverable Set.empty (object ["error" .= object ["message" .= ("other" :: Text)]]) `shouldBe` False
            ]
      ]
  , describe "concurrent quiet-time observation" $
      it "does not underflow when playback advances after the clock snapshot" $ sequence_
        [ hasElapsed 600000 1000000000 1000000001 `shouldBe` False
        , hasElapsed 600000 1600000000 1000000000 `shouldBe` True
        ]
  , describe "background progress" $
      let rules = BackgroundRules 500000 6000000 20000000 "active" "idle" "working" "recover" "retry"
      in sequence_
        [ it "announces state changes before offering a quiet-time update" $
            let (progress, changes) = progressStep rules 1000000000 1000000000 True False (Progress False 0)
                (_, beforeQuiet) = progressStep rules 2000000000 1000000000 True False progress
                (_, ready) = progressStep rules 7000000000 1000000000 True False progress
            in sequence_
              [ length changes `shouldBe` 1
              , beforeQuiet `shouldBe` []
              , length ready `shouldBe` 1
              ]
        , it "suppresses spoken updates during private input, notes and native actions" $
            let (_, messages) = progressStep rules 10000000000 0 True True (Progress True 0)
            in messages `shouldBe` []
        ]
  , describe "configured voices and default languages" $
      it "names every portal voice in its opening and opens each language in that language" $
        withGlobal checkVoiceLanguages
  , describe "configured salutations" $
      it "greets by the hour in the configured time zone" $
        withGlobal $ \global ->
          let owner = Config.resolveSettings global (Config.User Map.empty)
              at hour = UTCTime (fromGregorian 2026 11 29) (secondsToDiffTime (hour * 3600))
              greet hour = (`salutation` at hour) <$> settingsCall owner
          in map greet [3, 13, 19] `shouldBe` map Right ["Good morning", "Good afternoon", "Good evening"]
  , describe "configured number languages" $
      it "starts calls with others in their number's language and keeps the owner's default otherwise" $
        withGlobal checkNumberLanguages
  , describe "configured session payloads" $ sequence_
      [ it "matches the complete default session at a fixed clock" $
          checkSession "live-session.json" defaultSession
      , it "matches every enabled owner policy and tool at the UK DST transition" $
          checkSession "live-integrated-session.json" integratedSession
      ]
  ]

checkSession :: FilePath -> (Config.Global -> Either Failure Value) -> Expectation
checkSession file session = withGlobal $ \global ->
  fixture ("test/fixtures/" <> file) $ \expected -> session global `shouldBe` Right expected

defaultSession :: Config.Global -> Either Failure Value
defaultSession values = render <$> settingsCall settings
  where
    settings = Config.resolveSettings values (Config.User (Map.singleton "INCOMING_OWNER_NAME" "Stefan"))
    tools = Config.toolDefinitions settings "WEB_SEARCH_TOOLS" ++ Config.toolDefinitions settings "HELP_TOOLS"
    now = UTCTime (fromGregorian 2026 11 19) (secondsToDiffTime 43200)
    render call = sessionConfig (buildSessionWithProfile call now "" tools)

-- Everything is read from configuration: the portal shortlist, each voice's
-- catalogue name, the language ids and the base language.
checkVoiceLanguages :: Config.Global -> Expectation
checkVoiceLanguages global = sequence_
  [ length named `shouldBe` length shortlist
  , forM_ named $ \(voice, name) -> forM_ (languageIds global) $ \language ->
      case (opening voice language, opening voice base) of
        (Right (introduction, greeting), Right baseline) -> sequence_
          [ introduction `shouldSatisfy` T.isInfixOf name
          , greeting `shouldSatisfy` T.isInfixOf name
          , when (language /= base) $ (introduction `shouldNotBe` fst baseline) *> (greeting `shouldNotBe` snd baseline)
          ]
        failed -> expectationFailure (T.unpack (voice <> "/" <> language) <> ": " <> show failed)
  ]
  where
    defaults = Config.resolveSettings global (Config.User Map.empty)
    shortlist = fromRight [] (Config.rule defaults "live" "portal_voices") :: [Text]
    catalogue = fromRight [] (Config.rule defaults "live" "voices") :: [Map.Map Text Text]
    named = [(voice, name) | row <- catalogue, Just voice <- [Map.lookup "id" row], voice `elem` shortlist, Just name <- [Map.lookup "name" row]]
    base = fromRight "" (baseLanguage global)
    opening voice language = (\call -> (identity (callWording call), ownText call greetingText greetingDefault)) <$> settingsCall chosen
      where chosen = Config.resolveSettings global (Config.User (Map.fromList [("OPENAI_LIVE_VOICE", voice), ("PHONE_ASSISTANT_DEFAULT_LANGUAGE", language)]))

-- The prefixes and languages come from configuration; the digits appended to a
-- prefix are fictional and nothing is dialled.
checkNumberLanguages :: Config.Global -> Expectation
checkNumberLanguages global = sequence_
  [ table `shouldNotBe` Map.empty
  , forM_ (Map.toList table) $ \(prefix, language) ->
      partyLanguage table [prefix <> "0000000"] `shouldBe` Just language
  , map (partyLanguage table) [[], ["+0000000000"]] `shouldBe` [Nothing, Nothing]
  ]
  where
    owner = Config.resolveSettings global (Config.User Map.empty)
    table = fromRight Map.empty (Config.rule owner "live" "number_languages") :: Map.Map Text Text

integratedSession :: Config.Global -> Either Failure Value
integratedSession global = (\call -> sessionConfig (buildSessionWithProfile call now "PROFILE CONTEXT" tools)) <$> settingsCall settings
  where
    tools = concatMap (Config.toolDefinitions settings) ["WEB_SEARCH_TOOLS", "PROFILE_TOOLS", "WINDGURU_TOOLS",
      "WINDGURU_SET_TOOL", "GMAIL_TOOLS", "OWNER_NOTE_TOOLS", "CALENDAR_TOOLS", "MAPS_TOOLS", "CONTACTS_TOOLS",
      "DIRECT_CALL_TOOLS", "END_CALL_TOOLS", "HELP_TOOLS"]
    day = fromGregorian 2026 3 29
    time = secondsToDiffTime 43200
    now = UTCTime day time
    pin = "pbkdf2_sha256:600000:" <> T.replicate 32 "0" <> ":" <> T.replicate 64 "0"
    user = Config.User (Map.fromList [("PHONE_ASSISTANT_PRIVATE_PIN_HASH", pin), ("INCOMING_OWNER_NAME", "Stefan")])
    settings = Config.resolveSettings global user

exercisePin :: Pin.PinGate -> IO (Either Failure ())
exercisePin gate = signals >>= run
  where
    signals = (,,) <$> newEmptyMVar <*> newEmptyMVar <*> newEmptyMVar
    run (prompted, retrying, blocked) = withAsync (Pin.prepareTool gate send "gmail_search") retry
      where
        send command = Right () <$ notify command
        notify (String "prompt") = putMVar prompted ()
        notify _ = putMVar retrying () *> takeMVar blocked
        retry worker = takeMVar prompted *> Pin.feedDigit gate "#" *> takeMVar retrying *> Pin.closePin gate *> wait worker
