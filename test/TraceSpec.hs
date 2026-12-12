module TraceSpec (spec) where

import Baerbel.Core.JSON (textField)
import Baerbel.Core.Logging (Traced(..), TranscriptCall(..), TranscriptLine(..), transcriptEvent, transcriptLines)
import Baerbel.Runtime.Store.Database (AccountStore(..))
import Baerbel.Runtime.Store.Trace (callTranscript, saveTrace, transcriptCalls)
import Baerbel.Runtime.Trace (CallRole(..), observeCall, reportEvent, withTrace)
import Baerbel.Core.Error (Failure, failure)
import Baerbel.Runtime.Usage (meteredCall, meterReport)
import Control.Monad (void, when)
import Data.Aeson (Value, object, toJSON, (.=))
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Data.Time (UTCTime(..), addUTCTime, getCurrentTime)
import Database.PostgreSQL.Simple (Only(..), execute_, query_)
import TestDatabase (withTestAccount)
import Test.Hspec
import TestSupport (withSection)

spec :: Spec
spec = describe "call trace" (retention *> turns *> adminCalls *> liveCalls *> failedCall)

retention :: Spec
retention =
  it "keeps an account's events in order, drops old ones and leaves out the service's own" $ withTestAccount $ \store connection ->
    let spoken report = mapM_ (\word -> report "live_transcript" ["account" .= test, "call_id" .= call, "delta" .= word]) (["Grüß", " dich"] :: [Text])
        test = "test" :: Text
        call = "call-1" :: Text
    in sequence_
      [ void (execute_ connection "INSERT INTO call_trace (user_id,at,event,fields) VALUES ('test',now()-interval '15 days','old','{}'),('test',now()-interval '13 days','recent','{}')")
      , withTrace (saveTrace (accountDatabase store) 14) (\_ _ -> pure ()) (\reports -> reportEvent reports "server_started" [] >> spoken (reportEvent reports))
      , query_ connection "SELECT event, call_id, fields::text FROM call_trace ORDER BY id" >>= \rows ->
          rows `shouldBe`
            ([ ("recent", Nothing, "{}"), ("live_transcript", Just call, "{\"delta\": \"Grüß\"}")
             , ("live_transcript", Just call, "{\"delta\": \" dich\"}") ] :: [(Text, Maybe Text, Text)])
      ]

chunk :: Text -> Text -> Value
chunk speaker delta = object ["speaker" .= speaker, "delta" .= delta]

turns :: Spec
turns = it "labels each turn once, preserving spaces and rejecting non-speech fields" $
  let parts = [chunk "user" "Grüß", chunk "user" " ", chunk "user" "dich!", chunk "unknown" "omit",
               chunk "assistant" "Hello", chunk "assistant" ".", object ["speaker" .= ("user" :: Text)], chunk "user" "Bye"]
      line speaker text = object ["speaker" .= (speaker :: Text), "text" .= (text :: Text)]
  in toJSON (transcriptLines parts) `shouldBe` toJSON [line "caller" "Grüß dich!", line "assistant" "Hello.", line "caller" "Bye"]

adminCalls :: Spec
adminCalls = it "lists retained calls across accounts and isolates their ordered transcripts by account and call" $
  withTestAccount $ \store connection -> execute_ connection addOther *> (getCurrentTime >>= check (accountDatabase store))
  where
    addOther = "INSERT INTO users (id,user_type,name,phone,pin_hash) VALUES ('other','Standard','Other','+447700900124','')"
    check db now = (saveTrace db 14 events `shouldReturn` Right ())
      *> (transcriptCalls db `shouldReturn` Right [silent, other, owner])
      *> (toJSON owner `shouldBe` object ["account" .= ("test" :: Text), "callId" .= ident, "firstSeenAt" .= first, "hasTranscript" .= True])
      *> (callTranscript db "test" ident `shouldReturn` Right [TranscriptLine "caller" "Grüß dich", TranscriptLine "assistant" "Hallo"])
      *> (callTranscript db "other" ident `shouldReturn` Right [TranscriptLine "caller" "Other account"])
      *> (callTranscript db "test" "silent" `shouldReturn` Right [])
      where
        first = UTCTime (utctDay now) 0
        later = addUTCTime 1 first
        ident = "shared" :: Text
        owner = TranscriptCall "test" ident first True
        other = TranscriptCall "other" ident first True
        silent = TranscriptCall "test" "silent" later False
        silentChunk = Traced "test" later (Just "silent") "live_transcript"
        entry account at = Traced account at (Just ident)
        events = [entry "test" later "live_transcript" (chunk "assistant" "Hallo"),
                  entry "test" first "live_transcript" (chunk "user" "Grüß"),
                  entry "other" first "live_transcript" (chunk "user" "Other account"),
                  entry "test" first "live_transcript" (chunk "user" " dich"),
                  entry "test" first "live_tool" (chunk "user" "Unexpected data"),
                  Traced "test" later (Just "silent") "live_session_closed" (object []),
                  silentChunk (chunk "user" " \t\n"), silentChunk (chunk "unrecognised" "omit"),
                  silentChunk (object ["speaker" .= ("assistant" :: Text), "delta" .= (17 :: Int)]),
                  Traced "test" first Nothing "account_event" (object [])]

liveCalls :: Spec
liveCalls = it "reads both speakers from owner, screened and task calls without adding their speech to the account log" $
  withSection "account_log" (withTestAccount . check)
  where
    roles = [(OwnerCall, "owner"), (ScreenedCall, "public"), (TaskCall, "task")]
    check says store conn = newIORef [] >>= \journal ->
      withTrace (saveTrace db 14) (remember journal) (\reports -> mapM_ (speak reports) roles)
      *> mapM_ readCall roles
      *> (readIORef journal `shouldReturn` [Just "owner", Just "owner"])
      *> ((query_ conn "SELECT count(*) FROM account_log" :: IO [Only Int]) `shouldReturn` [Only 0])
      where
        db = accountDatabase store
        account = accountStoreId store
        remember journal name fields = when (name == transcriptEvent) $
          modifyIORef' journal (textField "call_id" (object fields) :)
        speak reports (role, call) = mapM_ (observeCall role reports metered account call) events
          where
            metered = meterReport says store call (reportEvent reports)
            events = [event "session.input_transcript.delta" call, event "session.output_transcript.delta" "Hallo"]
        readCall (_, call) = callTranscript db account call `shouldReturn`
          Right [TranscriptLine "caller" call, TranscriptLine "assistant" "Hallo"]
    event kind delta = object ["type" .= (kind :: Text), "delta" .= (delta :: Text)]

failedCall :: Spec
failedCall = it "keeps the same account and call ID on the raw failure and the account log" $
  withSection "account_log" (withTestAccount . check)
  where
    check says store conn =
      let db = accountDatabase store
          issue = failure "handler_failed"
          handler _ () = pure (Left issue)
          run reports = meteredCall says store "owner" (reportEvent reports) handler "call-a" () `shouldReturn` (Left issue :: Either Failure ())
          identity = [(accountStoreId store, "call-a")] :: [(Text, Text)]
      in withTrace (saveTrace db 14) (\_ _ -> pure ()) run
         *> (query_ conn "SELECT user_id, call_id FROM call_trace WHERE event = 'call_failed'" `shouldReturn` identity)
         *> (query_ conn "SELECT user_id, call_id FROM account_log WHERE event = 'call_failed'" `shouldReturn` identity)
