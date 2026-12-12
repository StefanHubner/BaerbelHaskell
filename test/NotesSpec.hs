module NotesSpec (spec) where

import Control.Monad (void)
import Baerbel.Core.Error (Result)
import Baerbel.Core.JSON (decodeBytes, jsonOptions)
import Baerbel.Runtime.Notes
import Baerbel.Runtime.NoteRuntime (NoteObserverConfig, NoteRuntime(..), withNoteRuntime)
import Control.Concurrent.Async (withAsync, cancel)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Data.Aeson hiding (Result)
import qualified Data.ByteString as Bytes
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)
import Test.Hspec
import TestSupport (withRule)

data Observed = Observed
  { observedSequence :: Int, observedText :: Text } deriving (Generic)
instance FromJSON Observed where parseJSON = genericParseJSON (jsonOptions 8)
data Snapshot = Snapshot
  { snapshotFragments :: [Observed], snapshotLastDelta :: Double
  , snapshotNow :: Double, snapshotSequence :: Int, snapshotDroppedThrough :: Int } deriving (Generic)
instance FromJSON Snapshot where parseJSON = genericParseJSON (jsonOptions 8)
data Step = Step
  { stepTool :: Text, stepArguments :: Value, stepSnapshot :: Snapshot, stepLater :: Maybe Snapshot
  , stepSettled :: Bool, stepExpected :: Value, stepPending :: Bool, stepDeliveries :: [(Text, Text, Text)], stepLogs :: [Value] } deriving (Generic)
instance FromJSON Step where parseJSON = genericParseJSON (jsonOptions 4)
data Workflow = Workflow { workflowLabel :: Text, workflowReceipt :: Value, workflowSteps :: [Step] } deriving (Generic)
instance FromJSON Workflow where parseJSON = genericParseJSON (jsonOptions 8)

transcript :: Snapshot -> Transcript
transcript value = Transcript (map fragment (snapshotFragments value)) (snapshotLastDelta value)
  (snapshotNow value)
  (snapshotSequence value) (snapshotDroppedThrough value)
  where fragment part = Fragment (observedSequence part) (observedText part)

emptyTranscript :: Transcript
emptyTranscript = Transcript [] 0 10 0 0

nextSnapshot :: IORef [Transcript] -> IO Transcript
nextSnapshot ref = atomicModifyIORef' ref update
  where
    update [] = ([], emptyTranscript)
    update [value] = ([value], value)
    update (value : rest) = (rest, value)

appendRef :: IORef [a] -> a -> IO ()
appendRef ref value = atomicModifyIORef' ref (\values -> (values <> [value], ()))

workflow :: NoteRules -> Workflow -> Expectation
workflow rules fixture = setup >>= run
  where
    setup = (,,,) <$> newIORef [emptyTranscript] <*> newIORef [] <*> newIORef (0 :: Int) <*> newIORef []
    run (snapshots, deliveries, identifiers, logs) = notes rules effects >>= exercise
      where
        identifier = atomicModifyIORef' identifiers (nextId . (+ 1))
        nextId n = (n, "note-" <> Text.pack (show n))
        deliver ident speech summary = Right (workflowReceipt fixture) <$ appendRef deliveries (ident, speech, summary)
        report action state code = appendRef logs (object ["action" .= action, "state" .= state, "error" .= code])
        effects = NoteEffects (nextSnapshot snapshots) deliver identifier report
        exercise (execute, busy, close) = mapM_ (runStep snapshots deliveries logs execute busy close) (workflowSteps fixture) *> close

runStep :: IORef [Transcript] -> IORef [(Text, Text, Text)] -> IORef [Value]
  -> (Text -> Value -> Text -> IO (Result Value)) -> IO Bool -> IO () -> Step -> Expectation
runStep snapshots deliveries logs execute busy close step =
  let initial = transcript (stepSnapshot step)
      later = maybe initial transcript (stepLater step)
      final | stepSettled step = later
            | otherwise = later {transcriptNow = transcriptLastDelta later}
      run | stepTool step == "__close" = close
          | otherwise = execute (stepTool step) (stepArguments step) "same-request" `shouldReturn` Right (stepExpected step)
  in sequence_
    [ writeIORef snapshots [initial, final]
    , writeIORef logs []
    , run
    , busy `shouldReturn` stepPending step
    , readIORef deliveries `shouldReturn` stepDeliveries step
    , readIORef logs `shouldReturn` stepLogs step
    ]

cancelledReceipt :: NoteRules -> Expectation
cancelledReceipt rules = setup >>= run
  where
    setup = (,,,) <$> newIORef emptyTranscript <*> newEmptyMVar <*> newEmptyMVar <*> newEmptyMVar
    receipt = object ["status" .= ("ok" :: Text), "result" .= ("sent" :: Text)]
    start = object ["start_quote" .= ("" :: Text)]
    arguments = object ["completion_phrase" .= ("send it" :: Text), "summary" .= ("Requested note." :: Text)]
    unknown = object ["status" .= ("unknown" :: Text), "error" .= ("note_send_outcome_unknown_do_not_retry" :: Text)]
    run (snapshot, accepted, released, delivered) = notes rules effects >>= exercise
      where
        deliver _ _ _ = Right receipt <$ (putMVar accepted () *> takeMVar released *> putMVar delivered ())
        effects = NoteEffects (readIORef snapshot) deliver (pure "note-id") (\_ _ _ -> pure ())
        interrupt caller = takeMVar accepted *> cancel caller
        send execute = execute "owner_note_send" arguments
        exercise (execute, busy, close) = sequence_
          [ void (execute "owner_note_start" start "request")
          , writeIORef snapshot (Transcript [Fragment 1 "send it"] 0 10 1 0)
          , withAsync (send execute "send") interrupt
          , send execute "repeat" `shouldReturn` Right unknown
          , busy `shouldReturn` True
          , putMVar released ()
          , takeMVar delivered
          , send execute "repeat-after-delivery" `shouldReturn` Right unknown
          , close
          , busy `shouldReturn` False
          ]

transcriptDelivery :: NoteRules -> NoteObserverConfig -> Expectation
transcriptDelivery rules cfg = withNoteRuntime cfg rules deliver (const (pure ())) exercise `shouldReturn` Right receipt
  where
    receipt = object ["status" .= ("ok" :: Text), "result" .= ("sent" :: Text)]
    start = object ["start_quote" .= ("" :: Text)]
    send = object ["completion_phrase" .= ("send it" :: Text), "summary" .= ("Bring the train tickets." :: Text)]
    chunk kind words' = object ["type" .= (kind :: Text), "delta" .= (words' :: Text)]
    events = [chunk "session.input_transcript.delta" "Bring the tickets. ",
              chunk "session.output_transcript.delta" "Understood.", chunk "session.input_transcript.delta" "Please send it."]
    exercise runtime = noteExecute runtime "owner_note_start" start "start" *> mapM_ (noteEvent runtime) events
      *> noteExecute runtime "owner_note_send" send "send"
    deliver :: Text -> Text -> Text -> IO (Result Value)
    deliver _ transcriptText summary = Right receipt <$ checkContents
      where checkContents = (transcriptText, summary) `shouldBe` ("Bring the tickets. Please send it.", "Bring the train tickets.")

spec :: Spec
spec = describe "owner transcript note workflow" $
  runIO (Bytes.readFile "test/fixtures/owner-notes-workflow.json") >>= \bytes ->
    sequence_
      [ case decodeBytes "owner_note_fixtures" bytes :: Result [Workflow] of
          Left issue -> it "loads note fixtures" (expectationFailure (show issue))
          Right cases -> mapM_ fixtureExample cases
      , it "preserves the unknown receipt when the tool caller cancels an accepted delivery" $
          withRule "notes" "selection" cancelledReceipt
      , it "delivers the caller's transcript and summary from live text events alone" $
          withRule "notes" "selection" (withRule "notes" "observer" . transcriptDelivery)
      ]
  where fixtureExample fixture = it (Text.unpack (workflowLabel fixture)) (withRule "notes" "selection" (`workflow` fixture))
