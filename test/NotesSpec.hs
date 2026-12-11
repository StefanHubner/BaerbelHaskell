module NotesSpec (spec) where

import Baerbel.Core.Error (Result)
import Baerbel.Core.JSON (decodeBytes, jsonOptions)
import Baerbel.Runtime.Notes
import Baerbel.Runtime.NoteRuntime (NoteObserverConfig, NoteRuntime(..), withNoteRuntime)
import Control.Concurrent.Async (async, cancel)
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
workflow rules fixture = do
  snapshots <- newIORef [emptyTranscript]
  deliveries <- newIORef []
  identifiers <- newIORef (0 :: Int)
  logs <- newIORef []
  let identifier = atomicModifyIORef' identifiers (\count -> let next = count + 1 in (next, "note-" <> Text.pack (show next)))
      deliver ident speech summary = appendRef deliveries (ident, speech, summary) >> pure (Right (workflowReceipt fixture))
      report action state code = appendRef logs (object ["action" .= action, "state" .= state, "error" .= code])
      effects = NoteEffects (nextSnapshot snapshots) deliver identifier report
  (execute, busy, close) <- notes rules effects
  mapM_ (runStep snapshots deliveries logs execute busy close) (workflowSteps fixture)
  close

runStep :: IORef [Transcript] -> IORef [(Text, Text, Text)] -> IORef [Value]
  -> (Text -> Value -> Text -> IO (Result Value)) -> IO Bool -> IO () -> Step -> Expectation
runStep snapshots deliveries logs execute busy close step = do
  let initial = transcript (stepSnapshot step)
      later = maybe initial transcript (stepLater step)
      final | stepSettled step = later
            | otherwise = later {transcriptNow = transcriptLastDelta later}
  writeIORef snapshots [initial, final]
  writeIORef logs []
  let run | stepTool step == "__close" = close
          | otherwise = execute (stepTool step) (stepArguments step) "same-request" `shouldReturn` Right (stepExpected step)
  run
  busy `shouldReturn` stepPending step
  readIORef deliveries `shouldReturn` stepDeliveries step
  readIORef logs `shouldReturn` stepLogs step

cancelledReceipt :: NoteRules -> Expectation
cancelledReceipt rules = do
  snapshot <- newIORef emptyTranscript
  accepted <- newEmptyMVar
  released <- newEmptyMVar
  delivered <- newEmptyMVar
  let receipt = object ["status" .= ("ok" :: Text), "result" .= ("sent" :: Text)]
      deliver _ _ _ = putMVar accepted () >> takeMVar released >> putMVar delivered () >> pure (Right receipt)
      effects = NoteEffects (readIORef snapshot) deliver (pure "note-id") (\_ _ _ -> pure ())
      arguments = object ["completion_phrase" .= ("send it" :: Text), "summary" .= ("Requested note." :: Text)]
      unknown = object ["status" .= ("unknown" :: Text), "error" .= ("note_send_outcome_unknown_do_not_retry" :: Text)]
  (execute, busy, close) <- notes rules effects
  _ <- execute "owner_note_start" (object ["start_quote" .= ("" :: Text)]) "request"
  writeIORef snapshot (Transcript [Fragment 1 "send it"] 0 10 1 0)
  caller <- async (execute "owner_note_send" arguments "send")
  takeMVar accepted
  cancel caller
  execute "owner_note_send" arguments "repeat" `shouldReturn` Right unknown
  busy `shouldReturn` True
  putMVar released ()
  takeMVar delivered
  execute "owner_note_send" arguments "repeat-after-delivery" `shouldReturn` Right unknown
  close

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
spec = describe "owner transcript note workflow" $ do
  bytes <- runIO (Bytes.readFile "test/fixtures/owner-notes-workflow.json")
  case decodeBytes "owner_note_fixtures" bytes :: Result [Workflow] of
    Left issue -> it "loads note fixtures" (expectationFailure (show issue))
    Right cases -> mapM_ fixtureExample cases
  it "preserves the unknown receipt when the tool caller cancels an accepted delivery" $
    withRule "notes" "selection" cancelledReceipt
  it "delivers the caller's transcript and summary from live text events alone" $
    withRule "notes" "selection" (withRule "notes" "observer" . transcriptDelivery)
  where fixtureExample fixture = it (Text.unpack (workflowLabel fixture)) (withRule "notes" "selection" (`workflow` fixture))
