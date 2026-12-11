module Baerbel.Runtime.Notes
  ( Fragment(..), Transcript(..), NoteEffects(..), NoteRules(..)
  , notes, quoteSequence, completionMatches ) where

import Baerbel.Core.Concurrent (secondsToMicros)
import Baerbel.Core.Error ( Failure(..), Result )
import Baerbel.Core.Notes
import Baerbel.Runtime.Concurrent ( stateMVar, updateMVar )
import Baerbel.Runtime.Error ( ioResult )
import Baerbel.Runtime.Provider ( Execute )
import Control.Concurrent ( threadDelay )
import Control.Concurrent.Async ( Async, asyncWithUnmask, wait )
import Control.Concurrent.MVar
    ( MVar, modifyMVar, newMVar, readMVar )
import Control.Exception ( mask, onException )
import Control.Monad ( void )
import Data.Aeson ( Value )
import Data.Either ( fromRight )
import Data.Foldable ( traverse_ )
import Data.Text ( Text )
import System.Timeout ( timeout )
import qualified Baerbel.Runtime.Effects as Effects

data NoteEffects = NoteEffects
  { noteSnapshot :: IO Transcript
  , noteDeliver :: Text -> Text -> Text -> IO (Result Value)
  , noteIdentifier :: IO Text, noteReport :: Text -> Text -> Text -> IO () }
data Cell = Cell { cellState :: NoteState, cellTask :: Maybe (Async Value) }
awaitSettled :: NoteRules -> NoteEffects -> IO (Maybe Transcript)
awaitSettled rules effects = timeout duration loop
  where
    duration = secondsToMicros (noteWaitSeconds rules)
    loop = noteSnapshot effects >>= check
    check transcript
      | settled rules transcript = pure transcript
      | otherwise = threadDelay (notePollMicros rules) >> loop

readState :: MVar Cell -> Transcript -> IO NoteState
readState cell transcript = stateMVar cell (synchronizeCell transcript)

synchronizeCell :: Transcript -> Cell -> (Cell, NoteState)
synchronizeCell transcript current = (current {cellState = state}, state)
  where state = synchronize transcript (cellState current)

start :: NoteRules -> NoteEffects -> MVar Cell -> Text -> IO Reply
start rules effects cell phrase = do
  transcript <- noteSnapshot effects
  modifyMVar cell (startSelection rules effects phrase transcript)

startSelection :: NoteRules -> NoteEffects -> Text -> Transcript -> Cell -> IO (Cell, Reply)
startSelection rules effects phrase transcript current = case select "" phrase transcript state of
  Left code -> pure (current {cellState = state}, Rejected code)
  Right chosen -> do
    ident <- noteIdentifier effects
    let updated = chosen {noteSelection = fmap (\selection -> selection {selectionId = ident}) (noteSelection chosen)}
    pure (current {cellState = updated}, Completed (selectionResult rules))
  where state = synchronize transcript (cellState current)

cancel :: MVar Cell -> IO Reply
cancel cell = modifyMVar cell update
  where
    update current = case cancelSelection (cellState current) of
      Left reply -> pure (current, reply)
      Right state -> pure (current {cellState = state}, Completed (result "cancelled"))

send :: NoteRules -> NoteEffects -> MVar Cell -> Text -> Text -> IO Reply
send rules effects cell phrase summary = noteSnapshot effects >>= inspect
  where
    inspect transcript = readState cell transcript >>= decide . sendDecision phrase summary transcript
    decide (Immediate reply) = pure reply
    decide (Settle draft) = awaitDraft rules effects cell draft

awaitDraft :: NoteRules -> NoteEffects -> MVar Cell -> Draft -> IO Reply
awaitDraft rules effects cell draft = do
  transcript <- awaitSettled rules effects
  mask $ \restore -> do
    accepted <- modifyMVar cell (acceptDraft rules effects draft transcript)
    either (pure . Rejected) (restore . waitDelivery cell) accepted

acceptDraft :: NoteRules -> NoteEffects -> Draft -> Maybe Transcript -> Cell -> IO (Cell, Either Text (Async Value))
acceptDraft rules effects draft transcript current = case confirmDraft draft transcript state of
  Left code -> pure (current {cellState = state}, Left code)
  Right prepared -> do
    worker <- asyncWithUnmask (\unmask -> unmask (deliver rules effects prepared))
    let updated = state {notePhase = Sending, noteSelection = Nothing}
    pure (Cell updated (Just worker), Right worker)
  where state = maybe (cellState current) (`synchronize` cellState current) transcript

waitDelivery :: MVar Cell -> Async Value -> IO Reply
waitDelivery cell worker = do
  receipt <- wait worker `onException` updateMVar cell cacheUnknown
  updateMVar cell (remember receipt)
  pure (Completed receipt)

remember :: Value -> Cell -> Cell
remember receipt current = current {cellState = state {notePhase = phase, noteReceipt = Just receipt}}
  where
    state = cellState current
    phase | sentReceipt receipt = Sent
          | otherwise = Failed

cacheUnknown :: Cell -> Cell
cacheUnknown current = current {cellState = (cellState current) {noteReceipt = Just unknownOutcome}}

deliver :: NoteRules -> NoteEffects -> Prepared -> IO Value
deliver rules effects prepared = fromRight unknownOutcome <$> Effects.within issue duration guarded
  where
    code = "note_send_outcome_unknown_do_not_retry"
    issue = Failure code True
    duration = secondsToMicros (noteDeliverySeconds rules)
    guarded = ioResult code operation
    operation = either failureValue id <$> noteDeliver effects (preparedId prepared) (preparedSpeech prepared) (preparedSummary prepared)

close :: MVar Cell -> IO ()
close cell = stateMVar cell closeCell >>= traverse_ (void . wait)

closeCell :: Cell -> (Cell, Maybe (Async Value))
closeCell current = (current {cellState = updated}, cellTask current)
  where updated = (cellState current) {noteClosed = True, noteSelection = Nothing}

notes :: NoteRules -> NoteEffects -> IO (Execute, IO Bool, IO ())
notes rules effects = do
  cell <- newMVar (Cell (NoteState Idle Nothing Nothing False) Nothing)
  let execute name arguments _ = executeNote rules effects cell name arguments
      pending = pendingNote effects cell
  pure (execute, pending, close cell)

pendingNote :: NoteEffects -> MVar Cell -> IO Bool
pendingNote effects cell = do
  transcript <- noteSnapshot effects
  state <- readState cell transcript
  pure (notePhase state `elem` [Selected, Sending, Limit])

executeNote :: NoteRules -> NoteEffects -> MVar Cell -> Text -> Value -> IO (Result Value)
executeNote rules effects cell name arguments = do
  state <- cellState <$> readMVar cell
  reply <- either (pure . Rejected) run (validateRequest rules state name arguments)
  case reply of
    Completed value -> pure (Right value)
    Rejected code -> do
      transcript <- noteSnapshot effects
      current <- readState cell transcript
      let (action, phase, value) = finishReply rules name code transcript current
      noteReport effects action phase code
      pure (Right value)
  where
    run (Start phrase) = start rules effects cell phrase
    run (Send phrase summary) = send rules effects cell phrase summary
    run Cancel = cancel cell
