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
import Data.Maybe (fromMaybe)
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
start rules effects cell phrase = noteSnapshot effects >>= modifyMVar cell . startSelection rules effects phrase

startSelection :: NoteRules -> NoteEffects -> Text -> Transcript -> Cell -> IO (Cell, Reply)
startSelection rules effects phrase transcript current = case selectionStart phrase transcript state of
  Left code -> pure (current {cellState = state}, Rejected code)
  Right position -> begin position <$> noteIdentifier effects
  where
    state = synchronize transcript (cellState current)
    begin position ident = (current {cellState = chosen}, Completed (selectionResult rules))
      where chosen = NoteState (Selected (Selection ident position)) Nothing False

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
awaitDraft rules effects cell draft = awaitSettled rules effects >>= accept
  where
    accept transcript = mask $ \restore -> modifyMVar cell (acceptDraft rules effects cell draft transcript)
      >>= either (pure . Rejected) (restore . waitDelivery cell)

acceptDraft :: NoteRules -> NoteEffects -> MVar Cell -> Draft -> Maybe Transcript -> Cell -> IO (Cell, Either Text (Async Value))
acceptDraft rules effects cell draft transcript current = case confirmDraft draft transcript state of
  Left code -> pure (current {cellState = state}, Left code)
  Right prepared -> install <$> asyncWithUnmask (\unmask -> finish (unmask (deliver rules effects prepared)))
  where
    state = maybe (cellState current) (`synchronize` cellState current) transcript
    install worker = (Cell state {notePhase = Sending} (Just worker), Right worker)
    finish sendNote = (sendNote >>= save) `onException` updateMVar cell (remember unknownOutcome)
    save receipt = receipt <$ updateMVar cell (remember receipt)

waitDelivery :: MVar Cell -> Async Value -> IO Reply
waitDelivery cell worker = Completed <$> wait worker `onException` updateMVar cell markUnknown
  where
    markUnknown current
      | cellTask current == Just worker = current {cellState = (cellState current) {noteReceipt = Just unknownOutcome}}
      | otherwise = current

remember :: Value -> Cell -> Cell
remember receipt current = Cell updated Nothing
  where
    state = cellState current
    updated = state {notePhase = phase, noteReceipt = Just (fromMaybe receipt (noteReceipt state))}
    phase | sentReceipt receipt = Sent
          | otherwise = Failed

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
  where updated = (cellState current) {noteClosed = True}

notes :: NoteRules -> NoteEffects -> IO (Execute, IO Bool, IO ())
notes rules effects = operations <$> newMVar (Cell (NoteState Idle Nothing False) Nothing)
  where
    operations cell = (execute cell, pending cell, close cell)
    execute cell name arguments _ = executeNote rules effects cell name arguments
    pending cell = noteSnapshot effects >>= fmap pendingNote . readState cell

executeNote :: NoteRules -> NoteEffects -> MVar Cell -> Text -> Value -> IO (Result Value)
executeNote rules effects cell name arguments = readMVar cell >>= dispatch . cellState >>= finish
  where
    dispatch state = either (pure . Rejected) run (validateRequest rules state name arguments)
    run (Start phrase) = start rules effects cell phrase
    run (Send phrase summary) = send rules effects cell phrase summary
    run Cancel = cancel cell
    finish (Completed value) = pure (Right value)
    finish (Rejected code) = noteSnapshot effects >>= report code
    report code transcript = readState cell transcript >>= publish
      where
        publish current = Right value <$ noteReport effects action phase code
          where (action, phase, value) = finishReply rules name code transcript current
