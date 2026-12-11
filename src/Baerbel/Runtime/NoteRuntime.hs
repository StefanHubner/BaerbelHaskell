module Baerbel.Runtime.NoteRuntime (NoteObserverConfig(..), NoteRuntime(..), withNoteRuntime) where

import Baerbel.Core.Error (Result)
import Baerbel.Core.NoteRuntime
import Baerbel.Runtime.Notes (NoteRules, Transcript, NoteEffects(..), notes)
import Baerbel.Runtime.Provider (Execute)
import Baerbel.Runtime.Mail (NoteDelivery)
import Baerbel.Runtime.Random (randomHex)
import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVarIO, modifyTVar')
import Control.Exception (finally)
import Data.Aeson (Value, object, (.=))
import Data.Foldable (traverse_)
import Data.Text (Text)
import qualified Baerbel.Runtime.Effects as Effects
import qualified Data.Sequence as Seq

data NoteRuntime = NoteRuntime
  { noteExecute :: Execute, notePending :: IO Bool, noteEvent :: Value -> IO () }

withNoteRuntime :: NoteObserverConfig -> NoteRules -> NoteDelivery -> (Value -> IO ()) -> (NoteRuntime -> IO (Result a)) -> IO (Result a)
withNoteRuntime cfg rules deliver report action = newTVarIO initial >>= observe
  where
    initial = Observation Seq.empty 0 0 0 0 False
    rejected name phase code = report (object ["type" .= ("phone.note_rejected" :: Text),
      "action" .= name, "state" .= phase, "error" .= code])
    observe state = notes rules effects >>= run
      where
        effects = NoteEffects (snapshot state) deliver (randomHex 16) rejected
        event = traverse_ (addTranscript cfg state) . observeEvent
        run (execute, pending, close) = action (NoteRuntime execute pending event) `finally` cleanup
          where cleanup = atomically (modifyTVar' state closeObserver) *> close

snapshot :: TVar Observation -> IO Transcript
snapshot state = flip observedTranscript <$> readTVarIO state <*> Effects.monotonicSeconds

addTranscript :: NoteObserverConfig -> TVar Observation -> Text -> IO ()
addTranscript cfg state text = Effects.monotonicSeconds >>= append
  where append now = atomically (modifyTVar' state (appendFragment (observerHistoryChars cfg) now text))
