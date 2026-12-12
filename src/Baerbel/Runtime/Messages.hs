module Baerbel.Runtime.Messages
  ( MessageRules(..), Context, Messages(..), withMessages, emptyContext, outcomeText ) where

import Baerbel.Core.Error ( Result )
import Baerbel.Core.Incoming ( Decision(..) )
import Baerbel.Core.Messages
import Baerbel.Core.SMS (skippedReceipt)
import Baerbel.Runtime.Logging ( Report )
import Baerbel.Runtime.SMS
    ( SMS, Delivery(..), Kind(..), Receipt(..) )
import Control.Concurrent ( forkFinally )
import Control.Concurrent.STM
    ( atomically,
      check,
      STM,
      TVar,
      newTVar,
      newTVarIO,
      readTVar,
      writeTVar,
      newEmptyTMVar,
      putTMVar,
      readTMVar,
      modifyTVar',
      TMVar )
import Control.Exception ( finally, mask )
import Control.Monad ( void, when )
import Data.Aeson ( KeyValue((.=)) )
import Data.Either ( fromRight )
import Data.List ( sortOn )
import Data.Maybe ( fromMaybe )
import Data.Text ( Text )
import System.Timeout ( timeout )
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text

data Context = Context {contextOrder :: Integer, contextValue :: TVar ScreeningContext}
data Messages = Messages
  { beginContext :: Text -> IO (Maybe Context)
  , finishContext :: Context -> IO ()
  , observeContext :: Context -> Text -> IO ()
  , decideContext :: Context -> Decision -> IO ()
  , knownContext :: Context -> Text -> IO ()
  , deliverMessage :: Text -> Text -> Text -> Text -> Maybe Text -> IO Receipt
  , deliverOutcome :: Text -> Text -> Maybe Text -> Bool -> IO Receipt
  }
data TextSource = ConstantText Text | ContextText (ScreeningContext -> Text)

data Job = Job {jobKind :: Kind, jobResult :: TMVar Receipt, jobStarted :: TVar Bool} deriving (Eq)
type State = Queue Job Context

withMessages :: MessageRules -> Report -> SMS -> (Messages -> IO (Result a)) -> IO (Result a)
withMessages rules report sender action = newTVarIO initial >>= run
  where
    initial = Queue Map.empty Map.empty 0 False 0
    run state = finally (action (service state)) (drain state)
    observe context = updateContext context . appendExcerpt rules
    decide context = updateContext context . decided rules
    name context = updateContext context . known
    service state = Messages (begin rules state) (`updateContext` finish) observe decide name
      (submitMessage rules report sender state) (submitOutcome rules report sender state)

begin :: MessageRules -> TVar State -> Text -> IO (Maybe Context)
begin rules state ident = atomically (readTVar state >>= allocate rules state ident)

allocate :: MessageRules -> TVar State -> Text -> State -> STM (Maybe Context)
allocate rules state ident current
  | stateClosed current = pure Nothing
  | otherwise = case Map.lookup ident (stateContexts current) of
      Just context -> activate context
      Nothing -> createContext rules state ident current

activate :: Context -> STM (Maybe Context)
activate context = modifyTVar' (contextValue context) increment >> pure (Just context)
  where increment current = current {contextActive = contextActive current + 1}

createContext :: MessageRules -> TVar State -> Text -> State -> STM (Maybe Context)
createContext rules state ident current = traverse inactive oldest >>= maybe (pure Nothing) insert . choose
  where
    contexts = stateContexts current
    oldest = sortOn (contextOrder . snd) (Map.toList contexts)
    choose = chooseContexts (messageContextLimit rules) contexts
    inactive (key, Context _ value) = (\context -> (key, contextActive context == 0)) <$> readTVar value
    insert retained = newTVar emptyContext {contextActive = 1} >>= register retained
    register retained value = Just context <$ writeTVar state updated
      where
        context = Context (stateNextContext current) value
        updated = current {stateContexts = Map.insert ident context retained, stateNextContext = stateNextContext current + 1}

updateContext :: Context -> (ScreeningContext -> ScreeningContext) -> IO ()
updateContext (Context _ value) change = atomically (modifyTVar' value change)

submitMessage :: MessageRules -> Report -> SMS -> TVar State -> Text -> Text -> Text -> Text -> Maybe Text -> IO Receipt
submitMessage rules report sender state ident call name body callback = submit rules (reported rules report ident (Just call) sender) state ident Message (ConstantText text)
  where
  named = cleanName rules name
  caller | Text.null named = render rules "caller" []
         | otherwise = named
  number = maybe "" (\value -> " (" <> value <> ")") callback
  text = render rules "message" [("name", caller <> number), ("message", Text.strip body)]

submitOutcome :: MessageRules -> Report -> SMS -> TVar State -> Text -> Text -> Maybe Text -> Bool -> IO Receipt
submitOutcome rules report sender state ident reason callback answered
  | answered || reason == "ANSWERED" = skippedReceipt <$ atomically (modifyTVar' state forget)
  | otherwise = submit rules (reported rules report ident Nothing sender) state ident Outcome text
  where
  forget current = current {stateContexts = Map.delete ident (stateContexts current)}
  text = ContextText (outcomeText rules reason callback)

snapshot :: TVar State -> Text -> IO ScreeningContext
snapshot state ident = atomically (readTVar state >>= readContext)
  where readContext = maybe (pure emptyContext) (readTVar . contextValue) . Map.lookup ident . stateContexts

submit :: MessageRules -> SMS -> TVar State -> Text -> Kind -> TextSource -> IO Receipt
submit rules sender state ident kind text = mask $ \restore ->
  let run (job, previous) = mapM_ (launch job) previous *> restore (atomically (readTMVar (jobResult job)))
      launch job previous = forkFinally (restore (deliverJob rules sender state ident job previous text)) (completeJob state ident job)
  in atomically (selectJob rules state ident kind) >>= maybe (pure (unsubmitted kind)) run

selectJob :: MessageRules -> TVar State -> Text -> Kind -> STM (Maybe (Job, Maybe (Maybe Job)))
selectJob rules state ident kind = readTVar state >>= select
  where
    select current = started >>= apply current . plan
      where
        previous = Map.lookup ident (stateJobs current)
        started = maybe (pure False) (readTVar . jobStarted) previous
        plan active = planJob jobKind rules current kind active previous
    apply _ RejectJob = pure Nothing
    apply _ (UseJob job) = pure (Just (job, Nothing))
    apply current (ReplaceJob earlier) = newJob state ident kind current earlier

newJob :: TVar State -> Text -> Kind -> State -> Maybe Job -> STM (Maybe (Job, Maybe (Maybe Job)))
newJob state ident kind current previous = create >>= insert
  where
    create = Job kind <$> newEmptyTMVar <*> newTVar False
    insert job = Just (job, Just previous) <$ writeTVar state updated
      where updated = current {stateJobs = Map.insert ident job (stateJobs current), statePending = statePending current + 1}

deliverJob :: MessageRules -> SMS -> TVar State -> Text -> Job -> Maybe Job -> TextSource -> IO Receipt
deliverJob rules sender state ident job previous text = case previous of
  Just earlier | outcome -> inherit sendNew earlier
  _ -> sendNew
  where
    outcome = jobKind job == Outcome
    inherit fallback earlier = atomically (readTMVar (jobResult earlier)) >>= reuse
      where reuse receipt | receiptStatus receipt == Failed = fallback
                          | otherwise = pure receipt
    sendNew = when outcome (waitContext rules state ident) *> replacement >>= maybe perform (inherit perform)
    replacement = atomically (replacementJob state ident job)
    perform = when outcome (atomically (writeTVar (jobStarted job) True)) *> sendText text
    sendText (ConstantText body) = send body
    sendText (ContextText renderBody) = snapshot state ident >>= send . renderBody
    send body = sender ("incoming:" <> ident) body (jobKind job)

waitContext :: MessageRules -> TVar State -> Text -> IO ()
waitContext rules state ident = void (timeout (messageWaitMicros rules) (atomically ready))
  where
  ready = readTVar state >>= maybe (pure ()) wait . Map.lookup ident . stateContexts
  wait context = readTVar (contextValue context) >>= check . (== 0) . contextActive

replacementJob :: TVar State -> Text -> Job -> STM (Maybe Job)
replacementJob state ident job = readTVar state >>= select . Map.lookup ident . stateJobs
  where
    select (Just replacement) | jobKind job == Outcome && jobKind replacement == Message = pure (Just replacement)
    select _ = Nothing <$ writeTVar (jobStarted job) True

completeJob :: TVar State -> Text -> Job -> Either e Receipt -> IO ()
completeJob state ident job outcome = atomically (putTMVar (jobResult job) receipt *> modifyTVar' state update)
  where
    receipt = fromRight unknownReceipt outcome
    update = completed jobKind ident job receipt

drain :: TVar State -> IO ()
drain state = atomically close >> atomically await
  where
  close = readTVar state >>= finishAll
  finishAll current = mapM_ finishValue (stateContexts current) *> writeTVar state current {stateClosed = True}

  finishValue (Context _ value) = modifyTVar' value (\current -> current {contextActive = 0})
  await = readTVar state >>= check . (== 0) . statePending

reported :: MessageRules -> Report -> Text -> Maybe Text -> SMS -> SMS
reported rules report ident call sender key body kind = timed >>= logDelivery . normalizeReceipt . fromMaybe unknownReceipt
  where
    timed = timeout (messageDeliveryMicros rules) (sender key body kind)
    logDelivery receipt = receipt <$ report "incoming_message_delivery" fields
      where fields = ["call_id" .= call, "event_id" .= ident, "status" .= receiptStatus receipt]
