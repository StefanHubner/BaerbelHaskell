module Baerbel.Runtime.MailTasks
  ( emailCommand, phoneCommand, messageText, PhoneTask(..), PhoneInstruction(..), AccountCall, ContactLookup, TaskPorts(..), runMailTurn, taskNumber ) where

import Baerbel.Core.AddressBook (contactDestination)
import Baerbel.Core.Contacts (SearchResult)
import Baerbel.Core.Accounts (AccountConfig(..), TaskCalls(NoTaskCalls))
import Baerbel.Core.Call (Call(..), CallRules(..), CallTools(..), forErrand, Models(..))
import Baerbel.Core.CallTranscript (excerpt)
import Baerbel.Core.Error (Failure(..), Result, failure)
import Baerbel.Core.HTTP (Auth(Bearer), authorize, Body(..), decodeBody, HttpPolicy, httpRequest, Response(..), responseStatusResult)
import Baerbel.Core.JSON (field, textField)
import Baerbel.Core.Ledger (failureValue)
import Baerbel.Core.Mail
import Baerbel.Core.MailTask (callFailure, callNotice, channelName, reportDraft, taskNumber, taskPayload)
import Baerbel.Core.MIME (File, transcriptFile)
import Baerbel.Core.Protocol (functionOutput)
import Baerbel.Core.Session (CallPurpose(..), hostedTools, timeContext)
import Baerbel.Core.Wording (Wording(..))
import Control.Monad (join)
import Baerbel.Core.Telephony (CallReport(..))
import Baerbel.Runtime.Port.HTTP (RawSend)
import Baerbel.Runtime.InboundMime (Reader, TextPart(..))
import Baerbel.Runtime.Logging (Report)
import Baerbel.Runtime.MailAWS (MailAWS(..), submitAccountMail)
import Baerbel.Runtime.MailContent (decodeWords)
import Baerbel.Runtime.Store.Mail (mailReserved, reserveMail, taskContact, taskOwner)
import Baerbel.Runtime.OutboundCall (PlaceCall)
import Baerbel.Runtime.Store.Database (AccountStore(..), Database)
import Baerbel.Runtime.Usage (meterReport)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import Data.Aeson (Value, toJSON, (.=))
import Data.ByteString (ByteString)
import Data.Either (fromRight)
import Data.Map.Strict (Map)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime)

-- A task's environment: the account's call, the delivery ports and the contact search.
data TaskContext = TaskContext
  { contextCall :: Call, contextDomain :: Text, contextLimit :: Int, contextReport :: Report
  , contextSend :: RawSend, contextAWS :: MailAWS, contextPlace :: PlaceCall, contextNow :: UTCTime
  , contextContacts :: ContactLookup }

-- Who the task is for: the account, where an email report goes (if anywhere)
-- and the phone a report call or "call me" goes to.
data TaskOwner = TaskOwner {ownerStore :: AccountStore, ownerEmail :: Maybe Text, ownerPhone :: Text}

-- One instruction, whether it arrived by email or by phone.
data TaskRequest = TaskRequest
  { requestAction :: Text, requestSubject :: Text, requestInput :: Value, requestDelivery :: TaskDelivery }
data TaskDelivery = PreferredChannel ReportChannel | EmailTranscript File

-- An instruction the owner gave Bärbel during a call, run after it by the task worker.
data PhoneTask = PhoneTask AccountStore Text PhoneInstruction
data PhoneInstruction = Delegation Text (Maybe ReportChannel) | Meeting Text

type AccountCall = Text -> IO (Result Call)

-- Finds a contact by name in an account's address book, then its Google contacts.
type ContactLookup = AccountStore -> Text -> IO (Result SearchResult)

emailCommand :: AccountCall -> ContactLookup -> Database -> Text -> Int -> Report -> RawSend -> MailAWS
  -> PlaceCall -> Reader -> UTCTime -> Notification -> IO (Result ())
emailCommand callFor contacts database domain limit report send aws place parse now mail =
  runExceptT (ExceptT (taskOwner database domain mail) >>= maybe (ignored "sender_not_authorized") readCommand)
  where
    action = "mail-task:" <> mailId mail
    ignored reason = lift (report "mail_task_ignored" ["reason" .= (reason :: Text)])
    readCommand (account, email, phone) = join (handle owner <$> reserved <*> ExceptT (callFor account))
      where
        store = AccountStore database account
        owner = TaskOwner store (Just email) phone
        reserved = ExceptT (mailReserved store action)
    handle _ True _ = ignored "mail_already_submitted"
    handle owner False call = (request <$> subject <*> readBody) >>= ExceptT . runTask context owner
      where
        raw = mailSubject mail
        subject = metadata . fromRight raw <$> lift (decodeWords raw)
        context = TaskContext call domain limit report send aws place now contacts
        request title body = TaskRequest action title (mailInput title body) (PreferredChannel ReportByEmail)
    readBody = lift (fetchMail aws (mailKey mail)) >>= either unavailable readText
    readText bytes = lift (messageText parse bytes) >>= either unavailable (pure . Just)
    unavailable err
      | failureCode err `elem` ["mail_plain_text_unavailable", "response_too_large", "mail_message_unavailable"] =
          Nothing <$ lift (report "mail_task_message_unavailable" ["error" .= failureCode err])
      | otherwise = except (Left err)

-- A message's plain text, or the text of its HTML part when it has no plain part.
messageText :: Reader -> ByteString -> IO (Result Text)
messageText parse bytes = parse PlainText bytes >>= fallback
  where
    fallback (Left err) | failureCode err == "mail_plain_text_unavailable" = fmap mailHTMLText <$> parse HTMLText bytes
    fallback other = pure other

-- The phone front door: same agent, same steps; reports by phone unless the
-- owner asked for email.
phoneCommand :: AccountCall -> ContactLookup -> Text -> Int -> Report -> RawSend -> MailAWS -> PlaceCall -> UTCTime
  -> PhoneTask -> IO (Result ())
phoneCommand callFor contacts domain limit report send aws place now (PhoneTask store ident task) =
  runExceptT (ExceptT (mailReserved store action) >>= prepare)
  where
    action = "call-task:" <> ident
    prepare True = lift (report "mail_task_ignored" ["reason" .= ("mail_already_submitted" :: Text)])
    prepare False = join (start <$> ExceptT (taskContact store) <*> ExceptT (callFor (accountStoreId store)))
    start (email, phone) call = ExceptT (runTask context owner (request call))
      where
        context = TaskContext call domain limit report send aws place now contacts
        owner = TaskOwner store email phone
    request call = TaskRequest action "" (mailInput "" (Just instruction)) delivery
      where
        (instruction, delivery) = case task of
          Delegation text preferred -> (text, PreferredChannel (reportChannel ReportByPhone preferred))
          Meeting transcript -> (summaryRequest (callWording call) <> excerpt 60000 transcript,
                                 EmailTranscript (transcriptFile "meeting-transcript.txt" transcript))

-- Instruction -> agent (answer, or an errand call) -> report by the chosen channel.
runTask :: TaskContext -> TaskOwner -> TaskRequest -> IO (Result ())
runTask context owner request = chat tools (responsesHttp chosen) initial >>= either failed proceed
  where
    call = contextCall context
    wording = callWording call
    -- Bärbel placing phone calls for a task (errands, report calls) is a plan feature.
    accountCalls = taskCalls (callAccount call) /= NoTaskCalls
    permitted tool = accountCalls || textField "name" tool /= Just "mail_call"
    (channel, calls, files, tools) = case requestDelivery request of
      PreferredChannel selected -> (selected, accountCalls, [], hostedTools call <> filter permitted (taskTools (callTools (callRules call))))
      EmailTranscript file -> (ReportByEmail, False, [file], [])
    noCalls = pure (Left (failure "task_calls_not_in_plan"))
    store = ownerStore owner
    -- Task events also go to the account's own log.
    report = meterReport (logWording (callRules call)) store "task" (contextReport context)
    initial = [requestInput request]
    chosen = models (callRules call)
    tokens usage = report "api_usage"
      ["service" .= ("openai_task" :: Text), "input_tokens" .= field "input_tokens" usage, "output_tokens" .= field "output_tokens" usage]
    chat = respondToMail call (contextSend context) (contextNow context) tokens
    ports = TaskPorts
      { portReserve = reserveMail store (contextLimit context) (contextNow context) (requestAction request)
      , portEmail = emailOwner
      , portCallOwner = allowed callOwner
      , portDial = allowed dial
      , portCalls = calls
      , portFollow = \output -> chat [] (followHttp chosen) (initial <> output) }
    allowed operation | calls = operation
                      | otherwise = const noCalls
    failed err = Left err <$ report "mail_task_model_failed" ["error" .= failureCode err]
    proceed = runMailTurn report (callOutcomes wording) channel ports
    dial brief = runExceptT (ExceptT resolve >>= place)
      where
        resolve = destination call (contextContacts context store) (ownerPhone owner) brief
        text = T.take 2000 (briefText brief)
        place target = except (forErrand (briefLanguage brief) target call) >>= ExceptT . dialTarget
          where dialTarget selected = contextPlace context selected ErrandCall store target text
    emailOwner prefix message = either (pure . Left) (submitAccountMail (contextReport context) store (contextAWS context) sender) draft
      where
        sender = baerbelSender (contextDomain context) prefix
        draft = reportDraft call (ownerEmail owner) (requestSubject request) message files
    callOwner message = contextPlace context call ReportCall store (ownerPhone owner) (T.take 2000 message)

-- How a task reaches the outside world; tests substitute each port.
data TaskPorts = TaskPorts
  { portReserve :: IO (Result Text)
  , portEmail :: Text -> Text -> IO (Result Text)
  , portCallOwner :: Text -> IO (Result CallReport)
  , portDial :: CallBrief -> IO (Result CallReport)
  , portFollow :: [Value] -> IO (Result ([Value], MailTurn))
  -- False: the plan has no task calls, so every report goes by email.
  , portCalls :: Bool }

runMailTurn :: Report -> Map Text Text -> ReportChannel -> TaskPorts -> ([Value], MailTurn) -> IO (Result ())
runMailTurn report outcomes requested ports (output, turn) = case turn of
  MailReply _ Nothing -> ignore "no_request"
  MailReply chosen (Just message) -> claim (deliver (reportChannel requested chosen) "reply" "completed" message)
  MailCall ident brief -> claim (placeCall ident brief)
  where
    claim action = portReserve ports >>= either rejected action
    rejected err
      | reason `elem` ["mail_already_submitted", "mail_daily_limit", "mail_address_unavailable"] = ignore reason
      | otherwise = pure (Left err)
      where reason = failureCode err
    ignore reason = Right () <$ report "mail_task_ignored" ["reason" .= (reason :: Text)]
    deliver :: ReportChannel -> Text -> Text -> Text -> Text -> IO (Result ())
    deliver wanted task operation message prefix = sendReport >>= recordOutcome
      where
        channel | portCalls ports = wanted
                | otherwise = ReportByEmail
        body = T.take 3800 (T.strip message)
        sendReport = case channel of
          ReportByEmail -> fmap (const "accepted") <$> portEmail ports prefix body
          ReportByPhone -> fmap callStatus <$> portCallOwner ports body
        recordOutcome sent = Right () <$ report "mail_task_reply"
          ["task" .= task, "operation" .= operation, "result" .= either failureCode id sent
          , "report" .= channelName channel, "web_search" .= any searched output]
        searched item = textField "type" item == Just "web_search_call" && textField "status" item == Just "completed"
    placeCall ident brief prefix = portDial ports brief >>= follow
      where
        channel = reportChannel requested (briefReport brief)
        follow outcome = portFollow ports (output <> [tool]) >>= send . message
          where
            tool = functionOutput ident (either failureValue toJSON outcome)
            operation = either failureCode callStatus outcome
            message (Right (_, MailReply _ (Just answer))) = answer
            message _ = either (callFailure outcomes) (callNotice outcomes) outcome
            send body = deliver channel "outbound_call" operation body prefix

destination :: Call -> (Text -> IO (Result SearchResult)) -> Text -> CallBrief -> IO (Result Text)
destination call search phone brief = case briefContact brief of
  Nothing -> pure (taskNumber validate phone requested)
  Just name -> lookupName name
  where
    validate = validator (callRules call)
    requested = briefNumber brief
    lookupName name = resolve <$> search name
      where
        resolve matches = traverse validate requested >>= select >>= finish
          where select explicit = matches >>= contactDestination name explicit
        finish contact = taskNumber validate contact Nothing

respondToMail :: Call -> RawSend -> UTCTime -> (Value -> IO ()) -> [Value] -> HttpPolicy -> [Value] -> IO (Result ([Value], MailTurn))
respondToMail call send now tokens tools policy input = runExceptT (ExceptT (send request) >>= decode >>= turn)
  where
    chosen = models (callRules call)
    prompt = mailInstructions (callWording call) <> "\n\n" <> timeContext call now
    payload = taskPayload chosen prompt tools input
    request = authorize (Bearer (apiKey chosen)) (httpRequest policy "POST" (responsesUrl chosen) (JsonBody payload))
    decode answer = except (responseStatusResult (const False) (responseStatus answer) *> decodeBody (responseBody answer))
    -- Each answered request counts its tokens for the account.
    turn body = lift (mapM_ tokens (field "usage" body)) *> except (mailTurn body)
