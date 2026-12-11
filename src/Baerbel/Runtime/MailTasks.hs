module Baerbel.Runtime.MailTasks
  ( emailCommand, phoneCommand, messageText, PhoneTask(..), AccountCall, ContactLookup, TaskPorts(..), runMailTurn, taskNumber ) where

import Baerbel.Core.AddressBook (contactDestination)
import Baerbel.Core.Contacts (SearchResult)
import Baerbel.Core.Accounts ( AccountConfig(..) )
import Baerbel.Core.Call (Call(..), CallRules(..), CallTools(..), forParty, Models(..))
import Baerbel.Core.Error (Failure(..), Result, failure)
import Baerbel.Core.HTTP (Auth(Bearer), authorize, Body(..), decodeBody, HttpPolicy, httpRequest, Response(..), responseStatusResult)
import Baerbel.Core.JSON (field, textField)
import Baerbel.Core.Ledger (failureValue)
import Baerbel.Core.Mail
import Baerbel.Core.Protocol (chatOptions, functionOutput)
import Baerbel.Core.Session (CallPurpose(..), hostedTools, timeContext)
import Baerbel.Core.Wording (Wording(..))
import Baerbel.Core.Routing (NumberValidator, Permission(Owner), selectRoute)
import Control.Monad (void)
import Baerbel.Core.Telephony (CallReport(..))
import Baerbel.Runtime.Port.HTTP (RawSend)
import Baerbel.Runtime.InboundMime (Reader, TextPart(..))
import Baerbel.Runtime.Logging (Report)
import Baerbel.Runtime.MailAWS (MailAWS(..))
import Baerbel.Runtime.MailContent (decodeWords)
import Baerbel.Runtime.Store.Mail (mailReserved, reserveMail, taskContact, taskOwner)
import Baerbel.Runtime.OutboundCall (PlaceCall)
import Baerbel.Runtime.Store.Database (AccountStore(..), Database)
import Baerbel.Runtime.Usage (meterReport)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import Data.Aeson (Value, object, toJSON, (.=))
import Data.ByteString (ByteString)
import Data.Either (fromRight)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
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
  { requestAction :: Text, requestSubject :: Text, requestInput :: Value, requestChannel :: ReportChannel }

-- An instruction the owner gave Bärbel during a call, run after it by the task worker.
data PhoneTask = PhoneTask
  { phoneTaskStore :: AccountStore, phoneTaskId :: Text, phoneTaskText :: Text, phoneTaskReport :: Maybe ReportChannel }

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
    readCommand (account, owner, phone) = do
      let store = AccountStore database account
      seen <- ExceptT (mailReserved store action)
      call <- ExceptT (callFor account)
      handle call (TaskOwner store (Just owner) phone) seen
    handle _ _ True = ignored "mail_already_submitted"
    handle call owner False = do
      decoded <- lift (decodeWords (mailSubject mail))
      let subject = metadata (fromRight (mailSubject mail) decoded)
          context = TaskContext call domain limit report send aws place now contacts
      body <- readBody
      ExceptT (runTask context owner (TaskRequest action subject (mailInput subject body) ReportByEmail))
    readBody = lift (fetchMail aws (mailKey mail)) >>= either unavailable readText
    readText bytes = lift (messageText parse bytes) >>= either unavailable (pure . Just)
    unavailable err
      | failureCode err `elem` ["mail_plain_text_unavailable", "response_too_large", "mail_message_unavailable"] = do
          lift (report "mail_task_message_unavailable" ["error" .= failureCode err])
          pure Nothing
      | otherwise = except (Left err)

-- A message's plain text, or the text of its HTML part when it has no plain part.
messageText :: Reader -> ByteString -> IO (Result Text)
messageText parse bytes = do
  plain <- parse PlainText bytes
  case plain of
    Left err | failureCode err == "mail_plain_text_unavailable" -> fmap (fmap mailHTMLText) (parse HTMLText bytes)
    other -> pure other

-- The phone front door: same agent, same steps; reports by phone unless the
-- owner asked for email.
phoneCommand :: AccountCall -> ContactLookup -> Text -> Int -> Report -> RawSend -> MailAWS -> PlaceCall -> UTCTime
  -> PhoneTask -> IO (Result ())
phoneCommand callFor contacts domain limit report send aws place now task =
  runExceptT (ExceptT (mailReserved store action) >>= prepare)
  where
    store = phoneTaskStore task
    action = "call-task:" <> phoneTaskId task
    prepare True = lift (report "mail_task_ignored" ["reason" .= ("mail_already_submitted" :: Text)])
    prepare False = do
      (email, phone) <- ExceptT (taskContact store)
      call <- ExceptT (callFor (accountStoreId store))
      ExceptT (start call email phone)
    start call email phone = runTask (TaskContext call domain limit report send aws place now contacts)
      (TaskOwner store email phone) request
    request = TaskRequest action "" (mailInput "" (Just (phoneTaskText task)))
      (reportChannel ReportByPhone (phoneTaskReport task))

-- Instruction -> agent (answer, or an errand call) -> report by the chosen channel.
runTask :: TaskContext -> TaskOwner -> TaskRequest -> IO (Result ())
runTask context owner request = converse (callOutcomes wording) (replySubject wording)
  where
    call = contextCall context
    wording = callWording call
    -- Bärbel placing phone calls for a task (errands, report calls) is a plan feature.
    calls = taskCalls (callAccount call)
    noCalls = pure (Left (failure "task_calls_not_in_plan"))
    store = ownerStore owner
    -- Task events also go to the account's own log.
    report = meterReport store "task" (contextReport context)
    converse outcomes untitled = do
      let initial = [requestInput request]
          chosen = models (callRules call)
          tools = hostedTools call <> filter permitted (taskTools (callTools (callRules call)))
          permitted tool = calls || textField "name" tool /= Just "mail_call"
          tokens usage = report "api_usage" ["service" .= ("openai_task" :: Text), "input_tokens" .= field "input_tokens" usage, "output_tokens" .= field "output_tokens" usage]
          chat = respondToMail call (contextSend context) (contextNow context) tokens
          ports = TaskPorts
            { portReserve = reserveMail store (contextLimit context) (contextNow context) (requestAction request)
            , portEmail = emailOwner untitled
            , portCallOwner = if calls then callOwner else const noCalls
            , portDial = if calls then dial else const noCalls
            , portCalls = calls
            , portFollow = \output -> chat [] (followHttp chosen) (initial <> output) }
      result <- chat tools (responsesHttp chosen) initial
      case result of
        Left err -> report "mail_task_model_failed" ["error" .= failureCode err] >> pure (Left err)
        Right turn -> runMailTurn report outcomes (requestChannel request) ports turn
    dial brief = runExceptT $ do
      target <- ExceptT (destination call (contextContacts context store) (ownerPhone owner) brief)
      except (permittedRoute target)
      let text = T.take 2000 (briefText brief)
      ExceptT (contextPlace context (forParty [target] call) ErrandCall store target text)
    -- The same rule as for putting the owner through: no calls abroad unless the plan allows them.
    permittedRoute target = void (selectRoute Right (routes (callAccount call)) Owner target)
    emailOwner untitled prefix message = case ownerEmail owner of
      Nothing -> pure (Left (failure "task_owner_email_unavailable"))
      Just address -> submitMail (contextAWS context) (baerbelSender (contextDomain context) prefix)
        (taskReply (language (callAccount call)) untitled address (requestSubject request) message)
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
  MailReply _ Nothing -> report "mail_task_ignored" ["reason" .= ("no_request" :: Text)] >> pure (Right ())
  MailReply chosen (Just message) -> claim (deliver (reportChannel requested chosen) "reply" "completed" message)
  MailCall ident brief -> claim (placeCall ident brief)
  where
    claim action = do
      claimed <- portReserve ports
      case claimed of
        Left err | failureCode err `elem` ["mail_already_submitted", "mail_daily_limit", "mail_address_unavailable"] ->
          report "mail_task_ignored" ["reason" .= failureCode err] >> pure (Right ())
        Left err -> pure (Left err)
        Right prefix -> action prefix
    deliver :: ReportChannel -> Text -> Text -> Text -> Text -> IO (Result ())
    deliver wanted task operation message prefix = do
      let channel | portCalls ports = wanted
                  | otherwise = ReportByEmail
          body = T.take 3800 (T.strip message)
      sent <- case channel of
        ReportByEmail -> portEmail ports prefix body
        ReportByPhone -> fmap callStatus <$> portCallOwner ports body
      let code = either failureCode (const "accepted") sent
          searched item = textField "type" item == Just "web_search_call" && textField "status" item == Just "completed"
      report "mail_task_reply" ["task" .= task, "operation" .= operation, "result" .= code
        , "report" .= channelName channel, "web_search" .= any searched output]
      pure (Right ())
    placeCall ident brief prefix = do
      outcome <- portDial ports brief
      let observed = either (callFailure outcomes) (callNotice outcomes) outcome
          detail = either failureValue toJSON outcome
          tool = functionOutput ident detail
          operation = either failureCode callStatus outcome
      response <- portFollow ports (output <> [tool])
      let message = case response of
            Right (_, MailReply _ (Just answer)) -> answer
            _ -> observed
      deliver (reportChannel requested (briefReport brief)) "outbound_call" operation message prefix

channelName :: ReportChannel -> Text
channelName ReportByEmail = "email"
channelName ReportByPhone = "phone"

-- Outcome sentences live in configuration (integrations.mail.call_outcomes) so
-- they follow the configured language; only the code-to-outcome mapping is here.
callFailure :: Map Text Text -> Failure -> Text
callFailure outcomes err = outcomeText outcomes outcome
  where
    code = failureCode err
    outcome
      | failureUncertain err = "uncertain"
      | code `elem` ["invalid_e164_number", "international_number_required", "destination_class_not_permitted"] = "invalid_number"
      | code `elem` ["outbound_identity_unavailable", "outbound_sip_password_required", "contact_not_found"
                    , "contact_ambiguous", "contact_number_mismatch", "contact_number_unavailable"] = code
      | otherwise = "failed"

callNotice :: Map Text Text -> CallReport -> Text
callNotice outcomes (CallReport status transcript) = outcomeText outcomes outcome
  where
    outcome
      | status `elem` ["busy", "no_answer", "not_connected"] = status
      | T.null transcript = "no_reply"
      | otherwise = "no_summary"

outcomeText :: Map Text Text -> Text -> Text
outcomeText outcomes outcome = Map.findWithDefault "" outcome outcomes

destination :: Call -> (Text -> IO (Result SearchResult)) -> Text -> CallBrief -> IO (Result Text)
destination call search phone brief = case briefContact brief of
  Nothing -> pure (taskNumber validate phone requested)
  Just name -> lookupName name
  where
    validate = validator (callRules call)
    requested = briefNumber brief
    lookupName name = do
      matches <- search name
      pure $ do
        explicit <- traverse validate requested
        contact <- matches >>= contactDestination name explicit
        taskNumber validate contact Nothing

taskNumber :: NumberValidator -> Text -> Maybe Text -> Result Text
taskNumber validate phone requested = validate (fromMaybe phone requested)

respondToMail :: Call -> RawSend -> UTCTime -> (Value -> IO ()) -> [Value] -> HttpPolicy -> [Value] -> IO (Result ([Value], MailTurn))
respondToMail call send now tokens tools policy input = exchange (mailInstructions (callWording call) <> "\n\n" <> timeContext call now)
  where
    Models token _ model effort tier _ _ url _ _ = models (callRules call)
    choice :: Text
    choice | null tools = "none"
           | otherwise = "auto"
    exchange prompt = do
      let options = chatOptions model effort tier
          payload = object (options ++ ["instructions" .= prompt, "input" .= input, "store" .= False,
            "tools" .= tools, "tool_choice" .= choice, "parallel_tool_calls" .= False,
            "include" .= (["reasoning.encrypted_content"] :: [Text]), "text" .= mailReplyFormat,
            "max_output_tokens" .= (2048 :: Int)])
          request = authorize (Bearer token) (httpRequest policy "POST" url (JsonBody payload))
      response <- send request
      let body = response >>= \answer -> responseStatusResult (const False) (responseStatus answer) >> decodeBody (responseBody answer)
      -- Each answered request counts its tokens for the account.
      either (const (pure ())) (mapM_ tokens . field "usage") body
      pure (body >>= mailTurn)
