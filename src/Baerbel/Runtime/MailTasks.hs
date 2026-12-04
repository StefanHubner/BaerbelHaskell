module Baerbel.Runtime.MailTasks
  ( emailCommand, phoneCommand, messageText, PhoneTask(..), AccountSettings, ContactLookup, TaskPorts(..), runMailTurn, taskNumber ) where

import Baerbel.Core.AddressBook (contactDestination)
import Baerbel.Core.Contacts (SearchResult)
import Baerbel.Core.Config (Settings(..), booleanSetting, rule, setting, toolDefinitions, withPartyLanguage)
import Baerbel.Core.Error (Failure(..), Result, failure)
import Baerbel.Core.HTTP (Body(..), Request(..), Response(..), decodeBody, responseStatusResult)
import Baerbel.Core.JSON (field, textField)
import Baerbel.Core.Ledger (failureValue)
import Baerbel.Core.Mail
import Baerbel.Core.PhoneNumber (numberValidator)
import Baerbel.Core.Protocol (chatOptions, functionOutput, timeContext)
import Baerbel.Core.Session (CallPurpose(..), hostedTools, telephonyConfiguration)
import Baerbel.Core.Routing (NumberValidator, Permission(Owner), selectRoute)
import Control.Monad (void)
import Baerbel.Core.Telephony (CallReport(..), TelephonyConfig(routeSettings))
import Baerbel.Runtime.Effects (continue)
import Baerbel.Runtime.HTTP (RawSend)
import Baerbel.Runtime.InboundMime (Reader, TextPart(..))
import Baerbel.Runtime.Logging (Report)
import Baerbel.Runtime.MailAWS (MailAWS(..))
import Baerbel.Runtime.MailContent (decodeWords)
import Baerbel.Runtime.MailStore (mailReserved, reserveMail, taskContact, taskOwner)
import Baerbel.Runtime.OutboundCall (PlaceCall)
import Baerbel.Runtime.Storage (AccountStore(..))
import Baerbel.Runtime.Usage (meterReport)
import Data.Aeson (Value, object, toJSON, (.=))
import Data.ByteString (ByteString)
import Data.Either (fromRight)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Data.Time (UTCTime)

-- A task's environment: the account's own settings, the delivery ports and the contact search.
data TaskContext = TaskContext
  { contextSettings :: Settings, contextDomain :: Text, contextLimit :: Int, contextReport :: Report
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

type AccountSettings = Text -> IO (Result Settings)

-- Finds a contact by name in an account's address book, then its Google contacts.
type ContactLookup = AccountStore -> Text -> IO (Result SearchResult)

emailCommand :: AccountSettings -> ContactLookup -> FilePath -> Text -> Int -> Report -> RawSend -> MailAWS
  -> PlaceCall -> Reader -> UTCTime -> Notification -> IO (Result ())
emailCommand settingsFor contacts path domain limit report send aws place parse now mail =
  taskOwner path domain mail >>= continue readCommand
  where
    action = "mail-task:" <> mailId mail
    ignored reason = report "mail_task_ignored" ["reason" .= (reason :: Text)] >> pure (Right ())
    readCommand Nothing = ignored "sender_not_authorized"
    readCommand (Just (account, owner, phone)) = do
      let store = AccountStore path account
      seen <- mailReserved store action
      settings <- settingsFor account
      continue (\configured -> continue (handle configured (TaskOwner store (Just owner) phone)) seen) settings
    handle _ _ True = ignored "mail_already_submitted"
    handle settings owner False = do
      decoded <- decodeWords (mailSubject mail)
      let subject = metadata (fromRight (mailSubject mail) decoded)
          context = TaskContext settings domain limit report send aws place now contacts
          run body = runTask context owner (TaskRequest action subject (mailInput subject body) ReportByEmail)
      readBody >>= continue run
    readBody = fetchMail aws (mailKey mail) >>= either unavailable readText
    readText bytes = messageText parse bytes >>= either unavailable (pure . Right . Just)
    unavailable err
      | failureCode err `elem` ["mail_plain_text_unavailable", "response_too_large", "mail_message_unavailable"] = do
          report "mail_task_message_unavailable" ["error" .= failureCode err]
          pure (Right Nothing)
      | otherwise = pure (Left err)
-- A message's plain text, or the text of its HTML part when it has no plain part.
messageText :: Reader -> ByteString -> IO (Result Text)
messageText parse bytes = do
  plain <- parse PlainText bytes
  case plain of
    Left err | failureCode err == "mail_plain_text_unavailable" -> fmap (fmap mailHTMLText) (parse HTMLText bytes)
    other -> pure other

-- The phone front door: same agent, same steps; reports by phone unless the
-- owner asked for email.
phoneCommand :: AccountSettings -> ContactLookup -> Text -> Int -> Report -> RawSend -> MailAWS -> PlaceCall -> UTCTime
  -> PhoneTask -> IO (Result ())
phoneCommand settingsFor contacts domain limit report send aws place now task =
  mailReserved store action >>= continue (prepare . not)
  where
    store = phoneTaskStore task
    action = "call-task:" <> phoneTaskId task
    prepare False = report "mail_task_ignored" ["reason" .= ("mail_already_submitted" :: Text)] >> pure (Right ())
    prepare True = do
      contact <- taskContact store
      settings <- settingsFor (accountStoreId store)
      continue (\configured -> continue (start configured) contact) settings
    start settings (email, phone) = runTask (TaskContext settings domain limit report send aws place now contacts)
      (TaskOwner store email phone) request
    request = TaskRequest action "" (mailInput "" (Just (phoneTaskText task)))
      (reportChannel ReportByPhone (phoneTaskReport task))

-- Instruction -> agent (answer, or an errand call) -> report by the chosen channel.
runTask :: TaskContext -> TaskOwner -> TaskRequest -> IO (Result ())
runTask context owner request = continue converse wording
  where
    -- Bärbel placing phone calls for a task (errands, report calls) is a plan feature.
    calls = booleanSetting settings "PHONE_ASSISTANT_TASK_CALLS" == Right True
    noCalls = pure (Left (failure "task_calls_not_in_plan"))
    settings = contextSettings context
    store = ownerStore owner
    -- Task events also go to the account's own log.
    report = meterReport store "task" (contextReport context)
    wording = (,) <$> rule settings "integrations.mail" "call_outcomes"
      <*> rule settings "integrations.mail" "REPLY_DEFAULT_SUBJECT"
    converse (outcomes, untitled) = do
      let initial = [requestInput request]
          tools = hostedTools settings <> filter permitted (toolDefinitions settings "MAIL_TASK_TOOLS")
          permitted tool = calls || textField "name" tool /= Just "mail_call"
          tokens usage = report "api_usage" ["service" .= ("openai_task" :: Text), "input_tokens" .= field "input_tokens" usage, "output_tokens" .= field "output_tokens" usage]
          chat = respondToMail settings (contextSend context) (contextNow context) tokens
          ports = TaskPorts
            { portReserve = reserveMail store (contextLimit context) (contextNow context) (requestAction request)
            , portEmail = emailOwner untitled
            , portCallOwner = if calls then callOwner else const noCalls
            , portDial = if calls then dial else const noCalls
            , portCalls = calls
            , portFollow = \output -> chat [] 15 (initial <> output) }
      result <- chat tools 42 initial
      case result of
        Left err -> report "mail_task_model_failed" ["error" .= failureCode err] >> pure (Left err)
        Right turn -> runMailTurn report outcomes (requestChannel request) ports turn
    dial brief = do
      number <- destination settings (contextContacts context store) (ownerPhone owner) brief
      let text = T.take 2000 (briefText brief)
          place target = contextPlace context (withPartyLanguage [target] settings) ErrandCall store target text
      continue (\target -> continue (const (place target)) (permittedRoute target)) number
    -- The same rule as for putting the owner through: no calls abroad unless the plan allows them.
    permittedRoute target = do
      native <- telephonyConfiguration settings
      void (selectRoute Right (routeSettings native) Owner target)
    emailOwner untitled prefix message = case ownerEmail owner of
      Nothing -> pure (Left (failure "task_owner_email_unavailable"))
      Just address -> submitMail (contextAWS context) (baerbelSender (contextDomain context) prefix)
        (taskReply (settingsDefaultLanguage settings) untitled address (requestSubject request) message)
    callOwner message = contextPlace context settings ReportCall store (ownerPhone owner) (T.take 2000 message)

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
        _ -> continue action claimed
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

destination :: Settings -> (Text -> IO (Result SearchResult)) -> Text -> CallBrief -> IO (Result Text)
destination settings search phone brief = case briefContact brief of
  Nothing -> pure (taskNumber validator phone requested)
  Just name -> continue (lookupName name) validator
  where
    validator = numberValidator settings
    requested = briefNumber brief
    lookupName name validate = do
      matches <- search name
      pure $ do
        explicit <- traverse validate requested
        contact <- matches >>= contactDestination name explicit
        taskNumber validator contact Nothing

taskNumber :: Result NumberValidator -> Text -> Maybe Text -> Result Text
taskNumber validator phone requested = do
  validate <- validator
  let candidate = fromMaybe phone requested
  validate candidate

respondToMail :: Settings -> RawSend -> UTCTime -> (Value -> IO ()) -> [Value] -> Int -> [Value] -> IO (Result ([Value], MailTurn))
respondToMail settings send now tokens tools timeout input = continue exchange instructions
  where
    instructions = do
      prompt <- rule settings "integrations.mail" "EMAIL_AGENT_INSTRUCTIONS"
      clock <- timeContext settings now
      pure (prompt <> "\n\n" <> clock)
    token = setting settings "OPENAI_API_KEY"
    model = setting settings "OPENAI_CHAT_MODEL"
    effort = setting settings "OPENAI_CHAT_REASONING_EFFORT"
    tier = setting settings "OPENAI_CHAT_SERVICE_TIER"
    choice :: Text
    choice | null tools = "none"
           | otherwise = "auto"
    exchange prompt = do
      let options = chatOptions model effort tier
          payload = object (options ++ ["instructions" .= prompt, "input" .= input, "store" .= False,
            "tools" .= tools, "tool_choice" .= choice, "parallel_tool_calls" .= False,
            "include" .= (["reasoning.encrypted_content"] :: [Text]), "text" .= mailReplyFormat,
            "max_output_tokens" .= (2048 :: Int)])
          authorization = "Bearer " <> T.encodeUtf8 token
          request = Request "POST" "https://api.openai.com/v1/responses" [("Authorization", authorization)] [] (JsonBody payload) 262144 timeout
      response <- send request
      let body = response >>= \answer -> responseStatusResult (const False) (responseStatus answer) >> decodeBody (responseBody answer)
      -- Each answered request counts its tokens for the account.
      either (const (pure ())) (mapM_ tokens . field "usage") body
      pure (body >>= mailTurn)
