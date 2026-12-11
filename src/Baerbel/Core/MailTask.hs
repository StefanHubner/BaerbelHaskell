{-# LANGUAGE OverloadedStrings #-}
-- The decisions of a mailed or phoned task: how its call ends up in the report, and what it asks the model.
module Baerbel.Core.MailTask (channelName, callFailure, callNotice, outcomeText, reportDraft, taskNumber, taskPayload) where

import Baerbel.Core.Accounts (AccountConfig(language))
import Baerbel.Core.Call (Call(..), Models(..))
import Baerbel.Core.Error (Failure(..), Result, orFailure)
import Baerbel.Core.Mail (Draft(..), ReportChannel(..), mailReplyFormat, taskReply)
import Baerbel.Core.MIME (File)
import Baerbel.Core.Wording (Wording(replyLayout, replySubject))
import Baerbel.Core.Protocol (chatOptions)
import Baerbel.Core.Routing (NumberValidator)
import Baerbel.Core.Telephony (CallReport(..))
import Data.Aeson (Value, object, (.=))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T

reportDraft :: Call -> Maybe Text -> Text -> Text -> [File] -> Result Draft
reportDraft call email subject message files = build <$> orFailure "task_owner_email_unavailable" email
  where
    wording = callWording call
    build address = draft {draftFiles = files}
      where draft = taskReply (replyLayout wording) (language (callAccount call)) (replySubject wording) address subject message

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

taskNumber :: NumberValidator -> Text -> Maybe Text -> Result Text
taskNumber validate phone requested = validate (fromMaybe phone requested)

-- One turn of the task's conversation with the model, given its instructions, tools and input so far.
taskPayload :: Models -> Text -> [Value] -> [Value] -> Value
taskPayload chosen prompt tools input = object (options ++ ["instructions" .= prompt, "input" .= input, "store" .= False,
  "tools" .= tools, "tool_choice" .= choice, "parallel_tool_calls" .= False,
  "include" .= (["reasoning.encrypted_content"] :: [Text]), "text" .= mailReplyFormat,
  "max_output_tokens" .= (2048 :: Int)])
  where
    options = chatOptions (chatModel chosen) (chatEffort chosen) (chatTier chosen)
    choice :: Text
    choice | null tools = "none"
           | otherwise = "auto"
