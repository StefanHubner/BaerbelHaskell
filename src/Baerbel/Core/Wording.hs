{-# LANGUAGE DeriveFunctor #-}
module Baerbel.Core.Wording (Wording(..), Outbound(..), Screening(..), Wordings, wordings, wordingFor, promptKeys) where

import Baerbel.Core.Background (BackgroundRules)
import Baerbel.Core.Config (Global, Settings(..), languageIds, rule)
import Baerbel.Core.Error (Result, failure)
import Baerbel.Core.Events (EventRules)
import Baerbel.Core.Incoming (HandoffRules)
import Baerbel.Core.Mail (ReplyLayout)
import Baerbel.Core.Messages (MessageRules)
import Baerbel.Core.Notes (NoteRules)
import Baerbel.Core.Routing (RoutePhrases)
import Data.Aeson (FromJSON, Value)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text

-- What calls say, and tell the model, in one language. Parsed at startup for every
-- language; a call picks its language and fills in the account's assistant name.
-- The structured rules (speech, PIN prompts, handoff, notes, messages) name no assistant.
data Wording t = Wording
  { identity :: t, liveDefault :: t, greetingDefault :: t, ownerDefault :: t, salutations :: Map Int t
  , prompts :: Map Text (Map Text t)
  , greetingPrefix :: t, announcing :: t, timeTemplate :: t, farewell :: t, farewellDone :: t
  , noteAnnouncement :: t, noteCompletion :: t, noteSilence :: t, summaryRequest :: t
  , mailInstructions :: t, replySubject :: t, replyLayout :: ReplyLayout, callOutcomes :: Map Text t, errand :: Outbound t, reportCall :: Outbound t
  , spokenName :: t, screeningParts :: Screening t, screenGreeting :: t, messageGreeting :: t, knownGreeting :: t
  , forwardAnnouncement :: t, declineAnnouncement :: t, messageSent :: t, messageUncertain :: t, unavailableMessage :: t
  , promptPin :: Value, incorrectPin :: Value, verifiedPin :: Value, speech :: RoutePhrases, background :: BackgroundRules
  , handoff :: HandoffRules, selection :: NoteRules, messageRules :: MessageRules, eventRules :: EventRules }
  deriving (Functor)

-- An outbound call's wording: an errand for the owner, or a report call to the owner.
data Outbound t = Outbound
  { outInstructions :: t, outGreeting :: t, outEnding :: t, outBrief :: t, outFarewell :: t, outFarewellDone :: t }
  deriving (Functor)

-- The screening prompt's parts (rules.incoming.screening).
data Screening t = Screening
  { screenRole :: t, messageOnlyPart :: t, forwardPart :: t, takeMessagePart :: t, noMessagesPart :: t, sharedRules :: t }
  deriving (Functor)

-- The base language's wording and each configured language's.
data Wordings = Wordings (Wording Text) (Map Text (Wording Text))

wordings :: Global -> Result Wordings
wordings global = Wordings <$> parse "" <*> (Map.fromList <$> traverse named (languageIds global))
  where
    -- The placeholder stays in place until a call fills in its assistant.
    parse lang = wording (Settings global Map.empty lang "{{assistant_name}}")
    named lang = (,) lang <$> parse lang

-- A language's wording with the assistant's name; other languages speak the base language.
wordingFor :: Wordings -> Text -> Text -> Wording Text
wordingFor (Wordings base table) lang assistant = Text.replace "{{assistant_name}}" assistant <$> Map.findWithDefault base lang table

wording :: Settings -> Result (Wording Text)
wording settings = Wording <$> rule settings "config" "ASSISTANT_IDENTITY_INSTRUCTIONS"
  <*> fallback "live_instructions" <*> fallback "greeting" <*> fallback "incoming_owner_name" <*> (fallback "salutations" >>= fromMidnight)
  <*> (Map.fromList <$> traverse (block . snd) (promptKeys True True (const True)))
  <*> protocol "greetingPrefix" <*> protocol "announcementInstructions" <*> protocol "timeContext"
  <*> protocol "farewellText" <*> protocol "farewellCompletion"
  <*> notes "announcement" <*> notes "completion" <*> notes "silence" <*> notes "summary_request"
  <*> mail "EMAIL_AGENT_INSTRUCTIONS" <*> mail "REPLY_DEFAULT_SUBJECT" <*> mail "reply" <*> mail "call_outcomes"
  <*> outbound "OUTBOUND_CALL" <*> outbound "REPORT_CALL"
  <*> incoming "spokenName" <*> (incoming "screening" >>= screeningOf) <*> incoming "screenGreeting" <*> incoming "messageGreeting"
  <*> incoming "knownGreeting" <*> incoming "forwardAnnouncement" <*> incoming "declineAnnouncement"
  <*> incoming "messageSent" <*> incoming "messageUncertain" <*> incoming "unavailableMessage"
  <*> pin "prompt" <*> pin "incorrect" <*> pin "verified" <*> rule settings "telephony" "speech"
  <*> rule settings "live" "background" <*> incoming "handoff" <*> rule settings "notes" "selection"
  <*> rule settings "incoming_messages" "service" <*> rule settings "incoming_events" "reader"
  where
    fallback, protocol, notes, mail, incoming, pin :: FromJSON a => Text -> Result a
    fallback = rule settings "settings"
    protocol = rule settings "protocol"
    notes = rule settings "note_taker"
    mail = rule settings "integrations.mail"
    incoming = rule settings "incoming"
    pin = rule settings "pin"
    block key = (,) key <$> rule settings "prompts" key
    screeningOf parts = Screening <$> part "role" <*> part "message_only" <*> part "forward"
      <*> part "take_message" <*> part "no_messages" <*> part "rules"
      where part key = maybe (Left (failure ("missing_rule:incoming.screening." <> key))) Right (Map.lookup key parts)
    -- Every hour of the day has a salutation.
    fromMidnight phrases
      | Map.member 0 phrases = Right phrases
      | otherwise = Left (failure "missing_salutation")
    outbound prefix = Outbound <$> part "INSTRUCTIONS" <*> part "GREETING" <*> part "END_INSTRUCTIONS"
      <*> part "BRIEF_HEADER" <*> part "FAREWELL" <*> part "FAREWELL_COMPLETION"
      where part key = mail (prefix <> "_" <> key)

-- The prompt blocks (rules.prompts) of an owner call in order, each with whether
-- it applies: most apply when the call offers their tools.
promptKeys :: Bool -> Bool -> ([Text] -> Bool) -> [(Bool, Text)]
promptKeys pin web offers =
  [ (True, "delegation"), (offers ["assistant_help"], "help"), (pin, "pin")
  , (offers ["gmail_send", "gmail_reply", "calendar_create"], "approval")
  , (offers ["profile_"], "profile"), (offers ["windguru_"], "windguru"), (offers ["gmail_"], "gmail")
  , (offers ["mail_"], "mail"), (offers ["owner_note_"], "owner_notes"), (offers ["calendar_"], "calendar")
  , (offers ["maps_"], "maps"), (offers ["contacts_"], "contacts"), (offers ["direct_call"], "direct_call")
  , (offers ["end_call"], "end_call"), (not (offers mutations), "read_only"), (not web, "web_disabled")
  ]
  where
    mutations = ["mail_send", "gmail_send", "gmail_reply", "calendar_create", "profile_set", "profile_forget",
                 "owner_note_send", "direct_call", "end_call"]
