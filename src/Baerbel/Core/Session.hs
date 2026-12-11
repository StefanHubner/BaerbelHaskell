{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Core.Session
  ( CallPurpose(..), sessionFor, liveConfiguration, announcementConfig, handoffAnnouncement, pinConfiguration
  , endConfiguration, outboundConversation, hostedTools, buildSessionWithProfile, ownText
  , salutation, timeContext, lastWords, inOrder ) where

import Baerbel.Core.Accounts ( AccountConfig(..) )
import Baerbel.Core.Call ( Call(..), CallRules(..), CallTools(..), Models(..))
import Baerbel.Core.Config (withOwnerName)
import Baerbel.Core.EndCall (EndConfig(..))
import Baerbel.Core.JSON (textField)
import Baerbel.Core.Live (LiveConfig(..))
import qualified Baerbel.Core.Pin as Pin
import Baerbel.Core.Protocol (SessionRole(..), SessionSettings(..), applyInstructions, greetingCommand, sessionConfig)
import Baerbel.Core.Wording (Outbound(..), Wording(..), promptKeys)
import Data.Aeson (Value)
import Data.List (elemIndex, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (LocalTime(..), TimeOfDay(..), UTCTime, ZonedTime, defaultTimeLocale, formatTime, timeZoneName, utcToZonedTime)
import Data.Time.Zones (timeZoneForUTCTime, utcToLocalTimeTZ)

-- An errand call talks to someone else for the owner; a report call phones the
-- owner with a task's result. Each has its own wording.
data CallPurpose = ErrandCall | ReportCall deriving (Eq, Show)

-- A live session with this call's models and the account's voice.
sessionFor :: Call -> SessionRole -> Text -> Text -> Int -> [Value] -> SessionSettings
sessionFor (Call rules account _) role voice backend tokens tools = SessionSettings role (liveModel chosen) (liveVoice account)
  voice (chatModel chosen) backend (chatEffort chosen) (chatTier chosen) tokens tools (liveProviderRate (liveTemplate rules))
  where chosen = models rules

liveConfiguration :: Call -> SessionSettings -> Text -> LiveConfig
liveConfiguration (Call rules _ wording) session greeting = (liveTemplate rules)
  { liveSession = sessionConfig session, liveGreeting = greetingCommand (greetingPrefix wording) greeting
  , liveBackground = background wording }

announcementConfig :: Call -> Text -> LiveConfig
announcementConfig call = liveConfiguration call session
  where
    wording = callWording call
    session = sessionFor call Announcement (identity wording <> "\n\n" <> announcing wording) "" 0 []

handoffAnnouncement :: Call -> Text -> (LiveConfig, Text, Int, Int)
handoffAnnouncement call line = (announcementConfig call line, lastWords line, quietMicros rules, announceMicros rules)
  where rules = callRules call

-- The last five words, which tell when a spoken line is complete.
lastWords :: Text -> Text
lastWords line = T.unwords (drop (max 0 (length spoken - 5)) spoken)
  where spoken = T.words line

pinConfiguration :: Call -> Pin.PinConfig
pinConfiguration (Call rules account wording) = (pinTemplate rules)
  { Pin.pinEncoded = pinHash account, Pin.pinPrompt = promptPin wording
  , Pin.pinIncorrect = incorrectPin wording, Pin.pinVerified = verifiedPin wording }

endConfiguration :: Call -> EndConfig
endConfiguration (Call rules _ wording) = EndConfig (farewell wording) (farewellDone wording) (farewellMicros rules)

outboundConversation :: Call -> CallPurpose -> Text -> Text -> (LiveConfig, EndConfig)
outboundConversation call purpose name brief = (liveConfiguration call session opening, ending)
  where
    rules = callRules call
    wording = callWording call
    out | purpose == ErrandCall = errand wording
        | otherwise = reportCall wording
    voice = identity wording <> "\n\n" <> withOwnerName name (outInstructions out) <> "\n\n" <> outEnding out
    backend = voice <> "\n\n" <> outBrief out <> "\n" <> brief
    session = sessionFor call Owner backend backend (chatTokens (models rules)) (outboundEndTools (callTools rules))
    opening = withOwnerName name (outGreeting out)
    ending = EndConfig (outFarewell out) (outFarewellDone out) (farewellMicros rules)

hostedTools :: Call -> [Value]
hostedTools call
  | webSearch rules = webTools (callTools rules)
  | otherwise = []
  where rules = callRules call

-- The voice model reads the identity, the conversation policy and the voice part
-- of each prompt block that applies; the backend reads the backend parts. Facts
-- about this call (saved profile, time) come last.
buildSessionWithProfile :: Call -> UTCTime -> Text -> [Value] -> SessionSettings
buildSessionWithProfile call now profile tools =
  sessionFor call Owner (paragraphs voice) (paragraphs backend) (liveTokens (models rules)) tools
  where
    rules = callRules call
    wording = callWording call
    names = mapMaybe (textField "name") tools
    offers prefixes = any (\name -> any (`T.isPrefixOf` name) prefixes) names
    pin = not (T.null (pinHash (callAccount call)))
    protected = Pin.pinPrefixes (pinTemplate rules)
    blocks = [promptBlock call key | (True, key) <- promptKeys (pin && offers protected) (webSearch rules) offers]
    saved = [profile | offers ["profile_"]]
    time = timeContext call now
    voice = identity wording : ownText call instructionsText liveDefault : map fst blocks ++ saved ++ [time]
    backend = map snd blocks ++ saved ++ [time]

-- A block's voice and backend parts; either may be absent.
promptBlock :: Call -> Text -> (Text, Text)
promptBlock call key = (part "voice", part "backend")
  where
    parts = Map.findWithDefault Map.empty key (prompts (callWording call))
    part name = withOwnerName (ownerName (callAccount call)) (Map.findWithDefault "" name parts)

-- The account's own text, else the configured default with the owner's name.
ownText :: Call -> (AccountConfig -> Text) -> (Wording Text -> Text) -> Text
ownText call own fallback
  | T.null custom = withOwnerName (ownerName (callAccount call)) (fallback (callWording call))
  | otherwise = custom
  where custom = own (callAccount call)

paragraphs :: [Text] -> Text
paragraphs = T.intercalate "\n\n" . filter (not . T.null) . map T.strip

-- The time-of-day salutation for {{salutation}} in the greeting, in the configured
-- zone. The salutations start at hour 0, so one always applies.
salutation :: Call -> UTCTime -> Text
salutation call now = maybe "" snd (Map.lookupLE hour (salutations (callWording call)))
  where hour = todHour (localTimeOfDay (utcToLocalTimeTZ (callZone (callRules call)) now))

timeContext :: Call -> UTCTime -> Text
timeContext call now = applyInstructions (timeTemplate (callWording call))
  [("{local_time}", isoTime local), ("{zone}", T.pack (timeZoneName offset))]
  where
    offset = timeZoneForUTCTime (callZone (callRules call)) now
    local = utcToZonedTime offset now

isoTime :: ZonedTime -> Text
isoTime stamp = date <> prefix <> ":" <> suffix
  where
    date = T.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S" stamp)
    offset = T.pack (formatTime defaultTimeLocale "%z" stamp)
    (prefix, suffix) = T.splitAt 3 offset

-- Items in the configured order by name; those it does not name come last, in the order given.
inOrder :: [Text] -> (a -> Text) -> [a] -> [a]
inOrder order name = sortOn rank
  where rank item = fromMaybe (length order) (elemIndex (name item) order)
