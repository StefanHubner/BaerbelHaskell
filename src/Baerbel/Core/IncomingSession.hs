{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Core.IncomingSession where

import Baerbel.Core.Concurrent (secondsToMicros)
import Baerbel.Core.Accounts ( AccountConfig(..) )
import Baerbel.Core.Call ( Call(..), CallRules(..), CallTools(..), IncomingRules(..))
import Baerbel.Core.Incoming (Decision(..), restrictTools, callerDisplayName)
import Baerbel.Core.Live (LiveConfig)
import Baerbel.Core.Protocol (SessionRole(Restricted), applyInstructions)
import Baerbel.Core.Session (announcementConfig, lastWords, liveConfiguration, sessionFor)
import Baerbel.Core.SMS (Delivery(..))
import Baerbel.Core.Telephony (IncomingEnd(..))
import Baerbel.Core.Wording (Screening(..), Wording(..))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T

screenBudget :: Call -> Bool -> Double -> Double -> Int
screenBudget call allowMessages seconds elapsed = max 0 (min (screeningMicros timing) (floor remaining))
  where
    timing = incomingRules (callRules call)
    reserve | allowMessages = messageWaitMicros timing
            | otherwise = reserveMicros timing
    remaining = fromIntegral (secondsToMicros seconds - secondsToMicros (announcementSeconds timing) - reserve) - elapsed

messageCompletion :: Delivery -> (Wording Text -> Text, IncomingEnd)
messageCompletion Sent = (messageSent, MessageSent)
messageCompletion Failed = (messageUncertain, MessageFailed)
messageCompletion _ = (messageUncertain, MessageUncertain)

announcement :: Call -> (Wording Text -> Text) -> [(Text, Text)] -> (LiveConfig, Text, Int, Int)
announcement call line replacements = (announcementConfig call spoken, lastWords spoken, quietMicros rules, duration)
  where
    rules = callRules call
    spoken = applyInstructions (line (callWording call)) (replacements ++ names call)
    duration = secondsToMicros (announcementSeconds (incomingRules rules))

names :: Call -> [(Text, Text)]
names call = [("{owner}", owner), ("{assistant}", spokenName wording)]
  where
    wording = callWording call
    configured = ownerName (callAccount call)
    requested | T.null configured = ownerDefault wording
              | otherwise = configured
    owner = fromMaybe (ownerDefault wording) (callerDisplayName False requested)

restrictedSettings :: Call -> Bool -> Bool -> LiveConfig
restrictedSettings call allowMessages messageOnly = liveConfiguration call session greeting
  where
    rules = callRules call
    wording = callWording call
    fields = names call
    instructions = identity wording <> "\n\n" <> applyInstructions (screeningInstructions call allowMessages messageOnly) fields
    greeting = applyInstructions (if messageOnly then messageGreeting wording else screenGreeting wording) fields
    tokens | allowMessages = messageTokens (incomingRules rules)
           | otherwise = screenTokens (incomingRules rules)
    tools = restrictTools allowMessages messageOnly (screeningTools (callTools rules))
    session = sessionFor call Restricted instructions instructions tokens tools

-- The screening prompt: the role, how this call may end, whether messages can be
-- taken, then the rules every screening shares.
screeningInstructions :: Call -> Bool -> Bool -> Text
screeningInstructions call allowMessages messageOnly = T.unwords [screenRole parts, mode, taking, sharedRules parts]
  where
    parts = screeningParts (callWording call)
    mode | messageOnly = messageOnlyPart parts
         | otherwise = forwardPart parts
    taking | allowMessages = takeMessagePart parts
           | otherwise = noMessagesPart parts

decisionLabels :: Decision -> (Text, Text)
decisionLabels (Forward reason _ _) = ("forward", reason)
decisionLabels (Decline reason _ _) = ("decline", reason)
decisionLabels (LeaveMessage _ _) = ("message", "message")
