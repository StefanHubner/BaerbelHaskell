module Baerbel.Core.Asterisk
  ( Site(..), Sip(..), ProLine(..), Roster(..), renderSite
  , managedName, wireModules, moduleNames, templateNames, proEndpoint, outboundProEndpoint, accountLines
  , resumeContext, directCallContext, screenedForwardContext, publicForwardContext, publicAnsweredContext, inboundContext, screeningContext, messageContext, homeInboundContext, accountEntryContext, codeDialContext, codeSayContext, carrierEndpoint, telematicaEndpoint, outboundEndpoint, homeEndpoint, proPrefix ) where

import Baerbel.Core.Error (failure, orFailure, Result)
import Baerbel.Core.JSON (camelOptions)
import Data.Aeson (FromJSON(..), Options(rejectUnknownFields), genericParseJSON)
import Data.List (stripPrefix)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import GHC.Generics (Generic)

data Site = Site
  { siteDirectory :: FilePath, siteLocalAccount :: Text, siteSettings :: Map Text (Map Text Text) }
  deriving (Generic)
instance FromJSON Site where parseJSON = genericParseJSON ((camelOptions 4) {rejectUnknownFields = True})

-- A SIP line; its code is the calling code of its number, without the plus.
data Sip = Sip {sipNumber :: Text, sipCode :: Text, sipUser :: Text, sipPassword :: Text}
data ProLine = ProLine {proLineSip :: Sip, proLinePhone :: Text, proLineOutboundPassword :: Maybe Text}
data Roster = Roster {standardSip :: Sip, proSip :: Map Text ProLine}

managedName :: FilePath -> Maybe FilePath
managedName name = stripPrefix "phone-assistant-" name >>= valid
  where
    valid path | not (null path) && all allowed path = Just path
               | otherwise = Nothing
    allowed char = char `elem` ("abcdefghijklmnopqrstuvwxyz0123456789-." :: String)

renderSite :: Site -> Roster -> Map FilePath Text -> Result (Map FilePath Text)
renderSite site roster templates = rendered >>= finishFiles
  where
    rendered = build <$> required account linesByUser <*> required "pro-pjsip.conf" templates <*> carrierNumber
    carrierNumber = required "telematica" (siteSettings site) >>= required "number"
    extras = Map.delete account linesByUser
    build local proTemplate carrierDid = Map.insert "pro-pjsip.conf" (Text.intercalate "\n" pro) files
      where
        plan = localFields local ++ proRoutes account extras ++ siteFields site ++ [("@@ACCOUNT_LINES@@", accountLines linesByUser)]
        fields = plan ++ sipFields "SHARED" (standardSip roster) ++ [("@@TELEMATICA_DIGITS@@", Text.drop 1 carrierDid)]
        files = Map.map (replaceAll fields) templates
        pro = Map.elems (Map.mapWithKey (renderPro fields proTemplate) linesByUser)
    account = siteLocalAccount site
    linesByUser = proSip roster
    localFields local = [("@@LOCAL_ACCOUNT@@", account), ("@@LOCAL_PHONE@@", proLinePhone local)
      , ("@@LOCAL_DID@@", sipNumber (proLineSip local)), ("@@LOCAL_CODE@@", sipCode (proLineSip local))]

siteFields :: Site -> [(Text, Text)]
siteFields = concatMap fields . Map.toList . siteSettings
  where fields (group, values) = [("@@" <> group <> "." <> key <> "@@", value) | (key, value) <- Map.toList values]

renderPro :: [(Text, Text)] -> Text -> Text -> ProLine -> Text
renderPro fields source ident line = inbound <> outbound
  where
    (incoming, outgoing) = Text.breakOn "[@@OUTBOUND_ENDPOINT@@]" source
    assigned = proLineSip line
    inbound = replaceAll (("@@ENDPOINT@@", proEndpoint ident) : sipFields "SIP" assigned ++ fields) incoming
    outbound = maybe "" renderOutbound (proLineOutboundPassword line)
    renderOutbound password = replaceAll replacements outgoing
      where
        number = sipNumber assigned
        credential = Sip number (sipCode assigned) number password
        replacements = ("@@OUTBOUND_ENDPOINT@@", outboundProEndpoint ident) : sipFields "OUTBOUND" credential ++ fields

-- The body of [baerbel-account-line]: every outgoing AA call takes the trunk and
-- caller ID chosen here for PA_ACCOUNT. A Pro account presents its own number,
-- on its dedicated trunk when outbound credentials exist; others keep the shared line.
accountLines :: Map Text ProLine -> Text
accountLines = Text.concat . concatMap line . Map.toList
  where
    line (ident, pro) = number : maybe [] (const [trunk]) (proLineOutboundPassword pro)
      where
        when value = " same => n,ExecIf($[\"${PA_ACCOUNT}\"=\"" <> ident <> "\"]?Set(" <> value <> "))\n"
        number = when ("PA_LINE_CLI=" <> sipNumber (proLineSip pro))
        trunk = when ("PA_LINE_ENDPOINT=" <> outboundProEndpoint ident)

-- The dialplan contexts and endpoints the code names, as config/asterisk defines them.
resumeContext, directCallContext, screenedForwardContext, publicForwardContext, publicAnsweredContext :: Text
resumeContext = "phone-assistant-resume"
directCallContext = "phone-assistant-direct-call"
screenedForwardContext = "phone-assistant-screened-forward"
publicForwardContext = "phone-assistant-public-forward"
publicAnsweredContext = "phone-assistant-public-answered"

inboundContext, screeningContext, messageContext, homeInboundContext :: Text
inboundContext = "phone-assistant-inbound"
screeningContext = "phone-assistant-screening"
messageContext = "phone-assistant-message"
homeInboundContext = "phone-assistant-home-inbound"

accountEntryContext, codeDialContext, codeSayContext, proContextPrefix :: Text
accountEntryContext = "baerbel-account-entry"
codeDialContext = "baerbel-code-dial"
codeSayContext = "baerbel-code-say"
proContextPrefix = "baerbel-pro-"

carrierEndpoint, telematicaEndpoint, outboundEndpoint, homeEndpoint, proPrefix, outboundProPrefix :: Text
carrierEndpoint = "phone-assistant-aa"
telematicaEndpoint = "phone-assistant-telematica"
outboundEndpoint = "phone-assistant-aa-outbound"
homeEndpoint = "phone-assistant-home"
proPrefix = "phone-assistant-aa-pro-"
outboundProPrefix = "phone-assistant-aa-outbound-pro-"

proEndpoint :: Text -> Text
proEndpoint ident = proPrefix <> ident

outboundProEndpoint :: Text -> Text
outboundProEndpoint ident = outboundProPrefix <> ident

proRoutes :: Text -> Map Text ProLine -> [(Text, Text)]
proRoutes local extra = [("@@PRO_ENTRIES@@", entry local "dedicated" <> entries), ("@@PRO_CONTEXTS@@", contexts)]
  where
    entries = Text.concat [entry ident (proContextPrefix <> ident <> ",s,1") | ident <- Map.keys extra]
    contexts = Text.concat (Map.elems (Map.mapWithKey proContext extra))
    entry ident target = " same => n,GotoIf($[\"${CHANNEL(endpoint)}\"=\"" <> proEndpoint ident <> "\"]?" <> target <> ")\n"

proContext :: Text -> ProLine -> Text
proContext ident line = "\n[baerbel-pro-" <> ident <> "]\nexten => s,1,Set(PA_ENTRY=" <> ident <> ")\n"
  <> " same => n,Set(PA_TRACE_ROUTE=pro-" <> ident <> ")\n same => n,Set(PA_LINE_CODE=" <> sipCode (proLineSip line) <> ")\n"
  <> " same => n,Goto(baerbel-account-entry,s,1)\n"

finishFiles :: Map FilePath Text -> Result (Map FilePath Text)
finishFiles files
  | all validFile (Map.toList files) = Right (Map.map (includePaths (Map.keys files)) files)
  | otherwise = Left (failure "invalid_asterisk_templates")

validFile :: (FilePath, Text) -> Bool
validFile (path, content) = managedName ("phone-assistant-" <> path) == Just path
  && path /= "." && path /= ".." && not ("@@" `Text.isInfixOf` content)

required :: (Ord k) => k -> Map k a -> Result a
required key = orFailure "asterisk_setting_required" . Map.lookup key

sectionLine :: Text -> Bool
sectionLine = Text.isPrefixOf "[" . Text.strip

sipFields :: Text -> Sip -> [(Text, Text)]
sipFields tag sip = map field fields
  where
    number = sipNumber sip
    code = sipCode sip
    fields = [("DID", number), ("DIGITS", Text.drop 1 number), ("CODE", code), ("LOCAL", Text.drop (1 + Text.length code) number)
      , ("USER", sipUser sip), ("PASSWORD", sipPassword sip)]
    field (key, value) = ("@@" <> tag <> "_" <> key <> "@@", value)

replaceAll :: [(Text, Text)] -> Text -> Text
replaceAll fields source = foldl' replace source fields
  where replace content (key, value) = Text.replace key value content

includePaths :: [FilePath] -> Text -> Text
includePaths paths source = Text.intercalate "\n" (map change rows)
  where
    rows = Text.splitOn "\n" source
    fields = map relocation paths
    relocation name = ("phone-assistant-" <> Text.pack name, "phone-assistant/" <> Text.pack name)
    change line
      | includeDirective line = replaceAll fields line
      | otherwise = line

includeDirective :: Text -> Bool
includeDirective line = any prefix ["#include", "#tryinclude"]
  where prefix value = Text.isPrefixOf value (Text.stripStart line)

data Placement = Append | Start Text | End Text

modules :: Map FilePath (Placement, [FilePath])
modules = Map.fromList
  [ ("asterisk.conf", (Append, ["options.conf"]))
  , ("pjsip.conf", (Append, ["pjsip.conf", "outbound.conf", "pro-pjsip.conf", "telematica-pjsip.conf"]))
  , ("extensions.conf", (Append, ["extensions.conf", "routing.conf", "telematica-extensions.conf"]))
  , ("manager.conf", (Append, ["manager.conf"]))
  , ("rtp.conf", (Start "general", ["rtp.conf"]))
  , ("cdr.conf", (Start "general", ["telematica-cdr.conf", "forwarding-cdr-options.conf"]))
  , ("cdr_custom.conf", (End "mappings", ["telematica-cdr-custom.conf", "forwarding-cdr.conf"])) ]

moduleNames :: [FilePath]
moduleNames = Map.keys modules

templateNames :: [FilePath]
templateNames = concatMap snd (Map.elems modules)

wireModules :: [FilePath] -> FilePath -> Text -> Text
wireModules names name source = case Map.lookup name modules of
  Just (placement, fragments) -> wire placement (filter (`elem` names) fragments)
  Nothing -> source
  where
    paths = includePaths names (Text.replace "phone-assistant/bristol-pjsip.conf" "phone-assistant/pro-pjsip.conf" source)
    ordered = case name of
      "pjsip.conf" -> preferHeaders paths
      _ -> paths
    wire placement fragments = insertIncludes placement missing ordered
      where
        existing = map includeTarget (Text.lines ordered)
        missing = ["#include " <> target | fragment <- fragments
          , let target = "phone-assistant/" <> Text.pack fragment, Just target `notElem` existing]

includeTarget :: Text -> Maybe Text
includeTarget line
  | includeDirective line = Just target
  | otherwise = Nothing
  where
    value = Text.takeWhile (/= ';') (Text.dropWhile (/= ' ') (Text.replace "\t" " " (Text.stripStart line)))
    target = Text.dropAround (`elem` (" \"<>" :: String)) value

insertIncludes :: Placement -> [Text] -> Text -> Text
insertIncludes _ [] source = source
insertIncludes Append includes source = Text.stripEnd source <> "\n\n" <> Text.unlines includes
insertIncludes (Start category) includes source = insertCategory (const 0) category includes source
insertIncludes (End category) includes source = insertCategory (length . takeWhile (not . sectionLine)) category includes source

insertCategory :: ([Text] -> Int) -> Text -> [Text] -> Text -> Text
insertCategory position category includes source = Text.unlines updated
  where
    header = "[" <> category <> "]"
    isHeader = (== header) . Text.strip . Text.takeWhile (/= ';')
    updated = case break isHeader (Text.lines source) of
      (before, []) -> before ++ ["", header] ++ includes
      (before, start : body) -> before ++ [start] ++ insert body
    insert body = a ++ includes ++ b
      where (a, b) = splitAt (position body) body

preferHeaders :: Text -> Text
preferHeaders source = case Text.splitOn "," <$> identifierOrder source of
  Just order | "ip" `elem` drop 1 (dropWhile (/= "header") (map Text.strip order)) -> source
  _ -> useIdentifierOrder "header,ip,username,anonymous" source

identifierOrder :: Text -> Maybe Text
identifierOrder source = case filter orderLine (Text.lines source) of
  line : _ -> Just (orderValue line)
  [] -> Nothing

useIdentifierOrder :: Text -> Text -> Text
useIdentifierOrder order source
  | identifierOrder source == Just order = source
  | otherwise = Text.intercalate "\n" updated
  where
    rows = Text.splitOn "\n" source
    setting = "endpoint_identifier_order=" <> order
    updated = case break orderLine rows of
      (before, _ : after) -> before ++ [setting] ++ after
      _ -> insertGlobal setting rows

insertGlobal :: Text -> [Text] -> [Text]
insertGlobal setting rows = case break global rows of
  (before, kind : after) -> before ++ [kind, setting] ++ after
  _ -> rows ++ ["", "[baerbel-identification]", "type=global", setting, ""]
  where global line = Text.filter (/= ' ') (Text.strip line) == "type=global"

orderLine :: Text -> Bool
orderLine = (== "endpoint_identifier_order") . Text.strip . Text.takeWhile (/= '=')

orderValue :: Text -> Text
orderValue = Text.strip . Text.takeWhile (/= ';') . Text.drop 1 . Text.dropWhile (/= '=')
