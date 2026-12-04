module Baerbel.Core.AddressBook where

import Baerbel.Core.Contacts (Candidate(..), Phone(..), Search(..), SearchResult(..))
import Baerbel.Core.Error (Result, failure)
import Baerbel.Core.JSON (jsonOptions)
import Baerbel.Core.ProviderConfig (ContactsRules(..))
import Baerbel.Core.Routing (NumberValidator)
import Data.Aeson (FromJSON(..), ToJSON(..), genericToJSON, withObject, (.:), (.:?), (.!=))
import Data.Char (isAlpha, isControl)
import Data.List (find, nub, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import GHC.Generics (Generic)

data Contact = Contact {contactName :: Text, contactNumber :: Text, contactLabel :: Text}
  deriving (Eq, Show, Generic)

instance ToJSON Contact where toJSON = genericToJSON (jsonOptions 7)
instance FromJSON Contact where
  parseJSON = withObject "contact" $ \o -> Contact <$> o .: "name" <*> o .: "number" <*> o .:? "label" .!= ""

data ImportSummary = ImportSummary {importAdded :: Int, importDuplicates :: Int, importSkipped :: Int}
  deriving (Eq, Show, Generic)
instance ToJSON ImportSummary where toJSON = genericToJSON (jsonOptions 6)

nameKey :: Text -> Text
nameKey = T.toCaseFold . T.unwords . T.words

contactMatches :: Text -> Text -> Bool
contactMatches query name = not (T.null key) && whole key `T.isInfixOf` whole (nameKey name)
  where
    key = nameKey query
    whole value = " " <> value <> " "

-- A national number ("0…") takes the calling code of the account's own country, from the signup countries.
validateContact :: [Text] -> NumberValidator -> Text -> Contact -> Result Contact
validateContact prefixes validate account contact
  | T.length name > 120 || not (T.any isAlpha name) || T.any isControl name = Left (failure "invalid_contact_name")
  | T.length label > 40 || T.any isControl label = Left (failure "invalid_contact_label")
  | otherwise = do
      phone <- either (const (Left (failure "invalid_contact_number"))) Right (validate international)
      pure (Contact name phone label)
  where
    name = T.unwords (T.words (contactName contact))
    label = T.unwords (T.words (contactLabel contact))
    original = T.strip (contactNumber contact)
    raw | "tel:" `T.isPrefixOf` T.toCaseFold original = T.drop 4 original
        | otherwise = original
    local = find (`T.isPrefixOf` account) prefixes
    international
      | Just national <- T.stripPrefix "0" raw, not ("00" `T.isPrefixOf` raw), Just prefix <- local = prefix <> national
      | otherwise = raw

localSearch :: ContactsRules -> Search -> [Contact] -> SearchResult
localSearch rules query entries = localResult rules "ok" query (sortOn ((/= key) . fst) (grouped entries))
  where key = nameKey (searchText query)

-- Spoken names arrive through speech recognition ("Marian Fennick" for
-- "Marion Fenwick"). When nothing matches exactly, similar names come back as
-- "close_match" candidates, best first, for the caller to confirm.
closeSearch :: ContactsRules -> Search -> [Contact] -> Maybe SearchResult
closeSearch rules query entries = case ranked of
  [] -> Nothing
  close -> Just (localResult rules "close_match" query (map snd close))
  where
    scored = [(wordScores (searchText query) name, entry) | entry@(name, _) <- grouped entries]
    accepted (scores, _) = not (null scores) && average scores >= contactsCloseMatchScore rules
      && minimum scores >= contactsCloseWordScore rules
    ranked = [(average scores, entry) | (scores, entry) <- sortOn (negate . average . fst) (filter accepted scored)]

grouped :: [Contact] -> [(Text, [Contact])]
grouped entries = Map.toList (Map.fromListWith (flip (<>)) [(nameKey (contactName entry), [entry]) | entry <- entries])

localResult :: ContactsRules -> Text -> Search -> [(Text, [Contact])] -> SearchResult
localResult rules status query matched = SearchResult status "address_book" candidates (length candidates)
  (length matched > count) (length matched > 1) "account" True
  where
    count = searchLimit query
    candidates = map (localCandidate rules . snd) (take count matched)

-- Each spoken word scored against its best-matching word of the stored name,
-- ignoring case and accents; 1 is identical. A close match needs a good average
-- and no badly-matching word, so a shared surname alone never qualifies.
nameSimilarity :: Text -> Text -> Double
nameSimilarity spoken stored = case wordScores spoken stored of
  [] -> 0
  scores -> average scores

wordScores :: Text -> Text -> [Double]
wordScores spoken stored = case words' stored of
  [] -> []
  saved -> [maximum (map (wordSimilarity word) saved) | word <- words' spoken]
  where words' = T.words . foldAccents . nameKey

average :: [Double] -> Double
average scores = sum scores / fromIntegral (max 1 (length scores))

wordSimilarity :: Text -> Text -> Double
wordSimilarity a b = 1 - fromIntegral (editDistance (T.unpack a) (T.unpack b)) / fromIntegral (max 1 (max (T.length a) (T.length b)))

editDistance :: String -> String -> Int
editDistance source target = last (foldl step [0 .. length target] source)
  where
    step previous@(first : _) char = scanl advance (first + 1) (zip3 target previous (drop 1 previous))
      where advance left (expected, diagonal, above) = minimum [left + 1, above + 1, diagonal + fromEnum (expected /= char)]
    step [] _ = []

foldAccents :: Text -> Text
foldAccents = T.concatMap plain
  where
    plain char = maybe (T.singleton char) T.pack (lookup char accents)
    accents = [('ä', "a"), ('ö', "o"), ('ü', "u"), ('ß', "ss"), ('á', "a"), ('à', "a"), ('â', "a"), ('é', "e"), ('è', "e"),
      ('ê', "e"), ('ë', "e"), ('í', "i"), ('ï', "i"), ('ó', "o"), ('ô', "o"), ('ú', "u"), ('ç', "c"), ('ñ', "n")]

localCandidate :: ContactsRules -> [Contact] -> Candidate
localCandidate rules entries = Candidate name [] False phones (length entries > 1) (length entries > limit)
  where
    name = maybe "" contactName (listToMaybe entries)
    limit = contactsPhoneCount rules
    phones = map phone (take limit entries)
    phone entry = Phone (contactLabel entry) (contactNumber entry) (Just (contactNumber entry)) False

contactDestination :: Text -> Maybe Text -> SearchResult -> Result Text
contactDestination name requested matches
  | searchHasMore matches = ambiguous
  | otherwise = case filter named (searchCandidates matches) of
      [entry] -> select entry
      [] -> Left (failure "contact_not_found")
      _ -> ambiguous
  where
    named entry = any (contactMatches name) (candidateName entry : candidateOtherNames entry)
    ambiguous = Left (failure "contact_ambiguous")
    select entry
      | candidatePhoneNumbersTruncated entry = ambiguous
      | otherwise = choose (nub (mapMaybe phonePhoneNumberE164 (candidatePhoneNumbers entry)))
    choose numbers
      | Just phone <- requested, phone `elem` numbers = Right phone
      | Just _ <- requested = Left (failure "contact_number_mismatch")
      | [number] <- numbers = Right number
      | null numbers = Left (failure "contact_number_unavailable")
      | otherwise = ambiguous

vCards :: Text -> Result [Maybe Contact]
vCards source = case cards of
  [] -> Left (failure "invalid_vcard")
  _ -> Right (concatMap phones cards)
  where
    rows = unfoldLines (T.lines (T.dropWhile (== '\xfeff') source))
    cards = collectCards rows
    phones fields = case (findName fields, [entry | entry@("TEL", _, _) <- fields]) of
      (Just name, numbers@(_ : _)) -> [Just (Contact name value (label params)) | (_, params, value) <- numbers]
      _ -> [Nothing]
    findName fields = case [unescape value | ("FN", _, value) <- fields] of
      name : _ -> Just name
      [] -> listToMaybe [T.unwords (reverse parts) | ("N", _, value) <- fields,
        let parts = filter (not . T.null) (take 2 (map unescape (T.splitOn ";" value)))]
    label params = fromMaybe "" (listToMaybe [T.takeWhile (/= ',') (T.dropAround (== '"') value) |
      param <- params, let (key, rest) = T.breakOn "=" param, T.toUpper key == "TYPE", let value = T.drop 1 rest])

unfoldLines :: [Text] -> [Text]
unfoldLines = collect [] . map (T.dropWhileEnd (== '\r'))
  where
    collect [] [] = []
    collect pieces [] = [line pieces]
    collect [] (row : rest) = collect [row] rest
    collect pieces (row : rest)
      | Just (char, content) <- T.uncons row, char == ' ' || char == '\t' = collect (content : pieces) rest
      | otherwise = line pieces : collect [row] rest
    line pieces = T.concat (reverse pieces)

type VField = (Text, [Text], Text)

collectCards :: [Text] -> [[VField]]
collectCards [] = []
collectCards (line : rest)
  | T.toUpper line == "BEGIN:VCARD" = case break boundary rest of
      (rows, marker : next) | T.toUpper marker == "END:VCARD" -> mapMaybe property rows : collectCards next
      (_, following) -> [] : collectCards following
  | otherwise = collectCards rest
  where
    boundary row = T.toUpper row `elem` ["BEGIN:VCARD", "END:VCARD"]
    property row = case T.splitOn ";" header of
      key : params | not (T.null value) -> Just (T.toUpper (snd (T.breakOnEnd "." key)), params, T.drop 1 value)
      _ -> Nothing
      where (header, value) = T.breakOn ":" row

unescape :: Text -> Text
unescape = T.pack . decode . T.unpack
  where
    decode ('\\' : char : rest)
      | char `elem` ("nN" :: String) = ' ' : decode rest
      | char `elem` ("\\,;" :: String) = char : decode rest
    decode (char : rest) = char : decode rest
    decode [] = []
