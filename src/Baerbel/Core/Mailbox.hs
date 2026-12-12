module Baerbel.Core.Mailbox (nameUsername, validateEmailUsername) where

import Baerbel.Core.Error (Result, failure)
import Data.Char (isAlphaNum, isAscii, isMark)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Normalize (NormalizationMode(NFD), normalize)

-- Reserved usernames match regardless of case, dots, hyphens and underscores.
validateEmailUsername :: [Text] -> Text -> Result Text
validateEmailUsername reserved input
  | not (T.length username <= 64 && T.all allowed username && edge first && edge lastChar
      && not (".." `T.isInfixOf` username)) = Left (failure "invalid_email_username")
  | squash username `elem` map squash reserved = Left (failure "reserved_email_username")
  | otherwise = Right (T.toLower username)
  where
    username = T.strip input
    squash = T.filter alphanumeric . T.toLower
    first = fst <$> T.uncons username
    lastChar = snd <$> T.unsnoc username
    edge = maybe False alphanumeric
    allowed char = alphanumeric char || char `elem` (".-_" :: String)
    alphanumeric char = isAscii char && isAlphaNum char

-- A Bärbel address from the name: its ASCII letters and digits, words joined by dots, then the given digits.
nameUsername :: Text -> Text -> Maybe Text
nameUsername name digits
  | null parts = Nothing
  | otherwise = either (const Nothing) Just (validateEmailUsername [] (T.take 40 (T.intercalate "." parts) <> digits))
  where
    plain = T.filter (not . isMark) (normalize NFD (T.replace "ß" "ss" (T.toLower name)))
    parts = filter (not . T.null) (T.split (\char -> not (isAscii char && isAlphaNum char)) plain)
