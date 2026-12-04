{-# LANGUAGE OverloadedStrings #-}
-- Who Bärbel may put the owner through to (PHONE_ASSISTANT_PUT_THROUGH):
-- "any" number, or only numbers she "found" in this call through Maps, such
-- as a restaurant's. The home handset is always allowed.
module Baerbel.Core.PutThrough (foundNumbers, putThroughAllowed) where

import Baerbel.Core.JSON (textField)
import Data.Aeson (Value(..))
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Char (isDigit)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

-- The phone numbers in a Maps tool result, as digits.
foundNumbers :: Text -> Value -> [Text]
foundNumbers tool output
  | "maps_" `T.isPrefixOf` tool = collect output
  | otherwise = []
  where
    collect (Object fields) = [digits number | ("phone_number_e164", String number) <- KeyMap.toList fields]
      ++ concatMap collect (KeyMap.elems fields)
    collect (Array values) = concatMap collect values
    collect _ = []

putThroughAllowed :: Text -> Set Text -> Value -> Bool
putThroughAllowed "any" _ _ = True
putThroughAllowed _ found arguments = case textField "number" arguments of
  Just "home" -> True
  Just number -> digits number `Set.member` found
  Nothing -> True  -- the dial tool itself rejects a missing number

digits :: Text -> Text
digits = T.filter isDigit
