module Baerbel.Core.Store where

import Baerbel.Core.Error ( Result, failure )
import Baerbel.Core.JSON ( encodeBytes, jsonOptions )
import Baerbel.Core.Profile ( ProfileState )
import Data.Aeson ( FromJSON(..), genericParseJSON )
import GHC.Generics ( Generic )
import qualified Data.ByteString as Bytes ( ByteString, length )

newtype StoreRules = StoreRules {storeMaximumBytes :: Int} deriving (Generic)
instance FromJSON StoreRules where parseJSON = genericParseJSON (jsonOptions 5)

saveContent :: StoreRules -> ProfileState -> ProfileState -> Result (Maybe Bytes.ByteString)
saveContent rules previous next
  | previous == next = Right Nothing
  | Bytes.length bytes > storeMaximumBytes rules = Left (failure "profile_storage_limit_reached")
  | otherwise = Right (Just bytes)
  where bytes = encodeBytes next <> "\n"
