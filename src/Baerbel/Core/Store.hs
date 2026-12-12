module Baerbel.Core.Store where

import Baerbel.Core.Error ( Result, failure )
import Baerbel.Core.JSON ( encodeBytes, jsonOptions )
import Baerbel.Core.Profile ( ProfileState )
import Data.Aeson ( FromJSON(..), genericParseJSON )
import GHC.Generics ( Generic )
import qualified Data.ByteString as Bytes ( length )

newtype StoreRules = StoreRules {storeMaximumBytes :: Int} deriving (Generic)
instance FromJSON StoreRules where parseJSON = genericParseJSON (jsonOptions 5)

checkProfileSize :: StoreRules -> ProfileState -> Result ProfileState
checkProfileSize rules next
  | Bytes.length bytes > storeMaximumBytes rules = Left (failure "profile_storage_limit_reached")
  | otherwise = Right next
  where bytes = encodeBytes next <> "\n"
