module Baerbel.Core.Error where

import Data.Text ( Text )

data Failure = Failure
  { failureCode :: Text
  , failureUncertain :: Bool
  } deriving (Eq, Show)

type Result a = Either Failure a

failure :: Text -> Failure
failure code = Failure code False

-- A value that must be there, or the failure that says it is missing.
orFailure :: Text -> Maybe a -> Result a
orFailure code = maybe (Left (failure code)) Right
