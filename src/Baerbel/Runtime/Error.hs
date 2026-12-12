module Baerbel.Runtime.Error (Failure (..), Result, failure, orFailure, ioResult) where

import Data.Bifunctor (first)
import Baerbel.Core.Error ( Result, Failure(..), failure, orFailure )
import Control.Exception ( IOException, try )
import Data.Text ( Text )

ioResult :: Text -> IO a -> IO (Result a)
ioResult code action = convert <$> try action
  where
  convert :: Either IOException a -> Result a
  convert = first (const (failure code))
