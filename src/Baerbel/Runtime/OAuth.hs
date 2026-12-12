{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.OAuth
  ( module Core, loadCredentials, tokenSource, tokenSourceWithClock ) where

import Baerbel.Core.Error ( Result )
import Baerbel.Core.JSON ( decodeBytes )
import Baerbel.Runtime.Effects (attempt, monotonicSeconds)
import Baerbel.Runtime.Port.HTTP ( Send )
import Control.Concurrent.MVar ( modifyMVar, newMVar )
import Control.Monad ( (>=>) )
import Data.Set ( Set )
import Data.Text ( Text )
import System.IO
    ( IOMode(ReadMode), withBinaryFile, hFileSize, Handle )
import Baerbel.Core.OAuth as Core
    ( Cached,
      Scopes(..),
      OAuthRules(..),
      Credentials(..),
      credentialFields,
      credentialSize,
      checkCredentials,
      validateCredentials,
      cachedToken,
      refresh,
      storeToken,
      refreshRequest,
      validateTokenValue,
      checkScopes,
      checkAccess,
      tokenLifetime,
      fromMaybePlus,
      boundedInteger )
import qualified Data.ByteString as BS ( ByteString, hGet, length )

loadCredentials :: OAuthRules -> Set Text -> Set Text -> FilePath -> IO (Result Credentials)
loadCredentials rules required allowed path = (>>= decode) <$> readCredentials
  where
    decode = decodeBytes "invalid_credentials" >=> checkCredentials rules required allowed
    readCredentials = attempt "credentials_unavailable" (withBinaryFile path ReadMode readBounded)
    readBounded :: Handle -> IO (Result BS.ByteString)
    readBounded handle = hFileSize handle >>= either (pure . Left) readBytes . credentialSize rules
      where
        limit = oauthCredentialBytes rules + 1
        readBytes _ = checked <$> BS.hGet handle limit
        checked bytes = bytes <$ credentialSize rules (fromIntegral (BS.length bytes))

tokenSource :: Send -> OAuthRules -> Set Text -> Set Text -> Credentials -> IO (IO (Result Text))
tokenSource sender rules required allowed credentials = tokenSourceWithClock sender rules required allowed credentials monotonicSeconds

tokenSourceWithClock :: Send -> OAuthRules -> Set Text -> Set Text -> Credentials -> IO Double -> IO (IO (Result Text))
tokenSourceWithClock sender rules required allowed credentials clock = (`modifyMVar` refreshCached) <$> newMVar Nothing
  where
    refreshCached :: Cached -> IO (Cached, Result Text)
    refreshCached cached = clock >>= choose
      where
        choose now = maybe refreshed reuse (cachedToken now cached)
        reuse value = pure (cached, Right value)
        refreshed = refresh rules required allowed cached <$> sender request <*> clock
    request = refreshRequest rules credentials
