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
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (except, runExceptT)
import qualified Data.ByteString as BS ( ByteString, hGet, length )

loadCredentials :: OAuthRules -> Set Text -> Set Text -> FilePath -> IO (Result Credentials)
loadCredentials rules required allowed path = (>>= decode) <$> readCredentials
  where
    decode = decodeBytes "invalid_credentials" >=> validateCredentials rules required allowed
    readCredentials = attempt "credentials_unavailable" (withBinaryFile path ReadMode readBounded)
    readBounded :: Handle -> IO (Result BS.ByteString)
    readBounded handle = runExceptT $ do
      size <- lift (hFileSize handle)
      except (credentialSize rules size)
      let limit = oauthCredentialBytes rules + 1
      bytes <- lift (BS.hGet handle limit)
      let count = fromIntegral (BS.length bytes)
      except (bytes <$ credentialSize rules count)

tokenSource :: Send -> OAuthRules -> Set Text -> Set Text -> Credentials -> IO (IO (Result Text))
tokenSource sender rules required allowed credentials = tokenSourceWithClock sender rules required allowed credentials monotonicSeconds

tokenSourceWithClock :: Send -> OAuthRules -> Set Text -> Set Text -> Credentials -> IO Double -> IO (IO (Result Text))
tokenSourceWithClock sender rules required allowed credentials clock = do
  cache <- newMVar Nothing
  pure (modifyMVar cache refreshCached)
  where
    refreshCached :: Cached -> IO (Cached, Result Text)
    refreshCached cached = do
      now <- clock
      let refreshed = refresh rules required allowed cached <$> sender request <*> clock
      maybe refreshed (\value -> pure (cached, Right value)) (cachedToken now cached)
    request = refreshRequest rules credentials
