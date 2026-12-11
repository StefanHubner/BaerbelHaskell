{-# LANGUAGE ScopedTypeVariables #-}
module Baerbel.Runtime.Store.Database (Database, AccountStore(..), withDatabase, transact) where

import Baerbel.Core.Error (Result, failure)
import Control.Exception (Handler(..), IOException, bracket, catches)
import qualified Data.ByteString as Bytes
import Data.Pool (Pool, defaultPoolConfig, destroyAllResources, newPool, withResource)
import Data.Text (Text)
import qualified Data.Text.Encoding as Text
import Database.Beam.Backend.SQL.Row (BeamRowReadError)
import Database.Beam.Postgres (Pg, liftIOWithHandle, runBeamPostgres)
import Database.PostgreSQL.Simple (Connection, FormatError, QueryError, ResultError, SqlError, close, connectPostgreSQL, execute_)
import Database.PostgreSQL.Simple.Transaction (withTransactionSerializable)
import Database.PostgreSQL.Simple.Types (Query(..))

newtype Database = Database (Pool Connection)

-- One account's rows in the shared database.
data AccountStore = AccountStore {accountDatabase :: Database, accountStoreId :: Text}

-- A pool for the connection string; every connection works in UTC, without the schema's notices about what already
-- exists. The schema is applied before the action runs.
withDatabase :: Text -> FilePath -> (Database -> IO (Result a)) -> IO (Result a)
withDatabase info schema action = bracket (newPool config) destroyAllResources start
  where
    config = defaultPoolConfig connect close idleSeconds poolSize
    connect = do
      connection <- connectPostgreSQL (Text.encodeUtf8 info)
      _ <- execute_ connection "SET TIME ZONE 'UTC'; SET client_min_messages = warning"
      pure connection
    start pool = do
      applied <- transact "database_unavailable" (Database pool) (liftIOWithHandle apply)
      either (pure . Left) (const (action (Database pool))) applied
    apply connection = Bytes.readFile schema >>= execute_ connection . Query
    idleSeconds = 60
    poolSize = 8

-- One serializable transaction, retried when it conflicts with another. Database, decoding and connection errors end
-- here as the given failure; cancellation passes through.
transact :: forall a. Text -> Database -> Pg a -> IO (Result a)
transact code (Database pool) action = fmap Right run `catches` handlers
  where
    run = withResource pool (\connection -> withTransactionSerializable connection (runBeamPostgres connection action))
    handlers =
      [ Handler (rejected :: SqlError -> IO (Result a)), Handler (rejected :: ResultError -> IO (Result a))
      , Handler (rejected :: QueryError -> IO (Result a)), Handler (rejected :: FormatError -> IO (Result a))
      , Handler (rejected :: BeamRowReadError -> IO (Result a)), Handler (rejected :: IOException -> IO (Result a)) ]
    rejected :: e -> IO (Result a)
    rejected = const (pure (Left (failure code)))
