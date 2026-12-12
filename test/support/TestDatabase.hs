module TestDatabase (withCluster, withTestDatabase, withTestAccount) where

import Baerbel.Runtime.Store.Database (AccountStore(..), Database, withDatabase)
import Control.Exception (bracket, bracket_)
import Control.Monad (void)
import Data.ByteString.Char8 (pack)
import Data.Char (isAlphaNum)
import qualified Data.Text as Text
import Data.UUID (toString)
import Data.UUID.V4 (nextRandom)
import Database.PostgreSQL.Simple (Connection, close, connectPostgreSQL, execute_)
import Database.PostgreSQL.Simple.Types (Query(..))
import System.Environment (setEnv)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcess, readProcessWithExitCode)

-- A throwaway cluster from the installed server binaries, reached through the libpq environment while the action runs.
withCluster :: IO a -> IO a
withCluster action = withSystemTempDirectory "baerbel-pg" $ \directory ->
  readProcess "pg_config" ["--bindir"] "" >>= \output ->
    let binaries = takeWhile (/= '\n') output
        tool name arguments = readProcessWithExitCode (binaries </> name) arguments "" >>= checked name
        cluster = directory </> "data"
        control command = tool "pg_ctl" ["-D", cluster, "-w", "-m", "immediate", "-l", directory </> "log", "-o", options, command]
        options = "-k " <> directory <> " -c listen_addresses='' -F"
    in sequence_
      [ tool "initdb" ["-D", cluster, "-A", "trust", "-U", "postgres", "-E", "UTF8", "--locale=C", "--no-sync"]
      , setEnv "PGHOST" directory
      , setEnv "PGUSER" "postgres"
      ] *> bracket_ (control "start") (control "stop") action
  where
    checked _ (ExitSuccess, _, _) = pure ()
    checked name (_, _, err) = fail (name <> " failed: " <> err)

-- A fresh database with the current schema, and a plain connection to it for fixtures; dropped afterwards.
withTestDatabase :: (Database -> Connection -> IO a) -> IO a
withTestDatabase action =
  nextRandom >>= \uuid ->
    let name = "t" <> filter isAlphaNum (toString uuid)
        info = "dbname=" <> name
    in bracket_ (admin ("CREATE DATABASE " <> name)) (admin ("DROP DATABASE " <> name <> " WITH (FORCE)")) $
      bracket (connectPostgreSQL (pack info)) close $ \connection ->
        withDatabase (Text.pack info) "config/schema.sql" (\database -> Right <$> action database connection) >>= either (fail . show) pure

-- A fresh database with one Standard account, "test".
withTestAccount :: (AccountStore -> Connection -> IO a) -> IO a
withTestAccount action = withTestDatabase $ \database connection ->
  void (execute_ connection "INSERT INTO users (id,user_type,name,phone,pin_hash) VALUES ('test','Standard','Test','+447700900123','')")
    *> action (AccountStore database "test") connection

admin :: String -> IO ()
admin statement = bracket (connectPostgreSQL "dbname=postgres") close (\connection -> void (execute_ connection (Query (pack statement))))
