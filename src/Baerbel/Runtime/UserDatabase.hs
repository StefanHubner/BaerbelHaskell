module Baerbel.Runtime.UserDatabase
  (initializeAccounts, sipSchema, enableEnterprise, readAccounts, updatePin, googleClients, googleCredentials, saveGoogleCredentials
  , removeGoogleConnection, accountMemory, saveOutboundSip) where

import Baerbel.Core.Accounts (Account(..), Plan(..))
import Baerbel.Core.Error (Result, failure)
import Baerbel.Core.OAuth (Credentials(..))
import Baerbel.Core.Profile (ProfileState(..))
import Baerbel.Core.Store (StoreRules, saveContent)
import Baerbel.Runtime.AddressBook (initializeAddressBook)
import Baerbel.Runtime.Effects (continue)
import Baerbel.Runtime.Profile (ProfileStore(..))
import Baerbel.Runtime.Storage (AccountStore(..), withAccountDatabase, withUserDatabase)
import Baerbel.Runtime.Usage (initializeUsage)
import Data.Maybe (listToMaybe)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Database.SQLite.Simple
    (Connection, Only(..), Query, SQLData, changes, execute, execute_, executeMany, query, query_, withImmediateTransaction, withTransaction)

initializeAccounts :: FilePath -> IO (Result ())
initializeAccounts path = withUserDatabase "user_database_unavailable" path $ \db -> do
  execute_ db "CREATE TABLE IF NOT EXISTS enterprise_accounts (user_id TEXT PRIMARY KEY REFERENCES users(id) ON UPDATE CASCADE ON DELETE CASCADE) WITHOUT ROWID"
  execute_ db "CREATE TABLE IF NOT EXISTS sip_outbound_credentials (number TEXT PRIMARY KEY REFERENCES sip_accounts(number) ON DELETE CASCADE, password TEXT NOT NULL) WITHOUT ROWID"
  initializeAddressBook db
  initializeUsage db
  migrateSipAccounts db

-- A line exists on its own; the line a plan shares and a Pro account's own line are separate relations.
sipSchema :: [Query]
sipSchema = [lineTable "sip_accounts", sharedTable, proTable, numberView]

lineTable :: Query -> Query
lineTable name = "CREATE TABLE IF NOT EXISTS " <> name <> " (number TEXT PRIMARY KEY, username TEXT NOT NULL, password TEXT NOT NULL) WITHOUT ROWID"

sharedTable, proTable, numberView :: Query
sharedTable = "CREATE TABLE IF NOT EXISTS shared_sip_accounts (user_type TEXT PRIMARY KEY REFERENCES user_types(name), number TEXT NOT NULL UNIQUE REFERENCES sip_accounts(number) ON UPDATE CASCADE) WITHOUT ROWID"
proTable = "CREATE TABLE IF NOT EXISTS pro_sip_accounts (user_id TEXT PRIMARY KEY REFERENCES users(id) ON UPDATE CASCADE ON DELETE CASCADE, number TEXT NOT NULL UNIQUE REFERENCES sip_accounts(number) ON UPDATE CASCADE) WITHOUT ROWID"
numberView = "CREATE VIEW IF NOT EXISTS user_sip_accounts AS SELECT users.id AS user_id, shared.number AS sip_number FROM users JOIN shared_sip_accounts AS shared ON shared.user_type=users.user_type UNION ALL SELECT user_id, number FROM pro_sip_accounts"

-- Version 1 kept the Pro owner on the line itself, with no owner meaning the shared line. SQLite rebuilds a table
-- only with foreign keys off; the transaction is kept only when every reference to the lines still holds.
migrateSipAccounts :: Connection -> IO (Result ())
migrateSipAccounts db = do
  execute_ db "PRAGMA foreign_keys=OFF"
  execute_ db "BEGIN IMMEDIATE"
  owners <- query_ db "SELECT 1 FROM pragma_table_info('sip_accounts') WHERE name='pro_user_id'" :: IO [Only Int]
  mapM_ (execute_ db) (concat [sipMigration | not (null owners)])
  broken <- concat <$> mapM (query_ db) ["PRAGMA foreign_key_check(shared_sip_accounts)", "PRAGMA foreign_key_check(pro_sip_accounts)", "PRAGMA foreign_key_check(sip_outbound_credentials)"]
  settled <- finishMigration db (broken :: [[SQLData]])
  execute_ db "PRAGMA foreign_keys=ON"
  pure settled

finishMigration :: Connection -> [[SQLData]] -> IO (Result ())
finishMigration db [] = execute_ db "COMMIT" >> pure (Right ())
finishMigration db _ = execute_ db "ROLLBACK" >> pure (Left (failure "sip_migration_failed"))

sipMigration :: [Query]
sipMigration =
  [ "DROP VIEW IF EXISTS user_sip_accounts", "DROP INDEX IF EXISTS one_shared_sip", lineTable "sip_lines"
  , "INSERT INTO sip_lines SELECT number, username, password FROM sip_accounts", sharedTable, proTable
  , "INSERT INTO shared_sip_accounts SELECT 'Standard', number FROM sip_accounts WHERE pro_user_id IS NULL"
  , "INSERT INTO pro_sip_accounts SELECT pro_user_id, number FROM sip_accounts WHERE pro_user_id IS NOT NULL"
  , "DROP TABLE sip_accounts", "ALTER TABLE sip_lines RENAME TO sip_accounts", numberView, "PRAGMA user_version = 2" ]

saveOutboundSip :: AccountStore -> Text -> IO (Result ())
saveOutboundSip store password
  | Text.null password || Text.strip password /= password || Text.any (`elem` (";\r\n" :: String)) password || "@@" `Text.isInfixOf` password =
      pure (Left (failure "invalid_outbound_sip_password"))
  | otherwise = withAccountDatabase "outbound_sip_storage_unavailable" store save
  where
    save db = do
      execute db sql (password, accountStoreId store)
      changed <- changes db
      pure (if changed == 1 then Right () else Left (failure "dedicated_sip_account_required"))
    sql = "INSERT INTO sip_outbound_credentials (number,password) SELECT number,? FROM pro_sip_accounts WHERE user_id=? ON CONFLICT(number) DO UPDATE SET password=excluded.password"

enableEnterprise :: FilePath -> Text -> IO (Result ())
enableEnterprise path ident = withUserDatabase "enterprise_account_unavailable" path $ \db -> do
  execute db "INSERT INTO enterprise_accounts (user_id) VALUES (?) ON CONFLICT DO NOTHING" (Only ident)
  pure (Right ())

readAccounts :: FilePath -> IO (Result (Map Text Account))
readAccounts path = withUserDatabase "user_database_unavailable" path readRows
  where
    readRows connection = withTransaction connection $ do
      portal <- query_ connection "SELECT 1 FROM sqlite_master WHERE type='table' AND name='web_registrations'"
      enterprise <- query_ connection "SELECT 1 FROM sqlite_master WHERE type='table' AND name='enterprise_accounts'"
      let enterpriseColumn = if null (enterprise :: [Only Int]) then "0" else "EXISTS (SELECT 1 FROM enterprise_accounts e WHERE e.user_id=u.id)"
          usersQuery = "SELECT id, user_type, name, phone, pin_hash, " <> enterpriseColumn <> " FROM users u"
          pendingFilter = " WHERE NOT EXISTS (SELECT 1 FROM web_registrations r WHERE r.phone=u.phone AND r.verified_at IS NOT NULL AND r.status='pending_provisioning')"
          rosterQuery = if null (portal :: [Only Int]) then usersQuery else usersQuery <> pendingFilter
      users <- query_ connection rosterQuery
      settings <- query_ connection "SELECT user_id, name, value FROM user_settings"
      let values = Map.fromListWith Map.union [(ident, Map.singleton key value) | (ident, key, value) <- settings]
      pure (Map.fromList <$> traverse (account values) users)

account :: Map Text (Map Text Text) -> (Text, Text, Text, Text, Text, Bool) -> Result (Text, Account)
account settings (ident, kind, name, phone, pin, enterprise) = build <$> plan
  where
    values = Map.insert "PHONE_ASSISTANT_PRIVATE_PIN_HASH" pin (Map.findWithDefault Map.empty ident settings)
    build typeOfUser = (ident, Account typeOfUser name phone values (enterprise && typeOfUser == Pro))
    plan = case kind of
      "Standard" -> Right Standard
      "Pro" -> Right Pro
      _ -> Left (failure "invalid_user_type")

updatePin :: AccountStore -> Text -> IO (Result ())
updatePin store hash = withAccountDatabase "pin_storage_unavailable" store save
  where
    save connection = do
      execute connection "UPDATE users SET pin_hash=? WHERE id=?" (hash, accountStoreId store)
      changed <- changes connection
      pure (oneUser changed)
    oneUser 1 = Right ()
    oneUser _ = Left (failure "unknown_account")

googleClients :: FilePath -> IO (Result [(Text, Text)])
googleClients path = withUserDatabase "google_credentials_unavailable" path readRows
  where readRows connection = Right <$> query_ connection "SELECT client_id, client_secret FROM oauth_clients LIMIT 2"

googleCredentials :: AccountStore -> Text -> IO (Result (Maybe Credentials))
googleCredentials store service = withAccountDatabase "google_credentials_unavailable" store readRows
  where
    readRows connection = withTransaction connection $ do
      rows <- query connection sql (user, service)
      Right <$> traverse (credential connection) (listToMaybe rows)
    sql = "SELECT grant_id, client_id, client_secret, refresh_token FROM enterprise_accounts JOIN google_connections USING (user_id) JOIN google_grants USING (user_id, grant_id) JOIN oauth_clients USING (client_id) WHERE user_id=? AND service=?"
    credential :: Connection -> (Int, Text, Text, Text) -> IO Credentials
    credential connection (grant, client, secret, token) = do
      scopes <- query connection "SELECT scope FROM google_grant_scopes WHERE user_id=? AND grant_id=?" (user, grant)
      let allowed = Set.fromList (map fromOnly scopes)
      pure (Credentials client secret token allowed Nothing "authorized_user")
    user = accountStoreId store

saveGoogleCredentials :: AccountStore -> Text -> Credentials -> IO (Result ())
saveGoogleCredentials store service credentials = withAccountDatabase "google_credentials_unavailable" store save
  where
    save connection = withImmediateTransaction connection $ do
      execute connection "INSERT INTO oauth_clients VALUES (?, ?) ON CONFLICT(client_id) DO UPDATE SET client_secret=excluded.client_secret"
        (clientId credentials, clientSecret credentials)
      execute connection "INSERT OR IGNORE INTO google_grants VALUES (?, (SELECT COALESCE(MAX(grant_id), 0) + 1 FROM google_grants WHERE user_id=?), ?, ?)"
        (user, user, clientId credentials, refreshToken credentials)
      grants <- query connection "SELECT grant_id FROM google_grants WHERE user_id=? AND client_id=? AND refresh_token=?" identity
      saveConnection connection grants
    saveConnection :: Connection -> [Only Int] -> IO (Result ())
    saveConnection connection [Only grant] = do
      execute connection "DELETE FROM google_grant_scopes WHERE user_id=? AND grant_id=?" (user, grant)
      let scopes = [(user, grant, scope) | scope <- Set.toList (grantedScopes credentials)]
      executeMany connection "INSERT INTO google_grant_scopes VALUES (?, ?, ?)" scopes
      execute connection "INSERT INTO google_connections VALUES (?, ?, ?) ON CONFLICT(user_id, service) DO UPDATE SET grant_id=excluded.grant_id"
        (user, service, grant)
      pruneGoogleGrants connection user
      pure (Right ())
    saveConnection _ _ = pure (Left (failure "google_grant_unavailable"))
    identity = (user, clientId credentials, refreshToken credentials)
    user = accountStoreId store

removeGoogleConnection :: AccountStore -> Text -> IO (Result ())
removeGoogleConnection store service = withAccountDatabase "google_credentials_unavailable" store save
  where
    user = accountStoreId store
    save connection = withImmediateTransaction connection $ do
      execute connection "DELETE FROM google_connections WHERE user_id=? AND service=?" (user, service)
      pruneGoogleGrants connection user
      pure (Right ())

pruneGoogleGrants :: Connection -> Text -> IO ()
pruneGoogleGrants connection user = execute connection sql (Only user)
  where sql = "DELETE FROM google_grants WHERE user_id=? AND NOT EXISTS (SELECT 1 FROM google_connections WHERE user_id=google_grants.user_id AND grant_id=google_grants.grant_id)"

accountMemory :: StoreRules -> AccountStore -> ProfileStore
accountMemory rules store = ProfileStore readMemory updateMemory
  where
    withMemory = withAccountDatabase "profile_storage_unavailable" store
    readMemory = withMemory (\connection -> withTransaction connection (readProfile connection ident))
    updateMemory operation = withMemory (write operation)
    write operation connection = withImmediateTransaction connection $ do
      previous <- readProfile connection ident
      continue (save connection operation) previous
    save connection operation previous = continue persist prepared
      where
        prepared = do
          (next, result) <- operation previous
          changed <- saveContent rules previous next
          pure (next, result, changed)
        persist (_, result, Nothing) = pure (Right result)
        persist (next, result, Just _) = saveProfile connection ident next result
    ident = accountStoreId store

readProfile :: Connection -> Text -> IO (Result ProfileState)
readProfile connection ident = do
  metadata <- query connection "SELECT memory_updated_at FROM users WHERE id=?" (Only ident)
  entries <- query connection "SELECT key, value FROM user_memory WHERE user_id=?" (Only ident)
  pure (build metadata entries)
  where
    build [Only updated] entries = Right (ProfileState 1 (Map.fromList entries) updated)
    build _ _ = Left (failure "unknown_account")

saveProfile :: Connection -> Text -> ProfileState -> a -> IO (Result a)
saveProfile connection ident state result = do
  execute connection "UPDATE users SET memory_updated_at=? WHERE id=?" (profileUpdatedAt state, ident)
  execute connection "DELETE FROM user_memory WHERE user_id=?" (Only ident)
  executeMany connection "INSERT INTO user_memory VALUES (?, ?, ?)" entries
  pure (Right result)
  where entries = [(ident, key, value) | (key, value) <- Map.toList (profileValues state)]
