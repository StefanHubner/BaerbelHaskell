{-# LANGUAGE FlexibleContexts #-}
module Baerbel.Runtime.Store.Accounts
  ( enableEnterprise, readAccounts, updatePin, googleClients, googleCredentials, saveGoogleCredentials
  , removeGoogleConnection, accountMemory, saveOutboundSip, outboundOwnerName, sipLines ) where

import Baerbel.Core.Accounts (Account(..), Plan(..))
import Baerbel.Core.Error (Result, failure)
import Baerbel.Core.OAuth (Credentials(..))
import Baerbel.Core.Profile (ProfileState(..))
import Baerbel.Core.Store (StoreRules, saveContent)
import Baerbel.Runtime.Profile (ProfileStore(..))
import Baerbel.Runtime.Store.Database (AccountStore(..), Database, transact)
import Baerbel.Runtime.Store.Tables
import Control.Monad (join)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Database.Beam
    ( Identity, (&&.), (<-.), (==.), aggregate_, all_, allFromView_, delete, exists_, filter_, guard_, insert, insertFrom
    , insertValues, isNothing_, join_, just_, leftJoin_, limit_, max_, not_, runDelete, runInsert, runSelectReturningList
    , runSelectReturningOne, runUpdate, select, update, val_ )
import Database.Beam.Backend.SQL.BeamExtensions (anyConflict, conflictingFields, onConflictDoNothing, onConflictUpdateSet)
import Database.Beam.Postgres (Pg)
import Database.Beam.Postgres.Full (insertReturning, onConflict, runPgInsertReturningList, runPgUpdateReturningList, updateReturning)
import qualified Database.Beam.Postgres.Full as Full

saveOutboundSip :: AccountStore -> Text -> IO (Result ())
saveOutboundSip store password
  | Text.null password || Text.strip password /= password || Text.any (`elem` (";\r\n" :: String)) password || "@@" `Text.isInfixOf` password =
      pure (Left (failure "invalid_outbound_sip_password"))
  | otherwise = join <$> transact "outbound_sip_storage_unavailable" (accountDatabase store) save
  where
    save = do
      saved <- runPgInsertReturningList (insertReturning (dbSipOutboundCredentials schema) ownLine replace (Just outboundNumber))
      pure (if length saved == 1 then Right () else Left (failure "dedicated_sip_account_required"))
    ownLine = insertFrom $ do
      owned <- filter_ (\row -> ownedUserId row ==. val_ (accountStoreId store)) (all_ (dbProSipAccounts schema))
      pure (Outbound (ownedNumber owned) (val_ password))
    replace = onConflict (conflictingFields outboundNumber) (onConflictUpdateSet (\row new -> outboundPassword row <-. outboundPassword new))

enableEnterprise :: Database -> Text -> IO (Result ())
enableEnterprise database ident = transact "enterprise_account_unavailable" database $
  runInsert (Full.insert (dbEnterpriseAccounts schema) (insertValues [Enterprise ident]) (onConflict anyConflict onConflictDoNothing))

-- Every account but a paid Pro account still waiting for its number.
readAccounts :: Database -> IO (Result (Map Text Account))
readAccounts database = join <$> transact "user_database_unavailable" database readRows
  where
    readRows = do
      users <- runSelectReturningList $ select $ do
        user <- filter_ (not_ . registered (\signup -> verified signup &&. signupStatus signup ==. val_ "pending_provisioning")) (all_ (dbUsers schema))
        line <- leftJoin_ (allFromView_ (dbUserSipAccounts schema)) (\assigned -> assignedUserId assigned ==. userId user)
        pure (user, exists_ (filter_ (\row -> enterpriseUserId row ==. userId user) (all_ (dbEnterpriseAccounts schema))), assignedSipNumber line)
      preferences <- runSelectReturningList (select (all_ (dbUserSettings schema)))
      let values = Map.fromListWith Map.union [(preferenceUserId row, Map.singleton (preferenceName row) (preferenceValue row)) | row <- preferences]
      pure (Map.fromList <$> traverse (account values) users)

account :: Map Text (Map Text Text) -> (UserT Identity, Bool, Maybe Text) -> Result (Text, Account)
account settings (user, enterprise, line) = build <$> plan <*> maybe (Left (failure "account_line_required")) Right line
  where
    ident = userId user
    values = Map.insert "PHONE_ASSISTANT_PRIVATE_PIN_HASH" (userPinHash user) (Map.findWithDefault Map.empty ident settings)
    build typeOfUser number = (ident, Account typeOfUser (userName user) (userPhone user) values (enterprise && typeOfUser == Pro) number)
    plan = case userType user of
      "Standard" -> Right Standard
      "Pro" -> Right Pro
      _ -> Left (failure "invalid_user_type")

updatePin :: AccountStore -> Text -> IO (Result ())
updatePin store hash = fmap (>>= oneUser) (transact "pin_storage_unavailable" (accountDatabase store) save)
  where
    save = runPgUpdateReturningList (updateReturning (dbUsers schema) (\row -> userPinHash row <-. val_ hash) (\row -> userId row ==. val_ (accountStoreId store)) userId)
    oneUser [_] = Right ()
    oneUser _ = Left (failure "unknown_account")

googleClients :: Database -> IO (Result [(Text, Text)])
googleClients database = transact "google_credentials_unavailable" database $ runSelectReturningList $ select $
  fmap (\row -> (oauthClientId row, oauthClientSecret row)) (limit_ 2 (all_ (dbOauthClients schema)))

-- An Enterprise account's credentials for one service, with the scopes its grant carries.
googleCredentials :: AccountStore -> Text -> IO (Result (Maybe Credentials))
googleCredentials store service = transact "google_credentials_unavailable" (accountDatabase store) $ do
  found <- runSelectReturningOne $ select $ do
    _ <- filter_ (\row -> enterpriseUserId row ==. val_ user) (all_ (dbEnterpriseAccounts schema))
    link <- filter_ (\row -> linkUserId row ==. val_ user &&. linkService row ==. val_ service) (all_ (dbGoogleConnections schema))
    granted <- join_ (dbGoogleGrants schema) (\row -> grantUserId row ==. val_ user &&. grantId row ==. linkGrantId link)
    client <- join_ (dbOauthClients schema) (\row -> oauthClientId row ==. grantClientId granted)
    pure (grantId granted, client, grantRefreshToken granted)
  traverse credential found
  where
    user = accountStoreId store
    credential (granted, client, token) = do
      scopes <- runSelectReturningList (select (scopeName <$> filter_ (\row -> scopeUserId row ==. val_ user &&. scopeGrantId row ==. val_ granted) (all_ (dbGoogleGrantScopes schema))))
      pure (Credentials (oauthClientId client) (oauthClientSecret client) token (Set.fromList scopes) Nothing "authorized_user")

-- Saves the client, keeps one grant per client and refresh token, and points the service at it.
saveGoogleCredentials :: AccountStore -> Text -> Credentials -> IO (Result ())
saveGoogleCredentials store service credentials = join <$> transact "google_credentials_unavailable" (accountDatabase store) save
  where
    user = accountStoreId store
    save = do
      runInsert (Full.insert (dbOauthClients schema) (insertValues [OauthClient (clientId credentials) (clientSecret credentials)])
        (onConflict (conflictingFields oauthClientId) (onConflictUpdateSet (\row new -> oauthClientSecret row <-. oauthClientSecret new))))
      latest <- runSelectReturningOne (select (aggregate_ (max_ . grantId) (filter_ (\row -> grantUserId row ==. val_ user) (all_ (dbGoogleGrants schema)))))
      let next = maybe 0 (fromMaybe 0) latest + 1
      runInsert (Full.insert (dbGoogleGrants schema) (insertValues [Grant user next (clientId credentials) (refreshToken credentials)]) (onConflict anyConflict onConflictDoNothing))
      grants <- runSelectReturningList (select (grantId <$> filter_ sameGrant (all_ (dbGoogleGrants schema))))
      connect grants
    sameGrant row = grantUserId row ==. val_ user &&. grantClientId row ==. val_ (clientId credentials) &&. grantRefreshToken row ==. val_ (refreshToken credentials)
    connect [granted] = do
      runDelete (delete (dbGoogleGrantScopes schema) (\row -> scopeUserId row ==. val_ user &&. scopeGrantId row ==. val_ granted))
      runInsert (insert (dbGoogleGrantScopes schema) (insertValues [Scope user granted scope | scope <- Set.toList (grantedScopes credentials)]))
      runInsert (Full.insert (dbGoogleConnections schema) (insertValues [Link user service granted])
        (onConflict (conflictingFields (\row -> (linkUserId row, linkService row))) (onConflictUpdateSet (\row new -> linkGrantId row <-. linkGrantId new))))
      pruneGoogleGrants user
      pure (Right ())
    connect _ = pure (Left (failure "google_grant_unavailable"))

removeGoogleConnection :: AccountStore -> Text -> IO (Result ())
removeGoogleConnection store service = transact "google_credentials_unavailable" (accountDatabase store) $ do
  runDelete (delete (dbGoogleConnections schema) (\row -> linkUserId row ==. val_ user &&. linkService row ==. val_ service))
  pruneGoogleGrants user
  where user = accountStoreId store

-- Removes the user's grants no service uses any more.
pruneGoogleGrants :: Text -> Pg ()
pruneGoogleGrants user = runDelete (delete (dbGoogleGrants schema) unused)
  where
    unused row = grantUserId row ==. val_ user &&. not_ (exists_ (filter_ (uses row) (all_ (dbGoogleConnections schema))))
    uses row link = linkUserId link ==. grantUserId row &&. linkGrantId link ==. grantId row

accountMemory :: StoreRules -> AccountStore -> ProfileStore
accountMemory rules store = ProfileStore readMemory updateMemory
  where
    run = fmap join . transact "profile_storage_unavailable" (accountDatabase store)
    readMemory = run (readProfile ident)
    updateMemory operation = run (readProfile ident >>= either (pure . Left) (write operation))
    write operation previous = case prepared of
      Left err -> pure (Left err)
      Right (_, result, Nothing) -> pure (Right result)
      Right (next, result, Just _) -> Right result <$ saveProfile ident next
      where
        prepared = do
          (next, result) <- operation previous
          changed <- saveContent rules previous next
          pure (next, result, changed)
    ident = accountStoreId store

readProfile :: Text -> Pg (Result ProfileState)
readProfile ident = do
  updated <- runSelectReturningList (select (userMemoryUpdatedAt <$> filter_ (\row -> userId row ==. val_ ident) (all_ (dbUsers schema))))
  entries <- runSelectReturningList (select (filter_ (\row -> memoryUserId row ==. val_ ident) (all_ (dbUserMemory schema))))
  pure (build updated [(memoryKey row, memoryValue row) | row <- entries])
  where
    build [stamp] entries = Right (ProfileState 1 (Map.fromList entries) stamp)
    build _ _ = Left (failure "unknown_account")

saveProfile :: Text -> ProfileState -> Pg ()
saveProfile ident state = do
  runUpdate (update (dbUsers schema) (\row -> userMemoryUpdatedAt row <-. val_ (profileUpdatedAt state)) (\row -> userId row ==. val_ ident))
  runDelete (delete (dbUserMemory schema) (\row -> memoryUserId row ==. val_ ident))
  runInsert (insert (dbUserMemory schema) (insertValues [Memory ident key value | (key, value) <- Map.toList (profileValues state)]))

-- The owner's name, for an account that has a number to call from.
-- The owner's name for the call greeting. Asterisk's [baerbel-account-line]
-- chooses the trunk and caller ID from the account alone.
outboundOwnerName :: AccountStore -> IO (Result Text)
outboundOwnerName store = fmap (>>= one) (transact code (accountDatabase store) (runSelectReturningList (select named)))
  where
    named = do
      line <- filter_ (\row -> assignedUserId row ==. val_ (accountStoreId store)) (allFromView_ (dbUserSipAccounts schema))
      userName <$> join_ (dbUsers schema) (\row -> userId row ==. assignedUserId line)
    one [name] = Right name
    one _ = Left (failure code)
    code = "outbound_identity_unavailable"

-- The shared Standard line, and every Pro account with its line once staged: a paid Pro account waits for its number.
sipLines :: Database -> IO (Result ([(Text, Text, Text)], [(Text, Text, Maybe Text, Maybe Text, Maybe Text, Maybe Text)]))
sipLines database = transact "sip_database_unavailable" database ((,) <$> runSelectReturningList (select shared) <*> runSelectReturningList (select dedicated))
  where
    shared = do
      line <- filter_ (\row -> sharedUserType row ==. val_ "Standard") (all_ (dbSharedSipAccounts schema))
      sip <- join_ (dbSipAccounts schema) (\row -> lineNumber row ==. sharedNumber line)
      pure (lineNumber sip, lineUsername sip, linePassword sip)
    dedicated = do
      user <- filter_ (\row -> userType row ==. val_ "Pro") (all_ (dbUsers schema))
      owned <- leftJoin_ (all_ (dbProSipAccounts schema)) (\row -> ownedUserId row ==. userId user)
      sip <- leftJoin_ (all_ (dbSipAccounts schema)) (\row -> just_ (lineNumber row) ==. ownedNumber owned)
      outbound <- leftJoin_ (all_ (dbSipOutboundCredentials schema)) (\row -> just_ (outboundNumber row) ==. lineNumber sip)
      let waiting = isNothing_ (ownedNumber owned) &&. registered (\signup -> verified signup &&. signupStatus signup ==. val_ "pending_provisioning") user
      guard_ (not_ waiting)
      pure (userId user, userPhone user, lineNumber sip, lineUsername sip, linePassword sip, outboundPassword outbound)
