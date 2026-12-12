{-# LANGUAGE FlexibleContexts #-}
module Baerbel.Runtime.Store.Accounts
  ( enableEnterprise, readAccounts, updatePin, googleClients, googleCredentials, saveGoogleCredentials
  , removeGoogleConnection, accountMemory, saveOutboundSip, outboundOwnerName, sipLines ) where

import Baerbel.Core.Accounts (Account(..), Plan(..), planOf)
import Baerbel.Core.Error (failure, orFailure, Result)
import Baerbel.Core.OAuth (Credentials(..))
import Baerbel.Core.Profile (ProfileState(..))
import Baerbel.Core.Store (StoreRules, checkProfileSize)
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
    save = confirmed <$> runPgInsertReturningList returning
    confirmed [_] = Right ()
    confirmed _ = Left (failure "dedicated_sip_account_required")
    returning = insertReturning (dbSipOutboundCredentials schema) ownLine replace (Just outboundNumber)
    ownLine = insertFrom (outbound <$> filter_ owned (all_ (dbProSipAccounts schema)))
    owned row = ownedUserId row ==. val_ (accountStoreId store)
    outbound row = Outbound (ownedNumber row) (val_ password)
    replace = onConflict (conflictingFields outboundNumber) (onConflictUpdateSet (\row new -> outboundPassword row <-. outboundPassword new))

enableEnterprise :: Database -> Text -> IO (Result ())
enableEnterprise database ident = transact "enterprise_account_unavailable" database $
  runInsert (Full.insert (dbEnterpriseAccounts schema) (insertValues [Enterprise ident]) (onConflict anyConflict onConflictDoNothing))

-- Only accounts currently entitled to use the assistant.
readAccounts :: Database -> IO (Result (Map Text Account))
readAccounts database = join <$> transact "user_database_unavailable" database readRows
  where
    readRows = assemble <$> users <*> preferences
    users = runSelectReturningList (select (eligible >>= withLine))
    eligible = filter_ serviceActive (all_ (dbUsers schema))
    withLine user = details <$> leftJoin_ (allFromView_ (dbUserSipAccounts schema)) (\assigned -> assignedUserId assigned ==. userId user)
      where
        details line = (user, enterprise, assignedSipNumber line)
        enterprise = exists_ (filter_ (\row -> enterpriseUserId row ==. userId user) (all_ (dbEnterpriseAccounts schema)))
    preferences = runSelectReturningList (select (all_ (dbUserSettings schema)))
    assemble rows settings = Map.fromList <$> traverse (account values) rows
      where values = Map.fromListWith Map.union [(preferenceUserId row, Map.singleton (preferenceName row) (preferenceValue row)) | row <- settings]

account :: Map Text (Map Text Text) -> (UserT Identity, Bool, Maybe Text) -> Result (Text, Account)
account settings (user, enterprise, line) = build <$> plan <*> orFailure "account_line_required" line
  where
    ident = userId user
    values = Map.insert "PHONE_ASSISTANT_PRIVATE_PIN_HASH" (userPinHash user) (Map.findWithDefault Map.empty ident settings)
    build typeOfUser number = (ident, Account typeOfUser (userName user) (userPhone user) values (enterprise && typeOfUser == Pro) number)
    plan = planOf (userType user)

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
googleCredentials store service = transact "google_credentials_unavailable" (accountDatabase store) (found >>= traverse credential)
  where
    user = accountStoreId store
    found = runSelectReturningOne (select (enterprise *> links >>= grant >>= withClient))
    enterprise = filter_ (\row -> enterpriseUserId row ==. val_ user) (all_ (dbEnterpriseAccounts schema))
    links = filter_ (\row -> linkUserId row ==. val_ user &&. linkService row ==. val_ service) (all_ (dbGoogleConnections schema))
    grant link = join_ (dbGoogleGrants schema) (\row -> grantUserId row ==. val_ user &&. grantId row ==. linkGrantId link)
    withClient granted = details <$> join_ (dbOauthClients schema) (\row -> oauthClientId row ==. grantClientId granted)
      where details client = (grantId granted, client, grantRefreshToken granted)

    credential (granted, client, token) = build <$> runSelectReturningList (select scopes)
      where
        scopes = scopeName <$> filter_ assigned (all_ (dbGoogleGrantScopes schema))
        assigned row = scopeUserId row ==. val_ user &&. scopeGrantId row ==. val_ granted
        build names = Credentials (oauthClientId client) (oauthClientSecret client) token (Set.fromList names) Nothing "authorized_user"

-- Saves the client, keeps one grant per client and refresh token, and points the service at it.
saveGoogleCredentials :: AccountStore -> Text -> Credentials -> IO (Result ())
saveGoogleCredentials store service credentials = join <$> transact "google_credentials_unavailable" (accountDatabase store) save
  where
    user = accountStoreId store
    save = saveClient *> (latest >>= saveGrant) *> (grants >>= connect)
    saveClient = runInsert (Full.insert (dbOauthClients schema) (insertValues [OauthClient (clientId credentials) (clientSecret credentials)])
      (onConflict (conflictingFields oauthClientId) (onConflictUpdateSet (\row new -> oauthClientSecret row <-. oauthClientSecret new))))
    latest = runSelectReturningOne (select (aggregate_ (max_ . grantId) (filter_ (\row -> grantUserId row ==. val_ user) (all_ (dbGoogleGrants schema)))))
    saveGrant previous = runInsert (Full.insert (dbGoogleGrants schema) (insertValues [row]) (onConflict anyConflict onConflictDoNothing))
      where
        next = maybe 0 (fromMaybe 0) previous + 1
        row = Grant user next (clientId credentials) (refreshToken credentials)
    grants = runSelectReturningList (select (grantId <$> filter_ sameGrant (all_ (dbGoogleGrants schema))))

    sameGrant row = grantUserId row ==. val_ user &&. grantClientId row ==. val_ (clientId credentials) &&. grantRefreshToken row ==. val_ (refreshToken credentials)
    connect [granted] = Right <$> (clear *> scopes *> link *> pruneGoogleGrants user)
      where
        clear = runDelete (delete (dbGoogleGrantScopes schema) (\row -> scopeUserId row ==. val_ user &&. scopeGrantId row ==. val_ granted))
        scopes = runInsert (insert (dbGoogleGrantScopes schema) (insertValues [Scope user granted scope | scope <- Set.toList (grantedScopes credentials)]))
        link = runInsert (Full.insert (dbGoogleConnections schema) (insertValues [Link user service granted])
          (onConflict (conflictingFields (\row -> (linkUserId row, linkService row))) (onConflictUpdateSet (\row new -> linkGrantId row <-. linkGrantId new))))
    connect _ = pure (Left (failure "google_grant_unavailable"))

removeGoogleConnection :: AccountStore -> Text -> IO (Result ())
removeGoogleConnection store service = transact "google_credentials_unavailable" (accountDatabase store) (remove *> pruneGoogleGrants user)
  where
    user = accountStoreId store
    remove = runDelete (delete (dbGoogleConnections schema) (\row -> linkUserId row ==. val_ user &&. linkService row ==. val_ service))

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
    write operation previous = case operation previous of
      Left issue -> pure (Left issue)
      Right (Nothing, result) -> pure (Right result)
      Right (Just next, result) -> case checkProfileSize rules next of
        Left issue -> pure (Left issue)
        Right valid -> Right result <$ saveProfile ident valid
    ident = accountStoreId store

readProfile :: Text -> Pg (Result ProfileState)
readProfile ident = build <$> updated <*> entries
  where
    updated = runSelectReturningList (select (userMemoryUpdatedAt <$> filter_ (\row -> userId row ==. val_ ident) (all_ (dbUsers schema))))
    entries = runSelectReturningList (select (field <$> filter_ (\row -> memoryUserId row ==. val_ ident) (all_ (dbUserMemory schema))))
    field row = (memoryKey row, memoryValue row)
    build [stamp] fields = Right (ProfileState 1 (Map.fromList fields) stamp)
    build _ _ = Left (failure "unknown_account")

saveProfile :: Text -> ProfileState -> Pg ()
saveProfile ident state = stamp *> clear *> save
  where
    stamp = runUpdate (update (dbUsers schema) (\row -> userMemoryUpdatedAt row <-. val_ (profileUpdatedAt state)) (\row -> userId row ==. val_ ident))
    clear = runDelete (delete (dbUserMemory schema) (\row -> memoryUserId row ==. val_ ident))
    save = runInsert (insert (dbUserMemory schema) (insertValues [Memory ident key value | (key, value) <- Map.toList (profileValues state)]))

-- The owner's name for the call greeting, for an account that has a number to call from. Asterisk's
-- [baerbel-account-line] chooses the trunk and caller ID from the account alone.
outboundOwnerName :: AccountStore -> IO (Result Text)
outboundOwnerName store = fmap (>>= one) (transact code (accountDatabase store) (runSelectReturningList (select named)))
  where
    named = serviceUser (accountStoreId store) >>= owner
    owner user = userName user <$ filter_ (\line -> assignedUserId line ==. userId user) (allFromView_ (dbUserSipAccounts schema))

    one [name] = Right name
    one _ = Left (failure code)
    code = "outbound_identity_unavailable"

-- Staging reserves a Pro line. Expiry suspends service but keeps that assignment.
sipLines :: Database -> IO (Result ([(Text, Text, Text)], [(Text, Text, Maybe Text, Maybe Text, Maybe Text, Maybe Text)]))
sipLines database = transact "sip_database_unavailable" database ((,) <$> runSelectReturningList (select shared) <*> runSelectReturningList (select dedicated))
  where
    shared = filter_ (\row -> sharedUserType row ==. val_ "Standard") (all_ (dbSharedSipAccounts schema)) >>= sharedLine
    sharedLine line = details <$> join_ (dbSipAccounts schema) (\row -> lineNumber row ==. sharedNumber line)
    details sip = (lineNumber sip, lineUsername sip, linePassword sip)
    dedicated = filter_ (\row -> userType row ==. val_ "Pro") (all_ (dbUsers schema)) >>= assigned
    assigned user = leftJoin_ (all_ (dbProSipAccounts schema)) (\row -> ownedUserId row ==. userId user) >>= credentials user
    credentials user owned = leftJoin_ (all_ (dbSipAccounts schema)) (\row -> just_ (lineNumber row) ==. ownedNumber owned) >>= outgoing user owned
    outgoing user owned sip = (detailsFor <$> outbound) <* guard_ (not_ waiting)
      where
        outbound = leftJoin_ (all_ (dbSipOutboundCredentials schema)) (\row -> just_ (outboundNumber row) ==. lineNumber sip)
        waiting = isNothing_ (ownedNumber owned) &&. not_ (serviceActive user)
        detailsFor row = (userId user, userPhone user, lineNumber sip, lineUsername sip, linePassword sip, outboundPassword row)
