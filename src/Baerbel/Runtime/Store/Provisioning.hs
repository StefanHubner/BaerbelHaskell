{-# LANGUAGE FlexibleContexts #-}
module Baerbel.Runtime.Store.Provisioning (stagePro, activatePro) where

import Baerbel.Core.Error (Result, failure)
import Baerbel.Core.Portal (Registration(..), portalUser)
import Baerbel.Runtime.Store.Database (Database)
import Baerbel.Runtime.Store.Portal (createUser, openEmailAccount, openPortal, registrationFor)
import Baerbel.Runtime.Store.Tables
import Data.Text (Text)
import Database.Beam hiding (Database)
import Database.Beam.Backend.SQL.BeamExtensions (conflictingFields, onConflictUpdateSet)
import qualified Database.Beam.Postgres.Full as Full

stagePro :: Database -> Text -> Text -> Text -> Text -> IO (Result ())
stagePro db ident did username password = openPortal db (registrationFor ident >>= either (pure . Left) check)
  where
    user = portalUser ident
    check (Just reg) | registrationStatus reg == "pending_provisioning" = available >>= assign reg
    check _ = pure (Left (failure "pro_registration_not_pending"))
    available = (&&) <$> unused shared <*> unused owned
    unused query = null <$> runSelectReturningList (select query)
    shared = sharedNumber <$> filter_ (\row -> sharedNumber row ==. val_ did) (all_ (dbSharedSipAccounts schema))
    owned = ownedNumber <$> filter_ (\row -> ownedNumber row ==. val_ did &&. ownedUserId row /=. val_ user) (all_ (dbProSipAccounts schema))
    assign _ False = pure (Left (failure "sip_number_in_use"))
    assign reg True = Right () <$ (createUser user reg >> credentials >> line)
    credentials = runInsert (Full.insert (dbSipAccounts schema) (insertValues [Line did username password])
      (Full.onConflict (conflictingFields lineNumber) (onConflictUpdateSet (\row new -> mconcat [lineUsername row <-. lineUsername new, linePassword row <-. linePassword new]))))
    line = runInsert (Full.insert (dbProSipAccounts schema) (insertValues [Owned user did])
      (Full.onConflict (conflictingFields ownedUserId) (onConflictUpdateSet (\row new -> ownedNumber row <-. ownedNumber new))))

activatePro :: Database -> Text -> IO (Result ())
activatePro db ident = openPortal db (runSelectReturningList (select users) >>= activate)
  where
    users = userId <$> filter_ eligible (all_ (dbUsers schema))
    eligible user = userType user ==. val_ "Pro" &&. registered pending user &&. assigned user
    pending signup = signupId signup ==. val_ ident &&. signupPlan signup ==. val_ "Pro"
      &&. signupStatus signup `in_` [val_ "pending_provisioning", val_ "active"]
    assigned user = exists_ (filter_ (\line -> ownedUserId line ==. userId user) (all_ (dbProSipAccounts schema)))
    activate [user] = Right () <$ (runUpdate (update (dbWebRegistrations schema) (setActive user) (\row -> signupId row ==. val_ ident)) >> openEmailAccount user ident)
    activate _ = pure (Left (failure "pro_registration_has_no_dedicated_number"))
    setActive user row = mconcat [signupStatus row <-. val_ "active", signupUserId row <-. val_ (Just user)]
