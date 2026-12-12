{-# LANGUAGE FlexibleContexts #-}
module Baerbel.Runtime.Store.AddressBook (listContacts, saveContacts, deleteContact, namesForNumber) where

import Baerbel.Core.AddressBook
import Baerbel.Core.Error (Result)
import Baerbel.Runtime.Store.Database (AccountStore(..), transact)
import Baerbel.Runtime.Store.Tables
import Data.Text (Text)
import Database.Beam
    (QExpr, (&&.), (==.), all_, asc_, filter_, insertValues, limit_, orderBy_, runSelectReturningList, select, val_)
import Database.Beam.Backend.SQL.BeamExtensions (anyConflict, onConflictDoNothing)
import Database.Beam.Postgres (Pg, Postgres)
import Database.Beam.Postgres.Full (deleteReturning, insertReturning, onConflict, runPgDeleteReturningList, runPgInsertReturningList)

openBook :: AccountStore -> Pg a -> IO (Result a)
openBook store = transact "address_book_unavailable" (accountDatabase store)

listContacts :: AccountStore -> IO (Result [Contact])
listContacts store = openBook store (map contact <$> runSelectReturningList (select sorted))
  where
    sorted = orderBy_ (\row -> (asc_ (bookNameKey row), asc_ (bookNumber row))) (filter_ (mine store) (all_ (dbAddressBook schema)))
    contact row = Contact (bookName row) (bookNumber row) (bookLabel row)

saveContacts :: AccountStore -> Int -> [Contact] -> IO (Result ImportSummary)
saveContacts store skipped entries = openBook store (summary . length <$> runPgInsertReturningList returning)
  where
    summary added = ImportSummary added (length entries - added) skipped
    returning = insertReturning (dbAddressBook schema) rows (onConflict anyConflict onConflictDoNothing) (Just bookNumber)
    rows = insertValues [Book (accountStoreId store) (nameKey name) name number label | Contact name number label <- entries]

-- Removes one saved number of one contact; a contact with no numbers left is gone.
deleteContact :: AccountStore -> Contact -> IO (Result Int)
deleteContact store entry = openBook store (length <$> runPgDeleteReturningList (deleteReturning (dbAddressBook schema) saved bookNumber))
  where
    saved row = mine store row &&. bookNameKey row ==. val_ (nameKey (contactName entry)) &&. bookNumber row ==. val_ (contactNumber entry)

namesForNumber :: AccountStore -> Text -> IO (Result [Text])
namesForNumber store number = openBook store $ runSelectReturningList $ select $
  fmap bookName (limit_ 2 (filter_ (\row -> mine store row &&. bookNumber row ==. val_ number) (all_ (dbAddressBook schema))))

mine :: AccountStore -> BookT (QExpr Postgres s) -> QExpr Postgres s Bool
mine store row = bookUserId row ==. val_ (accountStoreId store)
