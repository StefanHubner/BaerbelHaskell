module Baerbel.Runtime.AddressBook
  ( initializeAddressBook, listContacts, saveContacts, deleteContact, namesForNumber ) where

import Baerbel.Core.AddressBook
import Baerbel.Core.Error (Result)
import Baerbel.Runtime.Storage (AccountStore(..), withAccountDatabase)
import Data.Text (Text)
import Database.SQLite.Simple

initializeAddressBook :: Connection -> IO ()
initializeAddressBook db = do
  execute_ db "CREATE TABLE IF NOT EXISTS address_book (user_id TEXT NOT NULL REFERENCES users(id) ON UPDATE CASCADE ON DELETE CASCADE, name_key TEXT NOT NULL, name TEXT NOT NULL, number TEXT NOT NULL, label TEXT NOT NULL, PRIMARY KEY (user_id,name_key,number)) WITHOUT ROWID"
  execute_ db "CREATE INDEX IF NOT EXISTS address_book_number ON address_book(user_id,number)"

openBook :: AccountStore -> (Connection -> IO (Result a)) -> IO (Result a)
openBook = withAccountDatabase "address_book_unavailable"

listContacts :: AccountStore -> IO (Result [Contact])
listContacts store = openBook store $ \db -> do
  rows <- query db sql (Only (accountStoreId store))
  pure (Right [Contact name number label | (name, number, label) <- rows])
  where sql = "SELECT name,number,label FROM address_book WHERE user_id=? ORDER BY name_key,number"

saveContacts :: AccountStore -> Int -> [Contact] -> IO (Result ImportSummary)
saveContacts store skipped entries = openBook store $ \db -> withImmediateTransaction db $ do
  before <- totalChanges db
  executeMany db sql (map row entries)
  after <- totalChanges db
  let added = after - before
  pure (Right (ImportSummary added (length entries - added) skipped))
  where
    sql = "INSERT INTO address_book (user_id,name_key,name,number,label) VALUES (?,?,?,?,?) ON CONFLICT(user_id,name_key,number) DO NOTHING"
    row (Contact name number label) = (accountStoreId store, nameKey name, name, number, label)

-- Removes one saved number of one contact; a contact with no numbers left is gone.
deleteContact :: AccountStore -> Contact -> IO (Result Int)
deleteContact store entry = openBook store $ \db -> do
  execute db "DELETE FROM address_book WHERE user_id=? AND name_key=? AND number=?" (accountStoreId store, nameKey (contactName entry), contactNumber entry)
  Right <$> changes db

namesForNumber :: AccountStore -> Text -> IO (Result [Text])
namesForNumber store number = openBook store $ \db -> do
  rows <- query db sql (accountStoreId store, number)
  pure (Right (map fromOnly rows))
  where sql = "SELECT name FROM address_book WHERE user_id=? AND number=? LIMIT 2"
