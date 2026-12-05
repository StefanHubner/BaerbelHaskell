{-# LANGUAGE FlexibleContexts #-}
module Baerbel.Runtime.Store.Mail where

import Baerbel.Core.Error (Result, failure)
import Baerbel.Core.Mail (Notification(..), recipientPrefixes)
import Baerbel.Core.Usage (Usage(..))
import Baerbel.Runtime.Store.Database (AccountStore(..), Database, transact)
import Baerbel.Runtime.Store.Tables
import Baerbel.Runtime.Store.Usage (insertUsage)
import Control.Monad (forM_, join, unless)
import Data.Aeson (Value, object, (.=))
import Data.Int (Int64)
import Data.Maybe (listToMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, addUTCTime, utctDay)
import Database.Beam
    ( Identity, Q, QExpr, (&&.), (/=.), (<=.), (==.), (>.), aggregate_, all_, asc_, countAll_, delete, desc_, filter_
    , guard_, insertValues, join_, leftJoin_, limit_, not_, orderBy_, runDelete, runInsert, runSelectReturningList
    , runSelectReturningOne, select, val_ )
import Database.Beam.Backend.SQL.BeamExtensions (anyConflict, onConflictDoNothing)
import Database.Beam.Postgres (Pg, Postgres)
import Database.Beam.Postgres.Full (insert, insertReturning, onConflict, runPgInsertReturningList)

data IndexedMail = IndexedMail Text UTCTime Text Text deriving (Eq, Show)

mailSummary :: IndexedMail -> Value
mailSummary (IndexedMail ident received sender subject) =
  object ["reference" .= ident, "received_at" .= received, "sender" .= sender, "subject" .= subject]

openMail :: Database -> Pg (Result a) -> IO (Result a)
openMail database = fmap join . transact "mail_storage_unavailable" database

accountMail :: AccountStore -> Pg (Result a) -> IO (Result a)
accountMail = openMail . accountDatabase

-- Mailboxes of accounts whose signup, if any, is active, with their owners.
eligibleMailboxes :: Q Postgres Schema s (MailboxT (QExpr Postgres s), UserT (QExpr Postgres s))
eligibleMailboxes = do
  box <- all_ (dbWebEmailAccounts schema)
  user <- join_ (dbUsers schema) (\row -> userId row ==. mailboxUserId box)
  guard_ (not_ (registered (\signup -> verified signup &&. signupStatus signup /=. val_ "active") user))
  pure (box, user)

-- The eligible mailboxes a mail is addressed to, with their owners.
mailboxesFor :: Text -> Notification -> Pg [(MailboxT Identity, UserT Identity)]
mailboxesFor domain mail = concat <$> traverse addressed (Set.toList (Set.fromList (recipientPrefixes domain mail)))
  where addressed prefix = runSelectReturningList (select (filter_ (\(box, _) -> mailboxPrefix box ==. val_ prefix) eligibleMailboxes))

indexMail :: Database -> Text -> UTCTime -> Notification -> IO (Result Int)
indexMail database domain now mail
  | mailTime mail <= expiry now = pure (Right 0)
  | otherwise = openMail database $ do
      accounts <- mailboxesFor domain mail
      forM_ accounts $ \(box, _) -> do
        let ident = mailboxUserId box
            row = Inbox ident (mailId mail) (mailBucket mail) (mailKey mail) (mailTime mail) (mailFrom mail) (mailSubject mail)
        added <- runPgInsertReturningList (insertReturning (dbWebMailInbox schema) (insertValues [row]) (onConflict anyConflict onConflictDoNothing) (Just inboxMessageId))
        unless (null added) (insertUsage ident (Usage "email_received" Nothing 0))
      pure (Right (length accounts))

expiry :: UTCTime -> UTCTime
expiry = addUTCTime (-604800)

pruneMail :: Database -> UTCTime -> IO (Result ())
pruneMail database now = openMail database $ do
  runDelete (delete (dbWebMailInbox schema) (\row -> inboxArrived row <=. val_ (expiry now)))
  Right <$> runDelete (delete (dbWebMailSends schema) (\row -> outgoingCreated row <=. val_ (expiry now)))

prefixFor :: Text -> Pg [Text]
prefixFor user = runSelectReturningList (select (mailboxPrefix . fst <$> filter_ (\(_, owner) -> userId owner ==. val_ user) eligibleMailboxes))

mailPrefix :: AccountStore -> IO (Result Text)
mailPrefix store = accountMail store (one "mail_address_unavailable" <$> prefixFor (accountStoreId store))

listMail :: AccountStore -> UTCTime -> IO (Result [IndexedMail])
listMail store now = accountMail store $ do
  rows <- runSelectReturningList (select (limit_ 10 (orderBy_ (\row -> (desc_ (inboxArrived row), asc_ (inboxMessageId row))) (filter_ (live store now) (all_ (dbWebMailInbox schema))))))
  pure (Right [IndexedMail (inboxMessageId row) (inboxArrived row) (inboxSender row) (inboxSubject row) | row <- rows])

mailObject :: AccountStore -> UTCTime -> Text -> IO (Result (Text, Text))
mailObject store now ref = accountMail store $
  one "mail_message_unavailable" <$> runSelectReturningList (select (fmap (\row -> (inboxBucket row, inboxObjectKey row)) (filter_ wanted (all_ (dbWebMailInbox schema)))))
  where wanted row = live store now row &&. inboxMessageId row ==. val_ ref

live :: AccountStore -> UTCTime -> InboxT (QExpr Postgres s) -> QExpr Postgres s Bool
live store now row = inboxUserId row ==. val_ (accountStoreId store) &&. inboxArrived row >. val_ (expiry now)

mailReserved :: AccountStore -> Text -> IO (Result Bool)
mailReserved store ident = accountMail store (Right <$> hasMailReservation (accountStoreId store) ident)

hasMailReservation :: Text -> Text -> Pg Bool
hasMailReservation user ident = not . null <$> runSelectReturningList (select (outgoingActionId <$> filter_ reserved (all_ (dbWebMailSends schema))))
  where reserved row = outgoingUserId row ==. val_ user &&. outgoingActionId row ==. val_ ident

reserveMail :: AccountStore -> Int -> UTCTime -> Text -> IO (Result Text)
reserveMail store limit now ident = accountMail store $ do
  prefixes <- prefixFor user
  existing <- hasMailReservation user ident
  counts <- runSelectReturningOne (select (aggregate_ (const countAll_) (filter_ today (all_ (dbWebMailSends schema)))))
  case (one "mail_address_unavailable" prefixes, existing, counts :: Maybe Int64) of
    (Right prefix, False, Just count) | fromIntegral count < limit -> do
      runInsert (insert (dbWebMailSends schema) (insertValues [Outgoing user ident now day]) (onConflict anyConflict onConflictDoNothing))
      insertUsage user (Usage "email_sent" Nothing 0)
      pure (Right prefix)
    (Left err, _, _) -> pure (Left err)
    (_, False, _) -> pure (Left (failure "mail_daily_limit"))
    _ -> pure (Left (failure "mail_already_submitted"))
  where
    user = accountStoreId store
    day = utctDay now
    today row = outgoingUserId row ==. val_ user &&. outgoingDay row ==. val_ day

one :: Text -> [a] -> Result a
one code = maybe (Left (failure code)) Right . listToMaybe

-- Where to report a task the owner gave by phone: their verified email, if
-- any, and their registered phone.
taskContact :: AccountStore -> IO (Result (Maybe Text, Text))
taskContact store = accountMail store $ one "task_owner_unavailable" . map flat <$> runSelectReturningList (select contact)
  where
    contact = do
      user <- filter_ (\row -> userId row ==. val_ (accountStoreId store)) (all_ (dbUsers schema))
      box <- leftJoin_ (all_ (dbWebEmailAccounts schema)) (\row -> mailboxUserId row ==. userId user)
      pure (mailboxEmail box, userPhone user)
    flat (email, phone) = (join email, phone)

taskOwner :: Database -> Text -> Notification -> IO (Result (Maybe (Text, Text, Text)))
taskOwner database domain mail = case mailAuthenticatedFrom mail of
  Nothing -> pure (Right Nothing)
  Just sender -> openMail database $ do
    rows <- mailboxesFor domain mail
    let matched = [(mailboxUserId box, email, userPhone owner) | (box, owner) <- rows, Just email <- [mailboxEmail box], T.toCaseFold email == sender]
    pure (Right (onlyOwner matched))
  where
    onlyOwner [owner] = Just owner
    onlyOwner _ = Nothing
