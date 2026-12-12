{-# LANGUAGE FlexibleContexts #-}
module Baerbel.Runtime.Store.Mail where

import Baerbel.Core.Error (Failure(failureUncertain), Result, failure)
import Baerbel.Core.Mail (Notification(..), queueVisibilitySeconds, recipientPrefixes)
import Baerbel.Core.Usage (Usage(..))
import Baerbel.Runtime.Store.Database (AccountStore(..), Database, transact)
import Baerbel.Runtime.Store.Tables
import Baerbel.Runtime.Store.Usage (insertUsage)
import Control.Monad (join, unless)
import Data.Aeson (Value, object, (.=))
import Data.Int (Int64)
import Data.Maybe (listToMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, addUTCTime, utctDay)
import Database.Beam
    ( Identity, Q, QExpr, (&&.), (<-.), (<=.), (==.), (>.), aggregate_, all_, asc_, countAll_, delete, desc_, filter_
    , insertValues, join_, leftJoin_, limit_, orderBy_, runDelete, runInsert, runSelectReturningList
    , runSelectReturningOne, runUpdate, select, update, val_ )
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
eligibleMailboxes = filter_ (serviceActive . snd) (all_ (dbWebEmailAccounts schema) >>= owner)
  where
    owner box = (,) box <$> join_ (dbUsers schema) (\row -> userId row ==. mailboxUserId box)

-- The eligible mailboxes a mail is addressed to, with their owners.
mailboxesFor :: Text -> Notification -> Pg [(MailboxT Identity, UserT Identity)]
mailboxesFor domain mail = concat <$> traverse addressed (Set.toList (Set.fromList (recipientPrefixes domain mail)))
  where addressed prefix = runSelectReturningList (select (filter_ (\(box, _) -> mailboxPrefix box ==. val_ prefix) eligibleMailboxes))

indexMail :: Database -> Text -> UTCTime -> Notification -> IO (Result Int)
indexMail database domain now mail
  | mailTime mail <= expiry now = pure (Right 0)
  | otherwise = openMail database (mailboxesFor domain mail >>= index)
  where
    index accounts = Right (length accounts) <$ mapM_ (save . mailboxUserId . fst) accounts
    save ident = added >>= count
      where
        row = Inbox ident (mailId mail) (mailBucket mail) (mailKey mail) (mailTime mail) (mailFrom mail) (mailSubject mail)
        added = runPgInsertReturningList (insertReturning (dbWebMailInbox schema) (insertValues [row]) (onConflict anyConflict onConflictDoNothing) (Just inboxMessageId))
        count inserted = unless (null inserted) (insertUsage ident (Usage "email_received" Nothing 0))

data ForwardStatus = NewForward | PendingForward | AcceptedForward | UncertainForward

sameForward :: Notification -> ForwardT (QExpr Postgres s) -> QExpr Postgres s Bool
sameForward mail row = forwardBucket row ==. val_ (mailBucket mail) &&. forwardMessageId row ==. val_ (mailId mail)

forwardStatus :: Database -> Notification -> UTCTime -> IO (Result ForwardStatus)
forwardStatus database mail = transact "mail_forward_unavailable" database . lookupForward mail

lookupForward :: Notification -> UTCTime -> Pg ForwardStatus
lookupForward mail now = status <$> runSelectReturningOne (select outcomes)
  where
    outcomes = (\row -> (forwardOutcome row, forwardExpires row)) <$> filter_ (sameForward mail) (all_ (dbMailForwards schema))
    status Nothing = NewForward
    status (Just ("accepted", _)) = AcceptedForward
    status (Just ("pending", expires)) | now < expires = PendingForward
    status (Just _) = UncertainForward

reserveForward :: Database -> Notification -> UTCTime -> IO (Result ForwardStatus)
reserveForward database mail now = transact "mail_forward_unavailable" database (added >>= claimed)
  where
    table = dbMailForwards schema
    expires = addUTCTime (fromIntegral queueVisibilitySeconds) now
    row = insertValues [Forward (mailBucket mail) (mailId mail) "pending" expires]
    added = runPgInsertReturningList (insertReturning table row (onConflict anyConflict onConflictDoNothing) (Just forwardMessageId))
    claimed [] = lookupForward mail now
    claimed _ = pure NewForward

finishForward :: Database -> Notification -> Result Text -> IO (Result ())
finishForward database mail result = case result of
  Right _ -> settled "accepted"
  Left issue | failureUncertain issue -> settled "uncertain"
             | otherwise -> save (runDelete (delete table matches))
  where
    table = dbMailForwards schema
    matches :: ForwardT (QExpr Postgres s) -> QExpr Postgres s Bool
    matches = sameForward mail
    settled outcome = save (runUpdate (update table (\row -> forwardOutcome row <-. val_ outcome) pending))
    pending row = matches row &&. forwardOutcome row ==. val_ "pending"
    save = transact "mail_forward_unavailable" database

expiry :: UTCTime -> UTCTime
expiry = addUTCTime (-604800)

pruneMail :: Database -> UTCTime -> IO (Result ())
pruneMail database now = openMail database (Right <$> (inbox *> sent))
  where
    cutoff = expiry now
    inbox = runDelete (delete (dbWebMailInbox schema) (\row -> inboxArrived row <=. val_ cutoff))
    sent = runDelete (delete (dbWebMailSends schema) (\row -> outgoingCreated row <=. val_ cutoff))

prefixFor :: Text -> Pg [Text]
prefixFor user = runSelectReturningList (select (mailboxPrefix . fst <$> filter_ (\(_, owner) -> userId owner ==. val_ user) eligibleMailboxes))

mailPrefix :: AccountStore -> IO (Result Text)
mailPrefix store = accountMail store (one "mail_address_unavailable" <$> prefixFor (accountStoreId store))

listMail :: AccountStore -> UTCTime -> IO (Result [IndexedMail])
listMail store now = transact "mail_storage_unavailable" (accountDatabase store) (map indexed <$> runSelectReturningList recent)
  where
    inbox = filter_ (live store now) (all_ (dbWebMailInbox schema))
    order row = (desc_ (inboxArrived row), asc_ (inboxMessageId row))
    recent = select (limit_ 10 (orderBy_ order inbox))
    indexed row = IndexedMail (inboxMessageId row) (inboxArrived row) (inboxSender row) (inboxSubject row)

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
reserveMail store limit now ident = accountMail store (inputs >>= reserve)
  where
    inputs = (,,) <$> prefix <*> hasMailReservation user ident <*> counts
    prefix = one "mail_address_unavailable" <$> prefixFor user
    counts :: Pg (Maybe Int64)
    counts = runSelectReturningOne (select (aggregate_ (const countAll_) (filter_ today (all_ (dbWebMailSends schema)))))
    reserve (Right address, False, Just count) | fromIntegral count < limit = Right address <$ save
    reserve (Left err, _, _) = pure (Left err)
    reserve (_, False, _) = pure (Left (failure "mail_daily_limit"))
    reserve _ = pure (Left (failure "mail_already_submitted"))
    save = runInsert (insert (dbWebMailSends schema) (insertValues [Outgoing user ident now day]) (onConflict anyConflict onConflictDoNothing))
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
    contact = serviceUser (accountStoreId store) >>= withAddress
    withAddress user = details <$> leftJoin_ (all_ (dbWebEmailAccounts schema)) (\row -> mailboxUserId row ==. userId user)
      where details box = (mailboxEmail box, userPhone user)

    flat (email, phone) = (join email, phone)

taskOwner :: Database -> Text -> Notification -> IO (Result (Maybe (Text, Text, Text)))
taskOwner database domain mail = case mailAuthenticatedFrom mail of
  Nothing -> pure (Right Nothing)
  Just sender -> transact "mail_storage_unavailable" database (findOwner sender <$> mailboxesFor domain mail)
  where
    findOwner sender rows = onlyOwner [(mailboxUserId box, email, userPhone owner) | (box, owner) <- rows, Just email <- [mailboxEmail box], T.toCaseFold email == sender]
    onlyOwner [owner] = Just owner
    onlyOwner _ = Nothing
