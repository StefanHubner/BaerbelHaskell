module Baerbel.Runtime.MailStore where

import Baerbel.Core.Error (Result, failure)
import Baerbel.Core.Mail (Notification(..), recipientPrefixes)
import Control.Monad (forM_, when)
import Baerbel.Core.Usage (Usage(..))
import Baerbel.Runtime.Usage (addUsage, initializeUsage)
import Baerbel.Runtime.PortalStore (initializePortal)
import Baerbel.Runtime.Storage (AccountStore(..), withUserDatabase, withAccountDatabase)
import Data.Aeson (Value, object, (.=))
import Data.Maybe (listToMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (UTCTime, addUTCTime, utctDay)
import Database.SQLite.Simple

data IndexedMail = IndexedMail Text UTCTime Text Text deriving (Eq, Show)
instance FromRow IndexedMail where
  fromRow = IndexedMail <$> field <*> field <*> field <*> field

mailSummary :: IndexedMail -> Value
mailSummary (IndexedMail ident received sender subject) =
  object ["reference" .= ident, "received_at" .= received, "sender" .= sender, "subject" .= subject]

initializeMail :: FilePath -> IO (Result ())
initializeMail path = do
  portal <- initializePortal path
  case portal of
    Left err -> pure (Left err)
    Right () -> openMail path $ \db -> withImmediateTransaction db $ do
      execute_ db "CREATE TABLE IF NOT EXISTS web_mail_inbox (user_id TEXT NOT NULL REFERENCES users(id) ON UPDATE CASCADE ON DELETE CASCADE, message_id TEXT NOT NULL, bucket TEXT NOT NULL, object_key TEXT NOT NULL, arrived TEXT NOT NULL, sender TEXT NOT NULL, subject TEXT NOT NULL, PRIMARY KEY(user_id,message_id)) WITHOUT ROWID"
      execute_ db "CREATE INDEX IF NOT EXISTS web_mail_arrived ON web_mail_inbox(arrived)"
      execute_ db "CREATE TABLE IF NOT EXISTS web_mail_sends (user_id TEXT NOT NULL REFERENCES users(id) ON UPDATE CASCADE ON DELETE CASCADE, action_id TEXT NOT NULL, created TEXT NOT NULL, day TEXT NOT NULL, PRIMARY KEY(user_id,action_id)) WITHOUT ROWID"
      initializeUsage db
      pure (Right ())

openMail :: FilePath -> (Connection -> IO (Result a)) -> IO (Result a)
openMail = withUserDatabase "mail_storage_unavailable"

accountMail :: AccountStore -> (Connection -> IO (Result a)) -> IO (Result a)
accountMail = withAccountDatabase "mail_storage_unavailable"

eligible :: Query
eligible = " FROM web_email_accounts a JOIN users u ON u.id=a.user_id WHERE NOT EXISTS (SELECT 1 FROM web_registrations r WHERE r.phone=u.phone AND r.verified_at IS NOT NULL AND r.status<>'active') "

indexMail :: FilePath -> Text -> UTCTime -> Notification -> IO (Result Int)
indexMail path domain now mail = openMail path $ \db -> withImmediateTransaction db $ do
  if mailTime mail <= expiry now then pure (Right 0) else do
    accounts <- recipientAccounts db "a.user_id" domain mail
    forM_ accounts $ \(Only ident) -> do
      execute db sql (ident :: Text, mailId mail, mailBucket mail, mailKey mail, mailTime mail, mailFrom mail, mailSubject mail)
      added <- changes db
      when (added > 0) (addUsage db ident Nothing (Usage "email_received" Nothing 0))
    pure (Right (length accounts))
  where sql = "INSERT INTO web_mail_inbox VALUES (?,?,?,?,?,?,?) ON CONFLICT(user_id,message_id) DO NOTHING"

recipientAccounts :: FromRow a => Connection -> Query -> Text -> Notification -> IO [a]
recipientAccounts db columns domain mail = concat <$> traverse lookupPrefix prefixes
  where
    prefixes = Set.toList (Set.fromList (recipientPrefixes domain mail))
    sql = "SELECT " <> columns <> eligible <> "AND a.prefix=?"
    lookupPrefix prefix = query db sql (Only prefix)

expiry :: UTCTime -> UTCTime
expiry = addUTCTime (-604800)

pruneMail :: FilePath -> UTCTime -> IO (Result ())
pruneMail path now = openMail path $ \db -> withImmediateTransaction db $ do
  let cutoff = expiry now
  execute db "DELETE FROM web_mail_inbox WHERE arrived<=?" (Only cutoff)
  execute db "DELETE FROM web_mail_sends WHERE created<=?" (Only cutoff)
  pure (Right ())

prefixQuery :: Query
prefixQuery = "SELECT a.prefix" <> eligible <> "AND u.id=?"

mailPrefix :: AccountStore -> IO (Result Text)
mailPrefix store = accountMail store $ \db -> do
  rows <- query db prefixQuery (Only (accountStoreId store))
  pure (one "mail_address_unavailable" (map fromOnly rows))

listMail :: AccountStore -> UTCTime -> IO (Result [IndexedMail])
listMail store now = accountMail store $ \db ->
  Right <$> query db sql (accountStoreId store, expiry now)
  where sql = "SELECT message_id,arrived,sender,subject FROM web_mail_inbox WHERE user_id=? AND arrived>? ORDER BY arrived DESC,message_id LIMIT 10"

mailObject :: AccountStore -> UTCTime -> Text -> IO (Result (Text, Text))
mailObject store now ref = accountMail store $ \db -> do
  rows <- query db sql (accountStoreId store, ref, expiry now)
  pure (one "mail_message_unavailable" rows)
  where sql = "SELECT bucket,object_key FROM web_mail_inbox WHERE user_id=? AND message_id=? AND arrived>?"

mailReserved :: AccountStore -> Text -> IO (Result Bool)
mailReserved store ident = accountMail store $ \db -> Right <$> hasMailReservation db (accountStoreId store) ident

hasMailReservation :: Connection -> Text -> Text -> IO Bool
hasMailReservation db user ident = fmap (not . null) (query db sql (user, ident) :: IO [Only Int])
  where sql = "SELECT 1 FROM web_mail_sends WHERE user_id=? AND action_id=?"

reserveMail :: AccountStore -> Int -> UTCTime -> Text -> IO (Result Text)
reserveMail store limit now ident = accountMail store $ \db -> withImmediateTransaction db $ do
  prefixes <- query db prefixQuery (Only user)
  existing <- hasMailReservation db user ident
  counts <- query db "SELECT count(*) FROM web_mail_sends WHERE user_id=? AND day=?" (user, day)
  case (one "mail_address_unavailable" (map fromOnly prefixes), existing, counts :: [Only Int]) of
    (Right prefix, False, [Only count]) | count < limit -> do
      execute db "INSERT INTO web_mail_sends VALUES (?,?,?,?)" (user, ident, now, day)
      addUsage db user Nothing (Usage "email_sent" Nothing 0)
      pure (Right prefix)
    (Left err, _, _) -> pure (Left err)
    (_, False, _) -> pure (Left (failure "mail_daily_limit"))
    _ -> pure (Left (failure "mail_already_submitted"))
  where
    user = accountStoreId store
    day = utctDay now

one :: Text -> [a] -> Result a
one code = maybe (Left (failure code)) Right . listToMaybe

-- Where to report a task the owner gave by phone: their verified email, if
-- any, and their registered phone.
taskContact :: AccountStore -> IO (Result (Maybe Text, Text))
taskContact store = accountMail store $ \db -> do
  rows <- query db sql (Only (accountStoreId store))
  pure (one "task_owner_unavailable" rows)
  where sql = "SELECT a.email, u.phone FROM users u LEFT JOIN web_email_accounts a ON a.user_id=u.id WHERE u.id=?"

taskOwner :: FilePath -> Text -> Notification -> IO (Result (Maybe (Text, Text, Text)))
taskOwner path domain mail = case mailAuthenticatedFrom mail of
  Nothing -> pure (Right Nothing)
  Just sender -> openMail path $ \db -> do
    rows <- recipientAccounts db "a.user_id,a.email,u.phone" domain mail
    let matched = [(ident, email, phone) | (ident, Just email, phone) <- rows, T.toCaseFold email == sender]
    pure (Right (onlyOwner matched))
  where
    onlyOwner [owner] = Just owner
    onlyOwner _ = Nothing
