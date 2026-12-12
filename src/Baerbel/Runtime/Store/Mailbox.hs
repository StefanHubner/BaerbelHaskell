module Baerbel.Runtime.Store.Mailbox (ensureAccountMailboxes, openAccountMailbox) where

import Baerbel.Core.Error (Result)
import Baerbel.Core.Mailbox (nameUsername)
import Baerbel.Runtime.Random (randomDigits)
import Baerbel.Runtime.Store.Database (Database, transact)
import Baerbel.Runtime.Store.Tables
import Control.Monad (filterM, replicateM)
import Data.Foldable (traverse_)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text.Encoding as T
import Database.Beam hiding (Database)
import Database.Beam.Backend.SQL.BeamExtensions (conflictingFields, onConflictDoNothing)
import Database.Beam.Postgres (Pg)
import qualified Database.Beam.Postgres.Full as Full

ensureAccountMailboxes :: Database -> IO (Result ())
ensureAccountMailboxes db = transact "portal_storage_unavailable" db (missing >>= traverse_ (`openMailbox` Nothing))
  where
    missing = runSelectReturningList (select (userId <$> filter_ (not_ . hasMailbox) (all_ (dbUsers schema))))
    hasMailbox user = exists_ (filter_ (\row -> mailboxUserId row ==. userId user) (all_ (dbWebEmailAccounts schema)))

openMailbox :: Text -> Maybe Text -> Pg ()
openMailbox user prefix = runInsert (Full.insert (dbWebEmailAccounts schema) row conflict)
  where
    row = insertExpressions [Mailbox (val_ user) (maybe default_ val_ prefix) (val_ Nothing) default_]
    conflict = Full.onConflict (conflictingFields mailboxUserId) onConflictDoNothing

openAccountMailbox :: Text -> Maybe Text -> Pg ()
openAccountMailbox user email = candidates >>= filterM unused >>= openMailbox user . listToMaybe >> saveEmail
  where
    names = runSelectReturningList (select (userName <$> filter_ (\row -> userId row ==. val_ user) (all_ (dbUsers schema))))
    digits = liftIO (replicateM 5 (T.decodeUtf8 <$> randomDigits 3))
    candidates = (\ns ds -> [address | name <- ns, Just address <- map (nameUsername name) ds]) <$> names <*> digits
    unused :: Text -> Pg Bool
    unused prefix = null <$> runSelectReturningList (select (mailboxUserId <$> filter_ (\row -> mailboxPrefix row ==. val_ prefix) (all_ (dbWebEmailAccounts schema))))
    saveEmail = runUpdate (update (dbWebEmailAccounts schema) (\row -> mailboxEmail row <-. val_ email) (\row -> mailboxUserId row ==. val_ user &&. isNothing_ (mailboxEmail row)))
