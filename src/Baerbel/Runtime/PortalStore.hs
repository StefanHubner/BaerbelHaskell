{-# LANGUAGE LambdaCase #-}
module Baerbel.Runtime.PortalStore where

import Baerbel.Core.Authorize (pkceChallenge)
import Baerbel.Core.Error (Result, failure)
import Baerbel.Core.Mail (emailAddress)
import Baerbel.Core.Portal
import Baerbel.Runtime.Storage (AccountStore(..), withUserDatabase)
import Control.Monad (filterM, when)
import Crypto.Random (getRandomBytes)
import Data.ByteArray (constEq)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Foldable (traverse_)
import Control.Applicative ((<|>))
import Data.Maybe (isJust, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Database.SQLite.Simple

data WebSession = WebSession {sessionPhone :: Text, sessionTime :: Int, sessionKey :: Text}
data CodeAttempt = CodeAttempt
  { attemptId :: Text, attemptKind :: Text, attemptBrowser :: Text, attemptCode :: Text, attemptTime :: Int }
data Mail = Mail
  { mailId :: Text, mailName :: Text, mailPhone :: Text, mailPlan :: Text, mailStatus :: Text, mailPrefix :: Maybe Text
  , mailEmail :: Maybe Text, mailNumber :: Maybe Text, mailAddress :: Maybe Text }

-- The emails a settled registration sends: the operator's notice and the customer's welcome.
data MailQueue = MailQueue {queueTable :: Query, queueName :: Text}

operatorMail, welcomeMail :: MailQueue
operatorMail = MailQueue "web_registration_mail" "operator"
welcomeMail = MailQueue "web_welcome_mail" "welcome"

newtype RegistrationRow = RegistrationRow {rowRegistration :: Registration}

instance FromRow RegistrationRow where
  fromRow = RegistrationRow <$> (Registration <$> field <*> field <*> field <*> field <*> field <*> field <*> field <*> field)

registrationColumns :: Query
registrationColumns = "SELECT r.id, r.name, r.phone, r.plan, r.email, r.status, r.user_id, p.prefix FROM web_registrations r LEFT JOIN web_pro_prefixes p ON p.registration=r.id "

openPortal :: FilePath -> (Connection -> IO (Result a)) -> IO (Result a)
openPortal = withUserDatabase "portal_storage_unavailable"

initializePortal :: FilePath -> IO (Result ())
initializePortal path = openPortal path $ \db -> withImmediateTransaction db $ do
  mapM_ (execute_ db) schema
  addColumn db "web_email_accounts" "prefix_chosen" "INTEGER NOT NULL DEFAULT 0"
  addColumn db "web_registrations" "email_verified_at" "INTEGER"
  addColumn db "web_sms_sends" "channel" "TEXT NOT NULL DEFAULT 'text'"
  missing <- query_ db "SELECT id FROM users WHERE id NOT IN (SELECT user_id FROM web_email_accounts)" :: IO [Only Text]
  executeMany db insertEmailAccount missing
  pure (Right ())
  where
    schema =
      [ "CREATE TABLE IF NOT EXISTS web_registrations (id TEXT PRIMARY KEY, name TEXT NOT NULL, phone TEXT NOT NULL, plan TEXT NOT NULL, email TEXT, status TEXT NOT NULL, user_id TEXT REFERENCES users(id), browser TEXT NOT NULL, created_at INTEGER NOT NULL, verified_at INTEGER)"
      , "CREATE UNIQUE INDEX IF NOT EXISTS web_verified_phone ON web_registrations(phone) WHERE verified_at IS NOT NULL"
      , "CREATE TABLE IF NOT EXISTS web_codes (id TEXT PRIMARY KEY, kind TEXT NOT NULL, browser TEXT NOT NULL, phone TEXT NOT NULL, verifier TEXT NOT NULL, expires INTEGER NOT NULL, attempts INTEGER NOT NULL)"
      , "CREATE TABLE IF NOT EXISTS web_sms_sends (phone TEXT NOT NULL, requester TEXT NOT NULL, sent_at INTEGER NOT NULL)"
      , "CREATE INDEX IF NOT EXISTS web_sms_time ON web_sms_sends(sent_at)"
      , "CREATE TABLE IF NOT EXISTS web_sessions (token TEXT PRIMARY KEY, phone TEXT NOT NULL, issued INTEGER NOT NULL, expires INTEGER NOT NULL)"
      , "CREATE TABLE IF NOT EXISTS web_oauth (state TEXT PRIMARY KEY, session TEXT NOT NULL, user_id TEXT NOT NULL REFERENCES users(id) ON DELETE CASCADE, service TEXT NOT NULL, verifier TEXT NOT NULL, expires INTEGER NOT NULL)"
      , "CREATE TABLE IF NOT EXISTS web_registration_mail (id TEXT PRIMARY KEY REFERENCES web_registrations(id), status TEXT NOT NULL)"
      , "CREATE TABLE IF NOT EXISTS web_email_accounts (user_id TEXT PRIMARY KEY REFERENCES users(id) ON UPDATE CASCADE ON DELETE CASCADE, prefix TEXT NOT NULL UNIQUE DEFAULT (lower(hex(randomblob(8)))), email TEXT) WITHOUT ROWID"
      , "CREATE TABLE IF NOT EXISTS web_phone_codes (user_id TEXT PRIMARY KEY REFERENCES users(id) ON UPDATE CASCADE ON DELETE CASCADE, session TEXT NOT NULL, phone TEXT, verifier TEXT, sent_at INTEGER NOT NULL, expires INTEGER NOT NULL, attempts INTEGER NOT NULL) WITHOUT ROWID"
      , "CREATE TABLE IF NOT EXISTS web_email_codes (user_id TEXT PRIMARY KEY REFERENCES web_email_accounts(user_id) ON UPDATE CASCADE ON DELETE CASCADE, session TEXT NOT NULL, email TEXT, verifier TEXT, sent_at INTEGER NOT NULL, expires INTEGER NOT NULL, attempts INTEGER NOT NULL) WITHOUT ROWID"
      , "CREATE TABLE IF NOT EXISTS web_signup_email_codes (registration TEXT PRIMARY KEY REFERENCES web_registrations(id) ON DELETE CASCADE, session TEXT NOT NULL, email TEXT, verifier TEXT, sent_at INTEGER NOT NULL, expires INTEGER NOT NULL, attempts INTEGER NOT NULL) WITHOUT ROWID"
      , "CREATE TABLE IF NOT EXISTS web_welcome_mail (id TEXT PRIMARY KEY REFERENCES web_registrations(id) ON DELETE CASCADE, status TEXT NOT NULL) WITHOUT ROWID"
      , "CREATE TABLE IF NOT EXISTS web_pro_prefixes (registration TEXT PRIMARY KEY REFERENCES web_registrations(id) ON DELETE CASCADE, prefix TEXT NOT NULL) WITHOUT ROWID"
      , "CREATE TABLE IF NOT EXISTS web_subscriptions (registration TEXT PRIMARY KEY REFERENCES web_registrations(id) ON DELETE CASCADE, subscription TEXT NOT NULL UNIQUE, setup_order TEXT NOT NULL, state TEXT NOT NULL, checked INTEGER NOT NULL) WITHOUT ROWID"
      ]

insertEmailAccount :: Query
insertEmailAccount = "INSERT INTO web_email_accounts (user_id) VALUES (?) ON CONFLICT(user_id) DO NOTHING"

unusedPrefix :: Connection -> Text -> IO Bool
unusedPrefix db prefix = null <$> (query db "SELECT 1 FROM web_email_accounts WHERE prefix=?" (Only prefix) :: IO [Only Int])

threeDigits :: IO Text
threeDigits = do
  bytes <- getRandomBytes 2 :: IO ByteString
  let number = foldl (\total byte -> total * 256 + fromIntegral byte) 0 (B.unpack bytes) `mod` (1000 :: Int)
  pure (T.justifyRight 3 '0' (T.pack (show number)))

-- Columns added after a table first shipped.
addColumn :: Connection -> Text -> Text -> Text -> IO ()
addColumn db table column definition = do
  present <- query db "SELECT 1 FROM pragma_table_info(?) WHERE name=?" (table, column) :: IO [Only Int]
  when (null present) (execute_ db (Query ("ALTER TABLE " <> table <> " ADD COLUMN " <> column <> " " <> definition)))

-- An account opens with the email its signup verified and a Bärbel address made from its name and three random
-- digits; a name without usable letters keeps the generated address.
openEmailAccount :: Connection -> Text -> Text -> IO ()
openEmailAccount db user ident = do
  names <- query db "SELECT name FROM users WHERE id=?" (Only user)
  digits <- mapM (const threeDigits) [1 .. 5 :: Int]
  free <- filterM (unusedPrefix db) [address | Only name <- names, Just address <- map (nameUsername name) digits]
  maybe (execute db insertEmailAccount (Only user)) (\prefix -> execute db "INSERT INTO web_email_accounts (user_id,prefix) VALUES (?,?) ON CONFLICT(user_id) DO NOTHING" (user, prefix)) (listToMaybe free)
  execute db "UPDATE web_email_accounts SET email=(SELECT email FROM web_registrations WHERE id=? AND email_verified_at IS NOT NULL) WHERE user_id=? AND email IS NULL" (ident, user)

registrationFor :: Connection -> Text -> IO (Maybe Registration)
registrationFor db ident = fmap rowRegistration . listToMaybe <$> query db (registrationColumns <> "WHERE id=?") (Only ident)

visibleRegistration :: FilePath -> Text -> Text -> Maybe WebSession -> IO (Result Registration)
visibleRegistration path ident browser session = openPortal path $ \db -> do
  rows <- query db (registrationColumns <> "WHERE id=? AND (browser=? OR (verified_at IS NOT NULL AND phone=?))") (ident, pkceChallenge browser, sessionPhone <$> session)
  pure (first "registration_not_found" (map rowRegistration rows))

loadSession :: FilePath -> Int -> Text -> IO (Result (Maybe WebSession))
loadSession path now token = openPortal path $ \db -> do
  rows <- query db "SELECT phone,issued,token FROM web_sessions WHERE token=? AND expires>?" (pkceChallenge token, now)
  pure (Right (toSession <$> listToMaybe rows))
  where toSession (phone, issued, key) = WebSession phone issued key

removeSession :: FilePath -> Text -> IO (Result ())
removeSession path token = openPortal path $ \db -> do
  execute db "DELETE FROM web_sessions WHERE token=?" (Only (pkceChallenge token))
  pure (Right ())

-- A Pro signup's chosen number prefix is kept beside it.
saveSignup :: Connection -> CodeAttempt -> Registration -> IO ()
saveSignup db attempt reg = do
  execute db sql values
  mapM_ (\prefix -> execute db "INSERT INTO web_pro_prefixes VALUES (?,?)" (registrationId reg, prefix)) (registrationPrefix reg)
  where
    sql = "INSERT INTO web_registrations(id,name,phone,plan,email,status,browser,created_at) VALUES (?,?,?,?,?,?,?,?)"
    values = (registrationId reg, registrationName reg, registrationPhone reg, registrationPlan reg, registrationEmail reg,
      registrationStatus reg, pkceChallenge (attemptBrowser attempt), attemptTime attempt)

-- The resend wait applies per channel, so a call can follow a text straight away; the requester limit counts both.
reserveCode :: FilePath -> Limits -> Text -> Text -> Text -> CodeAttempt -> Maybe Registration -> IO (Result Bool)
reserveCode path limits channel requester phone attempt signup = openPortal path $ \db -> withImmediateTransaction db $ do
  execute db "DELETE FROM web_sms_sends WHERE sent_at<=?" (Only cutoff)
  execute db "DELETE FROM web_codes WHERE expires<=?" (Only now)
  execute db "DELETE FROM web_sessions WHERE expires<=?" (Only now)
  execute db "DELETE FROM web_registrations WHERE verified_at IS NULL AND created_at<=? AND id NOT IN (SELECT id FROM web_codes)" (Only oldRegistration)
  phoneRows <- query db "SELECT 1 FROM web_sms_sends WHERE phone=? AND channel=? AND sent_at>?" (phone, channel, cooldown)
  requesterRows <- query db "SELECT count(*) FROM web_sms_sends WHERE requester=?" (Only requester)
  case (phoneRows :: [Only Int], requesterRows :: [Only Int]) of
    ([], [Only sends]) | sends < limitSendsPerWindow limits -> known db >>= \case
      True -> reserve db
      False -> pure (Left (failure "account_not_found"))
    _ -> pure (Left (failure "verification_rate_limited"))
  where
    now = attemptTime attempt
    cutoff = now - limitWindowSeconds limits
    cooldown = now - limitResendSeconds limits
    oldRegistration = now - limitSessionSeconds limits
    known db
      | attemptKind attempt == "signin" = accountEligible db phone
      | otherwise = pure True
    reserve db = do
      mapM_ (saveSignup db attempt) signup
      execute db "INSERT INTO web_sms_sends (phone,requester,sent_at,channel) VALUES (?,?,?,?)" (phone, requester, now, channel)
      execute db "INSERT INTO web_codes VALUES (?,?,?,?,?,?,0) ON CONFLICT(id) DO UPDATE SET verifier=excluded.verifier,expires=excluded.expires,attempts=0"
        (attemptId attempt, attemptKind attempt, pkceChallenge (attemptBrowser attempt), phone, attemptCode attempt, now + limitCodeSeconds limits)
      pure (Right True)

-- The phone a pending code was sent to, for the browser that asked for it.
codePhone :: FilePath -> Text -> Text -> Text -> IO (Result Text)
codePhone path ident kind browser = openPortal path $ \db -> do
  rows <- query db "SELECT phone FROM web_codes WHERE id=? AND kind=? AND browser=?" (ident, kind, pkceChallenge browser)
  pure (maybe (Left (failure "verification_invalid")) (Right . fromOnly) (listToMaybe rows))

accountEligible :: Connection -> Text -> IO Bool
accountEligible db phone = do
  rows <- query db "SELECT 1 FROM users WHERE phone=? UNION SELECT 1 FROM web_registrations WHERE phone=? AND verified_at IS NOT NULL"
    (phone, phone)
  pure (not (null (rows :: [Only Int])))

verifyCode :: FilePath -> Limits -> CodeAttempt -> Text -> IO (Result (Maybe Registration))
verifyCode path limits attempt token = openPortal path $ \db -> withImmediateTransaction db $ do
  rows <- query db "SELECT phone,verifier,attempts FROM web_codes WHERE id=? AND kind=? AND browser=? AND expires>?" filters
  case rows of
    [(phone, expected, tries)] | tries < limitAttempts limits -> check db phone expected
    _ -> pure bad
  where
    ident = attemptId attempt
    now = attemptTime attempt
    filters = (ident, attemptKind attempt, pkceChallenge (attemptBrowser attempt), now)
    bad = Left (failure "verification_invalid")
    check db phone expected
      | constEq (T.encodeUtf8 (attemptCode attempt)) (T.encodeUtf8 expected) = finish db phone
      | otherwise = execute db "UPDATE web_codes SET attempts=attempts+1 WHERE id=?" (Only ident) >> pure bad
    finish db phone = do
      execute db "DELETE FROM web_codes WHERE id=?" (Only ident)
      result <- if attemptKind attempt == "registration" then finalizeSignup db ident now else signIn db phone
      when (either (const False) (const True) result) $
        execute db "INSERT INTO web_sessions VALUES (?,?,?,?)" (pkceChallenge token, phone, now, now + limitSessionSeconds limits)
      pure result
    signIn db phone = do
      eligible <- accountEligible db phone
      pure (if eligible then Right Nothing else bad)

finalizeSignup :: Connection -> Text -> Int -> IO (Result (Maybe Registration))
finalizeSignup db ident now = do
  pending <- registrationFor db ident
  case pending of
    Just reg -> finalize reg
    Nothing -> pure (Left (failure "registration_not_found"))
  where
    finalize reg = do
      existing <- accountEligible db (registrationPhone reg)
      if existing then pure (Right Nothing) else settleRegistration db reg "awaiting_email" now

-- A registration's next status. Its final status brings the account and the operator email.
settleRegistration :: Connection -> Registration -> Text -> Int -> IO (Result (Maybe Registration))
settleRegistration db reg status now = do
  user <- activate status
  execute db "UPDATE web_registrations SET status=?,user_id=?,verified_at=COALESCE(verified_at,?) WHERE id=?" (status, user, now, ident)
  when (registrationSettled status) $ do
    execute db "INSERT INTO web_registration_mail VALUES (?,'pending')" (Only ident)
    execute db "INSERT INTO web_welcome_mail VALUES (?,'pending')" (Only ident)
  pure (Right (Just reg {registrationStatus = status, registrationUser = user}))
  where
    ident = registrationId reg
    -- A paid Pro account exists at once, with its address; calls reach it once its number is activated.
    activate :: Text -> IO (Maybe Text)
    activate "active" = create "Standard"
    activate "pending_provisioning" = create "Pro"
    activate _ = pure Nothing
    create :: Text -> IO (Maybe Text)
    create kind = do
      let user = portalUser ident
      execute db "INSERT INTO users(id,user_type,name,phone,pin_hash) VALUES (?,?,?,?,'') ON CONFLICT(id) DO NOTHING" (user, kind, registrationName reg, registrationPhone reg)
      openEmailAccount db user ident
      pure (Just user)

newtype PaymentRow = PaymentRow (Registration, Maybe Payment)

instance FromRow PaymentRow where
  fromRow = do
    RegistrationRow reg <- fromRow
    payment <- (\subscription order checked -> Payment <$> subscription <*> order <*> checked) <$> field <*> field <*> field
    pure (PaymentRow (reg, payment))

-- The signed-in phone's verified registration and the subscription paying for it, if any.
paymentFor :: FilePath -> WebSession -> IO (Result (Registration, Maybe Payment))
paymentFor path session = openPortal path $ \db -> do
  rows <- query db sql (Only (sessionPhone session))
  pure (first "registration_not_found" [row | PaymentRow row <- rows])
  where
    sql = "SELECT r.id,r.name,r.phone,r.plan,r.email,r.status,r.user_id,p.prefix,s.subscription,s.setup_order,s.checked FROM web_registrations r LEFT JOIN web_pro_prefixes p ON p.registration=r.id LEFT JOIN web_subscriptions s ON s.registration=r.id WHERE r.phone=? AND r.verified_at IS NOT NULL"

-- Remove a portal signup and its account, with everything that cascades from it, so the phone can register again.
-- A Pro account's line stays, free for the next Pro account.
deleteRegistration :: FilePath -> Registration -> IO (Result ())
deleteRegistration path reg = openPortal path $ \db -> withImmediateTransaction db $ do
  execute db "DELETE FROM web_registration_mail WHERE id=?" (Only (registrationId reg))
  execute db "DELETE FROM web_registrations WHERE id=?" (Only (registrationId reg))
  execute db "DELETE FROM users WHERE id=?" (Only (portalUser (registrationId reg)))
  execute db "DELETE FROM web_sessions WHERE phone=?" (Only (registrationPhone reg))
  execute db "DELETE FROM web_codes WHERE phone=?" (Only (registrationPhone reg))
  pure (Right ())

enterpriseAccount :: FilePath -> Text -> IO (Result Bool)
enterpriseAccount path user = openPortal path $ \db -> do
  rows <- query db "SELECT 1 FROM enterprise_accounts WHERE user_id=?" (Only user)
  pure (Right (not (null (rows :: [Only Int]))))

-- A new subscription replaces one whose setup order can no longer be paid.
saveSubscription :: FilePath -> Text -> Text -> Text -> Int -> IO (Result ())
saveSubscription path registration subscription order now = openPortal path $ \db -> do
  execute db sql (registration, subscription, order, now)
  pure (Right ())
  where
    sql = "INSERT INTO web_subscriptions VALUES (?,?,?,'pending',?) ON CONFLICT(registration) DO UPDATE SET subscription=excluded.subscription,setup_order=excluded.setup_order,state='pending',checked=excluded.checked"

-- Record Revolut's state for a subscription. An active one settles a registration awaiting payment.
-- Returns the registration status, or Nothing for a subscription the portal did not create.
confirmSubscription :: FilePath -> Text -> Text -> Int -> IO (Result (Maybe Text))
confirmSubscription path subscription state now = openPortal path $ \db -> withImmediateTransaction db $ do
  execute db "UPDATE web_subscriptions SET state=?,checked=? WHERE subscription=?" (state, now, subscription)
  rows <- query db (registrationColumns <> "WHERE id=(SELECT registration FROM web_subscriptions WHERE subscription=?)") (Only subscription)
  case map rowRegistration rows of
    [reg] | state == "active" && registrationStatus reg == "awaiting_payment" ->
      fmap (fmap registrationStatus) <$> settleRegistration db reg (registrationOutcome reg) now
    [reg] -> pure (Right (Just (registrationStatus reg)))
    _ -> pure (Right Nothing)

accountView :: FilePath -> Text -> Maybe Text -> IO (Result AccountView)
accountView path phone domain = openPortal path $ \db -> withTransaction db $ do
  active <- query db sql (Only phone)
  pending <- query db (registrationColumns <> "WHERE phone=? AND verified_at IS NOT NULL") (Only phone)
  mailbox <- query db "SELECT a.prefix, a.prefix_chosen, a.email FROM web_email_accounts a JOIN web_registrations r ON r.user_id=a.user_id WHERE r.phone=? AND r.verified_at IS NOT NULL" (Only phone)
  pure (view active (map rowRegistration pending) mailbox)
  where
    sql = "SELECT u.name,u.phone,CASE WHEN e.user_id IS NULL THEN u.user_type ELSE 'Enterprise' END,COALESCE(a.email,r.email),s.sip_number,a.email IS NOT NULL,a.prefix,COALESCE(a.prefix_chosen,0),COALESCE((SELECT value FROM user_settings us WHERE us.user_id=u.id AND us.name='OPENAI_LIVE_VOICE'),''),COALESCE((SELECT value FROM user_settings ul WHERE ul.user_id=u.id AND ul.name='PHONE_ASSISTANT_DEFAULT_LANGUAGE'),'') FROM users u LEFT JOIN enterprise_accounts e ON e.user_id=u.id LEFT JOIN user_sip_accounts s ON s.user_id=u.id LEFT JOIN web_registrations r ON r.phone=u.phone AND r.verified_at IS NOT NULL LEFT JOIN web_email_accounts a ON a.user_id=u.id WHERE u.phone=? AND (r.status IS NULL OR r.status='active')"
    view [(name, mobile, plan, email, number, verified, prefix, chosen, voice, language)] _ _ =
      let address = emailAddress <$> domain <*> prefix
      in Right (AccountView name mobile plan email "active" number verified address chosen voice language Nothing)
    view [] [reg] mailbox = Right (AccountView (registrationName reg) phone (registrationPlan reg) (confirmed mailbox <|> registrationEmail reg)
      (registrationStatus reg) Nothing (isJust (confirmed mailbox)) (pendingAddress mailbox) (or [chosen | (_, chosen, _) <- mailbox]) "" ""
      (registrationPrefix reg))
    view _ _ _ = Left (failure "account_not_found")
    pendingAddress mailbox = listToMaybe [emailAddress name prefix | Just name <- [domain], (prefix, _, _) <- mailbox :: [(Text, Bool, Maybe Text)]]
    confirmed mailbox = listToMaybe [email | (_, _, Just email) <- mailbox :: [(Text, Bool, Maybe Text)]]

setUserSetting :: AccountStore -> Text -> Text -> IO (Result ())
setUserSetting store name value = openPortal (accountStorePath store) $ \db -> withImmediateTransaction db $ do
  execute db "INSERT INTO user_settings(user_id,name,value) VALUES(?,?,?) ON CONFLICT(user_id,name) DO UPDATE SET value=excluded.value" (accountStoreId store, name, value)
  pure (Right ())

withEmailAccount :: FilePath -> WebSession -> (Connection -> Text -> IO (Result a)) -> IO (Result a)
withEmailAccount path session action = openPortal path $ \db -> withImmediateTransaction db $ do
  rows <- query db sql (Only (sessionPhone session))
  case rows of
    [Only user] -> action db user
    _ -> pure (Left (failure "account_not_active"))
  -- A paid Pro account waiting for its number already has its addresses.
  where sql = "SELECT id FROM users u WHERE phone=? AND EXISTS (SELECT 1 FROM web_email_accounts a WHERE a.user_id=u.id)"

activeUserQuery :: Query
activeUserQuery = "SELECT id FROM users u WHERE phone=? AND NOT EXISTS (SELECT 1 FROM web_registrations r WHERE r.phone=u.phone AND r.status='pending_provisioning')"

activeAccountFor :: FilePath -> WebSession -> IO (Result AccountStore)
activeAccountFor path session = openPortal path $ \db -> do
  rows <- query db activeUserQuery (Only (sessionPhone session))
  pure (AccountStore path <$> first "account_not_active" (map fromOnly rows))

chooseEmailUsername :: FilePath -> WebSession -> Text -> IO (Result Text)
chooseEmailUsername path session username = withEmailAccount path session $ \db user -> do
  chosen <- query db "SELECT prefix_chosen FROM web_email_accounts WHERE user_id=?" (Only user)
  case chosen of
    [Only False] -> do
      execute db claim (username, user, username, user)
      updated <- changes db
      pure (if updated == 1 then Right username else Left (failure "email_username_taken"))
    _ -> pure (Left (failure "email_username_already_set"))
  where
    claim = "UPDATE web_email_accounts SET prefix=?,prefix_chosen=1 WHERE user_id=? AND NOT EXISTS (SELECT 1 FROM web_email_accounts WHERE prefix=? COLLATE NOCASE AND user_id<>?)"

-- An emailed code for one owner, an account or a signup, bound to the browser session.
data CodeTable = CodeTable {codeTable :: Query, codeOwner :: Query}

accountCodes, signupCodes :: CodeTable
accountCodes = CodeTable "web_email_codes" "user_id"
signupCodes = CodeTable "web_signup_email_codes" "registration"

reserveIn :: CodeTable -> Limits -> WebSession -> Int -> Text -> Text -> Connection -> Text -> IO (Result ())
reserveIn codes limits session now email verifier db owner = do
  execute db ("DELETE FROM " <> table <> " WHERE expires<=? AND sent_at<=?") (now, cutoff)
  execute db sql (owner, sessionKey session, email, verifier, now, expires, cutoff)
  changed <- changes db
  pure (if changed == 1 then Right () else Left (failure "verification_rate_limited"))
  where
    table = codeTable codes
    cutoff = now - limitResendSeconds limits
    expires = now + limitCodeSeconds limits
    sql = "INSERT INTO " <> table <> " VALUES (?,?,?,?,?,?,0) ON CONFLICT(" <> codeOwner codes <> ") DO UPDATE SET session=excluded.session,email=excluded.email,verifier=excluded.verifier,sent_at=excluded.sent_at,expires=excluded.expires,attempts=0 WHERE " <> table <> ".sent_at<=?"

-- A matching code is spent and runs the owner's confirmation; a wrong one counts against the limit.
verifyIn :: CodeTable -> Limits -> WebSession -> Int -> Text -> (Text -> IO (Result a)) -> Connection -> Text -> IO (Result a)
verifyIn codes limits session now code confirm db owner = do
  rows <- query db sql (owner, sessionKey session, now, limitAttempts limits)
  case rows of
    [(email, verifier)] | T.encodeUtf8 verifier `constEq` expected -> spend >> confirm email
    [_] -> execute db ("UPDATE " <> table <> " SET attempts=attempts+1 WHERE " <> key <> "=?") (Only owner) >> pure rejected
    _ -> pure rejected
  where
    table = codeTable codes
    key = codeOwner codes
    sql = "SELECT email,verifier FROM " <> table <> " WHERE " <> key <> "=? AND session=? AND expires>? AND attempts<?"
    expected = T.encodeUtf8 (codeDigest (sessionKey session) code)
    rejected = Left (failure "verification_invalid")
    spend = execute db ("UPDATE " <> table <> " SET email=NULL,verifier=NULL,expires=0 WHERE " <> key <> "=?") (Only owner)

reserveEmailCode :: FilePath -> Limits -> WebSession -> Int -> Text -> Text -> IO (Result ())
reserveEmailCode path limits session now email verifier = withEmailAccount path session (reserveIn accountCodes limits session now email verifier)

verifyEmailCode :: FilePath -> Limits -> WebSession -> Int -> Text -> IO (Result Text)
verifyEmailCode path limits session now code = withEmailAccount path session $ \db user ->
  verifyIn accountCodes limits session now code (confirm db user) db user
  where
    confirm db user email = do
      execute db "UPDATE web_email_accounts SET email=? WHERE user_id=?" (email, user)
      pure (Right email)

-- The signed-in phone's registration while it waits for its email to be verified.
withSignup :: FilePath -> WebSession -> (Connection -> Registration -> IO (Result a)) -> IO (Result a)
withSignup path session action = openPortal path $ \db -> withImmediateTransaction db $ do
  rows <- query db (registrationColumns <> "WHERE phone=? AND verified_at IS NOT NULL AND status='awaiting_email'") (Only (sessionPhone session))
  case map rowRegistration rows of
    [reg] -> action db reg
    _ -> pure (Left (failure "email_not_required"))

-- The signup's address is saved with each code that goes out to it.
reserveSignupEmailCode :: FilePath -> Limits -> WebSession -> Int -> Text -> Text -> IO (Result Text)
reserveSignupEmailCode path limits session now email verifier = withSignup path session $ \db reg -> do
  reserved <- reserveIn signupCodes limits session now email verifier db (registrationId reg)
  traverse_ (const (execute db "UPDATE web_registrations SET email=? WHERE id=?" (email, registrationId reg))) reserved
  pure (email <$ reserved)

-- Returns the registration's next status, awaiting payment.
verifySignupEmailCode :: FilePath -> Limits -> WebSession -> Int -> Text -> IO (Result Text)
verifySignupEmailCode path limits session now code = withSignup path session $ \db reg ->
  verifyIn signupCodes limits session now code (confirm db reg) db (registrationId reg)
  where
    confirm db reg email = do
      execute db "UPDATE web_registrations SET email=?,email_verified_at=? WHERE id=?" (email, now, registrationId reg)
      fmap (maybe (registrationStatus reg) registrationStatus) <$> settleRegistration db reg "awaiting_payment" now

withActiveUser :: FilePath -> WebSession -> (Connection -> Text -> IO (Result a)) -> IO (Result a)
withActiveUser path session action = openPortal path $ \db -> withImmediateTransaction db $ do
  rows <- query db activeUserQuery (Only (sessionPhone session))
  case rows of
    [Only user] -> action db user
    _ -> pure (Left (failure "account_not_active"))

-- A new registered phone is reserved for this session; nothing changes until
-- the SMS code sent to that new number comes back (verifyPhoneCode). Accounts
-- with their own number are excluded: their mobile is rendered into the
-- Asterisk dialplan, so a change there goes through the installer.
reservePhoneCode :: FilePath -> Limits -> WebSession -> Int -> Text -> Text -> IO (Result ())
reservePhoneCode path limits session now phone verifier = withActiveUser path session $ \db user -> do
  taken <- accountEligible db phone
  recent <- query db "SELECT 1 FROM web_sms_sends WHERE phone=? AND sent_at>?" (phone, cutoff) :: IO [Only Int]
  dedicated <- query db "SELECT 1 FROM pro_sip_accounts WHERE user_id=?" (Only user) :: IO [Only Int]
  if not (null dedicated) then pure (Left (failure "phone_change_unavailable"))
  else if taken then pure (Left (failure "phone_in_use")) else if not (null recent) then pure limited else do
    execute db sql (user, sessionKey session, phone, verifier, now, expires, cutoff)
    changed <- changes db
    when (changed == 1) (execute db "INSERT INTO web_sms_sends (phone,requester,sent_at) VALUES (?,?,?)" (phone, user, now))
    pure (if changed == 1 then Right () else limited)
  where
    cutoff = now - limitResendSeconds limits
    expires = now + limitCodeSeconds limits
    limited = Left (failure "verification_rate_limited")
    sql = "INSERT INTO web_phone_codes VALUES (?,?,?,?,?,?,0) ON CONFLICT(user_id) DO UPDATE SET session=excluded.session,phone=excluded.phone,verifier=excluded.verifier,sent_at=excluded.sent_at,expires=excluded.expires,attempts=0 WHERE web_phone_codes.sent_at<=?"

-- On the right code the account, its registration and its signed-in sessions
-- all move to the new number in one transaction.
verifyPhoneCode :: FilePath -> Limits -> WebSession -> Int -> Text -> IO (Result Text)
verifyPhoneCode path limits session now code = withActiveUser path session $ \db user -> do
  rows <- query db sql (user, sessionKey session, now, limitAttempts limits)
  case rows of
    [(phone, verifier)] | T.encodeUtf8 verifier `constEq` expected -> confirm db user phone
    [_] -> execute db "UPDATE web_phone_codes SET attempts=attempts+1 WHERE user_id=?" (Only user) >> pure rejected
    _ -> pure rejected
  where
    sql = "SELECT phone,verifier FROM web_phone_codes WHERE user_id=? AND session=? AND expires>? AND attempts<? AND phone IS NOT NULL"
    expected = T.encodeUtf8 (codeDigest (sessionKey session) code)
    rejected = Left (failure "verification_invalid")
    old = sessionPhone session
    confirm db user phone = do
      taken <- accountEligible db phone
      if taken then pure (Left (failure "phone_in_use")) else do
        execute db "UPDATE users SET phone=? WHERE id=?" (phone, user)
        execute db "UPDATE web_registrations SET phone=? WHERE phone=?" (phone, old)
        execute db "UPDATE web_sessions SET phone=? WHERE phone=?" (phone, old)
        execute db "DELETE FROM web_phone_codes WHERE user_id=?" (Only user)
        pure (Right phone)

enterpriseUserFor :: FilePath -> WebSession -> IO (Result (Text, Text))
enterpriseUserFor path session = openPortal path $ \db -> do
  rows <- query db "SELECT id,pin_hash FROM users u JOIN enterprise_accounts e ON e.user_id=u.id WHERE phone=? AND NOT EXISTS (SELECT 1 FROM web_registrations r WHERE r.phone=u.phone AND r.status='pending_provisioning')" (Only (sessionPhone session))
  pure (first "enterprise_required" rows)

stagePro :: FilePath -> Text -> Text -> Text -> Text -> IO (Result ())
stagePro path ident did username password = openPortal path $ \db -> withImmediateTransaction db $ do
  pending <- registrationFor db ident
  case pending of
    Just reg | registrationStatus reg == "pending_provisioning" -> available db reg
    _ -> pure (Left (failure "pro_registration_not_pending"))
  where
    user = portalUser ident
    -- The shared line and another account's line are not available.
    available db reg = do
      used <- query db "SELECT 1 FROM shared_sip_accounts WHERE number=? UNION ALL SELECT 1 FROM pro_sip_accounts WHERE number=? AND user_id<>?" (did, did, user)
      case used :: [Only Int] of
        [] -> stage db reg
        _ -> pure (Left (failure "sip_number_in_use"))
    stage db reg = do
      execute db "INSERT INTO users(id,user_type,name,phone,pin_hash) VALUES (?,'Pro',?,?,'') ON CONFLICT(id) DO NOTHING" (user, registrationName reg, registrationPhone reg)
      execute db "INSERT INTO sip_accounts VALUES (?,?,?) ON CONFLICT(number) DO UPDATE SET username=excluded.username,password=excluded.password" (did, username, password)
      execute db "INSERT INTO pro_sip_accounts VALUES (?,?) ON CONFLICT(user_id) DO UPDATE SET number=excluded.number" (user, did)
      pure (Right ())

activatePro :: FilePath -> Text -> IO (Result ())
activatePro path ident = openPortal path $ \db -> withImmediateTransaction db $ do
  rows <- query db "SELECT u.id FROM web_registrations r JOIN users u ON u.phone=r.phone JOIN pro_sip_accounts s ON s.user_id=u.id WHERE r.id=? AND r.status IN ('pending_provisioning','active') AND r.plan='Pro' AND u.user_type='Pro'" (Only ident)
  case rows of
    [Only user] -> do
      execute db "UPDATE web_registrations SET status='active',user_id=? WHERE id=?" (user :: Text, ident)
      openEmailAccount db user ident
      pure (Right ())
    _ -> pure (Left (failure "pro_registration_has_no_dedicated_number"))

saveOAuth :: FilePath -> Text -> WebSession -> Text -> Text -> Text -> Int -> IO (Result ())
saveOAuth path state session user service verifier expires = openPortal path $ \db -> withImmediateTransaction db $ do
  execute db "DELETE FROM web_oauth WHERE session=? AND service=?" (sessionKey session, service)
  execute db "INSERT INTO web_oauth VALUES (?,?,?,?,?,?)" (pkceChallenge state, sessionKey session, user, service, verifier, expires)
  pure (Right ())

takeOAuth :: FilePath -> Text -> WebSession -> Text -> Int -> IO (Result (Text, Text))
takeOAuth path state session user now = openPortal path $ \db -> withImmediateTransaction db $ do
  let key = pkceChallenge state
  execute db "DELETE FROM web_oauth WHERE expires<=?" (Only now)
  rows <- query db "SELECT service,verifier FROM web_oauth WHERE state=? AND session=? AND user_id=?" (key, sessionKey session, user)
  execute db "DELETE FROM web_oauth WHERE state=? AND session=?" (key, sessionKey session)
  pure (first "oauth_attempt_expired" rows)

claimMail :: FilePath -> MailQueue -> IO (Result (Maybe Mail))
claimMail path queue = openPortal path $ \db -> withImmediateTransaction db $ do
  rows <- query_ db sql
  let mail = makeMail <$> listToMaybe rows
      mark item = execute db ("UPDATE " <> queueTable queue <> " SET status='submitting' WHERE id=?") (Only (mailId item))
  mapM_ mark mail
  pure (Right mail)
  where
    makeMail (ident, name, phone, plan, status, prefix, email, number, address) = Mail ident name phone plan status prefix email number address
    sql = "SELECT r.id,r.name,r.phone,r.plan,r.status,p.prefix,r.email,(SELECT s.sip_number FROM user_sip_accounts s WHERE s.user_id=r.user_id),"
      <> "(SELECT a.prefix FROM web_email_accounts a WHERE a.user_id=r.user_id) FROM " <> queueTable queue
      <> " m JOIN web_registrations r ON r.id=m.id LEFT JOIN web_pro_prefixes p ON p.registration=r.id WHERE m.status='pending' ORDER BY r.verified_at LIMIT 1"

finishMail :: FilePath -> MailQueue -> Text -> Text -> IO (Result ())
finishMail path queue ident status = openPortal path $ \db -> do
  execute db ("UPDATE " <> queueTable queue <> " SET status=? WHERE id=?") (status, ident)
  pure (Right ())

first :: Text -> [a] -> Result a
first code = maybe (Left (failure code)) Right . listToMaybe
