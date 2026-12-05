{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
module Baerbel.Runtime.Store.Portal where

import Baerbel.Core.Authorize (pkceChallenge)
import Baerbel.Core.Error (Result, failure)
import Baerbel.Core.Mail (emailAddress)
import Baerbel.Core.Portal hiding (Signup(..))
import Baerbel.Runtime.Store.Database (AccountStore(..), Database, transact)
import Baerbel.Runtime.Store.Tables
import Control.Applicative ((<|>))
import Control.Monad (filterM, join, when)
import Control.Monad.IO.Class (liftIO)
import Crypto.Random (getRandomBytes)
import Data.ByteArray (constEq)
import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.Foldable (traverse_)
import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import Database.Beam
    ( DatabaseEntity, Identity, Q, QBaseScope, QExpr, QGenExpr, TableEntity, (&&.), (/=.), (<-.), (<.), (<=.), (==.), (>.), (||.)
    , aggregate_, all_, allFromView_, asc_, countAll_, current_, default_, delete, exists_, filter_, fromMaybe_, guard_, in_, insert
    , insertExpressions, insertValues, isJust_, isNothing_, join_, just_, leftJoin_, limit_, lower_, not_, orderBy_, runDelete
    , runInsert, runSelectReturningList, runSelectReturningOne, runUpdate, select, update, val_ )
import Database.Beam.Backend.SQL.BeamExtensions (conflictingFields, onConflictDoNothing, onConflictUpdateSet, onConflictUpdateSetWhere)
import Database.Beam.Postgres (Pg, Postgres)
import Database.Beam.Postgres.Full (insertReturning, onConflict, runPgInsertReturningList, runPgUpdateReturningList, updateReturning)
import qualified Database.Beam.Postgres.Full as Full

data WebSession = WebSession {sessionPhone :: Text, sessionTime :: Int, sessionKey :: Text}
data CodeAttempt = CodeAttempt
  { attemptId :: Text, attemptKind :: Text, attemptBrowser :: Text, attemptCode :: Text, attemptTime :: Int }
data Mail = Mail
  { mailId :: Text, mailName :: Text, mailPhone :: Text, mailPlan :: Text, mailStatus :: Text, mailPrefix :: Maybe Text
  , mailEmail :: Maybe Text, mailNumber :: Maybe Text, mailAddress :: Maybe Text }

-- The emails a settled registration sends: the operator's notice and the customer's welcome.
data MailQueue = MailQueue {queueTable :: DatabaseEntity Postgres Schema (TableEntity QueuedT), queueName :: Text}

operatorMail, welcomeMail :: MailQueue
operatorMail = MailQueue (dbWebRegistrationMail schema) "operator"
welcomeMail = MailQueue (dbWebWelcomeMail schema) "welcome"

-- An emailed code for one owner, an account or a signup, bound to the browser session.
type CodeTable = DatabaseEntity Postgres Schema (TableEntity ConfirmT)

accountCodes, signupCodes :: CodeTable
accountCodes = dbWebEmailCodes schema
signupCodes = dbWebSignupEmailCodes schema

openPortal :: Database -> Pg (Result a) -> IO (Result a)
openPortal database = fmap join . transact "portal_storage_unavailable" database

seconds :: Int -> QGenExpr ctxt Postgres s Int64
seconds = val_ . fromIntegral

-- Signups that pass the filter, each with a Pro signup's chosen number prefix.
registrations :: (SignupT (QExpr Postgres s) -> QExpr Postgres s Bool) -> Q Postgres Schema s (SignupT (QExpr Postgres s), QExpr Postgres s (Maybe Text))
registrations wanted = do
  signup <- filter_ wanted (all_ (dbWebRegistrations schema))
  chosen <- leftJoin_ (all_ (dbWebProPrefixes schema)) (\row -> chosenRegistration row ==. signupId signup)
  pure (signup, chosenPrefix chosen)

registrationsWhere :: (SignupT (QExpr Postgres QBaseScope) -> QExpr Postgres QBaseScope Bool) -> Pg [Registration]
registrationsWhere wanted = map registrationRow <$> runSelectReturningList (select (registrations wanted))

registrationRow :: (SignupT Identity, Maybe Text) -> Registration
registrationRow (row, prefix) = Registration (signupId row) (signupName row) (signupPhone row) (signupPlan row) (signupEmail row)
  (signupStatus row) (signupUserId row) prefix

-- Every account has a mailbox; an account made outside the portal gets its own when the portal starts.
initializePortal :: Database -> IO (Result ())
initializePortal database = openPortal database $ do
  missing <- runSelectReturningList (select (userId <$> filter_ (not_ . hasMailbox) (all_ (dbUsers schema))))
  Right () <$ traverse_ (`openMailbox` Nothing) missing
  where hasMailbox user = exists_ (filter_ (\row -> mailboxUserId row ==. userId user) (all_ (dbWebEmailAccounts schema)))

-- A mailbox with the given address, or a generated one.
openMailbox :: Text -> Maybe Text -> Pg ()
openMailbox user prefix = runInsert (Full.insert (dbWebEmailAccounts schema) row (onConflict (conflictingFields mailboxUserId) onConflictDoNothing))
  where row = insertExpressions [Mailbox (val_ user) (maybe default_ val_ prefix) (val_ Nothing) default_]

unusedPrefix :: Text -> Pg Bool
unusedPrefix prefix = null <$> runSelectReturningList (select (mailboxUserId <$> filter_ (\row -> mailboxPrefix row ==. val_ prefix) (all_ (dbWebEmailAccounts schema))))

threeDigits :: IO Text
threeDigits = do
  bytes <- getRandomBytes 2 :: IO ByteString
  let number = foldl (\total byte -> total * 256 + fromIntegral byte) 0 (B.unpack bytes) `mod` (1000 :: Int)
  pure (T.justifyRight 3 '0' (T.pack (show number)))

-- An account opens with the email its signup verified and a Bärbel address made from its name and three random
-- digits; a name without usable letters keeps the generated address.
openEmailAccount :: Text -> Text -> Pg ()
openEmailAccount user ident = do
  names <- runSelectReturningList (select (userName <$> filter_ (\row -> userId row ==. val_ user) (all_ (dbUsers schema))))
  digits <- liftIO (mapM (const threeDigits) [1 .. 5 :: Int])
  free <- filterM unusedPrefix [address | name <- names, Just address <- map (nameUsername name) digits]
  openMailbox user (listToMaybe free)
  email <- runSelectReturningOne (select (signupEmail <$> filter_ confirmed (all_ (dbWebRegistrations schema))))
  runUpdate (update (dbWebEmailAccounts schema) (\row -> mailboxEmail row <-. val_ (join email)) (\row -> mailboxUserId row ==. val_ user &&. isNothing_ (mailboxEmail row)))
  where confirmed row = signupId row ==. val_ ident &&. isJust_ (signupEmailVerifiedAt row)

registrationFor :: Text -> Pg (Maybe Registration)
registrationFor ident = listToMaybe <$> registrationsWhere (\row -> signupId row ==. val_ ident)

visibleRegistration :: Database -> Text -> Text -> Maybe WebSession -> IO (Result Registration)
visibleRegistration database ident browser session = openPortal database $
  first "registration_not_found" <$> registrationsWhere (\row -> signupId row ==. val_ ident &&. (signupBrowser row ==. val_ (pkceChallenge browser) ||. signedIn row))
  where signedIn row = maybe (val_ False) (\current -> verified row &&. signupPhone row ==. val_ (sessionPhone current)) session

loadSession :: Database -> Int -> Text -> IO (Result (Maybe WebSession))
loadSession database now token = openPortal database $ do
  found <- runSelectReturningOne (select (filter_ (\row -> loginToken row ==. val_ (pkceChallenge token) &&. loginExpires row >. seconds now) (all_ (dbWebSessions schema))))
  pure (Right ((\row -> WebSession (loginPhone row) (fromIntegral (loginIssued row)) (loginToken row)) <$> found))

removeSession :: Database -> Text -> IO (Result ())
removeSession database token = openPortal database $
  Right <$> runDelete (delete (dbWebSessions schema) (\row -> loginToken row ==. val_ (pkceChallenge token)))

-- A Pro signup's chosen number prefix is kept beside it.
saveSignup :: CodeAttempt -> Registration -> Pg ()
saveSignup attempt reg = do
  runInsert (insert (dbWebRegistrations schema) (insertValues [row]))
  traverse_ (\prefix -> runInsert (insert (dbWebProPrefixes schema) (insertValues [Chosen (registrationId reg) prefix]))) (registrationPrefix reg)
  where
    row = SignupRow (registrationId reg) (registrationName reg) (registrationPhone reg) (registrationPlan reg) (registrationEmail reg)
      (registrationStatus reg) Nothing (pkceChallenge (attemptBrowser attempt)) (fromIntegral (attemptTime attempt)) Nothing Nothing

-- One text or call sent to a phone.
recordSend :: Text -> Text -> Int -> Text -> Pg ()
recordSend phone requester now channel =
  runInsert (insert (dbWebSmsSends schema) (insertExpressions [Sent default_ (val_ phone) (val_ requester) (seconds now) (val_ channel)]))

-- The resend wait applies per channel, so a call can follow a text straight away; the requester limit counts both.
reserveCode :: Database -> Limits -> Text -> Text -> Text -> CodeAttempt -> Maybe Registration -> IO (Result Bool)
reserveCode database limits channel requester phone attempt signup = openPortal database $ do
  runDelete (delete (dbWebSmsSends schema) (\row -> sentSentAt row <=. seconds (now - limitWindowSeconds limits)))
  runDelete (delete (dbWebCodes schema) (\row -> pendingExpires row <=. seconds now))
  runDelete (delete (dbWebSessions schema) (\row -> loginExpires row <=. seconds now))
  runDelete (delete (dbWebRegistrations schema) abandoned)
  recent <- runSelectReturningList (select (limit_ 1 (sentId <$> filter_ waiting (all_ (dbWebSmsSends schema)))))
  sends <- runSelectReturningOne (select (aggregate_ (const countAll_) (filter_ (\row -> sentRequester row ==. val_ requester) (all_ (dbWebSmsSends schema)))))
  case (recent, sends :: Maybe Int64) of
    ([], Just count) | fromIntegral count < limitSendsPerWindow limits -> known >>= \case
      True -> reserve
      False -> pure (Left (failure "account_not_found"))
    _ -> pure (Left (failure "verification_rate_limited"))
  where
    now = attemptTime attempt
    waiting row = sentPhone row ==. val_ phone &&. sentChannel row ==. val_ channel &&. sentSentAt row >. seconds (now - limitResendSeconds limits)
    abandoned row = isNothing_ (signupVerifiedAt row) &&. signupCreatedAt row <=. seconds (now - limitSessionSeconds limits)
      &&. not_ (exists_ (filter_ (\sent -> pendingId sent ==. signupId row) (all_ (dbWebCodes schema))))
    known
      | attemptKind attempt == "signin" = accountEligible phone
      | otherwise = pure True
    reserve = do
      traverse_ (saveSignup attempt) signup
      recordSend phone requester now channel
      runInsert (Full.insert (dbWebCodes schema) (insertValues [code]) (onConflict (conflictingFields pendingId) (onConflictUpdateSet renew)))
      pure (Right True)
    code = Pending (attemptId attempt) (attemptKind attempt) (pkceChallenge (attemptBrowser attempt)) phone (attemptCode attempt)
      (fromIntegral (now + limitCodeSeconds limits)) 0
    renew row new = mconcat [pendingVerifier row <-. pendingVerifier new, pendingExpires row <-. pendingExpires new, pendingAttempts row <-. val_ 0]

-- The phone a pending code was sent to, for the browser that asked for it.
codePhone :: Database -> Text -> Text -> Text -> IO (Result Text)
codePhone database ident kind browser = openPortal database $
  first "verification_invalid" <$> runSelectReturningList (select (pendingPhone <$> filter_ asked (all_ (dbWebCodes schema))))
  where asked row = pendingId row ==. val_ ident &&. pendingKind row ==. val_ kind &&. pendingBrowser row ==. val_ (pkceChallenge browser)

accountEligible :: Text -> Pg Bool
accountEligible phone = do
  users <- runSelectReturningList (select (limit_ 1 (userId <$> filter_ (\row -> userPhone row ==. val_ phone) (all_ (dbUsers schema)))))
  signups <- runSelectReturningList (select (limit_ 1 (signupId <$> filter_ (\row -> signupPhone row ==. val_ phone &&. verified row) (all_ (dbWebRegistrations schema)))))
  pure (not (null users && null signups))

verifyCode :: Database -> Limits -> CodeAttempt -> Text -> IO (Result (Maybe Registration))
verifyCode database limits attempt token = openPortal database $ do
  rows <- runSelectReturningList (select (filter_ asked (all_ (dbWebCodes schema))))
  case rows of
    [code] | fromIntegral (pendingAttempts code) < limitAttempts limits -> check (pendingPhone code) (pendingVerifier code)
    _ -> pure bad
  where
    ident = attemptId attempt
    now = attemptTime attempt
    asked row = pendingId row ==. val_ ident &&. pendingKind row ==. val_ (attemptKind attempt)
      &&. pendingBrowser row ==. val_ (pkceChallenge (attemptBrowser attempt)) &&. pendingExpires row >. seconds now
    bad = Left (failure "verification_invalid")
    this row = pendingId row ==. val_ ident
    check phone expected
      | constEq (T.encodeUtf8 (attemptCode attempt)) (T.encodeUtf8 expected) = finish phone
      | otherwise = bad <$ runUpdate (update (dbWebCodes schema) (\row -> pendingAttempts row <-. current_ (pendingAttempts row) + 1) this)
    finish phone = do
      runDelete (delete (dbWebCodes schema) this)
      result <- if attemptKind attempt == "registration" then finalizeSignup ident now else signIn phone
      when (either (const False) (const True) result) $
        runInsert (insert (dbWebSessions schema) (insertValues [Login (pkceChallenge token) phone (fromIntegral now) (fromIntegral (now + limitSessionSeconds limits))]))
      pure result
    signIn phone = do
      eligible <- accountEligible phone
      pure (if eligible then Right Nothing else bad)

finalizeSignup :: Text -> Int -> Pg (Result (Maybe Registration))
finalizeSignup ident now = registrationFor ident >>= maybe (pure (Left (failure "registration_not_found"))) finalize
  where
    finalize reg = do
      existing <- accountEligible (registrationPhone reg)
      if existing then pure (Right Nothing) else settleRegistration reg "awaiting_email" now

-- A registration's next status. Its final status brings the account and the operator email.
settleRegistration :: Registration -> Text -> Int -> Pg (Result (Maybe Registration))
settleRegistration reg status now = do
  user <- activate status
  runUpdate (update (dbWebRegistrations schema) (settled user) (\row -> signupId row ==. val_ ident))
  when (registrationSettled status) $ do
    runInsert (insert (dbWebRegistrationMail schema) (insertValues [Queued ident "pending"]))
    runInsert (insert (dbWebWelcomeMail schema) (insertValues [Queued ident "pending"]))
  pure (Right (Just reg {registrationStatus = status, registrationUser = user}))
  where
    ident = registrationId reg
    settled user row = mconcat
      [ signupStatus row <-. val_ status, signupUserId row <-. val_ user
      , signupVerifiedAt row <-. just_ (fromMaybe_ (seconds now) (current_ (signupVerifiedAt row))) ]
    -- A paid Pro account exists at once, with its address; calls reach it once its number is activated.
    activate :: Text -> Pg (Maybe Text)
    activate "active" = create "Standard"
    activate "pending_provisioning" = create "Pro"
    activate _ = pure Nothing
    create :: Text -> Pg (Maybe Text)
    create kind = do
      let user = portalUser ident
      createUser user kind reg
      openEmailAccount user ident
      pure (Just user)

createUser :: Text -> Text -> Registration -> Pg ()
createUser user kind reg = runInsert (Full.insert (dbUsers schema) (insertValues [User user kind (registrationName reg) (registrationPhone reg) "" Nothing])
  (onConflict (conflictingFields userId) onConflictDoNothing))

-- The signed-in phone's verified registration and the subscription paying for it, if any.
paymentFor :: Database -> WebSession -> IO (Result (Registration, Maybe Payment))
paymentFor database session = openPortal database $ do
  rows <- runSelectReturningList $ select $ do
    found@(signup, _) <- registrations (\row -> signupPhone row ==. val_ (sessionPhone session) &&. verified row)
    paid <- leftJoin_ (all_ (dbWebSubscriptions schema)) (\row -> paidRegistration row ==. signupId signup)
    pure (found, paid)
  pure (first "registration_not_found" [(registrationRow found, payment paid) | (found, paid) <- rows])
  where payment = fmap (\row -> Payment (paidSubscription row) (paidSetupOrder row) (fromIntegral (paidChecked row)))

-- Remove a portal signup and its account, with everything that cascades from it, so the phone can register again.
-- A Pro account's line stays, free for the next Pro account.
deleteRegistration :: Database -> Registration -> IO (Result ())
deleteRegistration database reg = openPortal database $ do
  runDelete (delete (dbWebRegistrationMail schema) (\row -> queuedId row ==. val_ (registrationId reg)))
  runDelete (delete (dbWebRegistrations schema) (\row -> signupId row ==. val_ (registrationId reg)))
  runDelete (delete (dbUsers schema) (\row -> userId row ==. val_ (portalUser (registrationId reg))))
  runDelete (delete (dbWebSessions schema) (\row -> loginPhone row ==. val_ (registrationPhone reg)))
  Right <$> runDelete (delete (dbWebCodes schema) (\row -> pendingPhone row ==. val_ (registrationPhone reg)))

enterpriseAccount :: Database -> Text -> IO (Result Bool)
enterpriseAccount database user = openPortal database $
  Right . not . null <$> runSelectReturningList (select (filter_ (\row -> enterpriseUserId row ==. val_ user) (all_ (dbEnterpriseAccounts schema))))

-- A new subscription replaces one whose setup order can no longer be paid.
saveSubscription :: Database -> Text -> Text -> Text -> Int -> IO (Result ())
saveSubscription database registration' subscription order now = openPortal database $
  Right <$> runInsert (Full.insert (dbWebSubscriptions schema) (insertValues [Paid registration' subscription order "pending" (fromIntegral now)])
    (onConflict (conflictingFields paidRegistration) (onConflictUpdateSet replace)))
  where
    replace row new = mconcat
      [ paidSubscription row <-. paidSubscription new, paidSetupOrder row <-. paidSetupOrder new, paidState row <-. val_ "pending"
      , paidChecked row <-. paidChecked new ]

-- Record Revolut's state for a subscription. An active one settles a registration awaiting payment.
-- Returns the registration status, or Nothing for a subscription the portal did not create.
confirmSubscription :: Database -> Text -> Text -> Int -> IO (Result (Maybe Text))
confirmSubscription database subscription state now = openPortal database $ do
  runUpdate (update (dbWebSubscriptions schema) (\row -> mconcat [paidState row <-. val_ state, paidChecked row <-. seconds now]) this)
  found <- registrationsWhere (\row -> exists_ (filter_ (\paid -> this paid &&. paidRegistration paid ==. signupId row) (all_ (dbWebSubscriptions schema))))
  case found of
    [reg] | state == "active" && registrationStatus reg == "awaiting_payment" ->
      fmap (fmap registrationStatus) <$> settleRegistration reg (registrationOutcome reg) now
    [reg] -> pure (Right (Just (registrationStatus reg)))
    _ -> pure (Right Nothing)
  where this row = paidSubscription row ==. val_ subscription

accountView :: Database -> Text -> Maybe Text -> IO (Result AccountView)
accountView database phone domain = openPortal database $ do
  active <- runSelectReturningList (select current)
  pending <- registrationsWhere (\row -> signupPhone row ==. val_ phone &&. verified row)
  mailbox <- runSelectReturningList (select verifiedMailbox)
  options <- traverse preferences active
  pure (view (zip active options) pending mailbox)
  where
    current = do
      user <- filter_ (\row -> userPhone row ==. val_ phone) (all_ (dbUsers schema))
      enterprise <- leftJoin_ (all_ (dbEnterpriseAccounts schema)) (\row -> enterpriseUserId row ==. userId user)
      line <- leftJoin_ (allFromView_ (dbUserSipAccounts schema)) (\row -> assignedUserId row ==. userId user)
      signup <- leftJoin_ (all_ (dbWebRegistrations schema)) (\row -> signupPhone row ==. userPhone user &&. verified row)
      box <- leftJoin_ (all_ (dbWebEmailAccounts schema)) (\row -> mailboxUserId row ==. userId user)
      guard_ (isNothing_ (signupStatus signup) ||. signupStatus signup ==. just_ (val_ "active"))
      pure (user, isJust_ (enterpriseUserId enterprise), assignedSipNumber line, signupEmail signup, box)
    verifiedMailbox = do
      box <- all_ (dbWebEmailAccounts schema)
      _ <- join_ (dbWebRegistrations schema) (\row -> signupUserId row ==. just_ (mailboxUserId box) &&. signupPhone row ==. val_ phone &&. verified row)
      pure (mailboxPrefix box, mailboxPrefixChosen box, mailboxEmail box)
    preferences (user, _, _, _, _) = Map.fromList . map (\row -> (preferenceName row, preferenceValue row)) <$> runSelectReturningList
      (select (filter_ (\row -> preferenceUserId row ==. val_ (userId user) &&. preferenceName row `in_` [val_ "OPENAI_LIVE_VOICE", val_ "PHONE_ASSISTANT_DEFAULT_LANGUAGE"]) (all_ (dbUserSettings schema))))
    view [((user, enterprise, number, signupAddress, box), options)] _ _ =
      let email = (box >>= mailboxEmail) <|> join signupAddress
          address = emailAddress <$> domain <*> fmap mailboxPrefix box
          plan = if enterprise then "Enterprise" else userType user
          option name = Map.findWithDefault "" name options
      in Right (AccountView (userName user) (userPhone user) plan email "active" number (isJust (box >>= mailboxEmail)) address
           (any mailboxPrefixChosen box) (option "OPENAI_LIVE_VOICE") (option "PHONE_ASSISTANT_DEFAULT_LANGUAGE") Nothing)
    view [] [reg] mailbox = Right (AccountView (registrationName reg) phone (registrationPlan reg) (confirmed mailbox <|> registrationEmail reg)
      (registrationStatus reg) Nothing (isJust (confirmed mailbox)) (pendingAddress mailbox) (or [chosen | (_, chosen, _) <- mailbox]) "" ""
      (registrationPrefix reg))
    view _ _ _ = Left (failure "account_not_found")
    pendingAddress mailbox = listToMaybe [emailAddress name prefix | Just name <- [domain], (prefix, _, _) <- mailbox]
    confirmed mailbox = listToMaybe [email | (_, _, Just email) <- mailbox]

setUserSetting :: AccountStore -> Text -> Text -> IO (Result ())
setUserSetting store name value = openPortal (accountDatabase store) $
  Right <$> runInsert (Full.insert (dbUserSettings schema) (insertValues [Preference (accountStoreId store) name value])
    (onConflict (conflictingFields (\row -> (preferenceUserId row, preferenceName row))) (onConflictUpdateSet (\row new -> preferenceValue row <-. preferenceValue new))))

-- The account of the signed-in phone. A paid Pro account waiting for its number already has its addresses.
withEmailAccount :: Database -> WebSession -> (Text -> Pg (Result a)) -> IO (Result a)
withEmailAccount database session action = openPortal database $ do
  users <- runSelectReturningList (select (userId <$> filter_ hasMailbox (all_ (dbUsers schema))))
  case users of
    [user] -> action user
    _ -> pure (Left (failure "account_not_active"))
  where
    hasMailbox user = userPhone user ==. val_ (sessionPhone session)
      &&. exists_ (filter_ (\row -> mailboxUserId row ==. userId user) (all_ (dbWebEmailAccounts schema)))

-- The account of a phone, unless it is a paid Pro account still waiting for its number.
activeUsers :: Text -> Pg [Text]
activeUsers phone = runSelectReturningList (select (userId <$> filter_ active (all_ (dbUsers schema))))
  where active user = userPhone user ==. val_ phone &&. not_ (registered (\signup -> signupStatus signup ==. val_ "pending_provisioning") user)

activeAccountFor :: Database -> WebSession -> IO (Result AccountStore)
activeAccountFor database session = openPortal database $
  fmap (AccountStore database) . first "account_not_active" <$> activeUsers (sessionPhone session)

chooseEmailUsername :: Database -> WebSession -> Text -> IO (Result Text)
chooseEmailUsername database session username = withEmailAccount database session $ \user -> do
  chosen <- runSelectReturningList (select (mailboxPrefixChosen <$> filter_ (\row -> mailboxUserId row ==. val_ user) (all_ (dbWebEmailAccounts schema))))
  case chosen of
    [False] -> do
      claimed <- runPgUpdateReturningList (updateReturning (dbWebEmailAccounts schema) claim (free user) mailboxUserId)
      pure (if length claimed == 1 then Right username else Left (failure "email_username_taken"))
    _ -> pure (Left (failure "email_username_already_set"))
  where
    claim row = mconcat [mailboxPrefix row <-. val_ username, mailboxPrefixChosen row <-. val_ True]
    free user row = mailboxUserId row ==. val_ user &&. not_ (exists_ (filter_ (taken user) (all_ (dbWebEmailAccounts schema))))
    taken user other = lower_ (mailboxPrefix other) ==. lower_ (val_ username) &&. mailboxUserId other /=. val_ user

-- Sends a new code to the owner unless one went out within the resend wait; says whether it may go out.
renewCode :: CodeTable -> Limits -> WebSession -> Int -> Text -> Text -> Text -> Pg Bool
renewCode table limits session now target verifier owner = do
  saved <- runPgInsertReturningList (insertReturning table (insertValues [code]) (onConflict (conflictingFields confirmOwner) (onConflictUpdateSetWhere renew resent)) (Just confirmOwner))
  pure (length saved == 1)
  where
    code = Confirm owner (sessionKey session) (Just target) (Just verifier) (fromIntegral now) (fromIntegral (now + limitCodeSeconds limits)) 0
    renew row new = mconcat
      [ confirmSession row <-. confirmSession new, confirmTarget row <-. confirmTarget new, confirmVerifier row <-. confirmVerifier new
      , confirmSentAt row <-. confirmSentAt new, confirmExpires row <-. confirmExpires new, confirmAttempts row <-. val_ 0 ]
    resent row _ = current_ (confirmSentAt row) <=. seconds (now - limitResendSeconds limits)

reserveIn :: CodeTable -> Limits -> WebSession -> Int -> Text -> Text -> Text -> Pg (Result ())
reserveIn table limits session now email verifier owner = do
  runDelete (delete table (\row -> confirmExpires row <=. seconds now &&. confirmSentAt row <=. seconds (now - limitResendSeconds limits)))
  renewed <- renewCode table limits session now email verifier owner
  pure (if renewed then Right () else Left (failure "verification_rate_limited"))

-- The target and verifier of the owner's live code for this session.
liveCode :: CodeTable -> Limits -> WebSession -> Int -> Text -> Pg [(Maybe Text, Maybe Text)]
liveCode table limits session now owner = runSelectReturningList (select (fmap (\row -> (confirmTarget row, confirmVerifier row)) (filter_ live (all_ table))))
  where
    live row = confirmOwner row ==. val_ owner &&. confirmSession row ==. val_ (sessionKey session) &&. confirmExpires row >. seconds now
      &&. confirmAttempts row <. val_ (fromIntegral (limitAttempts limits)) &&. isJust_ (confirmTarget row)

countAttempt :: CodeTable -> Text -> Pg ()
countAttempt table owner = runUpdate (update table (\row -> confirmAttempts row <-. current_ (confirmAttempts row) + 1) (\row -> confirmOwner row ==. val_ owner))

matches :: WebSession -> Text -> Text -> Bool
matches session code verifier = T.encodeUtf8 verifier `constEq` T.encodeUtf8 (codeDigest (sessionKey session) code)

-- A matching code is spent and runs the owner's confirmation; a wrong one counts against the limit.
verifyIn :: CodeTable -> Limits -> WebSession -> Int -> Text -> (Text -> Pg (Result a)) -> Text -> Pg (Result a)
verifyIn table limits session now code confirm owner = do
  rows <- liveCode table limits session now owner
  case rows of
    [(Just email, Just verifier)] | matches session code verifier -> spend >> confirm email
    [_] -> rejected <$ countAttempt table owner
    _ -> pure rejected
  where
    rejected = Left (failure "verification_invalid")
    spend = runUpdate (update table (\row -> mconcat [confirmTarget row <-. val_ Nothing, confirmVerifier row <-. val_ Nothing, confirmExpires row <-. val_ 0]) (\row -> confirmOwner row ==. val_ owner))

reserveEmailCode :: Database -> Limits -> WebSession -> Int -> Text -> Text -> IO (Result ())
reserveEmailCode database limits session now email verifier = withEmailAccount database session (reserveIn accountCodes limits session now email verifier)

verifyEmailCode :: Database -> Limits -> WebSession -> Int -> Text -> IO (Result Text)
verifyEmailCode database limits session now code = withEmailAccount database session $ \user ->
  verifyIn accountCodes limits session now code (confirm user) user
  where
    confirm user email = Right email <$ runUpdate (update (dbWebEmailAccounts schema) (\row -> mailboxEmail row <-. val_ (Just email)) (\row -> mailboxUserId row ==. val_ user))

-- The signed-in phone's registration while it waits for its email to be verified.
withSignup :: Database -> WebSession -> (Registration -> Pg (Result a)) -> IO (Result a)
withSignup database session action = openPortal database $ do
  found <- registrationsWhere (\row -> signupPhone row ==. val_ (sessionPhone session) &&. verified row &&. signupStatus row ==. val_ "awaiting_email")
  case found of
    [reg] -> action reg
    _ -> pure (Left (failure "email_not_required"))

-- The signup's address is saved with each code that goes out to it.
reserveSignupEmailCode :: Database -> Limits -> WebSession -> Int -> Text -> Text -> IO (Result Text)
reserveSignupEmailCode database limits session now email verifier = withSignup database session $ \reg -> do
  reserved <- reserveIn signupCodes limits session now email verifier (registrationId reg)
  traverse_ (const (runUpdate (update (dbWebRegistrations schema) (\row -> signupEmail row <-. val_ (Just email)) (\row -> signupId row ==. val_ (registrationId reg))))) reserved
  pure (email <$ reserved)

-- Returns the registration's next status, awaiting payment.
verifySignupEmailCode :: Database -> Limits -> WebSession -> Int -> Text -> IO (Result Text)
verifySignupEmailCode database limits session now code = withSignup database session $ \reg ->
  verifyIn signupCodes limits session now code (confirm reg) (registrationId reg)
  where
    confirm reg email = do
      runUpdate (update (dbWebRegistrations schema) (\row -> mconcat [signupEmail row <-. val_ (Just email), signupEmailVerifiedAt row <-. val_ (Just (fromIntegral now))]) (\row -> signupId row ==. val_ (registrationId reg)))
      fmap (maybe (registrationStatus reg) registrationStatus) <$> settleRegistration reg "awaiting_payment" now

withActiveUser :: Database -> WebSession -> (Text -> Pg (Result a)) -> IO (Result a)
withActiveUser database session action = openPortal database $ activeUsers (sessionPhone session) >>= \case
  [user] -> action user
  _ -> pure (Left (failure "account_not_active"))

-- A new registered phone is reserved for this session; nothing changes until
-- the SMS code sent to that new number comes back (verifyPhoneCode). Accounts
-- with their own number are excluded: their mobile is rendered into the
-- Asterisk dialplan, so a change there goes through the installer.
reservePhoneCode :: Database -> Limits -> WebSession -> Int -> Text -> Text -> IO (Result ())
reservePhoneCode database limits session now phone verifier = withActiveUser database session $ \user -> do
  taken <- accountEligible phone
  recent <- runSelectReturningList (select (limit_ 1 (sentId <$> filter_ (\row -> sentPhone row ==. val_ phone &&. sentSentAt row >. seconds cutoff) (all_ (dbWebSmsSends schema)))))
  dedicated <- runSelectReturningList (select (ownedNumber <$> filter_ (\row -> ownedUserId row ==. val_ user) (all_ (dbProSipAccounts schema))))
  if not (null dedicated) then pure (Left (failure "phone_change_unavailable"))
  else if taken then pure (Left (failure "phone_in_use")) else if not (null recent) then pure limited else do
    renewed <- renewCode (dbWebPhoneCodes schema) limits session now phone verifier user
    when renewed (recordSend phone user now "text")
    pure (if renewed then Right () else limited)
  where
    cutoff = now - limitResendSeconds limits
    limited = Left (failure "verification_rate_limited")

-- On the right code the account, its registration and its signed-in sessions
-- all move to the new number in one transaction.
verifyPhoneCode :: Database -> Limits -> WebSession -> Int -> Text -> IO (Result Text)
verifyPhoneCode database limits session now code = withActiveUser database session $ \user -> do
  rows <- liveCode codes limits session now user
  case rows of
    [(Just phone, Just verifier)] | matches session code verifier -> confirm user phone
    [_] -> rejected <$ countAttempt codes user
    _ -> pure rejected
  where
    codes = dbWebPhoneCodes schema
    rejected = Left (failure "verification_invalid")
    old = sessionPhone session
    confirm user phone = do
      taken <- accountEligible phone
      if taken then pure (Left (failure "phone_in_use")) else do
        runUpdate (update (dbUsers schema) (\row -> userPhone row <-. val_ phone) (\row -> userId row ==. val_ user))
        runUpdate (update (dbWebRegistrations schema) (\row -> signupPhone row <-. val_ phone) (\row -> signupPhone row ==. val_ old))
        runUpdate (update (dbWebSessions schema) (\row -> loginPhone row <-. val_ phone) (\row -> loginPhone row ==. val_ old))
        runDelete (delete codes (\row -> confirmOwner row ==. val_ user))
        pure (Right phone)

enterpriseUserFor :: Database -> WebSession -> IO (Result (Text, Text))
enterpriseUserFor database session = openPortal database $ do
  users <- runSelectReturningList $ select $ do
    user <- filter_ active (all_ (dbUsers schema))
    _ <- join_ (dbEnterpriseAccounts schema) (\row -> enterpriseUserId row ==. userId user)
    pure (userId user, userPinHash user)
  pure (first "enterprise_required" users)
  where active user = userPhone user ==. val_ (sessionPhone session) &&. not_ (registered (\signup -> signupStatus signup ==. val_ "pending_provisioning") user)

stagePro :: Database -> Text -> Text -> Text -> Text -> IO (Result ())
stagePro database ident did username password = openPortal database $ registrationFor ident >>= \case
  Just reg | registrationStatus reg == "pending_provisioning" -> available reg
  _ -> pure (Left (failure "pro_registration_not_pending"))
  where
    user = portalUser ident
    -- The shared line and another account's line are not available.
    available reg = do
      shared <- runSelectReturningList (select (sharedNumber <$> filter_ (\row -> sharedNumber row ==. val_ did) (all_ (dbSharedSipAccounts schema))))
      owned <- runSelectReturningList (select (ownedNumber <$> filter_ (\row -> ownedNumber row ==. val_ did &&. ownedUserId row /=. val_ user) (all_ (dbProSipAccounts schema))))
      if null shared && null owned then stage reg else pure (Left (failure "sip_number_in_use"))
    stage reg = do
      createUser user "Pro" reg
      runInsert (Full.insert (dbSipAccounts schema) (insertValues [Line did username password])
        (onConflict (conflictingFields lineNumber) (onConflictUpdateSet (\row new -> mconcat [lineUsername row <-. lineUsername new, linePassword row <-. linePassword new]))))
      runInsert (Full.insert (dbProSipAccounts schema) (insertValues [Owned user did])
        (onConflict (conflictingFields ownedUserId) (onConflictUpdateSet (\row new -> ownedNumber row <-. ownedNumber new))))
      pure (Right ())

activatePro :: Database -> Text -> IO (Result ())
activatePro database ident = openPortal database $ do
  users <- runSelectReturningList $ select $ do
    signup <- filter_ pending (all_ (dbWebRegistrations schema))
    user <- join_ (dbUsers schema) (\row -> userPhone row ==. signupPhone signup &&. userType row ==. val_ "Pro")
    _ <- join_ (dbProSipAccounts schema) (\row -> ownedUserId row ==. userId user)
    pure (userId user)
  case users of
    [user] -> do
      runUpdate (update (dbWebRegistrations schema) (\row -> mconcat [signupStatus row <-. val_ "active", signupUserId row <-. val_ (Just user)]) (\row -> signupId row ==. val_ ident))
      Right () <$ openEmailAccount user ident
    _ -> pure (Left (failure "pro_registration_has_no_dedicated_number"))
  where
    pending row = signupId row ==. val_ ident &&. signupStatus row `in_` [val_ "pending_provisioning", val_ "active"] &&. signupPlan row ==. val_ "Pro"

saveOAuth :: Database -> Text -> WebSession -> Text -> Text -> Text -> Int -> IO (Result ())
saveOAuth database state session user service verifier expires = openPortal database $ do
  runDelete (delete (dbWebOauth schema) (\row -> flowSession row ==. val_ (sessionKey session) &&. flowService row ==. val_ service))
  Right <$> runInsert (insert (dbWebOauth schema) (insertValues [Flow (pkceChallenge state) (sessionKey session) user service verifier (fromIntegral expires)]))

takeOAuth :: Database -> Text -> WebSession -> Text -> Int -> IO (Result (Text, Text))
takeOAuth database state session user now = openPortal database $ do
  runDelete (delete (dbWebOauth schema) (\row -> flowExpires row <=. seconds now))
  rows <- runSelectReturningList (select (fmap (\row -> (flowService row, flowVerifier row)) (filter_ (\row -> this row &&. flowUserId row ==. val_ user) (all_ (dbWebOauth schema)))))
  runDelete (delete (dbWebOauth schema) this)
  pure (first "oauth_attempt_expired" rows)
  where this row = flowState row ==. val_ (pkceChallenge state) &&. flowSession row ==. val_ (sessionKey session)

claimMail :: Database -> MailQueue -> IO (Result (Maybe Mail))
claimMail database queue = openPortal database $ do
  found <- runSelectReturningOne (select (limit_ 1 (orderBy_ (\(signup, _, _, _) -> asc_ (signupVerifiedAt signup)) waiting)))
  let mail = makeMail <$> found
  traverse_ (\item -> runUpdate (update (queueTable queue) (\row -> queuedStatus row <-. val_ "submitting") (\row -> queuedId row ==. val_ (mailId item)))) mail
  pure (Right mail)
  where
    waiting = do
      queued <- filter_ (\row -> queuedStatus row ==. val_ "pending") (all_ (queueTable queue))
      (signup, prefix) <- registrations (\row -> signupId row ==. queuedId queued)
      line <- leftJoin_ (allFromView_ (dbUserSipAccounts schema)) (\row -> just_ (assignedUserId row) ==. signupUserId signup)
      box <- leftJoin_ (all_ (dbWebEmailAccounts schema)) (\row -> just_ (mailboxUserId row) ==. signupUserId signup)
      pure (signup, prefix, assignedSipNumber line, mailboxPrefix box)
    makeMail (row, prefix, number, address) =
      Mail (signupId row) (signupName row) (signupPhone row) (signupPlan row) (signupStatus row) prefix (signupEmail row) number address

finishMail :: Database -> MailQueue -> Text -> Text -> IO (Result ())
finishMail database queue ident status = openPortal database $
  Right <$> runUpdate (update (queueTable queue) (\row -> queuedStatus row <-. val_ status) (\row -> queuedId row ==. val_ ident))

first :: Text -> [a] -> Result a
first code = maybe (Left (failure code)) Right . listToMaybe
