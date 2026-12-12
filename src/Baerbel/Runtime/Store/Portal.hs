{-# LANGUAGE TupleSections #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
module Baerbel.Runtime.Store.Portal where

import qualified Baerbel.Core.Accounts as Accounts (planName, planOf)
import Baerbel.Core.Authorize (pkceChallenge)
import Baerbel.Core.Error (Result, failure, orFailure)
import Baerbel.Core.Mail (emailAddress)
import Baerbel.Core.Portal hiding (Signup(..))
import Baerbel.Runtime.Store.Mailbox (openAccountMailbox)
import Baerbel.Runtime.Store.Database (AccountStore(..), Database, transact)
import Baerbel.Runtime.Store.Tables
import Control.Applicative ((<|>))
import Control.Monad (join, when)
import Control.Monad.Trans.Except (ExceptT(..), except, runExceptT)
import Data.ByteArray (constEq)
import Data.Foldable (traverse_)
import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, listToMaybe)
import Data.Text (Text)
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
data Mail = Mail {mailRegistration :: Registration, mailNumber :: Maybe Text, mailAddress :: Maybe Text, mailBilling :: Maybe Billing}

-- The emails a settled registration sends: the operator's notice and the customer's welcome.
data MailQueue = MailQueue {queueTable :: DatabaseEntity Postgres Schema (TableEntity QueuedT), queueName :: Text}

operatorMail, welcomeMail, subscriptionMail :: MailQueue
operatorMail = MailQueue (dbWebRegistrationMail schema) "operator"
welcomeMail = MailQueue (dbWebWelcomeMail schema) "welcome"
subscriptionMail = MailQueue (dbWebSubscriptionMail schema) "subscription"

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
registrations wanted = filter_ wanted (all_ (dbWebRegistrations schema)) >>= withPrefix
  where
    withPrefix signup = (signup,) . chosenPrefix <$> leftJoin_ (all_ (dbWebProPrefixes schema)) matchesSignup
      where matchesSignup row = chosenRegistration row ==. signupId signup

registrationsWhere :: (SignupT (QExpr Postgres QBaseScope) -> QExpr Postgres QBaseScope Bool) -> Pg (Result [Registration])
registrationsWhere wanted = traverse registrationRow <$> runSelectReturningList (select (registrations wanted))

registrationRow :: (SignupT Identity, Maybe Text) -> Result Registration
registrationRow (row, prefix) = build <$> Accounts.planOf (signupPlan row)
  where build plan = Registration (signupId row) (signupName row) (signupPhone row) plan (signupEmail row)
          (signupStatus row) (signupUserId row) prefix

-- The mailbox opens in the same transaction as activation, using only an email verified by registration.
openEmailAccount :: Text -> Text -> Pg ()
openEmailAccount user ident = runSelectReturningOne (select (signupEmail <$> filter_ verifiedEmail (all_ (dbWebRegistrations schema))))
  >>= openAccountMailbox user . join
  where verifiedEmail row = signupId row ==. val_ ident &&. isJust_ (signupEmailVerifiedAt row)

registrationFor :: Text -> Pg (Result (Maybe Registration))
registrationFor ident = fmap listToMaybe <$> registrationsWhere (\row -> signupId row ==. val_ ident)

visibleRegistration :: Database -> Text -> Text -> Maybe WebSession -> IO (Result Registration)
visibleRegistration database ident browser session = openPortal database $
  (>>= firstOrFailure "registration_not_found") <$> registrationsWhere visible
  where
    visible row = signupId row ==. val_ ident &&. (signupBrowser row ==. val_ (pkceChallenge browser) ||. signedIn row)
    signedIn row = maybe (val_ False) (\current -> verified row &&. signupPhone row ==. val_ (sessionPhone current)) session

loadSession :: Database -> Int -> Text -> IO (Result (Maybe WebSession))
loadSession database now token = transact "portal_storage_unavailable" database (fmap session <$> runSelectReturningOne query)
  where
    query = select (filter_ valid (all_ (dbWebSessions schema)))
    valid row = loginToken row ==. val_ (pkceChallenge token) &&. loginExpires row >. seconds now
    session row = WebSession (loginPhone row) (fromIntegral (loginIssued row)) (loginToken row)

removeSession :: Database -> Text -> IO (Result ())
removeSession database token = openPortal database $
  Right <$> runDelete (delete (dbWebSessions schema) (\row -> loginToken row ==. val_ (pkceChallenge token)))

-- A Pro signup's chosen number prefix is kept beside it.
saveSignup :: CodeAttempt -> Registration -> Pg ()
saveSignup attempt reg =
  runInsert (insert (dbWebRegistrations schema) (insertValues [row])) *> traverse_ savePrefix (registrationPrefix reg)
  where
    savePrefix prefix = runInsert (insert (dbWebProPrefixes schema) (insertValues [Chosen (registrationId reg) prefix]))
    row = SignupRow (registrationId reg) (registrationName reg) (registrationPhone reg) (Accounts.planName (registrationPlan reg)) (registrationEmail reg)
      (registrationStatus reg) Nothing (pkceChallenge (attemptBrowser attempt)) (fromIntegral (attemptTime attempt)) Nothing Nothing

-- One text or call sent to a phone.
recordSend :: Text -> Text -> Int -> Text -> Pg ()
recordSend phone requester now channel =
  runInsert (insert (dbWebSmsSends schema) (insertExpressions [Sent default_ (val_ phone) (val_ requester) (seconds now) (val_ channel)]))

-- The resend wait applies per channel, so a call can follow a text straight away; the requester limit counts both.
reserveCode :: Database -> Limits -> Text -> Text -> Text -> CodeAttempt -> Maybe Registration -> IO (Result ())
reserveCode database limits channel requester phone attempt signup = openPortal database $
  expire *> ((,) <$> recent <*> sends) >>= check
  where
    expire = runDelete (delete (dbWebSmsSends schema) (\row -> sentSentAt row <=. seconds (now - limitWindowSeconds limits)))
      *> runDelete (delete (dbWebCodes schema) (\row -> pendingExpires row <=. seconds now))
      *> runDelete (delete (dbWebSessions schema) (\row -> loginExpires row <=. seconds now))
      *> runDelete (delete (dbWebRegistrations schema) abandoned)
    recent = runSelectReturningList (select (limit_ 1 (sentId <$> filter_ waiting (all_ (dbWebSmsSends schema)))))
    sends :: Pg (Maybe Int64)
    sends = runSelectReturningOne (select (aggregate_ (const countAll_) (filter_ requested (all_ (dbWebSmsSends schema)))))
    requested row = sentRequester row ==. val_ requester
    check ([], count) | underSendLimit limits count = known >>= allow
    check _ = pure (Left (failure "verification_rate_limited"))
    allow True = reserve
    allow False = pure (Left (failure "account_not_found"))
    now = attemptTime attempt
    waiting row = sentPhone row ==. val_ phone &&. sentChannel row ==. val_ channel &&. sentSentAt row >. seconds (now - limitResendSeconds limits)
    abandoned row = isNothing_ (signupVerifiedAt row) &&. signupCreatedAt row <=. seconds (now - limitSessionSeconds limits)
      &&. not_ (exists_ (filter_ (\sent -> pendingId sent ==. signupId row) (all_ (dbWebCodes schema))))
    known
      | attemptKind attempt == "signin" = accountEligible phone
      | otherwise = pure True
    reserve = traverse_ (saveSignup attempt) signup >> recordSend phone requester now channel
      >> Right <$> runInsert (Full.insert (dbWebCodes schema) (insertValues [code]) (onConflict (conflictingFields pendingId) (onConflictUpdateSet renew)))
    code = Pending (attemptId attempt) (attemptKind attempt) (pkceChallenge (attemptBrowser attempt)) phone (attemptCode attempt)
      (fromIntegral (now + limitCodeSeconds limits)) 0
    renew row new = mconcat [pendingVerifier row <-. pendingVerifier new, pendingExpires row <-. pendingExpires new, pendingAttempts row <-. val_ 0]

-- The phone a pending code was sent to, for the browser that asked for it.
codePhone :: Database -> Text -> Text -> Text -> IO (Result Text)
codePhone database ident kind browser = openPortal database $
  firstOrFailure "verification_invalid" <$> runSelectReturningList (select (pendingPhone <$> filter_ asked (all_ (dbWebCodes schema))))
  where asked row = pendingId row ==. val_ ident &&. pendingKind row ==. val_ kind &&. pendingBrowser row ==. val_ (pkceChallenge browser)

accountEligible :: Text -> Pg Bool
accountEligible phone = (||) <$> present users <*> present signups
  where
    present rows = not . null <$> runSelectReturningList (select (limit_ 1 rows))
    users = userId <$> filter_ (\row -> userPhone row ==. val_ phone) (all_ (dbUsers schema))
    signups = signupId <$> filter_ (\row -> signupPhone row ==. val_ phone &&. verified row) (all_ (dbWebRegistrations schema))

verifyCode :: Database -> Limits -> CodeAttempt -> Text -> IO (Result (Maybe Registration))
verifyCode database limits attempt token = openPortal database $
  runSelectReturningList (select (filter_ asked (all_ (dbWebCodes schema)))) >>= verify
  where
    verify [code] | fromIntegral (pendingAttempts code) < limitAttempts limits = check (pendingPhone code) (pendingVerifier code)
    verify _ = pure bad
    ident = attemptId attempt
    now = attemptTime attempt
    asked row = pendingId row ==. val_ ident &&. pendingKind row ==. val_ (attemptKind attempt)
      &&. pendingBrowser row ==. val_ (pkceChallenge (attemptBrowser attempt)) &&. pendingExpires row >. seconds now
    bad = Left (failure "verification_invalid")
    this row = pendingId row ==. val_ ident
    check phone expected
      | constEq (T.encodeUtf8 (attemptCode attempt)) (T.encodeUtf8 expected) = finish phone
      | otherwise = bad <$ runUpdate (update (dbWebCodes schema) (\row -> pendingAttempts row <-. current_ (pendingAttempts row) + 1) this)
    finish phone = runDelete (delete (dbWebCodes schema) this) *> authenticate phone >>= traverse (startSession phone)
    authenticate phone
      | attemptKind attempt == "registration" = finalizeSignup ident now
      | otherwise = signIn <$> accountEligible phone
    signIn True = Right Nothing
    signIn False = bad
    startSession phone result = result <$ runInsert (insert (dbWebSessions schema) (insertValues [login]))
      where login = Login (pkceChallenge token) phone (fromIntegral now) (fromIntegral (now + limitSessionSeconds limits))

finalizeSignup :: Text -> Int -> Pg (Result (Maybe Registration))
finalizeSignup ident now = runExceptT $
  ExceptT (registrationFor ident) >>= except . orFailure "registration_not_found" >>= ExceptT . finalize
  where
    finalize reg = accountEligible (registrationPhone reg) >>= \case
      True -> pure (Right Nothing)
      False -> Right . Just <$> settleRegistration reg "awaiting_email" now

-- A registration's next status. Its final status brings the account and the operator email.
settleRegistration :: Registration -> Text -> Int -> Pg Registration
settleRegistration reg status now = activate >>= save
  where
    ident = registrationId reg
    activate
      | registrationSettled status = Just user <$ (createUser user reg >> openEmailAccount user ident)
      | otherwise = pure Nothing
    user = portalUser ident
    save account = reg {registrationStatus = status, registrationUser = account} <$
      (runUpdate (update (dbWebRegistrations schema) (settled account) (\row -> signupId row ==. val_ ident))
       >> when (registrationSettled status) (traverse_ enqueue [operatorMail, welcomeMail]))
    enqueue = queueMail ident
    settled account row = mconcat
      [ signupStatus row <-. val_ status, signupUserId row <-. val_ account
      , signupVerifiedAt row <-. just_ (fromMaybe_ (seconds now) (current_ (signupVerifiedAt row))) ]

queueMail :: Text -> MailQueue -> Pg ()
queueMail ident queue = runInsert (Full.insert (queueTable queue) (insertValues [Queued ident "pending"])
  (onConflict (conflictingFields queuedId) (onConflictUpdateSet (\row new -> queuedStatus row <-. queuedStatus new))))

createUser :: Text -> Registration -> Pg ()
createUser user reg = runInsert (Full.insert (dbUsers schema) (insertValues [User user (Accounts.planName (registrationPlan reg)) (registrationName reg) (registrationPhone reg) "" Nothing])
  (onConflict (conflictingFields userId) onConflictDoNothing))

-- The signed-in phone's verified registration and the subscription paying for it, if any.
paymentFor :: Database -> WebSession -> IO (Result (Registration, Maybe Payment))
paymentFor database session = openPortal database $ registrationsWhere signedIn >>= traversePayment
  where
    signedIn row = signupPhone row ==. val_ (sessionPhone session) &&. verified row
    traversePayment rows = traverse withPayment (rows >>= firstOrFailure "registration_not_found")
    withPayment reg = (reg,) <$> paymentRecord (registrationId reg)

-- Remove a portal signup and its account, with everything that cascades from it, so the phone can register again.
-- A Pro account's line stays, free for the next Pro account.
deleteRegistration :: Database -> Registration -> IO (Result ())
deleteRegistration database reg = openPortal database $ Right <$> remove
  where
    ident = registrationId reg
    phone = registrationPhone reg
    remove = runDelete (delete (dbWebRegistrationMail schema) (\row -> queuedId row ==. val_ ident))
      *> runDelete (delete (dbWebRegistrations schema) (\row -> signupId row ==. val_ ident))
      *> runDelete (delete (dbUsers schema) (\row -> userId row ==. val_ (portalUser ident)))
      *> runDelete (delete (dbWebSessions schema) (\row -> loginPhone row ==. val_ phone))
      *> runDelete (delete (dbWebCodes schema) (\row -> pendingPhone row ==. val_ phone))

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

paymentRecord :: Text -> Pg (Maybe Payment)
paymentRecord ident = fmap decode <$> runSelectReturningOne (select (payments >>= withEnd))
  where
    payments = filter_ (\row -> paidRegistration row ==. val_ ident) (all_ (dbWebSubscriptions schema))
    withEnd paid = (paid,) . endingEndsAt <$> leftJoin_ (all_ (dbWebServiceEnds schema)) linked
    linked row = endingRegistration row ==. val_ ident
    decode (row, ends) = Payment (paidSubscription row) (paidSetupOrder row) (fromIntegral (paidChecked row)) bill
      where bill = Billing (paidState row) (fromIntegral <$> ends)

billingFor :: Text -> Pg (Maybe Billing)
billingFor = fmap (fmap paymentBilling) . paymentRecord

-- Never turn an abandoned checkout into an expired account.
subscribedRegistration :: Text -> Pg (Result (Maybe Registration))
subscribedRegistration subscription = fmap listToMaybe <$> registrationsWhere subscribed
  where
    subscribed row = exists_ (filter_ (linked row) (all_ (dbWebSubscriptions schema)))
    linked reg paid = paidSubscription paid ==. val_ subscription &&. paidRegistration paid ==. signupId reg

-- A webhook, the daily check and a customer cancellation commit the same transition.
confirmSubscription :: Database -> Text -> Billing -> Int -> IO (Result (Maybe Text))
confirmSubscription database subscription incoming now = openPortal database $
  subscribedRegistration subscription >>= traverse (traverse settle)
  where
    settle reg = billingFor (registrationId reg) >>= apply reg
    apply reg previous = record next *> transition reg previous next
      where next = maybe incoming (`billingUpdate` incoming) previous
    record next = runUpdate (update (dbWebSubscriptions schema) fields (\row -> paidSubscription row ==. val_ subscription))
      where fields row = mconcat [paidState row <-. val_ (billingState next), paidChecked row <-. seconds now]
    transition reg previous next
      | registrationStatus reg == "awaiting_payment", paidAccess now next =
          settleRegistration reg (registrationOutcome reg) now >>= changeEnd previous next
      | isJust (registrationUser reg) = changeEnd previous next reg
      | otherwise = pure (registrationStatus reg)
    changeEnd previous next reg
      | Just end <- serviceEnd next, end > now, registrationStatus reg == "expired" =
          restoreService reg <* scheduleEnd reg end
      | Just end <- serviceEnd next = when (Just next /= previous) (scheduleEnd reg end) *> expire reg end
      | billingState next == "active", isJust (previous >>= serviceEnd) = restoreService reg
      | otherwise = pure (registrationStatus reg)

    expire reg end
      | end <= now && registrationStatus reg /= "expired" = suspendService reg
      | otherwise = pure (registrationStatus reg)

scheduleEnd :: Registration -> Int -> Pg ()
scheduleEnd reg end = save *> queueMail ident subscriptionMail
  where
    ident = registrationId reg
    save = runInsert (Full.insert (dbWebServiceEnds schema) (insertValues [Ending ident (fromIntegral end) Nothing])
      (onConflict (conflictingFields endingRegistration) (onConflictUpdateSet (\row new -> endingEndsAt row <-. endingEndsAt new))))

setService :: Text -> Text -> Pg Text
setService ident status = status <$ runUpdate (update (dbWebRegistrations schema) change (\row -> signupId row ==. val_ ident))
  where change row = signupStatus row <-. val_ status

-- Preserve a staged Pro registration exactly as it was if a payment retry later succeeds.
suspendService :: Registration -> Pg Text
suspendService reg = remember *> setService ident "expired"
  where
    ident = registrationId reg
    status = registrationStatus reg
    remember = runUpdate (update (dbWebServiceEnds schema) save (\row -> endingRegistration row ==. val_ ident))
    save row = endingResumeStatus row <-. val_ (Just status)

restoreService :: Registration -> Pg Text
restoreService reg = (previous >>= maybe (pure (registrationStatus reg)) (setService ident) . join) <* clear
  where
    ident = registrationId reg
    linked row = endingRegistration row ==. val_ ident
    previous = runSelectReturningOne (select (endingResumeStatus <$> filter_ linked (all_ (dbWebServiceEnds schema))))
    clear = runDelete (delete (dbWebServiceEnds schema) linked)

expireServices :: Database -> Int -> IO (Result ())
expireServices database now = openPortal database $
  registrationsWhere due >>= traverse (traverse_ suspendService)
  where
    due reg = exists_ (filter_ (ready reg) (all_ (dbWebServiceEnds schema)))
    ready reg row = endingRegistration row ==. signupId reg &&. endingEndsAt row <=. seconds now &&. isNothing_ (endingResumeStatus row)

-- Reconcile paid accounts even if a webhook never arrived. Final states only need their end date once.
subscriptionsToCheck :: Database -> IO (Result [Text])
subscriptionsToCheck database = openPortal database $ Right <$> runSelectReturningList (select accounts)
  where
    accounts = paidSubscription <$> filter_ check (all_ (dbWebSubscriptions schema))
    check paid = exists_ (filter_ (started paid) (all_ (dbWebRegistrations schema))) &&. not_ (finished paid)
    started paid row = signupId row ==. paidRegistration paid &&. isJust_ (signupUserId row)
    finished paid = paidState paid `in_` [val_ "cancelled", val_ "finished"] &&.
      exists_ (filter_ (\row -> endingRegistration row ==. paidRegistration paid) (all_ (dbWebServiceEnds schema)))

accountView :: Database -> Text -> Maybe Text -> IO (Result AccountView)
accountView database phone domain = openPortal database $ runSelectReturningList (select current) >>= details
  where
    details active = pending >>= either (pure . Left) (assemble active)
    assemble active rows = build <$> runSelectReturningList (select verifiedMailbox) <*> traverse preferences active <*> billing
      where
        build mailbox options = view (zip active options) rows mailbox
        billing = maybe (pure Nothing) (billingFor . registrationId) (listToMaybe rows)
    pending = registrationsWhere (\row -> signupPhone row ==. val_ phone &&. verified row)
    current = filter_ (\row -> userPhone row ==. val_ phone) (all_ (dbUsers schema)) >>= withAccounts
    withAccounts user = fields <$> enterprise <*> line <*> signup <*> box >>= activeOnly
      where
        enterprise = leftJoin_ (all_ (dbEnterpriseAccounts schema)) (\row -> enterpriseUserId row ==. userId user)
        line = leftJoin_ (allFromView_ (dbUserSipAccounts schema)) (\row -> assignedUserId row ==. userId user)
        signup = leftJoin_ (all_ (dbWebRegistrations schema)) (\row -> signupPhone row ==. userPhone user &&. verified row)
        box = leftJoin_ (all_ (dbWebEmailAccounts schema)) (\row -> mailboxUserId row ==. userId user)
        fields plan sip reg mailbox = (user, isJust_ (enterpriseUserId plan), assignedSipNumber sip, reg, mailbox)
    activeOnly (user, enterprise, number, signup, box) =
      (user, enterprise, number, signupEmail signup, box) <$ guard_ (isNothing_ (signupStatus signup) ||. signupStatus signup ==. just_ (val_ "active"))
    verifiedMailbox = all_ (dbWebEmailAccounts schema) >>= withRegistration
    withRegistration box = (mailboxPrefix box, mailboxPrefixChosen box, mailboxEmail box) <$ join_ (dbWebRegistrations schema) registeredBox
      where registeredBox row = signupUserId row ==. just_ (mailboxUserId box) &&. signupPhone row ==. val_ phone &&. verified row
    preferences (user, _, _, _, _) = Map.fromList . map (\row -> (preferenceName row, preferenceValue row)) <$> runSelectReturningList
      (select (filter_ (\row -> preferenceUserId row ==. val_ (userId user) &&. preferenceName row `in_` [val_ "OPENAI_LIVE_VOICE", val_ "PHONE_ASSISTANT_DEFAULT_LANGUAGE"]) (all_ (dbUserSettings schema))))
    view [((user, enterprise, number, signupAddress, box), options)] rows _ bill =
      let email = (box >>= mailboxEmail) <|> join signupAddress
          address = emailAddress <$> domain <*> fmap mailboxPrefix box
          plan = if enterprise then "Enterprise" else userType user
          option name = Map.findWithDefault "" name options
      in Right (AccountView (userName user) (userPhone user) plan email "active" number (isJust (box >>= mailboxEmail)) address
           (any mailboxPrefixChosen box) (option "OPENAI_LIVE_VOICE") (option "PHONE_ASSISTANT_DEFAULT_LANGUAGE") Nothing
           (not enterprise && not (null rows)) (not enterprise && any canCancel bill) (billingState <$> bill) (bill >>= serviceEnd))
    view [] [reg] mailbox bill = Right (AccountView (registrationName reg) phone (Accounts.planName (registrationPlan reg)) (confirmed mailbox <|> registrationEmail reg)
      (registrationStatus reg) Nothing (isJust (confirmed mailbox)) (pendingAddress mailbox) (or [chosen | (_, chosen, _) <- mailbox]) "" ""
      (registrationPrefix reg) True (isJust (registrationUser reg) && any canCancel bill) (billingState <$> bill) (bill >>= serviceEnd))
    view _ _ _ _ = Left (failure "account_not_found")
    pendingAddress mailbox = listToMaybe [emailAddress name prefix | Just name <- [domain], (prefix, _, _) <- mailbox]
    confirmed mailbox = listToMaybe [email | (_, _, Just email) <- mailbox]

setUserSetting :: AccountStore -> Text -> Text -> IO (Result ())
setUserSetting store name value = openPortal (accountDatabase store) $
  Right <$> runInsert (Full.insert (dbUserSettings schema) (insertValues [Preference (accountStoreId store) name value])
    (onConflict (conflictingFields (\row -> (preferenceUserId row, preferenceName row))) (onConflictUpdateSet (\row new -> preferenceValue row <-. preferenceValue new))))

-- The account of the signed-in phone. A paid Pro account waiting for its number already has its addresses.
withEmailAccount :: Database -> WebSession -> (Text -> Pg (Result a)) -> IO (Result a)
withEmailAccount database session action = openPortal database $
  runSelectReturningList (select (userId <$> filter_ hasMailbox (all_ (dbUsers schema)))) >>= oneAccount action
  where
    hasMailbox user = userPhone user ==. val_ (sessionPhone session)
      &&. not_ (registered (\row -> verified row &&. signupStatus row ==. val_ "expired") user)
      &&. exists_ (filter_ (\row -> mailboxUserId row ==. userId user) (all_ (dbWebEmailAccounts schema)))

-- Only an active account can use paid services.
activeRows :: Text -> Q Postgres Schema s (UserT (QExpr Postgres s))
activeRows phone = filter_ active (all_ (dbUsers schema))
  where active user = userPhone user ==. val_ phone &&. serviceActive user

activeUsers :: Text -> Pg [Text]
activeUsers phone = runSelectReturningList (select (userId <$> activeRows phone))

activeAccountFor :: Database -> WebSession -> IO (Result AccountStore)
activeAccountFor database session = openPortal database $
  fmap (AccountStore database) . firstOrFailure "account_not_active" <$> activeUsers (sessionPhone session)

chooseEmailUsername :: Database -> WebSession -> Text -> IO (Result Text)
chooseEmailUsername database session username = withEmailAccount database session choose
  where
    choose user = runSelectReturningList (select (mailboxPrefixChosen <$> filter_ (\row -> mailboxUserId row ==. val_ user) (all_ (dbWebEmailAccounts schema)))) >>= updateChoice user
    updateChoice user [False] = claimed <$> runPgUpdateReturningList (updateReturning (dbWebEmailAccounts schema) claim (free user) mailboxUserId)
    updateChoice _ _ = pure (Left (failure "email_username_already_set"))
    claimed [_] = Right username
    claimed _ = Left (failure "email_username_taken")
    claim row = mconcat [mailboxPrefix row <-. val_ username, mailboxPrefixChosen row <-. val_ True]
    free user row = mailboxUserId row ==. val_ user &&. not_ (exists_ (filter_ (taken user) (all_ (dbWebEmailAccounts schema))))
    taken user other = lower_ (mailboxPrefix other) ==. lower_ (val_ username) &&. mailboxUserId other /=. val_ user

-- Sends a new code to the owner unless one went out within the resend wait; says whether it may go out.
renewCode :: CodeTable -> Limits -> WebSession -> Int -> Text -> Text -> Text -> Pg Bool
renewCode table limits session now target verifier owner = not . null <$>
  runPgInsertReturningList (insertReturning table (insertValues [code]) (onConflict (conflictingFields confirmOwner) (onConflictUpdateSetWhere renew resent)) (Just confirmOwner))
  where
    code = Confirm owner (sessionKey session) (Just target) (Just verifier) (fromIntegral now) (fromIntegral (now + limitCodeSeconds limits)) 0
    renew row new = mconcat
      [ confirmSession row <-. confirmSession new, confirmTarget row <-. confirmTarget new, confirmVerifier row <-. confirmVerifier new
      , confirmSentAt row <-. confirmSentAt new, confirmExpires row <-. confirmExpires new, confirmAttempts row <-. val_ 0 ]
    resent row _ = current_ (confirmSentAt row) <=. seconds (now - limitResendSeconds limits)

reserveIn :: CodeTable -> Limits -> WebSession -> Int -> Text -> Text -> Text -> Pg (Result ())
reserveIn table limits session now email verifier owner = runDelete (delete table expired)
  >> reserved <$> renewCode table limits session now email verifier owner
  where
    expired row = confirmExpires row <=. seconds now &&. confirmSentAt row <=. seconds (now - limitResendSeconds limits)
    reserved True = Right ()
    reserved False = Left (failure "verification_rate_limited")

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
verifyIn table limits session now code confirm owner = checkCode table limits session now code accept owner
  where
    accept email = runUpdate (update table spend (\row -> confirmOwner row ==. val_ owner)) *> confirm email
    spend row = mconcat [confirmTarget row <-. val_ Nothing, confirmVerifier row <-. val_ Nothing, confirmExpires row <-. val_ 0]

checkCode :: CodeTable -> Limits -> WebSession -> Int -> Text -> (Text -> Pg (Result a)) -> Text -> Pg (Result a)
checkCode table limits session now code confirm owner = liveCode table limits session now owner >>= check
  where
    check [(Just target, Just verifier)] | matches session code verifier = confirm target
    check [_] = rejected <$ countAttempt table owner
    check _ = pure rejected
    rejected = Left (failure "verification_invalid")

reserveEmailCode :: Database -> Limits -> WebSession -> Int -> Text -> Text -> IO (Result ())
reserveEmailCode database limits session now email verifier = withEmailAccount database session (reserveIn accountCodes limits session now email verifier)

verifyEmailCode :: Database -> Limits -> WebSession -> Int -> Text -> IO (Result Text)
verifyEmailCode database limits session now code = withEmailAccount database session $ \user ->
  verifyIn accountCodes limits session now code (confirm user) user
  where
    confirm user email = Right email <$ runUpdate (update (dbWebEmailAccounts schema) (\row -> mailboxEmail row <-. val_ (Just email)) (\row -> mailboxUserId row ==. val_ user))

-- The signed-in phone's registration while it waits for its email to be verified.
withSignup :: Database -> WebSession -> (Registration -> Pg (Result a)) -> IO (Result a)
withSignup database session action = openPortal database $ runExceptT $
  ExceptT (registrationsWhere awaiting) >>= selectSignup
  where
    awaiting row = signupPhone row ==. val_ (sessionPhone session) &&. verified row &&. signupStatus row ==. val_ "awaiting_email"
    selectSignup [reg] = ExceptT (action reg)
    selectSignup _ = except (Left (failure "email_not_required"))

-- The signup's address is saved with each code that goes out to it.
reserveSignupEmailCode :: Database -> Limits -> WebSession -> Int -> Text -> Text -> IO (Result Text)
reserveSignupEmailCode database limits session now email verifier = withSignup database session (reserve . registrationId)
  where
    reserve ident = reserveIn signupCodes limits session now email verifier ident >>= traverse (save ident)
    save ident () = email <$ runUpdate (update (dbWebRegistrations schema) setEmail (\row -> signupId row ==. val_ ident))
    setEmail row = signupEmail row <-. val_ (Just email)

-- Returns the registration's next status, awaiting payment.
verifySignupEmailCode :: Database -> Limits -> WebSession -> Int -> Text -> IO (Result Text)
verifySignupEmailCode database limits session now code = withSignup database session $ \reg ->
  verifyIn signupCodes limits session now code (confirm reg) (registrationId reg)
  where
    confirm reg email = runUpdate (update (dbWebRegistrations schema) (verifiedEmail email) (\row -> signupId row ==. val_ (registrationId reg)))
      *> (Right . registrationStatus <$> settleRegistration reg "awaiting_payment" now)
    verifiedEmail email row = mconcat [signupEmail row <-. val_ (Just email), signupEmailVerifiedAt row <-. val_ (Just (fromIntegral now))]

withActiveUser :: Database -> WebSession -> (Text -> Pg (Result a)) -> IO (Result a)
withActiveUser database session action = openPortal database $ activeUsers (sessionPhone session) >>= oneAccount action

oneAccount :: (Text -> Pg (Result a)) -> [Text] -> Pg (Result a)
oneAccount action [user] = action user
oneAccount _ _ = pure (Left (failure "account_not_active"))

-- A new registered phone is reserved for this session; nothing changes until
-- the SMS code sent to that new number comes back (verifyPhoneCode). Accounts
-- with their own number are excluded: their mobile is rendered into the
-- Asterisk dialplan, so a change there goes through the installer.
reservePhoneCode :: Database -> Limits -> WebSession -> Int -> Text -> Text -> IO (Result ())
reservePhoneCode database limits session now phone verifier = withActiveUser database session reserve
  where
    reserve user = ((,,) <$> accountEligible phone <*> recent <*> dedicated user) >>= renew user
    recent = runSelectReturningList (select (limit_ 1 (sentId <$> filter_ sentRecently (all_ (dbWebSmsSends schema)))))
    sentRecently row = sentPhone row ==. val_ phone &&. sentSentAt row >. seconds cutoff
    cutoff = now - limitResendSeconds limits
    dedicated user = runSelectReturningList (select (ownedNumber <$> filter_ (\row -> ownedUserId row ==. val_ user) (all_ (dbProSipAccounts schema))))
    renew _ (_, _, _ : _) = pure (Left (failure "phone_change_unavailable"))
    renew _ (True, _, _) = pure (Left (failure "phone_in_use"))
    renew _ (_, _ : _, _) = pure limited
    renew user _ = renewCode (dbWebPhoneCodes schema) limits session now phone verifier user >>= record user
    record user True = Right <$> recordSend phone user now "text"
    record _ False = pure limited
    limited = Left (failure "verification_rate_limited")

-- On the right code the account, its registration and its signed-in sessions
-- all move to the new number in one transaction.
verifyPhoneCode :: Database -> Limits -> WebSession -> Int -> Text -> IO (Result Text)
verifyPhoneCode database limits session now code = withActiveUser database session verify
  where
    codes = dbWebPhoneCodes schema
    old = sessionPhone session
    verify user = checkCode codes limits session now code (confirm user) user
    confirm user phone = accountEligible phone >>= change user phone
    change _ _ True = pure (Left (failure "phone_in_use"))
    change user phone False = Right phone <$ move
      where
        move = runUpdate (update (dbUsers schema) (\row -> userPhone row <-. val_ phone) (\row -> userId row ==. val_ user))
          *> runUpdate (update (dbWebRegistrations schema) (\row -> signupPhone row <-. val_ phone) (\row -> signupPhone row ==. val_ old))
          *> runUpdate (update (dbWebSessions schema) (\row -> loginPhone row <-. val_ phone) (\row -> loginPhone row ==. val_ old))
          *> runDelete (delete codes (\row -> confirmOwner row ==. val_ user))

enterpriseUserFor :: Database -> WebSession -> IO (Result (Text, Text))
enterpriseUserFor database session = openPortal database $
  firstOrFailure "enterprise_required" <$> runSelectReturningList (select (activeRows (sessionPhone session) >>= enterprise))
  where
    enterprise user = (userId user, userPinHash user) <$ join_ (dbEnterpriseAccounts schema) (\row -> enterpriseUserId row ==. userId user)

saveOAuth :: Database -> Text -> WebSession -> Text -> Text -> Text -> Int -> IO (Result ())
saveOAuth database state session user service verifier expires = openPortal database $
  runDelete (delete (dbWebOauth schema) previous) *> (Right <$> runInsert (insert (dbWebOauth schema) (insertValues [flow])))
  where
    previous row = flowSession row ==. val_ (sessionKey session) &&. flowService row ==. val_ service
    flow = Flow (pkceChallenge state) (sessionKey session) user service verifier (fromIntegral expires)

takeOAuth :: Database -> Text -> WebSession -> Text -> Int -> IO (Result (Text, Text))
takeOAuth database state session user now = openPortal database $
  expire *> (firstOrFailure "oauth_attempt_expired" <$> attempt) <* runDelete (delete (dbWebOauth schema) this)
  where
    expire = runDelete (delete (dbWebOauth schema) (\row -> flowExpires row <=. seconds now))
    attempt = runSelectReturningList (select (details <$> filter_ requested (all_ (dbWebOauth schema))))
    details row = (flowService row, flowVerifier row)
    requested row = this row &&. flowUserId row ==. val_ user
    this row = flowState row ==. val_ (pkceChallenge state) &&. flowSession row ==. val_ (sessionKey session)

claimMail :: Database -> MailQueue -> IO (Result (Maybe Mail))
claimMail database queue = openPortal database $
  runSelectReturningOne (select (limit_ 1 (orderBy_ oldest waiting))) >>= claim
  where
    claim Nothing = pure (Right Nothing)
    claim (Just row) = traverse submitting (makeMail row)
    oldest (signup, _, _, _, _) = asc_ (signupVerifiedAt signup)
    submitting item = mark *> (attach <$> billingFor (registrationId (mailRegistration item)))
      where
        mark = runUpdate (update (queueTable queue) (\row -> queuedStatus row <-. val_ "submitting") (queuedFor item))
        attach bill = Just item {mailBilling = bill}
    queuedFor item row = queuedId row ==. val_ (registrationId (mailRegistration item))
    waiting = filter_ (\row -> queuedStatus row ==. val_ "pending") (all_ (queueTable queue)) >>= forQueue
    forQueue queued = registrations (eligible queued) >>= addresses
    eligible queued row = signupId row ==. queuedId queued &&. (val_ (queueName queue == "subscription") ||. signupStatus row /=. val_ "expired")
    addresses (signup, prefix) = details <$> line <*> box
      where
        line = leftJoin_ (allFromView_ (dbUserSipAccounts schema)) (\row -> just_ (assignedUserId row) ==. signupUserId signup)
        box = leftJoin_ (all_ (dbWebEmailAccounts schema)) (\row -> just_ (mailboxUserId row) ==. signupUserId signup)
        details sip mailbox = (signup, prefix, assignedSipNumber sip, mailboxPrefix mailbox, mailboxEmail mailbox)
    makeMail (row, prefix, number, address, email) = build <$> registrationRow (row, prefix)
      where build reg = Mail reg {registrationEmail = join email <|> registrationEmail reg} number address Nothing

finishMail :: Database -> MailQueue -> Text -> Text -> IO (Result ())
finishMail database queue ident status = openPortal database $
  Right <$> runUpdate (update (queueTable queue) (\row -> queuedStatus row <-. val_ status) (\row -> queuedId row ==. val_ ident))

firstOrFailure :: Text -> [a] -> Result a
firstOrFailure code = maybe (Left (failure code)) Right . listToMaybe
