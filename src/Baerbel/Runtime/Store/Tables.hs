{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE TypeFamilies #-}
-- The tables of config/schema.sql. A field's column is its name without its first word, in snake case.
module Baerbel.Runtime.Store.Tables where

import Data.Aeson (Value)
import Data.Int (Int64)
import Data.Text (Text)
import Data.Time (Day, UTCTime)
import Database.Beam
    ( Beamable, Columnar, Database, DatabaseSettings, Generic, Q, QExpr, Table(..), TableEntity, (&&.), (/=.), (==.), all_, dbModification
    , defaultDbSettings, exists_, fieldNamed, filter_, isJust_, modifyTableFields, not_, tableModification, val_, withDbModification )
import Database.Beam.Postgres (PgJSONB, Postgres)
import Database.Beam.Schema.Tables (ViewEntity)

data UserT f = User
  { userId :: Columnar f Text, userType :: Columnar f Text, userName :: Columnar f Text, userPhone :: Columnar f Text
  , userPinHash :: Columnar f Text, userMemoryUpdatedAt :: Columnar f (Maybe Text) }
  deriving (Generic, Beamable)

instance Table UserT where
  newtype PrimaryKey UserT f = UserKey (Columnar f Text) deriving (Generic, Beamable)
  primaryKey = UserKey . userId

newtype EnterpriseT f = Enterprise {enterpriseUserId :: Columnar f Text} deriving (Generic, Beamable)

instance Table EnterpriseT where
  newtype PrimaryKey EnterpriseT f = EnterpriseKey (Columnar f Text) deriving (Generic, Beamable)
  primaryKey = EnterpriseKey . enterpriseUserId

data PreferenceT f = Preference
  {preferenceUserId :: Columnar f Text, preferenceName :: Columnar f Text, preferenceValue :: Columnar f Text}
  deriving (Generic, Beamable)

instance Table PreferenceT where
  data PrimaryKey PreferenceT f = PreferenceKey (Columnar f Text) (Columnar f Text) deriving (Generic, Beamable)
  primaryKey row = PreferenceKey (preferenceUserId row) (preferenceName row)

data OauthClientT f = OauthClient {oauthClientId :: Columnar f Text, oauthClientSecret :: Columnar f Text}
  deriving (Generic, Beamable)

instance Table OauthClientT where
  newtype PrimaryKey OauthClientT f = OauthClientKey (Columnar f Text) deriving (Generic, Beamable)
  primaryKey = OauthClientKey . oauthClientId

data GrantT f = Grant
  {grantUserId :: Columnar f Text, grantId :: Columnar f Int64, grantClientId :: Columnar f Text, grantRefreshToken :: Columnar f Text}
  deriving (Generic, Beamable)

instance Table GrantT where
  data PrimaryKey GrantT f = GrantKey (Columnar f Text) (Columnar f Int64) deriving (Generic, Beamable)
  primaryKey row = GrantKey (grantUserId row) (grantId row)

data ScopeT f = Scope {scopeUserId :: Columnar f Text, scopeGrantId :: Columnar f Int64, scopeName :: Columnar f Text}
  deriving (Generic, Beamable)

instance Table ScopeT where
  data PrimaryKey ScopeT f = ScopeKey (Columnar f Text) (Columnar f Int64) (Columnar f Text) deriving (Generic, Beamable)
  primaryKey row = ScopeKey (scopeUserId row) (scopeGrantId row) (scopeName row)

data LinkT f = Link {linkUserId :: Columnar f Text, linkService :: Columnar f Text, linkGrantId :: Columnar f Int64}
  deriving (Generic, Beamable)

instance Table LinkT where
  data PrimaryKey LinkT f = LinkKey (Columnar f Text) (Columnar f Text) deriving (Generic, Beamable)
  primaryKey row = LinkKey (linkUserId row) (linkService row)

data MemoryT f = Memory {memoryUserId :: Columnar f Text, memoryKey :: Columnar f Text, memoryValue :: Columnar f Text}
  deriving (Generic, Beamable)

instance Table MemoryT where
  data PrimaryKey MemoryT f = MemoryKey (Columnar f Text) (Columnar f Text) deriving (Generic, Beamable)
  primaryKey row = MemoryKey (memoryUserId row) (memoryKey row)

data DeliveryT f = Delivery
  { deliveryUserId :: Columnar f Text, deliveryService :: Columnar f Text, deliveryRequestId :: Columnar f Text
  , deliveryFingerprint :: Columnar f Text, deliveryResult :: Columnar f Text, deliveryCreatedAt :: Columnar f UTCTime }
  deriving (Generic, Beamable)

instance Table DeliveryT where
  data PrimaryKey DeliveryT f = DeliveryKey (Columnar f Text) (Columnar f Text) (Columnar f Text) deriving (Generic, Beamable)
  primaryKey row = DeliveryKey (deliveryUserId row) (deliveryService row) (deliveryRequestId row)

data TextReceiptT f = TextReceipt
  { textUserId :: Columnar f Text, textRequestId :: Columnar f Text, textFingerprint :: Columnar f Text
  , textStatus :: Columnar f Text, textCreatedAt :: Columnar f UTCTime, textKind :: Columnar f Text, textFallback :: Columnar f Bool }
  deriving (Generic, Beamable)

instance Table TextReceiptT where
  data PrimaryKey TextReceiptT f = TextReceiptKey (Columnar f Text) (Columnar f Text) deriving (Generic, Beamable)
  primaryKey row = TextReceiptKey (textUserId row) (textRequestId row)

data SavedCursorT f = SavedCursor
  { savedUserId :: Columnar f Text, savedFileKey :: Columnar f Text, savedPosition :: Columnar f Int64
  , savedAnchorLength :: Columnar f Int64, savedAnchor :: Columnar f Text }
  deriving (Generic, Beamable)

instance Table SavedCursorT where
  data PrimaryKey SavedCursorT f = SavedCursorKey (Columnar f Text) (Columnar f Text) deriving (Generic, Beamable)
  primaryKey row = SavedCursorKey (savedUserId row) (savedFileKey row)

data BookT f = Book
  { bookUserId :: Columnar f Text, bookNameKey :: Columnar f Text, bookName :: Columnar f Text
  , bookNumber :: Columnar f Text, bookLabel :: Columnar f Text }
  deriving (Generic, Beamable)

instance Table BookT where
  data PrimaryKey BookT f = BookKey (Columnar f Text) (Columnar f Text) (Columnar f Text) deriving (Generic, Beamable)
  primaryKey row = BookKey (bookUserId row) (bookNameKey row) (bookNumber row)

data LogT f = Log
  { logId :: Columnar f Int64, logUserId :: Columnar f Text, logAt :: Columnar f UTCTime, logLevel :: Columnar f Text
  , logKind :: Columnar f Text, logCallId :: Columnar f (Maybe Text), logEvent :: Columnar f Text
  , logSubject :: Columnar f (Maybe Text), logSummary :: Columnar f Text }
  deriving (Generic, Beamable)

instance Table LogT where
  newtype PrimaryKey LogT f = LogKey (Columnar f Int64) deriving (Generic, Beamable)
  primaryKey = LogKey . logId

data MeterT f = Meter
  { meterId :: Columnar f Int64, meterUserId :: Columnar f Text, meterAt :: Columnar f UTCTime, meterKind :: Columnar f Text
  , meterCallId :: Columnar f (Maybe Text), meterSeconds :: Columnar f Int64 }
  deriving (Generic, Beamable)

instance Table MeterT where
  newtype PrimaryKey MeterT f = MeterKey (Columnar f Int64) deriving (Generic, Beamable)
  primaryKey = MeterKey . meterId

data TokenT f = Token
  { tokenId :: Columnar f Int64, tokenUserId :: Columnar f Text, tokenAt :: Columnar f UTCTime, tokenService :: Columnar f Text
  , tokenCallId :: Columnar f (Maybe Text), tokenInputTokens :: Columnar f Int64, tokenOutputTokens :: Columnar f Int64 }
  deriving (Generic, Beamable)

instance Table TokenT where
  newtype PrimaryKey TokenT f = TokenKey (Columnar f Int64) deriving (Generic, Beamable)
  primaryKey = TokenKey . tokenId

data TraceT f = Trace
  { traceId :: Columnar f Int64, traceUserId :: Columnar f Text, traceAt :: Columnar f UTCTime
  , traceCallId :: Columnar f (Maybe Text), traceEvent :: Columnar f Text, traceFields :: Columnar f (PgJSONB Value) }
  deriving (Generic, Beamable)

instance Table TraceT where
  newtype PrimaryKey TraceT f = TraceKey (Columnar f Int64) deriving (Generic, Beamable)
  primaryKey = TraceKey . traceId

data LineT f = Line {lineNumber :: Columnar f Text, lineUsername :: Columnar f Text, linePassword :: Columnar f Text}
  deriving (Generic, Beamable)

instance Table LineT where
  newtype PrimaryKey LineT f = LineKey (Columnar f Text) deriving (Generic, Beamable)
  primaryKey = LineKey . lineNumber

data SharedT f = Shared {sharedUserType :: Columnar f Text, sharedNumber :: Columnar f Text}
  deriving (Generic, Beamable)

instance Table SharedT where
  newtype PrimaryKey SharedT f = SharedKey (Columnar f Text) deriving (Generic, Beamable)
  primaryKey = SharedKey . sharedUserType

data OwnedT f = Owned {ownedUserId :: Columnar f Text, ownedNumber :: Columnar f Text}
  deriving (Generic, Beamable)

instance Table OwnedT where
  newtype PrimaryKey OwnedT f = OwnedKey (Columnar f Text) deriving (Generic, Beamable)
  primaryKey = OwnedKey . ownedUserId

data OutboundT f = Outbound {outboundNumber :: Columnar f Text, outboundPassword :: Columnar f Text}
  deriving (Generic, Beamable)

instance Table OutboundT where
  newtype PrimaryKey OutboundT f = OutboundKey (Columnar f Text) deriving (Generic, Beamable)
  primaryKey = OutboundKey . outboundNumber

-- The view of every account's own number: its Pro line or its plan's shared line.
data AssignedT f = Assigned {assignedUserId :: Columnar f Text, assignedSipNumber :: Columnar f Text}
  deriving (Generic, Beamable)

data SignupT f = SignupRow
  { signupId :: Columnar f Text, signupName :: Columnar f Text, signupPhone :: Columnar f Text, signupPlan :: Columnar f Text
  , signupEmail :: Columnar f (Maybe Text), signupStatus :: Columnar f Text, signupUserId :: Columnar f (Maybe Text)
  , signupBrowser :: Columnar f Text, signupCreatedAt :: Columnar f Int64, signupVerifiedAt :: Columnar f (Maybe Int64)
  , signupEmailVerifiedAt :: Columnar f (Maybe Int64) }
  deriving (Generic, Beamable)

instance Table SignupT where
  newtype PrimaryKey SignupT f = SignupKey (Columnar f Text) deriving (Generic, Beamable)
  primaryKey = SignupKey . signupId

data ChosenT f = Chosen {chosenRegistration :: Columnar f Text, chosenPrefix :: Columnar f Text}
  deriving (Generic, Beamable)

instance Table ChosenT where
  newtype PrimaryKey ChosenT f = ChosenKey (Columnar f Text) deriving (Generic, Beamable)
  primaryKey = ChosenKey . chosenRegistration

data PaidT f = Paid
  { paidRegistration :: Columnar f Text, paidSubscription :: Columnar f Text, paidSetupOrder :: Columnar f Text
  , paidState :: Columnar f Text, paidChecked :: Columnar f Int64 }
  deriving (Generic, Beamable)

instance Table PaidT where
  newtype PrimaryKey PaidT f = PaidKey (Columnar f Text) deriving (Generic, Beamable)
  primaryKey = PaidKey . paidRegistration

data EndingT f = Ending
  { endingRegistration :: Columnar f Text, endingEndsAt :: Columnar f Int64, endingResumeStatus :: Columnar f (Maybe Text) }
  deriving (Generic, Beamable)

instance Table EndingT where
  newtype PrimaryKey EndingT f = EndingKey (Columnar f Text) deriving (Generic, Beamable)
  primaryKey = EndingKey . endingRegistration

-- A mail a settled signup sends, waiting or sent.
data QueuedT f = Queued {queuedId :: Columnar f Text, queuedStatus :: Columnar f Text}
  deriving (Generic, Beamable)

instance Table QueuedT where
  newtype PrimaryKey QueuedT f = QueuedKey (Columnar f Text) deriving (Generic, Beamable)
  primaryKey = QueuedKey . queuedId

-- A code sent to a phone to sign in or sign up, for the browser that asked for it.
data PendingT f = Pending
  { pendingId :: Columnar f Text, pendingKind :: Columnar f Text, pendingBrowser :: Columnar f Text, pendingPhone :: Columnar f Text
  , pendingVerifier :: Columnar f Text, pendingExpires :: Columnar f Int64, pendingAttempts :: Columnar f Int64 }
  deriving (Generic, Beamable)

instance Table PendingT where
  newtype PrimaryKey PendingT f = PendingKey (Columnar f Text) deriving (Generic, Beamable)
  primaryKey = PendingKey . pendingId

data SentT f = Sent
  { sentId :: Columnar f Int64, sentPhone :: Columnar f Text, sentRequester :: Columnar f Text, sentSentAt :: Columnar f Int64
  , sentChannel :: Columnar f Text }
  deriving (Generic, Beamable)

instance Table SentT where
  newtype PrimaryKey SentT f = SentKey (Columnar f Int64) deriving (Generic, Beamable)
  primaryKey = SentKey . sentId

data LoginT f = Login
  {loginToken :: Columnar f Text, loginPhone :: Columnar f Text, loginIssued :: Columnar f Int64, loginExpires :: Columnar f Int64}
  deriving (Generic, Beamable)

instance Table LoginT where
  newtype PrimaryKey LoginT f = LoginKey (Columnar f Text) deriving (Generic, Beamable)
  primaryKey = LoginKey . loginToken

data FlowT f = Flow
  { flowState :: Columnar f Text, flowSession :: Columnar f Text, flowUserId :: Columnar f Text, flowService :: Columnar f Text
  , flowVerifier :: Columnar f Text, flowExpires :: Columnar f Int64 }
  deriving (Generic, Beamable)

instance Table FlowT where
  newtype PrimaryKey FlowT f = FlowKey (Columnar f Text) deriving (Generic, Beamable)
  primaryKey = FlowKey . flowState

data MailboxT f = Mailbox
  { mailboxUserId :: Columnar f Text, mailboxPrefix :: Columnar f Text, mailboxEmail :: Columnar f (Maybe Text)
  , mailboxPrefixChosen :: Columnar f Bool }
  deriving (Generic, Beamable)

instance Table MailboxT where
  newtype PrimaryKey MailboxT f = MailboxKey (Columnar f Text) deriving (Generic, Beamable)
  primaryKey = MailboxKey . mailboxUserId

-- A code sent to confirm a new phone or email for its owner: an account or a signup.
data ConfirmT f = Confirm
  { confirmOwner :: Columnar f Text, confirmSession :: Columnar f Text, confirmTarget :: Columnar f (Maybe Text)
  , confirmVerifier :: Columnar f (Maybe Text), confirmSentAt :: Columnar f Int64, confirmExpires :: Columnar f Int64
  , confirmAttempts :: Columnar f Int64 }
  deriving (Generic, Beamable)

instance Table ConfirmT where
  newtype PrimaryKey ConfirmT f = ConfirmKey (Columnar f Text) deriving (Generic, Beamable)
  primaryKey = ConfirmKey . confirmOwner

data InboxT f = Inbox
  { inboxUserId :: Columnar f Text, inboxMessageId :: Columnar f Text, inboxBucket :: Columnar f Text
  , inboxObjectKey :: Columnar f Text, inboxArrived :: Columnar f UTCTime, inboxSender :: Columnar f Text
  , inboxSubject :: Columnar f Text }
  deriving (Generic, Beamable)

instance Table InboxT where
  data PrimaryKey InboxT f = InboxKey (Columnar f Text) (Columnar f Text) deriving (Generic, Beamable)
  primaryKey row = InboxKey (inboxUserId row) (inboxMessageId row)

data OutgoingT f = Outgoing
  {outgoingUserId :: Columnar f Text, outgoingActionId :: Columnar f Text, outgoingCreated :: Columnar f UTCTime, outgoingDay :: Columnar f Day}
  deriving (Generic, Beamable)

instance Table OutgoingT where
  data PrimaryKey OutgoingT f = OutgoingKey (Columnar f Text) (Columnar f Text) deriving (Generic, Beamable)
  primaryKey row = OutgoingKey (outgoingUserId row) (outgoingActionId row)

-- A forward is addressed to an installation alias, independently of any account inbox.
data ForwardT f = Forward
  { forwardBucket :: Columnar f Text, forwardMessageId :: Columnar f Text, forwardOutcome :: Columnar f Text
  , forwardExpires :: Columnar f UTCTime }
  deriving (Generic, Beamable)

instance Table ForwardT where
  data PrimaryKey ForwardT f = ForwardKey (Columnar f Text) (Columnar f Text) deriving (Generic, Beamable)
  primaryKey row = ForwardKey (forwardBucket row) (forwardMessageId row)

data Schema f = Schema
  { dbUsers :: f (TableEntity UserT), dbEnterpriseAccounts :: f (TableEntity EnterpriseT)
  , dbUserSettings :: f (TableEntity PreferenceT), dbOauthClients :: f (TableEntity OauthClientT)
  , dbGoogleGrants :: f (TableEntity GrantT), dbGoogleGrantScopes :: f (TableEntity ScopeT)
  , dbGoogleConnections :: f (TableEntity LinkT), dbUserMemory :: f (TableEntity MemoryT)
  , dbDeliveryReceipts :: f (TableEntity DeliveryT), dbSmsReceipts :: f (TableEntity TextReceiptT)
  , dbEventCursors :: f (TableEntity SavedCursorT), dbAddressBook :: f (TableEntity BookT)
  , dbAccountLog :: f (TableEntity LogT), dbUsageEvents :: f (TableEntity MeterT), dbApiUsage :: f (TableEntity TokenT)
  , dbCallTrace :: f (TableEntity TraceT)
  , dbSipAccounts :: f (TableEntity LineT), dbSharedSipAccounts :: f (TableEntity SharedT)
  , dbProSipAccounts :: f (TableEntity OwnedT), dbSipOutboundCredentials :: f (TableEntity OutboundT)
  , dbUserSipAccounts :: f (ViewEntity AssignedT)
  , dbWebRegistrations :: f (TableEntity SignupT), dbWebProPrefixes :: f (TableEntity ChosenT)
  , dbWebSubscriptions :: f (TableEntity PaidT), dbWebRegistrationMail :: f (TableEntity QueuedT)
  , dbWebServiceEnds :: f (TableEntity EndingT), dbWebSubscriptionMail :: f (TableEntity QueuedT)
  , dbWebWelcomeMail :: f (TableEntity QueuedT), dbWebCodes :: f (TableEntity PendingT), dbWebSmsSends :: f (TableEntity SentT)
  , dbWebSessions :: f (TableEntity LoginT), dbWebOauth :: f (TableEntity FlowT)
  , dbWebEmailAccounts :: f (TableEntity MailboxT), dbWebPhoneCodes :: f (TableEntity ConfirmT)
  , dbWebEmailCodes :: f (TableEntity ConfirmT), dbWebSignupEmailCodes :: f (TableEntity ConfirmT)
  , dbWebMailInbox :: f (TableEntity InboxT), dbWebMailSends :: f (TableEntity OutgoingT)
  , dbMailForwards :: f (TableEntity ForwardT) }
  deriving (Generic, Database Postgres)

-- The columns whose names the field rule cannot give.
schema :: DatabaseSettings Postgres Schema
schema = defaultDbSettings `withDbModification` dbModification
  { dbUsers = modifyTableFields tableModification {userType = fieldNamed "user_type"}
  , dbGoogleGrants = modifyTableFields tableModification {grantId = fieldNamed "grant_id"}
  , dbGoogleGrantScopes = modifyTableFields tableModification {scopeName = fieldNamed "scope"}
  , dbWebPhoneCodes = confirming "user_id" "phone"
  , dbWebEmailCodes = confirming "user_id" "email"
  , dbWebSignupEmailCodes = confirming "registration" "email" }
  where
    confirming owner target = modifyTableFields tableModification {confirmOwner = fieldNamed owner, confirmTarget = fieldNamed target}

-- Whether the user's phone has a signup in the given state.
registered :: (SignupT (QExpr Postgres s) -> QExpr Postgres s Bool) -> UserT (QExpr Postgres s) -> QExpr Postgres s Bool
registered state user = exists_ (filter_ (\signup -> signupPhone signup ==. userPhone user &&. state signup) (all_ (dbWebRegistrations schema)))

verified :: SignupT (QExpr Postgres s) -> QExpr Postgres s Bool
verified = isJust_ . signupVerifiedAt

-- Operator accounts have no signup. Portal accounts can use the service only while active.
serviceActive :: UserT (QExpr Postgres s) -> QExpr Postgres s Bool
serviceActive = not_ . registered inactive
  where inactive signup = verified signup &&. signupStatus signup /=. val_ "active"

serviceUser :: Text -> Q Postgres Schema s (UserT (QExpr Postgres s))
serviceUser ident = filter_ (\user -> userId user ==. val_ ident &&. serviceActive user) (all_ (dbUsers schema))
