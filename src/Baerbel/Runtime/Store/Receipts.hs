{-# LANGUAGE FlexibleContexts #-}
-- What a send or a read already did, per account: Gmail and Calendar mutations, SMS and the PBX event file position.
module Baerbel.Runtime.Store.Receipts
  (reserveDelivery, readDelivery, writeDelivery, reserveText, writeText, loadCursor, saveCursor) where

import Baerbel.Core.Error (Result)
import Baerbel.Core.Events (Cursor(..))
import Baerbel.Core.SMS (Delivery(Skipped), Kind, kindText, resumeReservation)
import Baerbel.Runtime.Store.Database (AccountStore(..), transact)
import Baerbel.Runtime.Store.Tables
import Data.Text (Text)
import Database.Beam
    ( QExpr, (&&.), (<-.), (==.), all_, default_, filter_, insertExpressions, insertValues, primaryKey, runInsert, runSelectReturningList
    , runSelectReturningOne, runUpdate, select, update, val_ )
import Database.Beam.Backend.SQL.BeamExtensions (anyConflict, conflictingFields, onConflictDoNothing, onConflictUpdateAll)
import Database.Beam.Postgres (Pg, Postgres)
import Database.Beam.Postgres.Full (insert, insertReturning, onConflict, runPgInsertReturningList)

-- Reserves a mutation, or returns the fingerprint and result already saved under its request.
reserveDelivery :: AccountStore -> Text -> Text -> Text -> Text -> IO (Result [(Text, Text)])
reserveDelivery store service ident digest pending = transact "send_state_unavailable" (accountDatabase store) (added >>= existing)
  where
    added = runPgInsertReturningList (insertReturning (dbDeliveryReceipts schema) row (onConflict anyConflict onConflictDoNothing) (Just deliveryRequestId))
    existing [] = deliveries store service ident
    existing _ = pure []
    row = insertExpressions [Delivery (val_ (accountStoreId store)) (val_ service) (val_ ident) (val_ digest) (val_ pending) default_]

readDelivery :: AccountStore -> Text -> Text -> IO (Result [(Text, Text)])
readDelivery store service ident = transact "send_state_unavailable" (accountDatabase store) (deliveries store service ident)

writeDelivery :: AccountStore -> Text -> Text -> Text -> IO (Result ())
writeDelivery store service ident result = transact "send_state_unavailable" (accountDatabase store) $
  runUpdate (update (dbDeliveryReceipts schema) (\row -> deliveryResult row <-. val_ result) (delivery store service ident))

deliveries :: AccountStore -> Text -> Text -> Pg [(Text, Text)]
deliveries store service ident = runSelectReturningList $ select $
  fmap (\row -> (deliveryFingerprint row, deliveryResult row)) (filter_ (delivery store service ident) (all_ (dbDeliveryReceipts schema)))

delivery :: AccountStore -> Text -> Text -> DeliveryT (QExpr Postgres s) -> QExpr Postgres s Bool
delivery store service ident row =
  deliveryUserId row ==. val_ (accountStoreId store) &&. deliveryService row ==. val_ service &&. deliveryRequestId row ==. val_ ident

-- Reserves a text, or resumes one already reserved: Nothing means send it. An outcome text whose message failed
-- outright is sent as the fallback.
reserveText :: AccountStore -> Text -> Text -> Kind -> IO (Result (Maybe Delivery))
reserveText store ident digest kind = transact "sms_state_unavailable" (accountDatabase store) (active >>= reserve)
  where
    -- The PBX event reader can outlive a subscription.
    active = runSelectReturningOne (select (userId <$> serviceUser user))
    reserve Nothing = pure (Just Skipped)
    reserve (Just _) = added >>= existing
    added = runPgInsertReturningList (insertReturning (dbSmsReceipts schema) row (onConflict anyConflict onConflictDoNothing) (Just textRequestId))
    row = insertExpressions [TextReceipt (val_ user) (val_ ident) (val_ digest) (val_ "uncertain") default_ (val_ (kindText kind)) (val_ False)]
    existing [] = runSelectReturningList (select receipts) >>= resume . resumeReservation kind
    existing _ = pure Nothing
    receipts = details <$> filter_ mine (all_ (dbSmsReceipts schema))
    details saved = (textStatus saved, textKind saved, textFallback saved)
    resume Nothing = Nothing <$ runUpdate (update (dbSmsReceipts schema) fallback mine)
    resume status = pure status

    fallback saved = mconcat
      [textStatus saved <-. val_ "uncertain", textKind saved <-. val_ "outcome", textFallback saved <-. val_ True, textFingerprint saved <-. val_ digest]
    mine saved = textUserId saved ==. val_ user &&. textRequestId saved ==. val_ ident
    user = accountStoreId store

writeText :: AccountStore -> Text -> Text -> IO (Result ())
writeText store ident status = transact "sms_state_unavailable" (accountDatabase store) $
  runUpdate (update (dbSmsReceipts schema) (\saved -> textStatus saved <-. val_ status) mine)
  where mine saved = textUserId saved ==. val_ (accountStoreId store) &&. textRequestId saved ==. val_ ident

-- The position, anchor length and anchor last read in one event file.
loadCursor :: AccountStore -> Text -> IO (Result [(Integer, Int, Text)])
loadCursor store key = fmap (map position) <$> transact "incoming_events_unavailable" (accountDatabase store) (runSelectReturningList (select (filter_ mine (all_ (dbEventCursors schema)))))
  where
    position saved = (fromIntegral (savedPosition saved), fromIntegral (savedAnchorLength saved), savedAnchor saved)
    mine saved = savedUserId saved ==. val_ (accountStoreId store) &&. savedFileKey saved ==. val_ key

saveCursor :: AccountStore -> Cursor -> IO (Result ())
saveCursor store cursor = transact "incoming_cursor_unavailable" (accountDatabase store) $
  runInsert (insert (dbEventCursors schema) row (onConflict (conflictingFields primaryKey) onConflictUpdateAll))
  where
    row = insertValues [SavedCursor (accountStoreId store) (cursorKey cursor) (fromIntegral (cursorPosition cursor))
      (fromIntegral (cursorLength cursor)) (cursorAnchor cursor)]
