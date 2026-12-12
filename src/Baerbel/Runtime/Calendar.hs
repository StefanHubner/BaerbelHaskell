{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.Calendar (module Baerbel.Core.Calendar, calendar) where

import Baerbel.Core.Calendar
import Baerbel.Core.Error ( Result )
import Baerbel.Core.JSON ( decodeValue )
import Baerbel.Core.ProviderConfig ( CalendarRules(..) )
import Baerbel.Runtime.Effects (Run)
import Baerbel.Runtime.Port.HTTP ( Send, requestJSON )
import Baerbel.Runtime.Provider
    ( Existing, Durable, Execute, boundedMap )
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import Data.Aeson hiding (Result)
import Data.Text ( Text )

readPages :: Int -> Int -> (PageState a -> IO (Result page)) -> (PageState a -> page -> PageStep a) -> IO (Pages a)
readPages pageLimit itemLimit fetch advance = loop initialPage
  where
    loop state
      | pageNumber state >= pageLimit || pageScanned state >= itemLimit = pure (Pages (pageItems state) PageLimit)
      | otherwise = fetch state >>= either (pure . Pages (pageItems state) . PageFailure) (step . advance state)
    step (Continue next) = loop next
    step (Finished results) = pure results

listCalendars :: CalendarRules -> Send -> IO (Pages CalendarEntry)
listCalendars rules send = readPages (calendarListPages rules) (calendarCalendarLimit rules) fetch (calendarPage rules)
  where fetch state = requestJSON send (calendarPageRequest rules state) (decodeValue "calendar_invalid_calendar_list")

listEvents :: CalendarRules -> Send -> TimeZones -> Period -> Text -> CalendarEntry -> IO (Pages CalendarEvent)
listEvents rules send zones period query entry = readPages (calendarEventPages rules) (calendarEventScanLimit rules) fetch advance
  where
    first = periodStart period
    lastTime = periodEnd period
    advance = eventPage rules zones first lastTime entry
    fetch state = requestJSON send (eventPageRequest rules first lastTime query entry state) (decodeValue "calendar_invalid_response")

scan :: CalendarRules -> Send -> TimeZones -> Period -> Text -> Text -> IO ([CalendarEvent], Coverage)
scan rules send zones period query selection = listCalendars rules send >>= scanDiscovered
  where
    scanDiscovered (Pages calendars end) = scanResults end selectionError <$> boundedMap (calendarConcurrency rules) scanOne tasks
      where
        (entries, selectionError) = selectCalendars rules selection calendars
        tasks = scheduleScans rules selectionError entries
    scanOne (entry, Just reason) = pure ([], row rules entry "skipped" (Just reason))
    scanOne (entry, Nothing) = scannedCalendar rules entry <$> listEvents rules send zones period query entry

createEvent :: CalendarRules -> Send -> Durable -> Existing -> TimeZones -> Text -> CreateRequest -> IO (Result Value)
createEvent rules send durable existing zones requestId request = runExceptT (previous >>= maybe create pure)
  where
    previous = ExceptT (existing requestId "calendar_create" normalized)
    args = createArguments request
    normalized = toJSON args
    resource = creationResource rules requestId args
    commit = ExceptT (durable requestId "calendar_create" normalized operation)
    create :: Run Value
    create
      | createAllowConflicts args = commit
      | otherwise = checkConflicts
    checkConflicts :: Run Value
    checkConflicts = lift inspection >>= maybe commit pure . conflictResult rules
    inspection = scan rules send zones (createPeriod request) "" ""
    operation = requestJSON send wire (creationReceipt rules zones (createPeriod request) resource)
      where wire = creationRequest rules resource

calendar :: CalendarRules -> Send -> Durable -> Existing -> TimeZones -> Execute
calendar rules send durable existing zones name arguments requestId = runExceptT (except prepared >>= execute)
  where
    prepared = prepareCommand rules zones name arguments
    execute :: CalendarCommand -> Run Value
    execute (ReadAgenda request) = agenda rules request <$> lift events
      where
        args = agendaArguments request
        events = scan rules send zones (agendaPeriod request) (searchQuery args) (searchCalendar args)
    execute (CreateEvent request) = ExceptT (createEvent rules send durable existing zones requestId request)
