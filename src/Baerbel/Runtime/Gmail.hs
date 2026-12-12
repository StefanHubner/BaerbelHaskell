{-# LANGUAGE OverloadedStrings #-}
module Baerbel.Runtime.Gmail (module Baerbel.Core.Gmail, GmailRules(..), gmail, gmailSession, mail, sendEnvelope, decodeSummaryHeaders, bodyText) where

import Baerbel.Core.Error (Result)
import Baerbel.Core.Gmail
import Baerbel.Core.JSON ( decodeValue )
import Baerbel.Core.ProviderConfig ( GmailRules(..) )
import Baerbel.Runtime.Cache ( onceSuccess )
import Baerbel.Runtime.Effects (Run)
import Baerbel.Runtime.Error ( ioResult )
import Baerbel.Runtime.Port.HTTP ( Send, requestJSON )
import Baerbel.Runtime.MIME ( Envelope(..), File, render )
import Baerbel.Runtime.MailContent ( decodeWords, decodeCharset )
import Baerbel.Runtime.Provider
    ( referenceSize,
      get,
      textParam,
      combine,
      Durable,
      Execute,
      boundedMap )
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (except, ExceptT(..), runExceptT)
import Data.Aeson hiding (Result)
import Data.Maybe ( fromMaybe )
import Data.Text ( Text )
import Data.Time ( UTCTime )
import qualified Data.ByteString as Bytes

-- Provider records are decoded once at the external boundary.
decodeHeader :: GmailRules -> Bool -> Text -> Part -> IO (Result Text)
decodeHeader rules unique name = runExceptT . header rules unique name

header :: GmailRules -> Bool -> Text -> Part -> Run Text
header rules unique name part = except (rawHeader rules unique name part) >>= ExceptT . decodeWords

decodeReplyHeaders :: GmailRules -> Part -> IO ReplyHeaders
decodeReplyHeaders rules part = ReplyHeaders <$> readHeader "Reply-To" <*> readHeader "From"
  where readHeader name = decodeHeader rules True name part

decodeSummaryHeaders :: GmailRules -> Message -> IO SummaryHeaders
decodeSummaryHeaders rules message = SummaryHeaders <$> readHeader "From" <*> readHeader "To"
  <*> readHeader "Subject" <*> readHeader "Date" <*> decodeReplyHeaders rules part
  where
    part = fromMaybe emptyPart (messagePayload message)
    readHeader name = decodeHeader rules False name part

bodyText :: GmailRules -> Part -> IO (Result MessageBody)
bodyText rules root = fmap (fmap (renderBody rules)) (runExceptT (walkParts rules initial [(0, root)]))
  where initial = BodyState [] [] [] (gmailPartBytes rules) (gmailPartBytes rules) 0 False

walkParts :: GmailRules -> BodyState -> [(Int, Part)] -> Run BodyState
walkParts _ state [] = pure state
walkParts rules state ((depth, part) : rest)
  | depth > gmailMaximumDepth rules || bodyVisited state >= gmailMaximumParts rules = walkParts rules skipped rest
  | otherwise = header rules False "Content-Disposition" part >>= follow
  where
    visited = state {bodyVisited = bodyVisited state + 1}
    skipped = visited {bodyCut = True}
    follow disposition
      | attached part disposition = walkParts rules (visited {bodyFiles = attachment rules part : bodyFiles state}) rest
      | otherwise = walkContent rules visited depth part rest

walkContent :: GmailRules -> BodyState -> Int -> Part -> [(Int, Part)] -> Run BodyState
walkContent rules state depth part rest = content >>= lift . decodeContent >>= continue
  where
    remaining = remainingBytes part state
    content = lift (decodeHeader rules False "Content-Type" part) >>= except . partContent remaining part
    continue = uncurry (walkParts rules) . consumePart rules state depth part rest

decodeContent :: BodyContent -> IO (Text, Int, Bool)
decodeContent (EmptyContent cut) = pure ("", 0, cut)
decodeContent (EncodedContent charset bytes cut) = decoded <$> decodeCharset charset bytes
  where decoded text = (text, Bytes.length bytes, cut)

messageValue :: GmailRules -> Message -> Run (Value, Bool)
messageValue rules message = flip messageContent <$> ExceptT (bodyText rules part) <*> messageSummary rules message
  where part = fromMaybe emptyPart (messagePayload message)

messageSummary :: GmailRules -> Message -> Run Summary
messageSummary rules message = lift (decodeSummaryHeaders rules message) >>= except . summary rules message

search :: GmailRules -> Send -> SearchArgs -> IO (Result Value)
search rules send args = runExceptT (ExceptT (requestJSON send request parse) >>= collect)
  where
    request = searchRequest rules args
    parse value = decodeValue "gmail_invalid_response" value >>= searchPage args
    collect (page, ids) = ExceptT (sequenceA <$> messages) >>= except . searchResult rules page
      where messages = boundedMap (gmailSearchConcurrency rules) (readSummary rules send) ids

readSummary :: GmailRules -> Send -> MessageId -> IO (Result Summary)
readSummary rules send ident = runExceptT (fetchMessage rules send (midId ident) "metadata" >>= messageSummary rules)

fetchMessage :: GmailRules -> Send -> Text -> Text -> Run Message
fetchMessage rules send ident format = ExceptT (requestJSON send request (decodeValue "gmail_invalid_response"))
  where request = readMessage rules ident format

readMail :: GmailRules -> Send -> ReadArgs -> IO (Result Value)
readMail rules send args = runExceptT (marked <$> (message >>= messageValue rules))
  where
    message = fetchMessage rules send (readMessageId args) "full"
    mark = toJSON (ContentMark "ok" True)
    marked (value, _) = combine [mark, value]

readThread :: GmailRules -> Send -> ThreadArgs -> IO (Result Value)
readThread rules send args = runExceptT (ExceptT (requestJSON send request (decodeValue "gmail_invalid_response")) >>= finish)
  where
    request = get (gmailHttp rules) url params
    ident = argThreadId args
    url = gmailBase rules <> "/threads/" <> ident
    params = [textParam "format" "full"]
    finish thread = threadResult rules ident (length messages) <$> (except (orderMessages messages) >>= collect)
      where messages = fromMaybe [] (threadMessages thread)
    collect = collectMessages rules (gmailThreadBytes rules) . take (gmailThreadMessages rules)

collectMessages :: GmailRules -> Int -> [Message] -> Run [(Value, Bool)]
collectMessages _ _ [] = pure []
collectMessages rules remaining (message : rest) = messageValue rules message >>= advance
  where
    advance item@(value, _)
      | size > remaining = pure []
      | otherwise = (item :) <$> collectMessages rules next rest
      where
        size = referenceSize value
        next = remaining - size

sendEnvelope :: GmailRules -> Send -> Envelope -> [File] -> Maybe Text -> IO (Result Value)
sendEnvelope rules send envelope files thread = runExceptT (ExceptT encoded >>= ExceptT . submit)
  where
    encoded = ioResult "gmail_message_encoding_failed" (render envelope files)
    submit bytes = requestJSON send (sendRequest rules thread bytes) (sendReceipt (envelopeTo envelope))

mail :: GmailRules -> Send -> Text -> [Text] -> Text -> Text -> UTCTime -> Text -> Maybe Message -> IO (Result Value)
mail rules send sender recipients subject body now requestId parent =
  runExceptT (traverse (decodeThreading rules) parent >>= ExceptT . deliver)
  where
    ident = "<" <> requestId <> "@phone-assistant.local>"
    deliver context = sendEnvelope rules send envelope [] (fst <$> context)
      where envelope = Envelope sender recipients subject body now ident (maybe [] snd context)

decodeThreading :: GmailRules -> Message -> Run (Text, [(Bytes.ByteString, Text)])
decodeThreading rules message = lift values >>= except . threading rules message
  where
    values = (,) <$> readHeader "Message-ID" <*> readHeader "References"
    part = fromMaybe emptyPart (messagePayload message)
    readHeader name = decodeHeader rules True name part

type AccountAddress = IO (Result Text)

sendMail :: GmailRules -> Send -> AccountAddress -> IO UTCTime -> Text -> SendArgs -> IO (Result Value)
sendMail rules send address clock requestId args = runExceptT (ExceptT address >>= deliver)
  where
    deliver origin = lift clock >>= ExceptT . at origin
    at origin now = mail rules send origin (sendTo args) (sendSubject args) (sendBody args) now requestId Nothing

replyMail :: GmailRules -> Send -> AccountAddress -> IO UTCTime -> Text -> ReplyArgs -> IO (Result Value)
replyMail rules send address clock requestId args = runExceptT (ExceptT parent >>= reply)
  where
    request = readMessage rules (replyMessageId args) "full"
    parent = requestJSON send request (decodeValue "gmail_invalid_response")
    reply message = prepare <$> destination <*> subject <*> ExceptT address <*> lift clock >>= ExceptT
      where
        part = fromMaybe emptyPart (messagePayload message)
        destination = lift (decodeReplyHeaders rules part) >>= except . replyAddress
        subject = header rules True "Subject" part >>= except . replySubject rules
        prepare recipient title origin now = mail rules send origin [recipient] title (replyBody args) now requestId (Just message)

gmail :: GmailRules -> Send -> Durable -> IO UTCTime -> Execute
gmail rules send durable clock = gmailWith rules send durable clock (requestJSON send (accountRequest rules) account)

gmailSession :: GmailRules -> Send -> Durable -> IO UTCTime -> IO Execute
gmailSession rules send durable clock = gmailWith rules send durable clock <$> onceSuccess lookupAddress
  where lookupAddress = requestJSON send (accountRequest rules) account

gmailWith :: GmailRules -> Send -> Durable -> IO UTCTime -> AccountAddress -> Execute
gmailWith rules send durable clock address name arguments requestId = runExceptT (except (parseRequest rules name arguments) >>= ExceptT . execute)
  where
    execute GetProfile = fmap profile <$> address
    execute (SearchMail args) = search rules send args
    execute (ReadMail args) = readMail rules send args
    execute (ReadThread args) = readThread rules send args
    execute (SendMail args) = durable requestId name (toJSON args) (sendMail rules send address clock requestId args)
    execute (ReplyMail args) = durable requestId name (toJSON args) (replyMail rules send address clock requestId args)
    profile value = toJSON (ProfileResult "ok" value "gmail_account_profile")
