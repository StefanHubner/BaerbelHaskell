# How Bärbel works

[System diagram](../architecture/BAERBEL_SYSTEM_ARCHITECTURE.svg) · [Diagram source and rendering](../architecture/README.md) · [Interfaces](interfaces.md) · [Configuration](configuration.md)

[`app/Main.hs`](../app/Main.hs) starts the same executable in two modes.
`phone-assistant.service` runs `phone-assistant-server CONFIG` for calls,
mail and tasks. `baerbel-portal.service` runs `phone-assistant-server --portal CONFIG FRONTEND`
for the website, account API, subscription checks and signup emails. Both
processes use PostgreSQL. Asterisk owns SIP, RTP, dialling and bridging.
[`asteriskconfig`](../app/AsteriskMain.hs) renders the PBX configuration.
[`phone-assistant-gmail-auth`](../app/AuthMain.hs) handles desktop Google
consent for Gmail, Calendar and Contacts.

## Functional core and imperative shell

[`Baerbel.Core`](../src/Baerbel/Core/) receives immutable settings, events,
timestamps and state. It returns decisions, new values or a failure.
[`Baerbel.Runtime`](../src/Baerbel/Runtime/) obtains those observations,
opens resources and executes the decisions. Dependencies run from Runtime
to Core. A state transition stays inside the transaction or lock that owns
its inputs.

| Area | Core | Runtime |
| --- | --- | --- |
| Account and call policy | `Accounts.accountSettings`, `Call.parseCallRules`, `Routing.selectRoute` | `Accounts.loadInstallation`, `Application.runAccounts` |
| Live conversation | `Session` builds prompts and tool lists. `Live.stepTools` reduces tool events. | `Live.runLiveSession` runs the bridge. `Port.Media` defines the audio and control operations. |
| Provider requests | `HTTP` and the provider modules construct requests and interpret responses. | `Port.HTTP` owns TLS, request limits and authentication. `Services` builds the tools available to this caller. |
| Account state | `Profile.transition`, `Ledger` and `SMS` compute changes and delivery decisions. | `Store.Database.transact` runs serializable transactions. `Store.Tables` maps Beam records to [the schema](../config/schema.sql). |
| Website and billing | `Portal`, `Portal.Config` and `Portal.Revolut` interpret registration, configuration and payment data. | `Portal` serves requests. `Portal.Payments` talks to Revolut. `Store.Portal` persists changes. |

[ArchitectureSpec](../test/ArchitectureSpec.hs) checks module placement,
the [Core import list](../architecture/core-imports.txt), effectful types and
operations, configuration access and database imports. Database access belongs
to `Runtime.Store.*`. `make check` runs HLint, Stack tests and Haskell Language
Server typechecking in that order. The compiler treats missing signatures and
other enabled warnings as errors.

## From a call to a session

1. [`Runtime.Application.runAccounts`](../src/Baerbel/Runtime/Application.hs)
   opens the listeners, trace writer and mail workers. `accountIngress` looks up
   current accounts for FastAGI. Standard owners enter through the shared
   number. Pro owners use their dedicated line. `Core.Accounts.callerAccount`
   checks both the presented phone number and the entry. For public calls,
   the [dialplan](../config/asterisk/extensions.conf.in) sets `PA_ACCOUNT`
   from the dedicated line before forwarding to screening.
2. Asterisk passes an AudioSocket UUID. The runtime checks AMI channel
   identity and permissions before opening the account's services. Owner
   access relies on the trusted PBX and presented caller number. Protected
   Gmail tools additionally require the local keypad PIN.
3. [`Runtime.Session.ownerSession`](../src/Baerbel/Runtime/Session.hs) and
   [`Runtime.IncomingSession.incomingSession`](../src/Baerbel/Runtime/IncomingSession.hs)
   use separate media registries. The public session can use a fixed caller
   lookup and restricted screening decisions. It has no owner tools. The
   configured local Pro line handles public forwarding and the handset.
4. `Runtime.Speech` uses the system's libsoxr to resample PCM between
   Asterisk and the Live WebSocket. `Core.Concurrent.frameSchedule`
   keeps a continuous playback deadline and rebases after a stall. The
   runtime suppresses stale audio across pauses and handoffs. At shutdown,
   `closeSession` waits a bounded time for the provider's acknowledgement
   and reports final usage when available.

[`Runtime.Services.withServices`](../src/Baerbel/Runtime/Services.hs) opens
services with the current account settings and grants. Both startup accounts
and later signups use `accountCallHandler` for owner calls. Enterprise enables
connected Google services. Each call owns its provider references and tool
state. Gmail and Calendar mutations reserve a receipt before submission so
an unknown outcome cannot cause an automatic resend.
`Store.Accounts.accountMemory` commits profile changes atomically.
Windguru reads saved spot IDs
from the account's profile and returns results per spot and forecast model,
so a failed request leaves the other forecasts available.

## Email, delegated work and notes

[`Runtime.Mail.withMail`](../src/Baerbel/Runtime/Mail.hs) polls SQS for SES
notifications, reads message bodies from S3 and runs the in-memory queue
for work delegated by phone. `Runtime.InboundMime` loads the system's GMime
library to extract message text. Email tasks require an authenticated sender
matching the account's verified address. A spoken `task_delegate` becomes
a `PhoneTask` for execution after the call.

Both [`emailCommand` and `phoneCommand`](../src/Baerbel/Runtime/MailTasks.hs)
construct the same inputs for `runTask`. `runMailTurn` reserves the action
before an external call or report. For an errand, `destination` resolves a
number or contact, [`Core.Call.forErrand`](../src/Baerbel/Core/Call.hs)
applies the plan and `forParty` chooses the language. A requested language
wins over a number prefix, then the owner's default. The report uses the
owner's language. See the [task matrix](task-matrix.md) for destinations,
timings and report channels.

[`Runtime.OutboundCall.placeOutboundCall`](../src/Baerbel/Runtime/OutboundCall.hs)
registers a one-use UUID and originates the call through AMI. `claimOutbound`
routes the returning socket to the task conversation. The task can end the
call but cannot invoke the owner's tools. `Core.CallTranscript` collects
speaker turns for the report. The owner receives a reply by email or phone
according to the request and plan.

Dictated notes use `Runtime.Mail.sendNote`. Meeting notes enter the same
task worker after the spoken notice. Both send a summary and a UTF-8 text
attachment from the account's Bärbel mailbox through SES. The application
streams voice without saving new WAV or MP3 recordings.

## Accounts and subscriptions

[`Runtime.Portal.route`](../src/Baerbel/Runtime/Portal.hs) handles browser
requests, verified sessions, admin access and signed Revolut notifications.
Phone and email verification precede [checkout](registration-backend.md#revolut-card-payments).
Payment activates Standard service. A paid Pro registration waits for an
operator to stage the line,
apply the Asterisk configuration and activate the account.

[`Runtime.Portal.Payments`](../src/Baerbel/Runtime/Portal/Payments.hs)
reads the subscription and its billing cycle. `cancelSubscription` resolves
the paid period before stopping renewal. Webhooks and daily reconciliation
read Revolut's state through `settleSubscription`. All three paths call
[`Store.Portal.confirmSubscription`](../src/Baerbel/Runtime/Store/Portal.hs).
`web_subscriptions` tracks billing state separately from registration status.
`web_service_ends` stores the cutoff and, at suspension, the status to resume
if an overdue payment succeeds.

`billingWorker` checks saved deadlines locally every five seconds, including
when Revolut is unreachable. `expireServices` marks due registrations
`expired`. `Store.Tables.serviceActive` excludes inactive registrations
from new calls, tasks and mail. The customer keeps the account and can
sign in to delete it. Explicit account deletion stops billing and removes
the account immediately. Portal email queues track welcome messages,
operator notices and subscription notices separately.

## Traces and administration

[`Runtime.Trace.observeCall`](../src/Baerbel/Runtime/Trace.hs) sends owner,
screening and task dialogue to one asynchronous writer.
[`Store.Trace.saveTrace`](../src/Baerbel/Runtime/Store/Trace.hs) appends
events to `call_trace` and prunes older rows on writes. Only owner dialogue
also goes to the phone service log. `transcriptCalls` lists retained calls,
including those with no speech. `callTranscript` reads one account and call
in timestamp and row order. `Core.Logging.transcriptLines` combines speech
fragments into speaker turns for the admin dialog.

The admin console reads separate account logs, tool counts, usage and API
metrics through `Runtime.Store.Usage`. The portal's request log records the
operation, request ID, HTTP status and outcome. See [deployment](deployment.md)
for installation and [migration history](migration.md) for dated checks.
