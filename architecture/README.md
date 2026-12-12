# Bärbel function map

[Open the linked SVG](BAERBEL_SYSTEM_ARCHITECTURE.svg) · [Full-size PNG](BAERBEL_SYSTEM_ARCHITECTURE.png) · [Editable Graphviz source](BAERBEL_SYSTEM_ARCHITECTURE.dot)

[![Owner calls, screening, tasks and the web portal share one PostgreSQL database](BAERBEL_SYSTEM_ARCHITECTURE.png)](BAERBEL_SYSTEM_ARCHITECTURE.svg)

Open the SVG directly from the checkout to follow its relative source links. Each box opens the main module for that step. The solid arrows follow selected call and data paths. Branches to notes and SMS are optional. All three call roles write dialogue events independently of delivery. The dashed arrow shows the permitted Haskell import direction.

## Where to start

[Main.hs](../app/Main.hs) selects the server mode. Both services read settings through [`loadInstallation`](../src/Baerbel/Runtime/Accounts.hs). [`withDatabase`](../src/Baerbel/Runtime/Store/Database.hs) applies [the PostgreSQL schema](../config/schema.sql) using `transact`. [`runAccounts`](../src/Baerbel/Runtime/Application.hs) starts the phone service. [`runPortal`](../src/Baerbel/Runtime/Portal.hs) starts the HTTP listener, email worker and billing worker.

| Follow this path | Functions and decisions |
| --- | --- |
| Asterisk configuration | [`asteriskconfig`](../app/AsteriskMain.hs) calls [`preview`, `install` or `restore`](../src/Baerbel/Runtime/Asterisk.hs). The site settings, templates and [`sipLines`](../src/Baerbel/Runtime/Store/Accounts.hs) determine the installed routes. |
| Account admission | [`accountIngress`](../src/Baerbel/Runtime/Accounts.hs) uses `identifyCaller` for owner access through FastAGI and `findAccount` to check the AMI channel. The [dialplan](../config/asterisk/extensions.conf.in) sets the account for public calls. |
| Call dispatch | [`startAccounts`](../src/Baerbel/Runtime/Application.hs) checks for a pending outbound call before dispatching an inbound owner call. `accountCallHandler` loads `currentAccount` and opens [`withServices`](../src/Baerbel/Runtime/Services.hs). |
| Owner tools | [`ownerSession`](../src/Baerbel/Runtime/Session.hs) assembles tools for [`runLiveSession`](../src/Baerbel/Runtime/Live.hs). [`selectRoute`](../src/Baerbel/Core/Routing.hs) chooses the direct-call provider and confirmation rule. |
| Screening | [`incomingSession`](../src/Baerbel/Runtime/IncomingSession.hs) starts a restricted session. Its `workflow` uses `lookupKnown` to choose `forwardKnown` or `screenUnknown`. `submitDecision` calls [`evaluateDecision`](../src/Baerbel/Core/Incoming.hs), which uses `screenDecision` for screening responses. |
| SMS notifications | [`accountSMS`](../src/Baerbel/Runtime/SMS.hs) uses [`reserveText`](../src/Baerbel/Runtime/Store/Receipts.hs) before sending an owner notification. |
| Task intake | [`emailCommand` and `phoneCommand`](../src/Baerbel/Runtime/MailTasks.hs) both enter `runTask`. `runMailTurn` executes the selected action. For a call, `destination` resolves a contact or validates a number. |
| Errands and reports | [`forErrand`](../src/Baerbel/Core/Call.hs) applies the [plan limits](../docs/task-matrix.md#call-policy) and calls `forParty` for language selection. [`placeOutboundCall`](../src/Baerbel/Runtime/OutboundCall.hs) originates an errand or report call. `claimOutbound` matches its returning audio socket. |
| Self-notes | [`executeNote`](../src/Baerbel/Runtime/Notes.hs) manages the selected transcript. [`sendNote`](../src/Baerbel/Runtime/Mail.hs) packages the supplied summary with a [text attachment](../src/Baerbel/Core/MIME.hs). `sendFromOwner` submits through [`submitAccountMail`](../src/Baerbel/Runtime/MailAWS.hs) using the owner's Bärbel address. |
| Transcripts | [`observeCall`](../src/Baerbel/Runtime/Trace.hs) applies [`projectSpeech`](../src/Baerbel/Core/Logging.hs). The `withTrace` worker batches events for [`saveTrace`](../src/Baerbel/Runtime/Store/Trace.hs). The admin view uses `transcriptCalls` and `callTranscript`, scoped by account and call ID. |
| Portal and checkout | [`application` and `route`](../src/Baerbel/Runtime/Portal.hs) dispatch the [HTTP requests](../docs/interfaces.md#website-and-portal-api). [`startCheckout`](../src/Baerbel/Runtime/Portal/Payments.hs) starts payment. Explicit account deletion uses `closeAccount`. |
| Subscription changes | For ending subscriptions, [`cancelSubscription` and `settleSubscription`](../src/Baerbel/Runtime/Portal/Payments.hs) use [`cycleRequest` and `paidUntil`](../src/Baerbel/Core/Portal/Revolut.hs) to resolve the paid period. [`confirmSubscription`](../src/Baerbel/Runtime/Store/Portal.hs) uses `scheduleEnd` to store the cutoff. |
| Expiry and recovery | [`billingWorker`](../src/Baerbel/Runtime/Portal.hs) reconciles daily. [`expireServices` and `restoreService`](../src/Baerbel/Runtime/Store/Portal.hs) preserve setup state. [`serviceActive`](../src/Baerbel/Runtime/Store/Tables.hs) restricts paid operations while portal sign-in remains available. |

## Maintaining the diagram

Edit the DOT file, keeping the owner and screening paths separate. From the backend root run `./architecture/render.sh`. The renderer uses Graphviz `neato -n2`, explicit positions and DejaVu Sans. Check the SVG source links and inspect both views for label overlap. Keep the DOT, SVG and PNG together. These files are outside the deployment archive.

[Architecture and boundaries](../docs/architecture.md) · [Network interfaces](../docs/interfaces.md) · [Source inventory](../docs/source-inventory.md) · [Release evidence](../docs/migration.md)
