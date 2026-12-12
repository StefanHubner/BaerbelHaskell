# Technical background for Bärbel marketing

Bärbel is a telephone assistant. Asterisk handles phone numbers, extensions, routing and call connections. Bärbel handles the conversation, uses connected services and applies the rules for each caller. PostgreSQL stores each user’s memory and Google connections, along with the shared and dedicated SIP accounts. [Configuration reference](configuration.md)

## Standard

Standard users call a shared access number from their registered phone. Asterisk asks Bärbel to match the caller’s number to a Standard account before opening the assistant session. Other callers on the shared line are disconnected.

- **Personal memory.** Ask Bärbel to remember a preference or useful detail, recall it in a later call, or forget it.
- **Lookups by voice.** Bärbel can search the web and use Google Maps to find places, check opening hours and describe walking routes. Windguru forecasts are available when enabled for the account.
- **Tasks by email.** Ask Bärbel by phone or email to take care of something. She emails the result. She can send emails on the owner's behalf, but on Standard she never phones anyone.

## Pro

Pro adds an individual phone number with its own SIP account. The owner can reach the personal assistant from their registered phone. At the current Pro installation, public callers reach a screening conversation. Bärbel can ask who is calling and why, introduce the caller to the owner before connecting them, decline the call, or take a message. Messages and SMS summaries depend on the installation settings.

For a Pro errand, Bärbel can ring someone on the owner's behalf and report back by email or phone. The [call policy](task-matrix.md#call-policy) allows 90 seconds for domestic errands and up to ten minutes for calls abroad to signup countries.

Pro owners can ask Bärbel to connect a domestic call to a number found during the conversation. Asterisk connects the call. The installer can generate SIP endpoints for more Pro numbers. Public screening for multiple Pro accounts requires per-account public routing. Production checks verified Standard and Pro admission, and earlier live calls exercised forwarding. [Deployment and verification](deployment.md)

## Enterprise bespoke

- **Calls abroad.** Enterprise owners can request an international connection or delegate an errand worldwide. The errand limit is 90 seconds.
- **Google services.** Enterprise users connect their company Google Workspace Gmail, Calendar and Contacts. Bärbel can find and read mail, send or reply after confirmation, check an agenda, create a calendar event after confirmation, and look up saved contacts. Protected Gmail actions require a keypad PIN.

An Enterprise installation could give a company its own managed Asterisk server that works with its desk phones (handsets not included), with a main number, internal extensions (*Klappen*), department queues and separate rules for business hours, holidays and on-call cover.

A reception-first setup would let staff answer the main line, with Bärbel covering busy periods and after hours. An assistant-first setup could let Bärbel greet callers, ask what they need, and transfer them to reception or the right department. For instance, an order enquiry could ring customer service, with a callback message if nobody is available.

Each project would define who can change schedules and routing, where urgent calls go, and which numbers and handsets the company wants to use. The existing assistant, screening and handoff features provide the starting point for this work.

## Markets to explore later

- **Retired and elderly people.** A voice-only assistant they reach from their own phone, with no app or screen, could suit them well. (Remark, 2026-11-29; not yet worked out.)
