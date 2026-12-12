# Feature catalogue and expected behaviour

Everything a customer gets, grouped by plan and written from the user's side. Each feature says how Bärbel is **expected** to behave, which **trace** it leaves, and how it is **tested**. Use it to check releases, and to check real calls against the per-account logs in the admin page (`/admin.html`) or the server journal.

Update this file whenever a feature is added, changed or sold differently.

**How to read it**

- **Tested by:**
  - `unit` = `stack test`
  - `live` = a check from the retired live suite, identified by its original name
  - `delivery` = the historical check that sent real mail and created a calendar event
  - `call` = a manual phone call on pre-production
  - "None yet" means the feature works but has no automated test, so a manual call is the only check.
- **Trace:** the log events to look for.
  - The admin log shows them as readable lines; the journal has them as JSON `event` names.
  - Tool calls appear as `live_tool` with the tool name, status and duration.
  - The admin page keeps dialogue in [Call transcripts](#call-transcripts), separate from the event log.
- **Plans are cumulative:** Pro includes Standard, and Enterprise includes Pro.
- **Where the plan rules live:** what a plan switches on or off is set in `config/global.yaml` under `rules.plans`, not in code (see [Plan switches](#plan-switches)).

## Every plan: how she behaves

### Voice and name
- **Expected:**
  - The owner picks one of five voices in the portal: nuri, halo, brise, calandria, quartz.
  - Each voice has its own name (Bärbel, Marjorie, Margaux, Catalina, Kirra), and she introduces herself by it.
- **Trace:** `live_session_started` names the voice.
- **Tested by:** unit, live `live_configured_greeting`, live `live_voice_language_openings`.

### Default language
- **Expected:**
  - The owner picks a default language in the portal, independently of the voice.
  - She speaks that language with the owner.
  - Every task result, by email or by a report call, is in the owner's default language, even when the task was given, carried out or answered in another language. Example: a German-speaking owner asks for something to be sorted in English; the summary and result arrive in German.
- **Tested by:** unit, live `live_voice_language_openings`.

### Language follows the caller
- **Expected:**
  - The longest matching prefix in `rules.live.number_languages` sets the opening language. The current mappings are German for +43 and +49, French for +33, Spanish for +34 and English for +44. Other and withheld numbers use the owner's default.
- **Tested by:** unit (`checkNumberLanguages`), call.

### Language follows the person called
- **Expected:**
  - For an errand by email or phone, the owner's explicit choice of language sets the introduction, conversation instructions and farewell. Otherwise the destination number selects the starting language, with the owner's default as the fallback.
  - The report stays in the owner's default language.
- `MailSpec` checks a German call to a UK contact and the fallback when the request leaves the language open.

### Adapts mid-call
- **Expected:**
  - If the other person switches language, she follows from her next sentence.
- **Tested by:** None yet (call).

### Natural turn-taking
- **Expected:**
  - She answers within about a second and can be interrupted.
  - During a slow lookup she says she is checking, keeps the line alive, and answers when the result arrives.
- **Trace:**
  - `live_audio_started` / `live_speech_started` (first audio ms);
  - `live_background_progress` while tools are pending.
- **Tested by:** live `live_general_and_followup`, `live_announcement_interruption`, `live_pending_tool_responsiveness`, `live_sustained_audio_pacing`.

### Hangs up on request
- **Expected:**
  - "Please hang up" gets a short farewell, and the call ends.
  - She does not hang up while a tool or a PIN entry is still pending.
- **Trace:** `live_tool` `end_call` ok, then `live_session_closed`.
- **Tested by:** live `live_owner_hangup`.

### Help
- **Expected:**
  - "What can you do?" gets a short list of the tools this account actually has.
  - Plan-restricted tools are not offered.
- **Trace:** `live_tool` `assistant_help`.
- **Tested by:** None yet.

## Signing up and signing in

### Phone verification, mobile or landline
- **Expected:**
  - Sign-up and sign-in accept ordinary mobile and fixed-line numbers from the countries in `rules.portal.countries`.
  - The server chooses a spoken six-digit code for UK landlines and a text for other numbers. The browser uses the returned channel to explain where to find the code.
  - A user can request a code call after a text. Each channel has its own resend delay per phone, and both count towards the requester's overall limit.
- **Trace:** portal log `portal_code_call` (or `portal_sms`) with the outcome; Asterisk `[baerbel-code-dial]`.
- **Tested by:** unit (PortalSpec landlines, TelephonySpec render), call.

### Cancel subscription or delete account

For a self-service subscription, **Cancel subscription** stops renewal and keeps service through the paid period. The account page shows the end date and the owner receives an email. If the portal cannot establish the paid period, it leaves renewal unchanged.

The portal checks Revolut after signed notifications and once a day. A cancellation or a finished subscription uses the same paid cutoff. An overdue renewal grants no extra time for the unpaid cycle. Successful payment restores the previous service or provisioning status. The portal enforces saved cutoffs locally even if Revolut is unreachable.

After expiry, calls, mailbox service and SMS stop. The owner can still sign in and delete the account. **Delete account** ends service immediately and removes account data, including contacts and settings. Enterprise accounts are managed separately.

`PortalSpec` covers cancellation, expiry, recovery, provider-side changes and deletion. `CoreSpec` checks access after expiry.

## Standard: shared access number

### Admission by caller number
- **Expected:**
  - The owner calls the shared number from their registered phone and reaches their own assistant.
  - Any other caller is disconnected without talking to Bärbel.
  - A changed phone (verified in the portal) works on the next call, with no Asterisk change.
- **Trace:**
  - admitted: a `live_session_started` in the owner's log;
  - refused: `call_failed` `account_call_not_permitted` in the journal.
- **Tested by:** unit, call.

### Personal memory
- **Expected:**
  - "Remember / what did I tell you / forget" works on preferences and details, across calls.
  - She confirms what she saved.
  - She never shares one account's memory with another.
- **Trace:** `live_tool` `profile_set` / `profile_get` / `profile_forget`.
- **Tested by:** live `live_temporary_profile_tools`.

### Web search
- **Expected:**
  - She answers current questions from the web and names the source.
- **Trace:** `live_web_search` completed, then `live_delegation`.
- **Tested by:** live `live_hosted_web_search`.

### Maps
- **Expected:**
  - She finds places, says opening hours (including "closed now"), and describes walking routes.
  - When a place name is ambiguous, she asks which area.
- **Trace:** `live_tool` `maps_find_place`, `maps_place_details`, `maps_route`.
- **Tested by:** unit, None yet (live).

### Windguru (if enabled)
- **Expected:**
  - Spot search and wind forecasts.
  - She can save a default forecast spot.
- **Trace:** `live_tool` `windguru_*`.
- **Tested by:** live (fails while not configured).

### Private PIN
- **Expected:**
  - Protected actions ask for the keypad PIN.
  - A spoken PIN is ignored, and a wrong PIN is refused.
  - Audio is muted while she collects the digits.
- **Trace:** the protected tool's `live_tool` runs only after the PIN.
- **Tested by:** live `live_private_pin_handoff`.

### Own Bärbel email address
- **Expected:**
  - The portal generates a baerbel.io address. The owner can choose a different username once. A code verifies the owner's personal email address.
  - On request she lists, reads and sends from the Bärbel mailbox through SES.
  - She sends only what the owner said in this call, and only once.
- **Trace:** `live_tool` `mail_address`, `mail_list`, `mail_read`, `mail_send`.
- **Tested by:** unit, delivery.

### Dictated owner notes

An account with `PHONE_ASSISTANT_OWNER_NOTES` enabled and a Bärbel mailbox can send a dictated note to the owner's verified address. SES sends the summary in the body and the selected words in `note-transcript.txt` from the account's baerbel.io address, including for Enterprise owners who use Gmail. Cancelling or hanging up discards an unfinished selection.

`NotesSpec` covers selection and delivery. The trace records `live_tool` for `owner_note_*` and `owner_note_rejected` for a rejected action.

### Address book
- **Expected:**
  - Contacts are added, imported (vCard) and deleted in the portal, and she can look them up by name.
  - A misheard name ("Marian Fennick") brings up the closest saved names, and she asks "Do you mean …?" before using a number.
  - She never says the portal contacts are unavailable.
  - An errand needs a unique contact match and an unambiguous number. If the owner supplies both a name and a number, the number must belong to that contact.
- **Trace:** `live_tool` `contacts_search`; its result status is `ok` or `close_match`.
- **Tested by:** unit (ContactsSpec close matches, PortalSpec delete), call.

### Tasks, email only
- **Expected:**
  - The owner gives a task by phone ("find out X and email me") or emails it to their Bärbel address.
  - She does the lookup and emails the result to the verified owner. Sending a message to someone else uses the separate `mail_send` tool.
  - On Standard she **never phones anyone**: no errand calls and no report calls.
  - A task given by phone that asks for a call back is answered by email instead.
- **Trace:**
  - `live_tool` `task_delegate` (queued);
  - then `mail_task_reply` with report=email;
  - never `outbound_call_started` for a Standard account.
- **Tested by:** unit (MailSpec "runs a Standard task by email only"), call.

## Pro: own number

### Own number
- **Expected:**
  - A dedicated number with its own SIP account and outbound credentials. The portal offers numbers in the UK, Germany and Austria.
- **Tested by:** unit (renderer), call.

### Shows the own number
- **Expected:**
  - Every outgoing call she makes shows the Pro number: forwarding, connecting the owner and task calls.
- **Tested by:** unit (`[baerbel-account-line]` render test), call.

### Tasks with phone calls
- **Expected:**
  - On top of the Standard tasks, she can phone someone on the owner's behalf: a named contact or a number given explicitly.
  - She introduces herself as calling for the owner in the requested language, or follows the destination number when the owner leaves the language open.
  - She reports back by email or phone, using the channel the request came from unless told otherwise.
  - She makes at most one errand call and one report call per task.
  - Pro errands use the account's A&A line. The [task matrix](task-matrix.md#call-policy) permits calls abroad to signup countries for up to ten minutes. Domestic errands and report calls retain their 90-second limit.
- **Trace:**
  - `mail_task_reply` records `task=outbound_call`, the errand outcome in `operation` and the report outcome in `result`.
  - `outbound_call_started` / `outbound_call_finished` with a status;
  - the task's call minutes count as kind `task`.
- **Tested by:** unit (MailSpec workflow), call.

### Call screening
- **Expected:**
  - Public callers are asked who they are and why.
  - She then puts them through, declines (e.g. marketing), or takes a message.
  - Screening ends with a decision.
- **Trace:**
  - `live_tool` `screen_call` / `take_message`;
  - `incoming_decision`;
  - minutes count as kind `public`.
- **Tested by:** live `live_restricted_screening`, call.

### Introduced handoff
- **Expected:**
  - Before connecting a caller she announces them to the owner, who can accept or decline.
- **Tested by:** unit, call.

### Messages
- **Expected:**
  - She takes a message when the owner isn't available (if enabled).
- **Trace:** `incoming_message_result`.
- **Tested by:** unit, call.

### SMS summaries
- **Expected:**
  - Summaries of calls and messages arrive by SMS (if enabled).
- **Trace:** `incoming_message_delivery`.
- **Tested by:** None yet.

### Connect me to…
- **Expected:**
  - On request she places an outgoing call and connects the owner.
  - On Pro, only to numbers she found in the same call through Maps (a restaurant, a shop, a doctor). Contacts and dictated numbers are refused with `put_through_needs_found_number`.
  - Domestic only on Pro: the number's country must match the outgoing line's (UK numbers on the UK line, Austrian numbers on the Austrian line). Anything else is refused with `calls_abroad_not_in_plan`.
  - Calling a linked desk phone (Enterprise) is always allowed.
  - Once connected, she leaves the call.
- **Trace:**
  - `live_tool` `direct_call_route`, then `direct_call`;
  - then `connected_call_finished` with the destination (domestic / abroad) and seconds.
- **Tested by:** unit, call.

### Event log
- **Expected:**
  - Incoming events are written to a per-account file.
- **Tested by:** unit.

## Enterprise: Pro plus second number and Google

### Additional, foreign numbers
- **Expected:**
  - Numbers in other countries, each with its own routing and caller ID (currently an Austrian line).

### Works with desk phones
- **Expected:**
  - The installation's phone system works with the company's SIP desk phones, including a shortcut to Bärbel. Handsets are not included.
  - Not sold on Pro. (Pre-production has one linked handset, which shows the Pro number.)
- **Tested by:** call.

### Note-taker in conference calls
- **Expected:**
  - The owner adds Bärbel to a conference call from their own phone (merging her number in) and asks her to take notes.
  - She says once, for everyone: "Hello everyone, this is Bärbel. I'm taking notes for this call." Then she is silent: her voice is muted and she uses no tools, whatever is said.
  - After the call, Bärbel emails the owner’s verified address from their baerbel.io mailbox. The message summarizes in their default language the main points, decisions, action items and open questions. The full transcript of the meeting as heard by Bärbel is attached as a .txt file.
  - What was said in the meeting is reference data only: she never places calls or sends anything because of it.
- **Trace:** `live_tool` `note_taker_start`; later tools return `note_taking_active`; after the call a task `meeting-…` and `mail_task_reply` with report=email.
- **Tested by:** unit (MailSpec meeting summary, CoreSpec plan switch), call.
- **Limits:** the voice model is billed for the whole meeting; very long meetings may reach the provider's session limit.

### Calls abroad and putting through to anyone
- **Expected:**
  - Bärbel asks for confirmation before putting the owner through to a number abroad.
  - Enterprise errands can reach any validated destination and retain their 90-second limit.
  - She can put the owner through to contacts and to numbers the owner dictates, not only to ones found in the call.
- **Tested by:** call.

### Google connection through internal company-wide GSuite (OAuth)
- **Expected:**
  - The owner connects Gmail, Calendar and Contacts in the portal, and can disconnect them again.
- **Tested by:** unit, None yet (browser).

### Gmail by voice
- **Expected:**
  - She searches, reads and summarises mail.
  - She sends or replies only after confirmation and behind the PIN.
- **Trace:** `live_tool` `gmail_*`.
- **Tested by:** live `live_private_pin_handoff`, delivery.

### Calendar by voice
- **Expected:**
  - Agenda, search, and creating events after confirmation.
- **Trace:** `live_tool` `calendar_*`.
- **Tested by:** delivery.

### Google Contacts
- **Expected:**
  - When the portal address book has no match, she also searches Google Contacts.
- **Trace:** `live_tool` `contacts_search`; the result source is `google_contacts`.
- **Tested by:** None yet (live).

## Plan switches

`config/global.yaml` → `rules.plans`. These values override the account's own settings; anything not listed keeps the account's or default value.

| Switch | Standard | Pro | Effect |
|---|---|---|---|
| `PHONE_ASSISTANT_TASK_CALLS` | none | signup | Standard tasks only email. Pro tasks may call the owner and run domestic and signup-country errands. Enterprise uses `any` for worldwide errands. |
| `INCOMING_SCREENING_ENABLED` | false | true | Public callers on the account's number are screened. |
| `PHONE_ASSISTANT_DIRECT_CALLS` | false | true | "Connect me to…" |
| `PHONE_ASSISTANT_PUT_THROUGH` | – | found | `found`: only numbers found in this call through Maps. Enterprise: `any`. |
| `PHONE_ASSISTANT_CALLS_ABROAD` | false | false | Only Enterprise permits putting the owner through abroad, after an international charge warning. |
| `PHONE_ASSISTANT_NOTE_TAKER` | false | false | Note-taker in conference calls. Enterprise: true. |
| `TELEMATICA_OUTBOUND_ENABLED`, `INCOMING_MESSAGES_ENABLED`, `INCOMING_SMS_ENABLED` | false | (account setting) | Pro extras, set per installation. |
| `HOME_PHONE_ENABLED` | false | (account setting) | Desk phone handset; sold with Enterprise only, handsets not included. |

Enterprise is a Pro account listed in `enterprise_accounts`: `rules.plans.Enterprise` is applied on top of Pro (calls abroad, putting through to anyone), together with the Google connection and its own Asterisk installation.

## Operator: usage and logs (admin only)

Not sold, and not visible to customers. Only accounts listed by ID in `PHONE_ASSISTANT_PORTAL_ADMINS` (comma-separated, in `config/global.yaml` defaults, currently `stefan`) can open `/admin.html`, after the usual portal sign-in. For everyone else its API answers 404.

### Usage per account
- **What it shows:** a table per account for the current or last month:
  - calls and call minutes (owner and screened calls);
  - Bärbel minutes, i.e. the seconds the voice provider billed;
  - task calls;
  - emails received and sent through the account's Bärbel address;
  - minutes of calls she put through, split into domestic and abroad (abroad = the dialled country differs from the outgoing line's, e.g. a French number on the UK line; an Austrian number on the Austrian line is domestic).
- **Where it comes from:** computed per day from `usage_events` in the user database.
- **Tested by:** unit (CoreSpec usage, PortalSpec admin).

### Logs per account
- The log opens on warnings and errors. Choose an account or a different severity to filter it. The arrows move through 25 entries at a time.
- **Where it comes from:**
  - kept for 30 days in `account_log`;
  - transcripts and cited sources are not stored there.
- **Tested by:** unit (PortalSpec admin).

### Call transcripts

The admin page lists calls across accounts. Select **Transcript** to see the conversation, with one line per speaker turn. Calls with no retained dialogue show **Unavailable**.

Owner, screened and task calls use the same writer for PostgreSQL’s `call_trace` table. The account ID and call ID identify each conversation. Trace retention is 14 days under `rules.runtime.trace_days`. The phone assistant processes live audio without saving new call recordings. Owner dialogue also reaches the service journal.

### API usage
- **What it shows:** per account and month, the requests to each external API and, for OpenAI, input and output tokens:
  - the backend model during calls;
  - the task model;
  - web searches, Google Maps, Gmail, Calendar and Windguru (request counts).
- **Where it comes from:** one row per request in `api_usage`, from 29 November 2026; totals are computed.
- **Tested by:** unit (CoreSpec usage).

### Tools and destinations
- **What it shows:** how often each tool and each put-through destination was used in the last 30 days, and how often it went wrong.
- **Tested by:** unit.

## Decided

- Google services (Gmail, Calendar, Contacts) are Enterprise only, as the code already enforces.
- An Enterprise installation is an Asterisk system like the pre-production one, set up per company.
- Tasks are on every plan.
  - Standard tasks only email: Bärbel never places a phone call for a Standard account.
  - Phone calls in tasks are Pro.
  - Enforced through `PHONE_ASSISTANT_TASK_CALLS`.
- Plan restrictions are configured in `rules.plans`, not in code.
- Only Enterprise can put the owner through abroad. Pro can run an errand abroad in a signup country.
- On Pro, "connect me to…" only reaches numbers she found in the same call through Maps. Putting through to contacts or dictated numbers is Enterprise. Pro task calls are unaffected.
- Usage and logs are for the operator only, not shown in the customer portal.
- The usage, API and log tables only receive new rows; every total is computed when read.
- The home handset is not sold on Pro. Enterprise installations work with desk phones; handsets are not included.

## Open (planning)

- **Numbers from web search:** web results arrive only as text from the hosted search, so for now only Maps numbers count as "found".
- **Length cap** for calls she puts through on Pro.
- **Fair-use allowances per plan:** to be set once a few weeks of usage counts exist.
