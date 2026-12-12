# Bärbel configuration

[System diagram](../architecture/BAERBEL_SYSTEM_ARCHITECTURE.svg) · [Diagram guide](../architecture/README.md) · [Runtime architecture](architecture.md)

The phone service and portal read `/etc/phone-assistant/global.yaml`. Its
private `installation.environment` holds shared credentials and
`installation.database` holds the PostgreSQL connection string.
[`Runtime.Config.mergeConfig`](../src/Baerbel/Runtime/Config.hs) combines
the release defaults with the installed private settings. The server reads
individual account settings, PIN hashes and Google grants from PostgreSQL.

## Files and ownership

Paths in the first column are relative to [`config/`](../config/). The
installer puts the shared files beside the installed `global.yaml`.

| File | Purpose |
| --- | --- |
| [`global.yaml`](../config/global.yaml) | Models, provider limits, plan rules, portal countries and prices, mail, logging and call timing. The installed copy has mode `0600`. |
| [`instructions/<language>.yaml`](../config/instructions/) | Prompts, spoken text and outcome messages. The base file also defines portal emails and errors. |
| [`tools/`](../config/tools/) | `assistant.yaml`, `google.yaml`, `mail.yaml` and `windguru.yaml` supply tool schemas and provider settings. |
| `phone-numbers.json` | Shared numbering metadata loaded by `Runtime.Config.loadGlobal`. `Core.PhoneNumber` builds the validator used for calls and portal inputs. |
| [`schema.sql`](../config/schema.sql) | `Runtime.Store.Database.withDatabase` applies the schema when opening the database pool. It covers accounts, SIP lines, registrations, subscriptions, grants, mail, receipts, usage and traces. |
| `asterisk.yaml` | Private site settings for networking, AMI, handset, Telematica and routing. The checkout copy is Git-ignored. |
| [`asterisk/*.conf.in`](../config/asterisk/) | Release templates for `asteriskconfig`. The installer writes the generated files under `/etc/asterisk/phone-assistant/`. |

## Accounts and call policy

[`Core.Accounts.accountSettings`](../src/Baerbel/Core/Accounts.hs) combines
shared and personal settings. `rules.plans` fixes capabilities by plan.
An entry in `enterprise_accounts` adds the Enterprise switches to Pro.
`PHONE_ASSISTANT_TASK_CALLS` selects `none` for Standard, `signup` for Pro
and `any` for Enterprise. Pro errands abroad use the calling codes in
`rules.portal.countries`. `PHONE_ASSISTANT_CALLS_ABROAD` governs direct
calls independently. See the [task matrix](task-matrix.md#call-policy).

The default conversation limit in `rules.outbound.conversationSeconds` is
90 seconds. A Pro errand outside the account line's country uses
`signupErrandSeconds`, currently 600 seconds. `rules.mail.taskSeconds`
bounds the whole task. [`Core.Call.forErrand`](../src/Baerbel/Core/Call.hs)
applies these call rules. `Core.Routing.selectRoute` chooses the provider
for direct calls, including the separate Austrian Telematica route.

`rules.live` defines the voice and language catalogues, the portal voice
shortlist, `base_language` and `number_languages`. The base instructions
are complete. Other files overlay available keys. `OPENAI_LIVE_VOICE` and
`PHONE_ASSISTANT_DEFAULT_LANGUAGE` are separate account choices. Explicit
errand language takes priority over the destination prefix and owner default.

## Portal, mail and logs

- `PHONE_ASSISTANT_PORTAL_ORIGIN` is the browser origin for mutations.
  `PHONE_ASSISTANT_PORTAL_ADMINS` lists account IDs separated by commas.
  `rules.portal` sets the port, verification limits, signup countries and
  available Pro number countries.
- `rules.revolut` supplies the API and checkout URLs, API version and plan
  variations. The repository defaults use the sandbox. Keep
  `REVOLUT_SECRET_KEY` and `REVOLUT_WEBHOOK_SECRET` in the private installation.
  `web_service_ends` stores each paid cutoff returned through the billing path.
- When `BAERBEL_MAIL_ENABLED` is on, [`Core.MailConfig`](../src/Baerbel/Core/MailConfig.hs)
  reads the domain, S3 bucket, SQS queue URL, AWS region and credentials,
  daily send limit and forwarding rules. `BAERBEL_MAIL_FROM` supplies the
  portal sender. Notes use the owner's Bärbel mailbox.
- `rules.runtime.trace_days` defaults to 14 days for PostgreSQL call events
  and transcripts. `PHONE_ASSISTANT_LOG_FILE` optionally mirrors the phone
  service log to a file. `rules.portal.trace` sets the separate request log.
  `INCOMING_EVENTS_FILE` points to the Asterisk event feed. PostgreSQL stores
  the read position for the SMS worker.

## Asterisk

`make config` installs the private site YAML and runs `asteriskconfig`
against the release templates and database. Standard accounts share a SIP
line. Each Pro account has a dedicated number and can have separate outbound
credentials. `localAccount` identifies the Pro account using the handset,
Telematica and public forwarding. [`Runtime.Asterisk`](../src/Baerbel/Runtime/Asterisk.hs)
reads the roster and applies the files rendered by `Core.Asterisk.renderSite`.
See [deployment](deployment.md) for the installation sequence.

## Google services

Enterprise users can connect Gmail, Calendar and Contacts in the portal.
The web client uses `PHONE_ASSISTANT_PORTAL_GOOGLE_CLIENT_ID` and
`PHONE_ASSISTANT_PORTAL_GOOGLE_CLIENT_SECRET`. An operator can also import
a consent export with the installed binary.

```sh
phone-assistant-server --connect-google /etc/phone-assistant/global.yaml ACCOUNT SERVICE TOKEN_FILE
```

Use `gmail`, `calendar` or `contacts` for `SERVICE`. Remove the private
export after a successful import. Protected Gmail operations require a PIN.
The operator commands are `--enable-enterprise CONFIG ACCOUNT` and
`--issue-pin CONFIG ACCOUNT`. The latter sends a real SMS.
