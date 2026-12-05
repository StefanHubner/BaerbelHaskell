# Bärbel configuration

| Source in the checkout | Installed location | Contents |
|---|---|---|
| `config/global.yaml` | `/etc/phone-assistant/global.yaml` | Shared application settings. The installed file includes private service credentials. Chat uses `gpt-6.2-sol`, low reasoning and Fast mode (API tier `priority`). |
| `config/instructions/<language>.yaml` | `/etc/phone-assistant/instructions/<language>.yaml` | Prompts, spoken copy and outcome messages per language. `rules.live.base_language` names the complete file; the others overlay it key by key. The per-user `PHONE_ASSISTANT_DEFAULT_LANGUAGE` picks the overlay; voice (`OPENAI_LIVE_VOICE`) is independent. |
| `config/tools/` | `/etc/phone-assistant/tools/` | Tool schemas and provider settings grouped in `google.yaml`, `windguru.yaml` and `assistant.yaml`. |
| `config/asterisk.yaml` | `/etc/phone-assistant/asterisk.yaml` | Private site settings for the network, AMI, handset, Telematica and routing. The checkout copy is Git-ignored. |
| `config/asterisk/*.conf.in` | Release `config/asterisk/` | Reusable Asterisk templates. The installer writes the rendered modules under `/etc/asterisk/phone-assistant/`. |
| `config/schema.sql` | `/etc/phone-assistant/schema.sql` | The PostgreSQL schema for user accounts and SIP assignments, Google authorisations, memory, delivery receipts, the event cursor, the portal, mail and usage. Every start applies it. `installation.database` holds the connection string. |
| `config/phone-numbers.json` | `/etc/phone-assistant/phone-numbers.json` | Shared numbering reference data. |

The private files have mode `0600`. `INCOMING_EVENTS_FILE` points to the
call event feed written by Asterisk. PostgreSQL tracks how far it has been read.

## Asterisk

`make config` copies the checkout's site YAML to `/etc/phone-assistant/`,
then runs `asteriskconfig` against that copy, the release templates and
PostgreSQL. Standard users share one SIP assignment. The existing carrier
uses a separate inbound challenge and outbound authentication for that
line. The site YAML holds the inbound challenge. The database holds the
outbound SIP assignment and each Pro user's dedicated DID and credentials.

`localAccount` associates the handset extension and existing Telematica
and forwarding routes with a Pro account. The installer gets that
account's registered caller number from PostgreSQL. It generates each Pro
endpoint and authentication section from the same template. The handset uses the local
account’s DID as its UK caller ID through A&A. Austrian calls use the
Telematica identity.

## Connect a Google service

After consent, import the token on the miniserver with the installed binary.

```sh
phone-assistant-server --connect-google /etc/phone-assistant/global.yaml ACCOUNT SERVICE TOKEN_FILE
```

Use `gmail`, `calendar` or `contacts` for `SERVICE`. Restart Bärbel after
import and remove the temporary export. Enterprise accounts get the Google
tools they have connected. The operator can enable Enterprise with
`phone-assistant-server --enable-enterprise CONFIG ACCOUNT`. Protected Gmail
tools use the existing four-digit PIN.

See [deployment](deployment.md) for installation, recovery and call tracing.
