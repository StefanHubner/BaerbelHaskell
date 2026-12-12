# How Bärbel is connected

[System diagram](../architecture/BAERBEL_SYSTEM_ARCHITECTURE.svg) · [Diagram guide](../architecture/README.md) · [Runtime architecture](architecture.md)

The miniserver runs Asterisk, `phone-assistant.service` and
`baerbel-portal.service`. The two Haskell processes share PostgreSQL.
The ports below match the [shipped configuration](../config/global.yaml).

## Telephone and provider interfaces

| Link | Interface and purpose |
| --- | --- |
| Carrier ↔ Asterisk | SIP signalling and RTP media. Asterisk manages the lines and bridges connected calls. |
| Asterisk → phone service | FastAGI at `127.0.0.1:4573`. `/account` resolves the registered caller and entry to `PA_ACCOUNT`. `/home-dial` validates the handset destination against current account rules. |
| Asterisk ↔ phone service | AudioSocket carries a UUID and PCM audio. `127.0.0.1:9092` serves owner calls and answered task calls. `:9093` serves restricted public sessions when screening is enabled. |
| Haskell services ↔ Asterisk | AMI at `127.0.0.1:5038`. The phone service checks channel ownership and permissions, controls calls and originates errands and reports. The portal can originate verification calls. |
| Phone service ↔ OpenAI | `wss://api.openai.com/v1/live/sessions` carries voice, transcript deltas and tools. Delegated tasks from phone or email use `POST /v1/responses` over HTTPS. |
| Phone service ↔ AWS | SQS carries inbound SES notifications. S3 stores the message bodies. SES sends replies, account mail and notes. |
| Haskell services → SMS gateway | Verification codes, account PINs and configured call notifications. |
| Haskell services ↔ Google | Enterprise consent and token exchange enable account-scoped Gmail, Calendar and Contacts requests. The web callback is `/api/oauth/google/callback`. A loopback desktop client returns to `/`. |
| Phone service → lookup providers | Google Maps and Windguru use bounded HTTPS requests through `Runtime.Port.HTTP`. |

[`Runtime.Application`](../src/Baerbel/Runtime/Application.hs) dispatches
incoming calls. [`Runtime.OutboundCall.claimOutbound`](../src/Baerbel/Runtime/OutboundCall.hs)
matches an answered task call by its one-use UUID before ordinary owner
dispatch. [`Runtime.Trace.observeCall`](../src/Baerbel/Runtime/Trace.hs)
records speech from all three call types in PostgreSQL. Bärbel keeps text
transcripts and creates no call audio files.

## Website and portal API

CloudFront handles `www` redirection and supplies the visitor country.
The browser uses HTTPS at `baerbel.io`. Nginx forwards requests to the
portal on `127.0.0.1:8080`. The portal serves the packaged frontend.
[`application/api.js`](../../frontend/application/api.js) uses relative
URLs handled by [`Runtime.Portal.route`](../src/Baerbel/Runtime/Portal.hs).

| Endpoint | Behaviour |
| --- | --- |
| `/api/registrations` and `/api/sign-in/challenges` | Start phone verification by SMS or call. Registration also verifies email before checkout. |
| `GET /api/me` | Return account status, preferences, plan, subscription state, available actions and `serviceEndsAt` in Unix seconds when scheduled. |
| `POST /api/me/payment` and `GET /api/me/payment` | Start or resume Revolut checkout and check registration progress. |
| `POST /api/me/subscription/cancel` | Stop renewal and return the paid cutoff. Account deletion remains a separate `DELETE /api/me` request with immediate effect. |
| `POST /api/revolut/webhook` | Verify the signature, then fetch subscription details directly from Revolut. The portal also reconciles subscriptions daily. |
| `/api/me/contacts` and `/api/me/services` | Manage personal contacts and connected services. |
| `GET /api/admin/logs` | Filter by account and severity. The default includes warnings and errors. `before` is the cursor for older entries. |
| `GET /api/admin/transcripts` and `GET /api/admin/transcripts/{account}/{callId}` | List retained calls across accounts and load speaker turns for one call. |
| `GET /api/admin/accounts`, `GET /api/admin/usage`, `GET /api/admin/tools` and `GET /api/admin/api-usage` | Supply account labels, usage, tool counts and provider requests. |

Browser mutations require the configured origin. Account operations use
the signed-in session. Admin endpoints additionally require an active
account in `PHONE_ASSISTANT_PORTAL_ADMINS`. Traced responses include
`X-Baerbel-Request-Id` for matching a request to its portal log entry.
See [configuration](configuration.md) and [registration](registration-backend.md).
