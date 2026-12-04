# How Bärbel is connected

Asterisk, the Haskell phone assistant (`phone-assistant.service`), and the Haskell web portal (`baerbel-portal.service`) run on the miniserver at `192.168.50.83`.

| Link | Interface | What it does |
| --- | --- | --- |
| Phone carrier ↔ Asterisk | SIP and RTP | Asterisk receives and places calls and bridges the phone lines when a call is put through. |
| Asterisk → Haskell phone assistant | FastAGI over TCP, `127.0.0.1:4573` | At `/account`, Asterisk passes the presented caller number and the shared or dedicated entry. Haskell looks up the account in SQLite and returns `PA_ACCOUNT` for an eligible owner call. |
| Asterisk ↔ Haskell phone assistant | AudioSocket over TCP, `127.0.0.1:9092` for owner calls and `:9093` for public screening | Carries live PCM audio and identifies the call by UUID. |
| Haskell phone assistant ↔ Asterisk | Asterisk Manager Interface (AMI), `127.0.0.1:5038` | Haskell matches the UUID to the Asterisk channel, checks its permissions, and controls actions such as redirecting or hanging up. |
| Haskell phone assistant ↔ OpenAI | Secure WebSocket to `api.openai.com:443` | Streams live audio and exchanges session events and tool calls. Haskell runs the tools and returns their results. |
| Browser ↔ Haskell portal | HTTPS at `https://baerbel.io` via CloudFront → Nginx `origin.baerbel.io:443` → HTTP `127.0.0.1:8080` | The portal serves the static HTML and JavaScript. The browser uses ordinary `fetch` requests to relative `/api/` URLs for signup, sign-in, and account settings. Nginx asks for the shared pre-alpha password everywhere except the landing page and its assets. |

The two Haskell processes share `/var/lib/phone-assistant/users.sqlite3`. The portal verifies the mobile by SMS, activates UK Standard accounts on the shared number, and queues Pro accounts for manual setup. It also queues the operator's registration email. The phone assistant reads the account and its enabled services from SQLite when a call starts.

In the current code, Enterprise accounts can connect Gmail, Calendar, and Contacts. The browser goes to Google for consent, and Haskell exchanges the returned code and saves the grant in SQLite. The private desktop client returns to `/`. A configured web client returns to `/api/oauth/google/callback`. During a call, Haskell uses the saved grant to call the Google APIs over HTTPS.

[Asterisk and call runtime](architecture.md) · [Portal setup](../../frontend/INTEGRATION_HANDOFF.md) · [Registration and API routes](../../backend/registration-backend.md)
