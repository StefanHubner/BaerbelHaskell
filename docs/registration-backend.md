# Bärbel registration backend

Standard activates after phone verification and uses the existing shared Bärbel number. Pro starts with the same signup, then waits for the operator to assign and commission a dedicated number. Enterprise is assigned by the operator and enables Google connections. Signup and the assistant are in English.

## Backend and SQLite

Run the Haskell portal on the miniserver (`192.168.50.83`) in `--portal` mode, behind an HTTPS reverse proxy. The API, FastAGI handler and call runtime use the existing `/var/lib/phone-assistant/users.sqlite3`. Run both processes and the operator's database commands as the private file's service owner. [Frontend contract and deployment handoff](../../frontend/INTEGRATION_HANDOFF.md#miniserver)

| Data | SQLite ownership |
| --- | --- |
| Signup | New `registrations` table holds name, canonical mobile, plan, email, verification time, status and eventual user ID. |
| Phone verification and browser access | New tables for expiring verification challenges and browser sessions. Store code digests and session-token digests. An authenticated session resolves to its own registration or account. |
| Active accounts | Existing `users` and `user_settings`. The call roster excludes staged Pro users while their verified registration is pending. A blank keypad PIN keeps Gmail tools unavailable until setup. |
| Telephone numbers | `sip_accounts` holds each carrier line on its own. `shared_sip_accounts` names the line Standard accounts share; `pro_sip_accounts` gives a Pro account its own line through the operator's provisioning step. Closing an account frees its line. |
| Service connections | `enterprise_accounts` controls access. Existing `oauth_clients`, `google_grants`, `google_grant_scopes` and `google_connections` store credentials. A short-lived OAuth attempt binds a browser session and account to one service. |
| Registration email | New `registration_email_outbox` with one event per verified registration and a delivery state. |

Back up SQLite before deploying. The portal creates its tables in one transaction. Account creation, verification consumption and outbox insertion share a transaction. The existing phone and dedicated number constraints enforce uniqueness. A verified code is consumed once, and a phone number has at most one verified registration and one registration email event.

## Registration and activation

1. Collect display name, mobile, Standard or Pro, and email for receipts and setup contact. Normalize to E.164 using the selected phone-number country and existing numbering metadata. Send a short-lived, single-use code through the existing phone-verification infrastructure. Limit attempts and resends by phone and requester. A verified number already linked to an account resolves to that account through sign-in.
2. For **Standard**, successful verification creates an active `users` row and links it to the registration. Return the existing shared access number from `sip_accounts`. The next call can use the committed row.
3. For **Pro**, successful verification puts the registration in `pending_provisioning` and queues the operator email. The signed-in customer sees that setup is pending. The operator confirms the dedicated number and where screened calls should ring, defaulting to the verified mobile. The operator obtains carrier credentials and uses a local command to stage the user and their `sip_accounts` assignment in one transaction. The user stays inactive while the route is staged.
4. The operator uses the existing `asteriskconfig` installer during an idle window to render and apply the dedicated endpoint and dialplan from SQLite. Check the loaded endpoint and routes, then activate the account with a local command. Test an owner call and an outside call to the dedicated number. If a check fails, return the account to pending, roll back the carrier configuration on Asterisk as needed, and retain the registration for retry. Once active, the customer's registration status includes their dedicated number.

The phone picker covers the United Kingdom (+44), Austria (+43), and Germany (+49). Launch activation for verified UK mobiles first. The current keypad PIN delivery and the Pro roster renderer are UK-specific. Offer verified expressions of interest for Austria and Germany while commissioning SMS verification, PIN delivery and inbound caller-ID handling in each country. Offer a Pro dedicated number in a country once its carrier and routing path are commissioned. [Registration fields](registration.md) · [PIN delivery](../src/Baerbel/Runtime/Accounts.hs#L151) · [Current Pro roster](../src/Baerbel/Runtime/Asterisk.hs#L86)

## Asterisk call routes

Asterisk already asks Bärbel who is calling over `agi://127.0.0.1:4573/account`, passing the carrier-presented caller number and the shared or dedicated entry. Bärbel returns `PA_ACCOUNT` for an eligible owner call. The AudioSocket handler confirms the account and permission against the matching AMI channel before loading personal resources.

| Incoming call | Route |
| --- | --- |
| Shared number, caller ID matches an active Standard account's verified mobile | FastAGI returns the account ID and Bärbel opens the owner session. |
| Shared number, any other caller | Reject the call under the existing shared-number rules. |
| Active Pro number, caller ID matches the owner's verified mobile | FastAGI checks the caller against that specific account and opens the owner session. |
| Active Pro number, outside caller | The authenticated endpoint and called number select the account. Open restricted screening and route handoff or messages only to that Pro account's configured destinations. |
| Unassigned or inactive dedicated number | Reject before owner admission, screening or forwarding. |

FastAGI and AudioSocket load the active roster from SQLite at call entry. The account's current settings and connected tools are read when the session opens. The application lifecycle still owns persistent notification workers and Pro call handlers.

The current renderer generates extra Pro SIP endpoints, but its extra Pro contexts enter the owner route and the existing public forwarding setup is tied to `localAccount`. Add account-specific screening and forwarding before commissioning a second Pro line. Preserve the carrier authentication and presentation checks, and keep the existing site handset and Telematica bindings scoped to their configured account. [FastAGI handler](../src/Baerbel/Runtime/Accounts.hs#L59) · [Call dispatch](../src/Baerbel/Runtime/Application.hs#L166) · [Pro endpoint and context generation](../src/Baerbel/Core/Asterisk.hs#L64)

## HTTP routes

All account actions use the account ID resolved from the verified browser session. Registration status is scoped to the browser that started the challenge or to the authenticated owner. Use secure, HTTP-only session cookies and protect state-changing requests against cross-site requests. Return `429` when verification limits are reached and use generic public responses when a number is already registered.

| Method and path | Purpose |
| --- | --- |
| `GET /api/registration-options` | Return Standard and Pro, phone countries and current availability. |
| `POST /api/registrations` | Validate signup fields, create or resume a pending signup and send a phone verification challenge. |
| `GET /api/registrations/{id}` | Return the registration status and the shared or dedicated access number when active. |
| `POST /api/registrations/{id}/resend` | Replace the pending code subject to resend limits. |
| `POST /api/registrations/{id}/verify` | Consume the code, create a browser session and activate Standard or queue Pro for manual setup. Verified interest stays pending country availability. |
| `POST /api/sign-in/challenges` | Send a sign-in code to a previously verified number for an active account or pending Pro registration. Use this route again for a resend. |
| `POST /api/sign-in/challenges/{id}/verify` | Consume the code and establish an authenticated session. |
| `DELETE /api/session` | Invalidate the browser session. |
| `GET /api/me` | Return the signed-in user's profile, registration status and access number, when available. |
| `POST /api/me/email/challenge` | Request an SES verification code for the active account's proposed personal email. |
| `POST /api/me/email/verify` | Confirm the code in the same session and save the personal email. |
| `GET /api/me/services` | Return Gmail, Calendar and Contacts status for an active Enterprise account. |
| `POST /api/me/services/{service}/connect` | Start Google consent for `gmail`, `calendar` or `contacts` and return the authorization URL. |
| `GET /api/oauth/google/callback` | Validate and consume the OAuth attempt, exchange the code, save the grant and redirect back to the service settings. |
| `DELETE /api/me/services/{service}` | Remove the account's service connection and delete its local grant once the last connection using it is removed. |
| `POST /api/me/services/gmail/pin` | Issue or reissue the separate telephone keypad PIN to the verified mobile after recent phone authentication and a usable Gmail grant. |

The operator stages and activates Pro accounts with local commands. Handle carrier credentials and Asterisk configuration through those commands and the existing installer.

## Connected services

The Google connection routes and phone tools require an active Enterprise account. Enable Enterprise for an existing account with `phone-assistant-server --enable-enterprise CONFIG ACCOUNT`.

- **Gmail** uses the existing read and send scopes. The service status shows `pin_required` after consent until a PIN has been provisioned. Reuse the current SMS transport and PIN hash format. Track delivery separately so a failed or uncertain issuance can be recovered. Signup codes and the Gmail keypad PIN have separate lifecycles.
- **Calendar** uses the existing calendar-list and event scopes. It becomes available on the next call after the grant is saved.
- **Contacts** uses the existing read-only scope. It becomes available on the next call after the grant is saved, including caller lookup under the existing screening permissions.

Use a web OAuth client with a fixed HTTPS callback. Reuse the existing scope and token validation code. Bind a short-lived, single-use `state` and PKCE verifier to the account, service and browser session. Request offline access and validate the scopes Google actually granted. Save through the existing transactional credential store, which updates the grant, scopes and service connection together. Preserve a working connection if new consent fails or returns insufficient scopes. Reuse a still-valid refresh token only when it covers the requested service and belongs to the same Google authorization. Report a revoked grant as requiring reconnection. The next call sees a connection or disconnection directly from SQLite. Confirm the production Google consent setup and any required verification before public signup. [Existing credential store](../src/Baerbel/Runtime/UserDatabase.hs#L47) · [Google web-server OAuth](https://developers.google.com/identity/protocols/oauth2/web-server)

Keep the owner session usable if an optional connection disappears. Disconnecting Gmail disables its inbox tools. Emailed notes use the account’s Bärbel mailbox and its verified destination.

## Operator emails

Queue one email when the mobile is verified. Use **New Bärbel Standard registration** for an activated Standard account and **New Bärbel Pro registration — setup required** for a pending Pro account. Label verified country-interest requests separately. Include the name, country, plan, masked mobile, registration ID and current status. The configured private recipient can use the registration ID to look up the full record locally.

A worker sends from a configured transactional mailbox to the operator address. Record acceptance and retry definite transient failures using the same event ID. For an uncertain submission, reconcile with the provider or flag it for operator review before resending. Activation and telephone access proceed independently of email delivery.

## Delivery order and checks

1. Add the SQLite migration, phone verification, Standard activation, live account lookup and registration email. Check that a newly verified Standard user reaches the shared number on the next call, and that duplicate submissions create one account and one notification.
2. Add browser sessions and the Gmail, Calendar and Contacts activators. Check consent rejection, duplicate and wrong-account callbacks, partial scopes, disconnection, PIN delivery and the tool set on the next call.
3. Add the manual Pro provisioning commands and per-account public routing. Check that a pending Pro account cannot take calls, two Pro numbers keep their owners and forwarding destinations separate, and a failed configuration apply leaves the registration available for retry.

## Revolut card payments

Paid UK signups move to `awaiting_payment` after phone verification. `POST /api/me/payment` creates a Revolut customer and a subscription on the plan's variation (`rules.revolut.variations`) with the registration ID as external reference, and returns the setup order's card field token; it resumes that subscription while its setup order is payable. `web_subscriptions` links the registration to its subscription. Revolut's signed webhook (`POST /api/revolut/webhook`, HMAC-SHA256, five-minute window) only names a subscription; the portal reads its state back from Revolut, and an active subscription runs the same step that verification used to: activate Standard or queue Pro, plus the operator email. `GET /api/me/payment` asks Revolut itself after 20 quiet seconds. The secret key and webhook signing secret are private installation settings (`REVOLUT_SECRET_KEY`, `REVOLUT_WEBHOOK_SECRET`).

## Passkey sign-in (deferred)

The first release uses SMS for browser sign-in. The design below is for a later release.

Offer **Add a passkey** after phone verification and account activation. Standard users can enroll immediately. Pro users can enroll once their dedicated number is active. On later visits, a discoverable passkey lets the user sign in without typing a phone number. Both passkey and SMS sign-in issue the same browser session. Use SMS for recovery. Asterisk matches callers by verified mobile. Gmail's telephone PIN has its own phone authentication route.

Give each enrolled user a stable, random WebAuthn user handle. Store each unique credential ID, public key, signature counter, backup metadata, and creation and last-used dates against that user in `passkeys`. Use expiring `passkey_challenges` for enrollment and sign-in.

| Method and path | Purpose |
| --- | --- |
| `POST /api/me/passkeys/options` | Start enrollment for a recently authenticated user and return creation options. |
| `POST /api/me/passkeys/verify` | Verify the browser's WebAuthn registration response and save the public credential in SQLite. |
| `POST /api/sign-in/passkey/options` | Issue a sign-in challenge for the browser and return request options for discoverable credentials. |
| `POST /api/sign-in/passkey/verify` | Resolve the account from the credential and user handle, verify the signed response, and issue a browser session. |
| `GET /api/me/passkeys` | List the signed-in user's passkeys with their creation and last-used dates. |
| `DELETE /api/me/passkeys/{id}` | Require recent authentication, remove that user's credential and invalidate sessions created with it. |

Choose a stable production HTTPS origin and configure the WebAuthn relying-party ID for that domain. Use browser WebAuthn and evaluate the Haskell `webauthn` library against the project's Stack resolver. Require local user verification through the authenticator. Bind each challenge to its purpose and browser session, and bind enrollment to the signed-in user. Consume challenges once and verify the expected origin, relying-party ID, and user presence and verification on the server. For sign-in, also verify the signature and account binding before creating a session. Support authenticators whose counters stay at zero and apply the WebAuthn counter checks when they report a counter. Check synced and device-bound passkeys, one-use challenges, the expected HTTPS origin, removal and SMS recovery. [WebAuthn specification](https://www.w3.org/TR/webauthn-3/) · [Haskell WebAuthn library](https://github.com/tweag/webauthn)
