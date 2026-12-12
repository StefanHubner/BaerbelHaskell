# Bärbel registration backend

The English and German portals take Standard and Pro signups. Both plans require a verified phone, a verified email address and a successful first payment. Standard uses the shared number. Pro waits for an operator to commission a dedicated number. Operators enable Enterprise separately.

[Signup and account page](registration.md) · [Frontend contract and deployment handoff](../../frontend/INTEGRATION_HANDOFF.md#miniserver)

## Backend and PostgreSQL

The miniserver runs `phone-assistant-server --portal CONFIG FRONTEND` on loopback behind the HTTPS proxy. The portal, telephone assistant and operator commands share PostgreSQL. [Database startup](../src/Baerbel/Runtime/Store/Database.hs) applies the packaged [schema](../config/schema.sql) in a transaction before opening the service. See [deployment and backups](deployment.md).

| Data | PostgreSQL tables |
| --- | --- |
| Signup | `web_registrations` holds the name, canonical phone, plan, email, verification times, status and eventual user ID. `web_pro_prefixes` stores the requested Pro prefix. The verified phone is unique. |
| Verification and browser access | `web_codes`, `web_sms_sends`, `web_signup_email_codes`, `web_phone_codes`, `web_email_codes` and `web_sessions` track challenges, send limits and sessions. The portal stores code and token digests. |
| Billing | `web_subscriptions` links a registration to the subscription and setup order. `web_service_ends` records the paid cutoff and the previous registration status on expiry. |
| Accounts | `users`, `user_settings`, `web_email_accounts` and `address_book` hold account details. Portal user IDs have the form `web-<registration ID>`. |
| Telephone numbers | `sip_accounts` stores carrier lines. `shared_sip_accounts` and `pro_sip_accounts` assign them. Deletion releases the Pro assignment, while expiry retains it. |
| Google connections | `enterprise_accounts` controls access. `web_oauth` tracks consent attempts. `oauth_clients`, `google_grants`, `google_grant_scopes` and `google_connections` store the resulting credentials and links. |
| Email queues | `web_registration_mail`, `web_welcome_mail` and `web_subscription_mail` track the operator notice, customer welcome and billing notice. |

## Registration and activation

1. The registration form collects the name, plan and phone number. Pro also requires a dedicated number country and accepts an optional UK area code. The portal checks the number against the selected country and [phone metadata](../config/phone-numbers.json), stores it in E.164 form and starts `awaiting_verification`.
2. The portal sends a six-digit code by text, or by voice for UK numbers outside the +447 range. A customer can also request a call. The server returns the selected `channel`. The resend delay applies per phone and channel, and the requester limit counts both. [Portal limits](../config/global.yaml) govern expiry and attempts.
3. Phone verification consumes the code and creates a browser session. An existing verified number opens its existing account or signup. A new signup enters `awaiting_email`. The portal sends a second six-digit code through SES. Verifying that address advances the registration to `awaiting_payment`.
4. [Checkout](#revolut-card-payments) confirms the first payment. The portal creates the user and Bärbel mailbox and queues the operator and welcome emails in one transaction. Standard becomes `active`. Pro enters `pending_provisioning` with an assigned mailbox and a requested prefix. Telephone access waits for activation.

For a pending Pro signup, run `phone-assistant-server --stage-pro CONFIG REGISTRATION_ID DID SIP_FILE`. The private JSON file supplies the carrier `username` and `password`. Staging rejects shared numbers and numbers assigned to another account. Apply the Asterisk configuration during an idle window and verify the endpoint and route before running `phone-assistant-server --activate-pro CONFIG REGISTRATION_ID`. Leave the registration pending if the route fails verification. Restart the assistant during commissioning to load persistent handlers.

[Pro provisioning](../src/Baerbel/Runtime/Store/Provisioning.hs) · [Pro roster](../src/Baerbel/Runtime/Asterisk.hs) · [Asterisk installer](../app/AsteriskMain.hs)

## Asterisk call routes

For owner calls, Asterisk sends the caller number and entry to `agi://127.0.0.1:4573/account`. FastAGI checks the current roster and returns `PA_ACCOUNT`. The AudioSocket handler checks the AMI channel and loads the caller’s current account settings and services before opening a session.

| Incoming call | Route |
| --- | --- |
| Shared number | Admit a matching active Standard owner. Reject other callers. |
| Dedicated number | Admit the matching active Pro owner on that account’s entry. |
| Outside caller on the configured local Pro line | Use the site’s public forwarding and screening settings. |
| Outside caller on an additional Pro line | The generated context enters the owner check. It has no separate public screening route yet. |

The site handset and Telematica bindings belong to `localAccount`. Public screening and forwarding for additional lines still require per-account routing. Test an owner call and an outside call on each commissioned line.

[FastAGI handler](../src/Baerbel/Runtime/Accounts.hs) · [Call dispatch](../src/Baerbel/Runtime/Application.hs) · [Pro endpoint and context generation](../src/Baerbel/Core/Asterisk.hs) · [Dialplan](../config/asterisk/extensions.conf.in)

## HTTP routes

The [portal](../src/Baerbel/Runtime/Portal.hs) binds registrations to the initiating browser or verified owner. Account actions use the session phone. Flow and session cookies are HTTP-only, use SameSite Lax and carry the Secure flag on HTTPS. Browser POST and DELETE requests require the configured origin. Revolut signs its webhook separately. Verification limits return HTTP 429.

| Method and path | Purpose |
| --- | --- |
| `GET /api/registration-options` | Return `countries`, `proCountries`, `plans` and `prices`. |
| `GET /api/region` | Return the landing page currency and prices for the viewer’s country. |
| `POST /api/registrations` | Start a signup and send a phone code. Return the ID, status and channel. |
| `GET /api/registrations/{id}` | Return the registration ID and status. |
| `POST /api/registrations/{id}/resend` or `POST /api/registrations/{id}/call` | Replace a pending code using the default channel or request a spoken code. |
| `POST /api/registrations/{id}/verify` | Verify the phone and start a session. |
| `POST /api/sign-in/challenges` | Send a code to a registered number. Customers retain portal access after expiry. |
| `POST /api/sign-in/challenges/{id}/call` | Request a new spoken code for that challenge. |
| `POST /api/sign-in/challenges/{id}/verify` | Consume the code and establish a session. |
| `DELETE /api/session` | Sign out. |
| `POST /api/me/signup-email` and `POST /api/me/signup-email/verify` | Send and verify the signup email code before checkout. |
| `POST /api/me/payment` and `GET /api/me/payment` | Start or resume checkout and check the registration status. |
| `POST /api/revolut/webhook` | Verify the event and read the subscription state from Revolut. |
| `GET /api/me` | Return profile, status, access number or requested prefix, preferences, `subscriptionState`, `serviceEndsAt`, `canCancelSubscription` and `canDeleteAccount`. |
| `POST /api/me/subscription/cancel` | Stop renewal and return `serviceEndsAt` in Unix seconds. The session stays open. |
| `DELETE /api/me` | Stop billing, delete the account and sign out immediately. |
| `POST /api/me/email/challenge` and `POST /api/me/email/verify` | Send an SES code and confirm a new personal email in the same session. |
| `POST /api/me/email/username` | Replace the generated Bärbel mailbox username once. |
| `POST /api/me/phone/challenge` and `POST /api/me/phone/verify` | Verify a replacement phone by SMS for an active account without a dedicated number. |
| `GET /api/voices` and `GET /api/languages` | Return the portal voice and language choices. |
| `POST /api/me/voice` and `POST /api/me/default-language` | Save an active account’s voice and default language independently. |
| `GET /api/me/contacts`, `POST /api/me/contacts` and `DELETE /api/me/contacts` | List, add or remove [address book](address-book.md) entries. |
| `POST /api/me/contacts/import` | Import a vCard file. |
| `GET /api/me/services` | Return Gmail, Calendar and Contacts status for an active Enterprise account. |
| `POST /api/me/services/{service}/connect` | Start Google consent for `gmail`, `calendar` or `contacts` and return the authorization URL. |
| `GET /api/oauth/google/callback` | Check and consume the OAuth attempt, exchange the code, save the grant and redirect to the service settings. |
| `DELETE /api/me/services/{service}` | Remove a connection and prune its grant when the last link is gone. |
| `POST /api/me/services/gmail/pin` | Send a keypad PIN to the verified phone after recent phone authentication and a usable Gmail grant. |

## Connected services

The operator enables Enterprise with `phone-assistant-server --enable-enterprise CONFIG ACCOUNT`. Google consent and disconnection are separate for Gmail, Calendar and Contacts. Gmail shows `pin_required` until the account has a four-digit keypad PIN. The server saves its hash after SMS acceptance. The six-digit portal codes are independent.

The public portal uses a web OAuth client with the registered HTTPS callback. The private loopback portal can reuse a single stored desktop client. Each consent attempt binds a single-use state and PKCE verifier to the account, service and session. The portal validates the returned scopes before replacing a working connection. The next call reads the updated credentials. Disconnecting Gmail leaves self-notes available through the owner’s Bärbel mailbox.

[PIN delivery](../src/Baerbel/Runtime/Accounts.hs) · [Google consent](../src/Baerbel/Runtime/Portal/Google.hs) · [Credential store](../src/Baerbel/Runtime/Store/Accounts.hs) · [Google web-server OAuth](https://developers.google.com/identity/protocols/oauth2/web-server)

## Operator and customer emails

The portal uses SES and the [portal email templates](../config/instructions/en.yaml). The operator notice goes to `rules.mail_forwarding.to` with the name, plan, masked phone and registration ID. Pending Pro setup also includes the requested prefix. The customer welcome gives the Bärbel address and either the active number or the requested Pro prefix.

The mail worker marks each queue item `submitting` before sending. SES acceptance records `sent`. A definite failure returns the item to `pending`. An uncertain submission goes to `needs_review`. Billing notices give the end time in UTC and distinguish a stopped renewal from a failed payment. Deletion sends a separate confirmation directly after the account is removed.

## Revolut card payments

Phone and email verification lead to `awaiting_payment`. `POST /api/me/payment` creates or resumes the Revolut subscription for the chosen plan. The first successful payment activates Standard or queues Pro for setup. `GET /api/me/payment` checks Revolut after 20 quiet seconds. The secret key and webhook signing secret are private installation settings.

For cancellation the portal reads `current_cycle_id`, then fetches `/api/subscriptions/{subscription_id}/cycles/{cycle_id}` and saves the paid cutoff from `end_date`. It checks the cycle before asking Revolut to stop renewal. An overdue renewal starts an unpaid cycle, so its `start_date` is the last paid boundary. If cancellation arrives before payment confirmation, the cycle order distinguishes a paid signup from an abandoned checkout. See the [Merchant API schema](https://developer.revolut.com/docs/api/merchant/2026-10-06.yaml) and [subscription lifecycle](https://developer.revolut.com/docs/guides/merchant/billing-subscriptions/subscription-lifecycle).

The signed webhook and the daily check both read the subscription from Revolut. They use the same database transition as a portal cancellation. PostgreSQL stores the deadline in `web_service_ends` and queues the notice in `web_subscription_mail`. A local worker checks for due deadlines at startup and every five seconds, independently of the daily provider check. It marks the registration `expired` and saves the previous status. A successful retry restores that status, including a pending Pro setup, without creating another account or welcome email.

Expiry stops paid calls, tasks, mail and SMS. Customers keep their account, settings and assigned number until they explicitly delete the account. The English and German pages display the cutoff in local time. Email notices give the time in UTC. Enterprise and operator-created accounts remain operator-managed.

## Passkey sign-in (deferred)

The portal uses phone codes for sign-in. The following passkey routes and tables are proposals.

Offer **Add a passkey** after phone verification and account activation. Standard users can enroll immediately. Pro users can enroll once their dedicated number is active. On later visits, a discoverable passkey lets the user sign in without typing a phone number. Both passkey and SMS sign-in issue the same browser session. Use SMS for recovery. Asterisk matches callers by verified mobile. Gmail's telephone PIN has its own phone authentication route.

Give each enrolled user a stable, random WebAuthn user handle. Store each unique credential ID, public key, signature counter, backup metadata, and creation and last-used dates against that user in `passkeys`. Use expiring `passkey_challenges` for enrollment and sign-in.

| Method and path | Purpose |
| --- | --- |
| `POST /api/me/passkeys/options` | Start enrollment for a recently authenticated user and return creation options. |
| `POST /api/me/passkeys/verify` | Verify the browser's WebAuthn registration response and save the public credential in PostgreSQL. |
| `POST /api/sign-in/passkey/options` | Issue a sign-in challenge for the browser and return request options for discoverable credentials. |
| `POST /api/sign-in/passkey/verify` | Resolve the account from the credential and user handle, verify the signed response, and issue a browser session. |
| `GET /api/me/passkeys` | List the signed-in user's passkeys with their creation and last-used dates. |
| `DELETE /api/me/passkeys/{id}` | Require recent authentication, remove that user's credential and invalidate sessions created with it. |

Choose a stable production HTTPS origin and configure the WebAuthn relying-party ID for that domain. Use browser WebAuthn and evaluate the Haskell `webauthn` library against the project's Stack resolver. Require local user verification through the authenticator. Bind each challenge to its purpose and browser session, and bind enrollment to the signed-in user. Consume challenges once and verify the expected origin, relying-party ID, and user presence and verification on the server. For sign-in, also verify the signature and account binding before creating a session. Support authenticators whose counters stay at zero and apply the WebAuthn counter checks when they report a counter. Check synced and device-bound passkeys, one-use challenges, the expected HTTPS origin, removal and SMS recovery. [WebAuthn specification](https://www.w3.org/TR/webauthn-3/) · [Haskell WebAuthn library](https://github.com/tweag/webauthn)
