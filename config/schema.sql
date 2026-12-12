-- The current schema. Every start applies it, so each statement leaves an existing database as it is.
-- The lock lets one process at a time apply it.
SELECT pg_advisory_xact_lock(0);

CREATE TABLE IF NOT EXISTS user_types (
    name TEXT PRIMARY KEY CHECK (name IN ('Standard', 'Pro'))
);

INSERT INTO user_types VALUES ('Standard'), ('Pro') ON CONFLICT DO NOTHING;

CREATE TABLE IF NOT EXISTS users (
    id TEXT PRIMARY KEY,
    user_type TEXT NOT NULL REFERENCES user_types(name),
    name TEXT NOT NULL,
    phone TEXT NOT NULL UNIQUE,
    pin_hash TEXT NOT NULL,
    memory_updated_at TEXT
);

CREATE TABLE IF NOT EXISTS enterprise_accounts (
    user_id TEXT PRIMARY KEY REFERENCES users(id) ON UPDATE CASCADE ON DELETE CASCADE
);

CREATE TABLE IF NOT EXISTS user_settings (
    user_id TEXT NOT NULL REFERENCES users(id) ON DELETE CASCADE,
    name TEXT NOT NULL CHECK (name <> 'PHONE_ASSISTANT_PRIVATE_PIN_HASH'),
    value TEXT NOT NULL,
    PRIMARY KEY (user_id, name)
);

CREATE TABLE IF NOT EXISTS oauth_clients (
    client_id TEXT PRIMARY KEY,
    client_secret TEXT NOT NULL
);

CREATE TABLE IF NOT EXISTS google_grants (
    user_id TEXT NOT NULL REFERENCES users(id) ON DELETE CASCADE,
    grant_id BIGINT NOT NULL,
    client_id TEXT NOT NULL REFERENCES oauth_clients(client_id),
    refresh_token TEXT NOT NULL,
    PRIMARY KEY (user_id, grant_id),
    UNIQUE (user_id, client_id, refresh_token)
);

CREATE TABLE IF NOT EXISTS google_grant_scopes (
    user_id TEXT NOT NULL,
    grant_id BIGINT NOT NULL,
    scope TEXT NOT NULL,
    PRIMARY KEY (user_id, grant_id, scope),
    FOREIGN KEY (user_id, grant_id) REFERENCES google_grants(user_id, grant_id) ON DELETE CASCADE
);

CREATE TABLE IF NOT EXISTS google_connections (
    user_id TEXT NOT NULL,
    service TEXT NOT NULL CHECK (service IN ('gmail', 'calendar', 'contacts')),
    grant_id BIGINT NOT NULL,
    PRIMARY KEY (user_id, service),
    FOREIGN KEY (user_id, grant_id) REFERENCES google_grants(user_id, grant_id) ON DELETE CASCADE
);

CREATE TABLE IF NOT EXISTS user_memory (
    user_id TEXT NOT NULL REFERENCES users(id) ON DELETE CASCADE,
    key TEXT NOT NULL,
    value TEXT NOT NULL,
    PRIMARY KEY (user_id, key)
);

CREATE TABLE IF NOT EXISTS delivery_receipts (
    user_id TEXT NOT NULL REFERENCES users(id) ON DELETE CASCADE,
    service TEXT NOT NULL CHECK (service IN ('gmail', 'calendar')),
    request_id TEXT NOT NULL,
    fingerprint TEXT NOT NULL,
    result TEXT NOT NULL,
    created_at TIMESTAMPTZ NOT NULL DEFAULT now(),
    PRIMARY KEY (user_id, service, request_id)
);

CREATE TABLE IF NOT EXISTS sms_receipts (
    user_id TEXT NOT NULL REFERENCES users(id) ON DELETE CASCADE,
    request_id TEXT NOT NULL,
    fingerprint TEXT NOT NULL,
    status TEXT NOT NULL,
    created_at TIMESTAMPTZ NOT NULL DEFAULT now(),
    kind TEXT NOT NULL,
    fallback BOOLEAN NOT NULL,
    PRIMARY KEY (user_id, request_id)
);

CREATE TABLE IF NOT EXISTS event_cursors (
    user_id TEXT NOT NULL REFERENCES users(id) ON DELETE CASCADE,
    file_key TEXT NOT NULL,
    position BIGINT NOT NULL,
    anchor_length BIGINT NOT NULL,
    anchor TEXT NOT NULL,
    PRIMARY KEY (user_id, file_key)
);

CREATE TABLE IF NOT EXISTS address_book (
    user_id TEXT NOT NULL REFERENCES users(id) ON UPDATE CASCADE ON DELETE CASCADE,
    name_key TEXT NOT NULL,
    name TEXT NOT NULL,
    number TEXT NOT NULL,
    label TEXT NOT NULL,
    PRIMARY KEY (user_id, name_key, number)
);

CREATE INDEX IF NOT EXISTS address_book_number ON address_book(user_id, number);

-- The log and usage tables only ever receive new rows; every total is computed when read.
CREATE TABLE IF NOT EXISTS account_log (
    id BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
    user_id TEXT NOT NULL REFERENCES users(id) ON UPDATE CASCADE ON DELETE CASCADE,
    at TIMESTAMPTZ NOT NULL DEFAULT now(),
    level TEXT NOT NULL,
    kind TEXT NOT NULL,
    call_id TEXT,
    event TEXT NOT NULL,
    subject TEXT,
    summary TEXT NOT NULL
);

CREATE INDEX IF NOT EXISTS account_log_recent ON account_log(user_id, at);

CREATE TABLE IF NOT EXISTS usage_events (
    id BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
    user_id TEXT NOT NULL REFERENCES users(id) ON UPDATE CASCADE ON DELETE CASCADE,
    at TIMESTAMPTZ NOT NULL DEFAULT now(),
    kind TEXT NOT NULL,
    call_id TEXT,
    seconds BIGINT NOT NULL
);

CREATE INDEX IF NOT EXISTS usage_events_recent ON usage_events(user_id, at);

CREATE TABLE IF NOT EXISTS api_usage (
    id BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
    user_id TEXT NOT NULL REFERENCES users(id) ON UPDATE CASCADE ON DELETE CASCADE,
    at TIMESTAMPTZ NOT NULL DEFAULT now(),
    service TEXT NOT NULL,
    call_id TEXT,
    input_tokens BIGINT NOT NULL,
    output_tokens BIGINT NOT NULL
);

CREATE INDEX IF NOT EXISTS api_usage_recent ON api_usage(user_id, at);

-- Every account's call events as they happened, transcripts included; the writer drops old rows.
CREATE TABLE IF NOT EXISTS call_trace (
    id BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
    user_id TEXT NOT NULL REFERENCES users(id) ON UPDATE CASCADE ON DELETE CASCADE,
    at TIMESTAMPTZ NOT NULL,
    call_id TEXT,
    event TEXT NOT NULL,
    fields JSONB NOT NULL
);

CREATE INDEX IF NOT EXISTS call_trace_at ON call_trace(at);

-- A carrier line: its number and inbound SIP credentials. A line exists whether or not anyone uses it.
CREATE TABLE IF NOT EXISTS sip_accounts (
    number TEXT PRIMARY KEY,
    username TEXT NOT NULL,
    password TEXT NOT NULL
);

-- The line every account of a plan shares.
CREATE TABLE IF NOT EXISTS shared_sip_accounts (
    user_type TEXT PRIMARY KEY REFERENCES user_types(name),
    number TEXT NOT NULL UNIQUE REFERENCES sip_accounts(number) ON UPDATE CASCADE
);

-- A Pro account's own line. Closing the account frees the line.
CREATE TABLE IF NOT EXISTS pro_sip_accounts (
    user_id TEXT PRIMARY KEY REFERENCES users(id) ON UPDATE CASCADE ON DELETE CASCADE,
    number TEXT NOT NULL UNIQUE REFERENCES sip_accounts(number) ON UPDATE CASCADE
);

-- The password a Pro line uses for outgoing calls.
CREATE TABLE IF NOT EXISTS sip_outbound_credentials (
    number TEXT PRIMARY KEY REFERENCES sip_accounts(number) ON DELETE CASCADE,
    password TEXT NOT NULL
);

CREATE OR REPLACE VIEW user_sip_accounts AS
SELECT users.id AS user_id, shared.number AS sip_number
FROM users JOIN shared_sip_accounts AS shared ON shared.user_type = users.user_type
UNION ALL
SELECT user_id, number FROM pro_sip_accounts;

-- The portal: signups, codes, sessions and the mail each settled signup sends.
CREATE TABLE IF NOT EXISTS web_registrations (
    id TEXT PRIMARY KEY,
    name TEXT NOT NULL,
    phone TEXT NOT NULL,
    plan TEXT NOT NULL,
    email TEXT,
    status TEXT NOT NULL,
    user_id TEXT REFERENCES users(id),
    browser TEXT NOT NULL,
    created_at BIGINT NOT NULL,
    verified_at BIGINT,
    email_verified_at BIGINT
);

CREATE UNIQUE INDEX IF NOT EXISTS web_verified_phone ON web_registrations(phone) WHERE verified_at IS NOT NULL;

CREATE TABLE IF NOT EXISTS web_pro_prefixes (
    registration TEXT PRIMARY KEY REFERENCES web_registrations(id) ON DELETE CASCADE,
    prefix TEXT NOT NULL
);

CREATE TABLE IF NOT EXISTS web_subscriptions (
    registration TEXT PRIMARY KEY REFERENCES web_registrations(id) ON DELETE CASCADE,
    subscription TEXT NOT NULL UNIQUE,
    setup_order TEXT NOT NULL,
    state TEXT NOT NULL,
    checked BIGINT NOT NULL
);

-- An ending is independent of provisioning. Remember the previous status only when access stops.
CREATE TABLE IF NOT EXISTS web_service_ends (
    registration TEXT PRIMARY KEY REFERENCES web_subscriptions(registration) ON DELETE CASCADE,
    ends_at BIGINT NOT NULL,
    resume_status TEXT
);

CREATE TABLE IF NOT EXISTS web_subscription_mail (
    id TEXT PRIMARY KEY REFERENCES web_service_ends(registration) ON DELETE CASCADE,
    status TEXT NOT NULL
);

CREATE TABLE IF NOT EXISTS web_registration_mail (
    id TEXT PRIMARY KEY REFERENCES web_registrations(id),
    status TEXT NOT NULL
);

CREATE TABLE IF NOT EXISTS web_welcome_mail (
    id TEXT PRIMARY KEY REFERENCES web_registrations(id) ON DELETE CASCADE,
    status TEXT NOT NULL
);

CREATE TABLE IF NOT EXISTS web_codes (
    id TEXT PRIMARY KEY,
    kind TEXT NOT NULL,
    browser TEXT NOT NULL,
    phone TEXT NOT NULL,
    verifier TEXT NOT NULL,
    expires BIGINT NOT NULL,
    attempts BIGINT NOT NULL
);

CREATE TABLE IF NOT EXISTS web_sms_sends (
    id BIGINT GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
    phone TEXT NOT NULL,
    requester TEXT NOT NULL,
    sent_at BIGINT NOT NULL,
    channel TEXT NOT NULL
);

CREATE INDEX IF NOT EXISTS web_sms_time ON web_sms_sends(sent_at);

CREATE TABLE IF NOT EXISTS web_sessions (
    token TEXT PRIMARY KEY,
    phone TEXT NOT NULL,
    issued BIGINT NOT NULL,
    expires BIGINT NOT NULL
);

CREATE TABLE IF NOT EXISTS web_oauth (
    state TEXT PRIMARY KEY,
    session TEXT NOT NULL,
    user_id TEXT NOT NULL REFERENCES users(id) ON DELETE CASCADE,
    service TEXT NOT NULL,
    verifier TEXT NOT NULL,
    expires BIGINT NOT NULL
);

CREATE TABLE IF NOT EXISTS web_email_accounts (
    user_id TEXT PRIMARY KEY REFERENCES users(id) ON UPDATE CASCADE ON DELETE CASCADE,
    prefix TEXT NOT NULL UNIQUE DEFAULT substr(md5(gen_random_uuid()::text), 1, 16),
    email TEXT,
    prefix_chosen BOOLEAN NOT NULL DEFAULT false
);

CREATE TABLE IF NOT EXISTS web_phone_codes (
    user_id TEXT PRIMARY KEY REFERENCES users(id) ON UPDATE CASCADE ON DELETE CASCADE,
    session TEXT NOT NULL,
    phone TEXT,
    verifier TEXT,
    sent_at BIGINT NOT NULL,
    expires BIGINT NOT NULL,
    attempts BIGINT NOT NULL
);

CREATE TABLE IF NOT EXISTS web_email_codes (
    user_id TEXT PRIMARY KEY REFERENCES web_email_accounts(user_id) ON UPDATE CASCADE ON DELETE CASCADE,
    session TEXT NOT NULL,
    email TEXT,
    verifier TEXT,
    sent_at BIGINT NOT NULL,
    expires BIGINT NOT NULL,
    attempts BIGINT NOT NULL
);

CREATE TABLE IF NOT EXISTS web_signup_email_codes (
    registration TEXT PRIMARY KEY REFERENCES web_registrations(id) ON DELETE CASCADE,
    session TEXT NOT NULL,
    email TEXT,
    verifier TEXT,
    sent_at BIGINT NOT NULL,
    expires BIGINT NOT NULL,
    attempts BIGINT NOT NULL
);

CREATE TABLE IF NOT EXISTS web_mail_inbox (
    user_id TEXT NOT NULL REFERENCES users(id) ON UPDATE CASCADE ON DELETE CASCADE,
    message_id TEXT NOT NULL,
    bucket TEXT NOT NULL,
    object_key TEXT NOT NULL,
    arrived TIMESTAMPTZ NOT NULL,
    sender TEXT NOT NULL,
    subject TEXT NOT NULL,
    PRIMARY KEY (user_id, message_id)
);

CREATE INDEX IF NOT EXISTS web_mail_arrived ON web_mail_inbox(arrived);

CREATE TABLE IF NOT EXISTS web_mail_sends (
    user_id TEXT NOT NULL REFERENCES users(id) ON UPDATE CASCADE ON DELETE CASCADE,
    action_id TEXT NOT NULL,
    created TIMESTAMPTZ NOT NULL,
    day DATE NOT NULL,
    PRIMARY KEY (user_id, action_id)
);

-- Installation forwarding aliases are independent of user mailboxes.
CREATE TABLE IF NOT EXISTS mail_forwards (
    bucket TEXT NOT NULL,
    message_id TEXT NOT NULL,
    outcome TEXT NOT NULL CHECK (outcome IN ('pending', 'accepted', 'uncertain')),
    expires TIMESTAMPTZ NOT NULL,
    PRIMARY KEY (bucket, message_id)
);
