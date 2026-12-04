PRAGMA foreign_keys = ON;
PRAGMA user_version = 2;

CREATE TABLE user_types (
    name TEXT PRIMARY KEY CHECK (name IN ('Standard', 'Pro'))
) WITHOUT ROWID;

INSERT INTO user_types VALUES ('Standard'), ('Pro');

CREATE TABLE users (
    id TEXT PRIMARY KEY,
    user_type TEXT NOT NULL REFERENCES user_types(name),
    name TEXT NOT NULL,
    phone TEXT NOT NULL UNIQUE,
    pin_hash TEXT NOT NULL,
    memory_updated_at TEXT
) WITHOUT ROWID;

CREATE TABLE user_settings (
    user_id TEXT NOT NULL REFERENCES users(id) ON DELETE CASCADE,
    name TEXT NOT NULL CHECK (name <> 'PHONE_ASSISTANT_PRIVATE_PIN_HASH'),
    value TEXT NOT NULL,
    PRIMARY KEY (user_id, name)
) WITHOUT ROWID;

CREATE TABLE oauth_clients (
    client_id TEXT PRIMARY KEY,
    client_secret TEXT NOT NULL
) WITHOUT ROWID;

CREATE TABLE google_grants (
    user_id TEXT NOT NULL REFERENCES users(id) ON DELETE CASCADE,
    grant_id INTEGER NOT NULL,
    client_id TEXT NOT NULL REFERENCES oauth_clients(client_id),
    refresh_token TEXT NOT NULL,
    PRIMARY KEY (user_id, grant_id),
    UNIQUE (user_id, client_id, refresh_token)
) WITHOUT ROWID;

CREATE TABLE google_grant_scopes (
    user_id TEXT NOT NULL,
    grant_id INTEGER NOT NULL,
    scope TEXT NOT NULL,
    PRIMARY KEY (user_id, grant_id, scope),
    FOREIGN KEY (user_id, grant_id) REFERENCES google_grants(user_id, grant_id) ON DELETE CASCADE
) WITHOUT ROWID;

CREATE TABLE google_connections (
    user_id TEXT NOT NULL,
    service TEXT NOT NULL CHECK (service IN ('gmail', 'calendar', 'contacts')),
    grant_id INTEGER NOT NULL,
    PRIMARY KEY (user_id, service),
    FOREIGN KEY (user_id, grant_id) REFERENCES google_grants(user_id, grant_id) ON DELETE CASCADE
) WITHOUT ROWID;

CREATE TABLE user_memory (
    user_id TEXT NOT NULL REFERENCES users(id) ON DELETE CASCADE,
    key TEXT NOT NULL,
    value TEXT NOT NULL,
    PRIMARY KEY (user_id, key)
) WITHOUT ROWID;

CREATE TABLE delivery_receipts (
    user_id TEXT NOT NULL REFERENCES users(id) ON DELETE CASCADE,
    service TEXT NOT NULL CHECK (service IN ('gmail', 'calendar')),
    request_id TEXT NOT NULL,
    fingerprint TEXT NOT NULL,
    result TEXT NOT NULL,
    created_at TEXT NOT NULL,
    PRIMARY KEY (user_id, service, request_id)
) WITHOUT ROWID;

CREATE TABLE sms_receipts (
    user_id TEXT NOT NULL REFERENCES users(id) ON DELETE CASCADE,
    request_id TEXT NOT NULL,
    fingerprint TEXT NOT NULL,
    status TEXT NOT NULL,
    created_at TEXT NOT NULL,
    kind TEXT NOT NULL,
    fallback INTEGER NOT NULL,
    PRIMARY KEY (user_id, request_id)
) WITHOUT ROWID;

CREATE TABLE event_cursors (
    user_id TEXT NOT NULL REFERENCES users(id) ON DELETE CASCADE,
    file_key TEXT NOT NULL,
    position INTEGER NOT NULL,
    anchor_length INTEGER NOT NULL,
    anchor TEXT NOT NULL,
    PRIMARY KEY (user_id, file_key)
) WITHOUT ROWID;

-- A carrier line: its number and inbound SIP credentials. A line exists whether or not anyone uses it.
CREATE TABLE sip_accounts (
    number TEXT PRIMARY KEY,
    username TEXT NOT NULL,
    password TEXT NOT NULL
) WITHOUT ROWID;

-- The line every account of a plan shares.
CREATE TABLE shared_sip_accounts (
    user_type TEXT PRIMARY KEY REFERENCES user_types(name),
    number TEXT NOT NULL UNIQUE REFERENCES sip_accounts(number) ON UPDATE CASCADE
) WITHOUT ROWID;

-- A Pro account's own line. Closing the account frees the line.
CREATE TABLE pro_sip_accounts (
    user_id TEXT PRIMARY KEY REFERENCES users(id) ON UPDATE CASCADE ON DELETE CASCADE,
    number TEXT NOT NULL UNIQUE REFERENCES sip_accounts(number) ON UPDATE CASCADE
) WITHOUT ROWID;

CREATE VIEW user_sip_accounts AS
SELECT users.id AS user_id, shared.number AS sip_number
FROM users JOIN shared_sip_accounts AS shared ON shared.user_type = users.user_type
UNION ALL
SELECT user_id, number FROM pro_sip_accounts;
