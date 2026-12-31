(in-package #:konbini.service.koseki)

;;;; The migrations (ADR 0005). An applied migration is never edited: a change is a new one.
;;;; Each CHECK has a name, because SQLite drops a constraint only by name, and a migration
;;;; cannot rebuild ACCOUNTS while other tables refer to it.

(defun koseki-registry ()
  "The migration registry of Koseki, a fresh value on each call.

0001-accounts creates three tables:
- accounts: one row for each account that is active, disabled or deletion-pending. A
  deleted account has none: its tombstone will be a row of a table of its own. LOGIN_NAME
  holds the normalized name, and its uniqueness is the claim on it (ADR 0012). Times are
  Unix milliseconds.
- account_permissions: the permissions an account holds.
- password_credentials: the Argon2id PHC string of an account and the internal version of
  the credential. An account without a password has no row.

0002-idempotency-records is version 1 of the fragment of konbini.lib.idempotency. Koseki
holds no deletion receipt: it coordinates deletion and is no participant (ADR 0002).

0003-audit-events creates audit_events: one row for each event of AUD-01, never changed. SUBJECT
is the account the event is about, RESOURCE the session, token or operation, and ACTOR the
subject of the principal that acted, NULL when no account did. REQUEST_ID is NULL for an event
of no request. No column refers to ACCOUNTS: an event outlives its account. KIND and OUTCOME
are not listed in a CHECK, so that a new kind needs no migration, unless it is about nobody:
AUDIT_EVENTS_ABOUT_SOMETHING asks each event for a subject or a resource and exempts the one kind
verifier_key_changed (the owner, 2026-12-31).

Every list is newest first by its identifier alone, a UUIDv7 (the owner, 2026-12-31), so the
indexes of 0003 and 0004 by subject end in ID. AUDIT_EVENTS_BY_TIME is for the retention purge
(ADR 0014, \"Audit access and retention\").

0004-sessions creates sessions: a row is active while REVOKED_AT_MS is NULL. VERIFIER is what
MAKE-VERIFIER makes and GENERATION the label of its key. No column holds an expiry."
  (make-registry
   "koseki"
   (list (make-migration
          "0001-accounts"
          '("CREATE TABLE accounts (
  subject TEXT NOT NULL PRIMARY KEY,
  login_name TEXT NOT NULL UNIQUE,
  display_name TEXT NOT NULL,
  state TEXT NOT NULL
    CONSTRAINT accounts_state_known CHECK (state IN ('active', 'disabled', 'deletion-pending')),
  revision INTEGER NOT NULL
    CONSTRAINT accounts_revision_positive CHECK (revision >= 1),
  created_at_ms INTEGER NOT NULL,
  updated_at_ms INTEGER NOT NULL
) STRICT"
            "CREATE TABLE account_permissions (
  subject TEXT NOT NULL REFERENCES accounts (subject),
  permission TEXT NOT NULL,
  PRIMARY KEY (subject, permission)
) STRICT"
            "CREATE TABLE password_credentials (
  subject TEXT NOT NULL PRIMARY KEY REFERENCES accounts (subject),
  phc TEXT NOT NULL,
  version INTEGER NOT NULL
    CONSTRAINT password_credentials_version_positive CHECK (version >= 1)
) STRICT")
          "22b932eb20b891e400e5363bb7186ba9c7d48b0c45307cb4be542e7d816976f4")
         (make-migration
          "0002-idempotency-records"
          (migration-fragment-statements (idempotency-fragment) 1)
          "9d17d1e44146d11e25372640f48f7898325d787a188a3bc19b42e807c3caaac2")
         (make-migration
          "0003-audit-events"
          '("CREATE TABLE audit_events (
  id TEXT NOT NULL PRIMARY KEY,
  kind TEXT NOT NULL,
  outcome TEXT NOT NULL,
  subject TEXT,
  resource TEXT,
  actor TEXT,
  request_id TEXT,
  occurred_at_ms INTEGER NOT NULL,
  CONSTRAINT audit_events_about_something CHECK (subject IS NOT NULL OR resource IS NOT NULL OR kind = 'verifier_key_changed')
) STRICT"
            "CREATE INDEX audit_events_by_time ON audit_events (occurred_at_ms, id)"
            "CREATE INDEX audit_events_by_subject ON audit_events (subject, id)")
          "308f962da573835977ff65555afe6c9160cb66a9ae27618e9d16d57076bd0d2d")
         (make-migration
          "0004-sessions"
          '("CREATE TABLE sessions (
  id TEXT NOT NULL PRIMARY KEY,
  subject TEXT NOT NULL REFERENCES accounts (subject),
  verifier BLOB NOT NULL
    CONSTRAINT sessions_verifier_length CHECK (length(verifier) = 32),
  generation TEXT NOT NULL,
  issued_at_ms INTEGER NOT NULL,
  last_used_at_ms INTEGER NOT NULL,
  revoked_at_ms INTEGER
) STRICT"
            "CREATE INDEX sessions_by_subject ON sessions (subject, id)")
          "b77ae5e3a16d5f300aa63c501c80a69ec49985fd125aa67ad64a3af9c8cfd9ef"))))
