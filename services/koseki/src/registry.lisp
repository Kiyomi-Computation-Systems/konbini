(in-package #:konbini.service.koseki)

;;;; The migrations (ADR 0005). An applied migration is never edited: a change is a new one.
;;;; Each CHECK has a name, because SQLite drops a constraint only by name, and a migration
;;;; cannot rebuild ACCOUNTS while other tables refer to it.

(defun koseki-registry ()
  "The migration registry of Koseki, a fresh value on each call.

0001-accounts creates three tables:
- accounts: one row for each account that is active, disabled or deletion-pending. A
  deleted account has none: its tombstone is a row of a table of its own (0010). LOGIN_NAME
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
MAKE-VERIFIER makes and GENERATION the label of its key. No column holds an expiry.

0005-password-setup-tokens creates password_setup_tokens (ADR 0014, \"Password setup tokens\";
PST-01 to PST-05). VERIFIER and GENERATION are as a session's, of the token key. EXPIRES_AT_MS is
stored, unlike a session's: a changed setting does not move the end of a token that somebody was
handed. A row is active while CONSUMED_AT_MS and REVOKED_AT_MS are both NULL, and never has both;
each is a time and not a mark, since the retention floor counts from it. An account has one active
row at most, an expired one included (PASSWORD_SETUP_TOKENS_ONE_ACTIVE): the issue revokes first.

0006-api-tokens creates two tables (ADR 0014, \"API token lifetime and limits\"; TOK-01 to TOK-10):
- api_tokens: LABEL is NULL for a token without one, and two tokens may have the same (the owner's
  answer 3A). LAST_USED_AT_MS is NULL for a token that was never used, EXPIRES_AT_MS for one that
  does not expire, and its CHECK then holds, as SQLite takes a CHECK that is NULL. REVOKED_AT_MS is
  NULL while nobody has revoked it.
- api_token_permissions: the fixed grant, which no change of the account's own permissions touches.

0007-idempotency-record-subjects creates the table of the same name (decision 26 of the Phase 3
plan; the owner's answer 21): one row for each keyed record that names an account other than its
caller's, in its stored response or in its path, which today are the creation of an account and the
issue of a setup token (there the account may be the caller's own). ABOUT_SUBJECT is that account.
The primary key is the five parts of the record's name, which DELETE-RECORD! takes, and SUBJECT is
the caller, as in the library's table. No key refers to that table: its rows are the library's own
to replace and to remove. STORED_AT_MS is the record's, so that the two are removed at one age.
The finalization of a deletion removes the rows about its account before the account (WP36): the
foreign key refuses the other order.

0008-verifier-key-generations creates the table of the same name: one row for each generation of a
verifier key that the last start accepted, so four at most (KEY-01 to KEY-04).
- PURPOSE: the session key or the token key (the state model, \"Verifier-key acceptance machine\"). A
  setup token uses the token key.
- GENERATION: the label, which is not a secret; 1 to 32 characters (ADR 0004; decision 21 of the
  Phase 3 plan, \"the accepted key generations are stored\").
- DIGEST: GENERATION-DIGEST of the key under that label, which tells that a key was replaced under
  its old name and nothing of the key (the owner's answer 8A, \"one stored one-way digest per
  label\").
- ACCEPTED_AT_MS: when a start stored the row (decision 21). An operator reads it; no code does.

0009-deletion-operations creates two tables (ADR 0012, \"Admission\", \"Participants\" and \"Leases,
retries, and blocking\"; ADR 0014, \"Deletion operations\"; the state model, DEL-01 to DEL-10). They are
Koseki's own: konbini.lib.leases decides about a lease and has no table, and konbini.lib.deletion's
receipts are a participant's, which Koseki is not.
- deletion_operations: one row for each deletion, for ever.
  - ID: a UUIDv7, so that a list by it is newest first (the owner's answer 1A). DEL-01; in KAC-12 it is
    that of the receipt.
  - SUBJECT: the account's (DEL-01, \"with subject ID\"). UNIQUE in every state, a completed one too: \"a
    subject can have only one deletion operation\" (ADR 0014, \"Repeated deletion\"), so there is never a
    second one in progress. NO foreign key to ACCOUNTS: the row outlives the account, which the
    finalization deletes.
  - REQUESTED_BY: the trigger, a closed list (ADR 0014, GET /deletion-operations/{operation_id}; the
    owner's answer 6A). TRIGGER is a word of SQL.
  - STATE: the machine's five, a closed list (the state model, \"Deletion transition inventory\"; 6A).
  - ATTEMPTS: DEL-02, \"increment the total attempt count once\"; information only. A leased row has one at
    least.
  - FINALIZATION_FAILURES: ADR 0012, the operation's own finalization failure count.
  - PROCESS_RECOVERIES: ADR 0007 and ADR 0012; \"stored on the deletion operation\" (the state model).
  - NEXT_DUE_MS: the next-eligible time of DEL-01, DEL-04, DEL-06, DEL-07 and DEL-09. A row has one exactly
    while it waits to be claimed.
  - REASON: ADR 0012, \"with a safe reason\"; DEL-04 the same for a retry. A short word and never an error
    text (6A). No CHECK lists the words, so that a new one needs no migration.
  - LEASE_TOKEN, LEASE_EXPIRES_AT_MS, LEASE_GENERATION: DEL-02. All three exactly while it is leased.
  - CREATED_AT_MS and COMPLETED_AT_MS: DEL-01, \"safe timestamps\"; DEL-08 and KAC-12, \"the same completion
    time\". A row has the second exactly when it is completed.
  The two partial indexes hold open work alone, for the worker's look each second; completed rows stay
  for ever. DELETION_OPERATIONS_BY_STATE is for ?state= of the administration.
- deletion_participants: one row for each participant of the operation's snapshot.
  - PARTICIPANT: the build's identifier of it (ADR 0012, \"Participants\").
  - STATUS: a closed list (ADR 0014, \"per-participant status\"; 6A).
  - FAILURES: DEL-04, \"that participant's failure count\".
  - SETTLED_AT_MS: DEL-03, \"safe completion metadata\", and DEL-05, \"with a safe time\". A row has one
    exactly when it is not unacknowledged.
No CHECK compares two times: a clock can be set back.

0010-tombstones creates the table of the same name. ADR 0012, \"Finalization\": \"leaves a minimal
non-authenticating tombstone containing the subject ID, deletion operation ID, completion time, and
permitted audit linkage\". It has the first three and nothing more: no name, no permission, no hash, no
trigger. The linkage is SUBJECT itself, by which AUDIT_EVENTS are found. SUBJECT is the primary key, so a
subject is never used again, and has no foreign key, since its account is gone. OPERATION names a row that
is there, which is what makes the identifier of KAC-10 readable, and one operation has one tombstone.
A row is never changed or removed: a restored participant is held against it."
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
          "b77ae5e3a16d5f300aa63c501c80a69ec49985fd125aa67ad64a3af9c8cfd9ef")
         (make-migration
          "0005-password-setup-tokens"
          '("CREATE TABLE password_setup_tokens (
  id TEXT NOT NULL PRIMARY KEY,
  subject TEXT NOT NULL REFERENCES accounts (subject),
  verifier BLOB NOT NULL
    CONSTRAINT password_setup_tokens_verifier_length CHECK (length(verifier) = 32),
  generation TEXT NOT NULL,
  issued_at_ms INTEGER NOT NULL,
  expires_at_ms INTEGER NOT NULL,
  consumed_at_ms INTEGER,
  revoked_at_ms INTEGER,
  CONSTRAINT password_setup_tokens_expiry_after_issue CHECK (expires_at_ms > issued_at_ms),
  CONSTRAINT password_setup_tokens_one_end CHECK (consumed_at_ms IS NULL OR revoked_at_ms IS NULL)
) STRICT"
            "CREATE INDEX password_setup_tokens_by_subject ON password_setup_tokens (subject, id)"
            "CREATE UNIQUE INDEX password_setup_tokens_one_active ON password_setup_tokens (subject) WHERE consumed_at_ms IS NULL AND revoked_at_ms IS NULL")
          "618b47d1e4b74efd79b68bf2187a4e5f06f3d96c8a73c4c14651849042cca8b1")
         (make-migration
          "0006-api-tokens"
          '("CREATE TABLE api_tokens (
  id TEXT NOT NULL PRIMARY KEY,
  subject TEXT NOT NULL REFERENCES accounts (subject),
  label TEXT,
  verifier BLOB NOT NULL
    CONSTRAINT api_tokens_verifier_length CHECK (length(verifier) = 32),
  generation TEXT NOT NULL,
  issued_at_ms INTEGER NOT NULL,
  last_used_at_ms INTEGER,
  expires_at_ms INTEGER,
  revoked_at_ms INTEGER,
  CONSTRAINT api_tokens_expiry_after_issue CHECK (expires_at_ms > issued_at_ms)
) STRICT"
            "CREATE INDEX api_tokens_by_subject ON api_tokens (subject, id)"
            "CREATE TABLE api_token_permissions (
  token TEXT NOT NULL REFERENCES api_tokens (id),
  permission TEXT NOT NULL,
  PRIMARY KEY (token, permission)
) STRICT")
          "7bfca4198705a6b409c287aac2121b340b981e388cf1daf1276989ed8ac375bb")
         (make-migration
          "0007-idempotency-record-subjects"
          '("CREATE TABLE idempotency_record_subjects (
  about_subject TEXT NOT NULL REFERENCES accounts (subject),
  subject TEXT NOT NULL,
  method TEXT NOT NULL,
  path TEXT NOT NULL,
  operation TEXT NOT NULL,
  idempotency_key TEXT NOT NULL,
  stored_at_ms INTEGER NOT NULL,
  PRIMARY KEY (subject, method, path, operation, idempotency_key)
) STRICT"
            "CREATE INDEX idempotency_record_subjects_by_about ON idempotency_record_subjects (about_subject)"
            "CREATE INDEX idempotency_record_subjects_by_stored_at ON idempotency_record_subjects (stored_at_ms)")
          "5b4f8255206dddfc7e9450880abd545ed5a8345153d22eb0688aae073a3377e7")
         (make-migration
          "0008-verifier-key-generations"
          '("CREATE TABLE verifier_key_generations (
  purpose TEXT NOT NULL
    CONSTRAINT verifier_key_generations_purpose CHECK (purpose IN ('session', 'token')),
  generation TEXT NOT NULL
    CONSTRAINT verifier_key_generations_generation CHECK (length(generation) BETWEEN 1 AND 32),
  digest BLOB NOT NULL
    CONSTRAINT verifier_key_generations_digest CHECK (length(digest) = 32),
  accepted_at_ms INTEGER NOT NULL
    CONSTRAINT verifier_key_generations_accepted_at CHECK (accepted_at_ms >= 0),
  PRIMARY KEY (purpose, generation)
) STRICT")
          "df63b3a776486b4eb1ee6ba1549b2f952b7afde2a9e187f5e781db91c7db93ec")
         (make-migration
          "0009-deletion-operations"
          '("CREATE TABLE deletion_operations (
  id TEXT NOT NULL PRIMARY KEY,
  subject TEXT NOT NULL
    CONSTRAINT deletion_operations_one_per_subject UNIQUE,
  requested_by TEXT NOT NULL
    CONSTRAINT deletion_operations_requested_by_known CHECK (requested_by IN ('administrator', 'owner', 'reconciliation')),
  state TEXT NOT NULL
    CONSTRAINT deletion_operations_state_known CHECK (state IN ('pending', 'leased', 'retry', 'blocked', 'completed')),
  attempts INTEGER NOT NULL
    CONSTRAINT deletion_operations_attempts_counted CHECK (attempts >= 0),
  finalization_failures INTEGER NOT NULL
    CONSTRAINT deletion_operations_finalization_failures_counted CHECK (finalization_failures >= 0),
  process_recoveries INTEGER NOT NULL
    CONSTRAINT deletion_operations_process_recoveries_counted CHECK (process_recoveries >= 0),
  next_due_ms INTEGER,
  reason TEXT,
  lease_token TEXT,
  lease_expires_at_ms INTEGER,
  lease_generation TEXT,
  created_at_ms INTEGER NOT NULL,
  completed_at_ms INTEGER,
  CONSTRAINT deletion_operations_waits_until CHECK ((state IN ('pending', 'retry')) = (next_due_ms IS NOT NULL)),
  CONSTRAINT deletion_operations_leased_by_token CHECK ((state = 'leased') = (lease_token IS NOT NULL)),
  CONSTRAINT deletion_operations_lease_whole CHECK ((lease_token IS NULL) = (lease_expires_at_ms IS NULL) AND (lease_token IS NULL) = (lease_generation IS NULL)),
  CONSTRAINT deletion_operations_leased_was_attempted CHECK (state <> 'leased' OR attempts >= 1),
  CONSTRAINT deletion_operations_blocked_for_a_reason CHECK (state <> 'blocked' OR reason IS NOT NULL),
  CONSTRAINT deletion_operations_reason_of_a_failure CHECK (reason IS NULL OR state IN ('retry', 'blocked')),
  CONSTRAINT deletion_operations_completed_at CHECK ((state = 'completed') = (completed_at_ms IS NOT NULL))
) STRICT"
            "CREATE INDEX deletion_operations_by_state ON deletion_operations (state, id)"
            "CREATE INDEX deletion_operations_due ON deletion_operations (next_due_ms, id) WHERE next_due_ms IS NOT NULL"
            "CREATE INDEX deletion_operations_expiring ON deletion_operations (lease_expires_at_ms) WHERE lease_expires_at_ms IS NOT NULL"
            "CREATE TABLE deletion_participants (
  operation TEXT NOT NULL REFERENCES deletion_operations (id),
  participant TEXT NOT NULL,
  status TEXT NOT NULL
    CONSTRAINT deletion_participants_status_known CHECK (status IN ('unacknowledged', 'acknowledged', 'not_in_build')),
  failures INTEGER NOT NULL
    CONSTRAINT deletion_participants_failures_counted CHECK (failures >= 0),
  settled_at_ms INTEGER,
  PRIMARY KEY (operation, participant),
  CONSTRAINT deletion_participants_settled_at CHECK ((status = 'unacknowledged') = (settled_at_ms IS NULL))
) STRICT")
          "6eb19854f37bb6446c32a10622c336015ce797cac9ab97439b4c8375df0e4796")
         (make-migration
          "0010-tombstones"
          '("CREATE TABLE tombstones (
  subject TEXT NOT NULL PRIMARY KEY,
  operation TEXT NOT NULL
    CONSTRAINT tombstones_one_per_operation UNIQUE
    REFERENCES deletion_operations (id),
  deleted_at_ms INTEGER NOT NULL
) STRICT")
          "ba97eae13a1f196832db46e005b4c59c0da3a905e8526e36961ba55b28456f8d"))))
