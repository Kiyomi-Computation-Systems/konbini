(in-package #:konbini.service.koseki)

;;;; The migrations (ADR 0005). An applied migration is never edited: a change is a new one.
;;;; Nothing writes the three tables of the first yet: WP22 of the Phase 3 plan does so first.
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
holds no deletion receipt: it coordinates deletion and is no participant (ADR 0002)."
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
          "9d17d1e44146d11e25372640f48f7898325d787a188a3bc19b42e807c3caaac2"))))
