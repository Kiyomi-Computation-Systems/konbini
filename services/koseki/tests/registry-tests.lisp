(in-package #:konbini.service.koseki.tests)

;;;; The migrations: what they are, and what the tables of the first refuse.

(define-test an-applied-migration-is-never-edited
  ;; ADR 0005: a correction is a new migration. The digests stand here a second time, so that
  ;; a statement and its digest changed together still fail.
  (is equal "koseki" (registry-service (koseki-registry)))
  (is equal '(("0001-accounts" . "22b932eb20b891e400e5363bb7186ba9c7d48b0c45307cb4be542e7d816976f4")
              ("0002-idempotency-records" . "9d17d1e44146d11e25372640f48f7898325d787a188a3bc19b42e807c3caaac2")
              ("0003-audit-events" . "308f962da573835977ff65555afe6c9160cb66a9ae27618e9d16d57076bd0d2d")
              ("0004-sessions" . "b77ae5e3a16d5f300aa63c501c80a69ec49985fd125aa67ad64a3af9c8cfd9ef")
              ("0005-password-setup-tokens" . "618b47d1e4b74efd79b68bf2187a4e5f06f3d96c8a73c4c14651849042cca8b1")
              ("0006-api-tokens" . "7bfca4198705a6b409c287aac2121b340b981e388cf1daf1276989ed8ac375bb")
              ("0007-idempotency-record-subjects" . "5b4f8255206dddfc7e9450880abd545ed5a8345153d22eb0688aae073a3377e7")
              ("0008-verifier-key-generations" . "df63b3a776486b4eb1ee6ba1549b2f952b7afde2a9e187f5e781db91c7db93ec"))
      (mapcar (lambda (migration) (cons (migration-id migration) (migration-digest migration)))
              (registry-migrations (koseki-registry)))))

(define-test the-registry-holds-every-version-of-the-idempotency-fragment
  (is equal '() (migration-fragment-findings (koseki-registry) (idempotency-fragment))))

(define-test a-second-migrate-changes-nothing
  ;; ADR 0005 AC 1
  (with-path (path)
    (is equal '("0001-accounts" "0002-idempotency-records" "0003-audit-events" "0004-sessions"
                "0005-password-setup-tokens" "0006-api-tokens"
                "0007-idempotency-record-subjects" "0008-verifier-key-generations")
        (migrate! path))
    (flet ((schema ()
             (with-connection (connection path)
               (list (query-rows connection "SELECT name, sql FROM sqlite_schema ORDER BY name")
                     (query-rows connection "SELECT * FROM schema_migrations ORDER BY id")))))
      (let ((before (schema)))
        (is equal '() (migrate! path))
        (is equal before (schema))))))

(defun insert-account! (connection subject login-name
                        &key (display-name "A name") (state "active") (revision 1))
  (execute! connection
            "INSERT INTO accounts (subject, login_name, display_name, state, revision, created_at_ms, updated_at_ms) VALUES (?, ?, ?, ?, ?, 1, 1)"
            subject login-name display-name state revision))

(define-test a-login-name-belongs-to-one-account-until-its-row-goes
  ;; ADR 0012: uniqueness covers active, disabled and deletion-pending accounts
  (with-database (path)
    (with-connection (connection path)
      (dolist (state '("active" "disabled" "deletion-pending"))
        (insert-account! connection "s-1" "hana" :state state)
        (fail (insert-account! connection "s-2" "hana") 'database-constraint-violation)
        (execute! connection "DELETE FROM accounts WHERE subject = ?" "s-1")
        (insert-account! connection "s-2" "hana")
        (execute! connection "DELETE FROM accounts WHERE subject = ?" "s-2")))))

(define-test an-account-has-a-display-name
  (with-database (path)
    (with-connection (connection path)
      (fail (insert-account! connection "s-1" "hana" :display-name nil)
          'database-constraint-violation)
      (is = 0 (query-value connection "SELECT count(*) FROM accounts")))))

(define-test an-account-has-one-row-a-known-state-and-a-revision-from-1
  (with-database (path)
    (with-connection (connection path)
      (insert-account! connection "s-1" "hana")
      (fail (insert-account! connection "s-1" "taro") 'database-constraint-violation)
      (dolist (state '("deleted" "Active" "deletion_pending" ""))
        (fail (insert-account! connection "s-2" "taro" :state state)
            'database-constraint-violation))
      (fail (insert-account! connection "s-2" "taro" :revision 0)
          'database-constraint-violation)
      (is = 1 (query-value connection "SELECT count(*) FROM accounts")))))

(define-test a-later-migration-can-drop-each-check-by-its-name
  ;; SQLite drops a constraint only by name, and a migration cannot rebuild ACCOUNTS while
  ;; other tables refer to it
  (with-database (path)
    (let* ((statements '("ALTER TABLE accounts DROP CONSTRAINT accounts_state_known"
                         "ALTER TABLE accounts DROP CONSTRAINT accounts_revision_positive"
                         "ALTER TABLE password_credentials DROP CONSTRAINT password_credentials_version_positive"
                         "ALTER TABLE audit_events DROP CONSTRAINT audit_events_about_something"
                         "ALTER TABLE sessions DROP CONSTRAINT sessions_verifier_length"
                         "ALTER TABLE password_setup_tokens DROP CONSTRAINT password_setup_tokens_verifier_length"
                         "ALTER TABLE password_setup_tokens DROP CONSTRAINT password_setup_tokens_expiry_after_issue"
                         "ALTER TABLE password_setup_tokens DROP CONSTRAINT password_setup_tokens_one_end"
                         "ALTER TABLE api_tokens DROP CONSTRAINT api_tokens_verifier_length"
                         "ALTER TABLE api_tokens DROP CONSTRAINT api_tokens_expiry_after_issue"
                         "ALTER TABLE verifier_key_generations DROP CONSTRAINT verifier_key_generations_purpose"
                         "ALTER TABLE verifier_key_generations DROP CONSTRAINT verifier_key_generations_generation"
                         "ALTER TABLE verifier_key_generations DROP CONSTRAINT verifier_key_generations_digest"
                         "ALTER TABLE verifier_key_generations DROP CONSTRAINT verifier_key_generations_accepted_at"))
           (later (make-migration "0009-later" statements
                                  (compute-migration-digest "0009-later" statements))))
      (is equal '("0009-later")
          (migrate! path (make-registry "koseki" (append (registry-migrations (koseki-registry))
                                                         (list later)))))
      (with-connection (connection path)
        (insert-account! connection "s-1" "hana" :state "other" :revision 0)
        (is = 1 (query-value connection "SELECT count(*) FROM accounts"))))))

(define-test a-later-migration-can-add-a-column-to-each-strict-table-that-holds-rows
  (with-database (path)
    (with-connection (connection path)
      (insert-account! connection "s-1" "hana")
      (execute! connection "INSERT INTO account_permissions (subject, permission) VALUES ('s-1', 'admin')")
      (execute! connection
                "INSERT INTO idempotency_records (subject, method, path, operation, idempotency_key, request_digest, stored_at_ms, status, headers) VALUES ('s-1', 'POST', '/', 'op', 'key', ?, 1, 200, '')"
                (make-array 32 :element-type '(unsigned-byte 8) :initial-element 7)))
    (let* ((statements '("ALTER TABLE accounts ADD COLUMN note TEXT"
                         "ALTER TABLE idempotency_records ADD COLUMN tries INTEGER NOT NULL DEFAULT 1"))
           (later (make-migration "0009-later" statements
                                  (compute-migration-digest "0009-later" statements))))
      (is equal '("0009-later")
          (migrate! path (make-registry "koseki" (append (registry-migrations (koseki-registry))
                                                         (list later)))))
      (with-connection (connection path)
        (is equal '(("s-1" "hana" nil))
            (query-rows connection "SELECT subject, login_name, note FROM accounts"))
        (is equal '(("key" 1))
            (query-rows connection "SELECT idempotency_key, tries FROM idempotency_records"))))))

(define-test a-permission-and-a-password-belong-to-an-account-once
  (with-database (path)
    (with-connection (connection path)
      (flet ((permit! (subject)
               (execute! connection
                         "INSERT INTO account_permissions (subject, permission) VALUES (?, 'admin')"
                         subject))
             (enroll! (subject &optional (version 1))
               (execute! connection
                         "INSERT INTO password_credentials (subject, phc, version) VALUES (?, 'phc', ?)"
                         subject version)))
        (fail (permit! "s-1") 'database-constraint-violation)
        (fail (enroll! "s-1") 'database-constraint-violation)
        (insert-account! connection "s-1" "hana")
        (fail (enroll! "s-1" 0) 'database-constraint-violation)
        (permit! "s-1")
        (enroll! "s-1")
        (fail (permit! "s-1") 'database-constraint-violation)
        (fail (enroll! "s-1" 2) 'database-constraint-violation)
        ;; an account's row does not go while either is left
        (fail (execute! connection "DELETE FROM accounts") 'database-constraint-violation)))))

(define-test an-audit-event-is-about-something-and-outlives-its-account
  (with-database (path)
    (with-connection (connection path)
      (flet ((append! (id subject resource &optional (kind "a_kind"))
               (execute! connection
                         "INSERT INTO audit_events (id, kind, outcome, subject, resource, occurred_at_ms) VALUES (?, ?, 'succeeded', ?, ?, 1)"
                         id kind subject resource)))
        ;; no account of either subject exists
        (append! "e-1" "s-1" nil)
        (append! "e-2" nil "r-1")
        (fail (append! "e-3" nil nil) 'database-constraint-violation)
        ;; the one kind that may be about nobody (the owner, 2026-12-31), and only as it is written
        (append! "e-4" nil nil "verifier_key_changed")
        (dolist (kind '("Verifier_key_changed" "verifier_key_changed " "session_issued"))
          (fail (append! "e-5" nil nil kind) 'database-constraint-violation))
        (fail (append! "e-1" "s-1" nil) 'database-constraint-violation)
        (is = 3 (query-value connection "SELECT count(*) FROM audit_events"))))))

(define-test a-session-belongs-to-an-account-and-has-a-verifier-of-32-octets
  (with-database (path)
    (with-connection (connection path)
      (flet ((store! (id length)
               (execute! connection
                         "INSERT INTO sessions (id, subject, verifier, generation, issued_at_ms, last_used_at_ms) VALUES (?, 's-1', ?, 's2', 2, 1)"
                         id (make-array length :element-type '(unsigned-byte 8)
                                               :initial-element 7))))
        (fail (store! "x-1" 32) 'database-constraint-violation)
        (insert-account! connection "s-1" "hana")
        (fail (store! "x-1" 31) 'database-constraint-violation)
        ;; a clock set back is no violation: last used before issued
        (store! "x-1" 32)
        (fail (store! "x-1" 32) 'database-constraint-violation)
        ;; no deletion of an account takes its sessions along
        (fail (execute! connection "DELETE FROM accounts") 'database-constraint-violation)))))

;;; The migrations of WP28 to WP30

(defun registry-schema (path table)
  "The columns of TABLE in the database at PATH, (NAME TYPE NOT-NULL PRIMARY-KEY-PLACE), and the
names and columns of the indexes that a statement made. The library refuses a pragma, so the
question goes through the binding."
  (sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :inexact)
    (sqlite:with-open-database (database path)
      (list (sqlite:execute-to-list
             database
             "SELECT name, type, \"notnull\", pk FROM pragma_table_info(?) ORDER BY cid" table)
            (sqlite:execute-to-list
             database
             "SELECT l.name, group_concat(i.name, ' ') FROM pragma_index_list(?) AS l, pragma_index_info(l.name) AS i WHERE l.origin = 'c' GROUP BY l.name ORDER BY l.name"
             table)))))

(defun registry-octets (length)
  (make-array length :element-type '(unsigned-byte 8) :initial-element 7))

(defun registry-refused! (connection statement &rest parameters)
  "STATEMENT is refused by a constraint."
  (fail (apply #'execute! connection statement parameters) 'database-constraint-violation
      "~A ~S" statement parameters))

(define-test the-tables-of-the-tokens-are-as-planned
  (with-database (path)
    (is equal '((("id" "TEXT" 1 1) ("subject" "TEXT" 1 0) ("verifier" "BLOB" 1 0)
                 ("generation" "TEXT" 1 0) ("issued_at_ms" "INTEGER" 1 0)
                 ("expires_at_ms" "INTEGER" 1 0) ("consumed_at_ms" "INTEGER" 0 0)
                 ("revoked_at_ms" "INTEGER" 0 0))
                (("password_setup_tokens_by_subject" "subject id")
                 ("password_setup_tokens_one_active" "subject")))
        (registry-schema path "password_setup_tokens"))
    (is equal '((("id" "TEXT" 1 1) ("subject" "TEXT" 1 0) ("label" "TEXT" 0 0)
                 ("verifier" "BLOB" 1 0) ("generation" "TEXT" 1 0)
                 ("issued_at_ms" "INTEGER" 1 0) ("last_used_at_ms" "INTEGER" 0 0)
                 ("expires_at_ms" "INTEGER" 0 0) ("revoked_at_ms" "INTEGER" 0 0))
                (("api_tokens_by_subject" "subject id")))
        (registry-schema path "api_tokens"))
    (is equal '((("token" "TEXT" 1 1) ("permission" "TEXT" 1 2)) ())
        (registry-schema path "api_token_permissions"))
    (is equal '((("about_subject" "TEXT" 1 0) ("subject" "TEXT" 1 1) ("method" "TEXT" 1 2)
                 ("path" "TEXT" 1 3) ("operation" "TEXT" 1 4) ("idempotency_key" "TEXT" 1 5)
                 ("stored_at_ms" "INTEGER" 1 0))
                (("idempotency_record_subjects_by_about" "about_subject")
                 ("idempotency_record_subjects_by_stored_at" "stored_at_ms")))
        (registry-schema path "idempotency_record_subjects"))))

(define-test a-setup-token-expires-after-its-issue-and-ends-once
  ;; PST-01, PST-02, PST-04. WATCHED: each CHECK taken out in turn
  (with-database (path)
    (with-connection (connection path)
      (flet ((refused! (&rest parameters)
               (apply #'registry-refused! connection
                      "INSERT INTO password_setup_tokens (id, subject, verifier, generation, issued_at_ms, expires_at_ms, consumed_at_ms, revoked_at_ms) VALUES (?, 's-1', ?, ?, ?, ?, ?, ?)"
                      parameters))
             (store! (&rest parameters)
               (apply #'execute! connection
                      "INSERT INTO password_setup_tokens (id, subject, verifier, generation, issued_at_ms, expires_at_ms, consumed_at_ms, revoked_at_ms) VALUES (?, 's-1', ?, ?, ?, ?, ?, ?)"
                      parameters)))
        (refused! "x-1" (registry-octets 32) "t1" 5 6 nil nil)
        (insert-account! connection "s-1" "hana")
        (refused! "x-1" (registry-octets 31) "t1" 5 6 nil nil)
        (refused! "x-1" (registry-octets 32) nil 5 6 nil nil)
        (refused! "x-1" (registry-octets 32) "t1" 5 5 nil nil)
        ;; every setup token has an expiry
        (refused! "x-1" (registry-octets 32) "t1" 5 nil nil nil)
        (refused! "x-1" (registry-octets 32) "t1" 5 6 5 5)
        (refused! nil (registry-octets 32) "t1" 5 6 nil nil)
        (store! "x-1" (registry-octets 32) "t1" 5 6 nil nil)
        (store! "x-2" (registry-octets 32) "t1" 5 6 5 nil)
        (store! "x-3" (registry-octets 32) "t1" 5 6 nil 5)
        (refused! "x-1" (registry-octets 32) "t1" 5 6 nil nil)
        (registry-refused! connection "UPDATE password_setup_tokens SET revoked_at_ms = 5 WHERE id = 'x-2'")
        (registry-refused! connection "DELETE FROM accounts")
        (is = 3 (query-value connection "SELECT count(*) FROM password_setup_tokens"))))))

(define-test an-api-token-may-have-no-label-and-no-expiry-and-a-permission-once
  ;; TOK-01; the owner's answer 3A on labels. WATCHED: each CHECK taken out in turn; a UNIQUE index
  ;; on (subject, label)
  (with-database (path)
    (with-connection (connection path)
      (let ((statement "INSERT INTO api_tokens (id, subject, label, verifier, generation, issued_at_ms, expires_at_ms) VALUES (?, 's-1', ?, ?, 't1', 5, ?)"))
        (flet ((refused! (&rest parameters)
                 (apply #'registry-refused! connection statement parameters))
               (store! (&rest parameters) (apply #'execute! connection statement parameters)))
          (refused! "x-1" nil (registry-octets 32) nil)
          (insert-account! connection "s-1" "hana")
          (refused! "x-1" nil (registry-octets 33) nil)
          (refused! "x-1" nil (registry-octets 32) 5)
          (refused! nil nil (registry-octets 32) nil)
          (store! "x-1" nil (registry-octets 32) nil)
          (store! "x-2" nil (registry-octets 32) 6)
          (store! "x-3" "laptop" (registry-octets 32) nil)
          (store! "x-4" "laptop" (registry-octets 32) nil)
          (refused! "x-1" nil (registry-octets 32) nil)))
      (let ((statement "INSERT INTO api_token_permissions (token, permission) VALUES (?, ?)"))
        (registry-refused! connection statement "x-9" "admin")
        (registry-refused! connection statement "x-1" nil)
        (execute! connection statement "x-1" "admin")
        (registry-refused! connection statement "x-1" "admin")
        (registry-refused! connection "DELETE FROM api_tokens WHERE id = 'x-1'"))
      (registry-refused! connection "DELETE FROM accounts")
      (is = 4 (query-value connection "SELECT count(*) FROM api_tokens")))))

(define-test a-record-is-about-an-account-that-is-there-and-has-one-row
  ;; Decision 26. WATCHED: the foreign key left out; the key without one of its five parts
  (with-database (path)
    (with-connection (connection path)
      (let ((statement "INSERT INTO idempotency_record_subjects (about_subject, subject, method, path, operation, idempotency_key, stored_at_ms) VALUES (?, ?, ?, ?, ?, ?, 1)"))
        (registry-refused! connection statement "s-1" "s-2" "POST" "/a" "op" "k")
        (insert-account! connection "s-1" "hana")
        (insert-account! connection "s-3" "ren")
        ;; the caller is no key: a record outlives its caller until the library removes it
        (execute! connection statement "s-1" "s-2" "POST" "/a" "op" "k")
        (registry-refused! connection statement "s-3" "s-2" "POST" "/a" "op" "k")
        (mapc (lambda (name) (apply #'execute! connection statement "s-1" name))
              '(("s-9" "POST" "/a" "op" "k") ("s-2" "PUT" "/a" "op" "k")
                ("s-2" "POST" "/b" "op" "k")
                ("s-2" "POST" "/a" "op2" "k") ("s-2" "POST" "/a" "op" "k2")))
        (registry-refused! connection statement "s-1" nil "POST" "/a" "op" "k")
        (registry-refused! connection "DELETE FROM accounts WHERE subject = 's-1'")
        (is = 6 (query-value connection "SELECT count(*) FROM idempotency_record_subjects"))))))

;;; The migration of WP31

(define-test a-generation-has-a-purpose-a-label-a-digest-and-a-time-and-one-row
  ;; KEY-01 to KEY-04; decision 21; ADR 0004 on the label; the owner's answer 8A on the digest
  (with-database (path)
    (is equal '((("purpose" "TEXT" 1 1) ("generation" "TEXT" 1 2) ("digest" "BLOB" 1 0)
                 ("accepted_at_ms" "INTEGER" 1 0))
                ())
        (registry-schema path "verifier_key_generations"))
    (with-connection (connection path)
      (let ((statement "INSERT INTO verifier_key_generations (purpose, generation, digest, accepted_at_ms) VALUES (?, ?, ?, ?)")
            (digest (registry-octets 32)))
        (flet ((refused! (&rest parameters)
                 (apply #'registry-refused! connection statement parameters))
               (store! (&rest parameters) (apply #'execute! connection statement parameters)))
          (refused! "setup-token" "t1" digest 0)
          (refused! nil "t1" digest 0)
          (refused! "session" "" digest 0)
          (refused! "session" (make-string 33 :initial-element #\a) digest 0)
          (refused! "session" nil digest 0)
          (refused! "session" "s1" (registry-octets 31) 0)
          (refused! "session" "s1" nil 0)
          (refused! "session" "s1" digest -1)
          (refused! "session" "s1" digest nil)
          (store! "session" "s1" digest 0)
          (refused! "session" "s1" digest 1)
          ;; the two purposes may share a label (MAKE-VERIFIER-KEYS)
          (store! "token" "s1" digest 0)
          (store! "session" (make-string 32 :initial-element #\a) digest 0))
        (is = 3 (query-value connection "SELECT count(*) FROM verifier_key_generations"))))))
