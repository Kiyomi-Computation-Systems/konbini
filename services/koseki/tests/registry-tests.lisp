(in-package #:konbini.service.koseki.tests)

;;;; The migrations: what they are, and what the tables of the first refuse.

(define-test an-applied-migration-is-never-edited
  ;; ADR 0005: a correction is a new migration. The digests stand here a second time, so that
  ;; a statement and its digest changed together still fail.
  (is equal "koseki" (registry-service (koseki-registry)))
  (is equal '(("0001-accounts" . "22b932eb20b891e400e5363bb7186ba9c7d48b0c45307cb4be542e7d816976f4")
              ("0002-idempotency-records" . "9d17d1e44146d11e25372640f48f7898325d787a188a3bc19b42e807c3caaac2"))
      (mapcar (lambda (migration) (cons (migration-id migration) (migration-digest migration)))
              (registry-migrations (koseki-registry)))))

(define-test the-registry-holds-every-version-of-the-idempotency-fragment
  (is equal '() (migration-fragment-findings (koseki-registry) (idempotency-fragment))))

(define-test a-second-migrate-changes-nothing
  ;; ADR 0005 AC 1
  (with-path (path)
    (is equal '("0001-accounts" "0002-idempotency-records") (migrate! path))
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
                         "ALTER TABLE password_credentials DROP CONSTRAINT password_credentials_version_positive"))
           (later (make-migration "0003-later" statements
                                  (compute-migration-digest "0003-later" statements))))
      (is equal '("0003-later")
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
           (later (make-migration "0003-later" statements
                                  (compute-migration-digest "0003-later" statements))))
      (is equal '("0003-later")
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
