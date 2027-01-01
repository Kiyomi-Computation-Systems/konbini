(in-package #:konbini.service.koseki)

;;;; The end of a deletion (KAC-08, DEL-08, PWD-06, PST-05, SES-09, TOK-09, IDM-02; ADR 0012,
;;;; "Finalization"). Shell.

(defun %remove-records-about! (connection subject)
  "Delete each idempotency record that names the account SUBJECT, whoever its caller is, and the rows that
say so. The stored answer of an account's creation has both its names."
  (dolist (row (query-rows connection
                           "SELECT subject, method, path, operation, idempotency_key FROM idempotency_record_subjects WHERE about_subject = ?"
                           subject))
    (destructuring-bind (caller method path operation key) row
      (konbini.lib.idempotency:delete-record!
       connection
       (konbini.lib.idempotency:make-record-name
        :subject caller :method method :path path :operation operation :key key))))
  (execute! connection "DELETE FROM idempotency_record_subjects WHERE about_subject = ?" subject))

(defun %remove-records-of! (connection subject)
  "Delete each idempotency record whose caller is SUBJECT, whatever its age, and the rows about them."
  (konbini.lib.idempotency:delete-subject-records! connection subject)
  (execute! connection "DELETE FROM idempotency_record_subjects WHERE subject = ?" subject))

(alexandria:define-constant +account-removals+
    '("DELETE FROM api_token_permissions WHERE token IN (SELECT id FROM api_tokens WHERE subject = ?)"
      "DELETE FROM api_tokens WHERE subject = ?"
      "DELETE FROM password_setup_tokens WHERE subject = ?"
      "DELETE FROM sessions WHERE subject = ?"
      "DELETE FROM password_credentials WHERE subject = ?"
      "DELETE FROM account_permissions WHERE subject = ?"
      "DELETE FROM accounts WHERE subject = ?")
  :test #'equal
  :documentation "The statements that remove the account of a subject with what refers to it, in the order
that the foreign keys allow: the grants before their tokens, and the account last. A table of a later
migration that names an account gets its statement here; NO-TABLE-NAMES-A-DELETED-ACCOUNT-BUT-THOSE-THAT-MAY
fails until it has one.")

(defun %holds-lease? (operation token now)
  "True when TOKEN is that of the lease of OPERATION and the lease has not expired at NOW."
  (eq :completed (values (konbini.lib.leases:complete
                          (%deletion-lease operation
                                           (deletion-operation-finalization-failures operation))
                          token now))))

(defun finalize-deletion! (connection policy &key operation build token event-id now)
  "Remove the account of OPERATION, in the caller's write transaction. One of

- :STALE-LEASE: TOKEN is not that of the lease, or the lease has expired. Nothing is written;
- :NOT-PERMITTED: FINALIZATION-PERMITTED? does not hold of the participants read here and BUILD. Nothing
  is written;
- :COMPLETED. The foreign keys are enforced and nothing cascades, so the order is fixed, S the subject:

  1. for each row of idempotency_record_subjects about S, DELETE-RECORD! of the record it names, which may
     be another's, then those rows;
  2. DELETE-SUBJECT-RECORDS! of S, then the rows of idempotency_record_subjects whose caller is S;
  3. api_token_permissions of S's tokens, api_tokens, password_setup_tokens, sessions,
     password_credentials and account_permissions;
  4. accounts: from here on the login name is free;
  5. the tombstone (S, OPERATION, NOW); the operation is completed at NOW, its lease and its reason gone and
     its process recoveries 0; and one event :DELETION-FINALIZED with EVENT-ID: S as subject, OPERATION as
     resource, no actor and no request.

audit_events stays: it holds identifiers only, and its own retention removes it. A later migration that
adds a table which names a subject adds it here: a test reads the schema and fails until it does.

A DATABASE-ERROR passes through with nothing written: the caller charges it. No statement goes to another
service's database."
  (%require-step connection policy token now)
  (%require-unprinted operation '(satisfies uuidv7?))
  (%require-unprinted build '(satisfies %build?))
  ;; here too: APPEND-AUDIT-EVENT! sees them only once everything is removed
  (%require-unprinted event-id '(satisfies uuidv7?))
  (let ((found (find-deletion-operation connection operation)))
    (cond ((not (and found (%holds-lease? found token now))) :stale-lease)
          ((not (finalization-permitted? (deletion-operation-participants found) build))
           :not-permitted)
          (t
           (let ((subject (deletion-operation-subject found)))
             (%remove-records-about! connection subject)
             (%remove-records-of! connection subject)
             (dolist (statement +account-removals+)
               (execute! connection statement subject))
             (execute! connection
                       "INSERT INTO tombstones (subject, operation, deleted_at_ms) VALUES (?, ?, ?)"
                       subject operation now)
             (execute! connection
                       "UPDATE deletion_operations SET state = 'completed', completed_at_ms = ?, reason = NULL, process_recoveries = 0, lease_token = NULL, lease_expires_at_ms = NULL, lease_generation = NULL WHERE id = ?"
                       now operation)
             (append-audit-event! connection :id event-id :kind :deletion-finalized :subject subject
                                             :resource operation :now now)
             :completed)))))
