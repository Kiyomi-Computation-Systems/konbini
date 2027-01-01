(in-package #:konbini.service.koseki.tests)

;;;; The invariant verifier over the database of a test. The checks are the product's
;;;; (src/invariants.lisp), and so is the operator command (src/audit-command.lisp): this opens a
;;;; path, says when there is nothing to verify, and writes a report for a person.

(define-condition koseki-tables-missing (error)
  ((tables :initarg :tables :reader koseki-tables-missing-tables))
  (:report (lambda (condition stream)
             (format stream "The database has no table ~{~A~^, ~}."
                     (koseki-tables-missing-tables condition))))
  (:documentation "The database is not one of Koseki, or not at its current history."))

(defun check-koseki-tables (connection)
  "Signal KOSEKI-TABLES-MISSING unless the tables that the checks read are there."
  (let* ((present (mapcar #'first (query-rows connection "SELECT name FROM sqlite_schema WHERE type = 'table'")))
         (missing (set-difference '("account_permissions" "accounts" "api_token_permissions"
                                    "api_tokens" "audit_events" "deletion_operations"
                                    "deletion_participants" "idempotency_record_subjects"
                                    "idempotency_records" "password_credentials"
                                    "password_setup_tokens" "sessions" "tombstones"
                                    "verifier_key_generations")
                                  present :test #'string=)))
    (when missing
      (error 'koseki-tables-missing :tables (sort (copy-list missing) #'string<)))))

(defun verify-invariants (path)
  "The findings of *KOSEKI-INVARIANTS* in the database at PATH, which must be at the current
migration history. It reads one snapshot, writes and repairs nothing, and may run beside a
service. A file that is absent or no database is DATABASE-UNAVAILABLE, and a database without
the tables KOSEKI-TABLES-MISSING."
  (with-connection (connection path :verifier)
    (with-read-transaction (connection)
      (check-koseki-tables connection)
      (invariant-findings connection))))

(defun invariant-report! (path stream)
  "The report of INVARIANT-COMMAND and its status, 0 or 1."
  (let* ((findings (verify-invariants path))
         (violations (count :violation findings :key #'finding-severity)))
    (dolist (finding findings)
      (format stream "~(~A~) ~A: ~D~@[ (~{~A~^, ~})~]~%" (finding-severity finding)
              (finding-name finding) (finding-count finding) (finding-subjects finding)))
    (format stream "~D checks, ~D violations, ~D warnings~%" (length *koseki-invariants*)
            violations (- (length findings) violations))
    (if (zerop violations) 0 1)))

(defun invariant-command (path stream)
  "Write the report on the database at PATH to STREAM and return the exit status of the
command: 1 when an invariant is violated, 0 when none is, a warning included, and 2 when the
file or the tables are not there to be verified. The report has counts and subjects, and no
login name or other content."
  (flet ((not-verified (reason)
           (format stream "not verified: ~A~%" reason)
           2))
    (handler-case (invariant-report! path stream)
      (database-unavailable (condition)
        (not-verified (string-downcase (database-unavailable-reason condition))))
      (koseki-tables-missing (condition)
        (not-verified (format nil "no table ~{~A~^, ~}"
                              (koseki-tables-missing-tables condition)))))))
