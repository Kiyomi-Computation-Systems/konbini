(in-package #:konbini.service.koseki.tests)

;;;; The read-only invariant verifier (the verification plan, "Read-only durable invariant
;;;; verifier"). It holds a Koseki database to what must be true of the rows at rest, whatever
;;;; wrote them, and asks nothing of the schema's own constraints.

(defstruct (invariant (:constructor make-invariant
                          (name query &optional (severity :violation) judge))
                      (:copier nil))
  "One check. QUERY is one SELECT whose first column is the subject or NULL. Without JUDGE it
has a row for each violation. With JUDGE, a function of a row, it is ordered by subject and
the violations are the rows of which JUDGE is true. SEVERITY is :VIOLATION or :WARNING."
  (name "" :read-only t :type string)
  (query "" :read-only t :type string)
  (severity :violation :read-only t :type (member :violation :warning))
  (judge nil :read-only t :type (or null function)))

(defun unacceptable-password-row? (row)
  "True for a row (SUBJECT PHC) whose PHC is not a hash of an accepted profile. PHC-STANDING
takes a string only."
  (destructuring-bind (subject phc) row
    (declare (ignore subject))
    (not (and (stringp phc) (member (phc-standing phc) '(:current :obsolete))))))

(defparameter *koseki-invariants*
  (list
   ;; the plan: "the login-name claim is unique among accounts that hold one"
   (make-invariant "login-name-unique"
                   "SELECT subject FROM accounts WHERE login_name IN (SELECT login_name FROM accounts GROUP BY login_name HAVING count(*) > 1)")
   ;; the state model, "Machine overview": the subject is the account's identity
   (make-invariant "one-account-per-subject"
                   "SELECT subject FROM accounts WHERE subject IN (SELECT subject FROM accounts GROUP BY subject HAVING count(*) > 1)")
   (make-invariant "account-has-subject" "SELECT subject FROM accounts WHERE subject IS NULL")
   ;; the plan: only a deleted account holds no login claim, and it has no row here
   (make-invariant "account-has-login-name"
                   "SELECT subject FROM accounts WHERE login_name IS NULL")
   ;; "Machine overview" again; a deleted account has no row here (the Phase 3 plan, decision 21)
   (make-invariant "account-state-known"
                   "SELECT subject FROM accounts WHERE state IS NULL OR state NOT IN ('active', 'disabled', 'deletion-pending')")
   ;; KAC-01 "at revision 1", KAC-03 "advance revision once"
   (make-invariant "account-revision-positive"
                   "SELECT subject FROM accounts WHERE typeof(revision) <> 'integer' OR revision < 1")
   ;; ADR 0014: "every account has a display name; it is never null"
   (make-invariant "account-has-display-name"
                   "SELECT subject FROM accounts WHERE display_name IS NULL")
   ;; the plan: "a deleted account is a tombstone only: no login claim, profile, permission,
   ;; password, ... or idempotency record remains"
   (make-invariant "permission-has-account"
                   "SELECT subject FROM account_permissions AS held WHERE NOT EXISTS (SELECT 1 FROM accounts WHERE accounts.subject = held.subject)")
   (make-invariant "password-has-account"
                   "SELECT subject FROM password_credentials AS held WHERE NOT EXISTS (SELECT 1 FROM accounts WHERE accounts.subject = held.subject)")
   (make-invariant "idempotency-record-has-account"
                   "SELECT subject FROM idempotency_records AS held WHERE NOT EXISTS (SELECT 1 FROM accounts WHERE accounts.subject = held.subject)")
   ;; the state model, "Machine overview": the password's identity is the subject
   (make-invariant "one-password-per-account"
                   "SELECT subject FROM password_credentials WHERE subject IN (SELECT subject FROM password_credentials GROUP BY subject HAVING count(*) > 1)")
   ;; PWD-01: "advance credential version"
   (make-invariant "password-version-positive"
                   "SELECT subject FROM password_credentials WHERE typeof(version) <> 'integer' OR version < 1")
   ;; ADR 0004: a password is stored as an Argon2id PHC string, of an accepted profile
   (make-invariant "password-phc-acceptable"
                   "SELECT subject, phc FROM password_credentials ORDER BY subject"
                   :violation #'unacceptable-password-row?)
   ;; a condition the plan reports and does not fail: accounts, and no active administrator
   ;; with a password. "At least one account" will count the tombstones too (WP36)
   (make-invariant "no-active-admin"
                   "SELECT NULL AS subject WHERE EXISTS (SELECT 1 FROM accounts) AND NOT EXISTS (SELECT 1 FROM accounts JOIN account_permissions USING (subject) JOIN password_credentials USING (subject) WHERE state = 'active' AND permission = 'admin')"
                   :warning))
  "The checks, in the order of the report. A package that adds a table adds its checks here
and to the planted violations of invariant-tests.lisp.")

(defstruct (finding (:constructor make-finding (name severity count subjects)) (:copier nil))
  "What one check found: how many rows, and the first few subjects, opaque identifiers."
  (name "" :read-only t)
  (severity :violation :read-only t)
  (count 0 :read-only t)
  (subjects '() :read-only t))

(defun invariant-violations (connection invariant)
  "Two values: how many rows violate INVARIANT, and the subjects of the first five that have
one, in order."
  (let ((query (invariant-query invariant))
        (judge (invariant-judge invariant)))
    (if judge
        (let* ((rows (remove-if-not judge (query-rows connection query)))
               (subjects (remove nil (mapcar #'first rows))))
          (values (length rows) (subseq subjects 0 (min 5 (length subjects)))))
        (values (query-value connection (format nil "SELECT count(*) FROM (~A)" query))
                (remove nil (mapcar #'first
                                    (query-rows connection
                                                (format nil "SELECT subject FROM (~A) ORDER BY subject LIMIT 5" query))))))))

(defun invariant-finding (connection invariant)
  "A list of the FINDING of INVARIANT, or the empty list."
  (multiple-value-bind (count subjects) (invariant-violations connection invariant)
    (when (plusp count)
      (list (make-finding (invariant-name invariant) (invariant-severity invariant) count
                          subjects)))))

(define-condition koseki-tables-missing (error)
  ((tables :initarg :tables :reader koseki-tables-missing-tables))
  (:report (lambda (condition stream)
             (format stream "The database has no table ~{~A~^, ~}."
                     (koseki-tables-missing-tables condition))))
  (:documentation "The database is not one of Koseki, or not at its current history."))

(defun check-koseki-tables (connection)
  "Signal KOSEKI-TABLES-MISSING unless the tables that the checks read are there."
  (let* ((present (mapcar #'first (query-rows connection "SELECT name FROM sqlite_schema WHERE type = 'table'")))
         (missing (set-difference '("account_permissions" "accounts" "idempotency_records"
                                    "password_credentials")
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
      (alexandria:mappend (lambda (invariant) (invariant-finding connection invariant))
                          *koseki-invariants*))))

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
