(in-package #:konbini.service.koseki.tests)

;;;; The operator command audit on a connection as the application gives it. The command line, the
;;;; statuses and that it runs beside serve are held by the application's tests. The helpers are
;;;; prefixed AUDIT-COMMAND-.

(defun audit-command-run (path)
  "Two values: the values of AUDIT-DATABASE! on the database at PATH as a list, and the events, each
\(CODE LEVEL . FIELDS)."
  (let* ((recorder (make-log-recorder))
         (service (service-of (slice-for path) :log-event (recorder-function recorder))))
    (with-connection (connection path :verifier)
      (values (with-read-transaction (connection)
                (multiple-value-list (audit-database! service connection)))
              (mapcar (lambda (event)
                        (list* (event-code event) (event-level event) (event-fields event)))
                      (recorded-events recorder))))))

(defun audit-command-summary (violations warnings)
  "The last event of a run."
  `("audit_completed" :info ("checks" . ,(length *koseki-invariants*))
                      ("violations" . ,violations) ("warnings" . ,warnings)))

(define-test a-violation-ends-the-command-with-a-refusal-and-a-warning-does-not
  ;; The verification plan, "Read-only durable invariant verifier"; the plan's question 2, answer A.
  ;; WATCHED: the outcome taken from the warnings
  (with-database (path)
    (with-connection (connection path)
      ;; accounts and no administrator who can sign in: a warning
      (store-account! connection))
    (is equal '(:done) (audit-command-run path))
    (with-connection (connection path)
      ;; the column has no CHECK on its words
      (execute! connection (invariant-event 1 "nonsense" :subject 2)))
    (is equal '(:refused "invariants_violated") (audit-command-run path))))

(define-test a-name-in-a-column-of-identifiers-is-not-printed
  ;; WATCHED: the check for a UUIDv7 dropped
  (with-database (path)
    (with-connection (connection path)
      (execute! connection "INSERT INTO accounts VALUES ('canary-name', 'hana', 'Hana', 'active', 1, 1, 1)")
      (execute! connection "INSERT INTO account_permissions VALUES ('canary-name', 'root')"))
    (let ((events (nth-value 1 (audit-command-run path))))
      (true (find "invariant_violated" events :key #'first :test #'string=))
      (false (search "canary" (prin1-to-string events))))))

(define-test each-finding-is-one-event-in-the-order-of-the-checks-and-the-summary-is-last
  ;; WATCHED: the summary left out where there is nothing to say; a warning at :ERROR
  (with-database (path)
    (is equal (list '(:done) (list (audit-command-summary 0 0)))
        (multiple-value-list (audit-command-run path)))
    (with-connection (connection path) (store-account! connection))
    (is equal (list '(:done) (list '("invariant_warning" :warn ("invariant" . "no-active-admin")
                                     ("count" . 1))
                                   (audit-command-summary 0 1)))
        (multiple-value-list (audit-command-run path)))
    (with-connection (connection path)
      (execute! connection "INSERT INTO account_permissions VALUES (?, 'root')" +store-subject+)
      (dotimes (index 7)
        (execute! connection (invariant-event (1+ index) "nonsense" :subject 20)))
      ;; one identifier that is none among those that are
      (execute! connection "UPDATE audit_events SET id = '0-canary' WHERE id = ?" (invariant-uuid 7)))
    (multiple-value-bind (outcome events) (audit-command-run path)
      (is equal '(:refused "invariants_violated") outcome)
      (is equal `(("invariant_violated" :error ("invariant" . "account-permission-known")
                                        ("count" . 1) ("subjects" . ,+store-subject+))
                  ("invariant_violated" :error ("invariant" . "event-kind-known") ("count" . 7)
                                        ("subjects" . ,(format nil "~{~A~^,~}"
                                                               (mapcar #'invariant-uuid '(1 2 3 4)))))
                  ("invariant_violated" :error ("invariant" . "event-identifiers-opaque")
                                        ("count" . 1))
                  ("invariant_warning" :warn ("invariant" . "no-active-admin") ("count" . 1))
                  ,(audit-command-summary 3 1))
          events))))

(defun audit-command-contents (path)
  "FILE-CONTENTS, with an absent log as an empty one, which a connection may leave."
  (mapcar (lambda (octets) (or octets #())) (file-contents path)))

(define-test the-command-changes-nothing-and-shows-no-content
  ;; ADR 0012, "Audit and disclosure". Every column that may hold a secret or a name has a canary.
  ;; WATCHED: the check for a UUIDv7 dropped
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection :login-name "canary-login" :phc "canary-hash")
      (store-session! connection (store-keys) (store-credential))
      (store-api-token! connection (store-keys)
                        (store-token-credential :api-token (invariant-uuid 5))
                        :label "canary-label" :permissions '("canary-permission"))
      (store-setup-token! connection (store-keys)
                          (store-token-credential :setup-token (invariant-uuid 6)))
      (dolist (table '("sessions" "api_tokens" "password_setup_tokens"))
        (execute! connection (format nil "UPDATE ~A SET generation = ''" table)))
      (execute! connection "INSERT INTO account_permissions VALUES (?, 'canary-permission')"
                +store-subject+)
      (execute! connection "INSERT INTO audit_events VALUES ('canary-id', 'canary-kind', 'canary-outcome', 'canary-subject', 'canary-resource', 'canary-actor', 'canary-request', 1)"))
    (let ((before (audit-command-contents path)))
      (multiple-value-bind (outcome events) (audit-command-run path)
        (is equal '(:refused "invariants_violated") outcome)
        (true (< 8 (length events)) "~S" events)
        (false (search "canary" (prin1-to-string events)) "~S" events))
      (true (equalp before (audit-command-contents path))))))
