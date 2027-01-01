(in-package #:konbini.service.koseki.tests)

;;;; Asking for a deletion (WP34) and resuming one (WP35): src/deletion-admission.lisp.

(defun admission-request! (connection &key (subject +store-subject+) (operation +deletion-id+)
                                        (event-id +store-event-id+))
  "REQUEST-DELETION! in a transaction, its two values as a list."
  (multiple-value-list
   (with-write-transaction (connection)
     (request-deletion! connection :subject subject :participants +deletion-build+
                                   :actor +store-other-subject+ :operation operation
                                   :event-id event-id :request-id +store-request-id+
                                   :now +store-now+))))

(define-test one-transaction-ends-every-bearer-and-makes-one-operation
  ;; ADR 0012 AC 16; ADR 0014 AC 4. A setup token stands, as well as a session and an API token.
  ;; THE DEFECT TO PLANT: REVOKE-SETUP-TOKENS! left out
  (with-database (path)
    (with-connection (connection path)
      (let ((keys (store-keys)))
        (store-account! connection :permissions '("admin"))
        (store-session! connection keys (store-credential))
        (store-api-token! connection keys (store-token-credential :api-token (invariant-uuid 1)))
        (store-setup-token! connection keys
                            (store-token-credential :setup-token (invariant-uuid 2))))
      (is equal (list :accepted +deletion-id+) (admission-request! connection))
      (is equal '(("deletion-pending" 2))
          (query-rows connection "SELECT state, revision FROM accounts"))
      (is equal '() (deletion-table connection "account_permissions"))
      (dolist (table '("sessions" "api_tokens" "password_setup_tokens"))
        (is = 0 (query-value connection
                             (format nil "SELECT count(*) FROM ~A WHERE revoked_at_ms IS NULL" table))
            "~A" table))
      (is equal (list "pending" 0 0 0 +store-now+ nil nil nil) (deletion-row connection))
      (is equal '(("archives" "unacknowledged" 0 nil) ("reader" "unacknowledged" 0 nil))
          (deletion-participant-rows connection))
      (is equal (list (list "deletion_requested" "succeeded" +store-subject+ +deletion-id+
                            +store-other-subject+ +store-request-id+ +store-now+))
          (store-audit-rows connection)))))

(define-test a-second-request-is-told-of-the-first-operation-and-writes-nothing
  ;; ADR 0012 AC 15; ADR 0014 AC 51.
  ;; THE DEFECT TO PLANT: a second INSERT, which the UNIQUE of the table turns into an error: watch it
  ;; once more in a copy of the table without that constraint
  (with-deletion-database (connection)
    (deletion-add! connection)
    (is equal (list :existing-operation +deletion-id+)
        (admission-request! connection :operation (invariant-uuid 9)))
    (is equal '() (store-audit-rows connection))
    (is = 1 (query-value connection "SELECT count(*) FROM deletion_operations"))))

(define-test a-resumption-clears-the-failures-and-keeps-what-was-confirmed
  ;; DEL-06; ADR 0012 AC 19; the owner's answer 17A.
  ;; THE DEFECT TO PLANT: the acknowledgements cleared with the failures
  (with-deletion-database (connection)
    (deletion-add! connection :state "blocked" :attempts 12 :finalization-failures 3
                              :process-recoveries 1
                              :participants '(("archives" "acknowledged" 2 5)
                                              ("reader" "unacknowledged" 10)))
    (flet ((resume! ()
             (multiple-value-list
              (with-write-transaction (connection)
                (resume-deletion! connection :operation +deletion-id+ :actor +store-other-subject+
                                             :event-id +store-event-id+
                                             :request-id +store-request-id+ :now +store-now+)))))
      (is equal (list :resumed +deletion-id+) (resume!))
      (is equal (list "pending" 12 0 1 +store-now+ nil nil nil) (deletion-row connection))
      (is equal '(("archives" "acknowledged" 0 5) ("reader" "unacknowledged" 0 nil))
          (deletion-participant-rows connection))
      (is equal (list :not-blocked +deletion-id+) (resume!))
      (is = 1 (length (store-audit-rows connection))))))
