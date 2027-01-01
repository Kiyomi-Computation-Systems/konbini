(in-package #:konbini.service.koseki.tests)

;;;; Appending an audit event (AUD-01).

(define-test an-event-is-refused-outside-the-transaction-it-records
  ;; WATCHED: open a transaction of its own in APPEND-AUDIT-EVENT!
  (with-database (path)
    (with-connection (connection path)
      (flet ((append! ()
               (append-audit-event! connection :id +store-event-id+ :kind :account-provisioned
                                               :subject +store-subject+ :now +store-now+)))
        (fail (append!) 'type-error)
        (is equal '() (store-audit-rows connection))
        ;; a reader's transaction is not the one of a transition
        (fail (with-read-transaction (connection) (append!)) 'type-error)
        (is equal '() (store-audit-rows connection))
        (with-write-transaction (connection) (append!))
        (is equal (list (list "account_provisioned" "succeeded" +store-subject+ nil nil nil
                              +store-now+))
            (store-audit-rows connection))))))

(define-test an-event-keeps-each-identifier-in-its-own-column-under-the-stored-word
  ;; ADR 0012: "an opaque subject or resource ID, stable event kind, safe outcome, request ID, and
  ;; timestamp"; the added paragraph: "the opaque subject ID of the acting principal"
  ;; WATCHED: SUBJECT and ACTOR exchanged
  (is equal '((:account-provisioned . "account_provisioned") (:session-issued . "session_issued")
              (:password-rehashed . "password_rehashed")
              (:verifier-key-changed . "verifier_key_changed")
              (:session-rotated . "session_rotated") (:session-revoked . "session_revoked")
              (:password-changed . "password_changed") (:account-changed . "account_changed")
              (:setup-token-issued . "setup_token_issued")
              (:api-token-issued . "api_token_issued")
              (:api-token-rotated . "api_token_rotated")
              (:api-token-revoked . "api_token_revoked")
              (:account-disabled . "account_disabled") (:account-enabled . "account_enabled")
              (:deletion-requested . "deletion_requested")
              (:deletion-readmitted . "deletion_readmitted")
              (:deletion-resumed . "deletion_resumed")
              (:deletion-finalized . "deletion_finalized")
              (:tombstone-recorded . "tombstone_recorded"))
      +audit-event-kinds+)
  (with-database (path)
    (with-connection (connection path)
      (with-write-transaction (connection)
        (is equal '() (multiple-value-list
                       (append-audit-event! connection
                                            :id +store-event-id+ :kind :session-issued
                                            :subject +store-subject+
                                            :resource *canary-credential-id*
                                            :actor +store-other-subject+
                                            :request-id +store-request-id+ :now +store-now+)))
        ;; a resource alone is enough
        (append-audit-event! connection :id +store-request-id+ :kind :password-rehashed
                                        :resource *canary-credential-id* :now 0))
      (is equal (list (list "session_issued" "succeeded" +store-subject+ *canary-credential-id*
                            +store-other-subject+ +store-request-id+ +store-now+)
                      (list "password_rehashed" "succeeded" nil *canary-credential-id* nil nil 0))
          (store-audit-rows connection))
      (is equal (list (list +store-event-id+) (list +store-request-id+))
          (query-rows connection "SELECT id FROM audit_events ORDER BY rowid")))))

(defun audit-event-refusal (connection &rest changes)
  "The condition of an append in a write transaction with CHANGES to good arguments, or NIL."
  (handler-case
      (with-write-transaction (connection)
        (apply #'append-audit-event! connection
               (append changes (list :id +store-event-id+ :kind :account-provisioned
                                     :subject +store-subject+ :now +store-now+)))
        nil)
    (type-error (condition) condition)))

(define-test an-event-refuses-every-text-that-is-no-identifier-without-showing-it
  ;; ADR 0012: "It never contains a ... login name, or unrestricted client-supplied label"
  ;; WATCHED: the check of one identifier left out; CHECK-TYPE in its place
  (with-database (path)
    (with-connection (connection path)
      (let ((marker (redaction-opaque (copy-seq *redaction-marker*))))
        (dolist (key '(:id :kind :subject :resource :actor :request-id :now))
          (let ((condition (audit-event-refusal connection key marker)))
            (true condition "~S is not checked" key)
            (when condition
              (false (search "canary" (princ-to-string condition)) "~S is shown" key)
              (false (search "canary" (prin1-to-string condition)) "~S is shown" key)))))
      ;; nothing is about nobody, and a needed argument is not optional
      (dolist (changes '((:subject nil) (:id nil) (:kind nil) (:now nil) (:now -1)
                         (:kind :account-deleted)))
        (true (apply #'audit-event-refusal connection changes) "~S is taken" changes))
      ;; an identifier in another spelling is not canonical
      (true (audit-event-refusal connection :actor (string-upcase +store-subject+)))
      (is equal '() (store-audit-rows connection)))
    (redaction-each (append-audit-event! m :id +store-event-id+ :kind :account-provisioned
                                           :subject +store-subject+ :now +store-now+))))

(define-test a-changed-verifier-key-alone-is-an-event-about-nobody
  ;; the owner, 2026-12-31: every event names a subject or a resource, with this one exemption
  ;; WATCHED: the exemption for every kind; for none, here and in the table's own CHECK. A refusal by
  ;; the table alone is no TYPE-ERROR and fails this test
  (with-database (path)
    (with-connection (connection path)
      (dolist (kind (remove :verifier-key-changed (mapcar #'car +audit-event-kinds+)))
        (true (audit-event-refusal connection :kind kind :subject nil) "~S is taken" kind))
      (is equal '() (store-audit-rows connection))
      (is eq nil (audit-event-refusal connection :kind :verifier-key-changed :subject nil))
      (is equal (list (list "verifier_key_changed" "succeeded" nil nil nil nil +store-now+))
          (store-audit-rows connection)))))
