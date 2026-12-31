(in-package #:konbini.service.koseki.tests)

;;;; The store of setup tokens (PST-01 to PST-04). The helpers are prefixed SETUP-.

(define-test every-setup-token-of-an-account-that-has-not-ended-is-revoked
  ;; PST-04. WATCHED: the consumed one revoked too (the CHECK refuses it); the times of ended ones
  ;; overwritten; every subject's
  (with-database (path)
    (with-connection (connection path)
      (let ((keys (store-keys)))
        (store-account! connection)
        (store-account! connection :subject +store-other-subject+ :login-name "ren")
        (flet ((store! (number &rest options)
                 (apply #'store-setup-token! connection keys
                        (store-token-credential :setup-token (invariant-uuid number)) options)))
          (store! 1)
          (store! 3 :consumed-at 5)
          (store! 4 :revoked-at 6)
          (store! 5 :subject +store-other-subject+)
          (flet ((revoke! (now)
                   (with-write-transaction (connection)
                     (revoke-setup-tokens! connection +store-subject+ now))))
            (is = 1 (revoke! 9))
            ;; one that has expired unredeemed: an account holds one of these at most (0005)
            (store! 2 :issued-at 1 :expires-at 2)
            (is = 1 (revoke! 10))
            (is = 0 (revoke! 11))))
        (is equal '((nil 9) (nil 10) (5 nil) (nil 6) (nil nil))
            (query-rows connection "SELECT consumed_at_ms, revoked_at_ms FROM password_setup_tokens ORDER BY id"))
        (is equal '() (store-audit-rows connection))
        (fail (revoke-setup-tokens! connection +store-subject+ 9) 'type-error)
        (credential-refusal-is-silent
         "a subject" (lambda ()
                       (with-write-transaction (connection)
                         (revoke-setup-tokens! connection "canary" 9))))))))

(define-test a-new-setup-token-revokes-the-older-one-and-is-stored-as-a-verifier
  ;; PST-01; ADR 0014 AC 4. WATCHED: REVOKE-SETUP-TOKENS! left out; the account as the actor
  (with-database (path)
    (with-connection (connection path)
      (let ((keys (store-keys))
            (new (invariant-uuid 2)))
        (store-account! connection)
        (store-setup-token! connection keys
                            (store-token-credential :setup-token (invariant-uuid 1)))
        (let ((token (with-write-transaction (connection)
                       (issue-setup-token! connection (store-token-credential :setup-token new)
                                           :keys keys :subject +store-subject+
                                           :actor +store-other-subject+ :event-id +store-event-id+
                                           :request-id +store-request-id+ :now (+ +store-now+ 5)
                                           :ttl-ms 1000))))
          (is equal (list new +store-subject+ (+ +store-now+ 5) (+ +store-now+ 1005) "t2")
              (list (setup-token-id token) (setup-token-subject token) (setup-token-issued-at token)
                    (setup-token-expires-at token) (setup-token-generation token))))
        (is equal (list (+ +store-now+ 5) (+ +store-now+ 1005) nil nil)
            (store-setup-token-times connection new))
        (is = (+ +store-now+ 5) (fourth (store-setup-token-times connection (invariant-uuid 1))))
        (is equal (list (list "setup_token_issued" "succeeded" +store-subject+ new
                              +store-other-subject+ +store-request-id+ (+ +store-now+ 5)))
            (store-audit-rows connection))))))

;;; As it prints

(define-test a-setup-token-prints-its-identifier-only
  ;; WATCHED: the default printer, which shows every slot
  (let* ((token (make-setup-token :id (invariant-uuid 1) :subject "canary-subject"
                                  :issued-at 1789309531482 :expires-at 1789309531483
                                  :generation "canary-generation"))
         (printed (list (prin1-to-string token)
                        (with-output-to-string (stream) (describe token stream)))))
    (dolist (text printed)
      (true (search (invariant-uuid 1) text))
      (false (search "canary" text))
      (false (search "1789309531482" text)))))

;;; One active token

(define-test an-account-holds-one-setup-token-that-has-not-ended
  ;; 0005, password_setup_tokens_one_active. WATCHED: the index left out
  (with-database (path)
    (with-connection (connection path)
      (let ((keys (store-keys)))
        (store-account! connection)
        (flet ((store! (number &rest options)
                 (apply #'store-setup-token! connection keys
                        (store-token-credential :setup-token (invariant-uuid number)) options)))
          (store! 1)
          (fail (store! 2) 'database-constraint-violation)
          ;; ended ones are not counted
          (store! 3 :consumed-at 5)
          (store! 4 :revoked-at 6)
          (is = 3 (query-value connection "SELECT count(*) FROM password_setup_tokens")))))))

(define-test a-setup-token-that-expired-unredeemed-makes-way-for-a-new-one
  ;; PST-01 revokes it too, else 0005 refuses the new row. WATCHED: REVOKE-SETUP-TOKENS! that
  ;; leaves the expired ones
  (with-database (path)
    (with-connection (connection path)
      (let ((keys (store-keys))
            (old (invariant-uuid 1)))
        (store-account! connection)
        (store-setup-token! connection keys (store-token-credential :setup-token old)
                            :issued-at 1 :expires-at 2)
        (true (typep (setup-issue! connection keys) 'setup-token))
        (is = +store-now+ (fourth (store-setup-token-times connection old)))))))

;;; The issue

(defun setup-rows (connection)
  "Every row that the issue or the redemption of a setup token could write."
  (append (account-store-rows connection)
          (mapcar (lambda (table)
                    (query-rows connection (format nil "SELECT * FROM ~A ORDER BY 1, 2" table)))
                  '("password_setup_tokens" "api_tokens" "api_token_permissions"))))

(defun setup-issue! (connection keys &key (number 2) (subject +store-subject+) (now +store-now+)
                                       (ttl-ms 1000)
                                       (credential (store-token-credential
                                                    :setup-token (invariant-uuid number)))
                                       (actor +store-other-subject+) (event-id +store-event-id+)
                                       (request-id +store-request-id+))
  "ISSUE-SETUP-TOKEN! of the token NUMBER in a write transaction of its own."
  (with-write-transaction (connection)
    (issue-setup-token! connection credential :keys keys :subject subject :actor actor
                                              :event-id event-id :request-id request-id
                                              :now now :ttl-ms ttl-ms)))

(defmacro with-setup-store ((connection keys &rest account) &body body)
  "BODY with CONNECTION to a new database that holds Hana's account, made with the arguments ACCOUNT
of STORE-ACCOUNT!, and her setup token 1, whose verifier is of KEYS."
  (alexandria:with-gensyms (path)
    `(with-database (,path)
       (with-connection (,connection ,path)
         (let ((,keys (store-keys)))
           (store-account! ,connection ,@account)
           (store-setup-token! ,connection ,keys
                               (store-token-credential :setup-token (invariant-uuid 1)))
           ,@body)))))

(define-test no-setup-token-is-issued-for-an-account-that-is-absent-or-not-active
  ;; ADR 0014: "Issuing a token for an account that is not active is 409 conflict". WATCHED: the
  ;; older token revoked before the state is asked; the state not asked
  (dolist (row '(("disabled" :state-conflict) ("deletion-pending" :state-conflict)
                 ("active" :not-found)))
    (destructuring-bind (state outcome) row
      (with-setup-store (connection keys :state state)
        (let ((before (setup-rows connection)))
          (is eq outcome (setup-issue! connection keys
                                       :subject (if (eq :not-found outcome)
                                                    +store-other-subject+
                                                    +store-subject+)))
          (is equalp before (setup-rows connection) "~A" state))))))

(define-test the-issue-of-a-setup-token-touches-no-other-credential
  ;; ADR 0014: "Issuing a token changes nothing about the current password". PST-01, "Forbidden
  ;; effects". WATCHED: REVOKE-SESSIONS! called at the issue
  (with-setup-store (connection keys :phc (history-phc 1) :permissions '("admin"))
    (store-session! connection keys (store-credential))
    (store-api-token! connection keys (store-token-credential :api-token (invariant-uuid 3))
                      :permissions '("admin"))
    (flet ((others ()
             (mapcar (lambda (table)
                       (query-rows connection (format nil "SELECT * FROM ~A ORDER BY 1" table)))
                     '("accounts" "account_permissions" "password_credentials" "sessions"
                       "api_tokens" "api_token_permissions"))))
      (let ((before (others)))
        (true (typep (setup-issue! connection keys) 'setup-token))
        (is equalp before (others))))
    ;; what is stored of the secret is its verifier
    (multiple-value-bind (verifier generation)
        (make-verifier keys (store-token-credential :setup-token (invariant-uuid 2)))
      (is equalp (list (list verifier generation))
          (query-rows connection
                      "SELECT verifier, generation FROM password_setup_tokens WHERE id = ?"
                      (invariant-uuid 2))))))

(define-test a-setup-token-and-its-event-are-stored-together-or-not-at-all
  ;; ADR 0012 AC 5. WATCHED: the condition of the event handled
  (dolist (table '("audit_events" "password_setup_tokens"))
    (with-setup-store (connection keys)
      (let ((before (setup-rows connection)))
        (execute! connection
                  (format nil "CREATE TRIGGER no_row BEFORE INSERT ON ~A BEGIN SELECT RAISE(ABORT, 'no'); END"
                          table))
        (fail (setup-issue! connection keys) 'konbini.lib.sqlite:database-error)
        (is equalp before (setup-rows connection) "~A" table)))))

(define-test the-issue-shows-no-argument-in-the-wrong-place
  ;; WATCHED: the credential, the keys and the lifetime not checked
  (with-setup-store (connection keys)
    (let ((before (setup-rows connection))
          (credential (store-token-credential :setup-token (invariant-uuid 2))))
      (redaction-each (issue-setup-token! m credential :keys keys :subject +store-subject+
                                                       :actor +store-other-subject+
                                                       :event-id +store-event-id+ :now 1 :ttl-ms 1)
                      (setup-issue! connection keys :credential m)
                      (setup-issue! connection m)
                      (setup-issue! connection keys :subject m)
                      (setup-issue! connection keys :actor m)
                      (setup-issue! connection keys :event-id m)
                      (setup-issue! connection keys :request-id m)
                      (setup-issue! connection keys :now m)
                      (setup-issue! connection keys :ttl-ms m))
      ;; a credential of another kind, no lifetime, nobody who acts, and no transaction
      (fail (setup-issue! connection keys :credential (store-token-credential :api-token))
          'type-error)
      (fail (setup-issue! connection keys :ttl-ms 0) 'type-error)
      (fail (setup-issue! connection keys :actor nil) 'type-error)
      (fail (issue-setup-token! connection credential
                                :keys keys :subject +store-subject+ :actor +store-other-subject+
                                :event-id +store-event-id+ :now 1 :ttl-ms 1)
          'type-error)
      (is equalp before (setup-rows connection)))))

;;; The candidate

(defun setup-candidate-of (connection keys &key (now +store-now+) (number 1)
                                             (credential (store-token-credential
                                                          :setup-token (invariant-uuid number))))
  "FIND-REDEMPTION-CANDIDATE of the token NUMBER."
  (find-redemption-candidate connection credential keys now))

(defun setup-times-called (name function)
  "How often the function NAME was called while FUNCTION ran, and the value of FUNCTION."
  (let ((calls 0))
    (sb-int:encapsulate name 'setup-counting
                        (lambda (next &rest arguments)
                          (incf calls)
                          (apply next arguments)))
    (unwind-protect (let ((value (funcall function))) (values calls value))
      (sb-int:unencapsulate name 'setup-counting))))

(define-test every-token-failure-is-nil-after-one-verification-and-one-statement
  ;; ADR 0014 AC 6; PST-03. WATCHED: the expiry compared with <=; the consumption, the revocation
  ;; and the state each left out; the verifier not asked when there is no row, or when the token is
  ;; consumed
  (dolist (row (list (list "good" nil '() t)
                     (list "a millisecond before its expiry"
                           "UPDATE password_setup_tokens SET expires_at_ms = ?"
                           (list (1+ +store-now+)) t)
                     (list "at its expiry"
                           "UPDATE password_setup_tokens SET issued_at_ms = 1, expires_at_ms = ?"
                           (list +store-now+) nil)
                     (list "consumed" "UPDATE password_setup_tokens SET consumed_at_ms = 1" '() nil)
                     (list "revoked" "UPDATE password_setup_tokens SET revoked_at_ms = 1" '() nil)
                     (list "another's verifier"
                           "UPDATE password_setup_tokens SET verifier = zeroblob(32)" '() nil)
                     (list "a generation nobody accepts"
                           "UPDATE password_setup_tokens SET generation = 't0'" '() nil)
                     (list "no such token" "DELETE FROM password_setup_tokens" '() nil)
                     (list "a disabled account" "UPDATE accounts SET state = 'disabled'" '() nil)
                     (list "an account being deleted"
                           "UPDATE accounts SET state = 'deletion-pending'" '() nil)))
    (destructuring-bind (what statement parameters found?) row
      (with-setup-store (connection keys)
        (when statement (apply #'execute! connection statement parameters))
        (let ((statements 0))
          (multiple-value-bind (verifications candidate)
              (setup-times-called 'verifier-matches?
                                  (lambda ()
                                    (multiple-value-bind (reads candidate)
                                        (setup-times-called
                                         'query-rows
                                         (lambda () (setup-candidate-of connection keys)))
                                      (setf statements reads)
                                      candidate)))
            (is eq found? (and candidate t) "~A" what)
            (is = 1 verifications "~A" what)
            (is = 1 statements "~A" what)))))))

(define-test a-token-of-the-previous-generation-is-redeemed-while-that-is-accepted
  ;; ADR 0012, "Verifier-key generations". WATCHED: the current generation alone taken
  (with-setup-store (connection keys)
    (flet ((key (label octet) (make-verifier-key label (credential-secret-of octet))))
      (true (setup-candidate-of connection
                                (make-verifier-keys :session (key "s2" 2) :token (key "t3" 4)
                                                    :previous-token (key "t2" 3))))
      (false (setup-candidate-of connection
                                 (make-verifier-keys :session (key "s2" 2)
                                                     :token (key "t3" 4)))))))

(define-test a-candidate-holds-what-the-hash-is-made-for-and-shows-none-of-it
  ;; WATCHED: the revision taken from the version of the password; PRINT-OBJECT left out
  (dolist (phc (list nil (history-phc 1)))
    (with-setup-store (connection keys :phc phc)
      (execute! connection "UPDATE accounts SET revision = 7")
      (let* ((candidate (setup-candidate-of connection keys))
             (account (redemption-account candidate)))
        (is equal (list (invariant-uuid 1) 7 +store-subject+ :active phc (and phc 1))
            (list (redemption-token candidate) (redemption-revision candidate)
                  (candidate-subject account) (candidate-state account) (candidate-phc account)
                  (candidate-version account)))
        (is equal "#<REDEMPTION-CANDIDATE>" (prin1-to-string candidate))
        (is equal (format nil "#<REDEMPTION-CANDIDATE>~%")
            (string-left-trim '(#\Newline)
                              (with-output-to-string (out) (describe candidate out)))))
      (redaction-each (setup-candidate-of m keys)
                      (setup-candidate-of connection m)
                      (setup-candidate-of connection keys :credential m)
                      (setup-candidate-of connection keys :now m))
      (fail (setup-candidate-of connection keys :credential (store-credential)) 'type-error))))

;;; The redemption

(defun setup-redeem! (connection candidate &key (phc (history-phc 2)) (now (+ 5 +store-now+))
                                             (event-id +store-event-id+)
                                             (request-id +store-request-id+))
  "REDEEM! in a write transaction of its own."
  (with-write-transaction (connection)
    (redeem! connection candidate phc :event-id event-id :request-id request-id :now now)))

(define-test a-redemption-enrolls-or-resets-and-ends-the-sessions-alone
  ;; PST-02 with PWD-01 and with PWD-04; ADR 0014 AC 5; ADR 0012 AC 7. WATCHED: the API tokens
  ;; revoked too; the token not consumed; the account as the actor; an event of another kind
  (dolist (row (list (list nil 1) (list (history-phc 1) 2)))
    (destructuring-bind (phc version) row
      (with-setup-store (connection keys :phc phc :permissions '("admin"))
        (store-account! connection :subject +store-other-subject+ :login-name "ren"
                                   :phc (history-phc 3))
        (store-session! connection keys (store-credential (invariant-uuid 11)))
        (store-session! connection keys (store-credential (invariant-uuid 12))
                        :subject +store-other-subject+)
        (store-api-token! connection keys (store-token-credential :api-token (invariant-uuid 13))
                          :permissions '("admin"))
        (flet ((others ()
                 (mapcar (lambda (table) (query-rows connection (format nil "SELECT * FROM ~A" table)))
                         '("accounts" "account_permissions" "api_tokens" "api_token_permissions"))))
          (let ((before (others)))
            (is eq :redeemed (setup-redeem! connection (setup-candidate-of connection keys)))
            (is equalp before (others))))
        (is equal (list (list (history-phc 2) version) (list (history-phc 3) 1))
            (query-rows connection
                        "SELECT phc, version FROM password_credentials ORDER BY subject"))
        (is equal (list (+ 5 +store-now+) nil)
            (cddr (store-setup-token-times connection (invariant-uuid 1))))
        ;; an account without a password has no session outside of a test
        (when phc
          (is equal (list (+ 5 +store-now+) nil)
              (list (third (store-session-times connection (invariant-uuid 11)))
                    (third (store-session-times connection (invariant-uuid 12))))))
        (is equal (list (list "password_changed" "succeeded" +store-subject+ (invariant-uuid 1) nil
                              +store-request-id+ (+ 5 +store-now+)))
            (store-audit-rows connection))))))

(define-test a-redemption-writes-nothing-once-anything-it-read-has-moved
  ;; PST-02, "the versions still current"; PST-03. WATCHED: the consumption, the revocation, the
  ;; expiry, the state, the revision, the version and the absence of a password each not asked
  (dolist (row (list (list nil "UPDATE password_setup_tokens SET consumed_at_ms = 1")
                     (list nil "UPDATE password_setup_tokens SET revoked_at_ms = 1")
                     (list nil "UPDATE password_setup_tokens SET issued_at_ms = 1, expires_at_ms = 1789309531487")
                     (list nil "DELETE FROM password_setup_tokens")
                     (list nil "UPDATE accounts SET state = 'disabled'")
                     (list nil "UPDATE accounts SET state = 'deletion-pending'")
                     (list nil "UPDATE accounts SET revision = 2")
                     (list nil (format nil "INSERT INTO password_credentials (subject, phc, version) VALUES ('~A', '~A', 1)"
                                       +store-subject+ (history-phc 3)))
                     (list (history-phc 1) "UPDATE password_credentials SET version = 2")
                     (list (history-phc 1) "UPDATE password_credentials SET phc = replace(phc, 't=3', 't=2')")
                     (list (history-phc 1) "DELETE FROM password_credentials")
                     (list (history-phc 1) "UPDATE accounts SET revision = 2")
                     (list (history-phc 1) "UPDATE accounts SET state = 'disabled'")))
    (destructuring-bind (phc statement) row
      (with-setup-store (connection keys :phc phc)
        (store-session! connection keys (store-credential))
        (let ((candidate (setup-candidate-of connection keys)))
          (execute! connection statement)
          (let ((before (setup-rows connection)))
            (is eq :stale (setup-redeem! connection candidate) "~A" statement)
            (is equalp before (setup-rows connection) "~A" statement)))))))

(define-test a-token-is-consumed-with-its-password-and-its-event-or-not-at-all
  ;; ADR 0014: "redemption and consumption are one transaction"; ADR 0012 AC 5. WATCHED: the
  ;; condition of the event handled; that of the first password handled
  (dolist (row (list (list nil "INSERT ON password_credentials")
                     (list (history-phc 1) "UPDATE ON password_credentials")
                     (list (history-phc 1) "UPDATE ON sessions")
                     (list nil "UPDATE ON password_setup_tokens")
                     (list nil "INSERT ON audit_events")))
    (destructuring-bind (phc event) row
      (with-setup-store (connection keys :phc phc)
        (store-session! connection keys (store-credential))
        (let ((candidate (setup-candidate-of connection keys))
              (before (setup-rows connection)))
          (execute! connection
                    (format nil "CREATE TRIGGER no_row BEFORE ~A BEGIN SELECT RAISE(ABORT, 'no'); END"
                            event))
          (fail (setup-redeem! connection candidate) 'konbini.lib.sqlite:database-error)
          (is equalp before (setup-rows connection) "~A" event))))))

(define-test a-token-that-was-revoked-is-never-consumed-too
  ;; the table's own rule stands behind the guard: 0005, password_setup_tokens_one_end. WATCHED: the
  ;; CHECK left out of 0005
  (with-setup-store (connection keys)
    (execute! connection "UPDATE password_setup_tokens SET revoked_at_ms = 1")
    (fail (execute! connection "UPDATE password_setup_tokens SET consumed_at_ms = 1")
        'database-constraint-violation)))

(define-test the-redemption-shows-no-argument-in-the-wrong-place
  ;; WATCHED: the PHC not checked
  (with-setup-store (connection keys)
    (let ((candidate (setup-candidate-of connection keys))
          (before (setup-rows connection)))
      (redaction-each (redeem! m candidate (history-phc 2) :event-id +store-event-id+ :now 1)
                      (setup-redeem! connection m)
                      (setup-redeem! connection candidate :phc m)
                      (setup-redeem! connection candidate :event-id m)
                      (setup-redeem! connection candidate :request-id m)
                      (setup-redeem! connection candidate :now m))
      ;; a hash of an obsolete profile, the candidate of a sign-in, and no transaction
      (fail (setup-redeem! connection candidate :phc *sign-in-obsolete-phc*) 'type-error)
      (fail (setup-redeem! connection (redemption-account candidate)) 'type-error)
      (fail (redeem! connection candidate (history-phc 2) :event-id +store-event-id+ :now 1)
          'type-error)
      (is equalp before (setup-rows connection)))))
