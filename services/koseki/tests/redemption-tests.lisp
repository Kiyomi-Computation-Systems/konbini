(in-package #:konbini.service.koseki.tests)

;;;; Redeeming a setup token (PST-02, PST-03). The helpers are prefixed REDEMPTION-.

(defun redemption-attempt! (world text password)
  "REDEEM-SETUP-TOKEN! of TEXT with a ticket of the client alone."
  (let ((service (world-service world)))
    (redeem-setup-token! service
                         (reserve-attempt! (koseki-attempt-budget service) +sign-in-address+)
                         text (make-password password) +store-request-id+)))

(define-test a-redeemed-token-gives-the-first-password-once
  ;; PST-02 with PWD-01; ADR 0014 AC 4 and AC 6. WATCHED: the token not consumed; the account as the
  ;; actor; the hash made before the token is looked for
  (with-sign-in-world (world)
    (let* ((connection (world-connection world))
           (credential (store-token-credential :setup-token))
           (text (credential-text credential)))
      (store-account! connection)
      (store-setup-token! connection (koseki-verifier-keys (world-service world)) credential)
      (true (redemption-attempt! world text "another password~~~"))
      (false (redemption-attempt! world text "a third password~~~"))
      (is equal (list +store-now+ nil) (cddr (store-setup-token-times connection)))
      (is = 1 (query-value connection "SELECT version FROM password_credentials"))
      (is equal (list (list "password_changed" "succeeded" +store-subject+
                            (credential-id credential) nil +store-request-id+ +store-now+))
          (store-audit-rows connection))
      (is equal (list (list :warn "password_setup_failed" (cons "request_id" +store-request-id+)))
          (world-events world))
      ;; the second attempt hashed nothing
      (is equal '(:hash) (world-calls world)))))

;;; The settlement table

(defparameter *redemption-new-password* "canary~~~new-password~~~")

(defun redemption-text (&optional (kind :setup-token))
  "The text of the credential of STORE-TOKEN-CREDENTIAL."
  (credential-text (store-token-credential kind)))

(defun redemption-body (token new)
  (write-json (json-object-from-alist (list (cons "token" token) (cons "new_password" new)))))

(defun redemption-token! (world &rest options)
  "The row of the token of REDEMPTION-TEXT."
  (apply #'store-setup-token! (world-connection world) (koseki-verifier-keys (world-service world))
         (store-token-credential :setup-token) options))

(defun redemption-outcome (world &key (text (redemption-text)) (around #'funcall))
  "What one redemption answers, made inside AROUND, or the type of the condition it signals."
  (handler-case (funcall around
                         (lambda () (redemption-attempt! world text *redemption-new-password*)))
    (error (condition) (type-of condition))))

(alexandria:define-constant +redemption-failed-event+
    (list :warn "password_setup_failed" (cons "request_id" +store-request-id+)) :test #'equal)

(defparameter *redemption-rows*
  (flet ((plain (&rest options)
           (lambda (world) (apply #'redemption-outcome world options)))
         (before (statement)
           (lambda (world)
             (execute! (world-connection world) statement)
             (redemption-outcome world)))
         (between (statement)
           (lambda (world)
             (redemption-outcome
              world :around (lambda (next)
                              (sessions-interposed
                               (lambda () (execute! (world-connection world) statement))
                               next)))))
         (aborting (name)
           (lambda (world)
             (redemption-outcome world :around (lambda (next) (sign-in-aborting name next))))))
    (list
     ;; the row, whether the account has a password, the attempt, what it answers, its hashing, and
     ;; whether its unit is :KEPT or :REFUNDED
     (list "a first password" nil (plain) t '(:hash) :refunded)
     (list "a new password" t (plain) t '(:hash) :refunded)
     (list "no text" t (plain :text "") nil '() :kept)
     (list "a text that is no credential" t (plain :text "canary~~~") nil '() :kept)
     (list "a credential of another kind" t (plain :text (redemption-text :api-token)) nil '()
           :kept)
     (list "no such token" t (before "DELETE FROM password_setup_tokens") nil '() :kept)
     (list "another secret" t
           (plain :text (credential-text (make-credential :setup-token *canary-credential-id*
                                                          (credential-secret-of 5))))
           nil '() :kept)
     (list "an unaccepted generation" t
           (before "UPDATE password_setup_tokens SET generation = 't0'") nil '() :kept)
     (list "expired" t
           (before "UPDATE password_setup_tokens SET issued_at_ms = 1, expires_at_ms = 1789309531482")
           nil '() :kept)
     (list "consumed" t (before "UPDATE password_setup_tokens SET consumed_at_ms = 1") nil '()
           :kept)
     (list "revoked" t (before "UPDATE password_setup_tokens SET revoked_at_ms = 1") nil '() :kept)
     (list "a disabled account" t (before "UPDATE accounts SET state = 'disabled'") nil '() :kept)
     (list "an account being deleted" nil
           (before "UPDATE accounts SET state = 'deletion-pending'") nil '() :kept)
     ;; what the transaction finds
     (list "revoked during the hash" t
           (between "UPDATE password_setup_tokens SET revoked_at_ms = 1") nil '(:hash) :kept)
     (list "consumed during the hash" t
           (between "UPDATE password_setup_tokens SET consumed_at_ms = 1") nil '(:hash) :kept)
     (list "expired during the hash" t
           (between "UPDATE password_setup_tokens SET issued_at_ms = 1, expires_at_ms = 1789309531482")
           nil '(:hash) :kept)
     (list "disabled during the hash" t (between "UPDATE accounts SET state = 'disabled'") nil
           '(:hash) :kept)
     (list "its deletion admitted during the hash" nil
           (between "UPDATE accounts SET state = 'deletion-pending'") nil '(:hash) :kept)
     (list "renamed during the hash" t
           (between "UPDATE accounts SET display_name = 'Hana S', revision = revision + 1") nil
           '(:hash) :kept)
     (list "its password replaced during the hash" t
           (between "UPDATE password_credentials SET version = version + 1") nil '(:hash) :kept)
     ;; no verification result: refunded
     (list "no read" t (aborting 'find-redemption-candidate) 'operation-aborted '() :refunded)
     (list "no connection" t
           (lambda (world)
             (with-pooled-connection (connection (koseki-pool (world-service world)))
               (true connection)
               (redemption-outcome world)))
           'database-pool-exhausted '() :refunded)
     (list "no slot" t
           (lambda (world)
             (with-hash-slot (slot (koseki-password-hasher (world-service world)))
               (true slot)
               (redemption-outcome world)))
           'hash-capacity-unavailable '() :refunded)
     (list "no hash" t (aborting 'hash-password) 'operation-aborted '() :refunded)
     (list "no transaction" t (aborting 'konbini.lib.sqlite:call-with-write-transaction)
           'operation-aborted '(:hash) :refunded)
     (list "no event" t (aborting 'append-audit-event!) 'operation-aborted '(:hash) :refunded)
     (list "no commit" nil
           (lambda (world) (redemption-outcome world :around #'sign-in-uncommitted))
           'operation-aborted '(:hash) :refunded)
     ;; "no later error ... refunds a failed guess"
     (list "an error after a token failure" t
           (lambda (world)
             (redemption-outcome world :text "canary~~~"
                                       :around (lambda (next)
                                                 (sign-in-aborting 'log-service-event! next))))
           'operation-aborted '() :kept))))

(defun redemption-call-with-row (function)
  "Call FUNCTION with each row of *REDEMPTION-ROWS* and a new world for it: Hana's account with one
session and one good setup token, one hash slot and one pooled connection."
  (dolist (row *redemption-rows*)
    (with-sign-in-world (world :slice '(:pool-size 1 :checkout-timeout-ms 50
                                        :settings (("auth.max-concurrent-hashes" . 1)
                                                   ("auth.hash-wait-ms" . 100))))
      (if (second row) (world-account! world) (world-account! world :phc nil))
      (change-sessions-of-hana! world)
      (redemption-token! world)
      (funcall function row world))))

(define-test each-end-of-a-redemption-keeps-or-refunds-the-clients-unit-alone
  ;; ADR 0014 AC 6, AC 28 and "Authentication budget". WATCHED: a token failure refunded, or not
  ;; settled before its event; a success settled :FAILED; the text of the token in the event
  (redemption-call-with-row
   (lambda (row world)
     (destructuring-bind (what password? run outcome calls unit) row
       (declare (ignore password?))
       (let ((budget (koseki-attempt-budget (world-service world)))
             (connection (world-connection world)))
         (attempts-fail! budget 1 +sign-in-address+ "hana")
         (is eq outcome (funcall run world) "~A" what)
         ;; one failure was there before: it stays, and no pair is counted
         (is = (ecase unit (:kept 98) (:refunded 99)) (attempts-room! budget +sign-in-address+)
             "~A" what)
         (is = 9 (attempts-room! budget +sign-in-address+ "hana") "~A" what)
         (is equal calls (world-calls world) "~A" what)
         (is equal (if (null outcome) (list +redemption-failed-event+) '())
             (world-events world) "~A" what)
         (is = (if (eq t outcome) 1 0) (length (store-audit-rows connection)) "~A" what)
         ;; only a success consumes the token now, and ends a session
         (is = (if (eq t outcome) 1 0)
             (query-value connection
                          "SELECT count(*) FROM password_setup_tokens WHERE consumed_at_ms = ?"
                          +store-now+)
             "~A" what)
         (unless (eq t outcome)
           (is = 0 (query-value connection
                                "SELECT count(*) FROM sessions WHERE revoked_at_ms IS NOT NULL")
               "~A" what)))))))

(define-test the-password-and-the-credential-are-wiped-however-a-redemption-ends
  ;; WATCHED: either left unwiped
  (redemption-call-with-row
   (lambda (row world)
     (destructuring-bind (what password? run outcome &rest more) row
       (declare (ignore password? more))
       (let* ((credentials '())
              (passwords
                (sign-in-made 'make-password
                              (lambda ()
                                (setf credentials
                                      (sign-in-made 'parse-credential
                                                    (lambda ()
                                                      (is eq outcome (funcall run world)
                                                          "~A" what))))))))
         (is = 1 (length passwords) "~A" what)
         (true (every #'change-wiped? passwords) "~A" what)
         (is = 1 (length credentials) "~A" what)
         (dolist (credential (remove nil credentials))
           (true (redaction-wiped? (lambda () (credential-text credential))) "~A" what)))))))

(define-test a-token-stays-good-when-only-the-versions-had-moved
  ;; ADR 0014: "computed for versions that are no longer current (the token stays active)". WATCHED:
  ;; the revision not asked; the version not asked
  (dolist (statement '("UPDATE accounts SET revision = revision + 1"
                       "UPDATE password_credentials SET version = version + 1"))
    (with-sign-in-world (world)
      (world-account! world)
      (redemption-token! world)
      (is eq nil (redemption-outcome
                  world :around (lambda (next)
                                  (sessions-interposed
                                   (lambda () (execute! (world-connection world) statement))
                                   next))))
      (is eq t (redemption-outcome world))
      (is eq :signed-in
          (sign-in-outcome (lambda () (world-attempt! world "hana" *redemption-new-password*))))
      (is eq :failed
          (sign-in-outcome (lambda () (world-attempt! world "hana" *store-password*)))))))

(define-test a-stored-hash-nobody-can-verify-is-replaced-by-a-redemption
  ;; it verifies nothing, so what stands in the row does not matter. WATCHED: the old hash verified
  ;; first
  (with-sign-in-world (world)
    (world-account! world :phc "canary~~~phc")
    (redemption-token! world)
    (is eq t (redemption-outcome world))
    (is eq :current (phc-standing (first (world-credential-row world))))))

;;; Races

(defun redemption-at-once (world texts-and-passwords)
  "What the redemptions of TEXTS-AND-PASSWORDS answer, in order, each on a thread of its own and all
held after their hash until every one has arrived there."
  (let ((arrived (sb-thread:make-semaphore))
        (release (sb-thread:make-semaphore)))
    (sb-int:encapsulate 'konbini.lib.sqlite:call-with-write-transaction 'redemption-barrier
                        (lambda (next &rest arguments)
                          (sb-thread:signal-semaphore arrived)
                          (true (fake-argon2-reached? release))
                          (apply next arguments)))
    (unwind-protect
         (let ((threads (mapcar (lambda (pair)
                                  (fake-argon2-spawn
                                   (lambda ()
                                     (redemption-attempt! world (first pair) (second pair)))))
                                texts-and-passwords)))
           (dotimes (index (length threads)) (true (fake-argon2-reached? arrived)))
           (sb-thread:signal-semaphore release (length threads))
           (mapcar #'fake-argon2-finish threads))
      (sb-int:unencapsulate 'konbini.lib.sqlite:call-with-write-transaction
                            'redemption-barrier))))

(define-test of-two-redemptions-of-one-token-at-once-one-succeeds
  ;; the model: "One PST-02 consumes it; the other gets the generic failure". Both have hashed
  ;; before either writes. WATCHED: neither the token nor the password asked again in the
  ;; transaction; either alone stops the second
  (dolist (password? '(nil t))
    (with-sign-in-world (world)
      (if password? (world-account! world) (world-account! world :phc nil))
      (redemption-token! world)
      (let ((outcomes (redemption-at-once
                       world (list (list (redemption-text) "a first password~~~")
                                   (list (redemption-text) "a second password~~~")))))
        (is = 1 (count '(t) outcomes :test #'equal) "~S" outcomes)
        (is = 1 (count '(nil) outcomes :test #'equal) "~S" outcomes)
        (is = (if password? 2 1) (second (world-credential-row world)))
        (is = 1 (length (store-audit-rows (world-connection world))))
        (is = 1 (length (world-events world)))
        ;; the password that stands is the winner's
        (is eq :signed-in
            (sign-in-outcome
             (lambda ()
               (world-attempt! world "hana" (if (first (first outcomes))
                                                "a first password~~~"
                                                "a second password~~~")))))))))

(defun redemption-issue! (world)
  "A newer setup token for Hana, on the test's own connection."
  (setup-issue! (world-connection world) (koseki-verifier-keys (world-service world))
                :number 2 :ttl-ms 86400000))

(define-test a-newer-token-and-the-redemption-of-the-older-one-do-not-both-stand
  ;; PST-04 against PST-02, both orders. WATCHED: the revocation not asked again; the older token
  ;; not revoked by the issue; the token not consumed
  (with-sign-in-world (world)
    (world-account! world)
    (redemption-token! world)
    (is eq nil (redemption-outcome
                world :around (lambda (next)
                                (sessions-interposed (lambda () (redemption-issue! world)) next))))
    (is equal (list nil +store-now+)
        (cddr (store-setup-token-times (world-connection world))))
    ;; the newer one is good
    (is eq t (redemption-outcome
              world :text (credential-text (store-token-credential :setup-token
                                                                   (invariant-uuid 2))))))
  (with-sign-in-world (world)
    (world-account! world)
    (redemption-token! world)
    (is eq t (redemption-outcome world))
    (true (typep (redemption-issue! world) 'setup-token))
    ;; consumed, and not revoked too
    (is equal (list +store-now+ nil)
        (cddr (store-setup-token-times (world-connection world))))))

(define-test a-reset-and-a-password-change-at-once-leave-one-new-password
  ;; the model, "Password change versus another password change or reset", both orders. WATCHED: the
  ;; version not asked again
  (with-sign-in-world (world)
    (world-account! world)
    (change-sessions-of-hana! world)
    (redemption-token! world)
    (is eq nil (redemption-outcome
                world :around (lambda (next)
                                (sessions-interposed
                                 (lambda ()
                                   (is eq :changed (change-attempt! world (invariant-uuid 1))))
                                 next))))
    (is equal '(nil nil) (cddr (store-setup-token-times (world-connection world))))
    (is eq t (redemption-outcome world)))
  (with-sign-in-world (world)
    (world-account! world)
    (change-sessions-of-hana! world)
    (redemption-token! world)
    (is eq :unauthorized
        (sessions-interposed (lambda () (is eq t (redemption-outcome world)))
                             (lambda () (change-attempt! world (invariant-uuid 1)))))
    (is eq :signed-in
        (sign-in-outcome (lambda () (world-attempt! world "hana" *redemption-new-password*))))))

;;; The connection and the slot

(define-test no-connection-is-held-while-a-redemption-hashes-in-one-slot
  ;; WATCHED: a connection leased over the hash
  (let ((pool nil)
        (reads '()))
    (with-sign-in-world (world :slice '(:pool-size 1 :checkout-timeout-ms 50)
                               :before (lambda (call)
                                         (when pool
                                           (push (cons call
                                                       (with-pooled-connection (connection pool)
                                                         (query-value connection "SELECT 1")))
                                                 reads))))
      (world-account! world)
      (redemption-token! world)
      (setf pool (koseki-pool (world-service world)))
      (multiple-value-bind (slots outcome)
          (setup-times-called 'call-with-hash-slot (lambda () (redemption-outcome world)))
        (is eq t outcome)
        (is = 1 slots))
      (is equal '((:hash . 1)) reads))))

;;; The secrets

(define-test a-redemption-shows-no-argument-in-the-wrong-place-and-wipes-the-password
  ;; WATCHED: CHECK-TYPE of the text of the token; the password left unwiped
  (with-sign-in-world (world)
    (world-account! world)
    (redemption-token! world)
    (let* ((service (world-service world))
           (budget (koseki-attempt-budget service))
           (made '()))
      (flet ((redeem-with! (&key (service service)
                              (ticket (reserve-attempt! budget +sign-in-address+))
                              (text (redemption-text))
                              (password (first (push (make-password *store-password*) made)))
                              (request-id +store-request-id+))
               (redeem-setup-token! service ticket text password request-id)))
        (redaction-each (redeem-with! :service m) (redeem-with! :ticket m) (redeem-with! :text w)
                        (redeem-with! :password m) (redeem-with! :request-id m)))
      (is = 4 (length made))
      (true (every #'change-wiped? made))
      ;; the unit of the call without a service is held, since no budget was named
      (is = 99 (attempts-room! budget +sign-in-address+))
      (is equal '() (world-calls world))
      (is equal '(nil nil) (cddr (store-setup-token-times (world-connection world)))))))

(define-test nothing-a-redemption-leaves-behind-holds-a-secret
  ;; ADR 0012 AC 9. WATCHED: the text of the token in the event of a failure
  (with-sign-in-world (world)
    (world-account! world)
    (change-sessions-of-hana! world)
    (redemption-token! world)
    (let ((search (make-canary-search
                   (list* (make-canary "new-password" *redemption-new-password*)
                          (make-canary "redeemed-text" (redemption-text))
                          (koseki-canaries))
                   :request-bodies (list (redemption-body (redemption-text)
                                                          *redemption-new-password*)))))
      (is eq nil (redemption-outcome world :text (redemption-text :session)))
      (dolist (failing (list (lambda (next) (sign-in-aborting 'append-audit-event! next))
                             #'sign-in-uncommitted
                             (lambda (next)
                               (execute! (world-connection world) "CREATE TRIGGER no_row BEFORE UPDATE ON password_credentials BEGIN SELECT RAISE(ABORT, 'no'); END")
                               (funcall next))))
        (let ((condition (handler-case
                             (funcall failing
                                      (lambda ()
                                        (redemption-attempt! world (redemption-text)
                                                             *redemption-new-password*)))
                           (error (condition) condition))))
          (true (typep condition 'error))
          (is equal '() (search-condition search condition))
          (dolist (phc (alexandria:hash-table-keys (fake-argon2-hashes (world-fake world))))
            (false (search phc (princ-to-string condition))))))
      (execute! (world-connection world) "DROP TRIGGER no_row")
      (is eq t (redemption-outcome world))
      (is eq nil (redemption-outcome world))
      (is = 2 (length (world-events world)))
      (is equal '() (search-log search (world-recorder world)))
      (close-connection! (world-connection world))
      (true (store-log-held? (world-path world)))
      (is equal '() (search-database search (world-path world))))))

;;; The validator of the route

(defun redemption-judged (service text)
  "What the validator of SERVICE makes of the body TEXT: its value, or the code of the refusal and
each issue as (CODE POINTER)."
  (multiple-value-bind (outcome value)
      (funcall (redemption-validator service) nil nil (parse-json (utf-8 text)))
    (if (eq :pass outcome)
        value
        (cons (konbini.lib.http:refusal-code value)
              (mapcar (lambda (issue)
                        (false (search "canary" (konbini.lib.http:issue-detail issue)))
                        (list (konbini.lib.http:issue-code issue)
                              (konbini.lib.http:issue-pointer issue)))
                      (konbini.lib.http:refusal-issues value))))))

(define-test a-body-that-is-no-redemption-is-refused-member-by-member
  ;; ADR 0014, "Password length"; PST-03. WATCHED: the policy not asked
  (with-sign-in-world (world)
    (let ((service (world-service world)))
      (flet ((text (count) (make-string count :initial-element #\x))
             (accents (count)
               (with-output-to-string (out)
                 (dotimes (index count) (format out "e~C" (code-char #x301))))))
        (dolist (row (list (list "[]" '("validation_error" ("not_an_object" "")))
                           (list "{}" '("validation_error" ("required" "/token")
                                        ("required" "/new_password")))
                           (list "{\"token\":null,\"new_password\":[\"canary\"]}"
                                 '("validation_error" ("not_a_string" "/token")
                                   ("not_a_string" "/new_password")))
                           (list (format nil "{\"token\":\"x\",\"new_password\":\"~A\",\"login_name\":\"hana\"}"
                                         (text 20))
                                 '("validation_error" ("unknown_member" "/login_name")))
                           (list (redemption-body "x" (text 14))
                                 '("validation_error" ("out_of_range" "/new_password")))
                           (list (redemption-body "x" (text 257))
                                 '("validation_error" ("out_of_range" "/new_password")))
                           (list (redemption-body "x" (accents 14))
                                 '("validation_error" ("out_of_range" "/new_password")))
                           (list (redemption-body "x" (string-upcase *blocklist-line*))
                                 '("validation_error" ("password_blocked" "/new_password")))))
          (is equal (second row) (redemption-judged service (first row)) "~A" (first row)))
        ;; both pass as the strings they were, whatever the token is
        (dolist (token (list "" "x" (text 5000) (redemption-text)))
          (dolist (new (list (text 15) (text 256) (accents 15)))
            (is equal (list token new)
                (redemption-judged service (redemption-body token new)))))))))

(define-test the-two-cases-of-cherokee-are-one-blocked-password-of-a-redemption
  ;; WATCHED: the policy not asked
  (flet ((letters (first)
           (map 'string #'code-char (alexandria:iota 16 :start first))))
    ;; U+13A0 and U+AB70 begin the capitals and their small letters
    (let ((capitals (letters #x13A0))
          (small (letters #xAB70)))
      (dolist (line (list capitals small))
        (with-sign-in-world (world :slice (list :settings
                                                (list (cons "password-blocklist-ref"
                                                            (secret line)))))
          (dolist (new (list capitals small))
            (is equal '("validation_error" ("password_blocked" "/new_password"))
                (redemption-judged (world-service world) (redemption-body "x" new)))))))))

(define-test the-password-that-the-validator-of-a-redemption-makes-is-wiped
  ;; WATCHED: the policy not asked, so that none is made
  (with-sign-in-world (world)
    (dolist (new (list "canary~~~short" *blocklist-line* *store-password*))
      (let ((made (sign-in-made 'make-password
                                (lambda ()
                                  (redemption-judged (world-service world)
                                                     (redemption-body "x" new))))))
        (is = 1 (length made))
        (true (every #'change-wiped? made))))))

;;; The admission

(define-test a-redemption-is-admitted-against-the-client-alone
  ;; ADR 0014 AC 28: "Failed redemptions count only against the per-client budget"; "names no ...
  ;; token, is refused before admission and reserves nothing". WATCHED: a login name given to the
  ;; budget; the unit reserved before the member is looked at
  (with-sign-in-world (world :slice '(:settings (("auth.max-failures-per-client" . 10))))
    (let* ((service (world-service world))
           (budget (koseki-attempt-budget service)))
      (flet ((admit (text)
               (multiple-value-bind (outcome value)
                   (admit-redemption! service (parse-json (utf-8 text)) +sign-in-address+)
                 (if (eq :pass outcome)
                     (progn (true (settle-attempt! budget value :failed)) :pass)
                     (list (konbini.lib.http:refusal-code value)
                           (konbini.lib.http:refusal-retry-after value))))))
        (dolist (text '("[]" "7" "null" "{}" "{\"new_password\":\"x\"}" "{\"token\":null}"
                        "{\"token\":7}" "{\"token\":[\"x\"]}"))
          (is equal '("malformed_request" nil) (admit text) "~A" text)
          (is = 0 (tracked-entry-count budget) "~A" text))
        ;; a text that is no credential, and nothing of the password, is for later stages
        (is eq :pass (admit "{\"token\":\"\"}"))
        (is = 1 (tracked-entry-count budget))
        (dotimes (index 9) (is eq :pass (admit "{\"token\":\"x\",\"more\":1}")))
        (is = 1 (tracked-entry-count budget))
        (is equal '("rate_limited" 900) (admit "{\"token\":\"x\"}"))
        ;; at the limit a body that names no token is still told so
        (is equal '("malformed_request" nil) (admit "{}"))
        (is = 10 (attempts-room! budget "198.51.100.1"))))))
