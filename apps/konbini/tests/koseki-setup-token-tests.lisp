(in-package #:konbini.app.tests)

;;;; Issuing and redeeming setup tokens over HTTP (WP28):
;;;; services/koseki/src/http/setup-token-routes.lisp. The helpers are prefixed KSU-; those with
;;;; KS-, KSS- and KSI- are of koseki-support.lisp, koseki-session-tests.lisp and
;;;; koseki-sign-in-tests.lisp.

(defun ksu-call (function)
  "KSI-CALL with Hana an administrator who is signed in and Ren an account without a password.
FUNCTION gets the application, the port, the path of the database and the headers of Hana's
session."
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore events hasher))
     (kss-execute! path "INSERT INTO account_permissions VALUES (?, 'admin')" +ks-subject+)
     (ksi-add-account! path +ksi-ren+ "ren")
     (funcall function application port path (ks-session-headers port "hana")))))

(defun ksu-issue (port headers &optional (subject +ksi-ren+))
  (ks-request port :post (format nil "/api/v1/admin/accounts/subjects/~A/password-setups" subject)
              :headers headers))

(define-test a-repeated-issue-with-one-key-is-not-replayable-and-shows-no-secret
  ;; The starting test of WP28. ADR 0014 AC 47; ADR 0012 AC 10; FL-KOS-SECRET-01. WATCHED: the body
  ;; of the 201 stored in the record, by STORED-ANSWER in the place of NOT-REPLAYABLE-RESPONSE
  (ksu-call
   (lambda (application port path session)
     (declare (ignore application))
     (multiple-value-bind (status headers body) (ksu-issue port (ks-keyed "one" session))
       (is eql 201 status)
       (when (eql 201 status)
         (is eq nil (ksi-header headers "location"))
         (let ((text (ksi-member body "token"))
               (id (ksi-member body "id")))
           (multiple-value-bind (status headers body) (ksu-issue port (ks-keyed "one" session))
             (declare (ignore headers))
             (is eql 409 status)
             (is equal "credential_secret_not_replayable" (ksi-member body "code"))
             (is equal id (konbini.lib.json:json-object-get (ksi-member body "credential") "id"))
             (false (search text body)))
           (is = 1 (ksi-count path "password_setup_tokens"))
           (true (ks-database-holds? path id))
           (false (ks-database-holds? path text))
           ;; the secret alone, without its prefix and its identifier
           (false (ks-database-holds? path (subseq text (- (length text) 43))))))))))

;;; What the other tests here are made of

(alexandria:define-constant +ksu-redemption+ "/api/v1/accounts/password-setups/redemption"
  :test #'string=)

(defparameter *ksu-new-password* "canary~~~new-password~~~")

(defun ksu-redemption-body (text new)
  (format nil "{\"token\":\"~A\",\"new_password\":\"~A\"}" text new))

(defun ksu-redeem (port text &key (new *ksu-new-password*) headers)
  "The status, the headers and the body of one redemption."
  (ks-request port :post +ksu-redemption+ :headers headers :body (ksu-redemption-body text new)))

(defun ksu-text (port admin &optional (subject +ksi-ren+))
  "The text of a new setup token of SUBJECT."
  (multiple-value-bind (status headers body) (ksu-issue port admin subject)
    (declare (ignore headers))
    (is eql 201 status)
    (ksi-member body "token")))

(defun ksu-call-hashing (function &optional pairs)
  "KSU-CALL with PAIRS of the configuration. FUNCTION gets the application, the port, the reader of
the events, the path, Hana's headers and a function of no arguments that answers how many passwords
were hashed."
  (ksi-call
   (lambda (application port events path hasher)
     (kss-execute! path "INSERT INTO account_permissions VALUES (?, 'admin')" +ks-subject+)
     (ksi-add-account! path +ksi-ren+ "ren")
     (funcall function application port events path (ks-session-headers port "hana")
              (lambda () (hash-table-count (ksi-hasher-hashes hasher)))))
   pairs))

(defun ksu-call-failing (name after? function)
  "The values of FUNCTION while the function NAME signals OPERATION-ABORTED, in its place or, when
AFTER?, once it has done its work."
  (sb-int:encapsulate name 'ksu-failing
                      (lambda (next &rest arguments)
                        (when after? (apply next arguments))
                        (error 'konbini.lib.lifecycle:operation-aborted)))
  (unwind-protect (funcall function)
    (sb-int:unencapsulate name 'ksu-failing)))

;;; Redemption

(define-test every-failed-redemption-has-the-same-answer-and-hashes-nothing
  ;; ADR 0014 AC 6; PST-03. WATCHED: the hash made before the token is looked for; the revocation,
  ;; the state and the revision each not asked
  (ksu-call-hashing
   (lambda (application port events path admin hashed)
     (declare (ignore application))
     (let ((before (funcall hashed))
           (superseded (ksu-text port admin))
           (good (ksu-text port admin)))
       (flet ((refused (text)
                (multiple-value-call #'ksi-comparable (ksu-redeem port text)))
              (set! (statement) (kss-execute! path statement)))
         (let ((unknown (refused (kss-another-text :setup-token 3 +ks-nobody+))))
           (is eql 401 (first unknown))
           (is equal nil (ksi-header (second unknown) "set-cookie"))
           (flet ((same! (what text) (is equal unknown (refused text) "~A" what)))
             (same! "no text" "")
             (same! "no credential" "konbini_setup_x")
             (same! "a long text" (make-string 5000 :initial-element #\x))
             (same! "another kind" (kss-another-text :api-token 3))
             (same! "another secret" (kss-another-text :setup-token 3 (subseq good 14 50)))
             (same! "superseded" superseded)
             (dolist (row '(("expired" "UPDATE password_setup_tokens SET issued_at_ms = 1, expires_at_ms = 2"
                             "UPDATE password_setup_tokens SET expires_at_ms = 9000000000000")
                            ("consumed" "UPDATE password_setup_tokens SET consumed_at_ms = 1 WHERE revoked_at_ms IS NULL"
                             "UPDATE password_setup_tokens SET consumed_at_ms = NULL")
                            ("an unaccepted generation"
                             "UPDATE password_setup_tokens SET generation = 't0'"
                             "UPDATE password_setup_tokens SET generation = 't1'")
                            ("disabled" "UPDATE accounts SET state = 'disabled' WHERE login_name = 'ren'"
                             "UPDATE accounts SET state = 'active'")
                            ("being deleted"
                             "UPDATE accounts SET state = 'deletion-pending' WHERE login_name = 'ren'"
                             "UPDATE accounts SET state = 'active'")))
               (destructuring-bind (what spoil mend) row
                 (set! spoil)
                 (same! what good)
                 (set! mend)))
             (is = before (funcall hashed))
             ;; renamed while the password was hashed: the one that costs a hash
             (kso-call-before 'konbini.lib.sqlite:call-with-write-transaction
                              (lambda ()
                                (set! "UPDATE accounts SET revision = revision + 1"))
                              (lambda () (same! "stale" good)))
             (is = (1+ before) (funcall hashed)))
           ;; and it was good all the time, once
           (is eql 204 (ksu-redeem port good))
           (is equal unknown (refused good)))
         (let ((failed (bz-events-of events "password_setup_failed")))
           (is = 14 (length failed))
           (dolist (event failed)
             (is eq :warn (first event))
             (true (stringp (kss-event-id event)) "~S" event))))))))

(define-test a-refused-password-leaves-the-token-good-and-counts-nothing
  ;; ADR 0014 AC 5; the second watched failure of WP28. WATCHED: the token consumed before the
  ;; policy is judged; the unit of a 422 kept
  (ksu-call-hashing
   (lambda (application port events path admin hashed)
     (let ((text (ksu-text port admin))
           (before (funcall hashed)))
       ;; more of them than the client's budget holds failures
       (dotimes (turn 6)
         (dolist (row '(("short" "out_of_range") ("CANARY~~~blocklisted~~~" "password_blocked")))
           (multiple-value-bind (status headers body) (ksu-redeem port text :new (first row))
             (declare (ignore headers))
             (is eql 422 status)
             (true (search (second row) body))
             (false (search (first row) body)))))
       (is = 0 (konbini.service.koseki:tracked-entry-count
                (konbini.service.koseki:koseki-attempt-budget
                 (spine-service application "koseki"))))
       (is equal '() (bz-events-of events "password_setup_failed"))
       (is = before (funcall hashed))
       (is equal '((nil)) (ks-rows path "SELECT consumed_at_ms FROM password_setup_tokens"))
       (is eql 401 (ks-sign-in port "ren" *ksu-new-password*))
       (is eql 204 (ksu-redeem port text))
       (is eql 201 (ks-sign-in port "ren" *ksu-new-password*))))
   '(("koseki.auth.max-failures-per-client" . "10"))))

(define-test a-redemption-signs-everyone-out-and-nobody-in
  ;; ADR 0014, "Public API", AC 5 and AC 48; ADR 0012 AC 7 and AC 11. WATCHED: no Cache-Control; the
  ;; API tokens revoked; the sessions ended by the issue
  (ksu-call-hashing
   (lambda (application port events path admin hashed)
     (declare (ignore events hashed))
     (kss-execute! path "INSERT INTO password_credentials (subject, phc, version) VALUES (?, ?, 1)"
                   +ksi-ren+ (ksi-hash application))
     (ks-add-api-token! application path :subject +ksi-ren+ :permissions '("admin"))
     (let ((ren (ks-session-headers port "ren"))
           (text (ksu-text port admin)))
       ;; the issue changed nothing: the old password and its session work
       (is eql 201 (ks-sign-in port "ren" *ks-password*))
       (is eql 200 (ks-request port :get +kso-current+ :headers ren))
       ;; a key, a cookie that is no session and a bearer that is no token are not looked at
       (multiple-value-bind (status headers body)
           (ksu-redeem port text :headers (list (cons "Idempotency-Key" "one")
                                                (cons "Cookie" "__Host-konbini_session=x")
                                                (cons "Authorization" "Bearer x")
                                                (ct-origin)))
         (is eql 204 status)
         (is equal "" body)
         (is equal "no-store" (ksi-header headers "cache-control"))
         (is equal nil (ksi-header headers "set-cookie")))
       (is eql 401 (ks-request port :get +kso-current+ :headers ren))
       (is eql 200 (ks-request port :get +kso-current+ :headers admin))
       (is eql 401 (ks-sign-in port "ren" *ks-password*))
       (is eql 201 (ks-sign-in port "ren" *ksu-new-password*))
       (is equal '((nil)) (ks-rows path "SELECT revoked_at_ms FROM api_tokens"))
       (is = 0 (ksi-count path "idempotency_records"))
       ;; a retry finds the token consumed
       (is eql 401 (ksu-redeem port text :headers (list (cons "Idempotency-Key" "one"))))))))

(define-test failed-redemptions-count-for-the-client-and-for-no-name
  ;; ADR 0014 AC 28 and AC 31. WATCHED: the unit refunded; a login name given to the budget; the
  ;; hash made first
  (ksu-call-hashing
   (lambda (application port events path admin hashed)
     (declare (ignore events))
     (let ((budget (konbini.service.koseki:koseki-attempt-budget
                    (spine-service application "koseki")))
           (text (ksu-text port admin))
           (before (funcall hashed)))
       (is eql 400 (ks-request port :post +ksu-redemption+ :body "{\"new_password\":\"x\"}"))
       (is = 0 (konbini.service.koseki:tracked-entry-count budget))
       (dotimes (index 10) (is eql 401 (ksu-redeem port "x")))
       (is = 1 (konbini.service.koseki:tracked-entry-count budget))
       (multiple-value-bind (status headers body) (ksu-redeem port text)
         (is eql 429 status)
         (is equal "rate_limited" (ksi-member body "code"))
         (true (<= 1 (parse-integer (ksi-header headers "retry-after")) 900)))
       (is = before (funcall hashed))
       (is equal '((nil)) (ks-rows path "SELECT consumed_at_ms FROM password_setup_tokens"))))
   '(("koseki.auth.max-failures-per-client" . "10"))))

(define-test a-redemption-that-cannot-be-made-now-is-503-or-500-and-counts-nothing
  ;; the settlement table of ADR 0014. WATCHED: no Retry-After without a slot; a unit reserved twice
  (ksu-call-hashing
   (lambda (application port events path admin hashed)
     (declare (ignore hashed))
     (kss-shorten! application)
     (let ((text (ksu-text port admin))
           (service (spine-service application "koseki")))
       (flet ((refused! (expected code retry-after)
                ;; more of them than the budget holds failures, all together
                (dotimes (index 4)
                  (multiple-value-bind (status headers body) (ksu-redeem port text)
                    (is eql expected status)
                    (is equal code (ksi-member body "code"))
                    (is equal retry-after (ksi-header headers "retry-after"))))))
         (konbini.service.koseki:with-hash-slot
             (slot (konbini.service.koseki:koseki-password-hasher service))
           (true slot)
           (refused! 503 "service_unavailable" "1"))
         (bz-call-holding-write! path (lambda () (refused! 503 "service_unavailable" nil)))
         (kss-execute! path "CREATE TRIGGER no_row BEFORE INSERT ON password_credentials BEGIN SELECT RAISE(ABORT, 'no'); END")
         (refused! 500 "internal_error" nil)
         (kss-execute! path "DROP TRIGGER no_row"))
       (is equal '() (bz-events-of events "password_setup_failed"))
       (is = 0 (konbini.service.koseki:tracked-entry-count
                (konbini.service.koseki:koseki-attempt-budget service)))
       (is eql 204 (ksu-redeem port text))))
   '(("koseki.auth.max-failures-per-client" . "10")
     ("koseki.auth.max-concurrent-hashes" . "1")
     ("koseki.auth.hash-wait-ms" . "100"))))

(define-test of-two-redemptions-over-http-at-once-one-is-204
  ;; both have hashed before either writes. WATCHED: neither the token nor the password asked again
  ;; in the transaction
  (ksu-call-hashing
   (lambda (application port events path admin hashed)
     (declare (ignore application events hashed))
     (let ((text (ksu-text port admin)))
       (is equal '(204 401)
           (sort (ksu-at-once 'konbini.lib.sqlite:call-with-write-transaction
                              (list (lambda () (values (ksu-redeem port text)))
                                    (lambda () (values (ksu-redeem port text)))))
                 #'<))
       (is = 1 (ksi-query path "SELECT count(*) FROM audit_events WHERE kind = 'password_changed'"))))
   '(("koseki.auth.max-concurrent-hashes" . "2"))))

(defun ksu-at-once (name functions)
  "What FUNCTIONS answer, each on a thread of its own and held at its first call of the function NAME
until all have arrived there."
  (let ((arrived (sb-thread:make-semaphore))
        (release (sb-thread:make-semaphore)))
    (sb-int:encapsulate name 'ksu-barrier
                        (lambda (next &rest arguments)
                          (sb-thread:signal-semaphore arrived)
                          (ksi-reached? release)
                          (apply next arguments)))
    (unwind-protect
         (let ((threads (mapcar (lambda (function) (dp-safe-thread function "setup at once"))
                                functions)))
           (true (ksi-reached? arrived (length functions)))
           ;; for later calls too
           (sb-thread:signal-semaphore release 100)
           (mapcar #'sb-thread:join-thread threads))
      (sb-int:unencapsulate name 'ksu-barrier))))

;;; The issue

(define-test a-setup-token-is-issued-by-the-session-of-an-administrator-alone
  ;; ADR 0014, "Operations that require a session" and "Administration API"; AC 1. WATCHED:
  ;; :PRINCIPAL :SESSION left out of the manifest, with a bearer in the document
  (ks-call-with-application
   (lambda (application port events path)
     (declare (ignore application events))
     (ksi-add-account! path +ksi-ren+ "ren")
     (is eql 403 (ksu-issue port (ks-token-headers +ks-subject+ :admin? t)))
     (is eql 401 (ksu-issue port '()))
     (is = 0 (ksi-count path "password_setup_tokens")))
   nil #'st-authenticate)
  (ksu-call
   (lambda (application port path admin)
     (kss-execute! path "INSERT INTO password_credentials (subject, phc, version) VALUES (?, ?, 1)"
                   +ksi-ren+ (ksi-hash application))
     (let ((ren (ks-session-headers port "ren"))
           (subject "{\"login_name\":\"yui\",\"display_name\":\"Yui\",\"permissions\":[]}"))
       (is eql 403 (ksu-issue port ren))
       ;; nor does whoever is not signed in, or is no administrator, make an account
       (is eql 401 (ks-request port :post "/api/v1/admin/accounts/subjects" :body subject))
       (is eql 403 (ks-request port :post "/api/v1/admin/accounts/subjects" :headers ren
                                    :body subject)))
     (is = 2 (ksi-count path "accounts"))
     (is = 0 (ksi-count path "password_setup_tokens"))
     (is eql 201 (ksu-issue port admin)))))

(define-test an-issue-that-is-refused-leaves-no-token-no-event-and-no-record
  ;; ADR 0014: "not active is 409 conflict"; ADR 0003: no refused request leaves a record. WATCHED:
  ;; the 409 stored for the key; not_found for conflict; the identifier in the path not judged
  (ksu-call
   (lambda (application port path admin)
     (declare (ignore application))
     (flet ((refused! (expected code subject)
              (multiple-value-bind (status headers body)
                  (ksu-issue port (ks-keyed "one" admin) subject)
                (declare (ignore headers))
                (is eql expected status)
                (is equal code (ksi-member body "code")))))
       (refused! 422 "validation_error" "x")
       (refused! 422 "validation_error" (string-upcase +ksi-ren+))
       (refused! 404 "not_found" +ks-nobody+)
       (dolist (state '("disabled" "deletion-pending"))
         (kss-execute! path "UPDATE accounts SET state = ? WHERE subject = ?" state +ksi-ren+)
         (refused! 409 "conflict" +ksi-ren+)))
     (is = 0 (ksi-count path "password_setup_tokens"))
     (is = 0 (ksi-count path "idempotency_records"))
     (is equal '("session_issued") (kso-kinds path))
     ;; the same key is good once the account is
     (kss-execute! path "UPDATE accounts SET state = 'active'")
     (is eql 201 (ksu-issue port (ks-keyed "one" admin))))))

(define-test an-issue-says-what-it-made-and-who-asked-for-it
  ;; ADR 0012 AC 5; ADR 0003: without a key there is no record. WATCHED: the account as the actor; a
  ;; lifetime one second longer; the subject in the body
  (ksu-call
   (lambda (application port path admin)
     (declare (ignore application))
     (multiple-value-bind (status headers body) (ksu-issue port admin)
       (is eql 201 status)
       (is equal "private, no-store" (ksi-header headers "cache-control"))
       (is equal nil (ksi-header headers "location"))
       (is equal nil (ksi-header headers "etag"))
       (is equal '("id" "token" "created_at" "expires_at" "key_generation")
           (mapcar #'car (konbini.lib.json:json-object-members
                          (konbini.lib.json:parse-json
                           (sb-ext:string-to-octets body :external-format :utf-8)))))
       (is equal "t1" (ksi-member body "key_generation"))
       (is equal '((86400000))
           (ks-rows path "SELECT expires_at_ms - issued_at_ms FROM password_setup_tokens"))
       (is equal (list (list "setup_token_issued" +ksi-ren+ (ksi-member body "id") +ks-subject+))
           (ks-rows path "SELECT kind, subject, resource, actor FROM audit_events WHERE kind <> 'session_issued'")))
     ;; again, without a key: a second token, and the first is over
     (is eql 201 (ksu-issue port admin))
     (is = 2 (ksi-count path "password_setup_tokens"))
     (is = 1 (ksi-query path "SELECT count(*) FROM password_setup_tokens WHERE revoked_at_ms IS NULL"))
     (is = 0 (ksi-count path "idempotency_records")))))

(define-test an-issue-and-its-record-commit-together-or-not-at-all
  ;; ADR 0003; FL-KOS-SECRET-01. WATCHED: the condition of STORE-RESPONSE! handled
  (ksu-call
   (lambda (application port path admin)
     (declare (ignore application))
     (let ((before (kso-stored path)))
       (dolist (after? '(nil t))
         (ksu-call-failing 'konbini.lib.idempotency:store-response! after?
                           (lambda ()
                             (is eql 500 (ksu-issue port (ks-keyed "one" admin)))))
         (is = 0 (ksi-count path "password_setup_tokens"))
         (is equalp before (kso-stored path))))
     (is eql 201 (ksu-issue port (ks-keyed "one" admin))))))

(define-test the-record-of-a-setup-token-is-about-the-account-that-its-path-names
  ;; The record names the account in its path, so the finalization of that account's deletion has
  ;; to find it (decision 26). WATCHED: no row written
  (ksu-call
   (lambda (application port path admin)
     (declare (ignore application))
     (let ((before (kso-stored path)))
       (kss-execute! path "CREATE TRIGGER no_row BEFORE INSERT ON idempotency_record_subjects BEGIN SELECT RAISE(ABORT, 'no'); END")
       (is eql 500 (ksu-issue port (ks-keyed "one" admin)))
       (is = 0 (ksi-count path "password_setup_tokens"))
       (is = 0 (ksi-count path "idempotency_records"))
       (is equalp before (kso-stored path))
       (kss-execute! path "DROP TRIGGER no_row"))
     (is eql 201 (ksu-issue port (ks-keyed "one" admin)))
     (is equal (list (list +ksi-ren+ +ks-subject+ "accounts.createPasswordSetup" "one"))
         (ks-rows path "SELECT about_subject, subject, operation, idempotency_key FROM idempotency_record_subjects")))))

(define-test of-two-first-uses-of-one-key-one-issues-a-token
  ;; the model: "one commits, the other replays its stored response". Both have passed the gate
  ;; before either writes. WATCHED: what the second look found not answered
  (ksu-call
   (lambda (application port path admin)
     (declare (ignore application))
     (flet ((issue () (values (ksu-issue port (ks-keyed "one" admin)))))
       (is equal '(201 409)
           (sort (ksu-at-once 'konbini.service.koseki:call-with-keyed-transaction
                              (list #'issue #'issue))
                 #'<)))
     (is = 1 (ksi-count path "password_setup_tokens"))
     (is = 1 (ksi-count path "idempotency_records")))))

;;; The secrets

(define-test the-credential-of-an-issue-is-wiped-however-it-ends
  ;; WATCHED: left unwiped
  (ksu-call
   (lambda (application port path admin)
     (declare (ignore application path))
     (flet ((wiped! (expected function)
              (let ((made (kso-call-made 'konbini.service.koseki:new-credential
                                         (lambda () (is eql expected (funcall function))))))
                (is = 1 (length made))
                (dolist (credential made)
                  (true (kso-wiped? (lambda ()
                                      (konbini.service.koseki:credential-text credential))))))))
       (wiped! 201 (lambda () (values (ksu-issue port admin))))
       (wiped! 404 (lambda () (values (ksu-issue port admin +ks-nobody+))))
       (wiped! 500 (lambda ()
                     (ksu-call-failing 'konbini.service.koseki:issue-setup-token! t
                                       (lambda () (values (ksu-issue port admin))))))
       (wiped! 500 (lambda ()
                     (ksu-call-failing 'konbini.service.koseki.http:issued-setup-token-body t
                                       (lambda () (values (ksu-issue port admin))))))))))

(define-test nothing-of-a-setup-token-shows-or-keeps-a-secret
  ;; ADR 0012 AC 9 and AC 11; FL-KOS-SECRET-01. WATCHED: the text of the token in the event of a
  ;; failure; the body of the 201 stored
  (ksu-call-hashing
   (lambda (application port events path admin hashed)
     (declare (ignore application hashed))
     (multiple-value-bind (status headers body) (ksu-issue port (ks-keyed "one" admin))
       (is eql 201 status)
       (let* ((text (ksi-member body "token"))
              (secret (subseq text (- (length text) 43)))
              (answers (mapcar (lambda (function) (multiple-value-list (funcall function)))
                               (list (lambda () (ksu-issue port (ks-keyed "one" admin)))
                                     (lambda () (ksu-redeem port text :new "canary~~~short"))
                                     (lambda () (ksu-redeem port (concatenate 'string text "x")))
                                     (lambda ()
                                       (ks-request port :post +ksu-redemption+
                                                        :body (format nil "{\"token\":\"~A\",\"new_password\":[\"~:*~A\"]}"
                                                                      text)))
                                     (lambda () (ksu-redeem port text))
                                     (lambda () (ksu-redeem port text))))))
         (is equal '(409 422 401 422 204 401) (mapcar #'first answers))
         ;; the one answer that shows it holds it once
         (false (st-holds? headers secret))
         (is = (search secret body) (search secret body :from-end t))
         (dolist (sought (list secret "canary~~~"))
           (false (st-holds? answers sought))
           (false (st-holds? (funcall events) sought))
           (false (st-holds? (kso-stored path) sought))
           (false (ks-database-holds? path sought)))
         ;; one record, of the issue; and no digest of a redemption's body
         (is = 1 (ksi-count path "idempotency_records")))))))

;;; The document

(define-test every-documented-answer-of-the-setup-tokens-is-given-and-no-other
  ;; ADR 0008, "coverage gate". WATCHED: the 204 without its Cache-Control; not_found for conflict
  (let* ((recorder nil)
         (issue "accounts.createPasswordSetup")
         (redeem "accounts.redeemPasswordSetup")
         (target (format nil "/api/v1/admin/accounts/subjects/~A/password-setups" +ksi-ren+))
         (operations (list (list :post target issue)))
         (pointers '("/paths/~1api~1v1~1accounts~1password-setups~1redemption/post"
                     "/paths/~1api~1v1~1admin~1accounts~1subjects~1{subject_id}~1password-setups/post")))
    (ksi-call
     (lambda (application port events path hasher)
       (declare (ignore events hasher))
       (setf recorder (make-ct-recorder :document (ct-document port)))
       (kss-execute! path "INSERT INTO account_permissions VALUES (?, 'admin')" +ks-subject+)
       (ksi-add-account! path +ksi-ren+ "ren")
       (let ((admin (ks-session-headers port "hana"))
             (service (spine-service application "koseki")))
         (flet ((check! (target status id headers &optional body)
                  (ct-check! recorder port :post target status id :headers headers :body body))
                (sent (&rest headers) (apply #'ct-post-headers headers)))
           (kso-refusals! recorder application port operations admin)
           (check! target 201 issue (ks-keyed "one" admin))
           (check! target 409 issue (ks-keyed "one" admin))
           (check! (ksu-target-of target +ks-nobody+) 404 issue admin)
           (kss-execute! path "UPDATE accounts SET state = 'disabled' WHERE subject = ?" +ksi-ren+)
           (check! target 409 issue admin)
           (kss-execute! path "UPDATE accounts SET state = 'active'")
           (let* ((text (ksu-text port admin))
                  (good (ksu-redemption-body text *ksu-new-password*))
                  (bad (ksu-redemption-body "x" *ksu-new-password*)))
             (check! +ksu-redemption+ 400 redeem (sent) "{")
             (check! +ksu-redemption+ 400 redeem (sent) "{}")
             (check! +ksu-redemption+ 403 redeem (sent (cons "Origin" "https://evil.example")) good)
             (check! +ksu-redemption+ 406 redeem (sent (cons "Accept" "text/html")) good)
             (check! +ksu-redemption+ 413 redeem (sent (cons "Content-Length" "99999999")))
             (check! +ksu-redemption+ 415 redeem (list (cons "Content-Type" "text/plain")) "hello")
             (check! +ksu-redemption+ 422 redeem (sent) (ksu-redemption-body text ""))
             (check! +ksu-redemption+ 500 redeem (sent (cons +ct-server-status-header+ "1")) good)
             (konbini.service.koseki:with-hash-slot
                 (slot (konbini.service.koseki:koseki-password-hasher service))
               (true slot)
               (check! +ksu-redemption+ 503 redeem (sent) good))
             (check! +ksu-redemption+ 204 redeem (sent) good)
             (dotimes (index 10) (check! +ksu-redemption+ 401 redeem (sent) bad))
             (check! +ksu-redemption+ 429 redeem (sent) bad)))
         (kso-rate-limited! recorder port operations admin)))
     (cons '("koseki.auth.max-failures-per-client" . "10") *kso-pairs*))
    (kso-insecure! recorder operations)
    ;; an empty ledger lacks every pair
    (is = 24 (length (ks-ledger-findings
                      (make-ct-recorder :document (ct-recorder-document recorder)) pointers)))
    (is equal '() (ks-ledger-findings recorder pointers))
    (is equal '() (ct-recorder-leaks recorder))))

(defun ksu-target-of (target subject)
  "TARGET, a path of Ren's account, for SUBJECT."
  (let ((start (search +ksi-ren+ target)))
    (concatenate 'string (subseq target 0 start) subject
                 (subseq target (+ start (length +ksi-ren+))))))
