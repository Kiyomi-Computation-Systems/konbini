(in-package #:konbini.app.tests)

;;;; PUT /me/password over HTTP (WP25): services/koseki/src/http/password-route.lisp. The helpers
;;;; are prefixed KSP-; those with KS- and KSI- are of koseki-support.lisp and
;;;; koseki-sign-in-tests.lisp.

(defun ksp-change (port headers current new)
  "The status, the headers and the body of one change of a password."
  (ks-request port :put "/api/v1/accounts/me/password"
              :headers headers
              :body (format nil "{\"current_password\":\"~A\",\"new_password\":\"~A\"}" current
              new)))

(define-test a-wrong-current-password-is-forbidden-and-counted-and-a-short-new-one-is-neither
  ;; ADR 0014 AC 50: "with a wrong current password is 403, changes nothing, and counts against the
  ;; budget"; the owner, MD-KOS-19: 422 before 429, and it reserves nothing.
  ;; WATCH IT FAIL: the unit of a wrong current password refunded; the budget asked before the
  ;; validation
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application events hasher))
     (let ((headers (ks-session-headers port "hana")))
       (dotimes (index 3)
         (is eql 422 (ksp-change port headers *ks-password* "short")))
       (dotimes (index 3)
         (multiple-value-bind (status answered body)
             (ksp-change port headers "another password~~~" "a new password~~~")
           (is eql 403 status)
           (is equal nil (ksi-header answered "set-cookie"))
           (is equal (if (eql 403 status) "forbidden" "internal_error") (ksi-member body "code"))))
       (is eql 429 (ksp-change port headers *ks-password* "a new password~~~"))
       (is eql 422 (ksp-change port headers *ks-password* "short"))
       (is = 1 (ksi-query path "SELECT version FROM password_credentials"))))
   '(("koseki.auth.max-failures-per-login-and-client" . "3"))))

(alexandria:define-constant +ksp-target+ "/api/v1/accounts/me/password" :test #'string=)

(defparameter *ksp-new-password* "canary~~~new-password~~~")

(defun ksp-version (path)
  (ksi-query path (format nil "SELECT version FROM password_credentials WHERE subject = '~A'"
                          +ks-subject+)))

(defun ksp-refused! (expected code port headers &key (current *ks-password*)
                                                  (new *ksp-new-password*))
  "One change is answered EXPECTED with CODE and no Set-Cookie. Its headers."
  (multiple-value-bind (status answered body) (ksp-change port headers current new)
    (is eql expected status)
    (is equal code (ksi-member body "code"))
    (is equal nil (ksi-header answered "set-cookie"))
    answered))

(define-test a-changed-password-signs-everyone-out-and-gives-no-session
  ;; ADR 0014 AC 48, AC 49 and AC 50; ADR 0012 AC 7, AC 11 and AC 12. WATCH IT FAIL: a session
  ;; issued; the cookie left; the key kept
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore events hasher))
     (ksi-add-account! path +ksi-ren+ "ren" :phc (ksi-hash application))
     (let ((headers (cons (cons "Idempotency-Key" "one") (ks-session-headers port "hana")))
           (other (ks-session-headers port "hana"))
           (ren (ks-session-headers port "ren")))
       (multiple-value-bind (status answered body)
           (ksp-change port headers *ks-password* *ksp-new-password*)
         (is eql 204 status)
         (is equal "" body)
         (is equal (konbini.service.koseki.http:cleared-session-cookie)
             (ksi-header answered "set-cookie"))
         (is equal "private, no-store" (ksi-header answered "cache-control")))
       ;; the same request again, and every session of the account
       (ksp-refused! 401 "unauthorized" port headers)
       (is eql 401 (ks-request port :get "/api/v1/accounts/sessions/current" :headers other))
       (is eql 200 (ks-request port :get "/api/v1/accounts/sessions/current" :headers ren))
       (is = 3 (ksi-count path "sessions"))
       (is = 0 (ksi-count path "idempotency_records"))
       (is equal '("session_issued" "session_issued" "session_issued" "password_changed")
           (kso-kinds path))
       (is eql 401 (ks-sign-in port "hana" *ks-password*))
       (is eql 201 (ks-sign-in port "hana" *ksp-new-password*))))))

(define-test a-token-changes-no-password
  (ks-call-with-application
   (lambda (application port events path)
     (declare (ignore application events))
     (ksi-add-account! path +ks-subject+ "hana")
     (ksp-refused! 403 "forbidden" port (ks-token-headers +ks-subject+)))
   nil #'st-authenticate))

(define-test a-session-that-ends-while-its-password-is-verified-changes-nothing
  ;; MD-KOS-11; the owner's answer 12A: no Set-Cookie
  (dolist (change '("UPDATE sessions SET revoked_at_ms = 1"
                    "UPDATE accounts SET state = 'disabled'"))
    (ksi-call
     (lambda (application port events path hasher)
       (declare (ignore application events))
       (let ((headers (ks-session-headers port "hana")))
         (setf (ksi-hasher-before-verify hasher) (lambda () (kss-execute! path change)))
         (ksp-refused! 401 "unauthorized" port headers)
         (is = 1 (ksp-version path)))))))

(define-test of-two-password-changes-at-once-over-http-one-succeeds
  ;; both have verified the old password before either writes
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application events))
     (let ((headers (ks-session-headers port "hana"))
           (arrived (sb-thread:make-semaphore))
           (release (sb-thread:make-semaphore)))
       (setf (ksi-hasher-before-verify hasher)
             (lambda ()
               (sb-thread:signal-semaphore arrived)
               (ksi-reached? release)))
       (let ((threads (mapcar (lambda (new)
                                (dp-safe-thread
                                 (lambda () (values (ksp-change port headers *ks-password* new)))
                                 "password change at once"))
                              '("a new password~~~1" "a new password~~~2"))))
         (true (ksi-reached? arrived 2))
         (sb-thread:signal-semaphore release 2)
         (is equal '(204 401) (sort (mapcar #'sb-thread:join-thread threads) #'<)))
       (is = 2 (ksp-version path))
       (is equal '("session_issued" "password_changed") (kso-kinds path))))
   '(("koseki.auth.max-concurrent-hashes" . "2"))))

(define-test a-wrong-current-password-whose-client-disconnects-is-counted
  ;; ADR 0014, "Counting at admission"
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application path))
     (let ((headers (ks-session-headers port "hana"))
           (entered (sb-thread:make-semaphore))
           (release (sb-thread:make-semaphore))
           (ended (sb-thread:make-semaphore)))
       (setf (ksi-hasher-before-verify hasher)
             (lambda ()
               (sb-thread:signal-semaphore entered)
               (ksi-reached? release)))
       (sb-int:encapsulate 'konbini.service.koseki:change-password! 'ksp-ended
                           (lambda (next &rest arguments)
                             (unwind-protect (apply next arguments)
                               (sb-thread:signal-semaphore ended))))
       (unwind-protect
            (let ((client (hc-open port)))
              (hc-send client
                       (ct-request-text :put +ksp-target+ (append (ct-post-headers) headers)
                                        "{\"current_password\":\"no\",\"new_password\":\"a new password~~~\"}"))
              (true (ksi-reached? entered))
              (hc-reset client)
              (sb-thread:signal-semaphore release)
              (true (ksi-reached? ended)))
         (sb-int:unencapsulate 'konbini.service.koseki:change-password! 'ksp-ended))
       (setf (ksi-hasher-before-verify hasher) (constantly nil))
       (let ((failed (bz-events-of events "password_change_failed")))
         (is = 1 (length failed))
         (is eq :warn (first (first failed)))
         (true (stringp (kss-event-id (first failed))) "~S" failed))
       (dotimes (index 2) (ksp-refused! 403 "forbidden" port headers :current "no"))
       (ksp-refused! 429 "rate_limited" port headers)
       ;; the two keys are those of a sign-in
       (is eql 429 (ks-sign-in port "hana" *ks-password*))))
   '(("koseki.auth.max-failures-per-login-and-client" . "3"))))

(define-test a-change-that-cannot-be-made-now-is-503-or-500-and-counts-nothing
  ;; more of each than the budget holds failures. WATCH IT FAIL: the unit kept; the wait for a
  ;; connection without an end
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore hasher))
     (kss-shorten! application)
     (let* ((headers (ks-session-headers port "hana"))
            (service (spine-service application "koseki"))
            (pool (konbini.service.koseki:koseki-pool service)))
       (flet ((refused! (expected code retry-after)
                (dotimes (index 4)
                  (is equal retry-after
                      (ksi-header (ksp-refused! expected code port headers) "retry-after")))))
         (konbini.service.koseki:with-hash-slot
             (slot (konbini.service.koseki:koseki-password-hasher service))
           (true slot)
           (refused! 503 "service_unavailable" "1"))
         (bz-call-holding-write! path (lambda () (refused! 503 "service_unavailable" nil)))
         ;; the one connection taken after the authentication: by the admission's read, which is
         ;; made with interrupts held off, and by the handler's first
         (dolist (name '(konbini.service.koseki.http:admit-password-change!
                         konbini.service.koseki:change-password!))
           (sb-int:encapsulate name 'ksp-leased
                               (lambda (next &rest arguments)
                                 (konbini.lib.sqlite:with-pooled-connection (connection pool)
                                   (true connection)
                                   (apply next arguments))))
           (unwind-protect (refused! 503 "service_unavailable" nil)
             (sb-int:unencapsulate name 'ksp-leased)))
         (kss-execute! path "CREATE TRIGGER no_change BEFORE UPDATE ON password_credentials BEGIN SELECT RAISE(ABORT, 'no'); END")
         (refused! 500 "internal_error" nil)
         (kss-execute! path "DROP TRIGGER no_change"))
       (is equal '() (bz-events-of events "password_change_failed"))
       (is equal '("session_issued") (kso-kinds path))
       (is = 0 (konbini.service.koseki:tracked-entry-count
                (konbini.service.koseki:koseki-attempt-budget service)))
       (is eql 204 (ksp-change port headers *ks-password* *ksp-new-password*))))
   '(("koseki.auth.max-failures-per-login-and-client" . "3")
     ("koseki.auth.max-concurrent-hashes" . "1")
     ("koseki.auth.hash-wait-ms" . "100")
     ("koseki.database.pool-size" . "1")
     ("koseki.database.checkout-timeout-ms" . "100")
     ("koseki.database.readiness-timeout-ms" . "100"))))

(define-test a-change-that-ends-before-its-handler-gives-its-unit-back
  ;; the thread is interrupted as its admission answers, as the library's
  ;; BUDGET-A-THREAD-THAT-LEAVES-AS-ITS-ADMISSION-ANSWERS does: the release has the ticket.
  ;; WATCH IT FAIL: the release settles :FAILED
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore events hasher))
     (let ((headers (ks-session-headers port "hana"))
           (budget (konbini.service.koseki:koseki-attempt-budget
                    (spine-service application "koseki"))))
       (sb-int:encapsulate 'konbini.service.koseki.http:admit-password-change! 'ksp-released
                           (lambda (next &rest arguments)
                             (multiple-value-prog1 (apply next arguments)
                               (sb-thread:interrupt-thread
                                sb-thread:*current-thread*
                                (lambda ()
                                  (error 'konbini.lib.lifecycle:operation-aborted))))))
       (unwind-protect
            (let ((made (kso-call-made 'konbini.service.koseki:make-password
                                       (lambda ()
                                         (ksp-refused! 500 "internal_error" port headers)))))
              ;; the validator's alone: the handler was not reached
              (is = 1 (length made)))
         (sb-int:unencapsulate 'konbini.service.koseki.http:admit-password-change! 'ksp-released))
       (is = 0 (konbini.service.koseki:tracked-entry-count budget))
       (is = 1 (ksp-version path))))))

(define-test the-first-password-is-wiped-when-the-second-cannot-be-made
  ;; WATCH IT FAIL: both made as arguments of CHANGE-PASSWORD!, outside every cleanup
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application events hasher))
     (let ((headers (ks-session-headers port "hana"))
           (calls 0)
           (made '()))
       ;; the validator's, then the handler's of the current password and of the new one
       (sb-int:encapsulate 'konbini.service.koseki:make-password 'ksp-second
                           (lambda (next text)
                             (when (= 3 (incf calls))
                               (error 'konbini.lib.lifecycle:operation-aborted))
                             (let ((password (funcall next text)))
                               (push password made)
                               password)))
       (unwind-protect (ksp-refused! 500 "internal_error" port headers)
         (sb-int:unencapsulate 'konbini.service.koseki:make-password 'ksp-second))
       (is = 3 calls)
       (is = 2 (length made))
       (dolist (password made)
         (true (kso-wiped? (lambda ()
                             (konbini.service.koseki:password-problem
                              password (konbini.service.koseki:make-blocklist ""))))))
       (is = 1 (ksp-version path))))))

(define-test nothing-of-a-password-change-shows-or-keeps-a-password
  ;; WATCH IT FAIL: a value in an issue; a PASSWORD left on a refusal
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application))
     (let ((headers (ks-session-headers port "hana"))
           (answers '()))
       (flet ((change! (expected current new passwords)
                (let ((made (kso-call-made
                             'konbini.service.koseki:make-password
                             (lambda ()
                               (let ((answer (multiple-value-list
                                              (ksp-change port headers current new))))
                                 (is eql expected (first answer))
                                 (push answer answers))))))
                  (is = passwords (length made))
                  (dolist (password made)
                    (true (kso-wiped? (lambda ()
                                        (konbini.service.koseki:password-problem
                                         password
                                         (konbini.service.koseki:make-blocklist "")))))))))
         ;; the validator makes one of the new password, and the handler one of each
         (change! 422 *ks-password* "canary~~~short" 1)
         (change! 422 *ks-password* "canary~~~blocklisted~~~" 1)
         (change! 403 "canary~~~wrong-password" *ksp-new-password* 3)
         (change! 204 *ks-password* *ksp-new-password* 3))
       (let ((hashes (alexandria:hash-table-keys (ksi-hasher-hashes hasher)))
             (session (cdr (first headers))))
         (dolist (secret (list* "canary~~~" (subseq session (- (length session) 43))
                                (cdr (second headers)) hashes))
           (false (st-holds? answers secret))
           (false (st-holds? (funcall events) secret)))
         (dolist (secret (list "canary~~~" (subseq session (- (length session) 43))
                               (cdr (second headers))))
           (false (st-holds? (kso-stored path) secret))))))))

(define-test every-documented-answer-of-the-password-change-is-given-and-no-other
  ;; ADR 0008, "coverage gate". WATCH IT FAIL: a status left out here
  (let* ((recorder nil)
         (id "accounts.changePassword")
         (good (format nil "{\"current_password\":\"~A\",\"new_password\":\"~A\"}" *ks-password*
                       *ksp-new-password*))
         (operations (list (list :put +ksp-target+ id good)))
         (pointers (ksl-owned-pointers
                    'every-documented-answer-of-the-password-change-is-given-and-no-other)))
    (ksi-call
     (lambda (application port events path hasher)
       (declare (ignore events path hasher))
       (setf recorder (make-ct-recorder :document (ct-document port)))
       (ct-large-heads! recorder port pointers)
       (let ((headers (append (ct-post-headers) (ks-session-headers port "hana")))
             (service (spine-service application "koseki")))
         (flet ((check! (status body &optional (headers headers))
                  (ct-check! recorder port :put +ksp-target+ status id
                             :headers headers :body body)))
           (kso-refusals! recorder application port operations (rest headers))
           (check! 400 "{")
           (check! 415 "hello" (cons (cons "Content-Type" "text/plain") (rest headers)))
           (check! 403 good (remove "X-CSRF-Token" headers :key #'car :test #'string=))
           (check! 422 "[]")
           (check! 422 "{\"new_password\":\"\"}")
           (konbini.service.koseki:with-hash-slot
               (slot (konbini.service.koseki:koseki-password-hasher service))
             (true slot)
             (is equal "1" (ksi-header (check! 503 good) "retry-after")))
           (check! 403 "{\"current_password\":\"no\",\"new_password\":\"a new password~~~\"}")
           (check! 204 good)
           (check! 401 good)
           ;; the budget's own 429: one failure is kept from above
           (let ((headers (append (ct-post-headers)
                                  (ks-session-headers port "hana" *ksp-new-password*)))
                 (wrong "{\"current_password\":\"no\",\"new_password\":\"a new password~~~\"}"))
             (dotimes (index 3) (check! 403 wrong headers))
             (let ((wait (parse-integer (ksi-header (check! 429 wrong headers) "retry-after"))))
               (true (<= 1 wait 900) "~D" wait))
             ;; and the application's, before the validation
             (kso-rate-limited! recorder port operations (rest headers))))))
     *kso-pairs*)
    (kso-insecure! recorder operations)
    ;; an empty ledger lacks every pair
    (is = 12 (length (ks-ledger-findings
                      (make-ct-recorder :document (ct-recorder-document recorder)) pointers)))
    (is equal '() (ks-ledger-findings recorder pointers))
    (is equal '() (ct-recorder-leaks recorder))))
