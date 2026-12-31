(in-package #:konbini.app.tests)

;;;; POST /sessions over HTTP (WP24). The helpers are prefixed KSI-.

(defun ks-sign-in (port login-name password &rest headers)
  "The status, the headers and the text of the body of one sign-in."
  (hc-parse-response
   (hc-exchange port
                (ct-request-text :post "/api/v1/accounts/sessions"
                                 (apply #'ct-post-headers headers)
                                 (format nil "{\"login_name\":\"~A\",\"password\":\"~A\"}"
                                         login-name password))
                :timeout 30)))

(defun ksi-add-account! (path subject login-name &key (state "active") phc)
  "An account, with the password whose hash is PHC unless that is NIL."
  (kss-execute! path "INSERT INTO accounts VALUES (?, ?, ?, ?, 1, 1, 1)"
                subject login-name login-name state)
  (when phc
    (kss-execute! path "INSERT INTO password_credentials (subject, phc, version) VALUES (?, ?, 1)"
                  subject phc)))

(defun ksi-hash (application)
  "The hash of *KS-PASSWORD* by the service itself."
  (konbini.service.koseki:with-hash-slot
      (slot (konbini.service.koseki:koseki-password-hasher (spine-service application "koseki")))
    (konbini.service.koseki:hash-password
     slot (konbini.service.koseki:make-password *ks-password*))))

(defun ksi-comparable (status headers body)
  "The answer without what differs from one request to the next: its identifier and its date."
  (let ((id (cdr (assoc "x-request-id" headers :test #'string=))))
    (list status
          (remove-if (lambda (header)
                       (member (car header) '("x-request-id" "date") :test #'string=))
                     headers)
          (kss-without body id))))

(alexandria:define-constant +ksi-ren+ "0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c0a" :test #'string=)
(alexandria:define-constant +ksi-yui+ "0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c0b" :test #'string=)
(alexandria:define-constant +ksi-aki+ "0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c0c" :test #'string=)

(define-test every-failed-sign-in-has-the-same-body-apart-from-the-request-identifier
  ;; The starting test of WP24; the states are in services/koseki/tests/sign-in-tests.lisp too. The
  ;; one test here with libargon2: 8 hashes of 64 MiB, the start's among them
  (ks-call-with-application
   (lambda (application port events path)
     (let ((phc (ksi-hash application)))
       (ksi-add-account! path +ks-subject+ "hana" :phc phc)
       (ksi-add-account! path +ksi-ren+ "ren" :state "disabled" :phc phc)
       (ksi-add-account! path +ksi-aki+ "aki" :state "deletion-pending" :phc phc)
       (ksi-add-account! path +ksi-yui+ "yui"))
     (flet ((refusal (login-name &optional (password *ks-password*))
              (multiple-value-call #'ksi-comparable (ks-sign-in port login-name password))))
       (let ((unknown (refusal "nobody")))
         (is eql 401 (first unknown))
         (false (assoc "set-cookie" (second unknown) :test #'string=))
         (is equal unknown (refusal "yui"))
         (is equal unknown (refusal "hana" "another password~~~"))
         (is equal unknown (refusal "ren"))
         (is equal unknown (refusal "aki"))))
     (is eql 201 (ks-sign-in port "Hana" *ks-password*))
     (let ((failed (bz-events-of events "sign_in_failed")))
       (is = 5 (length failed))
       ;; nothing beside the service's name and the request's identifier
       (dolist (event failed)
         (is eq :warn (first event))
         (true (stringp (kss-event-id event)) "~S" event))))))

;;; The rest hashes nothing

(defstruct (ksi-hasher (:copier nil))
  "A stand-in for libargon2. It verifies what it hashed; BEFORE-VERIFY, a function of no arguments,
runs first in each verification, on its thread. VERIFICATIONS counts them."
  (hashes (make-hash-table :test 'equal :synchronized t) :read-only t)
  (before-verify (constantly nil))
  (verifications 0 :type sb-ext:word))

(defun ksi-argon2 (hasher)
  (konbini.service.koseki:make-argon2
   :hash-function (lambda (octets &rest arguments)
                    (declare (ignore arguments))
                    (let* ((hashes (ksi-hasher-hashes hasher))
                           (phc (format nil "$argon2id$v=19$m=65536,t=3,p=4$MDEyMzQ1Njc4OWFiY2RlZg$~42,'0DA"
                                        (hash-table-count hashes))))
                      (setf (gethash phc hashes) (copy-seq octets))
                      (values 0 phc)))
   :verify-function (lambda (phc octets)
                      (sb-ext:atomic-incf (ksi-hasher-verifications hasher))
                      (funcall (ksi-hasher-before-verify hasher))
                      (if (equalp octets (gethash phc (ksi-hasher-hashes hasher))) 0 -35))))

(defun ksi-call (function &optional pairs)
  "KS-CALL-WITH-APPLICATION with a KSI-HASHER, given to FUNCTION as its last argument, in the place
of libargon2, and Hana's account with *KS-PASSWORD*."
  (let ((hasher (make-ksi-hasher)))
    (sb-int:encapsulate 'konbini.service.koseki:open-argon2! 'ksi-hashing
                        (lambda (open) (declare (ignore open)) (ksi-argon2 hasher)))
    (unwind-protect
         (ks-call-with-application
          (lambda (application port events path)
            (ksi-add-account! path +ks-subject+ "hana" :phc (ksi-hash application))
            (funcall function application port events path hasher))
          pairs)
      (sb-int:unencapsulate 'konbini.service.koseki:open-argon2! 'ksi-hashing))))

(defun ksi-header (headers name)
  (cdr (assoc name headers :test #'string=)))

(defun ksi-query (path statement)
  (let ((connection (konbini.lib.sqlite:open-connection! path :worker)))
    (unwind-protect (values (konbini.lib.sqlite:query-value connection statement))
      (konbini.lib.sqlite:close-connection! connection))))

(defun ksi-count (path table)
  (ksi-query path (format nil "SELECT count(*) FROM ~A" table)))

(defun ksi-member (body name)
  (values (konbini.lib.json:json-object-get
           (konbini.lib.json:parse-json (sb-ext:string-to-octets body :external-format :utf-8))
           name)))

(defun ksi-cookie-of (headers)
  "The Cookie header with which a client answers the Set-Cookie of HEADERS."
  (let ((line (ksi-header headers "set-cookie")))
    (cons "Cookie" (subseq line 0 (position #\; line)))))

(define-test the-cookie-and-the-token-of-a-sign-in-are-good-on-another-service
  ;; ADR 0014, "Public API"; AC 48; decision 27
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application events hasher))
     (multiple-value-bind (status headers body) (ks-sign-in port "hana" *ks-password*)
       (is eql 201 status)
       (is equal "/api/v1/accounts/sessions/current" (ksi-header headers "location"))
       (is equal "no-store" (ksi-header headers "cache-control"))
       (is equal "application/json" (ksi-header headers "content-type"))
       (is = 1 (count "set-cookie" headers :key #'car :test #'string=))
       (let* ((cookie (ksi-cookie-of headers))
              (text (subseq (cdr cookie) (1+ (position #\= (cdr cookie))))))
         (is equal (konbini.service.koseki.http:session-cookie text 2592000)
             (ksi-header headers "set-cookie"))
         (is equal (list 200 (format nil "{\"subject_id\":\"~A\",\"admin\":false}" +ks-subject+))
             (subseq (kss-answer port :get "/api/v1/vault/caller" cookie) 0 2))
         (is eql 200 (first (kss-answer port :post "/api/v1/vault/mark" cookie (ct-origin)
                                        (cons "X-CSRF-Token" (ksi-member body "csrf_token")))))
         ;; a session that is presented is not used, nor is a key: a second session
         (let ((again (multiple-value-list
                       (ks-sign-in port "hana" *ks-password* cookie
                                   (cons "Idempotency-Key" "one") (ct-origin)))))
           (is eql 201 (first again))
           (false (equal cookie (ksi-cookie-of (second again))))
           (is eql 201 (ks-sign-in port "hana" *ks-password* cookie
                                   (cons "Idempotency-Key" "one")))))
       (is = 3 (ksi-count path "sessions"))
       (is = 0 (ksi-count path "idempotency_records"))))))

;;; The document

(defun ksi-ledger-findings (recorder)
  "What RECORDER's ledger lacks or has too much of for the sign-in: a documented status, media type
or code that no request here was answered with, and the other way round."
  (remove "/paths/~1api~1v1~1accounts~1sessions/post"
          (ct-findings-text (konbini.lib.openapi:ledger-findings
                             (ct-recorder-document recorder) (ct-recorder-observations recorder)))
          :key #'second :test-not #'equal))

(define-test every-documented-answer-of-the-sign-in-is-given-and-no-other
  ;; ADR 0008, "coverage gate"; the 403 is the application's. WATCHED: a status left out here
  (ksi-call
   (lambda (application port events path hasher)
     (let ((recorder (make-ct-recorder :document (ct-document port)))
           (good (format nil "{\"login_name\":\"hana\",\"password\":\"~A\"}" *ks-password*))
           (wrong "{\"login_name\":\"hana\",\"password\":\"no\"}")
           (service (spine-service application "koseki")))
       (flet ((check! (status body &rest headers)
                (ct-check! recorder port :post "/api/v1/accounts/sessions" status
                           "accounts.createSession"
                           :headers (apply #'ct-post-headers headers) :body body)))
         (check! 201 good)
         (check! 201 good (ct-origin))
         (check! 400 "{")
         (check! 400 "{\"login_name\":\"ha na\",\"password\":\"x\"}")
         ;; more refused origins than the budget holds failures: none is counted, none hashed
         (let ((before (ksi-hasher-verifications hasher)))
           (dotimes (index 4)
             (check! 403 wrong (cons "Origin" "https://evil.example")))
           (check! 403 good (cons "Origin" "null"))
           (is = 5 (length (bz-events-of events "origin_refused")))
           (is = before (ksi-hasher-verifications hasher)))
         (check! 406 good (cons "Accept" "text/html"))
         (check! 413 nil (cons "Content-Length" "99999999"))
         (ct-check! recorder port :post "/api/v1/accounts/sessions" 415 "accounts.createSession"
                    :headers (list (cons "Content-Type" "text/plain")) :body "hello")
         (check! 422 "{\"login_name\":\"hana\"}")
         (check! 422 "{\"login_name\":\"hana\",\"password\":\"x\",\"more\":1}")
         ;; arranged, as in the suite of the full profile
         (check! 500 good (cons +ct-server-status-header+ "1"))
         (konbini.service.koseki:with-hash-slot
             (slot (konbini.service.koseki:koseki-password-hasher service))
           (true slot)
           (is equal "1" (ksi-header (check! 503 good) "retry-after")))
         (dotimes (index 3)
           (is equal nil (ksi-header (check! 401 wrong) "set-cookie")))
         (let ((wait (parse-integer (ksi-header (check! 429 good) "retry-after"))))
           (true (<= 1 wait 900) "~D" wait)))
       (is = 2 (ksi-count path "sessions"))
       ;; and it is the ledger of this operation that is empty when it lacks nothing
       (is equal 201 (second (alexandria:lastcar (ct-recorder-observations recorder))))
       (true (ksi-ledger-findings (make-ct-recorder :document (ct-recorder-document recorder))))
       (is equal '() (ksi-ledger-findings recorder))
       (is equal '() (ct-recorder-leaks recorder))))
   '(("koseki.auth.max-failures-per-login-and-client" . "3")
     ("koseki.auth.max-concurrent-hashes" . "1")
     ("koseki.auth.hash-wait-ms" . "100"))))

;;; The budget over HTTP

(define-test one-address-that-fails-is-429-and-another-signs-in
  ;; ADR 0014 AC 26, 27, 31
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application events path))
     (flet ((sign-in (address password)
              (multiple-value-list
               (ks-sign-in port "hana" password (cons "X-Forwarded-For" address)
                           (cons "X-Forwarded-Proto" "https")))))
       (dotimes (index 3)
         (is eql 401 (first (sign-in "203.0.113.9" "another password~~~"))))
       (let ((before (ksi-hasher-verifications hasher))
             (refused (sign-in "203.0.113.9" *ks-password*)))
         (is eql 429 (first refused))
         (true (<= 1 (parse-integer (ksi-header (second refused) "retry-after")) 900))
         (is = before (ksi-hasher-verifications hasher)))
       (is eql 201 (first (sign-in "203.0.113.10" *ks-password*)))
       (is eql 429 (first (sign-in "203.0.113.9" *ks-password*)))))
   '(("koseki.auth.max-failures-per-login-and-client" . "3")
     ("application.proxy.trusted-addresses" . "127.0.0.1"))))

(defparameter *ksi-limit-seconds* 30
  "The longest wait for what another thread must do. A test that waits this long has failed.")

(defun ksi-reached? (semaphore &optional (count 1))
  (and (sb-thread:wait-on-semaphore semaphore :n count :timeout *ksi-limit-seconds*) t))

(define-test of-many-sign-ins-at-once-the-last-unit-admits-one
  ;; ADR 0014 AC 20. The one that is admitted waits in its verification until every other has been
  ;; answered. WATCHED: the unit taken after the hash; the check and the reservation in two steps
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application events path))
     (flet ((status () (values (ks-sign-in port "hana" "another password~~~"))))
       (dotimes (index 2) (is eql 401 (status)))
       (let ((before (ksi-hasher-verifications hasher))
             (answered (sb-thread:make-semaphore))
             (release (sb-thread:make-semaphore)))
         (setf (ksi-hasher-before-verify hasher) (lambda () (ksi-reached? release)))
         (let ((threads (mapcar (lambda (index)
                                  (declare (ignore index))
                                  (dp-safe-thread (lambda ()
                                                    (prog1 (status)
                                                      (sb-thread:signal-semaphore answered)))
                                                  "sign-in at once"))
                                (alexandria:iota 6))))
           (true (ksi-reached? answered 5) "five were answered while one was verified")
           (sb-thread:signal-semaphore release 6)
           (is equal '(401 429 429 429 429 429)
               (sort (mapcar #'sb-thread:join-thread threads) #'<)))
         (is = (1+ before) (ksi-hasher-verifications hasher)))))
   '(("koseki.auth.max-failures-per-login-and-client" . "3")
     ("koseki.auth.max-concurrent-hashes" . "6"))))

(define-test a-wrong-password-whose-client-disconnects-is-counted
  ;; ADR 0014 AC 21: "the attempt runs on and is settled by its own outcome"
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application path))
     (let ((entered (sb-thread:make-semaphore))
           (release (sb-thread:make-semaphore))
           (ended (sb-thread:make-semaphore)))
       (setf (ksi-hasher-before-verify hasher)
             (lambda ()
               (sb-thread:signal-semaphore entered)
               (ksi-reached? release)))
       (sb-int:encapsulate 'konbini.service.koseki:sign-in! 'ksi-ended
                           (lambda (next &rest arguments)
                             (unwind-protect (apply next arguments)
                               (sb-thread:signal-semaphore ended))))
       (unwind-protect
            (let ((client (hc-open port)))
              (hc-send client (ct-request-text :post "/api/v1/accounts/sessions" (ct-post-headers)
                                               "{\"login_name\":\"hana\",\"password\":\"no\"}"))
              (true (ksi-reached? entered))
              (hc-reset client)
              (sb-thread:signal-semaphore release)
              (true (ksi-reached? ended)))
         (sb-int:unencapsulate 'konbini.service.koseki:sign-in! 'ksi-ended))
       (setf (ksi-hasher-before-verify hasher) (constantly nil))
       (is = 1 (length (bz-events-of events "sign_in_failed")))
       (dotimes (index 2) (is eql 401 (ks-sign-in port "hana" "no")))
       (is eql 429 (ks-sign-in port "hana" *ks-password*))))
   '(("koseki.auth.max-failures-per-login-and-client" . "3"))))

(define-test a-database-that-fails-after-a-match-is-503-or-500-and-counts-nothing
  ;; the settlement table, "Storage failure"; which of the two is the application's rule
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore hasher))
     (kss-shorten! application)
     (flet ((refused! (expected code)
              ;; more of them than the budget holds failures
              (dotimes (index 4)
                (multiple-value-bind (status headers body) (ks-sign-in port "hana" *ks-password*)
                  (is eql expected status)
                  (is equal code (ksi-member body "code"))
                  (is equal nil (ksi-header headers "retry-after"))
                  (is equal nil (ksi-header headers "set-cookie"))))))
       (bz-call-holding-write! path (lambda () (refused! 503 "service_unavailable")))
       (kss-execute! path "CREATE TRIGGER no_row BEFORE INSERT ON sessions BEGIN SELECT RAISE(ABORT, 'no'); END")
       (refused! 500 "internal_error")
       (kss-execute! path "DROP TRIGGER no_row"))
     (is = 0 (ksi-count path "sessions"))
     (is = 0 (ksi-count path "audit_events"))
     (is equal '() (bz-events-of events "sign_in_failed"))
     (is eql 201 (ks-sign-in port "hana" *ks-password*)))
   '(("koseki.auth.max-failures-per-login-and-client" . "3")
     ("koseki.database.pool-size" . "1"))))

(define-test no-event-and-no-refusal-of-a-sign-in-holds-a-secret
  ;; WATCHED: the password in the event of a failure. The canary search of the log, the answers and
  ;; the database is in services/koseki/tests/
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application))
     (multiple-value-bind (status headers body) (ks-sign-in port "hana" *ks-password*)
       (is eql 201 status)
       (let* ((cookie (cdr (ksi-cookie-of headers)))
              (text (subseq cookie (1+ (position #\= cookie))))
              (hashes (alexandria:hash-table-keys (ksi-hasher-hashes hasher)))
              (refusals (list (multiple-value-list (ks-sign-in port "nobody" *ks-password*))
                              (multiple-value-list
                               (ks-sign-in port "hana" (concatenate 'string *ks-password* "x")))
                              (progn
                                (kss-execute! path "CREATE TRIGGER no_row BEFORE INSERT ON sessions BEGIN SELECT RAISE(ABORT, 'no'); END")
                                (multiple-value-list (ks-sign-in port "hana" *ks-password*))))))
         (is equal '(401 401 500) (mapcar #'first refusals))
         (dolist (secret (list* *ks-password* text (subseq text (- (length text) 43))
                                (ksi-member body "csrf_token") "hana" "nobody" hashes))
           (false (st-holds? refusals secret))
           (false (st-holds? (funcall events) secret)))
         ;; the answer that gives the credential once gives nothing else
         (dolist (secret (list* *ks-password* "hana" hashes))
           (false (st-holds? (list headers body) secret))))))))

(define-test no-part-of-the-answer-holds-the-value-of-a-refused-member
  ;; WATCHED: the value put into the detail of not_a_string
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application events path hasher))
     (let ((marker "canary~~~value~~~"))
       (flet ((refused (status login-name password)
                (let ((raw (hc-exchange
                            port
                            (ct-request-text :post "/api/v1/accounts/sessions" (ct-post-headers)
                                             (format nil "{\"login_name\":~A,\"password\":~A}"
                                                     login-name password))
                            :timeout 30)))
                  (is eql status (hc-parse-response raw) "~A ~A" login-name password)
                  ;; the status line, the headers and the body
                  (false (search marker raw) "~A ~A" login-name password))))
         (dolist (shape '("[\"~A\"]" "{\"x\":\"~A\"}" "{\"~A\":1}" "[[\"~A\"]]"
                          "[{\"x\":\"~A\"}]"))
           (let ((value (format nil shape marker)))
             (refused 422 "\"hana\"" value)
             (refused 400 value "\"x\""))))))))
