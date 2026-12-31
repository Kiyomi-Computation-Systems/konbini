(in-package #:konbini.service.koseki.tests)

;;;; POST /sessions, its stages called as the library calls them. Over HTTP: apps/konbini/tests/.

(define-test a-body-without-a-login-name-is-malformed-and-reserves-nothing
  ;; WATCHED: reserve before the name is judged
  (with-database (path)
    (with-started-service (service ledger path)
      (let ((budget (koseki-attempt-budget service)))
        (dolist (body (list "x" (json-object-from-alist '())
                            (json-object-from-alist '(("login_name" . 7)))
                            (json-object-from-alist '(("login_name" . "ha na")))))
          (multiple-value-bind (outcome refusal) (admit-sign-in! service body "192.0.2.1")
            (is eq :refuse outcome)
            (is equal "malformed_request" (konbini.lib.http:refusal-code refusal))))
        (is = 0 (tracked-entry-count budget))
        (is eq :pass (admit-sign-in! service (json-object-from-alist '(("login_name" . "Hana")))
                                     "192.0.2.1"))
        (is = 2 (tracked-entry-count budget))))))

;;; The operation as the library runs it. The helpers are prefixed SIGN-IN-ROUTE-.

(defun sign-in-route-run (service text &key (address +sign-in-address+) headers)
  "The two values of RUN-REQUEST-STAGES for POST /api/v1/accounts/sessions with the body TEXT from
ADDRESS. HEADERS are the request's, which a handler could read."
  (let ((table (konbini.lib.http:compose-route-table
                (konbini.lib.http:validate-mounts '((:accounts . "/api/v1/accounts")))
                (list (cons :accounts
                            (konbini.lib.http:read-route-manifest (koseki-manifest))))))
        (chunks (list (utf-8 text)))
        (passes (lambda (&rest arguments) (declare (ignore arguments)) (values :pass nil))))
    (multiple-value-bind (answer route)
        (konbini.lib.http:find-route table :post "/api/v1/accounts/sessions")
      (konbini.lib.http:run-request-stages
       (konbini.lib.http:make-application-stages
        :admit passes :transport (lambda () (values :pass address))
        :authenticate passes :rate-limit passes)
       (konbini.lib.http:make-request-head :content-type "application/json")
       answer :route route
              :request (list :method :post :request-id +store-request-id+ :headers headers)
              :operation-stages (sign-in-stages
                                 service
                                 (list :url-builder (lambda (path)
                                                      (concatenate 'string "/api/v1/accounts"
                                                                   path))))
              :max-body-bytes 100000
              :read-chunk (lambda () (let ((chunk (pop chunks)))
                                       (and chunk (coerce chunk '(simple-array (unsigned-byte 8)
                                                                  (*))))))))))

(defun sign-in-route-body (login-name password)
  (write-json (json-object-from-alist (list (cons "login_name" login-name)
                                            (cons "password" password)))))

(defun sign-in-route-refusal (service text &rest options)
  "Everything of the refusal of the request, an issue as (CODE POINTER); or :HANDLED."
  (multiple-value-bind (outcome value) (apply #'sign-in-route-run service text options)
    (if (typep value 'konbini.lib.http:refusal)
        (list (konbini.lib.http:refusal-code value)
              (mapcar (lambda (issue)
                        (list (konbini.lib.http:issue-code issue)
                              (konbini.lib.http:issue-pointer issue)))
                      (konbini.lib.http:refusal-issues value))
              (konbini.lib.http:refusal-retry-after value)
              (konbini.lib.http:refusal-members value)
              (konbini.lib.http:refusal-allow value))
        outcome)))

(define-test a-sign-in-answers-the-session-its-cookie-and-its-token
  ;; ADR 0014, "Public API"; decision 27. WATCHED: the cookie's life taken from the idle lifetime
  (with-sign-in-world (world)
    (world-account! world)
    (let* ((result nil)
           (credential (first (sign-in-made
                               'make-credential
                               (lambda ()
                                 (setf result
                                       (nth-value 1 (sign-in-route-run
                                                     (world-service world)
                                                     (sign-in-route-body "Hana" *store-password*)
                                                     :headers '(("idempotency-key" . "k"))))))))))
      (destructuring-bind (status headers body) result
        (is = 201 status)
        (is equal "/api/v1/accounts/sessions/current" (getf headers :location))
        (is equal "no-store" (getf headers :cache-control))
        (is = 6 (length headers))
        (let* ((cookie (getf headers :set-cookie))
               (text (subseq cookie (1+ (position #\= cookie)) (position #\; cookie)))
               (presented (parse-credential :session text)))
          (is equal (session-cookie text 2592000) cookie)
          (is equal (credential-id credential) (credential-id presented))
          (is eq :pass (sessions-ask (world-connection world)
                                     (koseki-verifier-keys (world-service world)) presented 0))
          (is equal (list (cons "id" (credential-id credential))
                          (cons "created_at" "2026-09-13T14:25:31.482Z")
                          (cons "last_used_at" "2026-09-13T14:25:31.482Z")
                          (cons "key_generation" "s2")
                          (cons "csrf_token" (csrf-token presented)))
              (konbini.lib.json:json-object-members body)))
        ;; the raw credential was wiped once the cookie was written
        (true (redaction-wiped? (lambda () (credential-text credential))))
        ;; ADR 0014 AC 48: no digest of a request that holds a password
        (is = 0 (query-value (world-connection world)
                             "SELECT count(*) FROM idempotency_records"))
        ;; what may hold the credential once holds nothing else
        (is equal '()
            (search-answer (make-canary-search
                            (list* (make-canary "phc" (first (world-credential-row world)))
                                   (koseki-canaries)))
                           "201" (list status headers (write-json body))))))))

(define-test every-failed-attempt-has-one-refusal
  ;; ADR 0014 AC 6. WATCHED: another code, a detail or a wait for one of the reasons
  (with-sign-in-world (world)
    (world-account! world)
    (world-account! world :subject +store-other-subject+ :login-name "ren" :state "disabled")
    (world-account! world :subject +store-event-id+ :login-name "aki" :state "deletion-pending")
    (world-account! world :subject +store-request-id+ :login-name "yui" :phc nil)
    (dolist (row (list (list "hana" "another password~~~") (list "nobody" *store-password*)
                       (list "ren" *store-password*) (list "aki" *store-password*)
                       (list "yui" *store-password*) (list "hana" "")
                       (list "hana" (make-string 3000 :initial-element #\x))))
      (is equal '("unauthorized" () nil () ())
          (sign-in-route-refusal (world-service world) (apply #'sign-in-route-body row))
          "~A" (first row)))
    (is = 7 (length (world-calls world)))
    (is = 7 (length (world-events world)))))

(define-test a-body-that-is-not-a-sign-in-is-refused-and-counts-nothing
  ;; ADR 0014: "names no login name ... is refused before admission and reserves nothing"; the
  ;; owner's answer Q7. WATCHED: the 400 of a refused name counted; the unit of a 422 kept
  (with-sign-in-world (world)
    (let* ((service (world-service world))
           (budget (koseki-attempt-budget service)))
      (dolist (row '(("[]" "malformed_request") ("7" "malformed_request")
                     ("{}" "malformed_request") ("{\"login_name\":null}" "malformed_request")
                     ("{\"login_name\":[\"hana\"],\"password\":\"x\"}" "malformed_request")
                     ("{\"login_name\":\"ha na\",\"password\":\"x\"}" "malformed_request")
                     ("{\"login_name\":\"\",\"password\":\"x\"}" "malformed_request")
                     ("{\"login_name\":\"ha\\u200Bna\",\"password\":\"x\"}" "malformed_request")
                     ;; what MAKE-PASSWORD would refuse does not pass the parser
                     ("{\"login_name\":\"hana\",\"password\":\"\\ud800\"}" "malformed_request")
                     ("{\"login_name\":\"hana\"}" "validation_error" ("required" "/password"))
                     ("{\"login_name\":\"hana\",\"password\":7}" "validation_error"
                      ("not_a_string" "/password"))
                     ("{\"login_name\":\"hana\",\"password\":null}" "validation_error"
                      ("not_a_string" "/password"))
                     ("{\"login_name\":\"hana\",\"password\":\"x\",\"remember\":true}"
                      "validation_error" ("unknown_member" "/remember"))
                     ("{\"login_name\":\"hana\",\"remember\":true}" "validation_error"
                      ("unknown_member" "/remember") ("required" "/password"))))
        (destructuring-bind (text code &rest issues) row
          (is equal (list code issues nil '() '()) (sign-in-route-refusal service text) "~A" text)
          ;; every unit was given back, and one that had none made no entry
          (is = 0 (tracked-entry-count budget) "~A" text)))
      (is equal '() (world-calls world))
      (is equal '() (world-events world)))))

(define-test the-validator-stands-without-the-admission-before-it
  ;; the library calls it after the admission, which refuses these itself
  (let ((validate (sign-in-validator)))
    (flet ((issues (body)
             (multiple-value-bind (outcome refusal) (funcall validate nil nil body)
               (is eq :refuse outcome)
               (mapcar (lambda (issue)
                         (list (konbini.lib.http:issue-code issue)
                               (konbini.lib.http:issue-pointer issue)))
                       (konbini.lib.http:refusal-issues refusal)))))
      (is equal '(("required" "/login_name") ("required" "/password"))
          (issues (json-object-from-alist '())))
      (is equal '(("invalid_login_name" "/login_name"))
          (issues (json-object-from-alist '(("login_name" . "ha na") ("password" . "x"))))))))

(define-test a-refused-attempt-hashes-nothing-and-says-when-to-come-back
  ;; ADR 0014 AC 31. WATCHED: the reservation made after the hash
  (with-sign-in-world (world :slice '(:settings (("auth.max-failures-per-login-and-client" . 3)
                                                 ("auth.max-failures-per-client" . 10)
                                                 ("auth.window-seconds" . 900))))
    (world-account! world)
    (let ((service (world-service world))
          (good (sign-in-route-body "hana" *store-password*))
          (wrong (sign-in-route-body "hana" "another password~~~")))
      (flet ((code (text &rest options)
               (let ((refusal (apply #'sign-in-route-refusal service text options)))
                 (if (listp refusal) (first refusal) refusal))))
        (dotimes (turn 3) (is equal "unauthorized" (code wrong)))
        ;; however the name is written, and with the right password too
        (is equal '("rate_limited" () 900 () ()) (sign-in-route-refusal service good))
        (is equal "rate_limited" (code (sign-in-route-body "HANA" *store-password*)))
        (is = 3 (length (world-calls world)))
        (is = 3 (length (world-events world)))
        ;; AC 26 and 27: nothing changed for the account, nor for another address
        (is eq :handled (code good :address "198.51.100.1"))
        ;; the client's own limit, under names that were never tried
        (dotimes (turn 7)
          (is equal "unauthorized" (code (sign-in-route-body (format nil "name~D" turn) "x"))))
        (is equal '("rate_limited" () 900 () ())
            (sign-in-route-refusal service (sign-in-route-body "ren" "x")))))))

(define-test no-slot-is-503-after-a-second-and-counts-nothing
  ;; ADR 0014 AC 22
  (with-sign-in-world (world :slice '(:settings (("auth.max-concurrent-hashes" . 1)
                                                 ("auth.hash-wait-ms" . 100))))
    (world-account! world)
    (with-hash-slot (slot (koseki-password-hasher (world-service world)))
      (true slot)
      (dolist (login-name '("hana" "nobody"))
        (is equal '("service_unavailable" () 1 () ())
            (sign-in-route-refusal (world-service world)
                                   (sign-in-route-body login-name *store-password*)))))
    (is equal '() (world-calls world))
    (is equal '() (world-events world))
    (is = 0 (tracked-entry-count (koseki-attempt-budget (world-service world))))))

(define-test every-other-condition-passes-to-the-application-and-the-unit-comes-back
  (with-sign-in-world (world)
    (world-account! world)
    (execute! (world-connection world) "CREATE TRIGGER no_row BEFORE INSERT ON sessions BEGIN SELECT RAISE(ABORT, 'no'); END")
    (fail (sign-in-route-run (world-service world) (sign-in-route-body "hana" *store-password*))
        'konbini.lib.sqlite:database-error)
    (is = 0 (tracked-entry-count (koseki-attempt-budget (world-service world))))))

(define-test no-password-of-a-request-is-left-unwiped
  ;; WATCHED: the PASSWORD made before an unknown member refuses the request
  (with-sign-in-world (world :slice '(:settings (("auth.max-concurrent-hashes" . 1)
                                                 ("auth.hash-wait-ms" . 100))))
    (world-account! world)
    (flet ((wiped! (count text)
             (let ((made (sign-in-made 'make-password
                                       (lambda ()
                                         (sign-in-route-run (world-service world) text)))))
               (is = count (length made) "~A" text)
               (dolist (password made)
                 (true (redaction-wiped? (lambda ()
                                           (password-problem password (make-blocklist ""))))
                       "~A" text)))))
      (wiped! 1 (sign-in-route-body "hana" *store-password*))
      (wiped! 1 (sign-in-route-body "hana" "another password~~~"))
      (wiped! 0 "{\"login_name\":\"hana\",\"password\":\"x\",\"remember\":true}")
      (with-hash-slot (slot (koseki-password-hasher (world-service world)))
        (true slot)
        (wiped! 1 (sign-in-route-body "hana" *store-password*))))))

(define-test the-credential-is-wiped-also-when-its-answer-cannot-be-made
  (with-sign-in-world (world)
    (world-account! world)
    (let ((made (sign-in-made
                 'make-credential
                 (lambda ()
                   (sb-int:encapsulate 'session-body 'sign-in-route-aborting
                                       (lambda (&rest arguments)
                                         (declare (ignore arguments))
                                         (error 'operation-aborted)))
                   (unwind-protect
                        (fail (sign-in-route-run (world-service world)
                                                 (sign-in-route-body "hana" *store-password*))
                            'operation-aborted)
                     (sb-int:unencapsulate 'session-body 'sign-in-route-aborting))))))
      (is = 1 (length made))
      (true (redaction-wiped? (lambda () (credential-text (first made))))))))

(define-test a-refused-member-is-not-in-the-detail-of-its-issue
  ;; WATCHED: the value put into the detail of not_a_string
  (let ((validate (sign-in-validator))
        (marker "canary~~~value~~~"))
    (dolist (value (list (vector marker) (vector (vector marker))
                         (json-object-from-alist (list (cons "x" marker)))
                         (json-object-from-alist (list (cons marker 1)))))
      (multiple-value-bind (outcome refusal)
          (funcall validate nil nil (json-object-from-alist
                                     (list (cons "login_name" value) (cons "password" value))))
        (is eq :refuse outcome)
        (is = 2 (length (konbini.lib.http:refusal-issues refusal)))
        (dolist (issue (konbini.lib.http:refusal-issues refusal))
          (false (search marker (format nil "~S ~S ~S" (konbini.lib.http:issue-code issue)
                                        (konbini.lib.http:issue-detail issue)
                                        (konbini.lib.http:issue-pointer issue)))))))))
