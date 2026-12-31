(in-package #:konbini.app.tests)

;;;; The operations on one's own sessions over HTTP (WP25):
;;;; services/koseki/src/http/session-routes.lisp. The helpers are prefixed KSO-; those with KS- and
;;;; KSI- are of koseki-support.lisp and koseki-sign-in-tests.lisp.

(define-test a-rotated-session-is-replaced-by-one-that-ends-when-it-would-have
  ;; ADR 0014 AC 43 and AC 49; ADR 0012 AC 8.
  ;; WATCH IT FAIL: Max-Age made of the whole lifetime and not of what remains; the replaced session
  ;; left good
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application events hasher))
     (let ((before (ks-session-headers port "hana")))
       ;; the sign-in was 1000 seconds ago
       (kss-execute! path "UPDATE sessions SET issued_at_ms = issued_at_ms - 1000000")
       (multiple-value-bind (status headers body)
           (ks-request port :post "/api/v1/accounts/sessions/current/rotation" :headers before)
         (is eql 201 status)
         (when (eql 201 status)
           (let* ((line (ksi-header headers "set-cookie"))
                  (max-age (parse-integer line :start (+ 8 (search "Max-Age=" line)))))
             (true (<= 2590900 max-age 2591000) "~D" max-age)
             (is equal "/api/v1/accounts/sessions/current" (ksi-header headers "location"))
             (false (equal (cdr (first before)) (cdr (ksi-cookie-of headers))))
             (true (ksi-member body "csrf_token"))
             (is eql 200 (first (kss-answer port :get "/api/v1/vault/caller"
                                            (ksi-cookie-of headers))))
             (is eql 401 (first (kss-answer port :get "/api/v1/vault/caller" (first
             before)))))))))))

;;; What the other tests here are made of

(alexandria:define-constant +kso-sessions+ "/api/v1/accounts/sessions" :test #'string=)
(alexandria:define-constant +kso-current+ "/api/v1/accounts/sessions/current" :test #'string=)
(alexandria:define-constant +kso-rotation+ "/api/v1/accounts/sessions/current/rotation"
  :test #'string=)

(defun kso-target (id)
  (concatenate 'string +kso-sessions+ "/" id))

(defun kso-stored (path)
  "Every value of every table that Koseki writes."
  (mapcar (lambda (table) (ks-rows path (format nil "SELECT * FROM ~A" (first table))))
          (ks-rows path "SELECT name FROM sqlite_master WHERE type = 'table' AND name NOT LIKE 'sqlite~_%' ESCAPE '~' ORDER BY name")))

(defun kso-kinds (path)
  "The kinds of the audit events, in the order appended."
  (mapcar #'first (ks-rows path "SELECT kind FROM audit_events ORDER BY rowid")))

(defun kso-id-of (port headers)
  "The identifier of the session of HEADERS."
  (multiple-value-bind (status answered body) (ks-request port :get +kso-current+ :headers headers)
    (declare (ignore answered))
    (is eql 200 status)
    (ksi-member body "id")))

(defun kso-call-before (name thunk function)
  "The values of FUNCTION while the first call of the function NAME calls THUNK first."
  (let ((pending (list t)))
    (sb-int:encapsulate name 'kso-before
                        (lambda (next &rest arguments)
                          (when (sb-ext:compare-and-swap (car pending) t nil) (funcall thunk))
                          (apply next arguments)))
    (unwind-protect (multiple-value-prog1 (funcall function)
                      (false (car pending) "~A was not called" name))
      (sb-int:unencapsulate name 'kso-before))))

(defun kso-call-made (name function)
  "What the function NAME answered while FUNCTION ran."
  (let ((made (list '())))
    (sb-int:encapsulate name 'kso-made
                        (lambda (next &rest arguments)
                          (let ((value (apply next arguments)))
                            (sb-ext:atomic-push value (car made))
                            value)))
    (unwind-protect (funcall function)
      (sb-int:unencapsulate name 'kso-made))
    (car made)))

(defun kso-wiped? (function)
  (handler-case (progn (funcall function) nil)
    (konbini.service.koseki:wiped-secret-used () t)))

(defun kso-refused! (expected code &rest request)
  "The answer to REQUEST, the arguments of KS-REQUEST, is EXPECTED with CODE and no Set-Cookie. Its
body without the identifier of the request."
  (multiple-value-bind (status headers body) (apply #'ks-request request)
    (is eql expected status)
    (is equal code (ksi-member body "code"))
    (is equal nil (ksi-header headers "set-cookie"))
    (third (ksi-comparable status headers body))))

;;; The list

(defun kso-page (port headers query)
  "The identifiers of one page and the cursor of the next, or NIL."
  (multiple-value-bind (status answered body)
      (ks-request port :get (concatenate 'string +kso-sessions+ query) :headers headers)
    (is eql 200 status)
    (is equal "private, no-store" (ksi-header answered "cache-control"))
    (is equal nil (ksi-header answered "etag"))
    (false (search "csrf_token" body))
    (let ((cursor (konbini.lib.json:json-object-get (ksi-member body "page") "next_cursor")))
      (values (map 'list (lambda (item) (konbini.lib.json:json-object-get item "id"))
                   (ksi-member body "items"))
              (and (stringp cursor) cursor)))))

(define-test the-list-of-ones-sessions-is-paged-newest-first-and-shows-no-token
  ;; ADR 0004 AC 2; the owner's answers 1A and 4A. WATCH IT FAIL: the limit asked for without the
  ;; one more; the operation or the subject left out of the cursor's scope
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore events hasher))
     (ksi-add-account! path +ksi-ren+ "ren" :phc (ksi-hash application))
     (let* ((sessions (mapcar (lambda (index)
                                (declare (ignore index))
                                (ks-session-headers port "hana"))
                              (alexandria:iota 6)))
            (ren (ks-session-headers port "ren"))
            (ids (mapcar (lambda (headers) (kso-id-of port headers)) sessions))
            (good (first sessions)))
       ;; one has ended
       (kss-execute! path "UPDATE sessions SET revoked_at_ms = 1 WHERE id = ?" (third ids))
       (let ((live (sort (remove (third ids) ids :test #'string=) #'string>)))
         (is equal live (kso-page port good ""))
         (multiple-value-bind (first cursor) (kso-page port good "?limit=2")
           (is equal (subseq live 0 2) first)
           (multiple-value-bind (second next)
               (kso-page port good (format nil "?limit=2&cursor=~A" cursor))
             (is equal (subseq live 2 4) second)
             (multiple-value-bind (third end)
                 (kso-page port good (format nil "?limit=2&cursor=~A" next))
               (is equal (subseq live 4) third)
               (is equal nil end)))
           ;; Ren sees their own alone, and Hana's cursor is none of theirs
           (is equal (list (kso-id-of port ren)) (kso-page port ren ""))
           (kso-refused! 422 "invalid_cursor" port :get
                         (format nil "~A?cursor=~A" +kso-sessions+ cursor) :headers ren)))
       ;; nor is a cursor of the accounts one of the sessions, for one administrator
       (kss-execute! path "INSERT INTO account_permissions VALUES (?, 'admin')" +ks-subject+)
       (let ((cursor (konbini.lib.json:json-object-get
                      (ksi-member (nth-value 2 (ks-request
                                                port :get
                                                "/api/v1/admin/accounts/subjects?limit=1"
                                                :headers good))
                                  "page")
                      "next_cursor")))
         (true (stringp cursor))
         (kso-refused! 422 "invalid_cursor" port :get
                       (format nil "~A?cursor=~A" +kso-sessions+ cursor) :headers good))
       (kso-refused! 422 "validation_error" port :get
                     (concatenate 'string +kso-sessions+ "?limit=0") :headers good)))))

(define-test a-token-lists-the-sessions-of-its-subject-and-does-nothing-to-them
  ;; ADR 0014, "Public API", the column of principals
  (ks-call-with-application
   (lambda (application port events path)
     (declare (ignore events))
     (ks-add-session! application path)
     (let ((token (ks-token-headers +ks-subject+)))
       (is equal (list +ks-session+) (kso-page port token ""))
       (kso-refused! 403 "forbidden" port :get +kso-current+ :headers token)
       (kso-refused! 403 "forbidden" port :post +kso-rotation+ :headers token)
       (kso-refused! 403 "forbidden" port :delete (kso-target +ks-session+) :headers token)
       (is equal '((nil)) (ks-rows path "SELECT revoked_at_ms FROM sessions"))))
   nil #'st-authenticate))

;;; The current one

(define-test the-current-session-is-shown-with-the-token-that-it-was-given
  ;; WATCH IT FAIL: the row not read again; not_found for unauthorized
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application events hasher))
     (let ((headers (ks-session-headers port "hana")))
       (ks-session-headers port "hana")
       (multiple-value-bind (status answered body)
           (ks-request port :get +kso-current+ :headers (list (first headers)))
         (is eql 200 status)
         (is equal nil (ksi-header answered "set-cookie"))
         (is equal (cdr (second headers)) (ksi-member body "csrf_token"))
         (is equal '("id" "created_at" "last_used_at" "key_generation" "csrf_token")
             (mapcar #'car (konbini.lib.json:json-object-members
                            (konbini.lib.json:parse-json
                             (sb-ext:string-to-octets body :external-format :utf-8)))))
         (is equal (list (list (ksi-member body "id")))
             (ks-rows path "SELECT id FROM sessions ORDER BY rowid LIMIT 1")))
       ;; revoked between the authentication and the read
       (kso-call-before 'konbini.service.koseki:find-live-session
                        (lambda () (kss-execute! path "UPDATE sessions SET revoked_at_ms = 1"))
                        (lambda ()
                          (kso-refused! 401 "unauthorized" port :get +kso-current+
                                        :headers headers)))))))

;;; Rotation

(define-test a-rotation-gives-the-new-credential-once-and-takes-no-idempotency-key
  ;; ADR 0014 AC 48 and AC 49; ADR 0012 AC 11 and AC 12. WATCH IT FAIL: the text in the body; the
  ;; token of the replaced session; a key that is kept
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application hasher))
     (let ((before (cons (cons "Idempotency-Key" "one") (ks-session-headers port "hana"))))
       (multiple-value-bind (status headers body)
           (ks-request port :post +kso-rotation+ :headers before)
         (is eql 201 status)
         (is equal "private, no-store" (ksi-header headers "cache-control"))
         (is = 1 (count "set-cookie" headers :key #'car :test #'string=))
         (let* ((cookie (ksi-cookie-of headers))
                (text (subseq (cdr cookie) (1+ (position #\= (cdr cookie)))))
                (token (ksi-member body "csrf_token"))
                (after (list cookie (cons "X-CSRF-Token" token) (ct-origin))))
           ;; each secret stands in its one place
           (false (st-holds? body (subseq text (- (length text) 43))))
           (false (st-holds? headers token))
           (false (equal token (cdr (assoc "X-CSRF-Token" before :test #'string=))))
           (is equal (ksi-member body "id") (kso-id-of port after))
           ;; the same request again carries the replaced session
           (kso-refused! 401 "unauthorized" port :post +kso-rotation+ :headers before)
           (is = 2 (ksi-count path "sessions"))
           (is = 0 (ksi-count path "idempotency_records"))
           (is equal '("session_issued" "session_rotated") (kso-kinds path))
           ;; the token of the new session is good for an unsafe request
           (is eql 201 (ks-request port :post +kso-rotation+ :headers after))
           (dolist (secret (list text (subseq text (- (length text) 43)) token))
             (false (st-holds? (kso-stored path) secret))
             (false (st-holds? (funcall events) secret)))))))))

(define-test a-session-that-ends-before-its-rotation-is-401-and-keeps-the-cookie
  ;; the owner's answer 12A. WATCH IT FAIL: the cookie cleared; the credential wiped on a success
  ;; alone
  (dolist (change '("UPDATE sessions SET revoked_at_ms = 1"
                    "UPDATE sessions SET last_used_at_ms = 1"
                    "UPDATE accounts SET state = 'disabled'"))
    (ksi-call
     (lambda (application port events path hasher)
       (declare (ignore application events hasher))
       (let* ((headers (ks-session-headers port "hana"))
              (made (kso-call-made
                     'konbini.service.koseki:make-credential
                     (lambda ()
                       (kso-call-before 'konbini.service.koseki:%new-session-credential
                                        (lambda () (kss-execute! path change))
                                        (lambda ()
                                          (kso-refused! 401 "unauthorized" port :post +kso-rotation+
                                                        :headers headers)))))))
         (is = 1 (ksi-count path "sessions"))
         (is equal '("session_issued") (kso-kinds path))
         ;; of the one the client presented, which the authenticator wipes, and of the new one
         (true (plusp (length made)))
         (dolist (credential made)
           (true (kso-wiped? (lambda ()
                               (konbini.service.koseki:credential-text credential))))))))))

(define-test the-credential-of-a-rotation-is-wiped-also-when-it-was-given-or-could-not-be
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application events path hasher))
     (let ((headers (ks-session-headers port "hana")))
       (flet ((wiped! (function)
                (let ((made (kso-call-made 'konbini.service.koseki:%new-session-credential
                                           function)))
                  (is = 1 (length made))
                  (true (kso-wiped? (lambda ()
                                      (konbini.service.koseki:credential-text (first made))))))))
         (wiped! (lambda ()
                   (multiple-value-bind (status answered body)
                       (ks-request port :post +kso-rotation+ :headers headers)
                     (is eql 201 status)
                     (setf headers (list (ksi-cookie-of answered)
                                         (cons "X-CSRF-Token" (ksi-member body "csrf_token"))
                                         (ct-origin))))))
         (wiped! (lambda ()
                   (kso-call-before 'konbini.service.koseki.http:session-cookie
                                    (lambda () (error 'konbini.lib.lifecycle:operation-aborted))
                                    (lambda ()
                                      (kso-refused! 500 "internal_error" port :post +kso-rotation+
                                                    :headers headers))))))))))

(define-test of-two-rotations-of-one-session-one-gives-a-session
  ;; both have authenticated before either writes
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application events hasher))
     (let ((headers (ks-session-headers port "hana"))
           (arrived (sb-thread:make-semaphore))
           (release (sb-thread:make-semaphore)))
       (sb-int:encapsulate 'konbini.service.koseki:%new-session-credential 'kso-race
                           (lambda (next &rest arguments)
                             (sb-thread:signal-semaphore arrived)
                             (ksi-reached? release)
                             (apply next arguments)))
       (unwind-protect
            (let ((threads (mapcar (lambda (index)
                                     (declare (ignore index))
                                     (dp-safe-thread
                                      (lambda ()
                                        (values (ks-request port :post +kso-rotation+
                                                            :headers headers)))
                                      "rotation at once"))
                                   '(1 2))))
              (true (ksi-reached? arrived 2))
              (sb-thread:signal-semaphore release 2)
              (is equal '(201 401) (sort (mapcar #'sb-thread:join-thread threads) #'<)))
         (sb-int:unencapsulate 'konbini.service.koseki:%new-session-credential 'kso-race))
       (is = 1 (ksi-query path "SELECT count(*) FROM sessions WHERE revoked_at_ms IS NULL"))
       (is = 2 (ksi-count path "sessions"))))))

;;; Ending a session

(define-test a-sign-out-clears-the-cookie-and-the-end-of-another-session-does-not
  ;; SES-04; ADR 0014 AC 49. WATCH IT FAIL: the cookie cleared for every 204
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application events hasher))
     (let* ((here (ks-session-headers port "hana"))
            (there (ks-session-headers port "hana"))
            (other (kso-id-of port there)))
       (flet ((end (id)
                (multiple-value-bind (status headers body)
                    (ks-request port :delete (kso-target id) :headers here)
                  (is equal "" body)
                  (list status (ksi-header headers "set-cookie")))))
         (is equal '(204 nil) (end other))
         (is eql 401 (ks-request port :get +kso-current+ :headers there))
         ;; it has ended already: the same answer and no event more
         (is equal '(204 nil) (end other))
         (is equal '("session_issued" "session_issued" "session_revoked") (kso-kinds path))
         (let ((id (kso-id-of port here)))
           (is equal (list 204 (konbini.service.koseki.http:cleared-session-cookie)) (end id))
           ;; signed out: the same request again is 401
           (kso-refused! 401 "unauthorized" port :delete (kso-target id) :headers here)
           (is equal (list (list id +ks-subject+ +ks-subject+))
               (last (ks-rows path "SELECT resource, subject, actor FROM audit_events ORDER BY rowid")))))))))

(define-test a-session-that-ends-before-its-sign-out-is-signed-out-all-the-same
  ;; :UNCHANGED of the presented session: 204 and the cookie cleared, with no second event
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application events hasher))
     (let* ((headers (ks-session-headers port "hana"))
            (id (kso-id-of port headers)))
       (kso-call-before
        'konbini.service.koseki.http:path-identifier-issue
        (lambda () (kss-execute! path "UPDATE sessions SET revoked_at_ms = 7"))
        (lambda ()
          (multiple-value-bind (status answered)
              (ks-request port :delete (kso-target id) :headers headers)
            (is eql 204 status)
            (is equal (konbini.service.koseki.http:cleared-session-cookie)
                (ksi-header answered "set-cookie")))))
       (is equal '((7)) (ks-rows path "SELECT revoked_at_ms FROM sessions"))
       (is equal '("session_issued") (kso-kinds path))))))

(define-test another-subjects-session-and-none-are-one-404
  ;; ADR 0004 AC 2. WATCH IT FAIL: a foreign session revoked, or told from an absent one
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore events hasher))
     (ksi-add-account! path +ksi-ren+ "ren" :phc (ksi-hash application))
     (let* ((hana (ks-session-headers port "hana"))
            (ren (ks-session-headers port "ren"))
            (foreign (kso-id-of port ren)))
       (is equal (kso-refused! 404 "not_found" port :delete (kso-target +ks-nobody+)
                               :headers hana)
           (kso-refused! 404 "not_found" port :delete (kso-target foreign) :headers hana))
       (is equal foreign (kso-id-of port ren))
       ;; one spelling of an identifier
       (dolist (id (list (string-upcase foreign) "x"))
         (let ((body (kso-refused! 422 "validation_error" port :delete (kso-target id)
                                   :headers hana)))
           (true (search "invalid_identifier" body))))
       (is equal '("session_issued" "session_issued") (kso-kinds path))))))

;;; Secrets

(define-test no-answer-about-a-session-holds-its-secret
  ;; ADR 0012 AC 5; the verification plan, "Secret-canary evidence (Koseki)". The answers of a
  ;; rotation and of a change of the password are searched where those are tested.
  ;; WATCHED: the credential's text in the body of the current session; the token in the list
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application))
     (let* ((here (ks-session-headers port "hana"))
            (there (ks-session-headers port "hana"))
            (other (kso-id-of port there))
            (current (multiple-value-list
                      (ks-request port :get +kso-current+ :headers here)))
            (answers
              (mapcar (lambda (request)
                        (multiple-value-list
                         (apply #'ks-request port (append request (list :headers here)))))
                      (list (list :get +kso-sessions+)
                            (list :get (concatenate 'string +kso-sessions+ "?cursor=x"))
                            (list :delete (kso-target +ks-nobody+))
                            (list :delete (kso-target "x"))
                            (list :delete (kso-target other))
                            (list :delete (kso-target (ksi-member (third current) "id")))
                            ;; signed out by now
                            (list :get +kso-current+)
                            (list :post +kso-rotation+)))))
       (is equal '(200 200 422 404 422 204 204 401 401)
           (mapcar #'first (cons current answers)))
       (flet ((secret (headers)
                (let ((cookie (cdr (first headers)))) (subseq cookie (- (length cookie) 43))))
              (token (headers) (cdr (second headers))))
         (dolist (secret (list* *ks-password* (secret here) (secret there) (token there)
                                (alexandria:hash-table-keys (ksi-hasher-hashes hasher))))
           (false (st-holds? (cons current answers) secret))
           (false (st-holds? (funcall events) secret)))
         ;; the token is shown by the current session alone
         (true (st-holds? current (token here)))
         (dolist (value (list answers (funcall events) (kso-stored path)))
           (false (st-holds? value (token here)))))))))

;;; A session older than the idle lifetime

(defun kso-age! (path)
  "Make every session eight days old: past the idle lifetime of seven and far from the absolute one
of thirty. Each was used just now."
  (kss-execute! path "UPDATE sessions SET issued_at_ms = issued_at_ms - 691200000"))

(define-test a-session-older-than-the-idle-lifetime-is-good-until-the-absolute-one
  ;; ADR 0014, "Session lifetime". WATCH IT FAIL: the two lifetimes swapped in the session routes,
  ;; in the rotation, or in the change of a password
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application events hasher))
     (let* ((here (ks-session-headers port "hana"))
            (there (ks-session-headers port "hana"))
            (third (ks-session-headers port "hana"))
            (ids (mapcar (lambda (headers) (kso-id-of port headers)) (list here there third))))
       (kso-age! path)
       (flet ((ended? (id)
                (not (null (ksi-query path (format nil "SELECT revoked_at_ms FROM sessions WHERE id = '~A'"
                                                   id))))))
         (is equal (sort (copy-list ids) #'string>) (kso-page port here ""))
         (is eql 200 (ks-request port :get +kso-current+ :headers here))
         ;; another of one's sessions, then one's own
         (is eql 204 (ks-request port :delete (kso-target (third ids)) :headers here))
         (true (ended? (third ids)))
         (is eql 204 (ks-request port :delete (kso-target (second ids)) :headers there))
         (true (ended? (second ids)))
         (is eql 401 (ks-request port :get +kso-current+ :headers there))
         (multiple-value-bind (status answered body)
             (ks-request port :post +kso-rotation+ :headers here)
           (is eql 201 status)
           (when (eql 201 status)
             (setf here (list (ksi-cookie-of answered)
                              (cons "X-CSRF-Token" (ksi-member body "csrf_token"))
                              (ct-origin)))))
         (is eql 204 (ksp-change port here *ks-password* "a new password~~~")))))))

;;; The document

(defun kso-request-of (headers body)
  "The headers and the body of a good request of an operation that takes BODY, or none when NIL."
  (values (if body (append (ct-post-headers) headers) headers) body))

(defun kso-refusals! (recorder application port operations headers)
  "What is refused of every one of OPERATIONS, (METHOD TARGET ID BODY), before its handler runs, but
the 403 of insecure transport and the 429, for the good HEADERS of a session."
  (dolist (entry operations)
    (destructuring-bind (method target id &optional body) entry
      (multiple-value-bind (headers body) (kso-request-of headers body)
        (flet ((check! (status target headers body)
                 (ct-check! recorder port method target status id :headers headers :body body)))
          (check! 400 (concatenate 'string target "?a=%zz") headers body)
          (check! 401 target (remove "Cookie" headers :key #'car :test #'string=) body)
          (check! 406 target (cons (cons "Accept" "text/html") headers) body)
          (check! 413 target (cons (cons "Content-Length" "99999999") headers) nil)
          (check! 422 (concatenate 'string target "?colour=red") headers body)
          ;; arranged, as in the suite of the full profile
          (check! 500 target (cons (cons +ct-server-status-header+ "1") headers) body)
          (konbini.lib.sqlite:with-pooled-connection
              (connection (konbini.service.koseki:koseki-pool (spine-service application "koseki")))
            (true connection)
            (check! 503 target headers body)))))))

(defun kso-at-one-instant (function)
  "The values of FUNCTION while the application's limiter of requests reads one instant, the one of
the call: no window ends meanwhile, however slow the machine."
  (let ((now (konbini.app::monotonic-ms)))
    (sb-int:encapsulate 'konbini.app::take-rate-slot! 'kso-instant
                        (lambda (next limiter subject now-ms)
                          (declare (ignore now-ms))
                          (funcall next limiter subject now)))
    (unwind-protect (funcall function)
      (sb-int:unencapsulate 'konbini.app::take-rate-slot! 'kso-instant))))

(defun kso-spend-window! (port headers)
  "Send requests until the window of the subject of HEADERS is full."
  (true (serapeum:nlet next ((sent 0))
          (cond ((eql 429 (ks-request port :get +kso-current+ :headers headers)) t)
                ((< sent 80) (next (1+ sent)))))
        "no 429 in 80 requests of a limit of 60"))

(defun kso-rate-limited! (recorder port operations headers)
  "The 429 of every one of OPERATIONS once the window of the subject of HEADERS is full."
  (kso-at-one-instant
   (lambda ()
     (kso-spend-window! port headers)
     (dolist (entry operations)
       (destructuring-bind (method target id &optional body) entry
         (multiple-value-bind (sent-headers body) (kso-request-of headers body)
           (multiple-value-bind (status answered findings response-headers)
               (ct-send! recorder port method target :headers sent-headers :body body)
             (is eql 429 status "~A" id)
             (is equal id answered)
             (is equal '() (ct-findings-text findings))
             (true (ksi-header response-headers "retry-after")))))))))

(defun kso-insecure! (recorder operations)
  "The 403 of every one of OPERATIONS over plain HTTP, of an application that refuses it."
  (ksi-call (lambda (application port events path hasher)
              (declare (ignore application events path hasher))
              (dolist (entry operations)
                (destructuring-bind (method target id &optional body) entry
                  (multiple-value-bind (headers body) (kso-request-of '() body)
                    (ct-check! recorder port method target 403 id
                               :headers headers :body body)))))
            '(("application.transport.allow-insecure" . "false"))))

(defparameter *kso-pairs*
  '(("application.rate-limit.requests-per-minute" . "60")
    ("koseki.database.pool-size" . "1")
    ("koseki.database.checkout-timeout-ms" . "100")
    ("koseki.database.readiness-timeout-ms" . "100")
    ("koseki.auth.max-concurrent-hashes" . "1")
    ("koseki.auth.hash-wait-ms" . "100")
    ("koseki.auth.max-failures-per-login-and-client" . "3"))
  "The settings under which every refusal can be had.")

(define-test every-documented-answer-of-the-operations-on-sessions-is-given-and-no-other
  ;; ADR 0008, "coverage gate". WATCH IT FAIL: a status left out here
  (let ((recorder nil)
        (operations (list (list :get +kso-sessions+ "accounts.listSessions")
                          (list :get +kso-current+ "accounts.getCurrentSession")
                          (list :post +kso-rotation+ "accounts.rotateSession")
                          (list :delete (kso-target +ks-nobody+) "accounts.deleteSession")))
        (pointers '("/paths/~1api~1v1~1accounts~1sessions/get"
                    "/paths/~1api~1v1~1accounts~1sessions~1current/get"
                    "/paths/~1api~1v1~1accounts~1sessions~1current~1rotation/post"
                    "/paths/~1api~1v1~1accounts~1sessions~1{session_id}/delete")))
    (ksi-call
     (lambda (application port events path hasher)
       (declare (ignore events path hasher))
       (setf recorder (make-ct-recorder :document (ct-document port)))
       (let ((headers (ks-session-headers port "hana"))
             (other (ks-session-headers port "hana"))
             (last (ks-session-headers port "hana")))
         (flet ((check! (method target status id headers)
                  (ct-check! recorder port method target status id :headers headers)))
           (kso-refusals! recorder application port operations headers)
           (check! :get +kso-sessions+ 200 "accounts.listSessions" headers)
           (check! :get (concatenate 'string +kso-sessions+ "?limit=1") 200
                   "accounts.listSessions" headers)
           (check! :get +kso-current+ 200 "accounts.getCurrentSession" headers)
           (check! :delete (kso-target +ks-nobody+) 404 "accounts.deleteSession" headers)
           ;; another of one's sessions, then the one that asks
           (check! :delete (kso-target (kso-id-of port other)) 204 "accounts.deleteSession" headers)
           (check! :delete (kso-target (kso-id-of port headers)) 204 "accounts.deleteSession"
                   headers)
           (let ((id (kso-id-of port last)))
             (check! :post +kso-rotation+ 201 "accounts.rotateSession" last)
             (is equal '(204 401)
                 (list (progn (setf last (ks-session-headers port "hana"))
                              (ks-request port :delete (kso-target id) :headers last))
                       (ks-request port :get +kso-current+ :headers headers)))))
         (kso-rate-limited! recorder port operations last)))
     *kso-pairs*)
    (kso-insecure! recorder operations)
    ;; an empty ledger lacks every pair
    (is = 41 (length (ks-ledger-findings
                      (make-ct-recorder :document (ct-recorder-document recorder)) pointers)))
    (is equal '() (ks-ledger-findings recorder pointers))
    (is equal '() (ct-recorder-leaks recorder))))
