(in-package #:konbini.app.tests)

;;;; The caller's own API tokens over HTTP (WP29): services/koseki/src/http/api-token-routes.lisp.
;;;; The helpers are prefixed KST-; those with KS-, KSS-, KSI-, KSO- and KSA- are of
;;;; koseki-support.lisp, koseki-session-tests.lisp, koseki-sign-in-tests.lisp,
;;;; koseki-own-session-tests.lisp and koseki-account-tests.lisp.

(alexandria:define-constant +kst-tokens+ "/api/v1/accounts/api-tokens" :test #'string=)

(define-test an-api-token-is-shown-once-and-is-good-on-another-service
  ;; TOK-01, TOK-02; ADR 0014 AC 47; FL-KOS-SECRET-01. WATCHED: the body of the 201 stored in
  ;; the record
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application events hasher))
     (let ((session (ks-session-headers port "hana")))
       (flet ((create ()
                (ks-request port :post +kst-tokens+ :headers (ks-keyed "one" session)
                                                    :body "{\"label\":\"laptop\",\"permissions\":[]}")))
         (multiple-value-bind (status headers body) (create)
           (is eql 201 status)
           (when (eql 201 status)
             (let ((id (ksi-member body "id"))
                   (text (ksi-member body "token")))
               (is equal (format nil "~A/~A" +kst-tokens+ id) (ksi-header headers "location"))
               (is eql 200 (ks-request port :get "/api/v1/vault/caller"
                                       :headers (ks-bearer-headers text)))
               ;; a bearer is no browser's: neither an Origin nor a CSRF token
               (is eql 200 (ks-request port :post "/api/v1/vault/mark"
                                       :headers (ks-bearer-headers text)))
               (multiple-value-bind (status headers body) (create)
                 (declare (ignore headers))
                 (is eql 409 status)
                 (is equal "credential_secret_not_replayable" (ksi-member body "code"))
                 (false (search text body)))
               (is = 1 (ksi-count path "api_tokens"))
               (false (ks-database-holds? path text))))))))))

;;; What the other tests here are made of

(defun kst-target (id &optional (rest ""))
  (concatenate 'string +kst-tokens+ "/" id rest))

(defun kst-create (port headers &key key (body "{\"permissions\":[]}"))
  "One creation with the Idempotency-Key KEY, or with none."
  (ks-request port :post +kst-tokens+ :headers (if key (ks-keyed key headers) headers)
                                      :body body))

(defun kst-rotate (port headers id &key key)
  (ks-request port :post (kst-target id "/rotation")
              :headers (if key (ks-keyed key headers) headers)))

(defun kst-made (status headers body)
  "The identifier and the text of the token that a 201 shows, its three values given."
  (declare (ignore headers))
  (is eql 201 status "~A" body)
  (values (ksi-member body "id") (ksi-member body "token")))

(defun kst-code (status headers body)
  "(STATUS CODE) of a refusal, which sets no cookie, or (STATUS)."
  (is equal nil (ksi-header headers "set-cookie"))
  (if (< status 400) (list status) (list status (ksi-member body "code"))))

(defun kst-object (text)
  (konbini.lib.json:json-object-members
   (konbini.lib.json:parse-json (sb-ext:string-to-octets text :external-format :utf-8))))

(defun kst-caller (port headers)
  "The status of VAULT's answer to a request with HEADERS."
  (values (ks-request port :get "/api/v1/vault/caller" :headers headers)))

(defun kst-administrator! (path)
  (kss-execute! path "INSERT INTO account_permissions VALUES (?, 'admin')" +ks-subject+))

(defun kst-changed-after (milliseconds function)
  "The values of FUNCTION while the service's clock is MILLISECONDS ahead."
  (sb-int:encapsulate 'konbini.service.koseki:service-now 'kst-later
                      (lambda (next service) (+ milliseconds (funcall next service))))
  (unwind-protect (funcall function)
    (sb-int:unencapsulate 'konbini.service.koseki:service-now 'kst-later)))

(defun kst-at-once (first second)
  "The values of the functions FIRST and SECOND, each a request that makes a credential, sorted by
their printed form. Both have been authenticated and have passed the gate before either writes."
  (let ((arrived (sb-thread:make-semaphore))
        (release (sb-thread:make-semaphore)))
    (sb-int:encapsulate 'konbini.service.koseki:new-credential 'kst-race
                        (lambda (next &rest arguments)
                          (sb-thread:signal-semaphore arrived)
                          (ksi-reached? release)
                          (apply next arguments)))
    (unwind-protect
         (let ((threads (mapcar (lambda (function) (dp-safe-thread function "token at once"))
                                (list first second))))
           (true (ksi-reached? arrived 2))
           (sb-thread:signal-semaphore release 2)
           (sort (mapcar #'sb-thread:join-thread threads) #'string< :key #'prin1-to-string))
      (sb-int:unencapsulate 'konbini.service.koseki:new-credential 'kst-race))))

;;; Creation

(define-test the-answer-that-makes-a-token-shows-it-whole-and-a-retry-its-metadata
  ;; TOK-08; ADR 0012 AC 10. WATCH IT FAIL: a member left out of the metadata; the secret, whole or
  ;; its last part, in the record
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application events hasher))
     (kst-administrator! path)
     (let ((session (ks-session-headers port "hana"))
           (sent "{\"label\":\"laptop\",\"permissions\":[\"admin\"],\"expires_at\":\"2999-01-01T01:00:00+01:00\"}"))
       (multiple-value-bind (status headers body) (kst-create port session :key "one" :body sent)
         (is eql 201 status)
         (is equal "private, no-store" (ksi-header headers "cache-control"))
         (is equal nil (ksi-header headers "etag"))
         (is equal nil (ksi-header headers "set-cookie"))
         (let* ((made (kst-object body))
                (text (cdr (assoc "token" made :test #'string=))))
           (is equal '("id" "token" "label" "permissions" "created_at" "last_used_at"
                       "expires_at" "key_generation" "state")
               (mapcar #'car made))
           (is equalp '(("label" . "laptop") ("permissions" . #("admin")) ("last_used_at" . :null)
                        ("expires_at" . "2999-01-01T00:00:00.000Z") ("key_generation" . "t1")
                        ("state" . "active"))
               (remove-if (lambda (name) (member name '("id" "token" "created_at") :test #'string=))
                          made :key #'car))
           (multiple-value-bind (status headers body)
               (kst-create port session :key "one" :body sent)
             (is equal '(409 "credential_secret_not_replayable") (kst-code status headers body))
             (is equalp (remove-if (lambda (name)
                                     (member name '("token" "last_used_at" "state")
                                             :test #'string=))
                                   made :key #'car)
                 (konbini.lib.json:json-object-members (ksi-member body "credential")))
             (false (search (subseq text (- (length text) 43)) body)))
           (false (ks-database-holds? path (subseq text (- (length text) 43))))
           ;; its first use is seen when it is read
           (is eql 200 (kst-caller port (ks-bearer-headers text)))
           (false (eq :null (ksi-member (nth-value 2 (ks-request
                                                      port :get
                                                      (kst-target (ksi-member body "id"))
                                                      :headers session))
                                        "last_used_at")))
           (is equal '("session_issued" "api_token_issued") (kso-kinds path))))))))

(define-test a-retry-is-answered-by-the-record-whatever-has-changed-since
  ;; ADR 0014, "Idempotency and retries"; ADR 0003. WATCH IT FAIL: the expiry or the permissions
  ;; judged by the validator, before the gate
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore events hasher))
     (kst-administrator! path)
     (let* ((session (ks-session-headers port "hana"))
            (now (funcall (konbini.app::application-runtime-wall-clock application)))
            (body (format nil "{\"permissions\":[\"admin\"],\"expires_at\":\"~A\"}"
                          (konbini.lib.json:format-wire-timestamp (+ now 3600000))))
            (id (multiple-value-call #'kst-made
                  (kst-create port session :key "one" :body body))))
       (flet ((answer (key &optional (body body))
                (multiple-value-call #'kst-code (kst-create port session :key key :body body))))
         (is equal '(409 "idempotency_key_reused") (answer "one" "{\"permissions\":[]}"))
         (kst-changed-after 7200000
                            (lambda ()
                              (is equal '(409 "credential_secret_not_replayable") (answer "one"))
                              (is equal '(422 "validation_error") (answer "two"))))
         (kss-execute! path "DELETE FROM account_permissions")
         (is equal '(409 "credential_secret_not_replayable") (answer "one"))
         (is equal '(422 "validation_error") (answer "two"))
         ;; what was refused has left no record: the same request is good later
         (kst-administrator! path)
         (is equal '(201) (answer "two"))
         ;; and after a day the key is new
         (kss-execute! path "UPDATE idempotency_records SET stored_at_ms = stored_at_ms - 86400000")
         (is equal '(201) (answer "one")))
       (is = 3 (ksi-count path "api_tokens"))
       (is eql 200 (ks-request port :get (kst-target id) :headers session))))))

(define-test each-refusal-of-a-creation-has-its-issue-and-leaves-nothing
  ;; ADR 0014 AC 11 and AC 13; MD-KOS-11. WATCH IT FAIL: a record stored for a refusal
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application events hasher))
     (let ((session (ks-session-headers port "hana"))
           (before (ksa-columns path)))
       (flet ((issues (body)
                (multiple-value-bind (status headers body)
                    (kst-create port session :key "one" :body body)
                  (is equal '(422 "validation_error") (kst-code status headers body))
                  (map 'list (lambda (issue)
                               (list (konbini.lib.json:json-object-get issue "code")
                                     (konbini.lib.json:json-object-get issue "pointer")))
                       (ksi-member body "errors")))))
         (is equal '(("permission_not_held" "/permissions"))
             (issues "{\"permissions\":[\"admin\"],\"expires_at\":\"1970-01-01T00:00:00Z\"}"))
         (is equal '(("not_in_future" "/expires_at"))
             (issues "{\"permissions\":[],\"expires_at\":\"1970-01-01T00:00:00Z\"}"))
         (is equal '(("required" "/permissions")) (issues "{\"label\":null}")))
       (is equalp before (ksa-columns path))))))

(define-test the-limit-refuses-a-creation-and-never-a-rotation
  ;; ADR 0014 AC 12 and AC 13
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application events hasher))
     (let ((session (ks-session-headers port "hana")))
       (multiple-value-bind (first) (multiple-value-call #'kst-made (kst-create port session))
         (multiple-value-call #'kst-made (kst-create port session))
         (flet ((create () (multiple-value-call #'kst-code (kst-create port session :key "one"))))
           (is equal '(409 "api_token_limit_reached") (create))
           (let ((id (multiple-value-call #'kst-made (kst-rotate port session first))))
             (is equal '(409 "api_token_limit_reached") (create))
             (is eql 204 (ks-request port :delete (kst-target id) :headers session))
             ;; the refusals have left no record of the key
             (is equal '(201) (create)))))
       (is = 2 (ksi-query path "SELECT count(*) FROM api_tokens WHERE revoked_at_ms IS NULL"))))
   '(("koseki.api-tokens.max-per-subject" . "2"))))

;;; Rotation

(define-test a-rotated-token-is-dead-at-once-and-its-successor-is-the-same-but-for-its-secret
  ;; TOK-03; ADR 0014 AC 12; ADR 0012 AC 8 and AC 10. WATCH IT FAIL: a retry that is conflict; the
  ;; Location of the old token
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application events hasher))
     (kst-administrator! path)
     (let ((session (ks-session-headers port "hana")))
       (multiple-value-bind (old old-text)
           (multiple-value-call #'kst-made
             (kst-create port session :body "{\"label\":\"laptop\",\"permissions\":[\"admin\"],\"expires_at\":\"2999-01-01T00:00:00Z\"}"))
         (is eql 200 (kst-caller port (ks-bearer-headers old-text)))
         (multiple-value-bind (status headers body) (kst-rotate port session old :key "one")
           (multiple-value-bind (new new-text) (kst-made status headers body)
             (is equal (kst-target new) (ksi-header headers "location"))
             (false (equal old new))
             (is equalp '("laptop" #("admin") "2999-01-01T00:00:00.000Z" :null "active")
                 (mapcar (lambda (name) (ksi-member body name))
                         '("label" "permissions" "expires_at" "last_used_at" "state")))
             (is eql 401 (kst-caller port (ks-bearer-headers old-text)))
             (is eql 200 (kst-caller port (ks-bearer-headers new-text)))
             (is equal "revoked"
                 (ksi-member (nth-value 2 (ks-request port :get (kst-target old) :headers session))
                             "state"))
             ;; the record is found before the old token
             (multiple-value-bind (status headers body) (kst-rotate port session old :key "one")
               (is equal '(409 "credential_secret_not_replayable") (kst-code status headers body))
               (is equal new (konbini.lib.json:json-object-get (ksi-member body "credential") "id"))
               (false (search (subseq new-text (- (length new-text) 43)) body)))
             (is equal '(409 "conflict")
                 (multiple-value-call #'kst-code (kst-rotate port session old :key "two")))
             (is equal '(409 "conflict")
                 (multiple-value-call #'kst-code (kst-rotate port session old)))
             (is = 2 (ksi-count path "api_tokens"))
             (is = 1 (ksi-count path "idempotency_records"))
             (is equal (list (list "api_token_issued" old) (list "api_token_rotated" new))
                 (rest (ks-rows path "SELECT kind, resource FROM audit_events ORDER BY rowid"))))))))))

(define-test a-rotation-takes-no-grant-from-its-request
  ;; ADR 0014 AC 12: "accepts no grant". WATCH IT FAIL: a body that is read into the grant
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application events hasher))
     (kst-administrator! path)
     (let* ((session (ks-session-headers port "hana"))
            (id (multiple-value-call #'kst-made (kst-create port session))))
       (multiple-value-bind (status headers body)
           (ks-request port :post (kst-target id "/rotation") :headers session
                                                              :body "{\"permissions\":[\"admin\"]}")
         (declare (ignore headers))
         ;; a body is not read: the operation declares none
         (is eql 201 status)
         (is equalp #() (ksi-member body "permissions")))
       (is = 0 (ksi-count path "api_token_permissions"))))))

;;; What stands between the authentication and the transaction

(define-test a-session-that-ends-before-its-token-is-made-is-401-and-keeps-the-cookie
  ;; MD-KOS-11; the owner's answer 12A. WATCHED: the check of the session, or of the account,
  ;; left out of the transactions; the credential not wiped. WATCH IT FAIL: the cookie cleared
  (dolist (change '("UPDATE sessions SET revoked_at_ms = 1"
                    "UPDATE accounts SET state = 'disabled'"))
    (ksi-call
     (lambda (application port events path hasher)
       (declare (ignore events hasher))
       (let ((session (ks-session-headers port "hana")))
         (ks-add-api-token! application path)
         (dolist (request (list (lambda () (kst-create port session :key "one"))
                                (lambda () (kst-rotate port session +ks-session+ :key "one"))))
           (let* ((made (kso-call-made
                         'konbini.service.koseki:new-credential
                         (lambda ()
                           (kso-call-before 'konbini.service.koseki:new-credential
                                            (lambda () (kss-execute! path change))
                                            (lambda ()
                                              (is equal '(401 "unauthorized")
                                                  (multiple-value-call #'kst-code
                                                    (funcall request)))))))))
             (is = 1 (length made))
             (dolist (credential made)
               (true (kso-wiped? (lambda ()
                                   (konbini.service.koseki:credential-text credential))))))
           (is = 0 (ksi-count path "idempotency_records"))
           (is equal '("session_issued") (kso-kinds path))
           (is equal '((nil)) (ks-rows path "SELECT revoked_at_ms FROM api_tokens"))
           (kss-execute! path "UPDATE sessions SET revoked_at_ms = NULL")
           (kss-execute! path "UPDATE accounts SET state = 'active'")))))))

(define-test the-effect-of-a-keyed-token-operation-and-its-record-are-one
  ;; ADR 0003 on keys; ADR 0012 AC 5: a failure of the record, after the record, and of the event.
  ;; WATCH IT FAIL: a condition handled in the route; the credential left when it ends so
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore events hasher))
     (let ((session (ks-session-headers port "hana"))
           (bearer (ks-add-api-token! application path)))
       (is eql 200 (kst-caller port bearer))
       (dolist (request (list (lambda () (kst-create port session :key "one"))
                              (lambda () (kst-rotate port session +ks-session+ :key "one"))))
         (let ((before (ksa-columns path)))
           (flet ((undone! (what)
                    (let ((made (kso-call-made
                                 'konbini.service.koseki:new-credential
                                 (lambda ()
                                   (is equal '(500 "internal_error")
                                       (multiple-value-call #'kst-code (funcall request))
                                       "~A" what)))))
                      (is = 1 (length made))
                      (true (kso-wiped? (lambda ()
                                          (konbini.service.koseki:credential-text (first made))))))
                    (is equalp before (ksa-columns path) "~A" what)
                    (is eql 200 (kst-caller port bearer))))
             (dolist (after? '(nil t))
               (sb-int:encapsulate 'konbini.lib.idempotency:store-response! 'kst-failing
                                   (lambda (next &rest arguments)
                                     (when after? (apply next arguments))
                                     (error 'konbini.lib.lifecycle:operation-aborted)))
               (unwind-protect (undone! (list :record after?))
                 (sb-int:unencapsulate 'konbini.lib.idempotency:store-response! 'kst-failing)))
             (dolist (table '("audit_events" "idempotency_records" "api_tokens"))
               (kss-execute! path (format nil "CREATE TRIGGER no_row BEFORE INSERT ON ~A BEGIN SELECT RAISE(ABORT, 'no'); END" table))
               (unwind-protect (undone! table)
                 (kss-execute! path "DROP TRIGGER no_row")))))
         ;; and nothing of the failures stands in its way
         (multiple-value-call #'kst-made (funcall request)))))))

;;; Races

(define-test of-two-creations-at-one-below-the-limit-one-gives-a-token
  ;; ADR 0014 AC 13: "including when two creations race". WATCH IT FAIL: the count read before the
  ;; transaction
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application events hasher))
     (let ((session (ks-session-headers port "hana")))
       (flet ((create (key)
                (lambda () (multiple-value-call #'kst-code (kst-create port session :key key)))))
         (is equal '((201) (409 "api_token_limit_reached")) (kst-at-once (create "a") (create "b"))))
       (is = 1 (ksi-count path "api_tokens"))))
   '(("koseki.api-tokens.max-per-subject" . "1"))))

(define-test of-two-rotations-of-one-token-one-gives-a-token
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application events hasher))
     (let* ((session (ks-session-headers port "hana"))
            (id (multiple-value-call #'kst-made (kst-create port session))))
       (flet ((rotate (key)
                (lambda () (multiple-value-call #'kst-code (kst-rotate port session id :key key)))))
         (is equal '((201) (409 "conflict")) (kst-at-once (rotate "a") (rotate "b"))))
       (is = 1 (ksi-query path "SELECT count(*) FROM api_tokens WHERE revoked_at_ms IS NULL"))
       (is = 2 (ksi-count path "api_tokens"))))))

(define-test of-two-first-uses-of-one-key-at-once-one-makes-a-token
  ;; the second look. WATCH IT FAIL: what the second look found not asked: a condition, and 500
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application events hasher))
     (let ((session (ks-session-headers port "hana")))
       (flet ((create (body)
                (lambda ()
                  (multiple-value-call #'kst-code (kst-create port session :key "one" :body body)))))
         (is equal '((201) (409 "credential_secret_not_replayable"))
             (kst-at-once (create "{\"permissions\":[]}") (create "{\"permissions\":[]}")))
         (is = 1 (ksi-count path "api_tokens"))
         (kss-execute! path "DELETE FROM idempotency_records")
         (is equal '((201) (409 "idempotency_key_reused"))
             (kst-at-once (create "{\"permissions\":[]}")
                          (create "{\"permissions\":[],\"label\":\"b\"}"))))
       (is = 2 (ksi-count path "api_tokens"))))))

;;; Reading

(defun kst-page (port headers query)
  "The identifiers of one page of the list and the cursor of the next, or NIL."
  (multiple-value-bind (status answered body)
      (ks-request port :get (concatenate 'string +kst-tokens+ query) :headers headers)
    (is eql 200 status)
    (is equal "private, no-store" (ksi-header answered "cache-control"))
    (is equal nil (ksi-header answered "etag"))
    (false (search "\"token\"" body))
    (let ((cursor (konbini.lib.json:json-object-get (ksi-member body "page") "next_cursor")))
      (values (map 'list (lambda (item) (konbini.lib.json:json-object-get item "id"))
                   (ksi-member body "items"))
              (and (stringp cursor) cursor)))))

(define-test the-list-of-ones-tokens-is-paged-newest-first-and-shows-no-secret
  ;; ADR 0004 AC 2; the owner's answers 1A and 4A. WATCHED: the limit asked for without the one
  ;; more; the operation of the sessions' list in the cursor's scope
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore events hasher))
     (ksi-add-account! path +ksi-ren+ "ren" :phc (ksi-hash application))
     (flet ((id (number) (ksa-number number)))
       (dolist (number '(4 1 3 2))
         (ks-add-api-token! application path :id (id number)))
       (ks-add-api-token! application path :id (id 5) :revoked-at 7)
       (ks-add-api-token! application path :id (id 7) :subject +ksi-ren+)
       (let ((expired (ks-add-api-token! application path :id (id 6)))
             (token (ks-add-api-token! application path :id (id 8)))
             (session (ks-session-headers port "hana"))
             (ren (ks-session-headers port "ren"))
             (live (mapcar #'id '(8 4 3 2 1))))
         (kss-execute! path "UPDATE api_tokens SET issued_at_ms = 1, expires_at_ms = 2 WHERE id = ?"
                       (id 6))
         (is eql 401 (kst-caller port expired))
         ;; for a session and for a token
         (is equal live (kst-page port session ""))
         (is equal live (kst-page port token ""))
         (is equal (list (id 7)) (kst-page port ren ""))
         (multiple-value-bind (first cursor) (kst-page port session "?limit=2")
           (is equal (subseq live 0 2) first)
           (multiple-value-bind (second next)
               (kst-page port session (format nil "?limit=2&cursor=~A" cursor))
             (is equal (subseq live 2 4) second)
             (multiple-value-bind (third end)
                 (kst-page port session (format nil "?limit=2&cursor=~A" next))
               (is equal (subseq live 4) third)
               (is equal nil end)))
           ;; a cursor is good for its subject and its operation alone
           (kso-refused! 422 "invalid_cursor" port :get
                         (format nil "~A?cursor=~A" +kst-tokens+ cursor) :headers ren)
           (kso-refused! 422 "invalid_cursor" port :get
                         (format nil "~A?cursor=~A" +kso-sessions+ cursor) :headers session))
         (kso-refused! 422 "validation_error" port :get
                       (concatenate 'string +kst-tokens+ "?limit=0") :headers session)
         ;; one that has ended is read by its identifier, with its state
         (is equal '("active" "revoked" "expired")
             (mapcar (lambda (number)
                       (multiple-value-bind (status headers body)
                           (ks-request port :get (kst-target (id number)) :headers token)
                         (declare (ignore headers))
                         (is eql 200 status)
                         (false (search "\"token\"" body))
                         (ksi-member body "state")))
                     '(4 5 6))))))))

(define-test another-subjects-token-and-none-are-one-404
  ;; ADR 0004 AC 2. WATCHED: the subject left out of a statement. WATCH IT FAIL: an identifier
  ;; normalized
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore events hasher))
     (ksi-add-account! path +ksi-ren+ "ren")
     (let ((ren (ks-add-api-token! application path :subject +ksi-ren+))
           (session (ks-session-headers port "hana")))
       (dolist (request '((:get "") (:delete "") (:post "/rotation")))
         (destructuring-bind (method rest) request
           (flet ((refused (status code id)
                    (kso-refused! status code port method (kst-target id rest) :headers session)))
             (is equal (refused 404 "not_found" +ks-nobody+)
                 (refused 404 "not_found" +ks-session+))
             (dolist (id (list (string-upcase +ks-session+) "x"))
               (true (search "invalid_identifier" (refused 422 "validation_error" id)))))))
       (is eql 200 (kst-caller port ren))
       (is = 1 (ksi-count path "api_tokens"))
       (is equal '("session_issued") (kso-kinds path))))))

;;; Revocation

(define-test a-revoked-token-is-dead-at-once-and-revoking-it-again-changes-nothing
  ;; TOK-04. WATCH IT FAIL: a second event; the second answer 404
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore events hasher))
     (let ((bearer (ks-add-api-token! application path))
           (session (ks-session-headers port "hana")))
       (is eql 200 (kst-caller port bearer))
       (flet ((end ()
                (multiple-value-bind (status headers body)
                    (ks-request port :delete (kst-target +ks-session+) :headers session)
                  (list status body (ksi-header headers "set-cookie")))))
         (is equal '(204 "" nil) (end))
         (is eql 401 (kst-caller port bearer))
         (let ((before (ksa-columns path)))
           (is equal '(204 "" nil) (end))
           (is equalp before (ksa-columns path))))
       (is equal (list (list "api_token_revoked" +ks-subject+ +ks-session+ +ks-subject+))
           (rest (ks-rows path "SELECT kind, subject, resource, actor FROM audit_events ORDER BY rowid")))
       ;; the session that asked goes on
       (is eql 200 (kst-caller port session))))))

;;; A request with a token

(define-test every-refused-token-is-one-401-before-any-handler-runs-and-never-429
  ;; ADR 0004 AC 1 and AC 3; ADR 0014 AC 35; decision 23. WATCH IT FAIL: the cookie tried after a
  ;; token that was refused; a budget asked
  (kss-call-counting
   (lambda (calls)
     (ks-call-with-application
      (lambda (application port events path)
        (let* ((session (ks-add-session! application path))
               (cookie (ks-cookie-header session))
               (good (ks-add-api-token! application path))
               (none (multiple-value-call #'ksi-comparable
                       (ks-request port :get "/api/v1/vault/caller"))))
          (is eql 401 (first none))
          (flet ((refused! (what header)
                   (multiple-value-bind (status headers body)
                       (ks-request port :get "/api/v1/vault/caller" :headers (list header cookie))
                     (is equal none (ksi-comparable status headers body) "~A" what)
                     (is equal (ksi-header headers "x-request-id") (kss-last-refused events)
                         "~A: its event" what)))
                 (bearer (text) (first (ks-bearer-headers text))))
            (refused! "malformed" (bearer "abc"))
            (refused! "no scheme" (cons "Authorization" "abc"))
            (refused! "another secret" (bearer (kss-another-text :api-token 8)))
            (refused! "no such token" (bearer (kss-another-text :api-token 7 +ks-nobody+)))
            (refused! "a session"
                      (bearer (konbini.service.koseki:credential-text session)))
            (refused! "a setup token" (bearer (kss-another-text :setup-token 7)))
            (refused! "two" (cons "Authorization"
                                  (format nil "~A, ~:*~A" (cdr (first good)))))
            (dolist (change '("UPDATE api_tokens SET generation = 't0'"
                              "UPDATE api_tokens SET revoked_at_ms = 1"
                              "UPDATE api_tokens SET issued_at_ms = 1, expires_at_ms = 2"
                              "UPDATE accounts SET state = 'disabled'"
                              "UPDATE accounts SET state = 'deletion-pending'"))
              (kss-execute! path change)
              (refused! change (first good))
              (kss-execute! path "UPDATE accounts SET state = 'active'")
              (kss-execute! path "UPDATE api_tokens SET generation = 't1', revoked_at_ms = NULL, expires_at_ms = NULL"))
            (dotimes (index 12) (refused! index (bearer (kss-another-text :api-token 8))))
            ;; a token as the cookie is no session
            (is equal none
                (multiple-value-call #'ksi-comparable
                  (ks-request port :get "/api/v1/vault/caller"
                              :headers (list (kss-cookie (subseq (cdr (first good)) 7)))))))
          (is eql 0 (funcall calls))
          (is eql 200 (kst-caller port good))
          (is eql 1 (funcall calls))
          (is = 0 (ksi-count path "audit_events"))))
      '(("koseki.auth.max-failures-per-client" . "10")
        ("koseki.auth.max-failures-per-login-and-client" . "3"))))))

(define-test a-token-may-do-what-its-owner-may-at-the-time-and-no-more
  ;; TOK-02; ADR 0014, "API token lifetime and limits". WATCH IT FAIL: the grant alone; the
  ;; account's permissions alone
  (ks-call-with-application
   (lambda (application port events path)
     (declare (ignore events))
     (ksi-add-account! path +ks-subject+ "hana")
     (kst-administrator! path)
     (let ((granted (ks-add-api-token! application path :permissions '("admin")))
           (bare (ks-add-api-token! application path :id +ksi-yui+)))
       (flet ((administers? (headers)
                (let ((body (nth-value 2 (ks-request port :get "/api/v1/vault/caller"
                                                     :headers headers)))
                      (status (ks-request port :get "/api/v1/admin/accounts/subjects"
                                          :headers headers)))
                  (list (ksi-member body "admin") status))))
         (is equal '(:true 200) (administers? granted))
         (is equal '(:false 403) (administers? bare))
         (kss-execute! path "DELETE FROM account_permissions")
         (is equal '(:false 403) (administers? granted))
         ;; what it was made with is still what it shows
         (is equalp #("admin")
             (ksi-member (nth-value 2 (ks-request port :get (kst-target +ks-session+)
                                                  :headers granted))
                         "permissions"))
         (kst-administrator! path)
         (is equal '(:true 200) (administers? granted))
         (is equal '(:false 403) (administers? bare)))))))

(define-test an-administrators-token-is-403-on-every-operation-that-needs-a-session
  ;; ADR 0014 AC 14, AC 15 and AC 16, "Operations that require a session": each row that is built,
  ;; with Koseki's own authenticator, whatever else is wrong with the request.
  ;; WATCH IT FAIL: a rule left out of a manifest
  (ks-call-with-application
   (lambda (application port events path)
     (declare (ignore events))
     (ksi-add-account! path +ks-subject+ "hana")
     (ksi-add-account! path +ksi-ren+ "ren")
     (kst-administrator! path)
     (let* ((token (ks-add-api-token! application path :permissions '("admin")))
            (before (progn (is eql 200 (kst-caller port token)) (ksa-columns path)))
            (own (ksa-subject +ks-subject+))
            (ren (ksa-subject +ksi-ren+))
            (nobody (ksa-subject +ks-nobody+)))
       (flet ((forbidden! (method target &optional body (media-type "application/json"))
                (is equal '(403 "forbidden")
                    (multiple-value-call #'kst-code
                      (ks-request port method target :headers token :body body
                                                     :media-type media-type))
                    "~A ~A ~A" method target body))
              (below (subject rest) (concatenate 'string subject rest)))
         ;; the public routes, for its own subject's things, for none, and with a body that is none
         (forbidden! :get +kso-current+)
         (forbidden! :post +kso-rotation+)
         (dolist (id (list +ks-session+ +ks-nobody+ "x"))
           (forbidden! :delete (kso-target id))
           (forbidden! :delete (kst-target id))
           (forbidden! :post (kst-target id "/rotation")))
         (dolist (body '("{\"permissions\":[]}" "{\"permissions\":7}" "{}" "[]"))
           (forbidden! :post +kst-tokens+ body)
           (forbidden! :put "/api/v1/accounts/me/password" body))
         ;; the administration
         (forbidden! :post +ksa-subjects+ "{\"permissions\":[\"admin\"]}")
         (dolist (subject (list own ren nobody))
           (forbidden! :patch subject "{\"permissions\":[\"admin\"]}" +ksa-patch+)
           (forbidden! :put (below subject "/state") "{\"state\":\"active\"}")
           (forbidden! :post (below subject "/password-setups")))
         (forbidden! :patch own "{\"login_name\":\"hana\"}" +ksa-patch+)
         (forbidden! :patch own "{\"permissions\":[]}" +ksa-patch+)
         (forbidden! :put (below own "/state") "{\"state\":\"disabled\"}")
         (forbidden! :put (below own "/state") "{}")
         (forbidden! :delete (below own (concatenate 'string "/sessions/" +ks-nobody+)))
         (forbidden! :delete (below own (concatenate 'string "/api-tokens/" +ks-session+)))
         (is equalp before (ksa-columns path))
         ;; the "can still" list, as far as these operations go
         (flet ((status (method target &optional headers body)
                  (values (ks-request port method target :headers (append headers token)
                                                         :body body :media-type +ksa-patch+))))
           (dolist (target (list +ksa-me+ +kso-sessions+ +kst-tokens+ (kst-target +ks-session+)
                                 +ksa-subjects+ own ren))
             (is eql 200 (status :get target) "~A" target))
           (is eql 200 (status :patch +ksa-me+
                               (list (cons "If-Match" (nth-value 1 (ksa-get port +ksa-me+ token))))
                               "{\"display_name\":\"Hana S.\"}"))
           (is eql 200 (status :patch ren
                               (list (cons "If-Match" (nth-value 1 (ksa-get port ren token))))
                               "{\"login_name\":\"rin\"}"))))))))

(define-test a-token-whose-last-use-cannot-be-written-is-good-all-the-same
  ;; TOK-02; a session is 503 then (SES-02). WATCH IT FAIL: the condition let through
  (ks-call-with-application
   (lambda (application port events path)
     (declare (ignore events))
     (ksi-add-account! path +ks-subject+ "hana")
     (let ((token (ks-add-api-token! application path)))
       (kss-shorten! application)
       (bz-call-holding-write! path (lambda () (is eql 200 (kst-caller port token))))
       (is equal '((nil)) (ks-rows path "SELECT last_used_at_ms FROM api_tokens"))
       (is eql 200 (kst-caller port token))
       (false (equal '((nil)) (ks-rows path "SELECT last_used_at_ms FROM api_tokens")))))
   '(("koseki.database.pool-size" . "1"))))

;;; Secrets

(define-test the-secret-of-a-token-is-in-the-answer-that-makes-it-and-nowhere-else
  ;; ADR 0012 AC 5 and AC 9; FL-KOS-SECRET-01; the verification plan, "Secret-canary evidence
  ;; (Koseki)". WATCH IT FAIL: the text kept in the record, or written into an event
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application hasher))
     (let* ((session (ks-session-headers port "hana"))
            (answers '())
            (texts '()))
       (flet ((made (&rest answer)
                (multiple-value-bind (id text) (apply #'kst-made answer)
                  (is = 1 (count-if (lambda (part) (st-holds? part text)) answer))
                  (push text texts)
                  id))
              (seen (&rest answer)
                (push answer answers)
                (first answer)))
         (let* ((first (multiple-value-call #'made (kst-create port session :key "one")))
                (first-text (first texts))
                (second (multiple-value-call #'made (kst-rotate port session first :key "two")))
                (bearer (ks-bearer-headers (first texts))))
           (is equal '(409 409 409 200 200 200 200 403 401 422 204 401)
               (mapcar (lambda (request)
                         (multiple-value-call #'seen (funcall request)))
                       (list (lambda () (kst-create port session :key "one"))
                             (lambda () (kst-rotate port session first :key "two"))
                             (lambda () (kst-rotate port session first))
                             (lambda () (ks-request port :get +kst-tokens+ :headers session))
                             (lambda () (ks-request port :get +kst-tokens+ :headers bearer))
                             (lambda () (ks-request port :get (kst-target first) :headers bearer))
                             (lambda () (ks-request port :get "/api/v1/vault/caller"
                                                    :headers bearer))
                             (lambda () (kst-create port bearer))
                             (lambda () (ks-request port :get +kst-tokens+
                                                    :headers (ks-bearer-headers first-text)))
                             (lambda () (ks-request port :get (kst-target (first texts))
                                                    :headers session))
                             (lambda () (ks-request port :delete (kst-target second)
                                                    :headers session))
                             (lambda () (ks-request port :get +kst-tokens+ :headers bearer)))))))
       (dolist (text texts)
         (let ((secret (subseq text (- (length text) 43))))
           ;; the one that was sent in a path stands in no answer either
           (false (st-holds? answers secret))
           (false (st-holds? (funcall events) secret))
           (false (st-holds? (ksa-columns path) secret))
           (false (ks-database-holds? path secret))))))))

;;; The document

(define-test every-documented-answer-of-the-operations-on-tokens-is-given-and-no-other
  ;; ADR 0008, "coverage gate": 59 pairs of a status and a media type, and codes. WATCH IT FAIL: a
  ;; status left out here
  (let* ((recorder nil)
         (good "{\"permissions\":[]}")
         (nobody (kst-target +ks-nobody+))
         (operations (list (list :get +kst-tokens+ "accounts.listApiTokens")
                           (list :post +kst-tokens+ "accounts.createApiToken" good)
                           (list :get nobody "accounts.getApiToken")
                           (list :delete nobody "accounts.deleteApiToken")
                           (list :post (kst-target +ks-nobody+ "/rotation")
                                 "accounts.rotateApiToken")))
         (pointers '("/paths/~1api~1v1~1accounts~1api-tokens/"
                     "/paths/~1api~1v1~1accounts~1api-tokens~1{token_id}/"
                     "/paths/~1api~1v1~1accounts~1api-tokens~1{token_id}~1rotation/")))
    (ksi-call
     (lambda (application port events path hasher)
       (declare (ignore events hasher))
       (setf recorder (make-ct-recorder :document (ct-document port)))
       (let* ((session (ks-session-headers port "hana"))
              (post (append (ct-post-headers) session))
              (token (ks-add-api-token! application path)))
         (flet ((list! (status &optional (headers session) (query ""))
                  (ct-check! recorder port :get (concatenate 'string +kst-tokens+ query) status
                             "accounts.listApiTokens" :headers headers))
                (create! (status body &key (headers post) key expect-request)
                  (ct-check! recorder port :post +kst-tokens+ status "accounts.createApiToken"
                             :headers (if key (ks-keyed key headers) headers) :body body
                             :expect-request expect-request))
                (one! (method status id)
                  (ct-check! recorder port method (kst-target id) status
                             (if (eq :get method)
                                 "accounts.getApiToken"
                                 "accounts.deleteApiToken")
                             :headers session))
                (rotate! (status id &key (headers session) key)
                  (ct-check! recorder port :post (kst-target id "/rotation") status
                             "accounts.rotateApiToken"
                             :headers (if key (ks-keyed key headers) headers))))
           (kso-refusals! recorder application port operations session)
           (list! 200)
           (list! 200 token "?limit=1")
           (create! 400 "{")
           (create! 415 "hello" :headers (cons (cons "Content-Type" "text/plain") session))
           (create! 403 good :headers (append (ct-post-headers) token))
           (create! 422 "{}")
           ;; what the document cannot say is wrong
           (create! 422 "{\"permissions\":[\"admin\"]}" :expect-request :valid)
           (create! 422 "{\"permissions\":[],\"expires_at\":\"1970-01-01T00:00:00.000Z\"}"
                    :expect-request :valid)
           (create! 201 "{\"permissions\":[],\"label\":\"b\",\"expires_at\":\"2999-01-01T00:00:00.000Z\"}"
                    :key "one")
           (create! 409 "{\"permissions\":[],\"label\":\"b\",\"expires_at\":\"2999-01-01T00:00:00.000Z\"}"
                    :key "one")
           (create! 409 good :key "one")
           (create! 409 good)
           (rotate! 403 +ks-session+ :headers token)
           (ct-check! recorder port :delete nobody 403 "accounts.deleteApiToken" :headers token)
           (rotate! 404 +ks-nobody+)
           (rotate! 201 +ks-session+ :key "two")
           (rotate! 409 +ks-session+ :key "two")
           (rotate! 409 +ks-session+)
           ;; a rotation has no body to be another request with: the record is of another one
           (kss-execute! path "UPDATE idempotency_records SET request_digest = zeroblob(length(request_digest))")
           (rotate! 409 +ks-session+ :key "two")
           (one! :get 200 +ks-session+)
           (one! :get 404 +ks-nobody+)
           (one! :delete 404 +ks-nobody+)
           (one! :delete 204 +ks-session+)
           (kso-rate-limited! recorder port operations session))))
     (list* (cons "koseki.api-tokens.max-per-subject" "2") *kso-pairs*))
    (kso-insecure! recorder operations)
    ;; an empty ledger lacks every pair
    (is = 59 (length (ks-ledger-findings
                      (make-ct-recorder :document (ct-recorder-document recorder)) pointers)))
    (is equal '() (ks-ledger-findings recorder pointers))
    (is equal '() (ct-recorder-leaks recorder))))
