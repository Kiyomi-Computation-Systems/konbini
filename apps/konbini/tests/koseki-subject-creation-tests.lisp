(in-package #:konbini.app.tests)

;;;; Creating an account for another over HTTP (WP28, built with WP30): CREATE-SUBJECT-STAGES of
;;;; services/koseki/src/http/subject-routes.lisp. The helpers are prefixed KSC-; those with KS-,
;;;; KSS-, KSI- and KSU- are of koseki-support.lisp, koseki-session-tests.lisp,
;;;; koseki-sign-in-tests.lisp and koseki-setup-token-tests.lisp.

(define-test a-repeated-creation-with-one-key-makes-one-account-and-one-answer
  ;; KAC-01; ADR 0003, "Idempotency and retries"; decision 26. WATCHED: nothing
  ;; stored; ABOUT left out of the values for CALL-WITH-KEYED-TRANSACTION
  (ksu-call
   (lambda (application port path session)
     (declare (ignore application))
     (flet ((create (key)
              (ks-request port :post "/api/v1/admin/accounts/subjects"
                          :headers (ks-keyed key session)
                          :body "{\"login_name\":\"Yui\",\"display_name\":\"Yui\",\"permissions\":[]}")))
       (multiple-value-bind (status headers body) (create "one")
         (is eql 201 status)
         (when (eql 201 status)
           (let ((id (ksi-member body "id")))
             (is equal (format nil "/api/v1/admin/accounts/subjects/~A" id)
                 (ksi-header headers "location"))
             (true (ksi-header headers "etag"))
             (is equal "yui" (ksi-member body "login_name"))
             (is equal "active" (ksi-member body "state"))
             (multiple-value-bind (status again same) (create "one")
               (is eql 201 status)
               (is equal body same)
               (dolist (name '("location" "etag"))
                 (is equal (ksi-header headers name) (ksi-header again name))))
             (is eql 409 (create "two"))
             (is = 3 (ksi-count path "accounts"))
             (is = 1 (ksi-count path "idempotency_records"))
             (is equal id (ksi-query path "SELECT about_subject FROM idempotency_record_subjects")))))))))

(alexandria:define-constant +ksc-subjects+ "/api/v1/admin/accounts/subjects" :test #'string=)

(defun ksc-body (login-name &key (display-name login-name) (permissions "[]"))
  (format nil "{\"login_name\":\"~A\",\"display_name\":\"~A\",\"permissions\":~A}"
          login-name display-name permissions))

(defun ksc-post (port headers body)
  "The status, the headers and the body of a creation."
  (ks-request port :post +ksc-subjects+ :headers headers :body body))

(defun ksc-code (port headers body)
  "The status of a creation and the code of its Problem, if any, as KSA-CODE gives them."
  (multiple-value-call #'ksa-code (ksc-post port headers body)))

(defun ksc-stored (path)
  "Every row that a creation may write."
  (mapcar (lambda (table) (ks-rows path (format nil "SELECT * FROM ~A ORDER BY 1, 2" table)))
          '("accounts" "account_permissions" "password_credentials" "password_setup_tokens"
            "audit_events" "idempotency_records" "idempotency_record_subjects")))

(define-test a-new-account-is-active-has-no-password-and-one-event
  ;; KAC-01; ADR 0014, "Administration API". WATCHED: the actor left out of the event; another
  ;; entity tag
  (ksu-call
   (lambda (application port path session)
     (declare (ignore application))
     (multiple-value-bind (status headers body)
         (ksc-post port session (ksc-body "YUI" :display-name "Yui S." :permissions "[\"admin\"]"))
       (is eql 201 status)
       (is equal "private, no-store" (ksi-header headers "cache-control"))
       (let ((id (ksi-member body "id")))
         ;; the answer is the account as a GET shows it
         (multiple-value-bind (status tag shown) (ksa-get port (ksa-subject id) session)
           (is eql 200 status)
           (is equal tag (ksi-header headers "etag"))
           (is equal shown body))
         (is equal (list (list "yui" "Yui S." "active" 1))
             (ks-rows path (format nil "SELECT login_name, display_name, state, revision FROM accounts WHERE subject = '~A'" id)))
         (is equal '(("admin"))
             (ks-rows path (format nil "SELECT permission FROM account_permissions WHERE subject = '~A'" id)))
         (is = 1 (ksi-count path "password_credentials") "Hana's alone")
         (is = 0 (ksi-count path "password_setup_tokens"))
         (is equal (list (list id nil +ks-subject+ (ksi-header headers "x-request-id")))
             (ks-rows path "SELECT subject, resource, actor, request_id FROM audit_events WHERE kind = 'account_provisioned'"))
         ;; without a key there is no record, and the same request again is a second one
         (is = 0 (ksi-count path "idempotency_records"))
         (is = 0 (ksi-count path "idempotency_record_subjects"))
         (is equal '(409 "conflict") (ksc-code port session (ksc-body "yui"))))))))

(define-test nobody-creates-an-account-without-being-an-administrator
  ;; ADR 0014 AC 1 and AC 15. WATCHED: the rule for a token left out of the manifest
  (ksu-call
   (lambda (application port path session)
     (ks-add-api-token! application path)
     (kss-execute! path "INSERT INTO password_credentials (subject, phc, version) SELECT ?, phc, 1 FROM password_credentials"
                   +ksi-ren+)
     (let ((token (ks-add-api-token! application path :id +ksi-aki+ :permissions '("admin")))
           (weak (ks-add-api-token! application path :id +ksi-yui+ :octet 8))
           (ren (ks-session-headers port "ren"))
           (before (ksc-stored path)))
       (is equal '(401 "unauthorized") (ksc-code port (list (ct-origin)) (ksc-body "mio")))
       (is equal '(403 "forbidden") (ksc-code port ren (ksc-body "mio")))
       (is equal '(403 "forbidden") (ksc-code port weak (ksc-body "mio")))
       ;; an administrator's token makes no administrator, whatever else is wrong
       (dolist (body (list (ksc-body "mio" :permissions "[\"admin\"]")
                           "{\"permissions\":[\"admin\"]}"
                           "{\"permissions\":[\"admin\"],\"login_name\":7,\"x\":1}"))
         (is equal '(403 "forbidden") (ksc-code port (ks-keyed "a" token) body) "~A" body))
       (is equal '(422 "validation_error") (ksc-code port token "{\"permissions\":\"admin\"}"))
       (is equal before (ksc-stored path))
       (is equal '(201) (ksc-code port token (ksc-body "mio")))
       (is equal '(201) (ksc-code port session (ksc-body "rio" :permissions "[\"admin\"]")))))))

;;; The key

(define-test a-key-is-good-for-one-request-of-one-caller
  ;; ADR 0003, "Idempotency and retries"; ADR 0014, "Idempotency and retries". WATCHED: nothing
  ;; stored; the gate of another operation
  (ksu-call
   (lambda (application port path hana)
     (declare (ignore application))
     (kss-execute! path "INSERT INTO account_permissions VALUES (?, 'admin')" +ksi-ren+)
     (kss-execute! path "INSERT INTO password_credentials (subject, phc, version) SELECT ?, phc, 1 FROM password_credentials"
                   +ksi-ren+)
     (let ((ren (ks-session-headers port "ren"))
           (one (ksc-body "yui")))
       (flet ((create (headers body) (ksc-code port (ks-keyed "one" headers) body))
              (records () (ks-rows path "SELECT subject, method, path, operation, idempotency_key FROM idempotency_records ORDER BY rowid")))
         ;; what is refused leaves no record, so its key is free
         (is equal '(409 "conflict") (create hana (ksc-body "ren")))
         (is equal '(422 "validation_error") (create hana "{}"))
         (is equal '() (records))
         (is equal '(201) (create hana one))
         ;; another request, in what it says or only in how
         (dolist (body (list (ksc-body "mio") (concatenate 'string one " ")
                             (ksc-body "yui" :permissions "[\"admin\"]")))
           (is equal '(409 "idempotency_key_reused") (create hana body) "~A" body))
         ;; validation stands before the gate
         (is equal '(422 "validation_error") (create hana "{}"))
         ;; another caller's request with the key is one of its own
         (is equal '(409 "conflict") (create ren one))
         (is equal '(201) (create ren (ksc-body "mio")))
         (is equal (mapcar (lambda (subject)
                             (list subject "POST" +ksc-subjects+ "accounts.createSubject" "one"))
                           (list +ks-subject+ +ksi-ren+))
             (records))
         ;; each record is about the account that it made
         (is equal (list (list +ks-subject+ "yui") (list +ksi-ren+ "mio"))
             (ks-rows path "SELECT r.subject, a.login_name FROM idempotency_record_subjects r JOIN accounts a ON a.subject = r.about_subject ORDER BY r.rowid"))
         (is = 4 (ksi-count path "accounts")))))))

(define-test a-retry-gets-the-first-answer-whatever-became-of-the-account
  ;; the docstring of CREATE-SUBJECT-STAGES; ADR 0014: "A retry that carries a credential revoked
  ;; since the first attempt" is 401. WATCHED: nothing stored; the record about the caller
  (ksu-call
   (lambda (application port path hana)
     (declare (ignore application))
     (flet ((create (headers)
              (multiple-value-bind (status headers body)
                  (ksc-post port (ks-keyed "one" headers) (ksc-body "yui"))
                (list status (ksi-header headers "location") (ksi-header headers "etag") body))))
       (let* ((first (create hana))
              (id (ksi-member (fourth first) "id")))
         (is eql 201 (first first))
         (is eql 200 (ksd-put-state port hana "disabled" id))
         (let ((stored (ksc-stored path)))
           (is equal first (create hana))
           (is equalp stored (ksc-stored path)))
         ;; the caller's own account is disabled: no answer, not even the first
         (kss-execute! path "UPDATE accounts SET state = 'disabled' WHERE login_name = 'hana'")
         (is eql 401 (first (create hana)))
         ;; enabled again, with another session: the same caller
         (kss-execute! path "UPDATE accounts SET state = 'active' WHERE login_name = 'hana'")
         (kss-execute! path "UPDATE sessions SET revoked_at_ms = 1")
         (is eql 401 (first (create hana)))
         (is equal first (create (ks-session-headers port "hana")))
         ;; and a day later the key is free, and its record is about the newer account
         (dolist (table '("idempotency_records" "idempotency_record_subjects"))
           (kss-execute! path (format nil "UPDATE ~A SET stored_at_ms = stored_at_ms - 86400000"
                                      table)))
         (multiple-value-bind (status headers body)
             (ksc-post port (ks-keyed "one" (ks-session-headers port "hana")) (ksc-body "mio"))
           (declare (ignore headers))
           (is eql 201 status)
           (is equal (list (list (ksi-member body "id")))
               (ks-rows path "SELECT about_subject FROM idempotency_record_subjects")))
         (is = 1 (ksi-count path "idempotency_records")))))))

(define-test an-operation-that-takes-no-key-ignores-one
  ;; ADR 0014, "Idempotency and retries". No operation but a POST can be
  ;; declared to take a key: the start of the application refuses the route table
  ;; (idempotency-key-misplaced). WATCHED: the header judged for an operation that takes none
  (ksu-call
   (lambda (application port path hana)
     (declare (ignore application))
     (let ((keyed (ks-keyed "one" hana)))
       (is eql 200 (ksd-put-state port keyed "disabled"))
       ;; no answer comes from a record: the second request, with the same key, is run
       (is eql 200 (ksd-put-state port keyed "active"))
       (is equal "active" (ksi-query path "SELECT state FROM accounts WHERE login_name = 'ren'"))
       (is eql 404 (ks-request port :delete
                               (format nil "~A/sessions/~A" (ksa-subject +ksi-ren+) +ks-nobody+)
                               :headers keyed))
       (is eql 404 (ks-request port :delete
                               (format nil "~A/api-tokens/~A" (ksa-subject +ksi-ren+) +ks-nobody+)
                               :headers keyed))
       (is = 0 (ksi-count path "idempotency_records"))
       ;; and it is not refused for a key that is none
       (is eql 200 (ksd-put-state port (ks-keyed (make-string 129 :initial-element #\a) hana)
                                  "disabled"))))))

(define-test the-account-its-event-and-its-record-commit-together-or-not-at-all
  ;; ADR 0003: the record commits or rolls back with the effects; decision 26; ADR 0012 AC 5.
  ;; WATCHED: the account made in a transaction of its own
  (ksu-call
   (lambda (application port path hana)
     (declare (ignore application))
     (let ((before (ksc-stored path)))
       (flet ((create () (ksc-code port (ks-keyed "one" hana)
                                   (ksc-body "yui" :permissions "[\"admin\"]"))))
         (dolist (table '("account_permissions" "audit_events" "idempotency_records"
                          "idempotency_record_subjects"))
           (kss-execute! path (format nil "CREATE TRIGGER no_row BEFORE INSERT ON ~A BEGIN SELECT RAISE(ABORT, 'no'); END"
                                      table))
           (is equal '(500 "internal_error") (create) "~A" table)
           (is equalp before (ksc-stored path) "~A" table)
           (kss-execute! path "DROP TRIGGER no_row"))
         ;; after the record is stored
         (sb-int:encapsulate 'konbini.lib.idempotency:store-response! 'ksc-after
                             (lambda (next &rest arguments)
                               (apply next arguments)
                               (error 'konbini.lib.lifecycle:operation-aborted)))
         (unwind-protect (is equal '(500 "internal_error") (create))
           (sb-int:unencapsulate 'konbini.lib.idempotency:store-response! 'ksc-after))
         (is equalp before (ksc-stored path))
         ;; the key was not used up
         (is equal '(201) (create)))))))

(define-test of-two-creations-at-once-one-makes-the-account
  ;; ADR 0003; both have passed the gate before either writes. WATCHED: what the second look found
  ;; not answered
  (ksa-call
   (lambda (application port events path)
     (declare (ignore application events))
     (ksa-administrator! path +ks-subject+ "hana")
     (let ((admin (ks-token-headers +ks-subject+ :admin? t)))
       (flet ((creation (key body)
                (lambda ()
                  (multiple-value-bind (status headers body)
                      (ksc-post port (ks-keyed key admin) body)
                    (declare (ignore headers))
                    (list status (ksi-member body (if (eql 201 status) "id" "code")))))))
         ;; one key and one request: one account and one answer
         (destructuring-bind (first second)
             (ksa-at-once (creation "one" (ksc-body "yui")) (creation "one" (ksc-body "yui")))
           (is eql 201 (first first))
           (is equal first second))
         (is = 2 (ksi-count path "accounts"))
         (is = 1 (ksi-count path "audit_events"))
         ;; one key and two requests
         (is equal '("idempotency_key_reused")
             (mapcar #'second
                     (remove 201 (ksa-at-once (creation "two" (ksc-body "mio"))
                                              (creation "two" (ksc-body "rio")))
                             :key #'first)))
         (is = 3 (ksi-count path "accounts"))
         ;; two keys and one name
         (is equal '((409 "conflict"))
             (remove 201 (ksa-at-once (creation "three" (ksc-body "sora"))
                                      (creation "four" (ksc-body "sora")))
                     :key #'first))
         (is = 4 (ksi-count path "accounts"))
         (is = 3 (ksi-count path "idempotency_records"))
         (is = 3 (ksi-count path "idempotency_record_subjects")))))))

;;; Every operation that takes a key

(defun ksc-keyed-operations (document)
  "The identifiers of the operations of Koseki that DOCUMENT gives the parameter IdempotencyKey,
sorted."
  (let ((ids '()))
    (flet ((get-member (object name) (konbini.lib.json:json-object-get object name)))
      (dolist (path (konbini.lib.json:json-object-members (get-member document "paths")))
        (dolist (entry (konbini.lib.json:json-object-members (cdr path)))
          (when (konbini.lib.json:json-object? (cdr entry))
            (let ((id (get-member (cdr entry) "operationId")))
              (when (and (stringp id)
                         (alexandria:starts-with-subseq "accounts." id)
                         (some (lambda (parameter)
                                 (equal "#/components/parameters/IdempotencyKey"
                                        (get-member parameter "$ref")))
                               (or (get-member (cdr entry) "parameters") #())))
                (push id ids)))))))
    (sort ids #'string<)))

(alexandria:define-constant +ksc-blocked+ "0199d0c5-7a10-7c3e-9f10-2b8e6a4d1d02" :test #'string=
  :documentation "An account whose deletion is blocked, and its operation.")

(defun ksc-call-without-deletions (function)
  "Call FUNCTION while no deletion worker takes an operation, as if its claim gate were closed: what a
request leaves is there until the test has looked at it."
  (sb-int:encapsulate 'konbini.service.koseki:claim-deletion! 'ksc-idle (constantly nil))
  (unwind-protect (funcall function)
    (sb-int:unencapsulate 'konbini.service.koseki:claim-deletion! 'ksc-idle)))

(defparameter *ksc-keyed*
  (list
   ;; the operation, its path, a body, what it answers (:SECRET, a 201 that shows one; :SAME, a 201;
   ;; :ACCEPTED, a 202, and the last two are what a retry gets), and the account other than
   ;; the caller's that its record names, for which it has a row: :MADE, the one that the answer
   ;; makes; that of a setup token or of a deletion, which the path names; or NIL
   (list "accounts.createApiToken" "/api/v1/accounts/api-tokens"
         "{\"label\":\"canary-label\",\"permissions\":[]}" :secret nil)
   (list "accounts.createPasswordSetup" (format nil "~A/~A/password-setups" +ksc-subjects+ +ksi-ren+)
         nil :secret +ksi-ren+)
   (list "accounts.createSubject" +ksc-subjects+ (ksc-body "yui") :same :made)
   (list "accounts.requestDeletion" (format nil "~A/~A/deletion" +ksc-subjects+ +ksi-ren+)
         nil :accepted +ksi-ren+)
   (list "accounts.resumeDeletion"
         (format nil "/api/v1/admin/accounts/deletion-operations/~A/resumption" +ksc-blocked+)
         nil :accepted +ksc-blocked+)
   (list "accounts.rotateApiToken" (format nil "/api/v1/accounts/api-tokens/~A/rotation" +ksi-aki+)
         nil :secret nil)))

(defun ksc-records (path)
  "The idempotency records and the rows about them, every column as text."
  (append (ks-rows path "SELECT subject, method, path, operation, idempotency_key, hex(request_digest), status, headers, media_type, CAST(body AS TEXT) FROM idempotency_records")
          (ks-rows path "SELECT * FROM idempotency_record_subjects")))

(defun ksc-verifiers (path)
  "The stored verifiers of every credential, in hexadecimal digits of either case."
  (alexandria:mappend (lambda (row) (list (first row) (string-downcase (first row))))
                      (ks-rows path "SELECT hex(verifier) FROM sessions UNION SELECT hex(verifier) FROM api_tokens UNION SELECT hex(verifier) FROM password_setup_tokens")))

(define-test every-operation-that-takes-a-key-leaves-one-record-with-no-secret-in-it
  ;; Decision 26, PST-06, TOK-08, FL-KOS-SECRET-01, ADR 0014 AC 47. The operations are those of the
  ;; document: a new one fails here until it is judged. WATCHED: the row about the account left
  ;; out; the body of a 201 with a secret stored; no record of a setup token
  (ksc-call-without-deletions
   (lambda ()
     (ksu-call #'ksc-each-key))))

(defun ksc-each-key (application port path hana)
  "The body of the test above, for KSU-CALL."
  (is equal (mapcar #'first *ksc-keyed*) (ksc-keyed-operations (ct-document port)))
  (ks-add-api-token! application path :id +ksi-aki+)
  (ksi-add-account! path +ksc-blocked+ "blocked" :state "deletion-pending")
  (kss-execute! path "INSERT INTO deletion_operations (id, subject, requested_by, state, attempts, finalization_failures, process_recoveries, reason, created_at_ms) VALUES (?, ?, 'owner', 'blocked', 1, 0, 0, 'database_unavailable', 1)"
                +ksc-blocked+ +ksc-blocked+)
  (let ((secrets (list* *ks-password* (cdr (second hana))
                        (let ((cookie (cdr (first hana)))) (subseq cookie (- (length cookie) 43)))
                        (mapcar #'first
                                (ks-rows path "SELECT phc FROM password_credentials"))))
        (count 0))
    (dolist (row *ksc-keyed*)
      (destructuring-bind (id target body kind about) row
        (flet ((ask () (ks-request port :post target :headers (ks-keyed "one" hana) :body body)))
          (multiple-value-bind (status headers body) (ask)
            (declare (ignore headers))
            (is eql (if (eq :accepted kind) 202 201) status "~A" id)
            (when (<= 201 status 202)
              (incf count)
              (is equal (list (list "one" 1))
                  (ks-rows path (format nil "SELECT idempotency_key, count(*) FROM idempotency_records WHERE operation = '~A'" id)))
              (is equal (and about (list (list (if (eq :made about) (ksi-member body "id") about)
                                               +ks-subject+ target)))
                  (ks-rows path (format nil "SELECT about_subject, subject, path FROM idempotency_record_subjects WHERE operation = '~A'" id))
                  "~A" id)
              (multiple-value-bind (status headers again) (ask)
                (declare (ignore headers))
                (ecase kind
                  ((:same :accepted)
                   (is eql (if (eq :same kind) 201 202) status)
                   (is equal body again))
                  (:secret
                   (let ((text (ksi-member body "token")))
                     (push text secrets)
                     (push (subseq text (- (length text) 43)) secrets))
                   (is eql 409 status "~A" id)
                   (is equal "credential_secret_not_replayable" (ksi-member again "code"))
                   ;; the one shape of the metadata, whichever operation: each member as the 201
                   ;; showed it
                   (let ((credential (ksi-member again "credential")))
                     (dolist (name '("id" "created_at" "expires_at" "key_generation"))
                       (is equal (ksi-member body name)
                           (konbini.lib.json:json-object-get credential name) "~A ~A" id name))
                     (is eq nil (konbini.lib.json:json-object-get credential "token")))))
                (dolist (secret secrets)
                  (false (st-holds? again secret) "~A" id))))))
        ;; after each of them
        (is = count (ksi-count path "idempotency_records") "~A" id)
        (dolist (secret (append (ksc-verifiers path) secrets))
          (false (st-holds? (ksc-records path) secret) "~A" id))
        (dolist (secret (remove-if (lambda (secret) (alexandria:starts-with #\$ secret)) secrets))
          (false (ks-database-holds? path secret) "~A" id))))
    ;; two tokens made, two of one account's rows and no other
    (is = (length *ksc-keyed*) count)
    (is = 3 (ksi-count path "api_tokens"))
    (is = 1 (ksi-count path "password_setup_tokens"))))
