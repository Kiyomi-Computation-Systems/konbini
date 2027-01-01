(in-package #:konbini.app.tests)

;;;; Asking for a deletion, reading and resuming one over HTTP (Phase 3 plan, WP34 and WP35):
;;;; services/koseki/src/http/own-deletion-route.lisp and deletion-routes.lisp. The helpers are prefixed
;;;; KSX-.

(defparameter *ksx-headers*
  (list (cons "Accept" "application/json"))
  "What each request of this file sends beside its credential.")

(define-test an-own-deletion-clears-the-cookie-and-says-no-location
  ;; ADR 0014, "The 202 of POST /me/deletion carries the operation's identifier in its body and no
  ;; Location"; ADR 0012 AC 2. WATCHED: a Location; the cookie left
  (ks-call-with-application
   (lambda (application port events path)
     (declare (ignore events))
     (let ((credential (ks-add-session! application path)))
       (declare (ignore credential))
       (kss-execute! path "INSERT INTO password_credentials (subject, phc, version) VALUES (?, ?, 1)"
                     +ks-subject+ (ksx-phc application))
       (let ((session (ks-session-headers port "hana")))
         (multiple-value-bind (status headers body)
             (ks-request port :post "/api/v1/accounts/me/deletion"
                         :headers (append *ksx-headers* session)
                         :body (format nil "{\"current_password\":\"~A\"}" *ks-password*))
           (is eql 202 status)
           (true (search "Max-Age=0" (or (cdr (assoc "set-cookie" headers :test #'string=)) "")))
           (false (assoc "location" headers :test #'string=))
           (true (search "operation_id" body)))
         (is eql 401 (values (ks-request port :get "/api/v1/accounts/me" :headers session))))))))

(defun ksx-phc (application)
  "The hash of *KS-PASSWORD* by the service of APPLICATION."
  (konbini.service.koseki:with-hash-slot
      (slot (konbini.service.koseki:koseki-password-hasher (spine-service application "koseki")))
    (konbini.service.koseki:hash-password slot (konbini.service.koseki:make-password *ks-password*))))

(alexandria:define-constant +ksx-own+ "/api/v1/accounts/me/deletion" :test #'string=)
(alexandria:define-constant +ksx-operations+ "/api/v1/admin/accounts/deletion-operations"
  :test #'string=)

(defun ksx-text (rows)
  "ROWS as one text, with each blob as the characters it may hold, as the answer stored for a key is one."
  (labels ((shown (value)
             (typecase value
               (cons (mapcar #'shown value))
               ((vector (unsigned-byte 8)) (map 'string #'code-char value))
               (t value))))
    (prin1-to-string (shown rows))))

(defun ksx-deletion-of (subject) (concatenate 'string (ksa-subject subject) "/deletion"))
(defun ksx-operation (id) (concatenate 'string +ksx-operations+ "/" id))
(defun ksx-resumption-of (id) (concatenate 'string (ksx-operation id) "/resumption"))

(defun ksx-body (password) (format nil "{\"current_password\":\"~A\"}" password))

(defun ksx-call (function &optional pairs)
  "KSI-CALL for FUNCTION, which gets the same, while no deletion worker takes an operation."
  (ksc-call-without-deletions (lambda () (ksi-call function pairs))))

(defun ksx-administrator! (path subject)
  (kss-execute! path "INSERT INTO account_permissions VALUES (?, 'admin')" subject))

(defun ksx-delete-own (port headers &optional (password *ks-password*))
  "The status, the headers and the body of one own deletion."
  (ks-request port :post +ksx-own+ :headers headers :body (ksx-body password)))

(defun ksx-refused! (expected code port headers &optional (password *ks-password*))
  "One own deletion is answered EXPECTED with CODE and no Set-Cookie. Its headers."
  (multiple-value-bind (status answered body) (ksx-delete-own port headers password)
    (is eql expected status)
    (is equal code (ksi-member body "code"))
    (is equal nil (ksi-header answered "set-cookie"))
    answered))

(defun ksx-code (method port target headers)
  "The status of a request without a body, and the code of its Problem, if any."
  (multiple-value-call #'ksa-code (ks-request port method target :headers headers)))

(defun ksx-block! (path &optional (subject +ksi-ren+) (id subject))
  "SUBJECT waits for its deletion, whose operation ID is blocked."
  (kss-execute! path "UPDATE accounts SET state = 'deletion-pending' WHERE subject = ?" subject)
  (kss-execute! path "INSERT INTO deletion_operations (id, subject, requested_by, state, attempts, finalization_failures, process_recoveries, reason, created_at_ms) VALUES (?, ?, 'owner', 'blocked', 1, 0, 0, 'database_unavailable', 1)"
                id subject)
  (kss-execute! path "INSERT INTO deletion_participants (operation, participant, status, failures) VALUES (?, 'archives', 'unacknowledged', 10)"
                id))

;;; One's own

(define-test nobody-comes-in-once-an-own-deletion-is-accepted-and-its-key-leaves-nothing
  ;; ADR 0012 AC 2, AC 11 and AC 12; ADR 0014 AC 48 and AC 49.
  ;; WATCHED: the key kept; the account left active. A bearer that is not revoked is refused here all the
  ;; same, by the state of its account: Koseki's own tests look at the rows
  (ksx-call
   (lambda (application port events path hasher)
     (declare (ignore events hasher))
     (ksi-add-account! path +ksi-ren+ "ren" :phc (ksi-hash application))
     (let ((hana (ks-keyed "one" (ks-session-headers port "hana")))
           (other (ks-session-headers port "hana"))
           (token (ks-add-api-token! application path :id (ksd-number 1)))
           (ren (ks-session-headers port "ren")))
       (flet ((me (headers)
                (values (ks-request port :get "/api/v1/accounts/me" :headers headers))))
         (is equal '(200 200 200 200) (mapcar #'me (list hana other token ren)))
         (multiple-value-bind (status headers body) (ksx-delete-own port hana)
           (is eql 202 status)
           (is equal (konbini.service.koseki.http:cleared-session-cookie)
               (ksi-header headers "set-cookie"))
           (is equal "private, no-store" (ksi-header headers "cache-control"))
           (is equal nil (ksi-header headers "location"))
           (is equal (ks-rows path "SELECT id, subject, requested_by, state FROM deletion_operations")
               (list (list (ksi-member body "operation_id") +ks-subject+ "owner" "pending")))
           (is equal (list (list +ks-subject+ (ksi-member body "operation_id") +ks-subject+
                                 (ksi-header headers "x-request-id")))
               (ks-rows path "SELECT subject, resource, actor, request_id FROM audit_events WHERE kind = 'deletion_requested'")))
         (ksx-refused! 401 "unauthorized" port hana)
         (is equal '(401 401 401 200) (mapcar #'me (list hana other token ren))))
       (is eql 401 (ks-sign-in port "hana" *ks-password*))
       (is = 0 (ksi-count path "idempotency_records"))
       (is = 1 (ksi-count path "deletion_operations"))))))

(define-test either-deletion-has-the-participants-of-the-running-build
  ;; ADR 0012 AC 16: the list that the application gives Koseki's constructor. It is that of the full
  ;; profile with its archives: KS-PROFILE has no participant.
  ;; WATCHED: an own deletion without a participant
  (ksc-call-without-deletions
   (lambda ()
     (call-with-spine-directory
      (lambda (directory)
        (ctf-call-with-application
         directory '()
         (lambda (application port)
           (let ((path (concatenate 'string directory "koseki.db"))
                 (participants (konbini.service.koseki:service-deletion-participants
                                (spine-service application "koseki"))))
             (is = 1 (length participants))
             (ksi-add-account! path +ks-subject+ "hana" :phc (ksi-hash application))
             (ksi-add-account! path +ksi-ren+ "ren" :phc (ksi-hash application))
             (ksx-administrator! path +ksi-ren+)
             (ksi-add-account! path +ksi-aki+ "aki")
             (is eql 202 (ksx-delete-own port (ks-session-headers port "hana")))
             (is equal '(202) (ksx-code :post port (ksx-deletion-of +ksi-aki+)
                                        (ks-session-headers port "ren")))
             (is equal (list (list +ks-subject+ (first participants) "unacknowledged" 0)
                             (list +ksi-aki+ (first participants) "unacknowledged" 0))
                 (ks-rows path "SELECT o.subject, participant, status, failures FROM deletion_participants JOIN deletion_operations o ON o.id = operation ORDER BY o.subject"))))
         :authenticator nil))))))

(define-test a-wrong-password-of-an-own-deletion-is-counted-and-the-last-administrator-s-is-not
  ;; ADR 0014 AC 21; the owner's answer 13A. WATCHED: the unit of a wrong password
  ;; refunded; that of the last administrator kept; the budget asked before the validation
  (ksx-call
   (lambda (application port events path hasher)
     (declare (ignore application events hasher))
     (let ((hana (ks-session-headers port "hana")))
       (ksx-administrator! path +ks-subject+)
       (dotimes (index 4) (ksx-refused! 409 "last_admin" port hana))
       (dotimes (index 4)
         (is eql 422 (ks-request port :post +ksx-own+ :headers hana :body "{}")))
       (dotimes (index 3) (ksx-refused! 403 "forbidden" port hana "another password~~~"))
       (true (ksi-header (ksx-refused! 429 "rate_limited" port hana) "retry-after"))
       ;; the body is judged first, also when there is no room
       (is eql 422 (ks-request port :post +ksx-own+ :headers hana :body "{}"))
       ;; the two keys are those of a sign-in
       (is eql 429 (ks-sign-in port "hana" *ks-password*))
       (is = 0 (ksi-count path "deletion_operations"))
       (is equal '("session_issued") (kso-kinds path))))
   '(("koseki.auth.max-failures-per-login-and-client" . "3"))))

(define-test an-own-deletion-whose-session-or-account-ends-during-the-hash-is-401
  ;; PWD-05; MD-KOS-11. WATCHED: the session not asked again in the transaction
  (dolist (change '("UPDATE sessions SET revoked_at_ms = 1"
                    "UPDATE accounts SET state = 'disabled'"))
    (ksx-call
     (lambda (application port events path hasher)
       (declare (ignore application events))
       (let ((hana (ks-session-headers port "hana")))
         (setf (ksi-hasher-before-verify hasher) (lambda () (kss-execute! path change)))
         (ksx-refused! 401 "unauthorized" port hana)
         (is = 0 (ksi-count path "deletion_operations")))))))

(define-test of-an-own-deletion-and-an-administrator-s-at-once-there-is-one
  ;; The administrator's commits while the owner's password is verified
  (ksx-call
   (lambda (application port events path hasher)
     (declare (ignore events))
     (ksi-add-account! path +ksi-ren+ "ren" :phc (ksi-hash application))
     (ksx-administrator! path +ksi-ren+)
     (let ((hana (ks-session-headers port "hana"))
           (ren (ks-session-headers port "ren"))
           (told nil))
       (setf (ksi-hasher-before-verify hasher)
             (lambda ()
               (setf told (ksx-code :post port (ksx-deletion-of +ks-subject+) ren))))
       (ksx-refused! 401 "unauthorized" port hana)
       (is equal '(202) told)
       (is equal '(("administrator"))
           (ks-rows path "SELECT requested_by FROM deletion_operations"))))))

(define-test an-own-deletion-that-cannot-be-made-now-counts-nothing
  ;; WATCHED: the ticket kept when no slot is free
  (ksx-call
   (lambda (application port events path hasher)
     (declare (ignore hasher))
     (kss-shorten! application)
     (let* ((hana (ks-session-headers port "hana"))
            (service (spine-service application "koseki")))
       (konbini.service.koseki:with-hash-slot
           (slot (konbini.service.koseki:koseki-password-hasher service))
         (true slot)
         (dotimes (index 4)
           (is equal "1" (ksi-header (ksx-refused! 503 "service_unavailable" port hana)
                                     "retry-after"))))
       (bz-call-holding-write! path
                               (lambda ()
                                 (dotimes (index 4)
                                   (ksx-refused! 503 "service_unavailable" port hana))))
       (kss-execute! path "CREATE TRIGGER no_row BEFORE INSERT ON deletion_operations BEGIN SELECT RAISE(ABORT, 'no'); END")
       (dotimes (index 4) (ksx-refused! 500 "internal_error" port hana))
       (kss-execute! path "DROP TRIGGER no_row")
       (is equal '() (bz-events-of events "deletion_request_failed"))
       (is = 0 (konbini.service.koseki:tracked-entry-count
                (konbini.service.koseki:koseki-attempt-budget service)))
       (is equal '("active") (first (ks-rows path "SELECT state FROM accounts")))
       (is eql 202 (ksx-delete-own port hana))))
   '(("koseki.auth.max-failures-per-login-and-client" . "3")
     ("koseki.auth.max-concurrent-hashes" . "1")
     ("koseki.auth.hash-wait-ms" . "100")
     ("koseki.database.pool-size" . "1")
     ("koseki.database.checkout-timeout-ms" . "100")
     ("koseki.database.readiness-timeout-ms" . "100"))))

;;; The administration

(defun ksx-stored (path)
  "Every row that a refused request of a deletion could have written. Not the credentials: the use of one
is noted."
  (mapcar (lambda (table) (ks-rows path (format nil "SELECT * FROM ~A ORDER BY 1, 2" table)))
          '("accounts" "account_permissions" "deletion_operations" "deletion_participants"
            "audit_events" "idempotency_records")))

(define-test a-token-asks-for-no-deletion-and-may-read-and-resume-one
  ;; ADR 0014 AC 14 and AC 16: 403 before 404, 409 and 422.
  ;; WATCHED: the principal (:session) left out of the manifest: nothing starts, since the document says it
  (ksx-call
   (lambda (application port events path hasher)
     (declare (ignore events hasher))
     (ksx-administrator! path +ks-subject+)
     (ksi-add-account! path +ksi-ren+ "ren")
     (ksx-block! path)
     (let ((token (ks-add-api-token! application path :id (ksd-number 1) :permissions '("admin")))
           (before (ksx-stored path)))
       ;; one that is there, oneself and the last administrator, nobody, and no identifier
       (dolist (subject (list +ksi-ren+ +ks-subject+ +ks-nobody+ "x"))
         (is equal '(403 "forbidden")
             (ksx-code :post port (ksx-deletion-of subject) (ks-keyed "one" token)) "~A" subject))
       (is equal '(403 "forbidden")
           (multiple-value-call #'ksa-code
             (ks-request port :post +ksx-own+ :headers token :body "{}")))
       (is equal before (ksx-stored path))
       (is equal '(200) (ksx-code :get port +ksx-operations+ token))
       (is equal '(200) (ksx-code :get port (ksx-operation +ksi-ren+) token))
       (is equal '(202) (ksx-code :post port (ksx-resumption-of +ksi-ren+) token))
       (is equal (list (list "deletion_resumed" +ksi-ren+ +ksi-ren+ +ks-subject+))
           (ksd-kinds path))))))

(define-test the-deletions-are-for-an-administrator-alone
  ;; ADR 0014 AC 1. Its owner does not read the operation either
  (ksx-call
   (lambda (application port events path hasher)
     (declare (ignore events hasher))
     (ksi-add-account! path +ksi-ren+ "ren")
     (ksx-block! path)
     (let ((session (ks-session-headers port "hana"))
           (token (ks-add-api-token! application path :id (ksd-number 1))))
       (dolist (request (list (list :post (ksx-deletion-of +ksi-ren+))
                              (list :post (ksx-deletion-of +ks-subject+))
                              (list :get +ksx-operations+)
                              (list :get (ksx-operation +ksi-ren+))
                              (list :get (ksx-operation +ks-nobody+))
                              (list :post (ksx-resumption-of +ksi-ren+))))
         (destructuring-bind (method target) request
           (is equal '(401 "unauthorized") (ksx-code method port target (list (ct-origin))))
           (is equal '(403 "forbidden") (ksx-code method port target session) "~A" target)
           (is equal '(403 "forbidden") (ksx-code method port target token) "~A" target)))
       (is = 1 (ksi-count path "deletion_operations"))
       (is equal '(("blocked")) (ks-rows path "SELECT state FROM deletion_operations"))))))

(define-test an-administrator-deletes-an-account-and-follows-it
  ;; KAC-07, KAC-10; the owner's answers 5A and 6A. WATCHED: no Location; the second
  ;; request a conflict
  (ksx-call
   (lambda (application port events path hasher)
     (declare (ignore events hasher))
     (ksx-administrator! path +ks-subject+)
     (ksi-add-account! path +ksi-ren+ "ren" :phc (ksi-hash application))
     (let ((hana (ks-session-headers port "hana"))
           (ren (ks-session-headers port "ren")))
       (flet ((ask (headers)
                (multiple-value-bind (status headers body)
                    (ks-request port :post (ksx-deletion-of +ksi-ren+) :headers headers)
                  (is eql 202 status)
                  (is equal nil (ksi-header headers "set-cookie"))
                  (let ((id (ksi-member body "operation_id")))
                    (is equal (ksx-operation id) (ksi-header headers "location"))
                    id))))
         (let ((id (ask (ks-keyed "one" hana))))
           (is equal (list id id id)
               (list (ask (ks-keyed "one" hana)) (ask (ks-keyed "two" hana)) (ask hana)))
           (is eql 401 (ks-request port :get "/api/v1/accounts/me" :headers ren))
           ;; what the administrator sees: the account with its name, and the operation
           (let ((account (nth-value 2 (ks-request port :get (ksa-subject +ksi-ren+) :headers hana))))
             (is equal "deletion_pending" (ksi-member account "state"))
             (is equal "ren" (ksi-member account "login_name"))
             (is = 0 (length (ksi-member account "permissions"))))
           (multiple-value-bind (status headers body)
               (ks-request port :get (ksx-operation id) :headers hana)
             (is eql 200 status)
             (is equal nil (ksi-header headers "etag"))
             (is equal (list id +ksi-ren+ "pending" "administrator" :null :null)
                 (mapcar (lambda (name) (ksi-member body name))
                         '("id" "subject_id" "state" "trigger" "reason" "completed_at")))
             (true (search body (nth-value 2 (ks-request port :get +ksx-operations+
                                                         :headers hana)))))
           ;; nothing but the deletion happens to the account from here on
           (is equal '(409 "conflict")
               (ksx-code :post port (concatenate 'string (ksa-subject +ksi-ren+) "/password-setups")
                         hana))
           ;; its name is held
           (is eql 409 (ksc-post port hana (ksc-body "ren")))
           (is equal (list (list "deletion_requested" +ksi-ren+ id +ks-subject+))
               (ksd-kinds path))
           (is equal (list (list +ksi-ren+) (list +ksi-ren+))
               (ks-rows path "SELECT about_subject FROM idempotency_record_subjects"))))))))

(define-test an-administrator-who-deletes-their-own-account-is-signed-out
  ;; WATCHED: the cookie left; the last administrator let go
  (ksx-call
   (lambda (application port events path hasher)
     (declare (ignore application events hasher))
     (ksx-administrator! path +ks-subject+)
     (ksi-add-account! path +ksi-ren+ "ren")
     (let ((hana (ks-session-headers port "hana")))
       (multiple-value-bind (status headers body)
           (ks-request port :post (ksx-deletion-of +ks-subject+) :headers (ks-keyed "one" hana))
         (is eql 409 status)
         (is equal "last_admin" (ksi-member body "code"))
         (is equal nil (ksi-header headers "set-cookie")))
       (ksd-second-administrator! path)
       (multiple-value-bind (status headers body)
           (ks-request port :post (ksx-deletion-of +ks-subject+) :headers (ks-keyed "one" hana))
         (is eql 202 status)
         (is equal (ksx-operation (ksi-member body "operation_id")) (ksi-header headers "location"))
         (is equal (konbini.service.koseki.http:cleared-session-cookie)
             (ksi-header headers "set-cookie")))
       (is equal '(401 "unauthorized")
           (ksx-code :post port (ksx-deletion-of +ks-subject+) (ks-keyed "one" hana)))
       ;; and Ren is the last now
       (let ((ren (ks-session-headers port "ren")))
         (is equal '(409 "last_admin") (ksx-code :post port (ksx-deletion-of +ksi-ren+) ren))
         (is equal '(202) (ksx-code :post port (ksx-deletion-of +ks-subject+) ren)))))))

(define-test nothing-of-a-deletion-shows-or-keeps-a-secret-or-a-name
  ;; WATCHED: the login name in the event of the log and in the stored answer; the password left on a
  ;; refusal
  (ksx-call
   (lambda (application port events path hasher)
     (ksi-add-account! path +ksi-ren+ "canary-name" :phc (ksi-hash application))
     (ksx-administrator! path +ks-subject+)
     (let ((hana (ks-session-headers port "hana"))
           (ren (ks-session-headers port "canary-name"))
           (answers '()))
       (flet ((ask! (expected method target headers &optional body)
                (let ((answer (multiple-value-list
                               (ks-request port method target :headers headers :body body))))
                  (is eql expected (first answer) "~A" target)
                  (push answer answers)
                  answer)))
         (let ((made (kso-call-made
                      'konbini.service.koseki:make-password
                      (lambda ()
                        (ask! 403 :post +ksx-own+ ren (ksx-body "canary~~~wrong-password"))
                        (ask! 202 :post +ksx-own+ ren (ksx-body *ks-password*))))))
           (is = 2 (length made))
           (dolist (password made)
             (true (kso-wiped? (lambda ()
                                 (konbini.service.koseki:password-problem
                                  password (konbini.service.koseki:make-blocklist "")))))))
         (let ((id (ksi-member (third (first answers)) "operation_id")))
           (ask! 202 :post (ksx-deletion-of +ksi-ren+) (ks-keyed "one" hana))
           (kss-execute! path "UPDATE deletion_operations SET state = 'blocked', reason = 'database_unavailable', next_due_ms = NULL")
           (ask! 202 :post (ksx-resumption-of id) (ks-keyed "two" hana))
           (ask! 200 :get (ksx-operation id) hana)
           (ask! 200 :get +ksx-operations+ hana)))
       (let ((secrets (list "canary~~~" (subseq (cdr (first ren)) (- (length (cdr (first ren))) 43))
                            (cdr (second ren)))))
         (dolist (secret (append (list "canary-name") secrets
                                 (alexandria:hash-table-keys (ksi-hasher-hashes hasher))))
           (false (st-holds? answers secret))
           (false (st-holds? (funcall events) secret)))
         (dolist (secret secrets) (false (ks-database-holds? path secret))))
       ;; the name stands in the account alone, until the finalization
       (dolist (table '("deletion_operations" "deletion_participants" "audit_events"
                        "idempotency_records" "idempotency_record_subjects"))
         (false (search "canary" (ksx-text (ks-rows path (format nil "SELECT * FROM ~A" table))))
                "~A" table))))))

;;; The document

(defun ksx-requests ()
  "(METHOD TARGET OPERATION-ID BODY) of each operation of this file. The account is Ren's and the
identifier of its operation is Ren's too."
  (list (list :post +ksx-own+ "accounts.deleteOwnAccount" (ksx-body *ks-password*))
        (list :post (ksx-deletion-of +ksi-ren+) "accounts.requestDeletion")
        (list :get +ksx-operations+ "accounts.listDeletionOperations")
        (list :get (ksx-operation +ksi-ren+) "accounts.getDeletionOperation")
        (list :post (ksx-resumption-of +ksi-ren+) "accounts.resumeDeletion")))

(defun ksx-answers! (recorder application port path)
  "What the handlers answer, and what is refused of a body alone. Hana is the only administrator, and Ren's
deletion is blocked."
  (let ((hana (ks-session-headers port "hana"))
        (good (ksx-body *ks-password*)))
    (labels ((check! (status method target id &key body (headers hana) expect)
               (ct-check! recorder port method target status id
                          :body body :headers (append (and body (ct-post-headers)) headers)
                          :expect-request expect))
             (own! (status body &rest options)
               (apply #'check! status :post +ksx-own+ "accounts.deleteOwnAccount" :body body options))
             (ask! (status subject &rest options)
               (apply #'check! status :post (ksx-deletion-of subject) "accounts.requestDeletion"
                      options))
             (read! (status id)
               (check! status :get (ksx-operation id) "accounts.getDeletionOperation"))
             (resume! (status id &rest options)
               (apply #'check! status :post (ksx-resumption-of id) "accounts.resumeDeletion" options)))
      (own! 400 "{")
      (ct-check! recorder port :post +ksx-own+ 415 "accounts.deleteOwnAccount"
                 :headers (cons (cons "Content-Type" "text/plain") hana) :body "hello")
      (own! 422 "{}")
      (own! 422 "[]")
      (own! 403 "{\"current_password\":\"no\"}")
      (own! 403 good :headers (remove "X-CSRF-Token" hana :key #'car :test #'string=))
      (own! 409 good)
      (konbini.service.koseki:with-hash-slot
          (slot (konbini.service.koseki:koseki-password-hasher (spine-service application "koseki")))
        (true slot)
        (is equal "1" (ksi-header (own! 503 good) "retry-after")))
      (ask! 404 +ks-nobody+)
      (ask! 409 +ks-subject+)
      (read! 200 +ksi-ren+)
      (read! 404 +ks-nobody+)
      (check! 200 :get +ksx-operations+ "accounts.listDeletionOperations")
      (check! 200 :get (concatenate 'string +ksx-operations+ "?limit=1&state=blocked")
              "accounts.listDeletionOperations")
      (check! 422 :get (concatenate 'string +ksx-operations+ "?state=x&limit=0")
              "accounts.listDeletionOperations")
      (check! 422 :get (concatenate 'string +ksx-operations+ "?cursor=x")
              "accounts.listDeletionOperations" :expect :unjudged)
      (resume! 404 +ks-nobody+)
      ;; the second is the first answer again
      (resume! 202 +ksi-ren+ :headers (ks-keyed "one" hana))
      (resume! 202 +ksi-ren+ :headers (ks-keyed "one" hana))
      (resume! 409 +ksi-ren+)
      (read! 200 +ksi-ren+)
      ;; an operation that is there, a new one, and one's own, which clears the cookie
      (ask! 202 +ksi-ren+ :headers (ks-keyed "one" hana))
      (ksi-add-account! path +ksi-aki+ "aki" :phc (ksi-hash application))
      (ksx-administrator! path +ksi-aki+)
      (let ((aki (ks-session-headers port "aki")))
        (own! 202 good)
        (own! 401 good)
        (ksi-add-account! path +ksi-yui+ "yui" :phc (ksi-hash application))
        (ksx-administrator! path +ksi-yui+)
        (ask! 202 +ksi-aki+ :headers aki)
        (ask! 401 +ksi-aki+ :headers aki))
      ;; the budget's own 429
      (let ((yui (ks-session-headers port "yui")))
        (dotimes (index 3) (own! 403 "{\"current_password\":\"no\"}" :headers yui))
        (let ((wait (parse-integer (ksi-header (own! 429 good :headers yui) "retry-after"))))
          (true (<= 1 wait 900) "~D" wait))))))

(define-test every-documented-answer-of-the-deletions-is-given-and-no-other
  ;; ADR 0008, "coverage gate": 64 entries. WATCHED: a status left out here
  (let ((recorder nil)
        (requests (ksx-requests))
        (pointers (ksl-owned-pointers
                   'every-documented-answer-of-the-deletions-is-given-and-no-other)))
    (flet ((call (function pairs)
             (ksx-call (lambda (application port events path hasher)
                         (declare (ignore events hasher))
                         (ksx-administrator! path +ks-subject+)
                         (ksi-add-account! path +ksi-ren+ "ren")
                         (ksx-block! path)
                         (funcall function application port path))
                       pairs)))
      (call (lambda (application port path)
              (setf recorder (make-ct-recorder :document (ct-document port)))
              (is = 64 (length (ks-ledger-findings recorder pointers)))
              (ct-large-heads! recorder port pointers)
              (ksx-answers! recorder application port path))
            '(("koseki.auth.max-concurrent-hashes" . "1")
              ("koseki.auth.hash-wait-ms" . "100")
              ("koseki.auth.max-failures-per-login-and-client" . "3")))
      ;; the one connection of the pool is taken for the 503
      (call (lambda (application port path)
              (declare (ignore path))
              (kso-refusals! recorder application port requests (ks-session-headers port "hana")))
            (remove "application.rate-limit.requests-per-minute" *kso-pairs*
                    :key #'car :test #'string=))
      (call (lambda (application port path)
              (declare (ignore application path))
              (kso-rate-limited! recorder port requests (ks-session-headers port "hana")))
            *kso-pairs*))
    (kso-insecure! recorder requests)
    (is equal '() (ks-ledger-findings recorder pointers))
    (is equal '() (ct-recorder-leaks recorder))))
