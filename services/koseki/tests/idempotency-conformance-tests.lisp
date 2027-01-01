(in-package #:konbini.service.koseki.tests)

;;;; The run of the group IDEMPOTENCY-GATE of konbini.lib.idempotency/conformance (ADR 0018, "Which
;;;; service runs which group": one run for the service) for the six operations that take a key. The
;;;; helpers are prefixed CONFORMING-; those with GATE- are of keyed-answer-tests.lisp.

(alexandria:define-constant +conforming-secret+ "credential_secret_not_replayable" :test #'string=)

(defun conforming-call-with-service (path clock function)
  "FUNCTION is given the started service. The database at PATH has the two accounts of the
adapter's subjects by then: both administrators, both signed in at the time of CLOCK."
  (with-connection (connection path)
    (dolist (row (list (list +store-subject+ "hana" 1) (list +store-other-subject+ "ren" 2)))
      (destructuring-bind (subject login-name number) row
        (store-account! connection :subject subject :login-name login-name :permissions '("admin"))
        (store-session! connection (store-keys) (store-credential (invariant-uuid number))
                        :subject subject :issued-at (funcall clock)))))
  (with-started-service (service ledger (service-of (slice-for path) :wall-clock clock))
    (funcall function service)))

(defun conforming-session (subject)
  "The identifier of the session of SUBJECT."
  (invariant-uuid (if (string= subject +store-subject+) 1 2)))

(defun conforming-route (operation-id)
  "The route of OPERATION-ID in the table of the service's two manifests."
  (flet ((entry (data) (list (cons :accounts (konbini.lib.http:read-route-manifest data)))))
    (find operation-id
          (konbini.lib.http:route-table-routes
           (konbini.lib.http:compose-route-table
            (konbini.lib.http:validate-mounts '((:accounts . "/api/v1/accounts")
                                                (:admin . "/api/v1/admin")))
            (entry (koseki-manifest)) :groups (entry (koseki-administration-manifest))))
          :key (lambda (route)
                 (konbini.lib.http:operation-id (konbini.lib.http:route-operation route)))
          :test #'string=)))

(defun conforming-stages (service route wrap)
  "The operation stages of ROUTE as its factory makes them, but for the gate, which WRAP is given."
  (sb-int:encapsulate 'koseki-gate 'conforming
                      (lambda (gate &rest arguments) (funcall wrap (apply gate arguments))))
  (unwind-protect
       (funcall (konbini.lib.http:operation-handler-factory (konbini.lib.http:route-operation route))
                service
                (list :url-builder (lambda (path) (concatenate 'string "/api/v1/accounts" path))))
    (sb-int:unencapsulate 'koseki-gate 'conforming)))

(defun conforming-application-stages (subject)
  "The stages of the application for a session of SUBJECT, an administrator."
  (flet ((pass (&rest values)
           (lambda (&rest arguments)
             (declare (ignore arguments))
             (values-list (cons :pass values)))))
    (konbini.lib.http:make-application-stages
     :admit (pass nil) :transport (pass nil) :rate-limit (pass nil)
     :authenticate (pass (fixture-request-context :subject-id subject :principal-kind :session
                                                  :permissions '(:admin))
                         (list :session-id (conforming-session subject))))))

(defun conforming-answer (outcome result)
  "The two values of RUN-REQUEST-STAGES as the suite takes an answer, the body as its octets."
  (if (or (eq :refused outcome) (typep result 'konbini.lib.http:refusal))
      (list :refused (konbini.lib.http:refusal-code result))
      (destructuring-bind (status headers body) result
        (list :answered status headers (utf-8 (write-json body))))))

(defun conforming-send (service operation-id subject key request wrap)
  "Take REQUEST, (PATH PATH-PARAMETERS BODY BEFORE), to its operation as the application does. BEFORE,
a function of no arguments, is called first."
  (destructuring-bind (path parameters body before) request
    (funcall before)
    (let* ((route (conforming-route operation-id))
           (octets (and body (utf-8 body))))
      (multiple-value-call #'conforming-answer
        (konbini.lib.http:run-request-stages
         (conforming-application-stages subject)
         (konbini.lib.http:make-request-head
          :content-length (and octets (length octets))
          :content-type (and octets "application/json") :idempotency-key key)
         :found
         :route route
         :request (list :method :post :path path :path-parameters parameters :query '()
                        :headers '() :request-id +store-request-id+)
         :operation-stages (conforming-stages service route wrap)
         :max-body-bytes 100000
         :read-chunk (lambda () (prog1 octets (setf octets nil))))))))

(defun conforming-execute! (service statement &rest parameters)
  (with-pooled-connection (connection (koseki-pool service))
    (apply #'execute! connection statement parameters)))

;;; The requests

(defun conforming-creation (service subject kind)
  "The request of accounts.createSubject. The refused one asks for a login name that is held."
  (declare (ignore service))
  (list "/api/v1/admin/accounts/subjects" '()
        (format nil "{\"login_name\":\"~A\",\"display_name\":\"Zoë\",\"permissions\":[]}"
                (if (eq :refused kind)
                    "ren"
                    ;; two subjects may ask for one kind
                    (format nil "~(~A~)-~A" kind
                            (if (string= subject +store-subject+) "one" "other"))))
        (constantly nil)))

(defun conforming-issue (service subject kind)
  "The request of accounts.createPasswordSetup. The refused one is for an account that is disabled."
  (let ((target (invariant-uuid (if (string= subject +store-subject+) 3 4))))
    (conforming-execute! service "INSERT OR IGNORE INTO accounts VALUES (?, ?, 'x', ?, 1, 1, 1)"
                         target target (if (eq :refused kind) "disabled" "active"))
    (list (format nil "/api/v1/admin/accounts/subjects/~A/password-setups" target)
          (list (cons "subject_id" target)) nil (constantly nil))))

(defun conforming-token (service subject kind)
  "The request of accounts.createApiToken. The refused one asks for a permission that the account
does not hold."
  (when (eq :refused kind)
    (conforming-execute! service "DELETE FROM account_permissions WHERE subject = ?" subject))
  (list "/api/v1/accounts/api-tokens" '()
        (format nil "{\"label\":\"~(~A~)\",\"permissions\":[~:[~;\"admin\"~]]}" kind
                (eq :refused kind))
        (constantly nil)))

(defun conforming-token-good! (service id subject &optional revoked-at)
  "Make the token ID of SUBJECT as it was before any rotation, or revoked at REVOKED-AT."
  (conforming-execute! service
                       "INSERT OR REPLACE INTO api_tokens (id, subject, verifier, generation, issued_at_ms, revoked_at_ms) VALUES (?, ?, zeroblob(32), 't2', 1, ?)"
                       id subject revoked-at))

(defun conforming-rotation (service subject kind)
  "The request of accounts.rotateApiToken. The refused one is for a token that was revoked.

The suite asks for a second success on one path, with another key or once the record has expired. A
rotated token is never good again, so the adapter makes the row good by its own SQL: in each request
that is built, and in one that is sent a whole window after. A retry inside the window finds the
token as the rotation left it."
  (let ((id (invariant-uuid (if (string= subject +store-subject+) 5 6)))
        (built-at (service-now service)))
    (conforming-token-good! service id subject (and (eq :refused kind) 1))
    (list (format nil "/api/v1/accounts/api-tokens/~A/rotation" id)
          (list (cons "token_id" id)) nil
          (lambda ()
            (when (<= +idempotency-window-ms+ (- (service-now service) built-at))
              (conforming-token-good! service id subject))))))

(defun conforming-deletion! (service target state)
  "Give the account TARGET, which is made when it is not there, the deletion operation of STATE, \"pending\" or
\"blocked\", in the place of any it has; or none and an active account when STATE is NIL."
  (flet ((run! (statement &rest parameters)
           (apply #'conforming-execute! service statement parameters)))
    (run! "INSERT OR IGNORE INTO accounts VALUES (?, ?, 'x', 'active', 1, 1, 1)" target target)
    (run! "UPDATE accounts SET state = ? WHERE subject = ?" (if state "deletion-pending" "active") target)
    (run! "DELETE FROM deletion_participants WHERE operation IN (SELECT id FROM deletion_operations WHERE subject = ?)"
          target)
    (run! "DELETE FROM deletion_operations WHERE subject = ?" target)
    (when state
      ;; its identifier is that of its subject
      (run! "INSERT INTO deletion_operations (id, subject, requested_by, state, attempts, finalization_failures, process_recoveries, next_due_ms, reason, created_at_ms) VALUES (?, ?, 'owner', ?, 1, 0, 0, ?, ?, 1)"
            target target state
            (if (string= "blocked" state) nil 1)
            (if (string= "blocked" state) "database_unavailable" nil)))))

(defun conforming-target (subject kind first)
  "The account that a request of SUBJECT and KIND is about: FIRST or the next one, and one beside those for
a request that changes nothing."
  (invariant-uuid (+ first (if (string= subject +store-subject+) 0 1) (if (eq :no-op kind) 2 0))))

(defun conforming-again (service target state)
  "The BEFORE of a request that ends the state it needs: a whole window after it was built, TARGET is made
as it was, as CONFORMING-ROTATION does with a token."
  (let ((built-at (service-now service)))
    (lambda ()
      (when (<= +idempotency-window-ms+ (- (service-now service) built-at))
        (conforming-deletion! service target state)))))

(defun conforming-deleted! (service target)
  "Make TARGET a deleted account: a completed operation, whose identifier is that of its subject, and a
tombstone."
  (conforming-execute! service "INSERT OR IGNORE INTO deletion_operations (id, subject, requested_by, state, attempts, finalization_failures, process_recoveries, created_at_ms, completed_at_ms) VALUES (?, ?, 'owner', 'completed', 1, 0, 0, 1, 2)"
                       target target)
  (conforming-execute! service "INSERT OR IGNORE INTO tombstones (subject, operation, deleted_at_ms) VALUES (?, ?, 2)"
                       target target))

(defun conforming-deletion-request (service subject kind)
  "The request of accounts.requestDeletion. The one that changes nothing is for a deleted account: for one
that still waits the record has its row about the account, and the suite takes that table for an effect
\(A-KEYED-REQUEST-MAKES-ONE-OPERATION-AND-KEEPS-ITS-FIRST-ANSWER has that case). The refused one is for a
subject that nobody has."
  (let ((target (if (eq :refused kind) (invariant-uuid 99) (conforming-target subject kind 11))))
    (ecase kind
      ((:first :second) (conforming-deletion! service target nil))
      (:no-op (conforming-deleted! service target))
      (:refused))
    (list (format nil "/api/v1/admin/accounts/subjects/~A/deletion" target)
          (list (cons "subject_id" target)) nil
          (if (member kind '(:first :second))
              (conforming-again service target nil)
              (constantly nil)))))

(defun conforming-resumption (service subject kind)
  "The request of accounts.resumeDeletion. The refused one is for an operation that is not blocked."
  (let ((target (conforming-target subject kind 15)))
    (conforming-deletion! service target (if (eq :refused kind) "pending" "blocked"))
    (list (format nil "/api/v1/admin/accounts/deletion-operations/~A/resumption" target)
          (list (cons "operation_id" target)) nil
          (if (eq :refused kind)
              (constantly nil)
              (conforming-again service target "blocked")))))

(defun conforming-build-request (service operation-id subject kind)
  (funcall (cond ((string= operation-id "accounts.createSubject") #'conforming-creation)
                 ((string= operation-id "accounts.createPasswordSetup") #'conforming-issue)
                 ((string= operation-id "accounts.createApiToken") #'conforming-token)
                 ((string= operation-id "accounts.rotateApiToken") #'conforming-rotation)
                 ((string= operation-id "accounts.requestDeletion") #'conforming-deletion-request)
                 ((string= operation-id "accounts.resumeDeletion") #'conforming-resumption))
           service subject kind))

(defun conforming-cleanup (service)
  "IDM-01 by the step of the maintenance run that does it."
  (with-pooled-connection (connection (koseki-pool service))
    (multiple-value-bind (absolute-ms idle-ms) (session-lifetimes service)
      (with-write-transaction (connection)
        (run-maintenance-batch! connection :idempotency-records
                                :now (service-now service) :retention-days 365
                                :absolute-ms absolute-ms :idle-ms idle-ms
                                :limit +maintenance-batch-rows+)))))

;;; The run. WATCHED: the second look left out; a refusal stored; the body left out of the digest;
;;; the record of another subject found

(defun conforming-adapter ()
  (flet ((secret (id without)
           (konbini.lib.idempotency.conformance:make-keyed-operation
            id :replay (list :refused +conforming-secret+) :without without)))
    (konbini.lib.idempotency.conformance:make-idempotency-adapter
     :manifests (list (koseki-manifest) (koseki-administration-manifest))
     :registry (koseki-registry)
     ;; each but the request of a deletion changes a row whenever it succeeds, so none of them has a
     ;; success that changes nothing
     :operations (list (konbini.lib.idempotency.conformance:make-keyed-operation
                        "accounts.createSubject" :replay :first-answer :without '(:no-op))
                       (secret "accounts.createPasswordSetup" '(:no-op :second))
                       (secret "accounts.createApiToken" '(:no-op))
                       (secret "accounts.rotateApiToken" '(:no-op :second))
                       (konbini.lib.idempotency.conformance:make-keyed-operation
                        "accounts.requestDeletion" :replay :first-answer :without '(:second))
                       (konbini.lib.idempotency.conformance:make-keyed-operation
                        "accounts.resumeDeletion" :replay :first-answer :without '(:no-op :second)))
     :call-with-service #'conforming-call-with-service
     :subjects (constantly (list +store-subject+ +store-other-subject+))
     :build-request #'conforming-build-request
     :send #'conforming-send
     :cleanup #'conforming-cleanup)))

(konbini.lib.test-support:define-conformance-run
    (konbini.lib.idempotency.conformance:idempotency-gate)
  :service "koseki" :adapter-label "service" :adapter (conforming-adapter))

;; What the run leaves out by a statement of the adapter. A line more is an assertion less.
(define-test what-the-run-of-the-idempotency-gate-leaves-out
  (is equal '(("accounts.createSubject" :no-op)
              ("accounts.createPasswordSetup" :no-op :second)
              ("accounts.createApiToken" :no-op)
              ("accounts.rotateApiToken" :no-op :second)
              ("accounts.requestDeletion" :second)
              ("accounts.resumeDeletion" :no-op :second))
      (konbini.lib.idempotency.conformance:idempotency-waivers (conforming-adapter))))

(defun conforming-runs (group)
  "The runs of GROUP in this package, each (SERVICE GROUP ADAPTER-LABEL)."
  (remove group
          (mapcar (lambda (run)
                    (list (konbini.lib.test-support:conformance-assignment-service run)
                          (konbini.lib.test-support:conformance-assignment-group run)
                          (konbini.lib.test-support:conformance-assignment-adapter run)))
                  (konbini.lib.test-support:conformance-runs "KONBINI.SERVICE.KOSEKI.TESTS"))
          :key #'second :test-not #'string=))

(define-test the-service-runs-the-idempotency-gate-once
  (is equal '(("koseki" "idempotency-gate" "service")) (conforming-runs "idempotency-gate")))
