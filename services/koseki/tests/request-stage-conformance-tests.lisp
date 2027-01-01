(in-package #:konbini.service.koseki.tests)

;;;; The run of the group REQUEST-STAGE-ORDER of konbini.lib.http/conformance for Koseki (ADR 0018,
;;;; "Request stages" and "Which service runs which group": one run for the service, so the adapter
;;;; joins the operations of the two manifests into one). The hashing is the tests' fake: the group
;;;; is about order. The helpers are prefixed STAGED-; those with CONFORMING- are of
;;;; idempotency-conformance-tests.lisp.
;;;;
;;;; A request of the adapter is a description. The adapter's :RUN makes what it needs, a new
;;;; database and a started service, takes the request to its operation and ends both, so no probe
;;;; finds what another one left, and nothing outlives the run, which has no place to end a service at.

;;; What each builder can make. An operation is left without :HANDLER-REFUSES when nothing but its
;;; lookup and its revision refuses it inside the handler (each of the four DELETEs), and in
;;; updateOwnAccount, whose one other refusal, unauthorized for an account that is gone or disabled
;;; since the authentication, comes before the revision on purpose (UPDATE-OWN-ACCOUNT-STAGES):
;;; the group cannot hold it. AN-OWNER-WHOSE-ACCOUNT-HAS-ENDED-IS-UNAUTHORIZED-BEFORE-ANYTHING-ELSE,
;;; of the application's tests, does.

(alexandria:define-constant +staged-defects+
    '(("accounts.createSession" :invalid-body :handler-refuses :unparsable-body :budget-spent
       :unkeyed-body)
      ("accounts.rotateSession" :handler-refuses)
      ("accounts.deleteSession" :missing-target)
      ("accounts.updateOwnAccount" :no-validator :invalid-body :stale-validator)
      ("accounts.changePassword" :invalid-body :handler-refuses :unparsable-body :budget-spent)
      ("accounts.deleteOwnAccount" :invalid-body :handler-refuses :unparsable-body :budget-spent)
      ("accounts.redeemPasswordSetup" :invalid-body :handler-refuses :unparsable-body
       :budget-spent :unkeyed-body)
      ("accounts.createApiToken" :invalid-body :handler-refuses :key-reused :repeated)
      ("accounts.rotateApiToken" :missing-target :handler-refuses :repeated :unknown-query)
      ("accounts.deleteApiToken" :missing-target)
      ("accounts.updateSubject" :no-validator :invalid-body :missing-target :stale-validator
       :handler-refuses :refused-by-rule :unparsable-body)
      ("accounts.createSubject" :invalid-body :handler-refuses :refused-by-rule :unparsable-body
       :key-reused :repeated)
      ("accounts.replaceSubjectState" :no-validator :invalid-body :missing-target
       :stale-validator :handler-refuses :refused-by-rule :unparsable-body)
      ("accounts.createPasswordSetup" :missing-target :handler-refuses :repeated :unknown-query)
      ("accounts.deleteSubjectSession" :missing-target :refused-by-rule)
      ("accounts.deleteSubjectApiToken" :missing-target :refused-by-rule)
      ("accounts.requestDeletion" :missing-target :handler-refuses :repeated :unknown-query)
      ("accounts.resumeDeletion" :missing-target :handler-refuses :repeated :unknown-query))
  :test #'equal
  :documentation "(OPERATION-ID DEFECT ...) of each mutating operation of the two manifests, in
their order.")

(defun staged-defects (operation-id)
  (rest (assoc operation-id +staged-defects+ :test #'string=)))

(defun staged-manifest ()
  "The operations of the two manifests as one."
  (konbini.lib.http:read-route-manifest
   (list :operations (append (getf (koseki-manifest) :operations)
                             (getf (koseki-administration-manifest) :operations)))))

;;; The request, as data

(defstruct (staged-request (:copier nil))
  "A request for the operation ID with DEFECTS, not sent yet: its PATH, the PARAMETERS of the path,
its HEADERS, its TEXT, a body or NIL, and its KEY, an Idempotency-Key or NIL."
  (id nil :read-only t)
  (defects nil :read-only t)
  (path nil :read-only t)
  (parameters nil :read-only t)
  (headers nil :read-only t)
  (text nil :read-only t)
  (key nil :read-only t))

(defun staged-target (id defects)
  "Two values: the path of a request and its parameters. Hana, +STORE-SUBJECT+, asks. A target that
is missing after a request that succeeded is the good one, which goes meanwhile (STAGED-ARRANGE!)."
  (let* ((missing? (and (member :missing-target defects) (not (member :repeated defects))))
         (own? (member :refused-by-rule defects))
         (ren +store-other-subject+))
    (labels ((one (number) (invariant-uuid (if missing? 99 number)))
             (answer (path &rest parameters) (values path parameters))
             (about-ren (below)
               (let ((subject (if missing? (one 99) ren)))
                 (answer (format nil "/api/v1/admin/accounts/subjects/~A~A" subject below)
                         (cons "subject_id" subject)))))
      (alexandria:eswitch (id :test #'string=)
        ("accounts.createSession" (answer "/api/v1/accounts/sessions"))
        ("accounts.rotateSession" (answer "/api/v1/accounts/sessions/current/rotation"))
        ("accounts.deleteSession" (answer (format nil "/api/v1/accounts/sessions/~A" (one 3))
                                          (cons "session_id" (one 3))))
        ("accounts.updateOwnAccount" (answer "/api/v1/accounts/me"))
        ("accounts.changePassword" (answer "/api/v1/accounts/me/password"))
        ("accounts.deleteOwnAccount" (answer "/api/v1/accounts/me/deletion"))
        ("accounts.redeemPasswordSetup" (answer "/api/v1/accounts/password-setups/redemption"))
        ("accounts.createApiToken" (answer "/api/v1/accounts/api-tokens"))
        ("accounts.rotateApiToken"
         (answer (format nil "/api/v1/accounts/api-tokens/~A/rotation" (one 5))
                 (cons "token_id" (one 5))))
        ("accounts.deleteApiToken" (answer (format nil "/api/v1/accounts/api-tokens/~A" (one 5))
                                           (cons "token_id" (one 5))))
        ("accounts.createSubject" (answer "/api/v1/admin/accounts/subjects"))
        ("accounts.updateSubject" (about-ren ""))
        ("accounts.replaceSubjectState" (about-ren "/state"))
        ("accounts.createPasswordSetup" (about-ren "/password-setups"))
        ("accounts.requestDeletion" (about-ren "/deletion"))
        ("accounts.resumeDeletion"
         (answer (format nil "/api/v1/admin/accounts/deletion-operations/~A/resumption" (one 9))
                 (cons "operation_id" (one 9))))
        ("accounts.deleteSubjectSession"
         (let ((subject (if own? +store-subject+ ren)) (session (one (if own? 3 4))))
           (answer (format nil "/api/v1/admin/accounts/subjects/~A/sessions/~A" subject session)
                   (cons "subject_id" subject) (cons "session_id" session))))
        ("accounts.deleteSubjectApiToken"
         (let ((subject (if own? +store-subject+ ren)) (token (one (if own? 5 6))))
           (answer (format nil "/api/v1/admin/accounts/subjects/~A/api-tokens/~A" subject token)
                   (cons "subject_id" subject) (cons "token_id" token))))))))

(defparameter *staged-new-password* "canary~~~new-password~~~")

(defun staged-setup-token ()
  "The credential of the setup token of Ren that every database here has."
  (store-token-credential :setup-token (invariant-uuid 7)))

(defun staged-members (id defects)
  "The members of the body of a request, an alist, or NIL for an operation that takes none. The
member of the budget's key is left out for :UNKEYED-BODY."
  (flet ((has? (defect) (member defect defects)))
    (let ((permissions (if (has? :refused-by-rule) #("admin") #())))
      (alexandria:switch (id :test #'string=)
        ("accounts.createSession"
         (append (unless (has? :unkeyed-body) '(("login_name" . "hana")))
                 (list (cons "password" (if (has? :handler-refuses)
                                            "another password~~~"
                                            *store-password*)))))
        ("accounts.updateOwnAccount" (list (cons "display_name" "Hana S.")))
        ("accounts.changePassword"
         (list (cons "current_password" (if (has? :handler-refuses)
                                            "another password~~~"
                                            *store-password*))
               (cons "new_password" *staged-new-password*)))
        ("accounts.deleteOwnAccount"
         (list (cons "current_password" (if (has? :handler-refuses)
                                            "another password~~~"
                                            *store-password*))))
        ("accounts.redeemPasswordSetup"
         (append (unless (has? :unkeyed-body)
                   (list (cons "token" (if (has? :handler-refuses)
                                           "konbini_setup_x"
                                           (credential-text (staged-setup-token))))))
                 (list (cons "new_password" *staged-new-password*))))
        ("accounts.createApiToken" (list (cons "label" "one") (cons "permissions" #())))
        ("accounts.updateSubject"
         (list (cons "login_name" (if (has? :handler-refuses) "mio" "ren2"))
               (cons "permissions" permissions)))
        ("accounts.createSubject"
         (list (cons "login_name" (if (has? :handler-refuses) "mio" "aki"))
               (cons "display_name" "Aki") (cons "permissions" permissions)))
        ("accounts.replaceSubjectState"
         (list (cons "state" (if (has? :refused-by-rule) "active" "disabled"))))))))

(defun staged-text (id defects)
  "The body, or NIL. One that is not valid has a member that the operation does not know, and is
otherwise good, so that a rule for a token still sees its own."
  (let ((members (staged-members id defects)))
    (cond ((null members) nil)
          ((member :unparsable-body defects) "{")
          (t (write-json (json-object-from-alist
                          (append members
                                  (and (member :invalid-body defects)
                                       (list (cons "more" 1))))))))))

(defun staged-entity-tag (id)
  "The entity tag of the account that ID changes, which is at its first revision."
  (account-entity-tag (store-make-account :subject (if (string= id "accounts.updateOwnAccount")
                                                       +store-subject+
                                                       +store-other-subject+))))

(defun staged-build-request (manifest numbers operation-id defects)
  "The three values of the adapter's :BUILD-REQUEST. NUMBERS, a function of no arguments, gives each
key its number."
  (unless (subsetp defects (staged-defects operation-id))
    (error 'type-error :datum defects :expected-type 'null))
  (let* ((operation (find operation-id (konbini.lib.http:manifest-operations manifest)
                          :key #'konbini.lib.http:operation-id :test #'string=))
         (text (staged-text operation-id defects))
         (chunks (and text (list (utf-8 text))))
         (if-match (and (eq :required (konbini.lib.http:operation-validator operation))
                        (not (member :no-validator defects))
                        (if (member :stale-validator defects)
                            "\"stale\""
                            (staged-entity-tag operation-id))))
         (key (and (eq :accepted (konbini.lib.http:operation-idempotency-key operation))
                   (format nil "key-~D" (funcall numbers)))))
    (multiple-value-bind (path parameters) (staged-target operation-id defects)
      (values (make-staged-request :id operation-id :defects defects :path path
                                   :parameters parameters :text text :key key
                                   :headers (and if-match (list (cons "if-match" if-match))))
              (konbini.lib.http:make-request-head
               :content-length (and text (length (first chunks)))
               :content-type (ecase (konbini.lib.http:operation-body operation)
                               (:none nil)
                               (:json "application/json")
                               (:merge-patch "application/merge-patch+json"))
               :if-match if-match :idempotency-key key)
              (and text (lambda () (pop chunks)))))))

;;; The world of one request

(defvar *staged-service* nil
  "The started service of the request that is on its way, or NIL. A request that overtakes another
one goes to the same service.")

(defun staged-rows! (service connection)
  "What every request finds. Hana asks: an administrator with a password, the session 1 that she
asks by, the session 3 and the token 5. Ren has the session 4, the token 6 and the setup token 7.
Mio has a login name and the blocked deletion operation 9."
  (let ((keys (koseki-verifier-keys service))
        (phc (with-hash-slot (slot (koseki-password-hasher service))
               (hash-password slot (make-password *store-password*)))))
    (store-account! connection :permissions '("admin") :phc phc)
    (store-account! connection :subject +store-other-subject+ :login-name "ren")
    (store-account! connection :subject (invariant-uuid 8) :login-name "mio"
                               :state "deletion-pending")
    (deletion-add! connection :id (invariant-uuid 9) :subject (invariant-uuid 8) :state "blocked"
                              :participants '())
    (dolist (row (list (list 1 +store-subject+) (list 3 +store-subject+)
                       (list 4 +store-other-subject+)))
      (store-session! connection keys (store-credential (invariant-uuid (first row)))
                      :subject (second row)))
    (dolist (row (list (list 5 +store-subject+) (list 6 +store-other-subject+)))
      (staged-token! connection keys (first row) (second row)))
    (store-setup-token! connection keys (staged-setup-token) :subject +store-other-subject+)))

(defun staged-token! (connection keys number subject)
  (store-api-token! connection keys (store-token-credential :api-token (invariant-uuid number))
                    :subject subject))

(defun staged-administrator! (connection)
  "Make Ren an administrator with a password."
  (execute! connection "INSERT INTO account_permissions VALUES (?, 'admin')" +store-other-subject+)
  (execute! connection "INSERT INTO password_credentials SELECT ?, phc, 1 FROM password_credentials"
            +store-other-subject+))

(defun staged-refuse! (service connection id)
  "Make the handler of ID refuse, where the request itself does not make it."
  (alexandria:switch (id :test #'string=)
    ;; ended since the authentication
    ("accounts.rotateSession"
     (execute! connection "UPDATE sessions SET revoked_at_ms = 1 WHERE id = ?" (invariant-uuid 1)))
    ;; with the token 5 as many as the setting allows
    ("accounts.createApiToken"
     (dolist (number '(10 11))
       (staged-token! connection (koseki-verifier-keys service) number +store-subject+)))
    ("accounts.rotateApiToken"
     (execute! connection "UPDATE api_tokens SET revoked_at_ms = 1 WHERE id = ?"
               (invariant-uuid 5)))
    ("accounts.createPasswordSetup"
     (execute! connection "UPDATE accounts SET state = 'disabled' WHERE subject = ?"
               +store-other-subject+))
    ("accounts.replaceSubjectState"
     (execute! connection "UPDATE accounts SET state = 'deletion-pending' WHERE subject = ?"
               +store-other-subject+))
    ;; Ren is the last administrator
    ("accounts.requestDeletion"
     (execute! connection "UPDATE accounts SET state = 'disabled' WHERE subject = ?" +store-subject+)
     (staged-administrator! connection))
    ;; Mio's operation is not blocked
    ("accounts.resumeDeletion"
     (execute! connection "UPDATE deletion_operations SET state = 'pending', reason = NULL, next_due_ms = 1"))))

(defun staged-remove-target! (connection id)
  "Take away what the request that succeeded acted on: for two operations it is Ren's account."
  (alexandria:eswitch ((if (string= id "accounts.requestDeletion") "accounts.createPasswordSetup" id)
                       :test #'string=)
    ("accounts.rotateApiToken"
     (execute! connection "DELETE FROM api_tokens WHERE id = ?" (invariant-uuid 5)))
    ("accounts.resumeDeletion"
     (execute! connection "DELETE FROM deletion_operations WHERE id = ?" (invariant-uuid 9)))
    ("accounts.createPasswordSetup"
     (execute! connection "DELETE FROM idempotency_record_subjects WHERE about_subject = ?"
               +store-other-subject+)
     (dolist (table '("password_setup_tokens" "sessions" "api_tokens" "accounts"))
       (execute! connection (format nil "DELETE FROM ~A WHERE subject = ?" table)
                 +store-other-subject+)))))

(defun staged-spend-budget! (service id)
  "Fail until the key of ID's budget has no unit left. The suite's transport stage passes no
address, which counts as one client."
  (let ((budget (koseki-attempt-budget service)))
    (nlet next ()
      (let ((ticket (apply #'reserve-attempt! budget nil
                           (and (string/= id "accounts.redeemPasswordSetup")
                                '(:login-name "hana")))))
        (when ticket
          (settle-attempt! budget ticket :failed)
          (next))))))

(defun staged-send-first! (service send request text)
  "Send REQUEST with the body TEXT, and see it succeed: what the record of its key is made by."
  (multiple-value-bind (kind result)
      (funcall send service request
               (konbini.lib.http:make-request-head
                :content-length (and text (length text))
                :content-type (and text "application/json")
                :idempotency-key (staged-request-key request))
               (let ((chunks (and text (list (utf-8 text))))) (and text (lambda () (pop chunks)))))
    (unless (and (eq :handled kind) (consp result))
      (error "the first request of ~A came back ~A" (staged-request-id request) kind))))

(defun staged-arrange! (service send request)
  "Make true in the world of SERVICE what the defects of REQUEST say of it."
  (let ((id (staged-request-id request))
        (defects (staged-request-defects request)))
    (flet ((has? (defect) (member defect defects)))
      (with-connection (connection (staged-path-of service))
        (staged-rows! service connection)
        ;; or Hana, the last administrator, could not delete her own account
        (when (string= id "accounts.deleteOwnAccount") (staged-administrator! connection))
        (when (has? :handler-refuses) (staged-refuse! service connection id))
        (when (has? :key-reused)
          (staged-send-first! service send request
                              (write-json
                               (json-object-from-alist
                                (if (string= id "accounts.createSubject")
                                    '(("login_name" . "yui") ("display_name" . "Yui")
                                      ("permissions" . #()))
                                    '(("label" . "other") ("permissions" . #())))))))
        (when (has? :repeated)
          (staged-send-first! service send request (staged-request-text request))
          (when (has? :missing-target) (staged-remove-target! connection id))))
      (when (has? :budget-spent) (staged-spend-budget! service id)))))

(defun staged-path-of (service)
  (konbini.service.koseki::%setting service "database.path"))

(defun staged-context (kind)
  (fixture-request-context :subject-id +store-subject+ :principal-kind kind
                           :permissions '(:admin)))

;;; To the operation

(defun staged-stages (service route wrap)
  "CONFORMING-STAGES of ROUTE, with the private value that the authentication of Koseki passes
beside the context: the suite's own authentication passes none, and an operation on the
session that asks would find no session."
  (let ((private (list :session-id (invariant-uuid 1))))
    (sb-int:encapsulate
     'konbini.lib.http:make-operation-stages 'staged
     (lambda (next &rest arguments &key handler private-value? &allow-other-keys)
       (if private-value?
           (apply next :handler (lambda (&rest given)
                                  (apply handler (append (butlast given) (list private))))
                  arguments)
           (apply next arguments))))
    (unwind-protect (conforming-stages service route wrap)
      (sb-int:unencapsulate 'konbini.lib.http:make-operation-stages 'staged))))

(defun staged-send (service route wrap application-stages head request read-chunk max-body-bytes)
  "The two values of RUN-REQUEST-STAGES for REQUEST, by the service's own stages."
  (konbini.lib.http:run-request-stages
   application-stages head :found
   :route route
   :request (list :method (konbini.lib.http:operation-method
                           (konbini.lib.http:route-operation route))
                  :path (staged-request-path request)
                  :path-parameters (staged-request-parameters request)
                  :query (and (member :unknown-query (staged-request-defects request))
                              '(("colour" . "red")))
                  :headers (staged-request-headers request)
                  :request-id +store-request-id+)
   :operation-stages (staged-stages service route wrap)
   :max-body-bytes max-body-bytes :read-chunk read-chunk))

(defun staged-units (service)
  "The units that the budget of SERVICE holds, kept or reserved, over all keys."
  (reduce #'+ (konbini.service.koseki::attempt-budget-%order (koseki-attempt-budget service))
          :key (lambda (node) (entry-count (konbini.service.koseki::%node-entry node)))))

(defun staged-records (service)
  (with-connection (connection (staged-path-of service))
    (values (query-value connection "SELECT count(*) FROM idempotency_records"))))

(defun staged-start! (service ledger)
  "START-SERVICE! without the two workers, which have nothing to do here: a stop waits for their
threads, and that would be most of the run."
  (sb-int:encapsulate 'konbini.service.koseki::%start-worker! 'staged (constantly nil))
  (unwind-protect (start-service! service (open-context) ledger)
    (sb-int:unencapsulate 'konbini.service.koseki::%start-worker! 'staged)))

(defun staged-call-with-service (template function)
  "FUNCTION is given a started service on a new database. TEMPLATE, a list of one place, keeps the
octets of an empty one: to migrate one for each request would be most of the run."
  (with-path (path)
    (if (car template)
        (with-open-file (stream path :direction :output :element-type '(unsigned-byte 8))
          (write-sequence (car template) stream))
        (progn (migrate! path)
               ;; whoever closes a database last leaves nothing in its log
               (setf (car template) (octets-of path))))
    (let ((service (service-of (slice-for path :settings
                                          '(("api-tokens.max-per-subject" . 3)
                                            ("auth.max-failures-per-client" . 3)
                                            ("auth.max-failures-per-login-and-client" . 3)))))
          (ledger (make-handle-ledger)))
      (unwind-protect
           (progn (staged-start! service ledger)
                  (funcall function service))
        (stop-and-release! service ledger)))))

(defun staged-adapter ()
  "One world for each request, so the units and the records that the requests left are summed here:
the suite looks at the difference that one request makes."
  (let ((manifest (staged-manifest))
        (routes (make-hash-table :test 'equal))
        (template (list nil))
        (fake (make-fake-argon2))
        (number 0) (units 0) (records 0))
    (labels ((route (id)
               (or (gethash id routes)
                   (setf (gethash id routes) (conforming-route id))))
             (first-send (service request head read-chunk)
               (staged-send service (route (staged-request-id request)) #'identity
                            (conforming-application-stages +store-subject+)
                            head
                            ;; good in itself, whatever is asked of the request it is for
                            (make-staged-request :id (staged-request-id request)
                                                 :path (staged-request-path request)
                                                 :parameters (staged-request-parameters request)
                                                 :key (staged-request-key request))
                            read-chunk 100000))
             (in-its-world (request thunk)
               ;; a request that overtakes another is in that one's world
               (if *staged-service*
                   (funcall thunk *staged-service*)
                   (call-with-opening
                    (lambda (open) (declare (ignore open)) (fake-argon2-value fake))
                    (lambda ()
                      (staged-call-with-service
                       template
                       (lambda (service)
                         (staged-arrange! service #'first-send request)
                         (let ((units-before (staged-units service))
                               (records-before (staged-records service)))
                           (multiple-value-prog1
                               (let ((*staged-service* service)) (funcall thunk service))
                             (incf units (- (staged-units service) units-before))
                             (incf records (- (staged-records service) records-before))))))))))
             (run (wrap id application-stages head request read-chunk max-body-bytes)
               (in-its-world request
                             (lambda (service)
                               (staged-send service (route id) wrap application-stages head request
                                            read-chunk max-body-bytes)))))
      (konbini.lib.http.conformance:make-request-stage-adapter
       :manifest manifest
       :run (lambda (&rest arguments) (apply #'run #'identity arguments))
       :build-request (lambda (id defects)
                        (staged-build-request manifest (lambda () (incf number)) id defects))
       :defects #'staged-defects
       :make-context (lambda () (staged-context :session))
       :make-token-context (lambda () (staged-context :api-token))
       :result-code (lambda (result)
                      (and (typep result 'konbini.lib.http:refusal)
                           (konbini.lib.http:refusal-code result)))
       :budget-units (lambda (id) (declare (ignore id)) units)
       :run-with-gate #'run
       :replay-code (lambda (id)
                      (and (not (member id '("accounts.createSubject" "accounts.requestDeletion"
                                          "accounts.resumeDeletion")
                                     :test #'string=))
                           +conforming-secret+))
       :record-count (lambda () records)))))

;;; The run

(konbini.lib.test-support:define-conformance-run
    (konbini.lib.http.conformance:request-stage-order)
  :service "koseki" :adapter-label "service" :adapter (staged-adapter))

(define-test the-service-runs-the-order-of-the-request-stages
  ;; WATCHED, in the run itself: the gate passes a repeated request, or a key used for another one;
  ;; the login name judged before the revision; If-Match not required, or looked at after the body;
  ;; a sign-in that takes no unit; the unit of a refused redemption kept
  (is equal '(("koseki" "request-stage-order" "service"))
      (conforming-runs "request-stage-order")))

;; What the run leaves out. A line more is an assertion less.
;; WATCHED: a defect that the adapter no longer makes; the rule for tokens of createSubject gone
(define-test what-the-run-of-the-order-of-the-stages-leaves-out
  ;; neither has a body, a validator or a query name: two good requests on one path are the same one
  (is equal '(("accounts.rotateApiToken" :key-reused) ("accounts.createPasswordSetup" :key-reused)
              ("accounts.requestDeletion" :key-reused) ("accounts.resumeDeletion" :key-reused))
      (konbini.lib.http.conformance:request-stage-order-waivers (staged-adapter)))
  ;; the reasons are at +STAGED-DEFECTS+
  (is equal '("accounts.deleteSession" "accounts.updateOwnAccount" "accounts.deleteApiToken"
              "accounts.deleteSubjectSession" "accounts.deleteSubjectApiToken")
      (mapcar #'first (remove :handler-refuses +staged-defects+ :key #'rest :test #'member)))
  ;; every mutating operation of the two manifests is in the table, and nothing else
  (is equal (mapcar #'konbini.lib.http:operation-id
                    (remove :get (konbini.lib.http:manifest-operations (staged-manifest))
                            :key #'konbini.lib.http:operation-method))
      (mapcar #'first +staged-defects+))
  (is = 18 (length +staged-defects+))
  ;; the run follows the manifest: a rule for tokens or a budget that is gone asks for less
  (flet ((having (defect)
           (mapcar #'first (remove defect +staged-defects+ :key #'rest :test-not #'member)))
         (declaring (declared?)
           (mapcar #'konbini.lib.http:operation-id
                   (remove-if-not declared?
                                  (konbini.lib.http:manifest-operations (staged-manifest))))))
    (is equal (having :refused-by-rule) (declaring #'konbini.lib.http:operation-token-rules))
    (is equal (having :budget-spent)
        (declaring (lambda (operation)
                     (not (eq :none (konbini.lib.http:operation-budget operation))))))))

(defun staged-release (service id)
  "The :BUDGET-RELEASE that the route of ID gives its stages."
  (let ((found nil))
    (sb-int:encapsulate 'konbini.lib.http:make-operation-stages 'staged-release
                        (lambda (next &rest arguments &key budget-release &allow-other-keys)
                          (setf found budget-release)
                          (apply next arguments)))
    (unwind-protect (conforming-stages service (conforming-route id) #'identity)
      (sb-int:unencapsulate 'konbini.lib.http:make-operation-stages 'staged-release))
    found))

(define-test an-attempt-that-never-reached-its-handler-is-given-back
  ;; WATCHED: the ticket of the password change settled :FAILED.
  ;; The run cannot hold the password change to it: nothing but an interrupt comes between the
  ;; admission after the validation and the handler.
  (call-with-opening
   (let ((fake (make-fake-argon2)))
     (lambda (open) (declare (ignore open)) (fake-argon2-value fake)))
   (lambda ()
     (staged-call-with-service
      (list nil)
      (lambda (service)
        (dolist (id '("accounts.createSession" "accounts.changePassword"
                      "accounts.deleteOwnAccount" "accounts.redeemPasswordSetup"))
          (let ((ticket (reserve-attempt! (koseki-attempt-budget service) nil
                                          :login-name "hana")))
            (is = 2 (staged-units service) "~A" id)
            (funcall (staged-release service id) ticket)
            (is = 0 (staged-units service) "~A" id))))))))
