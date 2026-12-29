(in-package #:konbini.lib.http.tests)

;;;; The cases of REQUEST-STAGE-ORDER for the rules for a token and for a budget
;;;; (Phase 3 plan, WP7), held as conformance-tests.lisp holds the others: one
;;;; conforming fixture, and broken ones that differ from it in one thing. Its
;;;; requests are real bodies. Helpers of this file are prefixed RULED-.

(defparameter *ruled-rules*
  '(((:member-equals "state" "active")) ((:own-subject "thing_id"))))

(defun ruled-data (&key (rules *ruled-rules*) (after-parse :after-parse)
                     (after-validation :after-validation))
  "The operations of the fixture, as manifest data."
  (list (conformance-operation-data
         :put "/things/{thing_id}/state" "archives.replaceState"
         (list :validator :required :body :json :token-refused-when rules))
        (conformance-operation-data
         :delete "/things/{thing_id}" "archives.deleteThing"
         (list :token-refused-when (and rules '(((:own-subject "thing_id"))))))
        (conformance-operation-data
         :post "/sessions" "archives.signIn"
         ;; only an authenticated operation may have its budget after the validation
         (list :authentication (if (eq after-parse :after-validation) :required :none)
               :body :json :budget after-parse))
        (conformance-operation-data
         :put "/things/{thing_id}/secret" "archives.replaceSecret"
         (list :validator :required :body :json :budget after-validation))))

(defun ruled-manifest (&rest arguments)
  (read-route-manifest (list :operations (apply #'ruled-data arguments))))

(defun ruled-route (manifest operation-id)
  (find operation-id
        (route-table-routes
         (compose-route-table (validate-mounts '((:archives . "/api/v1/archives")))
                              (list (cons :archives manifest))))
        :key (lambda (route) (operation-id (route-operation route))) :test #'string=))

(defun ruled-defects (operation-id)
  (cdr (assoc operation-id
              '(("archives.replaceState" :no-validator :stale-validator :invalid-body
                 :missing-target :refused-by-rule :unparsable-body)
                ("archives.deleteThing" :missing-target :refused-by-rule)
                ("archives.signIn" :invalid-body :unparsable-body :budget-spent :unkeyed-body
                 :handler-refuses)
                ("archives.replaceSecret" :no-validator :stale-validator :invalid-body
                 :missing-target :unparsable-body :budget-spent))
              :test #'string=)))

(defun ruled-body (operation-id defects)
  "The text of the body: one object that has the defects DEFECTS, or one that is
no JSON."
  (flet ((defect? (defect) (member defect defects)))
    (cond ((defect? :unparsable-body) "{")
          ((string= operation-id "archives.replaceState")
           (format nil "{\"state\":\"~A\"~A}"
                   (if (defect? :refused-by-rule) "active" "disabled")
                   (if (defect? :invalid-body) ",\"invalid\":1" "")))
          (t (format nil "{~A\"handler\":\"~A\"~A}"
                     (cond ((defect? :unkeyed-body) "")
                           ((defect? :budget-spent) "\"name\":\"spent\",")
                           (t "\"name\":\"ada\","))
                     (if (defect? :handler-refuses) "refuses" "")
                     (if (defect? :invalid-body) ",\"invalid\":1" ""))))))

(defun ruled-build-request (operation-id defects)
  (dolist (defect defects)
    (unless (member defect (ruled-defects operation-id))
      (error 'type-error :datum defect :expected-type 'null)))
  (let* ((operation (find operation-id (manifest-operations (ruled-manifest))
                          :key #'operation-id :test #'string=))
         (body? (not (eq :none (operation-body operation))))
         (chunks (list (stages-octets (ruled-body operation-id defects)))))
    (values (list :path-parameters
                  (list (cons "thing_id"
                              (cond ((member :missing-target defects) "missing")
                                    ((and (member :refused-by-rule defects) (not body?))
                                     *rules-own*)
                                    (t *rules-other*)))))
            (make-request-head :content-type (and body? "application/json")
                               :if-match (cond ((not (eq :required (operation-validator operation)))
                                                nil)
                                               ((member :no-validator defects) nil)
                                               ((member :stale-validator defects) "\"stale\"")
                                               (t *conformance-revision*)))
            (and body? (lambda () (pop chunks))))))

(defun ruled-adapter (&key (served (ruled-manifest)) (validate nil) (count-unkeyed? nil)
                        (release? t) (token? t) (units? t) (defects #'ruled-defects) wait-less?)
  "The adapter of the fixture. SERVED is the manifest its operations are run by,
which a service that breaks its declaration has otherwise than the one it shows.
VALIDATE is called first by its validation, with the context and the body. With
COUNT-UNKEYED? a body without a name takes a unit, without RELEASE? none is given
back, and with WAIT-LESS? the spent budget admits. TOKEN? and UNITS? give the two
optional functions."
  (let ((units 0))
    (flet ((admission (context request body client-address)
             (declare (ignore context request client-address))
             (multiple-value-bind (name keyed?) (konbini.lib.json:json-object-get body "name")
               (when (or keyed? count-unkeyed?) (incf units))
               (cond ((not keyed?) (values :refuse (make-refusal "malformed_request")))
                     ((and (equal name "spent") (not wait-less?))
                      (decf units)
                      (values :refuse (make-refusal "rate_limited" :retry-after 9)))
                     (t (values :pass nil)))))
           (release (ticket)
             (declare (ignore ticket))
             (when release? (decf units)))
           (validation (context request body)
             (declare (ignore request))
             (multiple-value-bind (kind value)
                 (if validate (funcall validate context body) (values :pass nil))
               (cond ((eq kind :refuse) (values :refuse value))
                     ((or (nth-value 1 (konbini.lib.json:json-object-get body "invalid"))
                          (and (not (nth-value 1 (konbini.lib.json:json-object-get body "name")))
                               (not (nth-value 1 (konbini.lib.json:json-object-get body "state")))))
                      (values :refuse (outcome-refusal :validation-failed)))
                     (t (values :pass body)))))
           (checks (head)
             (lambda (context request input &rest ticket)
               (declare (ignore context))
               (when ticket (decf units))
               (cond ((equal "missing" (cdr (first (getf request :path-parameters)))) :not-found)
                     ((equal "\"stale\"" (head-if-match head)) :stale)
                     ((and input (equal "refuses" (konbini.lib.json:json-object-get
                                                   input "handler")))
                      :conflict)
                     (t :ok)))))
      (konbini.lib.http.conformance:make-request-stage-adapter
       :manifest (ruled-manifest)
       :run (lambda (operation-id application-stages head request read-chunk max-body-bytes)
              (let* ((route (ruled-route served operation-id))
                     (operation (route-operation route))
                     (budget? (not (eq :none (operation-budget operation)))))
                (run-request-stages
                 application-stages head :found
                 :route route :request request :max-body-bytes max-body-bytes
                 :read-chunk read-chunk
                 :operation-stages
                 (make-operation-stages
                  :validate (and (not (eq :none (operation-body operation))) #'validation)
                  :budget-admission (and budget? #'admission)
                  :budget-release (and budget? #'release)
                  :handler (checks head)))))
       :build-request #'ruled-build-request
       :defects defects
       :make-context (lambda () (rules-context :session))
       :result-code #'conformance-fixture-result-code
       :make-token-context (and token? (lambda () (rules-context :api-token)))
       :budget-units (and units? (lambda (operation-id)
                                   (declare (ignore operation-id))
                                   units))))))

(defun ruled-reported (adapter case &rest texts)
  "Assert that CASE fails for ADAPTER and that its findings hold each of TEXTS."
  (let ((text (format nil "~{~A~%~}" (conformance-findings adapter case))))
    (dolist (part texts)
      (true (search part text) "~S is not in ~A" part text))))

(define-test ruled-the-conforming-fixture-has-no-failures
  (is equal '() (conformance-failures (ruled-adapter))))

(define-test ruled-a-body-rule-moved-to-the-body-stage-is-reported
  (flet ((late (context body)
           (if (and (eq :api-token (konbini.lib.identity:context-principal-kind context))
                    (equal "active" (konbini.lib.json:json-object-get body "state")))
               (values :refuse (make-refusal "forbidden"))
               (values :pass nil))))
    (ruled-reported
     (ruled-adapter :served (ruled-manifest :rules '()) :validate #'late)
     "the rules for a token"
     "archives.replaceState: a rule for a token alone: expected refused at authentication with forbidden, came back refused at body with forbidden"
     "archives.replaceState: a rule for a token before rate-limit: expected refused at authentication with forbidden, came back refused at rate-limit"
     "a rule for a token before validator: expected refused at authentication with forbidden, came back refused at validator with precondition_required"
     "a body that a rule needs and that cannot be parsed, before rate-limit: expected"
     "archives.deleteThing: a rule for a token alone: expected refused at authentication with forbidden, came back handled")))

(define-test ruled-a-service-that-holds-a-session-to-the-rules-is-reported
  (flet ((everyone (context body)
           (declare (ignore context))
           (if (equal "active" (konbini.lib.json:json-object-get body "state"))
               (values :refuse (make-refusal "forbidden"))
               (values :pass nil))))
    (let ((adapter (ruled-adapter :validate #'everyone)))
      (is equal '("the rules for a token") (conformance-failed-cases adapter))
      (ruled-reported adapter "the rules for a token"
                      "a session that asks what a token may not: expected handled"))))

(define-test ruled-a-budget-in-another-place-is-reported
  (ruled-reported
   (ruled-adapter :served (ruled-manifest :after-parse :after-validation
                                          :after-validation :after-parse))
   "the budget"
   "archives.signIn: a spent budget before the validation: expected refused at body with rate_limited, came back refused at body with validation_error"
   "archives.replaceSecret: the validation before a spent budget: expected refused at body with validation_error, came back refused at body with rate_limited"))

(define-test ruled-a-budget-that-counts-what-it-may-not-is-reported
  (let ((unkeyed (ruled-adapter :count-unkeyed? t))
        (kept (ruled-adapter :release? nil)))
    (is equal '("the budget") (conformance-failed-cases unkeyed))
    (ruled-reported unkeyed "the budget"
                    "archives.signIn: a body without the budget's key: the budget counted it")
    (is equal '("the budget") (conformance-failed-cases kept))
    (ruled-reported kept "the budget"
                    "archives.signIn: a body that is not valid: the budget counted it")))

(define-test ruled-a-budget-that-never-refuses-is-reported
  (ruled-reported (ruled-adapter :wait-less? t) "the budget"
                  "archives.signIn: a spent budget alone: expected refused at body with rate_limited, came back handled"
                  "archives.signIn: a spent budget before handler"
                  "archives.replaceSecret: a spent budget alone"))

(define-test ruled-an-adapter-without-what-the-declaration-calls-for-is-reported
  (let ((adapter (ruled-adapter :token? nil :units? nil)))
    (is equal '("builders") (conformance-failed-cases adapter))
    (ruled-reported adapter "builders"
                    "archives.replaceState: the adapter has no :make-token-context"
                    "archives.deleteThing: the adapter has no :make-token-context"
                    "archives.signIn: the adapter has no :budget-units"))
  (dolist (row '(("archives.replaceState" :refused-by-rule :unparsable-body)
                 ("archives.deleteThing" :refused-by-rule)
                 ("archives.signIn" :unparsable-body :budget-spent :unkeyed-body)
                 ("archives.replaceSecret" :unparsable-body :budget-spent)))
    (dolist (defect (rest row))
      (is equal (list (format nil "~A: its builder cannot make the defect ~(~S~) that its ~
                                   declaration calls for" (first row) defect))
          (conformance-findings
           (ruled-adapter :defects (lambda (operation-id)
                                     (if (string= operation-id (first row))
                                         (remove defect (ruled-defects operation-id))
                                         (ruled-defects operation-id))))
           "builders")))))
