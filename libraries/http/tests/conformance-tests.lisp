(in-package #:konbini.lib.http.tests)

;;;; The group REQUEST-STAGE-ORDER of konbini.lib.http/conformance, held by
;;;; its own adapters (Phase 2 plan, WP9): one conforming fixture and one
;;;; broken adapter for each case. Helpers of this file are prefixed
;;;; CONFORMANCE-. The names of the suite are written with their package,
;;;; because the package of these tests does not use it.

;;; The fixture: a small in-memory "things" service

(defun conformance-operation-data (method template id request)
  (list :method method :template template :operation-id id :kind :normal
        :policy (if (eq :none (getf request :authentication)) :public '(:authentication))
        :contract "contracts/thing" :handler-factory (lambda () nil)
        :request request))

(defparameter *conformance-operations-data*
  (list (conformance-operation-data :post "/things" "archives.createThing"
                                           '(:validator :none :body :json))
               (conformance-operation-data :put "/things/{thing_id}" "archives.replaceThing"
                                           '(:validator :required :body :json))
               (conformance-operation-data :patch "/things/{thing_id}" "archives.patchThing"
                                           '(:validator :required :body :merge-patch))
               (conformance-operation-data :delete "/things/{thing_id}" "archives.deleteThing"
                                           '(:validator :required))
               (conformance-operation-data :post "/sessions" "archives.signIn"
                                           '(:authentication :none :body :json))
               (conformance-operation-data :get "/things/{thing_id}" "archives.getThing" '()))
  "The operations of the fixture service, as manifest data. The GET is no mutating operation.")

(defparameter *conformance-manifest*
  (read-route-manifest (list :operations *conformance-operations-data*))
  "The route manifest of the fixture service.")

(defparameter *conformance-extra-data*
  (list (conformance-operation-data :head "/things/{thing_id}" "archives.headThing" '())
        (conformance-operation-data :post "/keyed-things" "archives.createKeyedThing"
                                    '(:body :json :idempotency-key :accepted)))
  "A HEAD, and a POST that declares an idempotency key, which the fixture has no gate for.")

(defun conformance-manifest-with (&rest extra)
  "The manifest of the fixture with the operation data EXTRA added."
  (read-route-manifest (list :operations (append *conformance-operations-data* extra))))

(defparameter *conformance-all-operations*
  (manifest-operations
   (apply #'conformance-manifest-with *conformance-extra-data*))
  "Every operation any adapter of this file may be asked about.")

(defparameter *conformance-table*
  (compose-route-table (validate-mounts '((:archives . "/api/v1/archives")))
                       (list (cons :archives *conformance-manifest*)))
  "The composed table of the fixture service.")

(defun conformance-route (operation-id)
  (find operation-id (route-table-routes *conformance-table*)
        :key (lambda (route) (operation-id (route-operation route)))
        :test #'string=))

(defun conformance-operation (operation-id)
  "The operation of the fixture, or of the extra ones, named OPERATION-ID."
  (find operation-id *conformance-all-operations* :key #'operation-id :test #'string=))

(defparameter *conformance-revision* "\"rev-1\""
  "The stored revision of the thing the fixture's valid requests name.")

(defun conformance-chunk-reader ()
  "A READ-CHUNK that answers the body {} once."
  (let ((chunks (list (make-array 2 :element-type '(unsigned-byte 8)
                                    :initial-contents '(123 125)))))
    (lambda ()
      (let ((chunk (first chunks)))
        (setf chunks (rest chunks))
        chunk))))

(defun conformance-fixture-build-request (operation-id defects)
  "A request to OPERATION-ID valid except for DEFECTS: the request, its head and
its READ-CHUNK. The request is a property list; it holds a secret that no
finding may show. The builder is strict: it signals for a defect that the
fixture cannot make for that operation, so a suite that asks for one it was not
told of fails.
"
  (dolist (defect defects)
    (unless (member defect (conformance-fixture-defects operation-id))
      (error 'type-error :datum defect :expected-type 'null)))
  (let* ((operation (conformance-operation operation-id))
         (validator? (eq :required (operation-validator operation)))
         (body (operation-body operation))
         (if-match (cond ((not validator?) nil)
                         ((member :no-validator defects) nil)
                         ((member :stale-validator defects) "\"stale\"")
                         (t *conformance-revision*))))
    (values (list :target (if (member :missing-target defects) :missing :present)
                  :validator? validator? :if-match if-match :defects defects
                  :secret "tok-s3cret")
            (make-request-head :content-length (if (eq :none body) nil 2)
                               :content-type (ecase body
                                               (:none nil)
                                               (:json "application/json")
                                               (:merge-patch "application/merge-patch+json"))
                               :if-match if-match)
            (and (not (eq :none body)) (conformance-chunk-reader)))))

(defun conformance-fixture-defects (operation-id)
  "The defects the fixture's builder makes for OPERATION-ID."
  (let* ((operation (conformance-operation operation-id))
         (validator? (eq :required (operation-validator operation))))
    (append (when validator? '(:no-validator :stale-validator))
            (unless (eq :none (operation-body operation)) '(:invalid-body))
            (when (or validator? (eq :none (operation-authentication operation))
                      (template-parameter-names (operation-template operation)))
              '(:missing-target))
            '(:handler-refuses))))

(defun conformance-fixture-handler (order refuse-valid?)
  "The handler of the fixture: the checks of ORDER, a list of :LOOKUP, :REVISION
and :HANDLER, in that order; the first that refuses gives the result. The
result is :OK, :NOT-FOUND, :STALE or :CONFLICT."
  (lambda (context request input)
    (declare (ignore input))
    (or (and context (not (eq context :the-subject-context)) :conflict)
        (some (lambda (check)
                (ecase check
                  (:lookup (when (eq :missing (getf request :target)) :not-found))
                  (:revision (when (and (getf request :validator?)
                                        (or (eq :missing (getf request :target))
                                            (not (equal *conformance-revision*
                                                        (getf request :if-match)))))
                               :stale))
                  (:handler (when (member :handler-refuses (getf request :defects)) :conflict))))
              order)
        (if refuse-valid? :conflict :ok))))

(defun conformance-fixture-validate (context request parsed)
  "The validation of the fixture: a request with the defect :INVALID-BODY is refused."
  (declare (ignore context))
  (if (member :invalid-body (getf request :defects))
      (values :refuse (outcome-refusal :validation-failed))
      (values :pass parsed)))

(defun conformance-fixture-run (order refuse-valid?)
  "The :RUN of the fixture, which calls RUN-REQUEST-STAGES."
  (let ((handler (conformance-fixture-handler order refuse-valid?)))
    (lambda (operation-id application-stages head request read-chunk max-body-bytes)
      (let ((route (conformance-route operation-id)))
        (run-request-stages
         application-stages head :found
         :route route :request request :max-body-bytes max-body-bytes :read-chunk read-chunk
         :operation-stages (make-operation-stages
                            :validate (and (not (eq :none (operation-body (route-operation route))))
                                           #'conformance-fixture-validate)
                            :handler handler))))))

(defun conformance-fixture-result-code (result)
  (ecase result
    (:ok nil)
    (:not-found "not_found")
    (:stale "precondition_failed")
    (:conflict "conflict")))

(defun conformance-adapter (&key (wrap #'identity) (order '(:lookup :revision :handler))
                              refuse-valid? (defects #'conformance-fixture-defects)
                              (manifest *conformance-manifest*)
                              (build-request #'conformance-fixture-build-request)
                              run)
  "An adapter for the fixture. It differs from the conforming one only in what
is given: WRAP, a function from the :RUN function to another; ORDER, the order
of the checks of the handler; REFUSE-VALID?, a handler that refuses even a
valid request; DEFECTS, the function of the builder's defects; MANIFEST; and
BUILD-REQUEST, the builder; RUN, a :RUN function that replaces the fixture's."
  (konbini.lib.http.conformance:make-request-stage-adapter
   :manifest manifest
   :run (or run (funcall wrap (conformance-fixture-run order refuse-valid?)))
   :build-request build-request
   :defects defects
   :make-context (lambda () :the-subject-context)
   :result-code #'conformance-fixture-result-code))

(defun conformance-failed-cases (adapter)
  "The names of the cases of REQUEST-STAGE-ORDER that fail for ADAPTER."
  (mapcar #'car (konbini.lib.test-support:conformance-group-failures
                 (konbini.lib.http.conformance:request-stage-order) adapter)))

;;; Broken adapters: each differs from the fixture in one thing

(defun conformance-stage-slots (stages)
  "The four functions of the APPLICATION-STAGES STAGES: admit, transport,
authenticate and rate-limit."
  (list (konbini.lib.http::application-stages-%admit stages)
        (konbini.lib.http::application-stages-%transport stages)
        (konbini.lib.http::application-stages-%authenticate stages)
        (konbini.lib.http::application-stages-%rate-limit stages)))

(defun conformance-with-stages (function)
  "A WRAP that gives the :RUN of the fixture the application stages that FUNCTION
makes from the four functions of the suite's."
  (lambda (run)
    (lambda (operation-id stages head request read-chunk max-body-bytes)
      (funcall run operation-id (apply function (conformance-stage-slots stages)) head request
               read-chunk max-body-bytes))))

(defun conformance-passing-stages (&key (admit nil admit?) (transport nil transport?)
                                     (authenticate nil authenticate?)
                                     (rate-limit nil rate-limit?))
  "A function from the four functions of the suite's stages to APPLICATION-STAGES in
which each stage that is given as :PASS passes and the others are the suite's."
  (declare (ignore admit transport authenticate rate-limit))
  (lambda (admit transport authenticate rate-limit)
    (make-application-stages
     :admit (if admit? (lambda () (values :pass nil)) admit)
     :transport (if transport? (lambda () (values :pass nil)) transport)
     :authenticate (if authenticate? (lambda (route head connection)
                                       (declare (ignore route head connection))
                                       (values :pass :the-subject-context))
                       authenticate)
     :rate-limit (if rate-limit? (lambda (context)
                                   (declare (ignore context))
                                   (values :pass nil))
                     rate-limit))))

(defun conformance-with-head (function)
  "A WRAP that gives the :RUN of the fixture the head that FUNCTION makes from the
request and the head."
  (lambda (run)
    (lambda (operation-id stages head request read-chunk max-body-bytes)
      (funcall run operation-id stages (funcall function request head) request read-chunk
               max-body-bytes))))

(defun conformance-with-request (function)
  "A WRAP that gives the :RUN of the fixture the request that FUNCTION makes."
  (lambda (run)
    (lambda (operation-id stages head request read-chunk max-body-bytes)
      (funcall run operation-id stages head (funcall function request) read-chunk
               max-body-bytes))))

(defun conformance-head-with-if-match (head)
  (make-request-head :content-length (head-content-length head)
                     :content-type (head-content-type head) :accept (head-accept head)
                     :if-match *conformance-revision*))

(defun conformance-validates-before-if-match-adapter ()
  "An adapter whose :RUN validates the body before it checks If-Match: a request
that also lacks its validator is taken to the body stage with one."
  (conformance-adapter
   :wrap (conformance-with-head
          (lambda (request head)
            (if (and (member :invalid-body (getf request :defects))
                     (member :no-validator (getf request :defects)))
                (conformance-head-with-if-match head)
                head)))))

;;; The starting test of WP9

(define-test conformance-an-adapter-that-validates-before-if-match-is-reported
  (let ((failures (konbini.lib.test-support:conformance-group-failures
                   (konbini.lib.http.conformance:request-stage-order)
                   (conformance-validates-before-if-match-adapter))))
    (is equal '("validator before body") (mapcar #'car failures))
    (true (search "archives.replaceThing" (second (first failures))))
    (true (search "precondition_required" (second (first failures))))))

;;; The conforming fixture

(define-test conformance-the-conforming-fixture-has-no-failures
  (is equal '() (konbini.lib.test-support:conformance-group-failures
                 (konbini.lib.http.conformance:request-stage-order) (conformance-adapter))))

(konbini.lib.test-support:define-conformance-run
    (konbini.lib.http.conformance:request-stage-order)
  :service "fixture" :adapter-label "service" :adapter (conformance-adapter))

(define-test conformance-the-run-of-the-fixture-is-listed-and-is-a-test
  (let ((runs (konbini.lib.test-support:conformance-runs "KONBINI.LIB.HTTP.TESTS")))
    (is = 1 (length runs))
    (is equal '("fixture" "request-stage-order" "service")
        (list (konbini.lib.test-support:conformance-assignment-service (first runs))
              (konbini.lib.test-support:conformance-assignment-group (first runs))
              (konbini.lib.test-support:conformance-assignment-adapter (first runs)))))
  ;; the test itself runs as part of this suite and fails it if a case has findings
  (true (typep (parachute:find-test 'fixture/request-stage-order/service
                                    '#:konbini.lib.http.tests)
               'konbini.lib.test-support:conformance-run-test)))

;;; The group

(define-test conformance-the-group-is-named-and-its-cases-are-in-order
  (let* ((group (konbini.lib.http.conformance:request-stage-order))
         (names (konbini.lib.test-support:conformance-group-case-names group)))
    (is string= "request-stage-order" (konbini.lib.test-support:conformance-group-name group))
    (is equal '("operations" "builders" "valid" "each refusal alone") (subseq names 0 4))
    (is string= "no body read before the body stage" (car (last names)))
    (is equal '("admission before transport" "transport before framing"
                "framing before authentication" "authentication before rate-limit"
                "rate-limit before validator"
                "validator before body" "body before lookup" "lookup before revision"
                "revision before handler")
        (remove-if-not (lambda (name) (member name '("admission before transport"
                                                      "transport before framing"
                                                      "framing before authentication"
                                                      "authentication before rate-limit"
                                                      "rate-limit before validator"
                                                      "validator before body" "body before lookup"
                                                      "lookup before revision"
                                                      "revision before handler")
                                              :test #'string=))
                       names))
    (true (member "framing before validator" names :test #'string=))
    (false (member "authentication before validator" names :test #'string=))
    (false (member "framing before rate-limit" names :test #'string=))
    (false (member "admission before framing" names :test #'string=))
    (false (member "revision before lookup" names :test #'string=))
    ;; pairs no adapter that passes the builders case can reach: a revision stage
    ;; needs the validator stage before it, and the validator needs the revision after it
    (false (member "framing before revision" names :test #'string=))
    (false (member "rate-limit before revision" names :test #'string=))
    (false (member "validator before handler" names :test #'string=))
    (true (member "validator before revision" names :test #'string=))
    (true (member "body before revision" names :test #'string=))
    (true (member "lookup before revision" names :test #'string=))
    (false (member "handler before anything" names :test #'string=))
    (false (find-if (lambda (name) (eql 0 (search "handler before" name))) names))
    (false (eq group (konbini.lib.http.conformance:request-stage-order)))))

(defun conformance-flatten (text)
  "TEXT with every run of spaces and newlines made one space."
  (with-output-to-string (out)
    (reduce (lambda (space? char)
              (cond ((member char '(#\Space #\Newline))
                     (unless space? (write-char #\Space out))
                     t)
                    (t (write-char char out) nil)))
            text :initial-value nil)))

(define-test conformance-the-documentation-states-what-the-group-cannot-prove
  (let ((text (conformance-flatten
               (konbini.lib.test-support:conformance-group-documentation
                (konbini.lib.http.conformance:request-stage-order)))))
    (dolist (phrase '("cannot prove"
                      "order of the application's real functions"
                      "stage A, stage B,"
                      "authentication and stage 3"
                      "order of two checks inside the transaction"
                      "second or later transaction"
                      "stage 7"
                      "one request per defect"
                      "not every invalid request"
                      "stages 1 and 2"
                      "API token"
                      "request-only authorization"
                      "stages 7 and 10"
                      "fenced create with no lookup"
                      "fence stages (2 and 7) are not in this group"
                      "request-stage-fence"
                      "idempotency gate"
                      "a key that was used for another request"
                      "a target that is no longer there"
                      "adapter's :record-count, which the suite must trust"
                      "konbini.lib.idempotency/conformance"
                      "the part that needs only the principal has no case"
                      "refuses only with unauthorized and never calls OPERATION-ALLOWS?"
                      "a status is never compared, only a problem code"
                      "judged through the adapter's :result-code, which the suite must trust"
                      "stored-state authorization inside stage 9 has no case"
                      "a session is asked nothing, nor has its body read early"
                      "leave the budget as it was"
                      "given back after the idempotency gate refused or replayed"
                      "not each rule or clause of the declaration"
                      "two requests at once cannot both take the last one"
                      "adapter's :budget-units, which the suite must trust"
                      "declared length only (413)"
                      "not by a media type (415) or Accept (406)"
                      "is the service's own entry"
                      "the application's real wiring is tested by the application"))
      (true (search phrase text) "The documentation lacks ~S." phrase))
    ;; the gate is in this group by ADR 0018: it must not be said to be outside it
    (false (search "idempotency gate (6) are not in this group" text))
    (true (search "request-stage-fence" text))))

(define-test conformance-an-adapter-is-checked-when-it-is-made
  (flet ((make (&rest overrides)
           (apply #'konbini.lib.http.conformance:make-request-stage-adapter
                  (append overrides
                          (list :manifest *conformance-manifest* :run #'identity
                                :build-request #'identity :defects #'identity
                                :make-context #'identity :result-code #'identity)))))
    (true (konbini.lib.http.conformance:request-stage-adapter? (make)))
    (fail (make :manifest '()) 'type-error)
    (fail (make :run 1) 'type-error)
    (fail (make :build-request nil) 'type-error)
    (fail (make :defects "defects") 'type-error)
    (fail (make :make-context :context) 'type-error)
    (fail (make :result-code 3) 'type-error)
    (fail (make :make-token-context :context) 'type-error)
    (fail (make :budget-units 3) 'type-error)
    (dolist (name '(:run-with-gate :replay-code :overtaken-code :record-count))
      (fail (make name 3) 'type-error))
    (fail (konbini.lib.http.conformance:make-request-stage-adapter) 'type-error)
    (is equal '(:no-validator :invalid-body :missing-target :stale-validator :handler-refuses
                :refused-by-rule :unparsable-body :budget-spent :unkeyed-body :key-reused
                :repeated :unknown-query)
        konbini.lib.http.conformance:+request-defects+)))

(define-test conformance-the-mutating-operations-are-the-cases-subject
  ;; the GET of the fixture has no builder: asking its defects fails, so a suite
  ;; that did not leave it out would report a signalled case
  (let ((adapter (conformance-adapter
                  :defects (lambda (operation-id)
                             (if (string= "archives.getThing" operation-id)
                                 (error 'type-error :datum operation-id :expected-type 'null)
                                 (conformance-fixture-defects operation-id))))))
    (is equal '() (conformance-failed-cases adapter))))

;;; One broken adapter for each case

(define-test conformance-admission-run-after-transport-is-reported
  (is equal '("each refusal alone" "admission before transport" "transport before framing")
      (conformance-failed-cases
       (conformance-adapter
        :wrap (conformance-with-stages
               (lambda (admit transport authenticate rate-limit)
                 (make-application-stages :admit transport :transport admit
                                          :authenticate authenticate :rate-limit rate-limit)))))))

(define-test conformance-transport-skipped-is-reported
  (is equal '("each refusal alone" "transport before framing")
      (conformance-failed-cases
       (conformance-adapter
        :wrap (conformance-with-stages
               (lambda (admit transport authenticate rate-limit)
                 (declare (ignore transport))
                 (funcall (conformance-passing-stages :transport t)
                          admit nil authenticate rate-limit)))))))

(define-test conformance-framing-skipped-is-reported
  (is equal '("each refusal alone" "framing before authentication" "framing before body")
      (conformance-failed-cases
       (conformance-adapter
        :wrap (conformance-with-head
               (lambda (request head)
                 (declare (ignore request))
                 (make-request-head :content-length (and (head-content-length head) 2)
                                    :content-type (head-content-type head)
                                    :accept (head-accept head)
                                    :if-match (head-if-match head))))))))

(define-test conformance-authentication-skipped-is-reported
  (is equal '("each refusal alone" "authentication before rate-limit")
      (conformance-failed-cases
       (conformance-adapter
        :wrap (conformance-with-stages
               (lambda (admit transport authenticate rate-limit)
                 (declare (ignore authenticate))
                 (funcall (conformance-passing-stages :authenticate t)
                          admit transport nil rate-limit)))))))

(define-test conformance-rate-limit-skipped-is-reported
  (is equal '("each refusal alone" "rate-limit before validator" "rate-limit before body")
      (conformance-failed-cases
       (conformance-adapter
        :wrap (conformance-with-stages
               (lambda (admit transport authenticate rate-limit)
                 (declare (ignore rate-limit))
                 (funcall (conformance-passing-stages :rate-limit t)
                          admit transport authenticate nil)))))))

(define-test conformance-body-run-before-lookup-is-reported
  (is equal '("body before lookup")
      (conformance-failed-cases
       (conformance-adapter
        :wrap (conformance-with-request
               (lambda (request)
                 (if (and (member :invalid-body (getf request :defects))
                          (member :missing-target (getf request :defects)))
                     (list* :defects (remove :invalid-body (getf request :defects)) request)
                     request)))))))

(define-test conformance-revision-compared-before-lookup-is-reported
  (is equal '("each refusal alone" "lookup before revision")
      (conformance-failed-cases (conformance-adapter :order '(:revision :lookup :handler)))))

(define-test conformance-handler-run-before-revision-is-reported
  (is equal '("revision before handler")
      (conformance-failed-cases (conformance-adapter :order '(:lookup :handler :revision)))))

(define-test conformance-a-builder-without-a-required-defect-is-reported
  (let ((failures (konbini.lib.test-support:conformance-group-failures
                   (konbini.lib.http.conformance:request-stage-order)
                   (conformance-adapter
                    :defects (lambda (operation-id)
                               (remove :stale-validator
                                        (conformance-fixture-defects operation-id)))))))
    (is equal '("builders") (mapcar #'car failures))
    ;; one finding for each operation that declares a validator
    (is = 3 (length (cdr (first failures))))
    (true (search "archives.replaceThing" (second (first failures))))
    (true (search "stale-validator" (second (first failures))))))

(define-test conformance-a-builder-without-the-body-defect-is-reported
  (let ((failures (konbini.lib.test-support:conformance-group-failures
                   (konbini.lib.http.conformance:request-stage-order)
                   (conformance-adapter
                    :defects (lambda (operation-id)
                               (remove :invalid-body
                                        (conformance-fixture-defects operation-id)))))))
    (is equal '("builders") (mapcar #'car failures))
    (is = 4 (length (cdr (first failures))))
    (true (search "archives.signIn" (format nil "~{~A~}" (cdr (first failures)))))))

(define-test conformance-a-builder-without-the-validator-defect-is-reported
  (let ((failures (konbini.lib.test-support:conformance-group-failures
                   (konbini.lib.http.conformance:request-stage-order)
                   (conformance-adapter
                    :defects (lambda (operation-id)
                               (remove :no-validator
                                        (conformance-fixture-defects operation-id)))))))
    (is equal '("builders") (mapcar #'car failures))
    (is = 3 (length (cdr (first failures))))
    (let ((text (format nil "~{~A~%~}" (cdr (first failures)))))
      (true (search "archives.replaceThing" text))
      (true (search "archives.patchThing" text))
      (true (search "archives.deleteThing" text)))))

(define-test conformance-a-valid-request-that-is-refused-is-reported
  (let ((failures (konbini.lib.test-support:conformance-group-failures
                   (konbini.lib.http.conformance:request-stage-order)
                   (conformance-adapter :refuse-valid? t))))
    (is equal '("valid") (mapcar #'car failures))
    (is = 5 (length (cdr (first failures))))
    (true (search "conflict" (second (first failures))))))

(define-test conformance-a-body-read-before-authentication-is-reported
  (let ((failures (konbini.lib.test-support:conformance-group-failures
                   (konbini.lib.http.conformance:request-stage-order)
                   (conformance-adapter
                    :wrap (lambda (run)
                            (lambda (operation-id stages head request read-chunk max-body-bytes)
                              (let* ((chunk (and read-chunk (funcall read-chunk)))
                                     (given? (list nil)))
                                (funcall run operation-id stages head request
                                         (and read-chunk
                                              (lambda ()
                                                (if (car given?)
                                                    nil
                                                    (progn (setf (car given?) t) chunk))))
                                         max-body-bytes))))))))
    (is equal '("no body read before the body stage") (mapcar #'car failures))
    (true (search "the body was read 1 time" (second (first failures))))))

;;; What a finding shows

(define-test conformance-a-finding-never-shows-the-request
  (let* ((failures (konbini.lib.test-support:conformance-group-failures
                    (konbini.lib.http.conformance:request-stage-order)
                    (conformance-validates-before-if-match-adapter)))
         (text (format nil "~S" failures)))
    (true failures)
    (false (search "tok-s3cret" text))
    (false (search "rev-1" text))))

(define-test conformance-a-run-that-signals-gives-the-type-name-only
  (let ((failures (konbini.lib.test-support:conformance-group-failures
                   (konbini.lib.http.conformance:request-stage-order)
                   (conformance-adapter
                    :wrap (lambda (run)
                            (declare (ignore run))
                            (lambda (operation-id stages head request read-chunk max-body-bytes)
                              (declare (ignore operation-id stages head read-chunk max-body-bytes))
                              (error 'type-error :datum (getf request :secret)
                                                   :expected-type 'null)))))))
    (true failures)
    (false (search "tok-s3cret" (format nil "~S" failures)))
    (is equal '("the case signalled TYPE-ERROR") (cdr (first failures)))))

;;; Review corrections (WP9). Items are lettered as in the brief.

(defun conformance-failures (adapter)
  (konbini.lib.test-support:conformance-group-failures
   (konbini.lib.http.conformance:request-stage-order) adapter))

(defun conformance-findings (adapter case-name)
  "The findings of the case CASE-NAME for ADAPTER."
  (cdr (assoc case-name
              (konbini.lib.test-support:check-conformance-group
               (konbini.lib.http.conformance:request-stage-order) adapter)
              :test #'string=)))

(defun conformance-only-for (operation-ids wrap)
  "A WRAP that applies WRAP only to requests to the operations OPERATION-IDS."
  (lambda (run)
    (let ((broken (funcall wrap run)))
      (lambda (operation-id &rest arguments)
        (apply (if (member operation-id operation-ids :test #'string=) broken run)
               operation-id arguments)))))

;;; A. Each defect alone refuses at its own stage

(define-test conformance-a-defect-that-has-no-effect-is-reported
  (let* ((adapter (conformance-adapter
                   :build-request (lambda (operation-id defects)
                                    (conformance-fixture-build-request
                                     operation-id (remove :handler-refuses defects)))))
         (failures (conformance-failures adapter)))
    (is equal '("each refusal alone") (mapcar #'car failures))
    (is = 5 (length (cdr (first failures))))
    (true (search "archives.createThing: handler alone" (second (first failures))))))

(define-test conformance-a-service-with-no-revision-check-is-reported
  (is equal '("each refusal alone" "revision before handler")
      (conformance-failed-cases (conformance-adapter :order '(:lookup :handler)))))

;;; B. The lookup defect is required where the template has a parameter

(define-test conformance-a-builder-without-the-lookup-defect-is-reported
  (let ((failures (conformance-failures
                   (conformance-adapter
                    :defects (lambda (operation-id)
                               (if (string= "archives.replaceThing" operation-id)
                                   (remove :missing-target
                                           (conformance-fixture-defects operation-id))
                                   (conformance-fixture-defects operation-id)))))))
    (is equal '("builders") (mapcar #'car failures))
    (is = 1 (length (cdr (first failures))))
    (true (search "archives.replaceThing" (second (first failures))))
    (true (search "missing-target" (second (first failures))))))

(define-test conformance-an-operation-without-a-parameter-needs-no-lookup-defect
  ;; the create and the sign-in have no path parameter: the sign-in's is optional
  (is equal '() (conformance-failed-cases
                 (conformance-adapter
                  :defects (lambda (operation-id)
                             (if (string= "archives.signIn" operation-id)
                                 (remove :missing-target
                                           (conformance-fixture-defects operation-id))
                                 (conformance-fixture-defects operation-id)))))))

;;; C. A run that checks nothing

(define-test conformance-a-manifest-with-no-mutating-operation-is-reported
  (let ((adapter (conformance-adapter
                  :manifest (read-route-manifest
                             (list :operations
                                   (list (conformance-operation-data
                                          :get "/things/{thing_id}" "archives.getThing" '())))))))
    (is equal '("operations") (conformance-failed-cases adapter))
    (is = 1 (length (conformance-findings adapter "operations")))))

(define-test conformance-a-head-operation-is-not-mutating
  (let ((adapter (conformance-adapter
                  :manifest (conformance-manifest-with (first *conformance-extra-data*))
                  :defects (lambda (operation-id)
                             (if (member operation-id '("archives.getThing" "archives.headThing")
                                         :test #'string=)
                                 (error 'type-error :datum operation-id :expected-type 'null)
                                 (conformance-fixture-defects operation-id))))))
    (is equal '() (conformance-failed-cases adapter))))

;;; D. The body is never read for a request refused before the body stage

(defun conformance-reading-adapter (when-defects)
  "An adapter whose :RUN reads the body after the rate limit passes and before it
answers 428, for a request whose defects WHEN-DEFECTS says yes to."
  (conformance-adapter
   :wrap (lambda (run)
           (lambda (operation-id stages head request read-chunk max-body-bytes)
             (multiple-value-bind (kind value)
                 (funcall run operation-id stages head request
                          (and read-chunk (lambda () nil)) max-body-bytes)
               (if (and read-chunk (eq kind :refused) (eq :validator (refusal-stage value))
                        (funcall when-defects (getf request :defects)))
                   (progn (funcall read-chunk) (values kind value))
                   (funcall run operation-id stages head request read-chunk
                            max-body-bytes)))))))

(define-test conformance-a-body-read-before-the-validator-answer-is-reported
  ;; the service reads the body after the rate limit passes and before it answers 428
  (let ((failures (conformance-failures (conformance-reading-adapter (constantly t)))))
    (is equal '("no body read before the body stage") (mapcar #'car failures))
    (true (search "validator" (second (first failures))))))

(define-test conformance-a-body-read-for-a-refusal-alone-is-reported
  (let ((failures (conformance-failures
                   (conformance-reading-adapter
                    (lambda (defects) (equal '(:no-validator) defects))))))
    (is equal '("no body read before the body stage") (mapcar #'car failures))
    (true (search "validator alone" (second (first failures))))))

(define-test conformance-a-body-read-for-a-pair-is-reported
  ;; the request that the validator and the body would both refuse: refused at the
  ;; validator, so the body must not be read, whatever the later stage is
  (let ((failures (conformance-failures
                   (conformance-reading-adapter
                    (lambda (defects) (equal '(:no-validator :invalid-body) defects))))))
    (is equal '("no body read before the body stage") (mapcar #'car failures))
    (true (search "validator before body" (second (first failures))))))

;;; E. The expected codes are the library's

(define-test conformance-the-codes-the-suite-expects-are-the-librarys
  (is string= "not_found" (route-answer-problem-code :not-found))
  (is string= "precondition_failed" (outcome-problem-code :revision-precondition-failed))
  (is string= "validation_error" (outcome-problem-code :validation-failed)))

;;; F. An operation that declares an idempotency key

(define-test conformance-an-idempotency-key-calls-for-what-its-cases-need
  ;; an adapter written before the operation took a key; keyed-conformance-tests.lisp
  ;; holds the cases themselves
  (let* ((adapter (conformance-adapter
                   :manifest (conformance-manifest-with (second *conformance-extra-data*))
                   :run (lambda (&rest arguments)
                          (declare (ignore arguments))
                          (values :handled :ok))))
         (findings (conformance-findings adapter "builders")))
    (is = 5 (length findings))
    (dolist (needed '(":key-reused" ":repeated" ":run-with-gate" ":replay-code" ":record-count"))
      (true (find-if (lambda (finding)
                       (and (search "archives.createKeyedThing" finding) (search needed finding)))
                     findings)
            needed))))

;;; H. A finding never shows a value

(defun conformance-all-findings-text (adapter)
  (format nil "~S" (conformance-failures adapter)))

(define-test conformance-an-unknown-answer-is-described-by-its-type-only
  (let ((text (conformance-all-findings-text
               (conformance-adapter
                :wrap (lambda (run)
                        (declare (ignore run))
                        (lambda (&rest arguments)
                          (declare (ignore arguments))
                          (values :tok-s3cret "tok-s3cret")))))))
    (false (search "tok-s3cret" (string-downcase text)))
    (true (search "an answer of type SYMBOL" text))))

(define-test conformance-a-refusal-that-is-no-refusal-is-described-by-its-type-only
  (let ((text (conformance-all-findings-text
               (conformance-adapter
                :wrap (lambda (run)
                        (declare (ignore run))
                        (lambda (&rest arguments)
                          (declare (ignore arguments))
                          (values :refused "tok-s3cret")))))))
    (false (search "tok-s3cret" text))
    (true (search "a refusal of type" text))))

(define-test conformance-a-result-code-that-is-no-string-is-described-by-its-type-only
  (let ((text (conformance-all-findings-text
               (konbini.lib.http.conformance:make-request-stage-adapter
                :manifest *conformance-manifest*
                :run (conformance-fixture-run '(:lookup :revision :handler) nil)
                :build-request #'conformance-fixture-build-request
                :defects #'conformance-fixture-defects
                :make-context (lambda () :the-subject-context)
                :result-code (lambda (result)
                               (declare (ignore result))
                               (list "tok-s3cret"))))))
    (false (search "tok-s3cret" text))
    (true (search "a result code of type CONS" text))))

;;; K. A broken adapter for each pair the fixture has

(define-test conformance-validator-run-after-lookup-is-reported
  (is equal '("validator before lookup")
      (conformance-failed-cases
       (conformance-adapter
        :wrap (conformance-with-head
               (lambda (request head)
                 (if (and (member :no-validator (getf request :defects))
                          (member :missing-target (getf request :defects)))
                     (conformance-head-with-if-match head)
                     head)))))))

(define-test conformance-body-run-after-handler-is-reported
  (is equal '("body before handler")
      (conformance-failed-cases
       (conformance-adapter
        :wrap (conformance-with-request
               (lambda (request)
                 (if (and (member :invalid-body (getf request :defects))
                          (member :handler-refuses (getf request :defects)))
                     (list* :defects (remove :invalid-body (getf request :defects)) request)
                     request)))))))

(define-test conformance-lookup-run-after-handler-is-reported
  (is equal '("lookup before handler")
      (conformance-failed-cases
       (conformance-adapter
        :wrap (conformance-with-request
               (lambda (request)
                 (if (and (member :missing-target (getf request :defects))
                          (member :handler-refuses (getf request :defects)))
                     (list* :target :present
                            :defects (remove :missing-target (getf request :defects))
                            request)
                     request)))))))

;;; L. Survivors of the review

(define-test conformance-the-suite-passes-the-adapters-own-context
  ;; the fixture's handler refuses a context that is not the one its builder is for
  (let ((failures (conformance-failures
                   (conformance-adapter
                    :wrap (conformance-with-stages
                           (lambda (admit transport authenticate rate-limit)
                             (declare (ignore authenticate))
                             (make-application-stages
                              :admit admit :transport transport
                              :authenticate (lambda (route head connection)
                                              (declare (ignore route head connection))
                                              (values :pass :another-context))
                              :rate-limit rate-limit)))))))
    (true (member "valid" (mapcar #'car failures) :test #'string=))))

(define-test conformance-lookup-is-tried-for-an-unauthenticated-operation
  ;; only the sign-in has its lookup and its handler adjacent
  (is equal '("lookup before handler")
      (conformance-failed-cases
       (conformance-adapter
        :wrap (conformance-only-for
               '("archives.signIn")
               (conformance-with-request
                (lambda (request)
                  (if (and (member :missing-target (getf request :defects))
                           (member :handler-refuses (getf request :defects)))
                      (list* :target :present
                             :defects (remove :missing-target (getf request :defects))
                             request)
                      request))))))))

(define-test conformance-every-operation-that-has-a-pair-is-tried
  ;; replaceThing and patchThing both have the validator and body adjacent: the second is broken
  (let ((failures (conformance-failures
                   (conformance-adapter
                    :wrap (conformance-only-for
                           '("archives.patchThing")
                           (conformance-with-head
                            (lambda (request head)
                              (if (and (member :invalid-body (getf request :defects))
                                       (member :no-validator (getf request :defects)))
                                  (conformance-head-with-if-match head)
                                  head))))))))
    (is equal '("validator before body") (mapcar #'car failures))
    (is = 1 (length (cdr (first failures))))
    (true (search "archives.patchThing" (second (first failures))))))

;;; A handler's own refusal that comes back with another check's code

(defun conformance-handler-answers-with (override)
  "An adapter whose request that only the handler would refuse is answered with the
code of another check: OVERRIDE is a property list put in front of the request."
  (conformance-adapter
   :wrap (conformance-with-request
          (lambda (request)
            (if (equal '(:handler-refuses) (getf request :defects))
                (append override request)
                request)))))

(define-test conformance-a-handler-refusal-answered-with-the-revisions-code-is-reported
  (let ((failures (conformance-failures
                   (conformance-handler-answers-with
                    '(:validator? t :if-match "\"stale\"" :defects (:handler-refuses))))))
    (is equal '("each refusal alone") (mapcar #'car failures))
    (is = 5 (length (cdr (first failures))))
    (true (search "handler alone" (second (first failures))))
    (true (search "precondition_failed" (second (first failures))))))

(define-test conformance-a-handler-refusal-answered-with-the-lookups-code-is-reported
  (let ((failures (conformance-failures
                   (conformance-handler-answers-with
                    '(:target :missing :defects (:handler-refuses))))))
    (is equal '("each refusal alone") (mapcar #'car failures))
    (is = 5 (length (cdr (first failures))))
    (true (search "not_found" (second (first failures))))))

;;; The groups the suite names (ADR 0002, "Conformance checks", bullet 4)

(define-test conformance-the-suite-names-its-one-group-for-the-lint
  (is equal '("request-stage-order")
      (konbini.lib.test-support:suite-group-names '#:konbini.lib.http.conformance))
  (let ((groups (konbini.lib.http.conformance:conformance-groups)))
    (is = 1 (length groups))
    (is string= "request-stage-order"
        (konbini.lib.test-support:conformance-group-name (first groups)))
    (false (eq groups (konbini.lib.http.conformance:conformance-groups)))))
