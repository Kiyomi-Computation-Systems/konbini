(in-package #:konbini.lib.http.tests)

;;;; The cases of REQUEST-STAGE-ORDER for an operation that takes an idempotency
;;;; key (Phase 3 plan, WP15), held as conformance-tests.lisp holds the others: one
;;;; conforming fixture, and broken ones that differ from it in one thing. Its
;;;; records are a list in memory: the real ones are the matter of
;;;; konbini.lib.idempotency/conformance. Helpers of this file are prefixed KEYED-.

(defparameter *keyed-manifest*
  (read-route-manifest
   (list :operations
         (list (conformance-operation-data :post "/things" "archives.createKeyedThing"
                                           '(:body :json :idempotency-key :accepted))
               ;; a retry is answered with a refusal, as for an answer that held a secret
               (conformance-operation-data :post "/things/{thing_id}/tokens"
                                           "archives.createToken"
                                           '(:body :json :idempotency-key :accepted))))))

;; An operation with no body, whose path names what it acts on. No two valid requests on one
;; path differ, so its key is never reused for another.
(defun keyed-bodiless-manifest (&rest request)
  (read-route-manifest
   (list :operations
         (list (conformance-operation-data :post "/things/{thing_id}/refreshes"
                                           "archives.refresh"
                                           (list* :body :none :idempotency-key :accepted
                                                  request))))))

(defparameter *keyed-codes*
  '(("archives.createKeyedThing" . nil)
    ("archives.createToken" . "credential_secret_not_replayable")))

(defun keyed-code (operation-id)
  (cdr (assoc operation-id *keyed-codes* :test #'string=)))

(defun keyed-defects (operation-id)
  (cond ((string= operation-id "archives.refresh") '(:repeated :missing-target :unknown-query))
        (t (append '(:invalid-body :handler-refuses :key-reused :repeated)
                   (when (string= operation-id "archives.createToken") '(:missing-target))))))

(defun keyed-adapter (&key broken (manifest *keyed-manifest*) (defects #'keyed-defects) (run-with-gate? t) (replay-code? t)
                        (record-count? t) overtaken-code)
  "The adapter of the fixture. BROKEN names the one thing in which it differs from the
conforming one:

  :GATE-IN-THE-VALIDATION    looks for the record before it judges the body
  :LOOKUP-IN-THE-GATE        looks for the target before the record
  :LOOKS-IN-THE-HANDLER-ALONE  its gate passes everything
  :SKIPS-THE-SECOND-LOOK     its handler does not look again
  :IGNORES-THE-WRAPPER       takes its own gate, not the one it is handed
  :DOES-NOTHING-WITH-THE-KEY  its gate passes everything, and its handler does not look
  :REFUSES-ONE-THAT-OVERTAKES  its handler refuses a request inside another"
  (let ((records '()) (keys 0) (depth 0))
    (labels
        ((record (key) (assoc key records :test #'string=))
         (found (operation-id record body)
           ;; what a gate answers for RECORD
           (cond ((not (string= (cdr record) body))
                  (values :refuse (outcome-refusal :idempotency-key-reused)))
                 ((keyed-code operation-id)
                  (values :refuse (make-refusal (keyed-code operation-id))))
                 (t (values :replay :ok))))
         (missing? (request)
           (equal "missing" (cdr (first (getf request :path-parameters)))))
         (build-request (operation-id asked)
           (dolist (defect asked)
             (unless (member defect (funcall defects operation-id))
               (error 'type-error :datum defect :expected-type 'null)))
           (let* ((key (format nil "key-~D" (incf keys)))
                  (body (format nil "{\"handler\":\"~A\"~A}"
                                (if (member :handler-refuses asked) "refuses" "")
                                (if (member :invalid-body asked) ",\"invalid\":1" "")))
                  (bodiless? (string= operation-id "archives.refresh"))
                  (chunks (list (stages-octets body))))
             (when (member :key-reused asked) (push (cons key "another body") records))
             (when (member :repeated asked) (push (cons key (if bodiless? "" body)) records))
             (values (list :unknown-query? (and (member :unknown-query asked) t)
                           :path-parameters
                           (list (cons "thing_id"
                                       (if (member :missing-target asked) "missing" "there"))))
                     (make-request-head :content-type "application/json" :idempotency-key key)
                     (if bodiless? nil (lambda () (pop chunks))))))
         (run (wrap operation-id application-stages head request read-chunk max-body-bytes)
           (let ((key (head-idempotency-key head)))
             (flet ((validate (context request body)
                      (declare (ignore context))
                      (cond ((and (eq broken :gate-in-the-validation) (record key))
                             (found operation-id (record key) "no body"))
                            ((or (getf request :unknown-query?)
                                 (and body (nth-value 1 (konbini.lib.json:json-object-get
                                                         body "invalid"))))
                             (values :refuse (outcome-refusal :validation-failed)))
                            (t (values :pass body))))
                    (gate (context request input octets key)
                      (declare (ignore context input))
                      (let ((body (map 'string #'code-char octets)))
                        (cond ((and (eq broken :lookup-in-the-gate) (missing? request))
                               (values :refuse (make-refusal "not_found")))
                              ((and (record key)
                                    (not (member broken '(:looks-in-the-handler-alone
                                                          :does-nothing-with-the-key))))
                               (found operation-id (record key) body))
                              (t (values :pass (cons key body))))))
                    (handle (context request input keyed)
                      (declare (ignore context))
                      (let ((record (and (not (member broken '(:skips-the-second-look
                                                                   :does-nothing-with-the-key)))
                                         (record (car keyed)))))
                        (cond ((missing? request) (make-refusal "not_found"))
                              (record
                               (nth-value 1 (found operation-id record (cdr keyed))))
                              ((and (eq broken :refuses-one-that-overtakes) (< 1 depth))
                               (make-refusal "conflict"))
                              ((and input (equal "refuses" (konbini.lib.json:json-object-get
                                                            input "handler")))
                               (make-refusal "conflict"))
                              (t (push keyed records) :ok)))))
               (run-request-stages
                application-stages head :found
                :route (ruled-route manifest operation-id) :request request
                :max-body-bytes max-body-bytes :read-chunk read-chunk
                :operation-stages (make-operation-stages
                                   :validate #'validate
                                   :idempotency-gate (if (eq broken :ignores-the-wrapper)
                                                         #'gate
                                                         (funcall wrap #'gate))
                                   :handler #'handle))))))
      (konbini.lib.http.conformance:make-request-stage-adapter
       :manifest manifest
       :run (lambda (&rest arguments) (apply #'run #'identity arguments))
       :build-request #'build-request
       :defects defects
       :make-context (lambda () (rules-context :session))
       :result-code (lambda (result) (if (refusal? result) (refusal-code result) nil))
       :run-with-gate (and run-with-gate?
                           (lambda (&rest arguments)
                             (incf depth)
                             (multiple-value-prog1 (apply #'run arguments)
                               (decf depth))))
       :replay-code (and replay-code? #'keyed-code)
       :overtaken-code overtaken-code
       :record-count (and record-count? (lambda () (length records)))))))

(defun keyed-findings (&rest arguments)
  "The findings of the case of the idempotency gate for a KEYED-ADAPTER of ARGUMENTS, and
the names of the cases that fail."
  (let ((adapter (apply #'keyed-adapter arguments)))
    (values (conformance-findings adapter "the idempotency gate")
            (conformance-failed-cases (apply #'keyed-adapter arguments)))))

(define-test keyed-the-conforming-fixture-has-no-failures
  (is equal '() (conformance-failures (keyed-adapter))))

(define-test keyed-a-gate-before-the-validation-is-reported
  (is equal '("archives.createKeyedThing: a reused key alone: expected refused at idempotency with idempotency_key_reused, came back refused at body with idempotency_key_reused"
              "archives.createKeyedThing: a repeat alone: expected replayed, came back refused at body with idempotency_key_reused"
              "archives.createKeyedThing: body before idempotency: expected refused at body with validation_error, came back refused at body with idempotency_key_reused")
      (remove-if (lambda (finding) (search "createToken" finding))
                 (keyed-findings :broken :gate-in-the-validation)))
  (is equal '("the idempotency gate")
      (nth-value 1 (keyed-findings :broken :gate-in-the-validation))))

(define-test keyed-a-lookup-before-the-gate-is-reported
  (multiple-value-bind (findings cases) (keyed-findings :broken :lookup-in-the-gate)
    (is equal '("archives.createToken: idempotency before lookup: expected refused at idempotency with credential_secret_not_replayable, came back refused at idempotency with not_found")
        findings)
    ;; the target's absence, alone, is the lookup's to say
    (is equal '("each refusal alone" "lookup before handler" "the idempotency gate") cases)))

(define-test keyed-a-gate-that-looks-at-nothing-is-reported
  (is equal '("archives.createKeyedThing: a reused key alone: expected refused at idempotency with idempotency_key_reused, came back handled with idempotency_key_reused"
              "archives.createKeyedThing: a repeat alone: expected replayed, came back handled with no problem code"
              "archives.createToken: a reused key alone: expected refused at idempotency with idempotency_key_reused, came back handled with idempotency_key_reused"
              "archives.createToken: a repeat alone: expected refused at idempotency with credential_secret_not_replayable, came back handled with credential_secret_not_replayable"
              "archives.createToken: idempotency before lookup: expected refused at idempotency with credential_secret_not_replayable, came back handled with not_found")
      (keyed-findings :broken :looks-in-the-handler-alone)))

(define-test keyed-a-handler-that-does-not-look-again-is-reported
  (is equal '("archives.createKeyedThing: a request that is overtaken after the gate: 2 records were stored for one key"
              "archives.createToken: a request that is overtaken after the gate: expected handled with credential_secret_not_replayable, came back handled with no problem code"
              "archives.createToken: a request that is overtaken after the gate: 2 records were stored for one key")
      (keyed-findings :broken :skips-the-second-look))
  (is equal '("the idempotency gate")
      (nth-value 1 (keyed-findings :broken :skips-the-second-look))))

(define-test keyed-a-request-that-overtakes-and-fails-is-reported
  ;; a race with a request that did nothing would show nothing
  (is equal '("archives.createKeyedThing: a request that is overtaken after the gate: the one that overtook it came back handled with conflict"
              "archives.createToken: a request that is overtaken after the gate: the one that overtook it came back handled with conflict")
      (keyed-findings :broken :refuses-one-that-overtakes)))

;;; An operation with no body

(defun keyed-waivers (&rest arguments)
  (konbini.lib.http.conformance:request-stage-order-waivers
   (apply #'keyed-adapter arguments)))

(define-test keyed-an-operation-without-a-body-is-tried
  (let ((manifest (keyed-bodiless-manifest)))
    (is equal '() (conformance-failures (keyed-adapter :manifest manifest)))
    (is equal '("archives.refresh: a repeat alone: expected replayed, came back handled with no problem code"
                "archives.refresh: idempotency before lookup: expected replayed, came back handled with not_found"
                "archives.refresh: a request that is overtaken after the gate: 2 records were stored for one key")
        (keyed-findings :manifest manifest :broken :does-nothing-with-the-key))
    (is equal '("archives.refresh: a request that is overtaken after the gate: 2 records were stored for one key")
        (keyed-findings :manifest manifest :broken :skips-the-second-look))
    ;; stage 5 has the names of the query to judge
    (is equal '("archives.refresh: a repeat alone: expected replayed, came back refused at body with idempotency_key_reused"
                "archives.refresh: body before idempotency: expected refused at body with validation_error, came back refused at body with idempotency_key_reused"
                "archives.refresh: idempotency before lookup: expected replayed, came back refused at body with idempotency_key_reused")
        (keyed-findings :manifest manifest :broken :gate-in-the-validation))))

(define-test keyed-what-an-operation-without-a-body-is-not-tried-with-is-listed
  (let ((manifest (keyed-bodiless-manifest)))
    (is equal '(("archives.refresh" :key-reused)) (keyed-waivers :manifest manifest))
    (is equal '(("archives.refresh" :key-reused :unknown-query))
        (keyed-waivers :manifest manifest
                       :defects (constantly '(:repeated :missing-target))))
    (is equal '("the idempotency gate")
        (conformance-failed-cases
         (keyed-adapter :manifest manifest :broken :does-nothing-with-the-key
                        :defects (constantly '(:repeated :missing-target))))))
  (is equal '() (keyed-waivers))
  ;; a reused key is left out by no operation whose requests can differ
  (is equal '("archives.refresh: its builder cannot make the defect :key-reused that its declaration calls for")
      (conformance-findings
       (keyed-adapter :manifest (keyed-bodiless-manifest :query '("force"))) "builders"))
  ;; what is missing by mistake is a finding, not a line of the list
  (let ((defects (lambda (operation-id) (remove :key-reused (keyed-defects operation-id)))))
    (is equal '() (keyed-waivers :defects defects))
    (is equal '() (keyed-waivers :manifest (keyed-bodiless-manifest :query '("force"))))
    (is equal '("builders") (conformance-failed-cases (keyed-adapter :defects defects)))))

(define-test keyed-a-gate-that-is-not-the-suites-is-reported
  (is equal (mapcar (lambda (row)
                      (format nil "~A: a request that is overtaken after the gate: it did not ~
                                   pass the gate that the suite handed back once" (car row)))
                    *keyed-codes*)
      (keyed-findings :broken :ignores-the-wrapper)))

(define-test keyed-another-outcome-of-the-race-is-stated-apart
  (is equal '("archives.createKeyedThing: a request that is overtaken after the gate: expected handled with already_active, came back handled with no problem code"
              "archives.createToken: a request that is overtaken after the gate: expected handled with already_active, came back handled with credential_secret_not_replayable")
      (keyed-findings :overtaken-code (constantly "already_active"))))

(define-test keyed-an-adapter-without-what-a-key-calls-for-is-reported
  (flet ((builders (&rest arguments)
           (let ((adapter (apply #'keyed-adapter arguments)))
             (is equal '("builders") (conformance-failed-cases adapter))
             (remove-if (lambda (finding) (search "createToken" finding))
                        (conformance-findings adapter "builders")))))
    (dolist (row '((:run-with-gate? ":run-with-gate") (:replay-code? ":replay-code")
                   (:record-count? ":record-count")))
      (is equal (list (format nil "archives.createKeyedThing: the adapter has no ~A, which its ~
                                   declaration calls for" (second row)))
          (builders (first row) nil)))
    (dolist (defect '(:key-reused :repeated))
      (is equal (list (format nil "archives.createKeyedThing: its builder cannot make the ~
                                   defect ~(~S~) that its declaration calls for" defect))
          (builders :defects (lambda (operation-id)
                               (remove defect (keyed-defects operation-id))))))))
