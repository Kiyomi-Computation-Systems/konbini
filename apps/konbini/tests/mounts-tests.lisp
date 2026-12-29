(in-package #:konbini.app.tests)

;;;; The mounts of the application's capabilities (ADR 0003, "Mount
;;;; validation", rule 9, "Provider route validation") and the request path
;;;; through the library's stages (ADR 0018). The startup itself is tested with
;;;; the coordinator's fakes; here are the pure parts of mounts.lisp and the
;;;; dispatch of what step 6 bound.

;;; Helpers

(defun mt-spec (id &rest capability-ids)
  "A service spec of ID with one capability for each of CAPABILITY-IDS."
  (make-service-spec :id id :constructor (constantly nil)
                     :capabilities (mapcar #'capability capability-ids)))

(defun mt-reason-of (thunk)
  "The reason and the capability of the CAPABILITY-PROVIDER-INVALID THUNK
signals, or :OK."
  (handler-case (progn (funcall thunk) :ok)
    (capability-provider-invalid (condition)
      (list (capability-provider-invalid-reason condition)
            (capability-provider-invalid-capability condition)))))

;;; mounted-capabilities and mount-bindings

(define-test mounts-the-capabilities-are-those-of-the-given-services-in-order
  (let* ((a (mt-spec :a :x :y))
         (b (mt-spec :b))
         (c (mt-spec :c :z))
         (entries (mounted-capabilities (list a b c))))
    (is equal '(:x :y :z) (mapcar (lambda (entry) (capability-spec-id (car entry))) entries))
    (is equal '(:a :a :c) (mapcar (lambda (entry) (service-spec-id (cdr entry))) entries))
    (is equal '() (mounted-capabilities '()))
    (fail (mounted-capabilities :a) type-error)))

(define-test mounts-the-bindings-take-the-mount-from-the-lookup
  (is equal '((:x . "mount of application.capability.x.mount")
              (:z . "mount of application.capability.z.mount"))
      (mount-bindings (list (mt-spec :a :x) (mt-spec :c :z))
                      (lambda (key) (format nil "mount of ~A" key))))
  (is equal '() (mount-bindings '() #'identity))
  (fail (mount-bindings '() :not-a-function) type-error))

;;; Rule 9

(define-test mounts-rule-9-a-capability-with-one-enabled-provider-passes
  "ADR 0003, \"Mount validation\", rule 9."
  (is eq :ok (mt-reason-of (lambda ()
                             (check-capability-providers '((:x . "/api/v1/x") (:y . "/api/v1/y"))
                                                         (list (mt-spec :a :x) (mt-spec :b :y))))))
  (is eq :ok (mt-reason-of (lambda () (check-capability-providers '() '())))))

(define-test mounts-rule-9-a-capability-no-enabled-service-provides-is-refused
  "ADR 0003, rule 9: its capability is enabled. A disabled service is not among
the enabled ones, so a binding for its capability is refused."
  (is equal '(:not-provided :x)
      (mt-reason-of (lambda ()
                      (check-capability-providers '((:x . "/api/v1/x")) (list (mt-spec :a :y))))))
  (is equal '(:not-provided :x)
      (mt-reason-of (lambda () (check-capability-providers '((:x . "/api/v1/x")) '())))))

(define-test mounts-rule-9-a-capability-with-two-providers-is-refused
  "ADR 0003, rule 9: supplied by exactly one provider."
  (is equal '(:multiple-providers :x)
      (mt-reason-of (lambda ()
                      (check-capability-providers '((:x . "/api/v1/x"))
                                                  (list (mt-spec :a :x) (mt-spec :b :x))))))
  (is equal '(:multiple-providers :x)
      (mt-reason-of (lambda ()
                      (check-capability-providers '((:x . "/api/v1/x"))
                                                  (list (mt-spec :a :x :x)))))))

(define-test mounts-rule-9-names-the-first-binding-at-fault
  (is equal '(:not-provided :q)
      (mt-reason-of (lambda ()
                      (check-capability-providers '((:x . "/api/v1/x") (:q . "/api/v1/q")
                                                    (:r . "/api/v1/r"))
                                                  (list (mt-spec :a :x))))))
  (fail (check-capability-providers :x '()) type-error)
  (fail (check-capability-providers '() :x) type-error))

(define-test mounts-rule-9-report-names-the-capability-and-the-reason-only
  (let ((condition (make-condition 'capability-provider-invalid :reason :not-provided
                                                                :capability :archives)))
    (is string= "The capability archives is refused (not-provided)."
        (princ-to-string condition))
    (true (typep condition 'konbini.lib.http:http-surface-error))))

;;; All nine rules

(defun mt-fault-of (specs mounts)
  "The reason and the capabilities of the refusal of VALIDATE-CAPABILITY-MOUNTS
of SPECS with MOUNTS, an alist of capability and mount, as the lookup; :OK when
none."
  (handler-case (progn (validate-capability-mounts
                        specs (lambda (key)
                                (cdr (find key mounts :test #'string=
                                                      :key (lambda (entry)
                                                             (capability-mount-key
                                                              (string-downcase
                                                               (symbol-name (car entry)))))))))
                       :ok)
    (capability-provider-invalid (condition)
      (list (capability-provider-invalid-reason condition)
            (capability-provider-invalid-capability condition)))
    (konbini.lib.http:mount-invalid (condition)
      (list (konbini.lib.http:mount-invalid-reason condition)
            (konbini.lib.http:mount-invalid-capability condition)))))

(define-test mounts-all-nine-rules-apply-to-the-capabilities-of-the-given-services
  "ADR 0003, \"Mount validation\". Rules 1 to 8 are the library's, and rule 9 is
the application's; both are one call."
  (let ((specs (list (mt-spec :a :x) (mt-spec :b :y))))
    (is eq :ok (mt-fault-of specs '((:x . "/api/v1/x") (:y . "/api/v1/y"))))
    (is equal '(:trailing-slash :y) (mt-fault-of specs '((:x . "/api/v1/x") (:y . "/api/v1/y/"))))
    (is equal '(:duplicate :x) (mt-fault-of specs '((:x . "/api/v1/x") (:y . "/api/v1/x"))))
    (is equal '(:overlap :x) (mt-fault-of specs '((:x . "/api/v1/x") (:y . "/api/v1/x/y"))))
    ;; rule 9: two providers of :x, whatever the mounts say
    (is equal '(:multiple-providers :x)
        (mt-fault-of (list (mt-spec :a :x) (mt-spec :b :x)) '((:x . "/api/v1/x"))))
    (is equal '(:multiple-providers :x)
        (mt-fault-of (list (mt-spec :a :x) (mt-spec :b :x)) '((:x . "/api/v1/bad/"))))
    (is eq :ok (mt-fault-of '() '()))))

;;; Who a refusal is recorded against

(define-test mounts-a-refusal-is-recorded-against-the-service-of-its-one-capability
  (let ((specs (list (mt-spec :a :x) (mt-spec :b :y))))
    (flet ((owner (bindings)
             (handler-case (progn (konbini.lib.http:validate-mounts bindings) :none)
               (konbini.lib.http:mount-invalid (condition) (refusal-owner condition specs)))))
      (is string= "b" (owner '((:x . "/api/v1/x") (:y . "/api/v1/y/"))))
      (is string= "a" (owner '((:x . "/api/v1/X") (:y . "/api/v1/y"))))
      (is string= "application" (owner '((:x . "/api/v1/x") (:y . "/api/v1/x"))))
      (is string= "application" (owner '((:x . "/api/v1/x") (:y . "/api/v1/x/y")))))
    (is string= "b" (refusal-owner (make-condition 'capability-provider-invalid
                                                   :reason :not-provided :capability :y)
                                   specs))
    (is string= "application" (refusal-owner (make-condition 'capability-provider-invalid
                                                              :reason :not-provided
                                                              :capability :nobody)
                                             specs))))

(define-test mounts-a-composition-refusal-is-recorded-against-the-manifest-that-holds-the-operation
  (let* ((specs (list (mt-spec :a :x) (mt-spec :b :y)))
         (mounts (konbini.lib.http:validate-mounts '((:x . "/api/v1/x") (:y . "/api/v1/y"))))
         (operation (lambda (id)
                      (list :method :get :template "/t" :operation-id id :kind :non-json
                            :policy '(:authentication) :contract "c" :handler-factory #'identity)))
         (manifest (lambda (&rest ids)
                     (konbini.lib.http:read-route-manifest
                      (list :operations (mapcar operation ids))))))
    (flet ((owner (manifests)
             (handler-case (progn (konbini.lib.http:compose-route-table mounts manifests) :none)
               (konbini.lib.http:composition-invalid (condition)
                 (refusal-owner condition specs manifests)))))
      ;; an identifier outside the capability, in the manifest of y
      (is string= "b" (owner (list (cons :x (funcall manifest "x.one"))
                                   (cons :y (funcall manifest "x.two")))))
      ;; one identifier twice in one manifest
      (is string= "a" (owner (list (cons :x (funcall manifest "x.one" "x.one")))))
      ;; one identifier in two manifests: not one capability
      (is string= "application"
          (owner (list (cons :x (funcall manifest "x.one"))
                       (cons :y (funcall manifest "x.one"))))))))

;;; The URL builder

(define-test mounts-the-url-builder-puts-the-mount-in-front-of-a-path-below-it
  "ADR 0003, \"Provider route validation\": the application supplies a capability
URL builder."
  (let ((builder (make-capability-url-builder "/api/v1/archives")))
    (is string= "/api/v1/archives/bookmarks/7" (funcall builder "/bookmarks/7"))
    (is string= "/api/v1/archives/a-b/c" (funcall builder "/a-b/c"))
    (false (eq (funcall builder "/a") (funcall builder "/a")) "a fresh string")
    (dolist (bad (list "bookmarks" "" "/" "/a/" "/a//b" "//" nil :x 3 '("/a")))
      (fail (funcall builder bad) type-error))
    (fail (make-capability-url-builder nil) type-error)))

(define-test mounts-the-url-builder-keeps-its-own-copy-of-the-mount
  (let* ((mount (copy-seq "/api/v1/archives"))
         (builder (make-capability-url-builder mount)))
    (setf (char mount 8) #\X)
    (is string= "/api/v1/archives/a" (funcall builder "/a"))))

;;; The request path through the stages

(defun mt-handler-for (body)
  "A handler factory whose handler answers 200 with BODY and counts nothing."
  (lambda (service context)
    (declare (ignore service context))
    (fk-stages (lambda (request)
                 (declare (ignore request))
                 (list 200 '() body)))))

(defun mt-start (manifest &rest arguments)
  "An application of the fakes with the manifest function MANIFEST for beta,
started; the world, the application and the listener are returned."
  (multiple-value-bind (world profile application listener)
      (apply #'fk-listened-setup :manifests (list (cons "beta" manifest)) :providers nil
                                 arguments)
    (declare (ignore profile))
    (is eq :running (start-application! application))
    (values world application listener)))

(define-test dispatch-two-methods-at-one-template-reach-their-own-handlers
  "A route is told from another by the route, not by its template: GET and POST
at one path have two handlers, and a HEAD is the GET's."
  (multiple-value-bind (world application)
      (mt-start (fk-manifest-of
                 (fk-operation "beta" "/x" :operation-id "beta.read"
                                           :handler-factory (mt-handler-for "read"))
                 (fk-operation "beta" "/x" :method :post :operation-id "beta.write"
                                           :handler-factory (mt-handler-for "write"))))
    (declare (ignore world))
    (is equal "read" (third (handle-request! application :get "/api/v1/beta/x")))
    (is equal "write" (third (handle-request! application :post "/api/v1/beta/x")))
    (is equal "" (third (handle-request! application :head "/api/v1/beta/x")))
    (is equal 200 (first (handle-request! application :head "/api/v1/beta/x")))
    (is equal "GET, HEAD, POST"
        (getf (second (handle-request! application :put "/api/v1/beta/x")) :allow))
    (stop-application! application)))

(define-test dispatch-a-literal-route-is-taken-before-a-parameter-route
  "ADR 0003, \"Route composition\": the literal always wins."
  (multiple-value-bind (world application)
      (mt-start (fk-manifest-of
                 (fk-operation "beta" "/items/{item_id}" :operation-id "beta.item"
                                                         :handler-factory (mt-handler-for "item"))
                 (fk-operation "beta" "/items/current" :operation-id "beta.current"
                                                       :handler-factory
                                                       (mt-handler-for "current"))))
    (declare (ignore world))
    (is equal "current" (third (handle-request! application :get "/api/v1/beta/items/current")))
    (is equal "item" (third (handle-request! application :get "/api/v1/beta/items/other")))
    (stop-application! application)))

(define-test dispatch-an-authenticated-operation-is-refused-401-by-the-deny-all-authenticator
  "ADR 0018: stage 1 is the application's. Until a real authenticator exists the
application's refuses every request to an operation that needs one, and the
handler is not called."
  (let ((calls 0))
    (multiple-value-bind (world application)
        (mt-start (fk-manifest-of
                   (fk-operation "beta" "/secret" :operation-id "beta.secret"
                                                  :request '(:authentication :required)
                                                  :handler-factory
                                                  (lambda (service context)
                                                    (declare (ignore service context))
                                                    (fk-stages (lambda (request)
                                                                 (declare (ignore request))
                                                                 (incf calls)
                                                                 (list 200 '() "secret")))))))
      (is equal '(401 "unauthorized")
          (dp-summary (handle-request! application :get "/api/v1/beta/secret")))
      (is = 0 calls)
      (is = 0 (application-in-flight application))
      (is equal '()
          (remove-if (lambda (event)
                       (member (second event) '("application_running" "request_completed")
                               :test #'string=))
                     (fk-reported world)))
      (stop-application! application))))

(define-test dispatch-an-unauthenticated-operation-never-reaches-the-authenticator
  (multiple-value-bind (world application)
      (mt-start (fk-manifest-of (fk-operation "beta" "/open" :operation-id "beta.open"
                                                             :handler-factory
                                                             (mt-handler-for "open"))))
    (declare (ignore world))
    (is equal "open" (third (handle-request! application :get "/api/v1/beta/open")))
    (stop-application! application)))

(define-condition mt-storage (storage-condition) ()
  (:report "A test storage condition."))

(define-test dispatch-a-storage-condition-in-a-handler-is-not-caught
  "ADR 0015, \"Failing safely\": nothing but ERROR is handled; the request is
released as it is unwound."
  (multiple-value-bind (world application)
      (mt-start (fk-manifest-of
                 (fk-operation "beta" "/storage" :operation-id "beta.storage"
                                                 :handler-factory
                                                 (lambda (service context)
                                                   (declare (ignore service context))
                                                   (konbini.lib.http:make-operation-stages
                                                    :handler (lambda (context request input)
                                                               (declare (ignore context request
                                                                                input))
                                                               (error 'mt-storage)))))))
    (declare (ignore world))
    (is eq :escaped (handler-case (handle-request! application :get "/api/v1/beta/storage")
                      (mt-storage () :escaped)))
    (is = 0 (application-in-flight application))
    (stop-application! application)))

(define-test dispatch-a-handler-error-is-500-and-reported-with-the-service
  (multiple-value-bind (world application)
      (mt-start (fk-manifest-of
                 (fk-operation "beta" "/boom" :operation-id "beta.boom"
                                              :handler-factory
                                              (lambda (service context)
                                                (declare (ignore service context))
                                                (fk-stages (lambda (request)
                                                             (declare (ignore request))
                                                             (error 'fk-error)))))))
    (is equal '(500 "internal_error")
        (dp-summary (handle-request! application :get "/api/v1/beta/boom")))
    (is equal '(("service" "beta" "condition" "FK-ERROR"))
        (mapcar (lambda (fields) (bd-without fields "request_id"))
                (bd-events world "request_failed")))
    (is = 0 (application-in-flight application))
    (stop-application! application)))

(define-test dispatch-a-request-before-a-gate-or-table-is-503-or-404
  (multiple-value-bind (world profile application) (fk-listened-setup)
    (declare (ignore world profile))
    (is = 503 (first (handle-request! application :get "/api/v1/beta/x")))
    (is eq :running (start-application! application))
    (is = 404 (first (handle-request! application :get "/api/v1/beta")))
    (is = 404 (first (handle-request! application :get "/api/v1/beta/x/")))
    (is = 404 (first (handle-request! application :get "/api/v1")))
    (is = 404 (first (handle-request! application :get "/api")))
    (stop-application! application)))

;;; HEAD and the response check (item C)

(defun mt-answer-start (&rest answers)
  "An application whose beta has one GET operation for each of ANSWERS, a list
of (TEMPLATE . FUNCTION OF REQUEST), started."
  (mt-start (apply #'fk-manifest-of
                   (mapcar (lambda (answer)
                             (fk-operation "beta" (car answer)
                                           :handler-factory
                                           (lambda (service context)
                                             (declare (ignore service context))
                                             (fk-stages (cdr answer)))))
                           answers))))

(define-test dispatch-a-head-has-the-status-and-headers-of-the-get-and-no-body
  (multiple-value-bind (world application)
      (mt-answer-start (cons "/gone" (lambda (request) (declare (ignore request))
                                       (list 302 '(:content-type "text/plain") "nothing")))
                       (cons "/busy" (lambda (request) (declare (ignore request))
                                       (list 201 '(:retry-after "3") "cancelled"))))
    (declare (ignore world))
    (is equal '(302 (:content-type "text/plain") "")
        (dp-without-id (handle-request! application :head "/api/v1/beta/gone")))
    (is equal '(201 (:retry-after "3") "")
        (dp-without-id (handle-request! application :head "/api/v1/beta/busy")))
    (is equal '(201 (:retry-after "3") "cancelled")
        (dp-without-id (handle-request! application :get "/api/v1/beta/busy")))
    (stop-application! application)))

(define-test dispatch-a-handler-answer-that-is-no-response-is-500-and-reported
  (multiple-value-bind (world application)
      (mt-answer-start (cons "/nil" (lambda (request) (declare (ignore request)) nil))
                       (cons "/short" (lambda (request) (declare (ignore request)) (list 200 '())))
                       (cons "/status" (lambda (request) (declare (ignore request))
                                         (list 99 '() "")))
                       (cons "/body" (lambda (request) (declare (ignore request))
                                       (list 200 '() 5)))
                       (cons "/headers" (lambda (request) (declare (ignore request))
                                          (list 200 '(:a 1) ""))))
    (dolist (path '("/nil" "/short" "/status" "/body" "/headers"))
      (dolist (method '(:get :head))
        (is equal '(500 "internal_error")
            (dp-summary (handle-request! application method
                                         (concatenate 'string "/api/v1/beta" path)))
            path)))
    (is = 10 (count "request_failed" (fk-reported world) :key #'second :test #'string=))
    (stop-application! application)))

;;; A refusal without a status (item D)

(define-test dispatch-a-refusal-whose-code-has-no-status-is-500-and-reported
  (multiple-value-bind (world application)
      (mt-start (fk-manifest-of
                 (fk-operation "beta" "/odd" :operation-id "beta.odd"
                                             :handler-factory
                                             (lambda (service context)
                                               (declare (ignore service context))
                                               (konbini.lib.http:make-operation-stages
                                                :validate (lambda (context request body)
                                                            (declare (ignore context request body))
                                                            (values :refuse
                                                                    (konbini.lib.http:make-refusal
                                                                     "no_such_status")))
                                                :handler (lambda (context request input)
                                                           (declare (ignore context request input))
                                                           (list 200 '() "never")))))))
    (is equal '(500 "internal_error")
        (dp-summary (handle-request! application :get "/api/v1/beta/odd")))
    (is equal '(("service" "beta" "problem_code" "no_such_status"
             "problem_fault" "undeclared"))
        (mapcar (lambda (fields) (bd-without fields "request_id"))
                (bd-events world "request_failed")))
    (is = 0 (application-in-flight application))
    (stop-application! application)))

;;; The manifest functions (item D)

(define-test coordinator-a-manifest-function-is-called-once-at-step-2-and-never-when-disabled
  (let ((calls (list (list "alpha") (list "beta") (list "gamma"))))
    (flet ((counting (name)
             (cons name (lambda ()
                          (push :call (cdr (assoc name calls :test #'string=)))
                          (fk-manifest name (mt-handler-for name))))))
      (multiple-value-bind (world profile application)
          (fk-listened-setup :pairs '(("application.service.gamma.enabled" . "false"))
                             :manifests (mapcar #'counting +fk-names+) :providers nil)
        (declare (ignore profile))
        (is eq :running (start-application! application))
        (is equal '(:call) (cdr (assoc "alpha" calls :test #'string=)))
        (is equal '(:call) (cdr (assoc "beta" calls :test #'string=)))
        (is equal '() (cdr (assoc "gamma" calls :test #'string=)) "a disabled service's")
        (is = 200 (first (handle-request! application :get "/api/v1/alpha/x")))
        (is equal '(:call) (cdr (assoc "alpha" calls :test #'string=)) "none per request")
        (is eq nil (fk-refusal-event world))
        (stop-application! application)))))

;;; The checkpoints of step 6 and of the manifests (items D and E)

(define-test coordinator-the-shutdown-request-is-found-between-two-services-of-step-6
  (let* ((cell (list nil)))
    (multiple-value-bind (world profile application listener)
        (fk-listened-setup
         :providers (lambda (world)
                      (list (cons "alpha" (fk-x-provider world "alpha"))
                            (cons "beta" (lambda (service context)
                                           (declare (ignore service context))
                                           (request-stop! (car cell))
                                           (fk-log! world "beta" :routes)
                                           (fk-stages #'identity)))
                            (cons "gamma" (fk-x-provider world "gamma")))))
      (declare (ignore profile))
      (setf (car cell) application)
      (is eq :stopped (start-application! application))
      (is equal '(("alpha" :routes) ("beta" :routes))
          (remove :routes (fk-events world) :key #'second :test-not #'eq))
      (is = 0 (fk-listener-binds listener)))))

(define-test coordinator-the-shutdown-request-is-found-between-two-manifests-of-step-2
  (let ((cell (list nil))
        (called '()))
    (multiple-value-bind (world profile application)
        (fk-listened-setup
         :providers nil
         :manifests (list (cons "alpha" (lambda ()
                                          (push "alpha" called)
                                          (request-stop! (car cell))
                                          (fk-manifest "alpha" (mt-handler-for "a"))))
                          (cons "beta" (lambda ()
                                         (push "beta" called)
                                         (fk-manifest "beta" (mt-handler-for "b"))))))
      (declare (ignore profile))
      (setf (car cell) application)
      (is eq :stopped (start-application! application))
      (is equal '("alpha") (reverse called))
      (is equal '() (fk-world-constructions world)))))

;;; The predicates (item G)

(define-test mounts-the-new-structures-have-question-mark-predicates
  (true (capability-spec? (capability :x)))
  (false (capability-spec? :x))
  (false (capability-spec? nil))
  (true (composition? (konbini.app::%make-composition)))
  (false (composition? nil))
  (fail (refusal-owner :not-a-condition '()) type-error)
  (fail (validate-capability-mounts :not-a-list #'identity) type-error)
  (fail (validate-capability-mounts '() :not-a-function) type-error))
