;;;; The request handler, the admission gate in the application, readiness
;;;; and request drain (ADR 0007, "Liveness, readiness, and degradation" and
;;;; "Request admission and bounded shutdown"). These tests call
;;;; HANDLE-REQUEST! directly, over a listen function that binds nothing; the
;;;; listener's own tests use sockets.

(in-package #:konbini.app.tests)

;;; A service with one route that a test holds open.

(defclass dp-service ()
  ((name :initarg :name :reader dp-service-name)
   (mutex :initform (sb-thread:make-mutex :name "dp-service") :reader dp-service-mutex)
   (queue :initform (sb-thread:make-waitqueue) :reader dp-service-queue)
   (held :initform 0 :accessor dp-service-held)
   (released? :initform nil :accessor dp-service-released?)
   ;; Every call of a route handler, counted atomically
   (call-cell :initform (list 0) :reader dp-service-call-cell)
   ;; The log shared with the test: (:drain), (:stop), (:request-finished)
   (log :initarg :log :initform nil :reader dp-service-log)
   ;; The report function the constructor was given
   (reporter :initarg :reporter :initform nil :reader dp-service-reporter)
   ;; What an /observe request saw: the in-flight count and the cancel flag
   (observed :initform '() :accessor dp-service-observed)
   (application :initarg :application :initform nil :reader dp-service-application))
  (:documentation "A service that is always ready. Its route GET /hold counts
the request as held and returns 200 once DP-RELEASE! was called. The other
routes are listed at DP-ROUTES."))

(defstruct (dp-log (:copier nil))
  "A log shared by the test and the services it makes, newest first."
  (entries '()))

(defun dp-log-events (log)
  "The entries of LOG, oldest first."
  (reverse (dp-log-entries log)))

(defun dp-note! (service entry)
  "Append ENTRY to the log of SERVICE, when it has one."
  (when (dp-service-log service)
    (sb-ext:atomic-push entry (dp-log-entries (dp-service-log service)))))

(defun dp-make-service (&key name report-worker-event log &allow-other-keys)
  (make-instance 'dp-service :name name :log log :reporter report-worker-event))

(defmethod preflight-service! ((service dp-service) context)
  (declare (ignore context))
  (values))

(defmethod start-service! ((service dp-service) context ledger)
  (declare (ignore context ledger))
  (values))

(defmethod service-health ((service dp-service) &optional context)
  (declare (ignore context))
  (make-health :ready? t))

(defmethod drain-service! ((service dp-service))
  (dp-note! service :drain)
  (values))

(defmethod stop-service! ((service dp-service) context)
  (declare (ignore context))
  (dp-note! service :stop)
  (values))

(defun dp-hold (service)
  "The handler of GET /hold: wait until DP-RELEASE!, then 200."
  (lambda (request)
    (declare (ignore request))
    (sb-thread:with-mutex ((dp-service-mutex service))
      (incf (dp-service-held service))
      (sb-thread:condition-broadcast (dp-service-queue service))
      (unwind-protect
           (nlet-wait service)
        (decf (dp-service-held service))))
    (dp-note! service :request-finished)
    (list 200 '(:content-type "text/plain") "held")))

(defun nlet-wait (service)
  "Wait, holding the service's mutex, until it is released. At most 10 s."
  (let ((deadline (+ (get-internal-real-time) (* 10 internal-time-units-per-second)))
        (mutex (dp-service-mutex service)))
    (do ()
        ((or (dp-service-released? service) (>= (get-internal-real-time) deadline)))
      ;; A wait that times out may return without the mutex: take it again.
      (unless (sb-thread:condition-wait (dp-service-queue service) mutex :timeout 0.05)
        (unless (sb-thread:holding-mutex-p mutex)
          (sb-thread:grab-mutex mutex))))))

(defun dp-release! (service)
  "Let every held request of SERVICE finish."
  (sb-thread:with-mutex ((dp-service-mutex service))
    (setf (dp-service-released? service) t)
    (sb-thread:condition-broadcast (dp-service-queue service)))
  (values))

(define-condition dp-escape () ()
  (:documentation "Never signalled: the name of the catch tag below."))

(defun dp-count! (service)
  "Count one call of a route handler of SERVICE."
  (sb-ext:atomic-incf (car (dp-service-call-cell service))))

(defun dp-service-calls (service)
  "How many calls of a route handler SERVICE has had."
  (car (dp-service-call-cell service)))

(defun dp-routes (service)
  "The routes of SERVICE: GET /hold (see DP-HOLD), GET /ok (200), GET /boom
(signals an ERROR), GET /junk (returns a symbol), GET /escape (throws to the
tag DP-ESCAPE), GET /observe (records the in-flight count and 200) and GET
/cancel (waits until the request's :CANCELLED? is true, then 200). Every
handler counts its call."
  (flet ((counted (function)
           (lambda (request)
             (dp-count! service)
             (funcall function request))))
    (list (list :get "/hold" (let ((hold (dp-hold service)))
                               (counted hold)))
          (list :get "/ok" (counted (lambda (request)
                                      (declare (ignore request))
                                      (list 200 '(:content-type "text/plain") "ok"))))
          (list :get "/boom" (counted (lambda (request)
                                        (declare (ignore request))
                                        (error 'fk-error))))
          (list :get "/junk" (counted (lambda (request)
                                        (declare (ignore request))
                                        :not-a-response)))
          (list :get "/escape" (counted (lambda (request)
                                          (declare (ignore request))
                                          (throw 'dp-escape :escaped))))
          (list :get "/observe"
                (counted (lambda (request)
                           (push (list (application-in-flight (dp-service-application service))
                                       (funcall (getf request :cancelled?)))
                                 (dp-service-observed service))
                           (list 200 '(:content-type "text/plain") "observed"))))
          (list :get "/cancel"
                (counted (lambda (request)
                           (serapeum:nlet wait ()
                             (unless (funcall (getf request :cancelled?))
                               (sleep 0.005)
                               (wait)))
                           (dp-note! service :request-finished)
                           (list 200 '(:content-type "text/plain") "cancelled")))))))

(defun dp-operation (path factory)
  "The data of one unauthenticated GET operation of the capability held at PATH,
whose handler factory is FACTORY."
  (list :method :get :template path
        :operation-id (format nil "held.op~A" (remove-if-not #'alphanumericp path))
        :kind :non-json :policy :public :contract "dp.contract"
        :request (list :authentication :none
                       :query (and (string= path "/ok") (list "a")))
        :handler-factory factory))

(defun dp-capability (&optional (routes #'dp-routes))
  "The capability :held, mounted at /api/v1/held, with one operation for each of
the routes of ROUTES, a function of the service that answers the old list of
(METHOD PATH HANDLER) with handlers of the request."
  (make-test-capability
   :id :held :default-mount "/api/v1/held"
   :manifest (lambda ()
               (list :operations
                     (mapcar (lambda (path)
                               (dp-operation
                                path
                                (lambda (service context)
                                  (declare (ignore context))
                                  (let ((handler (third (find path (funcall routes service)
                                                              :key #'second :test #'string=))))
                                    (konbini.lib.http:make-operation-stages
                                     :handler (lambda (context request input)
                                                (declare (ignore context input))
                                                (funcall handler request)))))))
                             '("/hold" "/ok" "/boom" "/junk" "/escape" "/observe" "/cancel"))))))

(defun dp-profile (&optional log)
  "A profile of one service, \"held\", with the routes of DP-ROUTES. Its
service writes to LOG, a DP-LOG, when one is given."
  (make-profile
   :id :dp
   :services (list (make-service-spec
                    :id :held :required? t :default-enabled? t
                    :constructor (lambda (&rest arguments &key &allow-other-keys)
                                   (apply #'dp-make-service :log log arguments))
                    :capabilities (list (dp-capability))))))

(defun dp-null-listen-function ()
  "A listen function that binds nothing; its stop function answers true."
  (lambda (handler settings context)
    (declare (ignore handler settings context))
    (constantly t)))

(defun dp-application-with (&key pairs world listen-function log)
  "A fresh application of DP-PROFILE with PAIRS, (KEY . TEXT), set. With a
WORLD, an FK-WORLD, it runs on that world's fake clock and reports its
events there (see FK-RECORDING-ON-EVENT). LISTEN-FUNCTION defaults to one
that binds nothing."
  (let* ((profile (dp-profile log))
         (variables (mapcar (lambda (pair)
                              (cons (konbini.lib.config:environment-name (car pair)) (cdr pair)))
                            (st-allowing-insecure pairs)))
         (configuration (st-assemble-profile-configuration profile
                                                        :reader (lambda () variables)))
         (application (apply #'make-application profile configuration
                             :listen-function (or listen-function (dp-null-listen-function))
                             (and world (list :clock (fk-clock world)
                                              :on-event (st-without-insecure-warning
                                                         pairs (fk-recording-on-event world)))))))
    (when world
      (setf (fk-world-application world) application))
    application))

(defun dp-application (&rest pairs)
  "A fresh application of DP-PROFILE over the null listen function, with
PAIRS, (KEY . TEXT), set."
  (dp-application-with :pairs pairs))

(defun dp-service-of (application)
  "The service value of the \"held\" service of APPLICATION, once started."
  (service-runtime-service (first (application-services application))))

(defun dp-start! (application)
  "Start APPLICATION, tell its service of it and return the service."
  (is eq :running (start-application! application))
  (let ((service (dp-service-of application)))
    (setf (slot-value service 'application) application)
    service))

(defun dp-wait-until (predicate &optional (seconds 5))
  "Call PREDICATE every 5 ms until it is true or SECONDS have passed; return
its last answer."
  (let ((deadline (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (do ((answer (funcall predicate) (funcall predicate)))
        ((or answer (>= (get-internal-real-time) deadline)) answer)
      (sleep 0.005))))

(defun dp-safe-thread (thunk name)
  "A thread that calls THUNK and returns its value; an ERROR it signals
becomes the value (:THREAD-ERROR TEXT), so no test thread ends the process."
  (sb-thread:make-thread (lambda ()
                           (handler-case (funcall thunk)
                             (error (condition)
                               (list :thread-error (princ-to-string condition)))))
                         :name name))

(defun dp-request-thread (application method path)
  "A thread that makes one request; JOIN-THREAD returns the response."
  (dp-safe-thread (lambda () (handle-request! application method path)) "dp request"))

(defun dp-stop-thread (application)
  "A thread that calls STOP-APPLICATION!."
  (dp-safe-thread (lambda () (stop-application! application)) "dp stopper"))

(defun dp-hold-and-wait (application count)
  "Start COUNT held requests on APPLICATION and wait until all are admitted;
return their threads."
  (let ((threads (mapcar (lambda (index)
                           (declare (ignore index))
                           (dp-request-thread application :get "/api/v1/held/hold"))
                         (alexandria:iota count))))
    (true (dp-wait-until (lambda () (= count (application-in-flight application))))
          "the held requests are admitted")
    threads))

(defun dp-rows? (application row)
  "True when ROW was applied to APPLICATION."
  (and (member row (application-rows application) :test #'string=) t))

(defun dp-header (response name)
  "The header NAME of RESPONSE."
  (getf (second response) name))

;;; The first failing contract of work package 10 (Phase 1 plan: "with
;;; application.request.max-in-flight requests held, GET /health is refused").

(defun dp-without-id (response)
  "RESPONSE without its X-Request-ID, which differs from request to request."
  (destructuring-bind (status headers body) response
    (list status (alexandria:remove-from-plist headers :x-request-id) body)))

(defun dp-summary (response)
  "The status of RESPONSE, a Problem's, and the code its body gives."
  (list (first response) (bd-member (third response) "code")))

(define-test health-is-answered-while-every-admitted-request-is-held
  ;; ADR 0007 AC 43 and ADR 0015 AC 10. The deliberate defect this test is
  ;; for: the gate counts /health, so a held /api request takes its place.
  (let* ((application (dp-application '("application.request.max-in-flight" . "2")))
         (service nil)
         (threads '()))
    (unwind-protect
         (progn
           (is eq :running (start-application! application))
           (setf service (service-runtime-service (first (application-services application))))
           (setf threads (list (dp-request-thread application :get "/api/v1/held/hold")
                               (dp-request-thread application :get "/api/v1/held/hold")))
           (true (dp-wait-until (lambda () (= 2 (application-in-flight application))))
                 "two requests are admitted and held")
           ;; A third /api request is refused, with Retry-After
           (let ((refused (handle-request! application :get "/api/v1/held/hold")))
             (is = 503 (first refused))
             (is equal "1" (getf (second refused) :retry-after)))
           ;; The health routes are exempt: answered, and never counted
           (let ((live (handle-request! application :get "/health")))
             (is = 200 (first live))
             (is equal "{\"status\":\"live\"}" (third live)))
           (is = 200 (first (handle-request! application :get "/health/ready")))
           (is = 2 (application-in-flight application)))
      (when service
        (dp-release! service))
      (dolist (thread threads)
        (sb-thread:join-thread thread :default nil :timeout 10))
      (stop-application! application))
    (is = 0 (application-in-flight application))
    (is eq :stopped (application-state application))))


;;; Admission (ADR 0007, AC 43)

(define-test dispatch-a-refused-api-request-never-reaches-the-route-lookup-or-a-handler
  (let* ((application (dp-application '("application.request.max-in-flight" . "1")))
         (service (dp-start! application))
         (threads (dp-hold-and-wait application 1)))
    (unwind-protect
         (let ((calls (dp-service-calls service)))
           ;; Refused, so neither a 404 for the unknown paths nor a handler call
           (dolist (path '("/api/v1/held/ok" "/api/v1/held/nothing" "/api/nowhere" "/api"))
             (let ((response (handle-request! application :get path)))
               (is = 503 (first response) path)
               (is equal "1" (dp-header response :retry-after))
               (is equal "service_unavailable" (bd-member (third response) "code"))))
           (is = calls (dp-service-calls service)))
      (dp-release! service)
      (mapc #'fk-join threads)
      (stop-application! application))))

(define-test dispatch-health-answers-within-100-ms-with-the-gate-full
  (let* ((application (dp-application '("application.request.max-in-flight" . "1")))
         (service (dp-start! application))
         (threads (dp-hold-and-wait application 1)))
    (unwind-protect
         (dolist (path '("/health" "/health/ready"))
           (let* ((begun (get-internal-real-time))
                  (response (handle-request! application :get path))
                  (spent (/ (* 1000 (- (get-internal-real-time) begun))
                            internal-time-units-per-second)))
             (is = 200 (first response) path)
             (true (< spent 100) "answered within 100 ms")))
      (dp-release! service)
      (mapc #'fk-join threads)
      (stop-application! application))))

(define-test dispatch-an-unknown-api-path-is-404-and-releases-its-admission
  (let* ((application (dp-application '("application.request.max-in-flight" . "1")))
         (service (dp-start! application)))
    (declare (ignore service))
    (dotimes (index 3)
      (let ((response (handle-request! application :get "/api/v1/held/nothing")))
        (is = 404 (first response))
        (is equal "not_found" (bd-member (third response) "code"))
        (is = 0 (application-in-flight application))))
    ;; A POST to a known path is 405 with the methods that would be found
    (let ((response (handle-request! application :post "/api/v1/held/ok")))
      (is equal '(405 "method_not_allowed") (dp-summary response))
      (is equal "GET, HEAD" (dp-header response :allow)))
    (is = 0 (application-in-flight application))
    (is = 200 (first (handle-request! application :get "/api/v1/held/ok")))
    (stop-application! application)))

(define-test dispatch-an-admitted-request-is-counted-while-it-is-handled
  (let* ((application (dp-application))
         (service (dp-start! application)))
    (is = 200 (first (handle-request! application :get "/api/v1/held/observe")))
    (is equal '((1 nil)) (dp-service-observed service))
    (is = 0 (application-in-flight application))
    (stop-application! application)))

(define-test dispatch-the-handler-receives-the-request-plist
  (let* ((seen '())
         (profile (make-profile
                   :id :dp-plist
                   :services (list (make-service-spec
                                    :id :held :required? t :default-enabled? t
                                    :constructor #'dp-make-service
                                    :capabilities
                                    (list (dp-capability
                                           (lambda (service)
                                             (declare (ignore service))
                                             (list (list :get "/ok"
                                                         (lambda (request)
                                                           (push (copy-list request) seen)
                                                           (list 200 '() "")))))))))))
         (application (make-application
                       profile (st-assemble-profile-configuration
                                profile
                                :reader (lambda ()
                                          '(("KONBINI_APPLICATION_TRANSPORT_ALLOW_INSECURE"
                                             . "true"))))
                       :listen-function (dp-null-listen-function))))
    (is eq :running (start-application! application))
    (is = 200 (first (handle-request! application :get "/api/v1/held/ok?a=1")))
    (let ((request (first seen)))
      (is equal '(:method :path :path-parameters :query :query-string :headers :request-id
                 :cancelled?)
          (plist-keys request))
      (is equal '() (getf request :path-parameters))
      (is eq :get (getf request :method))
      (is equal "/api/v1/held/ok" (getf request :path))
      (is equal '(("a" . "1")) (getf request :query))
      (is equal "a=1" (getf request :query-string))
      (is eq nil (funcall (getf request :cancelled?))))
    (stop-application! application)))

(defun plist-keys (plist)
  "The names of PLIST, a property list."
  (serapeum:nlet next ((rest plist) (keys '()))
    (if (endp rest) (nreverse keys) (next (cddr rest) (cons (first rest) keys)))))

(define-test dispatch-a-handler-that-signals-is-500-released-and-reported
  (let* ((world (make-fk-world))
         (application (dp-application-with :world world
                                           :pairs '(("application.request.max-in-flight" . "1"))))
         (service (dp-start! application)))
    (let ((response (handle-request! application :get "/api/v1/held/boom")))
      (is = 500 (first response))
      (is equal "internal_error" (bd-member (third response) "code"))
      (false (search "fk" (princ-to-string response))))
    (is = 0 (application-in-flight application))
    (is = 1 (dp-service-calls service))
    (is equal '(("service" "held" "condition" "FK-ERROR"))
        (mapcar (lambda (fields) (bd-without fields "request_id"))
                (bd-events world "request_failed")))
    ;; the single slot is free again
    (is = 200 (first (handle-request! application :get "/api/v1/held/ok")))
    (stop-application! application)))

(define-test dispatch-a-handler-that-returns-a-non-response-is-500-and-reported
  (let* ((world (make-fk-world))
         (application (dp-application-with :world world))
         (service (dp-start! application)))
    (declare (ignore service))
    (is = 500 (first (handle-request! application :get "/api/v1/held/junk")))
    (is = 0 (application-in-flight application))
    (is equal '(("service" "held"))
        (mapcar (lambda (fields) (bd-without fields "request_id"))
                (bd-events world "request_failed")))
    (stop-application! application)))

(define-test dispatch-a-handler-left-by-a-throw-is-released
  (let* ((application (dp-application '("application.request.max-in-flight" . "1")))
         (service (dp-start! application)))
    (declare (ignore service))
    (is eq :escaped (catch 'dp-escape (handle-request! application :get "/api/v1/held/escape")))
    (is = 0 (application-in-flight application))
    (is = 200 (first (handle-request! application :get "/api/v1/held/ok")))
    (stop-application! application)))

(define-test dispatch-before-running-every-api-request-is-503
  (let ((application (dp-application)))
    (is eq :new (application-state application))
    (dolist (path '("/api/v1/held/ok" "/api/v1/held/nothing" "/api"))
      (let ((response (handle-request! application :get path)))
        (is = 503 (first response))
        (is equal "1" (dp-header response :retry-after))))
    (is = 0 (application-in-flight application))
    (is = 200 (first (handle-request! application :get "/health")))
    (is = 503 (first (handle-request! application :get "/health/ready")))))

(define-test dispatch-the-other-kinds-of-request-are-answered-without-the-gate
  (let ((application (dp-application)))
    (is = 404 (first (handle-request! application :get "/")))
    (is = 404 (first (handle-request! application :get "/health/")))
    (is = 405 (first (handle-request! application :post "/health")))
    (is = 405 (first (handle-request! application :delete "/health/ready")))
    (fail (handle-request! application "GET" "/health") type-error)
    (fail (handle-request! application :get 'health) type-error)
    (fail (handle-request! application :get "/health" :headers 3) type-error)
    (fail (handle-request! :application :get "/health") type-error)
    (is = 0 (application-in-flight application))))

(define-test dispatch-application-in-flight-is-zero-before-a-gate-exists
  (is = 0 (application-in-flight (dp-application)))
  (fail (application-in-flight :application) type-error))

;;; /health in every state

(defun dp-health-ok? (application)
  "True when GET /health answers 200 with the exact body."
  (let ((response (handle-request! application :get "/health")))
    (and (= 200 (first response))
         (string= "{\"status\":\"live\"}" (third response)))))

(defun dp-state-while-blocked (script stage)
  "Block the fake service \"beta\" at SCRIPT, a key such as :START, during
STAGE, :START or :STOP, and return the state in which /health was answered."
  (let ((gate (sb-thread:make-semaphore)))
    (multiple-value-bind (world profile application)
        (fk-setup :scripts (fk-one-service-scripts "beta" script (list :block gate)))
      (declare (ignore profile))
      (when (eq stage :stop)
        (start-application! application))
      (let* ((worker (dp-safe-thread (lambda ()
                                       (if (eq stage :start)
                                           (start-application! application)
                                           (stop-application! application)))
                                     "dp blocked"))
             (blocked? (sb-thread:wait-on-semaphore (fk-world-entered world) :timeout 10))
             (state (application-state application))
             (health? (dp-health-ok? application)))
        (sb-thread:signal-semaphore gate)
        (fk-join worker)
        (unless (eq :stopped (application-state application))
          (stop-application! application))
        (true blocked?)
        (true health? (format nil "/health in ~A" state))
        state))))

(define-test dispatch-health-is-200-in-every-state-of-the-application
  (let ((seen '()))
    ;; :NEW
    (let ((application (dp-application)))
      (is eq :new (application-state application))
      (true (dp-health-ok? application))
      (push :new seen))
    (push (dp-state-while-blocked :construct :start) seen)
    (push (dp-state-while-blocked :preflight :start) seen)
    (push (dp-state-while-blocked :start :start) seen)
    (push (dp-state-while-blocked :drain :stop) seen)
    ;; :RUNNING, :DRAINING (after APP-10), :STOPPED
    (multiple-value-bind (world profile application) (fk-setup)
      (declare (ignore profile))
      (start-application! application)
      (true (dp-health-ok? application))
      (push (application-state application) seen)
      (fk-report! world "beta" :worker-terminal "w" t)
      (true (dp-health-ok? application))
      (push (application-state application) seen)
      (stop-application! application)
      (true (dp-health-ok? application))
      (push (application-state application) seen))
    ;; :FAILED lasts one step of the coordinator and cannot be held from
    ;; outside: put it there by hand. /health reads nothing, which is the point.
    (let ((application (dp-application)))
      (setf (konbini.app::application-runtime-state application) :failed)
      (true (dp-health-ok? application))
      (push :failed seen))
    (is equal '(:constructed :draining :failed :new :preflighting :running :starting
                :stopped :stopping)
        (sort (remove-duplicates seen) #'string<))))

;;; Readiness (ADR 0007, AC 48 to 50)

(defparameter +readiness-bodies+
  '("{\"status\":\"ready\"}" "{\"status\":\"ready\",\"degraded\":true}"
    "{\"status\":\"not_ready\"}"))

(defun readiness-body-clean? (response)
  "True when the body of RESPONSE is one of the three fixed bodies."
  (and (member (third response) +readiness-bodies+ :test #'string=) t))

(define-test readiness-is-not-ready-before-running-and-ready-while-running
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore world profile))
    (is eq :not-ready (application-readiness application))
    (let ((response (handle-request! application :get "/health/ready")))
      (is = 503 (first response))
      (is equal "{\"status\":\"not_ready\"}" (third response)))
    (start-application! application)
    (is eq :ready (application-readiness application))
    (let ((response (handle-request! application :get "/health/ready")))
      (is = 200 (first response))
      (is equal "{\"status\":\"ready\"}" (third response))
      (is equal "application/json" (dp-header response :content-type)))
    (stop-application! application)
    (is eq :not-ready (application-readiness application))
    (fail (application-readiness :application) type-error)))

(define-test readiness-is-not-ready-after-app-10
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (is eq :ready (application-readiness application))
    (fk-report! world "beta" :worker-terminal "w" t)
    (is eq :draining (application-state application))
    (is eq :not-ready (application-readiness application))
    (is = 503 (first (handle-request! application :get "/health/ready")))
    (stop-application! application)))

(define-test readiness-an-answer-begun-before-the-shutdown-is-not-ready-after-it
  ;; The last service asked is still answering "ready" when APP-10 is applied:
  ;; the answer must not say ready for a draining application (ADR 0007 AC 51).
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (setf (fk-world-health-override world)
          (list (cons "gamma" '(:report "beta" :worker-terminal t))))
    (is eq :not-ready (application-readiness application))
    (is eq :draining (application-state application))
    (stop-application! application)))

(define-test readiness-a-service-that-is-not-ready-gives-the-fixed-body-and-nothing-else
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (setf (fk-world-health-override world) (list (cons "beta" :not-ready)))
    (is eq :not-ready (application-readiness application))
    (let ((response (handle-request! application :get "/health/ready")))
      (is = 503 (first response))
      (is equal "{\"status\":\"not_ready\"}" (third response))
      (is equal '(:content-type "application/json" :cache-control "no-store")
          (second (dp-without-id response)))
      (dolist (word '("alpha" "beta" "gamma" "fake" "running" "reason"))
        (false (search word (third response)))))
    ;; gamma, after the service that is not ready, was not asked
    (is = 1 (count '("gamma" :health) (fk-events world) :test #'equal))
    (stop-application! application)))

(define-test readiness-a-degraded-service-gives-200-with-the-degraded-body
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (setf (fk-world-health-override world) (list (cons "gamma" :degraded)))
    (is eq :degraded (application-readiness application))
    (let ((response (handle-request! application :get "/health/ready")))
      (is = 200 (first response))
      (is equal "{\"status\":\"ready\",\"degraded\":true}" (third response))
      (dolist (word '("alpha" "beta" "gamma" "fake"))
        (false (search word (third response)))))
    ;; a degraded service does not stop the later ones from being asked, and a
    ;; later one that is not ready still decides
    (setf (fk-world-health-override world) (list (cons "alpha" :degraded) (cons "gamma" :not-ready)))
    (is eq :not-ready (application-readiness application))
    (stop-application! application)))

(define-test readiness-a-health-that-signals-is-not-ready
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (setf (fk-world-health-override world) (list (cons "alpha" :error)))
    (is eq :not-ready (application-readiness application))
    (is = 503 (first (handle-request! application :get "/health/ready")))
    (stop-application! application)))

(define-test readiness-every-service-gets-the-same-absolute-deadline
  (multiple-value-bind (world profile application)
      (fk-setup :pairs '(("application.health.readiness-budget-ms" . "500")))
    (declare (ignore profile))
    (start-application! application)
    (fk-tick! world 70)
    (is eq :ready (application-readiness application))
    (let ((contexts (last (fk-contexts world :health) 3)))
      (is = 3 (length contexts))
      (dolist (context contexts)
        (is = 570 (operation-context-deadline-ms context))
        (is eq nil (funcall (operation-context-stop-requested? context)))
        (is = 70 (funcall (konbini.lib.lifecycle:operation-context-clock context)))))
    ;; the default is 2000
    (multiple-value-bind (world profile application) (fk-setup)
      (declare (ignore profile))
      (start-application! application)
      (application-readiness application)
      (is = 2000 (operation-context-deadline-ms (first (last (fk-contexts world :health))))))
    (stop-application! application)))

(define-test readiness-the-startup-report-gives-each-service-the-startup-context
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (let ((contexts (fk-contexts world :health)))
      (is = 3 (length contexts))
      (dolist (context contexts)
        (is = 60000 (operation-context-deadline-ms context))))
    (stop-application! application)))

(define-test readiness-a-service-that-spends-the-budget-ends-the-question
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (setf (fk-world-health-override world) (list (cons "alpha" :overrun)))
    (is eq :not-ready (application-readiness application))
    ;; three at the start, one now: beta and gamma were not asked
    (is = 4 (count :health (fk-events world) :key #'second))
    (stop-application! application)))

(define-test readiness-a-last-service-that-spends-the-budget-makes-it-not-ready
  ;; The deadline is looked at after an answer too: gamma answers ready, but
  ;; the budget is gone by then.
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (setf (fk-world-health-override world) (list (cons "gamma" :overrun)))
    (is eq :not-ready (application-readiness application))
    ;; all three were asked: three at the start, three now
    (is = 6 (count :health (fk-events world) :key #'second))
    (stop-application! application)))

(define-test readiness-the-budget-is-one-for-the-whole-answer
  ;; Budget 100 ms; alpha and beta spend 60 ms each. One deadline: after
  ;; beta's answer the clock is 120 and gamma is never asked. A budget that
  ;; started again for each service would have asked all three.
  (multiple-value-bind (world profile application)
      (fk-setup :pairs '(("application.health.readiness-budget-ms" . "100")))
    (declare (ignore profile))
    (start-application! application)
    (setf (fk-world-health-override world)
          (list (cons "alpha" '(:advance 60)) (cons "beta" '(:advance 60))
                (cons "gamma" '(:advance 60))))
    (is eq :not-ready (application-readiness application))
    (is = 5 (count :health (fk-events world) :key #'second))
    (stop-application! application)))

(define-test readiness-a-disabled-service-is-never-asked
  (multiple-value-bind (world profile application)
      (fk-setup :pairs '(("application.service.gamma.enabled" . "false")))
    (declare (ignore profile))
    (start-application! application)
    (is eq :ready (application-readiness application))
    (is = 0 (count "gamma" (fk-events world) :key #'first :test #'string=))
    (is equal '("alpha" "beta") (mapcar (lambda (plist) (getf plist :name))
                                        (application-health-report application)))
    (stop-application! application)))

(define-test readiness-an-application-without-a-service-is-ready-when-running
  (multiple-value-bind (world profile application) (fk-setup :names '())
    (declare (ignore world profile))
    (start-application! application)
    (is eq :ready (application-readiness application))
    (is equal '() (application-health-report application))
    (stop-application! application)))

(define-test readiness-a-service-that-is-not-running-makes-the-application-not-ready
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (is eq :ready (application-readiness application))
    ;; SVC-09 by hand: the service is :DRAINING
    (konbini.app::%apply-service! (fk-entry application "beta") :drain-service)
    (is eq :draining (service-runtime-state (fk-entry application "beta")))
    (is eq :not-ready (application-readiness application))
    ;; and gamma, after it, was not asked again: once at the start, once above
    (is = 2 (count '("gamma" :health) (fk-events world) :test #'equal))))

(define-test readiness-the-bodies-hold-no-service-name
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (dolist (override (list '() (list (cons "beta" :degraded)) (list (cons "beta" :not-ready))
                            (list (cons "beta" :error))))
      (setf (fk-world-health-override world) override)
      (let ((response (handle-request! application :get "/health/ready")))
        (true (readiness-body-clean? response))
        (true (member (first response) '(200 503)))))
    (stop-application! application)))

;;; The internal report

(defun readiness-report (application name)
  "The plist of the service NAME in the report of APPLICATION."
  (find name (application-health-report application)
        :key (lambda (plist) (getf plist :name)) :test #'string=))

(define-test readiness-the-report-lists-every-service-in-order-with-its-answer
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (is equal '() (application-health-report application))
    (start-application! application)
    (setf (fk-world-health-override world)
          (list (cons "beta" :degraded) (cons "gamma" :not-ready)))
    (let ((report (application-health-report application)))
      (is equal '(:kind :service :name "alpha" :state :running :impact :required
                  :ready? t :degraded? nil :reasons () :checked-at-ms 0)
          (first report))
      (is equal '(:kind :service :name "beta" :state :running :impact :required
                  :ready? t :degraded? t :reasons (:fake-degraded) :checked-at-ms 0)
          (second report))
      (is equal '(:kind :service :name "gamma" :state :running :impact :required
                  :ready? nil :degraded? nil :reasons (:fake) :checked-at-ms 0)
          (third report))
      (is = 3 (length report))
      ;; fresh each time, and no shared structure with the next
      (false (eq (first report) (first (application-health-report application))))
      (setf (getf (first report) :reasons) '(:changed))
      (is equal '() (getf (first (application-health-report application)) :reasons)))
    (stop-application! application)))

(define-test readiness-the-report-gives-a-signalling-health-as-a-failed-check
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (setf (fk-world-health-override world) (list (cons "beta" :error)))
    (let ((entry (readiness-report application "beta")))
      (is eq nil (getf entry :ready?))
      (is eq nil (getf entry :degraded?))
      (is equal '(:health-check-failed) (getf entry :reasons))
      (is eq :running (getf entry :state)))
    ;; the next one is still asked
    (is eq t (getf (readiness-report application "gamma") :ready?))
    (stop-application! application)))

(define-test readiness-the-report-does-not-ask-a-service-that-is-not-running
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (stop-application! application)
    (let ((asked (count :health (fk-events world) :key #'second))
          (report (application-health-report application)))
      (is = 3 (length report))
      (dolist (entry report)
        (is eq :stopped (getf entry :state))
        (is eq nil (getf entry :ready?))
        (is eq nil (getf entry :degraded?))
        (is equal '(:not-running) (getf entry :reasons)))
      (is = asked (count :health (fk-events world) :key #'second)))))

(define-test readiness-the-report-gives-a-service-after-the-budget-as-exhausted
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (setf (fk-world-health-override world) (list (cons "alpha" :overrun)))
    (let ((report (application-health-report application)))
      (is eq t (getf (first report) :ready?))
      (is = 0 (getf (first report) :checked-at-ms))
      (dolist (entry (rest report))
        (is eq nil (getf entry :ready?))
        (is eq :running (getf entry :state))
        (is equal '(:budget-exhausted) (getf entry :reasons))
        (is = 10000000 (getf entry :checked-at-ms))))
    (is = 4 (count :health (fk-events world) :key #'second))
    (stop-application! application)))

;;; Request drain and shutdown (ADR 0007, AC 51 to 53)

(define-test drain-a-request-in-flight-finishes-during-the-drain
  (let* ((world (make-fk-world))
         (log (make-dp-log))
         (listener (make-fk-listener))
         (application (dp-application-with :world world :log log
                                           :listen-function (fk-listen-function listener)))
         (service (dp-start! application))
         (holders (dp-hold-and-wait application 1))
         (stopper nil))
    (unwind-protect
         (progn
           (setf stopper (dp-stop-thread application))
           (true (dp-wait-until (lambda () (dp-rows? application "APP-09"))))
           ;; still draining: the request is held, nothing was torn down
           (is eq :draining (application-state application))
           (is eq :not-ready (application-readiness application))
           (is = 503 (first (handle-request! application :get "/health/ready")))
           (let ((refused (handle-request! application :get "/api/v1/held/ok")))
             (is = 503 (first refused))
             (is equal "1" (dp-header refused :retry-after)))
           (is = 200 (first (handle-request! application :get "/health")))
           (is = 1 (application-in-flight application))
           (sleep 0.1)
           (false (dp-rows? application "APP-11"))
           (is = 0 (fk-listener-stops listener))
           (is equal '() (dp-log-events log))
           ;; the request finishes
           (dp-release! service)
           (is equal 200 (first (fk-join (first holders))))
           (is eq :stopped (fk-join stopper))
           (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-09" "APP-11" "APP-14")
               (application-rows application))
           (is = 0 (application-exit-status application))
           (true (final-report-complete? (application-final-report application)))
           (is equal '() (final-report-unreleased (application-final-report application)))
           (is equal '(:request-finished :drain :stop) (dp-log-events log))
           (is = 1 (fk-listener-stops listener)))
      (dp-release! service)
      (when stopper (fk-join stopper)))))

(define-test drain-the-wait-ends-at-the-request-drain-budget
  ;; The budget is 20000 ms of the fake clock, the grace 30000. The request
  ;; heeds the cancellation flag, which is set only after APP-11.
  (let* ((world (make-fk-world))
         (log (make-dp-log))
         (listener (make-fk-listener))
         (application (dp-application-with :world world :log log
                                           :listen-function (fk-listen-function listener)))
         (service (dp-start! application))
         (holder (dp-request-thread application :get "/api/v1/held/cancel"))
         (stopper nil))
    (declare (ignorable service))
    (unwind-protect
         (progn
           (true (dp-wait-until (lambda () (= 1 (application-in-flight application)))))
           (setf stopper (dp-stop-thread application))
           (true (dp-wait-until (lambda () (dp-rows? application "APP-09"))))
           (fk-tick! world 19999)
           (sleep 0.1)
           (false (dp-rows? application "APP-11"))
           (false (konbini.app::application-runtime-requests-cancelled? application))
           (is = 0 (fk-listener-stops listener))
           (true (sb-thread:thread-alive-p holder))
           (fk-tick! world 1)
           (true (dp-wait-until (lambda () (dp-rows? application "APP-11")))
                 "APP-11 once the drain budget is spent")
           (is eq :stopped (fk-join stopper))
           (is equal 200 (first (fk-join holder)))
           (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-09" "APP-11" "APP-14")
               (application-rows application))
           (true (konbini.app::application-runtime-requests-cancelled? application))
           (is = 1 (fk-listener-stops listener))
           (is = 0 (application-exit-status application))
           (true (final-report-complete? (application-final-report application)))
           (is equal '(:request-finished :drain :stop) (dp-log-events log)))
      ;; whatever happened, let a stop that still waits reach its deadline
      (fk-tick! world 1000000)
      (when stopper (fk-join stopper)))))

(define-test drain-a-budget-of-zero-goes-straight-to-app-11
  (let* ((world (make-fk-world))
         (listener (make-fk-listener))
         (application (dp-application-with
                      :world world :listen-function (fk-listen-function listener)
                      :pairs '(("application.shutdown.request-drain-ms" . "0"))))
         (service (dp-start! application))
         (holder (dp-request-thread application :get "/api/v1/held/cancel"))
         (stopper nil))
    (declare (ignorable service))
    (unwind-protect
         (progn
           (true (dp-wait-until (lambda () (= 1 (application-in-flight application)))))
           (setf stopper (dp-stop-thread application))
           (is eq :stopped (fk-join stopper))
           (is equal 200 (first (fk-join holder)))
           (is = 0 (application-exit-status application))
           (is = 1 (fk-listener-stops listener)))
      (fk-tick! world 1000000)
      (when stopper (fk-join stopper)))))

(define-test drain-a-request-that-never-finishes-ends-at-the-shutdown-deadline-with-app-15
  (let* ((world (make-fk-world))
         (log (make-dp-log))
         (listener (make-fk-listener))
         (application (dp-application-with :world world :log log
                                           :listen-function (fk-listen-function listener)))
         (service (dp-start! application))
         (holders (dp-hold-and-wait application 1))
         (stopper (dp-stop-thread application)))
    (unwind-protect
         (progn
           (true (dp-wait-until (lambda () (dp-rows? application "APP-09"))))
           (fk-tick! world 20000)
           (true (dp-wait-until (lambda () (dp-rows? application "APP-11"))))
           (true (dp-wait-until (lambda () (= 1 (fk-listener-stops listener)))))
           (sleep 0.1)
           (is eq :stopping (application-state application))
           (is equal '() (dp-log-events log))
           (fk-tick! world 10000)
           (is eq :stopped (fk-join stopper))
           (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-09" "APP-11" "APP-15")
               (application-rows application))
           (is = 1 (application-exit-status application))
           (let ((report (application-final-report application)))
             (false (final-report-complete? report))
             (is equal '("application" :requests) (first (final-report-unreleased report)))
             (true (member '("application" . "shutdown_deadline_exceeded")
                           (final-report-failures report) :test #'equal)))
           ;; drained, not stopped
           (is equal '(:drain) (dp-log-events log))
           ;; nothing was forced: the request's thread lives and can finish
           (true (sb-thread:thread-alive-p (first holders)))
           (is = 1 (application-in-flight application))
           (dp-release! service)
           (is equal 200 (first (fk-join (first holders))))
           (is = 0 (application-in-flight application)))
      (dp-release! service)
      (fk-join stopper))))

(define-test drain-an-application-is-never-complete-while-a-request-is-in-flight
  ;; A clock that says "the deadline" once, to the wait, and then a moment
  ;; before it: the teardown then has its turn, and only the count of
  ;; requests keeps the report from being complete.
  (let* ((world (make-fk-world))
         (log (make-dp-log))
         (application (dp-application-with :world world :log log))
         (service (dp-start! application))
         (holders (dp-hold-and-wait application 1))
         (stopper (dp-stop-thread application)))
    (unwind-protect
         (progn
           (true (dp-wait-until (lambda () (dp-rows? application "APP-09"))))
           (fk-tick! world 20000)
           (true (dp-wait-until (lambda () (dp-rows? application "APP-11"))))
           (setf (fk-world-clock-script world) (list 30000 29999))
           (is eq :stopped (fk-join stopper))
           (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-09" "APP-11" "APP-15")
               (application-rows application))
           (let ((report (application-final-report application)))
             (false (final-report-complete? report))
             (is equal '(("application" :requests)) (final-report-unreleased report))
             (is equal '(("application" . "resources_still_held")) (final-report-failures report)))
           (is equal '(:drain :stop) (dp-log-events log))
           (is = 1 (application-exit-status application)))
      (setf (fk-world-clock-script world) '())
      (dp-release! service)
      (mapc #'fk-join holders)
      (fk-join stopper))))

(define-test drain-the-cancellation-flag-is-read-by-every-request
  (let* ((application (dp-application '("application.shutdown.request-drain-ms" . "0")))
         (service (dp-start! application))
         (holder (dp-request-thread application :get "/api/v1/held/cancel")))
    (declare (ignorable service))
    (true (dp-wait-until (lambda () (= 1 (application-in-flight application)))))
    (is eq nil (konbini.app::application-runtime-requests-cancelled? application))
    (is eq :stopped (stop-application! application))
    (is equal 200 (first (fk-join holder)))
    (true (konbini.app::application-runtime-requests-cancelled? application))))

(define-test drain-after-app-10-the-reporter-closes-the-gate-and-the-stop-waits-for-requests
  (let* ((world (make-fk-world))
         (log (make-dp-log))
         (listener (make-fk-listener))
         (application (dp-application-with :world world :log log
                                           :listen-function (fk-listen-function listener)))
         (service (dp-start! application))
         (holders (dp-hold-and-wait application 1))
         (waiter (dp-safe-thread (lambda () (wait-for-stop-request! application) :woken)
                                 "dp waiter"))
         (stopper nil))
    (unwind-protect
         (progn
           (sleep 0.05)
           (funcall (dp-service-reporter service) :worker-terminal "w" t)
           (is eq :draining (application-state application))
           ;; at once, by the reporting thread: the gate is closed
           (false (admission-gate-open? (konbini.app::application-runtime-gate application)))
           (is = 503 (first (handle-request! application :get "/api/v1/held/ok")))
           (is eq :not-ready (application-readiness application))
           (is eq :woken (fk-join waiter))
           (is = 1 (application-in-flight application))
           (setf stopper (dp-stop-thread application))
           (sleep 0.1)
           (false (dp-rows? application "APP-11"))
           (is equal '() (dp-log-events log))
           (fk-tick! world 20000)
           (true (dp-wait-until (lambda () (dp-rows? application "APP-11"))))
           (dp-release! service)
           (is equal 200 (first (fk-join (first holders))))
           (is eq :stopped (fk-join stopper))
           (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-10" "APP-11" "APP-14")
               (application-rows application))
           (is = 1 (application-exit-status application))
           (is = 1 (fk-listener-stops listener))
           (is equal '(:request-finished :drain :stop) (dp-log-events log))
           (let ((events (remove "request_completed" (fk-reported world)
                                 :key #'second :test #'string=)))
             (is equal '("application_running" "worker_terminal" "shutdown_started")
                 (mapcar #'second events))
             (is equal '(:info "shutdown_started" "cause" "worker_terminal")
                 (third events))))
      (dp-release! service)
      (when stopper (fk-join stopper)))))
