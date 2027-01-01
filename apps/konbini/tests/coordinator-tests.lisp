(in-package #:konbini.app.tests)

;;;; The startup coordinator against fake services (ADR 0007). The fakes are
;;;; driven by scripts and log every call into one shared event log, so a
;;;; test can assert on order. The clock, the lock function and the random
;;;; source are fakes too.

;;; The fakes

(define-condition fk-error (error) ()
  (:report "A fake service failed on purpose."))

(define-condition fk-serious (serious-condition) ()
  (:report "A fake non-error serious condition."))

(defstruct (fk-world (:copier nil))
  "Everything the fakes of one test share."
  (log '())
  (now 0)
  (application nil)
  (handles '())
  (lock-script '())
  (constructions '())
  (generation-counter 0)
  (entered (sb-thread:make-semaphore))
  (context nil)
  (contexts '())
  ;; The report functions the constructors were given, as (NAME . FUNCTION),
  ;; the keyword arguments of every constructor call, the errors that a
  ;; report signalled (pushed atomically: reports come from many threads) and
  ;; how many reports were made.
  (reporters '())
  (constructor-calls '())
  ;; The events the application reported, newest first (pushed atomically).
  (event-list '())
  ;; An alist from a service name to a health action that replaces the
  ;; script's :HEALTH for the next calls; a test sets it after the start.
  (health-override '())
  ;; The (NAME . SERVICE) of every route provider call, newest first.
  (routed '())
  ;; When not empty, the fake clock answers its first element and drops it
  ;; while more remain, then answers the last one for ever. For one reading
  ;; thread only.
  (clock-script '())
  (report-errors '())
  (report-calls 0 :type sb-ext:word))

(defstruct (fk-handle (:copier nil))
  "One recorded handle and how often its release function ran."
  service
  kind
  (releases 0))

(defparameter +fk-names+ '("alpha" "beta" "gamma")
  "The services of the standard chain, in start order.")

(defun fk-log! (world name operation)
  "Append (NAME OPERATION) to the event log of WORLD."
  (push (list name operation) (fk-world-log world)))

(defun fk-events (world)
  "The event log of WORLD, oldest first."
  (reverse (fk-world-log world)))

(defun fk-advance! (world)
  "Advance the fake clock past every deadline."
  (incf (fk-world-now world) 10000000))

(defun fk-clock (world)
  "The fake clock of WORLD."
  (lambda ()
    (let ((script (fk-world-clock-script world)))
      (cond ((null script) (fk-world-now world))
            ((rest script) (pop (fk-world-clock-script world)))
            (t (first script))))))

(defun fk-tick! (world milliseconds)
  "Move the fake clock of WORLD on by MILLISECONDS."
  (incf (fk-world-now world) milliseconds))

(defun fk-path (name)
  "The database path of the service NAME."
  (format nil "/data/~A.db" name))

(defun fk-id (name)
  "The service id of NAME."
  (intern (string-upcase name) :keyword))

(defun fk-report! (world name event worker critical?)
  "Call the report function that the constructor of the service NAME was
given. An ERROR it signals is kept in WORLD and returned; otherwise NIL."
  (sb-ext:atomic-incf (fk-world-report-calls world))
  (let ((function (cdr (assoc name (fk-world-reporters world) :test #'string=))))
    (handler-case (progn (funcall function event worker critical?) nil)
      (error (condition)
        (sb-ext:atomic-push condition (fk-world-report-errors world))
        condition))))

(defun fk-act! (world action context)
  "Perform ACTION, a script entry, for a fake of WORLD. CONTEXT is the
operation context of the call, or NIL."
  (cond ((eq action :ok) nil)
        ((eq action :error) (error 'fk-error))
        ((eq action :serious) (error 'fk-serious))
        ((eq action :request-stop)
         (request-stop! (fk-world-application world))
         (check-operation! context))
        ((eq action :request-stop-silent) (request-stop! (fk-world-application world)))
        ((eq action :request-stop-overrun)
         (request-stop! (fk-world-application world))
         (fk-advance! world))
        ((eq action :deadline)
         (fk-advance! world)
         (check-operation! context))
        ((eq action :overrun) (fk-advance! world))
        ((eq action :check) (check-operation! context))
        ((and (consp action) (eq (first action) :all))
         (dolist (each (rest action))
           (fk-act! world each context)))
        ((and (consp action) (eq (first action) :advance))
         (incf (fk-world-now world) (second action)))
        ((and (consp action) (eq (first action) :signal))
         (sb-thread:signal-semaphore (second action)))
        ((and (consp action) (eq (first action) :report))
         (destructuring-bind (name event critical?) (rest action)
           (fk-report! world name event "worker-1" critical?)))
        ((and (consp action) (eq (first action) :report-in-thread))
         (destructuring-bind (name event critical?) (rest action)
           (let ((thread (sb-thread:make-thread
                          (lambda () (fk-report! world name event "worker-1" critical?))
                          :name "fake reporter")))
             (when (eq :timeout (fk-join thread))
               (error 'fk-error)))))
        ((and (consp action) (eq (first action) :block))
         (setf (fk-world-context world) context)
         (sb-thread:signal-semaphore (fk-world-entered world))
         (sb-thread:wait-on-semaphore (second action) :timeout 10)
         (when context (check-operation! context)))
        (t (error 'type-error :datum action :expected-type 'keyword))))

(defclass fk-service ()
  ((name :initarg :name :reader fk-service-name)
   (report :initarg :report :reader fk-service-report)
   (world :initarg :world :reader fk-service-world)
   (script :initarg :script :reader fk-service-script)))

(defun fk-release-operation (kind)
  "The event log operation of the release of a handle of KIND."
  (ecase kind
    (:pool :release-pool)
    (:worker :release-worker)
    (:client :release-client)))

(defun fk-record-handles! (service ledger)
  "Record on LEDGER one handle of SERVICE for each behavior of its script."
  (let ((world (fk-service-world service))
        (name (fk-service-name service))
        (behaviors (getf (fk-service-script service) :handles '(:ok :ok))))
    (mapc (lambda (kind behavior)
            (let ((handle (make-fk-handle :service name :kind kind)))
              (push handle (fk-world-handles world))
              (record-handle!
               ledger kind
               (lambda ()
                 (incf (fk-handle-releases handle))
                 (fk-log! world name (fk-release-operation kind))
                 (ecase behavior
                   (:ok nil)
                   (:error (error 'fk-error))
                   (:refuse (error 'konbini.lib.lifecycle:handle-still-held))
                   (:advance (fk-advance! world)))))))
          (subseq '(:pool :worker :client) 0 (length behaviors))
          behaviors)))

(defun fk-note-context! (service operation context)
  "Keep the CONTEXT that OPERATION of SERVICE received."
  (push (list (fk-service-name service) operation context)
        (fk-world-contexts (fk-service-world service))))

(defun fk-contexts (world operation)
  "The contexts that OPERATION received in WORLD, oldest first."
  (mapcar #'third (remove operation (reverse (fk-world-contexts world))
                          :key #'second :test-not #'eq)))

(defun fk-step (service operation context)
  "Log OPERATION of SERVICE and perform its scripted action."
  (fk-log! (fk-service-world service) (fk-service-name service) operation)
  (fk-note-context! service operation context)
  (fk-act! (fk-service-world service) (getf (fk-service-script service) operation :ok) context))

(defmethod preflight-service! ((service fk-service) context)
  (fk-step service :preflight context)
  (values))

(defmethod start-service! ((service fk-service) context ledger)
  (fk-log! (fk-service-world service) (fk-service-name service) :start)
  (fk-note-context! service :start context)
  (fk-record-handles! service ledger)
  (fk-act! (fk-service-world service) (getf (fk-service-script service) :start :ok) context)
  (values))

(defmethod service-health ((service fk-service) &optional context)
  (fk-log! (fk-service-world service) (fk-service-name service) :health)
  (fk-note-context! service :health context)
  (let* ((world (fk-service-world service))
         (override (assoc (fk-service-name service) (fk-world-health-override world)
                          :test #'string=))
         (action (if override
                     (cdr override)
                     (getf (fk-service-script service) :health :ok))))
    (case (if (functionp action) :given action)
      ;; a test's own health: a function that answers the HEALTH
      (:given (funcall action))
      (:not-ready (make-health :ready? nil :reasons '(:fake)))
      (:degraded (make-health :ready? t :degraded? t :reasons '(:fake-degraded)))
      (t (fk-act! world action nil)
         (make-health :ready? t)))))

(defmethod drain-service! ((service fk-service))
  (fk-step service :drain nil)
  (values))

(defmethod stop-service! ((service fk-service) context)
  (fk-step service :stop context)
  (values))

(defun fk-manifest (name factory)
  "The manifest data of the fake NAME: one operation, GET /x, unauthenticated,
whose handler factory is FACTORY."
  (list :operations
        (list (list :method :get :template "/x" :operation-id (format nil "~A.x" name)
                    :kind :non-json :policy :public :contract "fake.x"
                    :request '(:authentication :none)
                    :handler-factory factory))))

(defun fk-capability (name factory &optional manifest)
  "The capability of the fake NAME: id NAME, default mount /api/v1/NAME, and a
manifest of the one operation GET /x made by FACTORY, or MANIFEST, a function
of no argument, when it is given."
  (make-test-capability :id (fk-id name)
                        :default-mount (format nil "/api/v1/~A" name)
                        :manifest (or manifest (lambda () (fk-manifest name factory)))))

(defun fk-capabilities-of (name providers manifests)
  "The list of the capability of the fake NAME, when PROVIDERS or MANIFESTS, alists
from a name, have an entry for it; else the empty list."
  (let ((factory (cdr (assoc name providers :test #'string=)))
        (manifest (cdr (assoc name manifests :test #'string=))))
    (and (or factory manifest)
         (list (fk-capability name factory manifest)))))

(defun fk-spec (world name &key depends scripts (default-enabled? t) required? capabilities
                             (reconciliation '()))
  "A service spec for the fake NAME. SCRIPTS is an alist from name to script. With
RECONCILIATION, a reconciliation port, it is a required service."
  (let ((script (cdr (assoc name scripts :test #'string=))))
    (make-service-spec
     :id (fk-id name) :database? t :required? (or required? (and reconciliation t))
     :reconciliation reconciliation :migration-registry (and reconciliation (constantly nil))
     :capabilities capabilities
     :default-enabled? default-enabled?
     :depends-on (mapcar #'fk-id depends)
     :constructor (lambda (&rest arguments &key name configuration process-generation
                                             report-worker-event &allow-other-keys)
                    (fk-log! world name :construct)
                    (push arguments (fk-world-constructor-calls world))
                    (push (list name configuration process-generation)
                          (fk-world-constructions world))
                    (push (cons name report-worker-event) (fk-world-reporters world))
                    (fk-act! world (getf script :construct :ok) nil)
                    (make-instance 'fk-service :name name :world world :script script
                                               :report report-worker-event)))))

(defun fk-chain-profile (world scripts &key (names +fk-names+) required-names providers
                                         manifests)
  "A profile of the fakes NAMES, each depending on the one before. PROVIDERS
is an alist from a name to a handler factory; MANIFESTS an alist from a name to
a manifest function that replaces the one of the fake."
  (make-profile :id :fake
                :services (mapcar (lambda (name before)
                                    (fk-spec world name :depends (and before (list before))
                                                        :scripts scripts
                                                        :required? (member name required-names
                                                                           :test #'string=)
                                                        :capabilities
                                                        (fk-capabilities-of
                                                         name providers manifests)))
                                  names (cons nil names))))

(defun fk-arrival (target)
  "A GET of TARGET as the listener hands it over."
  (list :method :get :target target :headers '() :peer-address ""))

(defun fk-database-pairs (profile)
  "The environment pairs that give every database service of PROFILE a path."
  (mapcar (lambda (spec)
            (cons (format nil "KONBINI_~A_DATABASE_PATH"
                          (substitute #\_ #\- (string-upcase (service-spec-name spec))))
                  (fk-path (service-spec-name spec))))
          (remove-if-not #'service-spec-database? (profile-services profile))))

(defun fk-lock-function (world)
  "The lock function of WORLD: it logs the path and acts as the lock script says."
  (lambda (path)
    (fk-log! world path :lock)
    (let ((action (or (cdr (assoc path (fk-world-lock-script world) :test #'string=)) :ok)))
      (if (eq action :held)
          (error 'database-lock-held :path path)
          (fk-act! world action nil)))
    (list :lock path)))

(defun fk-random (world)
  "A random source of WORLD: every call returns octets of a new value."
  (lambda (count)
    (make-array count :element-type '(unsigned-byte 8)
                      :initial-element (incf (fk-world-generation-counter world)))))

(defstruct (fk-listener (:copier nil))
  "A fake listener: what the application passed to the listen function, how
often the stop function was called and what it was given. ON-BIND, when set,
is called with the listener inside the listen function, before it returns.
BIND-RESULT is :STOP (a stop function), :NIL or :JUNK; STOP-ANSWER is :TRUE,
:NIL or :ERROR."
  (handler nil)
  (settings nil)
  (context nil)
  (binds 0 :type sb-ext:word)
  (stops 0 :type sb-ext:word)
  (stop-contexts '())
  (on-bind nil)
  (bind-result :stop)
  (stop-answer :true)
  ;; Set by FK-LISTENED-SETUP. ON-STOP, when set, is called with the world
  ;; inside the stop function and its answer is kept, newest first.
  (world nil)
  (on-stop nil)
  (stop-observations '()))

(defun fk-listen-function (listener)
  "The listen function of the fake LISTENER."
  (lambda (handler settings context)
    (setf (fk-listener-handler listener) handler
          (fk-listener-settings listener) settings
          (fk-listener-context listener) context)
    (sb-ext:atomic-incf (fk-listener-binds listener))
    (when (fk-listener-on-bind listener)
      (funcall (fk-listener-on-bind listener) listener))
    (ecase (fk-listener-bind-result listener)
      (:nil nil)
      (:junk 42)
      (:stop (lambda (stop-context)
               (sb-ext:atomic-incf (fk-listener-stops listener))
               (sb-ext:atomic-push stop-context (fk-listener-stop-contexts listener))
               (when (fk-listener-on-stop listener)
                 (sb-ext:atomic-push (funcall (fk-listener-on-stop listener)
                                              (fk-listener-world listener))
                                     (fk-listener-stop-observations listener)))
               (ecase (fk-listener-stop-answer listener)
                 (:true t)
                 (:nil nil)
                 (:error (error 'fk-error))))))))

(defun fk-recording-on-event (world)
  "An event function that keeps every event of WORLD, newest first, in its
EVENT-LIST. It first calls APPLICATION-ROWS, APPLICATION-SERVICES and
APPLICATION-IN-FLIGHT, which take the application's record mutex: called
while the calling thread holds that mutex they signal an ERROR, which the
application does not handle, so a call under the mutex fails the test."
  (lambda (level code &rest fields)
    (let ((application (fk-world-application world)))
      (application-rows application)
      (application-services application)
      (application-in-flight application))
    (sb-ext:atomic-push (list* level code fields) (fk-world-event-list world))
    (values)))

(defun fk-reported (world)
  "The events of WORLD, oldest first, each (LEVEL CODE . FIELDS)."
  (reverse (fk-world-event-list world)))

(defun fk-reported-codes (world)
  "The codes of the events of WORLD, oldest first."
  (mapcar #'second (fk-reported world)))

(defun fk-null-listen-function ()
  "A listen function that binds nothing; its stop function answers true."
  (lambda (handler settings context)
    (declare (ignore handler settings context))
    (constantly t)))

(defun fk-application (world profile &optional pairs clock jitter listen-function on-event)
  "A new application of PROFILE over the fakes of WORLD; PAIRS are further
environment pairs, CLOCK and JITTER replace the fake clock and the default
jitter, LISTEN-FUNCTION the listen function, which otherwise binds nothing,
and ON-EVENT the event function."
  (let* ((configuration (st-assemble-profile-configuration
                         profile
                         :reader (lambda ()
                                   (append (fk-database-pairs profile)
                                           (mapcar (lambda (pair)
                                                     ;; a configuration key, with dots, or a variable
                                                     (if (find #\. (car pair))
                                                         (cons (konbini.lib.config:environment-name
                                                                (car pair))
                                                               (cdr pair))
                                                         pair))
                                                   (st-allowing-insecure pairs))))))
         (application (make-application profile configuration
                                        :clock (or clock (fk-clock world))
                                        :jitter jitter
                                        :random-octets (fk-random world)
                                        :lock-function (fk-lock-function world)
                                        :listen-function (or listen-function
                                                             (fk-null-listen-function))
                                        :on-event (st-without-insecure-warning pairs on-event))))
    (setf (fk-world-application world) application)
    application))

(defun fk-setup (&key scripts lock-script pairs (names +fk-names+) required-names clock jitter
                   listen-function on-event providers manifests)
  "A world, the chain profile and an application over them, as three values."
  (let* ((world (make-fk-world :lock-script lock-script))
         (profile (fk-chain-profile world scripts :names names :required-names required-names
                                                  :providers (if (functionp providers)
                                                                 (funcall providers world)
                                                                 providers)
                                                  :manifests manifests)))
    (values world profile (fk-application world profile pairs clock jitter
                                          listen-function on-event))))

(defun fk-entry (application name)
  "The registry entry of NAME in APPLICATION."
  (find name (application-services application) :key #'service-runtime-name :test #'string=))

(defun fk-rows-by-name (application)
  "The registry of APPLICATION as an alist from name to rows."
  (mapcar (lambda (entry) (cons (service-runtime-name entry) (service-runtime-rows entry)))
          (application-services application)))

(defun fk-handles-released-once? (world)
  "True when every recorded handle of WORLD was released exactly once."
  (every (lambda (handle) (= 1 (fk-handle-releases handle))) (fk-world-handles world)))

(defun fk-position (events event)
  "The index of EVENT in EVENTS, or NIL."
  (position event events :test #'equal))

(defparameter +fk-clean-rows+ '("SVC-01" "SVC-02" "SVC-03" "SVC-04" "SVC-05")
  "The rows of a service that started.")

(defparameter +fk-stop-rows+ '("SVC-09" "SVC-11" "SVC-15")
  "The rows of a running service that was stopped in time.")

(defun fk-one-service-scripts (name &rest script)
  "SCRIPTS that give the service NAME the SCRIPT."
  (list (cons name script)))

;;; make-application

(define-test coordinator-make-application-has-no-side-effect
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (is eq :new (application-state application))
    (is equal '() (fk-world-log world))
    (is equal '() (application-rows application))
    (is eq nil (application-process-generation application))
    (is eq nil (application-plan application))
    (is equal '() (application-services application))
    (is = 0 (fk-world-generation-counter world))
    (true (application-runtime? application))))

(define-test coordinator-make-application-checks-its-types
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore application))
    (let ((configuration (st-assemble-profile-configuration
                          profile :reader (lambda () (fk-database-pairs profile)))))
      (fail (make-application "profile" configuration) type-error)
      (fail (make-application profile "configuration") type-error)
      (fail (make-application profile configuration :clock 3) type-error)
      (fail (make-application profile configuration :random-octets "x") type-error)
      (fail (make-application profile configuration :lock-function 'identity) type-error)
      (fail (make-application profile configuration :jitter 'identity) type-error)
      (fail (make-application profile configuration :jitter 0) type-error)
      (true (application-runtime?
             (make-application profile configuration :clock (fk-clock world)))))))

;;; The clean path

(defun fk-clean-startup-events (names)
  "The event log of a clean startup of the chain NAMES."
  (append (mapcar (lambda (name) (list (fk-path name) :lock)) names)
          (mapcar (lambda (name) (list name :construct)) names)
          (mapcar (lambda (name) (list name :preflight)) names)
          (mapcar (lambda (name) (list name :start)) names)
          (mapcar (lambda (name) (list name :health)) names)))

(define-test coordinator-clean-path-starts-in-order-and-stops-in-reverse
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (is eq :running (start-application! application))
    (is eq :running (application-state application))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04") (application-rows application))
    (is equal (mapcar (lambda (name) (cons name +fk-clean-rows+)) +fk-names+)
        (fk-rows-by-name application))
    (is equal (fk-clean-startup-events +fk-names+) (fk-events world))
    (is equal +fk-names+ (mapcar #'service-runtime-name (application-services application)))
    (true (every (lambda (entry) (eq :running (service-runtime-state entry)))
                 (application-services application)))
    (is eq :stopped (stop-application! application))
    (is eq :stopped (application-state application))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-09" "APP-11" "APP-14")
        (application-rows application))
    (is equal (mapcar (lambda (name) (cons name (append +fk-clean-rows+ +fk-stop-rows+)))
                      +fk-names+)
        (fk-rows-by-name application))
    (is equal (append (fk-clean-startup-events +fk-names+)
                      (mapcan (lambda (name)
                                (list (list name :drain) (list name :stop)
                                      (list name :release-worker) (list name :release-pool)))
                              (reverse +fk-names+)))
        (fk-events world))
    (is = 0 (application-exit-status application))
    (let ((report (application-final-report application)))
      (true (final-report-complete? report))
      (is equal '() (final-report-failures report))
      (is equal '() (final-report-aborts report))
      (is equal '() (final-report-unreleased report)))
    (is = 6 (length (fk-world-handles world)))
    (true (fk-handles-released-once? world))))

(define-test coordinator-an-empty-profile-starts-and-stops
  (multiple-value-bind (world profile application) (fk-setup :names '())
    (declare (ignore profile))
    (is eq :running (start-application! application))
    (is eq :stopped (stop-application! application))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-09" "APP-11" "APP-14")
        (application-rows application))
    (is equal '() (fk-events world))
    (is = 0 (application-exit-status application))))

(define-test coordinator-every-service-gets-its-handles-released-in-reverse
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts "alpha" :handles '(:ok :ok :ok)))
    (declare (ignore profile))
    (start-application! application)
    (stop-application! application)
    (is equal '(("alpha" :release-client) ("alpha" :release-worker) ("alpha" :release-pool))
        (remove-if-not (lambda (event) (and (string= "alpha" (first event))
                                            (member (second event)
                                                    '(:release-pool :release-worker
                                                      :release-client))))
                       (fk-events world)))))

;;; Disabled services

(define-test coordinator-a-disabled-optional-service-is-never-touched
  (multiple-value-bind (world profile application)
      (fk-setup :pairs '(("KONBINI_APPLICATION_SERVICE_GAMMA_ENABLED" . "false")))
    (declare (ignore profile))
    (is eq :running (start-application! application))
    (is equal '("alpha" "beta") (mapcar #'service-runtime-name (application-services application)))
    (true (null (fk-entry application "gamma")))
    (is equal (fk-clean-startup-events '("alpha" "beta")) (fk-events world))
    (is equal '() (remove-if-not (lambda (event) (string= "gamma" (first event)))
                                 (fk-events world)))
    (is equal '() (remove-if-not (lambda (event) (string= (fk-path "gamma") (first event)))
                                 (fk-events world)))
    (is equal '("alpha" "beta") (mapcar #'service-spec-name
                                        (activation-plan-enabled (application-plan application))))
    (stop-application! application)
    (is = 0 (application-exit-status application))))

(define-test coordinator-a-service-that-is-off-by-default-stays-off
  (let* ((world (make-fk-world))
         (profile (make-profile
                   :id :fake
                   :services (list (fk-spec world "alpha")
                                   (fk-spec world "beta" :default-enabled? nil))))
         (application (fk-application world profile)))
    (start-application! application)
    (is equal '("alpha") (mapcar #'service-runtime-name (application-services application)))
    (is equal '() (remove-if-not (lambda (event) (string= "beta" (first event)))
                                 (fk-events world)))))

;;; What the constructor receives

(define-test coordinator-constructors-receive-name-slice-and-generation
  (multiple-value-bind (world profile application) (fk-setup)
    (start-application! application)
    (let ((constructions (reverse (fk-world-constructions world)))
          (generation (application-process-generation application)))
      (is equal +fk-names+ (mapcar #'first constructions))
      (is = 32 (length generation))
      (is string= "01010101010101010101010101010101" generation)
      ;; the generation and the cursor key
      (is = 2 (fk-world-generation-counter world))
      (let ((configuration (st-assemble-profile-configuration
                            profile :reader (lambda () (fk-database-pairs profile)))))
        (mapc (lambda (construction)
                (is string= generation (third construction))
                (is equal (config-slice configuration (first construction))
                    (second construction))
                (is equal (list (cons (format nil "~A.database.path" (first construction))
                                      (fk-path (first construction))))
                    (remove-if-not (lambda (pair) (search ".database.path" (car pair)))
                                   (second construction))))
              constructions)))))

(define-test coordinator-two-applications-get-different-generations
  (let* ((world (make-fk-world))
         (profile (fk-chain-profile world '()))
         (first (fk-application world profile))
         (second (fk-application world profile)))
    (start-application! first)
    (start-application! second)
    (true (string/= (application-process-generation first)
                    (application-process-generation second)))
    ;; a generation and a cursor key for each
    (is = 4 (fk-world-generation-counter world))))

;;; Failure at each step

(defparameter +fk-phases+ '(:lock :construct :preflight :start :health))

(defparameter +fk-steps+
  '(:lock-held :lock-error :construct :preflight :start :health-not-ready :health-error)
  "The failures of the standard chain, one for each step and kind.")

(defun fk-step-phase (step)
  "The startup phase of the failure STEP."
  (ecase step
    ((:lock-held :lock-error) :lock)
    (:construct :construct)
    (:preflight :preflight)
    (:start :start)
    ((:health-not-ready :health-error) :health)))

(defun fk-step-reason (step)
  "The safe reason of the failure STEP."
  (ecase step
    (:lock-held "database_lock_held")
    (:lock-error "database_lock_unavailable")
    (:construct "construction_failed")
    (:preflight "preflight_failed")
    (:start "start_failed")
    ((:health-not-ready :health-error) "not_ready")))

(defun fk-failure-scripts (step index)
  "The scripts and the lock script that make STEP fail at service INDEX."
  (let ((name (nth index +fk-names+)))
    (ecase step
      (:lock-held (values '() (list (cons (fk-path name) :held))))
      (:lock-error (values '() (list (cons (fk-path name) :error))))
      (:construct (values (fk-one-service-scripts name :construct :error) '()))
      (:preflight (values (fk-one-service-scripts name :preflight :error) '()))
      (:start (values (fk-one-service-scripts name :start :error) '()))
      (:health-not-ready (values (fk-one-service-scripts name :health :not-ready) '()))
      (:health-error (values (fk-one-service-scripts name :health :error) '())))))

(defun fk-model-app-rows (step)
  "The application rows of a startup that fails at STEP and is cleaned up."
  (append (ecase (fk-step-phase step)
            (:lock '())
            (:construct '("APP-01"))
            (:preflight '("APP-01" "APP-02"))
            ((:start :health) '("APP-01" "APP-02" "APP-03")))
          '("APP-05" "APP-07" "APP-14")))

(defun fk-model-registry (step index)
  "The names in the registry after the failure STEP at INDEX."
  (ecase (fk-step-phase step)
    (:lock '())
    (:construct (subseq +fk-names+ 0 index))
    ((:preflight :start :health) +fk-names+)))

(defun fk-model-service-rows (step index position)
  "The rows of the service at POSITION after the failure STEP at INDEX."
  (let ((stopped '("SVC-10" "SVC-12" "SVC-15")))
    (ecase (fk-step-phase step)
      (:lock '())
      (:construct (cons "SVC-01" stopped))
      (:preflight (append '("SVC-01")
                          (cond ((< position index) '("SVC-02" "SVC-03"))
                                ((= position index) '("SVC-02" "SVC-06"))
                                (t '()))
                          stopped))
      (:start (cond ((< position index) (append +fk-clean-rows+ +fk-stop-rows+))
                    ((= position index)
                     (append '("SVC-01" "SVC-02" "SVC-03" "SVC-04" "SVC-06") stopped))
                    (t (append '("SVC-01" "SVC-02" "SVC-03") stopped))))
      (:health (append +fk-clean-rows+
                       (and (= position index) '("SVC-08"))
                       +fk-stop-rows+)))))

(defun fk-model-phase-names (phase step index)
  "The services the phase PHASE calls when STEP fails at INDEX."
  (let ((reached (position (fk-step-phase step) +fk-phases+))
        (here (position phase +fk-phases+)))
    (cond ((< here reached) +fk-names+)
          ((= here reached) (subseq +fk-names+ 0 (1+ index)))
          (t '()))))

(defun fk-model-log (step index)
  "The event log of the failure STEP at INDEX, cleanup included."
  (append
   (mapcar (lambda (name) (list (fk-path name) :lock)) (fk-model-phase-names :lock step index))
   (mapcar (lambda (name) (list name :construct)) (fk-model-phase-names :construct step index))
   (mapcar (lambda (name) (list name :preflight)) (fk-model-phase-names :preflight step index))
   (mapcan (lambda (name)
             (cons (list name :start)
                   (and (eq step :start) (string= name (nth index +fk-names+))
                        (list (list name :release-worker) (list name :release-pool)))))
           (fk-model-phase-names :start step index))
   (mapcar (lambda (name) (list name :health)) (fk-model-phase-names :health step index))
   (mapcan (lambda (name)
             (let ((position (position name +fk-names+)))
               (append (list (list name :drain) (list name :stop))
                       (and (or (eq (fk-step-phase step) :health)
                                (and (eq step :start) (< position index)))
                            (list (list name :release-worker) (list name :release-pool))))))
           (reverse (fk-model-registry step index)))))

(defun fk-check-failure (step index)
  "Assert everything about the failure STEP at service INDEX of the chain."
  (multiple-value-bind (scripts lock-script) (fk-failure-scripts step index)
    (multiple-value-bind (world profile application)
        (fk-setup :scripts scripts :lock-script lock-script)
      (declare (ignore profile))
      (let ((name (nth index +fk-names+))
            (registry (fk-model-registry step index)))
        (is eq :stopped (start-application! application) "~S at ~D" step index)
        (is eq :stopped (application-state application) "~S at ~D" step index)
        (is equal (fk-model-app-rows step) (application-rows application) "~S at ~D" step index)
        (is equal (mapcar (lambda (entry-name)
                            (cons entry-name
                                  (fk-model-service-rows step index
                                                         (position entry-name +fk-names+))))
                          registry)
            (fk-rows-by-name application) "~S at ~D" step index)
        (is equal registry (mapcar #'service-runtime-name (application-services application))
            "~S at ~D" step index)
        (is equal (fk-model-log step index) (fk-events world) "~S at ~D" step index)
        (is = 1 (application-exit-status application) "~S at ~D" step index)
        (let ((report (application-final-report application)))
          (true (final-report-complete? report) "~S at ~D" step index)
          (is equal (list (cons name (fk-step-reason step))) (final-report-failures report)
              "~S at ~D" step index)
          (is equal '() (final-report-aborts report) "~S at ~D" step index)
          (is equal '() (final-report-unreleased report) "~S at ~D" step index))
        (true (fk-handles-released-once? world) "~S at ~D" step index)
        (true (application-process-generation application) "~S at ~D" step index)))))

(define-test coordinator-failure-at-every-step-of-every-service-cleans-up
  (dolist (step +fk-steps+)
    (dotimes (index 3)
      (fk-check-failure step index))))

(define-test coordinator-a-held-lock-stops-before-any-construction
  (multiple-value-bind (world profile application)
      (fk-setup :lock-script (list (cons (fk-path "beta") :held)))
    (declare (ignore profile))
    (is eq :stopped (start-application! application))
    (is equal (list (list (fk-path "alpha") :lock) (list (fk-path "beta") :lock))
        (fk-events world))
    (is equal '() (fk-world-constructions world))
    (is equal '() (application-services application))
    (is equal '("APP-05" "APP-07" "APP-14") (application-rows application))
    (is equal '(("beta" . "database_lock_held"))
        (final-report-failures (application-final-report application)))))

(define-test coordinator-the-failed-start-is-released-before-cleanup-and-only-once
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts "beta" :start :error :handles '(:ok :ok)))
    (declare (ignore profile))
    (start-application! application)
    (let* ((events (fk-events world))
           (start (fk-position events '("beta" :start)))
           (worker (fk-position events '("beta" :release-worker)))
           (pool (fk-position events '("beta" :release-pool)))
           (stop (fk-position events '("beta" :stop))))
      (true (< start worker pool stop))
      (is = 2 (count "beta" (fk-world-handles world) :key #'fk-handle-service :test #'string=))
      (true (fk-handles-released-once? world)))
    (is equal '("SVC-01" "SVC-02" "SVC-03" "SVC-04" "SVC-06" "SVC-10" "SVC-12" "SVC-15")
        (service-runtime-rows (fk-entry application "beta")))
    (is equal "start_failed" (service-runtime-reason (fk-entry application "beta")))
    (is eq :stopped (service-runtime-state (fk-entry application "beta")))))

;;; Deadlines

(define-test coordinator-a-step-that-overruns-silently-is-found-between-steps
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts "alpha" :preflight :overrun))
    (declare (ignore profile))
    (is eq :stopped (start-application! application))
    (is equal '("APP-01" "APP-02" "APP-06" "APP-07" "APP-14") (application-rows application))
    (is equal '(("alpha" . ("SVC-01" "SVC-02" "SVC-03" "SVC-10" "SVC-12" "SVC-15"))
                ("beta" . ("SVC-01" "SVC-10" "SVC-12" "SVC-15"))
                ("gamma" . ("SVC-01" "SVC-10" "SVC-12" "SVC-15")))
        (fk-rows-by-name application))
    (is equal '(("application" . "startup_deadline_exceeded"))
        (final-report-failures (application-final-report application)))
    (is = 1 (application-exit-status application))
    (is eq nil (fk-position (fk-events world) '("beta" :preflight)))
    (true (fk-handles-released-once? world))))

(define-test coordinator-a-silent-overrun-of-a-lock-is-found-before-construction
  (multiple-value-bind (world profile application)
      (fk-setup :lock-script (list (cons (fk-path "alpha") :overrun)))
    (declare (ignore profile))
    (start-application! application)
    (is equal '("APP-06" "APP-07" "APP-14") (application-rows application))
    (is equal '() (fk-world-constructions world))
    (is equal '(("application" . "startup_deadline_exceeded"))
        (final-report-failures (application-final-report application)))))

(define-test coordinator-a-service-that-finds-the-deadline-ends-in-svc-07
  (dolist (operation '(:preflight :start))
    (multiple-value-bind (world profile application)
        (fk-setup :scripts (fk-one-service-scripts "beta" operation :deadline))
      (declare (ignore profile))
      (is eq :stopped (start-application! application))
      (is equal (if (eq operation :preflight)
                    '("APP-01" "APP-02" "APP-06" "APP-07" "APP-14")
                    '("APP-01" "APP-02" "APP-03" "APP-06" "APP-07" "APP-14"))
          (application-rows application))
      (is equal (if (eq operation :preflight)
                    '("SVC-01" "SVC-02" "SVC-07" "SVC-10" "SVC-12" "SVC-15")
                    '("SVC-01" "SVC-02" "SVC-03" "SVC-04" "SVC-07" "SVC-10" "SVC-12" "SVC-15"))
          (service-runtime-rows (fk-entry application "beta")))
      (is equal "deadline_exceeded" (service-runtime-reason (fk-entry application "beta")))
      (is equal '(("beta" . "deadline_exceeded") ("application" . "startup_deadline_exceeded"))
          (final-report-failures (application-final-report application)))
      (is equal '() (final-report-aborts (application-final-report application)))
      (is = 1 (application-exit-status application))
      (true (fk-handles-released-once? world)))))

;;; Aborts

(define-test coordinator-a-request-before-start-aborts-from-new
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (request-stop! application)
    (is equal '() (application-rows application))
    (is eq :new (application-state application))
    (is eq :stopped (start-application! application))
    (is equal '("APP-08" "APP-14") (application-rows application))
    (is equal '() (fk-world-log world))
    (is equal '() (application-services application))
    (is = 0 (application-exit-status application))
    (let ((report (application-final-report application)))
      (true (final-report-complete? report))
      (is equal '() (final-report-failures report))
      (is equal '() (final-report-aborts report)))))

(define-test coordinator-a-request-between-two-steps-aborts-without-a-failure
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts "alpha" :preflight :request-stop-silent))
    (declare (ignore profile))
    (is eq :stopped (start-application! application))
    (is equal '("APP-01" "APP-02" "APP-08" "APP-14") (application-rows application))
    (is eq nil (fk-position (fk-events world) '("beta" :preflight)))
    (is = 0 (application-exit-status application))
    (let ((report (application-final-report application)))
      (is equal '() (final-report-failures report))
      (is equal '() (final-report-aborts report)))
    (is equal '("SVC-01" "SVC-02" "SVC-03" "SVC-10" "SVC-12" "SVC-15")
        (service-runtime-rows (fk-entry application "alpha")))
    (true (fk-handles-released-once? world))))

(define-test coordinator-a-request-seen-by-a-service-is-an-abort-not-a-failure
  (dolist (operation '(:preflight :start))
    (multiple-value-bind (world profile application)
        (fk-setup :scripts (fk-one-service-scripts "beta" operation :request-stop))
      (declare (ignore profile))
      (is eq :stopped (start-application! application))
      (is equal (if (eq operation :preflight)
                    '("APP-01" "APP-02" "APP-08" "APP-14")
                    '("APP-01" "APP-02" "APP-03" "APP-08" "APP-14"))
          (application-rows application))
      (is equal (if (eq operation :preflight)
                    '("SVC-01" "SVC-02" "SVC-07" "SVC-10" "SVC-12" "SVC-15")
                    '("SVC-01" "SVC-02" "SVC-03" "SVC-04" "SVC-07" "SVC-10" "SVC-12" "SVC-15"))
          (service-runtime-rows (fk-entry application "beta")))
      (is equal "startup_aborted" (service-runtime-reason (fk-entry application "beta")))
      (let ((report (application-final-report application)))
        (is equal '("beta") (final-report-aborts report))
        (is equal '() (final-report-failures report))
        (true (final-report-complete? report)))
      (is = 0 (application-exit-status application))
      (true (fk-handles-released-once? world)))))

(define-test coordinator-a-release-error-during-an-abort-makes-the-exit-nonzero
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts "beta" :start :request-stop
                                                        :handles '(:error :ok)))
    (declare (ignore profile))
    (is eq :stopped (start-application! application))
    (is equal "startup_aborted" (service-runtime-reason (fk-entry application "beta")))
    (let ((report (application-final-report application)))
      (is equal '("beta") (final-report-aborts report))
      (is equal '(("beta" . "release_failed")) (final-report-failures report))
      (true (final-report-complete? report)))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-08" "APP-14") (application-rows application))
    (is = 1 (application-exit-status application))
    (true (fk-handles-released-once? world))))

(define-test coordinator-a-release-error-during-a-failed-start-is-recorded
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts "beta" :start :error :handles '(:ok :error)))
    (declare (ignore profile))
    (start-application! application)
    (is equal '(("beta" . "start_failed") ("beta" . "release_failed"))
        (final-report-failures (application-final-report application)))
    (is equal '("SVC-01" "SVC-02" "SVC-03" "SVC-04" "SVC-06" "SVC-10" "SVC-12" "SVC-15")
        (service-runtime-rows (fk-entry application "beta")))
    (is = 1 (application-exit-status application))
    (true (fk-handles-released-once? world))))

;;; Teardown failures

(defun fk-check-teardown-failure (script reason beta-rows)
  "Start a clean chain whose beta has SCRIPT, stop it, and assert that REASON
is recorded against beta, whose rows after the start are BETA-ROWS, and
nothing else is spared."
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (list (cons "beta" script)))
    (declare (ignore profile))
    (start-application! application)
    (is eq :stopped (stop-application! application) "~S" reason)
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-09" "APP-11" "APP-12" "APP-14")
        (application-rows application) "~S" reason)
    (is equal (append +fk-clean-rows+ beta-rows)
        (service-runtime-rows (fk-entry application "beta")) "~S" reason)
    (is equal (append +fk-clean-rows+ +fk-stop-rows+)
        (service-runtime-rows (fk-entry application "alpha")) "~S" reason)
    (is equal (append +fk-clean-rows+ +fk-stop-rows+)
        (service-runtime-rows (fk-entry application "gamma")) "~S" reason)
    (is equal (list (cons "beta" reason))
        (final-report-failures (application-final-report application)) "~S" reason)
    (true (final-report-complete? (application-final-report application)) "~S" reason)
    (is = 1 (application-exit-status application) "~S" reason)
    (is equal (mapcar (lambda (name) (list name :drain)) '("gamma" "beta" "alpha"))
        (remove-if-not (lambda (event) (eq :drain (second event))) (fk-events world))
        "~S" reason)
    (is equal (mapcar (lambda (name) (list name :stop)) '("gamma" "beta" "alpha"))
        (remove-if-not (lambda (event) (eq :stop (second event))) (fk-events world))
        "~S" reason)
    (true (fk-handles-released-once? world) "~S" reason)))

(define-test coordinator-a-drain-error-is-recorded-and-the-rest-is-torn-down
  ;; The table's row for an error of a draining service is SVC-14.
  (fk-check-teardown-failure '(:drain :error) "drain_failed"
                             '("SVC-09" "SVC-14" "SVC-11" "SVC-15")))

(define-test coordinator-a-stop-error-is-recorded-and-the-rest-is-torn-down
  (fk-check-teardown-failure '(:stop :error) "stop_failed"
                             '("SVC-09" "SVC-11" "SVC-14" "SVC-15")))

(define-test coordinator-a-release-error-is-recorded-and-the-rest-is-released
  (fk-check-teardown-failure '(:handles (:ok :error)) "release_failed"
                             '("SVC-09" "SVC-11" "SVC-14" "SVC-15")))

(define-test coordinator-a-drain-error-in-a-failed-startup-cleanup-is-recorded
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (list (cons "alpha" '(:drain :error)) (cons "gamma" '(:preflight :error))))
    (declare (ignore profile))
    (start-application! application)
    (is equal '("SVC-01" "SVC-02" "SVC-03" "SVC-10" "SVC-12" "SVC-14" "SVC-15")
        (service-runtime-rows (fk-entry application "alpha")))
    (is equal '("APP-01" "APP-02" "APP-05" "APP-07" "APP-12" "APP-14")
        (application-rows application))
    (is equal '(("gamma" . "preflight_failed") ("alpha" . "drain_failed"))
        (final-report-failures (application-final-report application)))
    (true (fk-handles-released-once? world))))

;;; The shutdown deadline

(define-test coordinator-a-release-past-the-deadline-leaves-the-rest-unreleased
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts "gamma" :handles '(:ok :advance)))
    (declare (ignore profile))
    (start-application! application)
    (is eq :stopped (stop-application! application))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-09" "APP-11" "APP-15")
        (application-rows application))
    (is equal (append +fk-clean-rows+ '("SVC-09" "SVC-11" "SVC-16"))
        (service-runtime-rows (fk-entry application "gamma")))
    (is equal (append +fk-clean-rows+ '("SVC-09"))
        (service-runtime-rows (fk-entry application "beta")))
    (is equal (append +fk-clean-rows+ '("SVC-09"))
        (service-runtime-rows (fk-entry application "alpha")))
    (let ((report (application-final-report application)))
      (false (final-report-complete? report))
      (is equal '(("alpha" :pool :worker) ("beta" :pool :worker) ("gamma" :pool))
          (final-report-unreleased report))
      (is equal '(("application" . "shutdown_deadline_exceeded")) (final-report-failures report)))
    (is = 1 (application-exit-status application))
    (is equal (append (fk-clean-startup-events +fk-names+)
                      '(("gamma" :drain) ("gamma" :stop) ("gamma" :release-worker)
                        ("beta" :drain) ("alpha" :drain)))
        (fk-events world))
    (is equal '(0 0 0 0 0 1)
        (sort (mapcar #'fk-handle-releases (fk-world-handles world)) #'<))
    (is = 5 (count 0 (fk-world-handles world) :key #'fk-handle-releases))))

(define-test coordinator-a-deadline-passed-before-a-turn-still-drains-the-rest
  ;; MD-LIF-33: a drain does not wait, and it is how a service's workers
  ;; learn of the shutdown. The services whose turn comes after the deadline
  ;; are drained; they are not stopped and nothing of theirs is released.
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts "gamma" :stop :overrun))
    (declare (ignore profile))
    (start-application! application)
    (stop-application! application)
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-09" "APP-11" "APP-15")
        (application-rows application))
    (is equal (append +fk-clean-rows+ '("SVC-09" "SVC-11" "SVC-16"))
        (service-runtime-rows (fk-entry application "gamma")))
    (dolist (name '("alpha" "beta"))
      (is equal (append +fk-clean-rows+ '("SVC-09"))
          (service-runtime-rows (fk-entry application name)))
      (is eq :draining (service-runtime-state (fk-entry application name))))
    (is equal '(("gamma" :drain) ("gamma" :stop) ("beta" :drain) ("alpha" :drain))
        (member '("gamma" :drain) (fk-events world) :test #'equal))
    (is equal '(("alpha" :pool :worker) ("beta" :pool :worker) ("gamma" :pool :worker))
        (final-report-unreleased (application-final-report application)))
    (is = 1 (application-exit-status application))
    (is = 0 (count-if (lambda (handle) (plusp (fk-handle-releases handle)))
                      (fk-world-handles world)))))

(define-test coordinator-a-drain-error-after-the-deadline-is-recorded
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (list (cons "gamma" '(:stop :overrun)) (cons "alpha" '(:drain :error))))
    (declare (ignore world profile))
    (start-application! application)
    (stop-application! application)
    (is equal (append +fk-clean-rows+ '("SVC-09" "SVC-14"))
        (service-runtime-rows (fk-entry application "alpha")))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-09" "APP-11" "APP-12" "APP-15")
        (application-rows application))
    (is equal '(("alpha" . "drain_failed") ("application" . "shutdown_deadline_exceeded"))
        (final-report-failures (application-final-report application)))))

(define-test coordinator-a-refused-release-is-reported-as-held
  ;; MD-LIF-32: the handle stays on the ledger; the service's stop and the
  ;; application's shutdown are incomplete, and the other handles and
  ;; services are released as usual.
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts "beta" :handles '(:ok :refuse)))
    (declare (ignore profile))
    (start-application! application)
    (is eq :stopped (stop-application! application))
    (is equal (append +fk-clean-rows+ '("SVC-09" "SVC-11" "SVC-16"))
        (service-runtime-rows (fk-entry application "beta")))
    (is equal (append +fk-clean-rows+ '("SVC-09" "SVC-11" "SVC-15"))
        (service-runtime-rows (fk-entry application "alpha")))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-09" "APP-11" "APP-15")
        (application-rows application))
    (let ((report (application-final-report application)))
      (false (final-report-complete? report))
      (is equal '(("beta" :worker)) (final-report-unreleased report))
      (is equal '(("beta" . "release_refused") ("application" . "resources_still_held"))
          (final-report-failures report)))
    (is = 1 (application-exit-status application))
    (is equal '(1 1 1 1 1 1)
        (mapcar #'fk-handle-releases (fk-world-handles world))
        "every release function ran once, the refused one included")))

;;; Idempotence

(define-test coordinator-a-second-stop-repeats-nothing
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (stop-application! application)
    (let ((events (fk-events world))
          (rows (application-rows application))
          (services (fk-rows-by-name application)))
      (is eq :stopped (stop-application! application))
      (is equal (append rows '("APP-16")) (application-rows application))
      (is equal events (fk-events world))
      (is equal services (fk-rows-by-name application))
      (true (fk-handles-released-once? world))
      (is = 0 (application-exit-status application)))))

(define-test coordinator-request-stop-records-the-row-of-the-state
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (is equal '() (multiple-value-list (request-stop! application)))
    (is equal '() (application-rows application))
    (is eq :new (application-state application))
    (start-application! application)
    (is eq :stopped (application-state application))
    (is equal '("APP-08" "APP-14") (application-rows application))
    (request-stop! application)
    (is equal '("APP-08" "APP-14" "APP-16") (application-rows application))
    (is equal '() (fk-world-log world)))
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore world profile))
    (start-application! application)
    (request-stop! application)
    (is eq :running (application-state application))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04") (application-rows application))
    (is eq :stopped (stop-application! application))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-09" "APP-11" "APP-14")
        (application-rows application))))

(define-test coordinator-a-request-during-teardown-is-recorded-as-app-13
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts "beta" :drain :request-stop-silent))
    (declare (ignore profile))
    (start-application! application)
    (stop-application! application)
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-09" "APP-11" "APP-13" "APP-14")
        (application-rows application))
    (is = 0 (application-exit-status application))
    (true (fk-handles-released-once? world)))
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (list (cons "gamma" '(:preflight :error))
                               (cons "beta" '(:drain :request-stop-silent))))
    (declare (ignore profile))
    (start-application! application)
    (is equal '("APP-01" "APP-02" "APP-05" "APP-07" "APP-13" "APP-14")
        (application-rows application))
    (is = 1 (application-exit-status application))
    (true (fk-handles-released-once? world))))

(define-test coordinator-start-on-an-application-that-is-not-new-is-refused
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (let ((events (fk-events world)) (rows (application-rows application)))
      (fail (start-application! application) invalid-lifecycle-transition)
      (is eq :running (application-state application))
      (is equal rows (application-rows application))
      (is equal events (fk-events world)))
    (stop-application! application)
    (let ((events (fk-events world)) (rows (application-rows application)))
      (fail (start-application! application) invalid-lifecycle-transition)
      (is eq :stopped (application-state application))
      (is equal rows (application-rows application))
      (is equal events (fk-events world))))
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts "alpha" :start :error))
    (declare (ignore profile world))
    (start-application! application)
    (fail (start-application! application) invalid-lifecycle-transition)
    (is eq :stopped (application-state application))))

(define-test coordinator-a-fresh-application-of-the-same-profile-starts-after-the-first-stopped
  (let* ((world (make-fk-world))
         (profile (fk-chain-profile world '()))
         (first (fk-application world profile)))
    (start-application! first)
    (stop-application! first)
    (let ((second (fk-application world profile)))
      (is eq :running (start-application! second))
      (is equal '("APP-01" "APP-02" "APP-03" "APP-04") (application-rows second))
      (is eq :stopped (stop-application! second))
      (is = 0 (application-exit-status second))
      (is = 0 (application-exit-status first))
      (true (fk-handles-released-once? world)))))

;;; Only an error is handled

(defun fk-escapes? (&key scripts lock-script after-start)
  "True when a non-error serious condition from the scripted call leaves the
coordinator. With AFTER-START, the application is started cleanly first and
the condition arises in STOP-APPLICATION!."
  (multiple-value-bind (world profile application)
      (fk-setup :scripts scripts :lock-script lock-script)
    (declare (ignore world profile))
    (handler-case
        (progn (when after-start (start-application! application))
               (if after-start (stop-application! application) (start-application! application))
               nil)
      (fk-serious () t))))

(define-test coordinator-a-serious-condition-that-is-not-an-error-is-not-handled
  (true (fk-escapes? :lock-script (list (cons (fk-path "beta") :serious))))
  (dolist (operation '(:construct :preflight :start :health))
    (true (fk-escapes? :scripts (fk-one-service-scripts "beta" operation :serious))
          "~S" operation))
  (dolist (operation '(:drain :stop))
    (true (fk-escapes? :scripts (fk-one-service-scripts "beta" operation :serious)
                       :after-start t)
          "~S" operation))
  (false (fk-escapes? :scripts (fk-one-service-scripts "beta" :start :error))))

(define-test coordinator-a-serious-condition-leaves-no-failure-recorded
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts "beta" :start :serious))
    (declare (ignore world profile))
    (handler-case (start-application! application)
      (fk-serious () nil))
    (false (member "APP-05" (application-rows application) :test #'string=))
    (false (eq :stopped (application-state application)))))

;;; The report and the exit status before :stopped

(define-test coordinator-report-and-exit-status-need-a-stopped-application
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore world profile))
    (flet ((refused-in (function)
             (handler-case (progn (funcall function application) :answered)
               (application-not-stopped (condition) (application-not-stopped-state condition)))))
      (is eq :new (refused-in #'application-final-report))
      (is eq :new (refused-in #'application-exit-status))
      (start-application! application)
      (is eq :running (refused-in #'application-final-report))
      (is eq :running (refused-in #'application-exit-status))
      (stop-application! application)
      (is eq :answered (refused-in #'application-final-report))
      (is eq :answered (refused-in #'application-exit-status)))))

(define-test coordinator-a-final-report-is-fresh-on-each-call
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts "beta" :preflight :error))
    (declare (ignore world profile))
    (start-application! application)
    (let ((first (application-final-report application))
          (second (application-final-report application)))
      (is equal (final-report-failures first) (final-report-failures second))
      (false (eq (final-report-failures first) (final-report-failures second)))
      (false (eq (first (final-report-failures first)) (first (final-report-failures second)))))
    (false (eq (application-rows application) (application-rows application)))))

;;; Two applications in one image

(define-test coordinator-two-applications-share-nothing
  (let* ((first-world (make-fk-world))
         (second-world (make-fk-world))
         (profile (fk-chain-profile first-world '() :names '("alpha" "beta")))
         (other-profile (fk-chain-profile second-world '() :names '("alpha" "beta")))
         (first (fk-application first-world profile))
         (second (fk-application second-world other-profile
                                 '(("KONBINI_APPLICATION_SERVICE_BETA_ENABLED" . "false")))))
    (is eq :running (start-application! first))
    (is eq :running (start-application! second))
    (is equal '("alpha" "beta") (mapcar #'service-runtime-name (application-services first)))
    (is equal '("alpha") (mapcar #'service-runtime-name (application-services second)))
    (is equal '() (remove-if-not (lambda (event) (string= "beta" (first event)))
                                 (fk-events second-world)))
    (is eq :stopped (stop-application! second))
    (is eq :running (application-state first))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04") (application-rows first))
    (is equal '("alpha" "beta") (mapcar #'service-runtime-name (application-services first)))
    (is equal '("SVC-01" "SVC-02" "SVC-03" "SVC-04" "SVC-05")
        (service-runtime-rows (fk-entry first "alpha")))
    (stop-application! first)
    (is = 0 (application-exit-status first))
    (is = 0 (application-exit-status second))
    (true (fk-handles-released-once? first-world))
    (true (fk-handles-released-once? second-world))))

(define-test coordinator-two-applications-of-one-world-have-their-own-registries
  (let* ((world (make-fk-world))
         (profile (fk-chain-profile world '()))
         (first (fk-application world profile))
         (second (fk-application world profile)))
    (start-application! first)
    (is equal '() (application-services second))
    (is eq :new (application-state second))
    (is eq nil (application-process-generation second))
    (start-application! second)
    (false (eq (service-runtime-service (fk-entry first "alpha"))
               (service-runtime-service (fk-entry second "alpha"))))
    (is equal '() (set-difference (list (fk-entry first "alpha") (fk-entry first "beta"))
                                  (application-services first)))
    (stop-application! first)
    (stop-application! second)))

;;; Threads

(defun fk-join (thread)
  "The value of THREAD, or :TIMEOUT when it does not finish in 10 seconds."
  (sb-thread:join-thread thread :timeout 10 :default :timeout))

(defun fk-wait-until (predicate)
  "True when PREDICATE becomes true within 10 seconds."
  (let ((deadline (+ (get-internal-real-time) (* 10 internal-time-units-per-second))))
    (serapeum:nlet next ()
      (cond ((funcall predicate) t)
            ((> (get-internal-real-time) deadline) nil)
            (t (sleep 0.005) (next))))))

(define-test coordinator-stop-from-another-thread-aborts-a-blocked-start
  (let ((gate (sb-thread:make-semaphore)))
    (multiple-value-bind (world profile application)
        (fk-setup :scripts (fk-one-service-scripts "beta" :start (list :block gate)))
      (declare (ignore profile))
      (let ((starter (sb-thread:make-thread (lambda () (start-application! application))
                                            :name "test starter")))
        (true (sb-thread:wait-on-semaphore (fk-world-entered world) :timeout 10))
        (let ((stopper (sb-thread:make-thread (lambda () (stop-application! application))
                                              :name "test stopper")))
          (true (fk-wait-until
                 (lambda ()
                   (funcall (operation-context-stop-requested? (fk-world-context world))))))
          (is eq :starting (application-state application))
          (sb-thread:signal-semaphore gate)
          (is eq :stopped (fk-join starter))
          (is eq :stopped (fk-join stopper)))
        (is eq :stopped (application-state application))
        (is equal '("APP-01" "APP-02" "APP-03" "APP-08" "APP-14") (application-rows application))
        (is equal '("beta") (final-report-aborts (application-final-report application)))
        (is equal '() (final-report-failures (application-final-report application)))
        (is = 0 (application-exit-status application))
        (true (fk-handles-released-once? world))
        (is = 1 (count '("beta" :stop) (fk-events world) :test #'equal))
        (is eq :stopped (stop-application! application))))))

(define-test coordinator-a-second-stop-on-another-thread-waits-and-repeats-nothing
  (let ((gate (sb-thread:make-semaphore)))
    (multiple-value-bind (world profile application)
        (fk-setup :scripts (fk-one-service-scripts "beta" :drain (list :block gate)))
      (declare (ignore profile))
      (start-application! application)
      (let ((first (sb-thread:make-thread (lambda () (stop-application! application))
                                          :name "test first stopper")))
        (true (sb-thread:wait-on-semaphore (fk-world-entered world) :timeout 10))
        (let ((second (sb-thread:make-thread (lambda () (stop-application! application))
                                             :name "test second stopper")))
          (true (fk-wait-until
                 (lambda () (member "APP-13" (application-rows application) :test #'string=))))
          (sb-thread:signal-semaphore gate)
          (is eq :stopped (fk-join first))
          (is eq :stopped (fk-join second))))
      (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-09" "APP-11" "APP-13" "APP-14")
          (application-rows application))
      (is = 1 (count '("beta" :stop) (fk-events world) :test #'equal))
      (true (fk-handles-released-once? world)))))

;;; Review corrections: where a drain error of a running service is recorded

(define-test coordinator-a-drain-error-of-a-running-service-in-a-failed-startup-is-svc-14
  ;; Gamma is not ready, so every service is :RUNNING when cleanup drains it:
  ;; the table has a row for the drain error of a draining service.
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (list (cons "alpha" '(:drain :error)) (cons "gamma" '(:health :not-ready))))
    (declare (ignore profile))
    (start-application! application)
    (is equal (append +fk-clean-rows+ '("SVC-09" "SVC-14" "SVC-11" "SVC-15"))
        (service-runtime-rows (fk-entry application "alpha")))
    (is equal (append +fk-clean-rows+ '("SVC-08" "SVC-09" "SVC-11" "SVC-15"))
        (service-runtime-rows (fk-entry application "gamma")))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-05" "APP-07" "APP-12" "APP-14")
        (application-rows application))
    (is equal '(("gamma" . "not_ready") ("alpha" . "drain_failed"))
        (final-report-failures (application-final-report application)))
    (true (fk-handles-released-once? world))))

;;; A constructor that returns NIL

(define-test coordinator-a-constructor-that-returns-nil-is-a-construction-failure
  (let* ((world (make-fk-world))
         (profile (make-profile
                   :id :fake
                   :services (list (fk-spec world "alpha")
                                   (make-service-spec
                                    :id :beta :database? t :depends-on '(:alpha)
                                    :constructor (lambda (&key &allow-other-keys) nil)))))
         (application (fk-application world profile)))
    (is eq :stopped (start-application! application))
    (is equal '("APP-01" "APP-05" "APP-07" "APP-14") (application-rows application))
    (is equal '("alpha") (mapcar #'service-runtime-name (application-services application)))
    (is equal '("SVC-01" "SVC-10" "SVC-12" "SVC-15")
        (service-runtime-rows (fk-entry application "alpha")))
    (is equal '(("beta" . "construction_failed"))
        (final-report-failures (application-final-report application)))
    (is = 1 (application-exit-status application))))

;;; A configuration assembled for another profile

(define-test coordinator-a-configuration-of-another-profile-is-an-invalid-activation
  (let* ((world (make-fk-world))
         (profile (fk-chain-profile world '()))
         (other (fk-chain-profile world '() :names '("delta")))
         (configuration (st-assemble-profile-configuration
                         other :reader (lambda () (fk-database-pairs other))))
         (application (make-application profile configuration
                                        :clock (fk-clock world)
                                        :random-octets (fk-random world)
                                        :lock-function (fk-lock-function world))))
    (setf (fk-world-application world) application)
    (is eq :stopped (start-application! application))
    (is equal '("APP-05" "APP-07" "APP-14") (application-rows application))
    (is equal '(("application" . "invalid_activation"))
        (final-report-failures (application-final-report application)))
    (is equal '() (fk-events world))
    (is = 1 (application-exit-status application))))

;;; The final report is complete only with nothing unreleased

(define-test coordinator-a-handle-recorded-after-teardown-makes-the-report-incomplete
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore world profile))
    (start-application! application)
    (stop-application! application)
    (true (final-report-complete? (application-final-report application)))
    (record-handle! (konbini.app::service-runtime-ledger (fk-entry application "alpha"))
                    :lazy-client (lambda ()))
    (let ((report (application-final-report application)))
      (is equal '(("alpha" :lazy-client)) (final-report-unreleased report))
      (false (final-report-complete? report)))
    ;; The exit status rule is the rows' and the flag's, and is not changed.
    (is = 0 (application-exit-status application))))

(define-test coordinator-a-report-can-be-incomplete-with-nothing-unreleased
  ;; The deadline is found passed before beta's turn, and no ledger holds a
  ;; handle: nothing was force-closed, yet the shutdown was not complete.
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (list (cons "gamma" '(:stop :overrun :handles ()))
                               (cons "beta" '(:handles ()))
                               (cons "alpha" '(:handles ()))))
    (declare (ignore profile world))
    (start-application! application)
    (stop-application! application)
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-09" "APP-11" "APP-15")
        (application-rows application))
    (let ((report (application-final-report application)))
      (false (final-report-complete? report))
      (is equal '() (final-report-unreleased report))
      (is equal '(("application" . "shutdown_deadline_exceeded")) (final-report-failures report)))
    (is = 1 (application-exit-status application))))

;;; Both due at one check

(define-test coordinator-the-request-wins-when-the-deadline-is-due-at-the-same-check
  (flet ((check (&key scripts lock-script rows)
           (multiple-value-bind (world profile application)
               (fk-setup :scripts scripts :lock-script lock-script)
             (declare (ignore profile world))
             (is eq :stopped (start-application! application))
             (is equal rows (application-rows application))
             (is = 0 (application-exit-status application))
             (let ((report (application-final-report application)))
               (is equal '() (final-report-failures report))
               (true (final-report-complete? report))))))
    ;; between two services of a step
    (check :scripts (fk-one-service-scripts "alpha" :preflight :request-stop-overrun)
           :rows '("APP-01" "APP-02" "APP-08" "APP-14"))
    ;; between two locks
    (check :lock-script (list (cons (fk-path "alpha") :request-stop-overrun))
           :rows '("APP-08" "APP-14"))
    ;; at the last look, before APP-04
    (check :scripts (fk-one-service-scripts "gamma" :health :request-stop-overrun)
           :rows '("APP-01" "APP-02" "APP-03" "APP-08" "APP-14"))))

;;; The values of the two deadlines

(define-test coordinator-deadlines-are-the-clock-plus-their-own-key
  (multiple-value-bind (world profile application)
      (fk-setup :pairs '(("KONBINI_APPLICATION_STARTUP_DEADLINE_MS" . "4321")
                         ("KONBINI_APPLICATION_SHUTDOWN_GRACE_MS" . "7654")
                         ("KONBINI_APPLICATION_SHUTDOWN_REQUEST_DRAIN_MS" . "100")))
    (declare (ignore profile))
    (setf (fk-world-now world) 1000)
    (is eq :running (start-application! application))
    (let ((contexts (append (fk-contexts world :preflight) (fk-contexts world :start))))
      (is = 6 (length contexts))
      (dolist (context contexts)
        (is = 5321 (operation-context-deadline-ms context))))
    (setf (fk-world-now world) 2000)
    (is eq :stopped (stop-application! application))
    (let ((contexts (fk-contexts world :stop)))
      (is = 3 (length contexts))
      (dolist (context contexts)
        (is = 9654 (operation-context-deadline-ms context))))
    (is = 0 (application-exit-status application))))

(define-test coordinator-the-default-clock-counts-milliseconds
  (let* ((before (monotonic-ms))
         (after (progn (sleep 0.2) (monotonic-ms))))
    (true (<= 150 (- after before) 2000) "~D ms passed in 0.2 s" (- after before))))

;;; A failed lock, and a request, stop the lock step

(define-test coordinator-a-failed-first-lock-is-the-last-lock-asked
  (dolist (action '(:held :error))
    (multiple-value-bind (world profile application)
        (fk-setup :lock-script (list (cons (fk-path "alpha") action)))
      (declare (ignore profile))
      (start-application! application)
      (is equal (list (list (fk-path "alpha") :lock)) (fk-events world) "~S" action))))

(define-test coordinator-a-request-made-by-a-lock-is-found-before-the-next-lock
  (multiple-value-bind (world profile application)
      (fk-setup :lock-script (list (cons (fk-path "alpha") :request-stop-silent)))
    (declare (ignore profile))
    (start-application! application)
    (is equal (list (list (fk-path "alpha") :lock)) (fk-events world))
    (is equal '("APP-08" "APP-14") (application-rows application))
    (is = 0 (application-exit-status application))))

(define-test coordinator-a-request-made-by-a-health-is-found-before-the-next-health
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts "alpha" :health :request-stop-silent))
    (declare (ignore profile))
    (start-application! application)
    (is equal '(("alpha" :health))
        (remove-if-not (lambda (event) (eq :health (second event))) (fk-events world)))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-08" "APP-14") (application-rows application))
    (is = 0 (application-exit-status application))
    (true (fk-handles-released-once? world))))

;;; Work package 9: worker events (ADR 0007, "Workers and supervision")

(defparameter +fk-worker-reason+ "worker_restart_budget_exhausted")

(defparameter +fk-worker-pairs+
  '(("KONBINI_APPLICATION_WORKER_RESTART_MAX" . "7")
    ("KONBINI_APPLICATION_WORKER_RESTART_WINDOW_SECONDS" . "7777")
    ("KONBINI_APPLICATION_WORKER_CANCEL_WAIT_MS" . "12345")
    ("KONBINI_APPLICATION_WORKER_MAX_FREE_RECOVERIES" . "4"))
  "Distinctive values for the four worker keys.")

(defun fk-terminal-report (name &optional (critical? t))
  "The script action: report a terminal condition for the service NAME."
  (list :report name :worker-terminal critical?))

(defun fk-service-rows (application name)
  "The rows of the service NAME of APPLICATION."
  (service-runtime-rows (fk-entry application name)))

(defun fk-count (row application)
  "How often the application row ROW was applied."
  (count row (application-rows application) :test #'string=))

(define-test coordinator-constructors-receive-these-arguments
  (let* ((world (make-fk-world))
         (profile (fk-chain-profile world '()))
         (clock (lambda () (fk-world-now world)))
         (jitter (constantly 0))
         (application (fk-application world profile +fk-worker-pairs+ clock jitter)))
    (is eq :running (start-application! application))
    (let ((calls (reverse (fk-world-constructor-calls world))))
      (is = 3 (length calls))
      (mapc (lambda (call name)
              (is equal '(:name :configuration :process-generation :clock :worker-settings
                          :jitter :report-worker-event :wall-clock :random-octets :log-event
                          :claims-open? :deletion-participants :purge-participant)
                  (mapcar #'car (alexandria:plist-alist call)))
              (is string= name (getf call :name))
              (is eq clock (getf call :clock))
              (is eq jitter (getf call :jitter))
              (is equal '(:restart-max 7 :restart-window-seconds 7777 :cancel-wait-ms 12345
                          :max-free-recoveries 4)
                  (getf call :worker-settings))
              (is eq (cdr (assoc name (fk-world-reporters world) :test #'string=))
                  (getf call :report-worker-event))
              (true (functionp (getf call :report-worker-event)))
              ;; this profile has no participant
              (is equal '() (getf call :deletion-participants))
              (true (functionp (getf call :purge-participant))))
            calls +fk-names+)
      ;; each service gets a fresh property list of its own
      (let ((first (getf (first calls) :worker-settings))
            (second (getf (second calls) :worker-settings)))
        (false (eq first second))
        (setf (second first) 0)
        (is = 7 (getf second :restart-max))))
    (stop-application! application)))

(define-test coordinator-the-worker-settings-follow-their-keys-and-defaults
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (is equal '(:restart-max 5 :restart-window-seconds 3600 :cancel-wait-ms 10000
                :max-free-recoveries 2)
        (getf (first (fk-world-constructor-calls world)) :worker-settings))
    (stop-application! application)))

(define-test coordinator-the-default-clock-reaches-the-constructors
  (let* ((world (make-fk-world))
         (profile (fk-chain-profile world '()))
         (configuration (st-assemble-profile-configuration
                         profile :reader (lambda () (fk-database-pairs profile))))
         (application (make-application profile configuration
                                        :random-octets (fk-random world)
                                        :listen-function (fk-null-listen-function)
                                        :lock-function (fk-lock-function world))))
    (start-application! application)
    (is eq #'monotonic-ms (getf (first (fk-world-constructor-calls world)) :clock))
    (stop-application! application)))

(defun fk-octets (&rest octets)
  "A vector of OCTETS."
  (make-array (length octets) :element-type '(unsigned-byte 8) :initial-contents octets))

(defun fk-default-jitter (octets)
  "The jitter that an application whose random source gives OCTETS to a draw
of four passes its constructors, and the counts the source was asked for."
  (let* ((counts '())
         (world (make-fk-world))
         (profile (fk-chain-profile world '() :names '("alpha")))
         (configuration (st-assemble-profile-configuration
                         profile :reader (lambda () (fk-database-pairs profile))))
         (application (make-application
                       profile configuration :clock (fk-clock world)
                       :lock-function (fk-lock-function world)
                       :listen-function (fk-null-listen-function)
                       :random-octets (lambda (count)
                                        ;; ten octets are a request identifier's
                                        (unless (= count 10)
                                          (push count counts))
                                        (if (= count 4)
                                            (apply #'fk-octets octets)
                                            (make-array count :element-type '(unsigned-byte 8)
                                                              :initial-element 0))))))
    (start-application! application)
    (let ((jitter (getf (first (fk-world-constructor-calls world)) :jitter)))
      (is equal '(32 16) counts)
      (multiple-value-prog1 (values (funcall jitter) (funcall jitter) counts)
        (stop-application! application)))))

(define-test coordinator-the-default-jitter-is-four-octets-over-two-to-the-32
  (multiple-value-bind (first second counts) (fk-default-jitter '(1 2 3 4))
    (is = (/ #x01020304 (expt 2 32)) first)
    (is = first second)
    (is equal '(4 4 32 16) counts))
  (multiple-value-bind (value) (fk-default-jitter '(255 255 255 255))
    (is = (/ #xFFFFFFFF (expt 2 32)) value)
    (true (< value 1)))
  (is = 0 (fk-default-jitter '(0 0 0 0))))

(define-test coordinator-the-default-jitter-draws-nothing-before-it-is-called
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    ;; the process generation and the cursor key
    (is = 2 (fk-world-generation-counter world))
    (let ((value (funcall (getf (first (fk-world-constructor-calls world)) :jitter))))
      (is = 3 (fk-world-generation-counter world))
      (is = (/ (* 3 #x01010101) (expt 2 32)) value))
    (stop-application! application)))

(define-test coordinator-report-worker-event-refuses-what-it-does-not-know
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore world profile))
    (start-application! application)
    (flet ((reason-of (service event)
             (handler-case (progn (report-worker-event! application service event "w" nil) :none)
               (worker-report-invalid (condition) (worker-report-invalid-reason condition)))))
      (is eq :unknown-service (reason-of "nope" :worker-failure))
      (is eq :unknown-service (reason-of "nope" :worker-terminal))
      (is eq :unknown-event (reason-of "alpha" :worker-bogus)))
    (fail (report-worker-event! "application" "alpha" :worker-failure "w" nil) type-error)
    (fail (report-worker-event! application :alpha :worker-failure "w" nil) type-error)
    (fail (report-worker-event! application "alpha" "worker-failure" "w" nil) type-error)
    (fail (report-worker-event! application "alpha" :worker-failure :w nil) type-error)
    (fail (report-worker-event! application "alpha" :worker-terminal "w" 3) type-error)
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04") (application-rows application))
    (is equal +fk-clean-rows+ (fk-service-rows application "alpha"))
    (true (null (multiple-value-list
                 (report-worker-event! application "alpha" :worker-failure "w" nil))))))

(define-test coordinator-report-worker-event-before-any-service-exists-is-refused
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore world profile))
    (fail (report-worker-event! application "alpha" :worker-terminal "w" t) worker-report-invalid)
    (is eq :new (application-state application))
    (is equal '() (application-rows application))))

;;; :worker-failure, in each service state (SVC-08, SVC-18, SVC-19)

(define-test coordinator-a-worker-failure-in-starting-is-svc-18
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts
                          "beta" :start (list :report "beta" :worker-failure nil)))
    (declare (ignore profile))
    (is eq :running (start-application! application))
    (is equal '() (fk-world-report-errors world))
    (is equal '("SVC-01" "SVC-02" "SVC-03" "SVC-04" "SVC-18" "SVC-05")
        (fk-service-rows application "beta"))
    (is equal +fk-clean-rows+ (fk-service-rows application "alpha"))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04") (application-rows application))
    (stop-application! application)))

(define-test coordinator-a-worker-failure-in-running-is-svc-08-and-changes-no-state
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (is eq nil (fk-report! world "alpha" :worker-failure "w" nil))
    (is equal (append +fk-clean-rows+ '("SVC-08")) (fk-service-rows application "alpha"))
    (is eq :running (service-runtime-state (fk-entry application "alpha")))
    (is eq :running (application-state application))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04") (application-rows application))
    ;; a critical worker's failure is the same event
    (fk-report! world "alpha" :worker-failure "w" t)
    (is equal (append +fk-clean-rows+ '("SVC-08" "SVC-08")) (fk-service-rows application "alpha"))
    (stop-application! application)
    (is = 0 (application-exit-status application))))

(define-test coordinator-a-worker-failure-in-draining-is-svc-19
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts
                          "alpha" :drain (list :report "alpha" :worker-failure nil)))
    (declare (ignore profile))
    (start-application! application)
    (stop-application! application)
    (is equal '() (fk-world-report-errors world))
    (is equal (append +fk-clean-rows+ '("SVC-09" "SVC-19" "SVC-11" "SVC-15"))
        (fk-service-rows application "alpha"))
    (is = 0 (application-exit-status application))))

(define-test coordinator-a-worker-failure-in-stopping-is-svc-19
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts
                          "alpha" :stop (list :report "alpha" :worker-failure nil)))
    (declare (ignore profile))
    (start-application! application)
    (stop-application! application)
    (is equal '() (fk-world-report-errors world))
    (is equal (append +fk-clean-rows+ '("SVC-09" "SVC-11" "SVC-19" "SVC-15"))
        (fk-service-rows application "alpha"))))

(define-test coordinator-a-worker-failure-in-failed-is-svc-19
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (list (cons "beta" '(:start :error))
                               (cons "gamma" (list :drain (list :report "beta" :worker-failure
                                                                nil)))))
    (declare (ignore profile))
    (is eq :stopped (start-application! application))
    (is equal '() (fk-world-report-errors world))
    (is equal '("SVC-01" "SVC-02" "SVC-03" "SVC-04" "SVC-06" "SVC-19" "SVC-10" "SVC-12" "SVC-15")
        (fk-service-rows application "beta"))))

(define-test coordinator-a-worker-failure-in-stopped-is-svc-19
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (stop-application! application)
    (fk-report! world "alpha" :worker-failure "w" nil)
    (is equal (append +fk-clean-rows+ +fk-stop-rows+ '("SVC-19"))
        (fk-service-rows application "alpha"))
    (is eq :stopped (service-runtime-state (fk-entry application "alpha")))
    (is = 0 (application-exit-status application))))

(define-test coordinator-a-worker-failure-where-the-table-has-no-row-is-refused
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts
                          "beta" :preflight (list :report "gamma" :worker-failure nil)))
    (declare (ignore profile))
    (is eq :running (start-application! application))
    (let ((errors (fk-world-report-errors world)))
      (is = 1 (length errors))
      (true (typep (first errors) 'invalid-lifecycle-transition)))
    (is equal '("SVC-01" "SVC-02" "SVC-03" "SVC-04" "SVC-05") (fk-service-rows application "gamma"))
    (stop-application! application)))

;;; A terminal condition of a noncritical worker is no application event

(defun fk-outcome (scripts &key while-running after-stopped)
  "Start the chain with SCRIPTS, call WHILE-RUNNING with the world and the
application, stop it, call AFTER-STOPPED, and return everything observable
as a list, then the number of reports and of report errors."
  (multiple-value-bind (world profile application) (fk-setup :scripts scripts)
    (declare (ignore profile))
    (start-application! application)
    (when while-running (funcall while-running world application))
    (stop-application! application)
    (when after-stopped (funcall after-stopped world application))
    (let ((report (application-final-report application)))
      (values (list :rows (application-rows application)
                    :services (fk-rows-by-name application)
                    :exit (application-exit-status application)
                    :complete (final-report-complete? report)
                    :failures (final-report-failures report)
                    :aborts (final-report-aborts report)
                    :unreleased (final-report-unreleased report)
                    :events (fk-events world))
              (fk-world-report-calls world)
              (length (fk-world-report-errors world))))))

(defun fk-noncritical-stages ()
  "Each application state a terminal condition of a noncritical worker of
alpha can be reported in, as (LABEL SCRIPTS WHILE-RUNNING AFTER-STOPPED).
Neither :NEW, where no service exists, nor :FAILED, which APP-07 leaves at
once, can be observed."
  (let ((report (fk-terminal-report "alpha" nil)))
    (list (list :constructed (fk-one-service-scripts "gamma" :construct report) nil nil)
          (list :preflighting (fk-one-service-scripts "beta" :preflight report) nil nil)
          (list :starting (fk-one-service-scripts "beta" :start report) nil nil)
          (list :starting-health (fk-one-service-scripts "gamma" :health report) nil nil)
          (list :running '()
                (lambda (world application)
                  (declare (ignore application))
                  (fk-report! world "alpha" :worker-terminal "w" nil))
                nil)
          (list :stopping-drain (fk-one-service-scripts "beta" :drain report) nil nil)
          (list :stopping-stop (fk-one-service-scripts "beta" :stop report) nil nil)
          (list :stopped '() nil
                (lambda (world application)
                  (declare (ignore application))
                  (fk-report! world "alpha" :worker-terminal "w" nil))))))

(define-test coordinator-a-noncritical-terminal-condition-changes-nothing-in-any-state
  (let ((baseline (fk-outcome '())))
    (mapc (lambda (stage)
            (destructuring-bind (label scripts while-running after-stopped) stage
              (multiple-value-bind (outcome calls errors)
                  (fk-outcome scripts :while-running while-running :after-stopped after-stopped)
                (is = 1 calls "~(~A~): the report was not made" label)
                (is = 0 errors "~(~A~): the report was refused" label)
                (is equal baseline outcome "~(~A~): something changed" label))))
          (fk-noncritical-stages))))

(define-test coordinator-a-noncritical-terminal-condition-changes-nothing-in-draining
  (flet ((run (extra?)
           (fk-outcome '() :while-running
                       (lambda (world application)
                         (declare (ignore application))
                         (fk-report! world "alpha" :worker-terminal "w" t)
                         (when extra?
                           (fk-report! world "beta" :worker-terminal "w" nil))))))
    (is equal (run nil) (run t))))

;;; A critical terminal condition in :running (APP-10)

(defun fk-stop-requested? (application)
  "The shutdown request flag of APPLICATION."
  (konbini.app::application-runtime-stop-requested? application))

(define-test coordinator-a-critical-terminal-condition-in-running-is-app-10
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (false (fk-stop-requested? application))
    (is eq nil (fk-report! world "beta" :worker-terminal "w" t))
    (is eq :draining (application-state application))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-10") (application-rows application))
    (true (fk-stop-requested? application))
    ;; it runs no teardown
    (is equal (fk-clean-startup-events +fk-names+) (fk-events world))
    (is equal (mapcar (lambda (name) (cons name +fk-clean-rows+)) +fk-names+)
        (fk-rows-by-name application))
    (is eq :stopped (stop-application! application))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-10" "APP-11" "APP-14")
        (application-rows application))
    (is = 0 (fk-count "APP-09" application))
    (is = 1 (application-exit-status application))
    (let ((report (application-final-report application)))
      (is equal (list (cons "beta" +fk-worker-reason+)) (final-report-failures report))
      (true (final-report-complete? report))
      (is equal '() (final-report-aborts report)))
    (is equal (mapcar (lambda (name) (cons name (append +fk-clean-rows+ +fk-stop-rows+)))
                      +fk-names+)
        (fk-rows-by-name application))
    (is equal (append (fk-clean-startup-events +fk-names+)
                      (mapcan (lambda (name)
                                (list (list name :drain) (list name :stop)
                                      (list name :release-worker) (list name :release-pool)))
                              (reverse +fk-names+)))
        (fk-events world))
    (is = 6 (length (fk-world-handles world)))
    (true (fk-handles-released-once? world))))

(define-test coordinator-a-critical-terminal-condition-from-another-thread-is-app-10
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (is eq nil (fk-join (sb-thread:make-thread
                         (lambda () (fk-report! world "gamma" :worker-terminal "w" t)))))
    (is eq :draining (application-state application))
    (true (fk-stop-requested? application))
    (stop-application! application)
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-10" "APP-11" "APP-14")
        (application-rows application))
    (is = 1 (application-exit-status application))))

(define-test coordinator-a-request-after-app-10-is-app-13-and-the-stop-continues
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (fk-report! world "alpha" :worker-terminal "w" t)
    (request-stop! application)
    (is eq :draining (application-state application))
    (stop-application! application)
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-10" "APP-13" "APP-11" "APP-14")
        (application-rows application))
    (is = 1 (application-exit-status application))
    (true (fk-handles-released-once? world))))

(define-test coordinator-a-second-stop-after-app-10-repeats-nothing
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (fk-report! world "alpha" :worker-terminal "w" t)
    (stop-application! application)
    (stop-application! application)
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-10" "APP-11" "APP-14" "APP-16")
        (application-rows application))
    (is = 1 (count '("alpha" :stop) (fk-events world) :test #'equal))
    (true (fk-handles-released-once? world))))

(define-test coordinator-two-critical-terminal-conditions-in-running-are-app-10-then-app-18
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (fk-report! world "alpha" :worker-terminal "w" t)
    (fk-report! world "beta" :worker-terminal "w" t)
    (is eq :draining (application-state application))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-10" "APP-18") (application-rows application))
    (stop-application! application)
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-10" "APP-18" "APP-11" "APP-14")
        (application-rows application))
    (is equal (list (cons "alpha" +fk-worker-reason+) (cons "beta" +fk-worker-reason+))
        (final-report-failures (application-final-report application)))
    (is = 1 (application-exit-status application))))

;;; A critical terminal condition while :starting (APP-17)

(defun fk-check-terminal-startup (world application &key (reason-count 1))
  "Check what every startup ended by a terminal condition of alpha has in
common: :stopped, APP-17 then APP-07, never :running, the reason against
alpha, exit 1 and every handle released once."
  (is eq :stopped (application-state application))
  (is equal '("APP-01" "APP-02" "APP-03" "APP-17" "APP-07" "APP-14") (application-rows application))
  (is = 0 (fk-count "APP-04" application))
  (is = 0 (fk-count "APP-08" application))
  (is = 0 (fk-count "APP-06" application))
  (is = 1 (application-exit-status application))
  (let ((report (application-final-report application)))
    (is equal (make-list reason-count :initial-element (cons "alpha" +fk-worker-reason+))
        (final-report-failures report))
    (is equal '() (final-report-aborts report))
    (true (final-report-complete? report)))
  (true (notany (lambda (entry) (eq :running (service-runtime-state entry)))
                (application-services application)))
  (is = (length +fk-names+)
      (count :construct (fk-events world) :key #'second))
  (is = (length +fk-names+) (count :drain (fk-events world) :key #'second))
  (is = (length +fk-names+) (count :stop (fk-events world) :key #'second))
  (true (fk-handles-released-once? world)))

(define-test coordinator-a-terminal-condition-during-a-start-fails-the-startup
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts "beta" :start (fk-terminal-report "alpha")))
    (declare (ignore profile))
    (is eq :stopped (start-application! application))
    (fk-check-terminal-startup world application)
    (is equal '() (fk-world-report-errors world))
    ;; the step in progress was not interrupted, and no later one began
    (is equal (append +fk-clean-rows+ +fk-stop-rows+) (fk-service-rows application "beta"))
    (is equal (append +fk-clean-rows+ +fk-stop-rows+) (fk-service-rows application "alpha"))
    (is equal '("SVC-01" "SVC-02" "SVC-03" "SVC-10" "SVC-12" "SVC-15")
        (fk-service-rows application "gamma"))
    (is eq nil (fk-position (fk-events world) '("gamma" :start)))
    (is = 0 (count :health (fk-events world) :key #'second))))

(define-test coordinator-a-terminal-condition-during-the-initial-readiness-report-fails-the-startup
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts "gamma" :health (fk-terminal-report "alpha")))
    (declare (ignore profile))
    (is eq :stopped (start-application! application))
    (fk-check-terminal-startup world application)
    ;; the last service's health was the last step: only the look before
    ;; APP-04 can find it
    (is = 3 (count :health (fk-events world) :key #'second))
    (is equal (mapcar (lambda (name) (cons name (append +fk-clean-rows+ +fk-stop-rows+)))
                      +fk-names+)
        (fk-rows-by-name application))))

(define-test coordinator-a-terminal-condition-during-an-early-health-stops-the-readiness-report
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts "alpha" :health (fk-terminal-report "alpha")))
    (declare (ignore profile))
    (is eq :stopped (start-application! application))
    (fk-check-terminal-startup world application)
    (is = 1 (count :health (fk-events world) :key #'second))))

(define-test coordinator-a-terminal-condition-reported-from-another-thread-in-a-start-fails-it
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts
                          "beta" :start (list :report-in-thread "alpha" :worker-terminal t)))
    (declare (ignore profile))
    (is eq :stopped (start-application! application))
    (fk-check-terminal-startup world application)))

(define-test coordinator-the-reporting-thread-never-applies-app-17
  (let ((gate (sb-thread:make-semaphore)))
    (multiple-value-bind (world profile application)
        (fk-setup :scripts (fk-one-service-scripts "beta" :start (list :block gate)))
      (declare (ignore profile))
      (let ((starter (sb-thread:make-thread (lambda () (start-application! application))
                                            :name "test starter")))
        (true (sb-thread:wait-on-semaphore (fk-world-entered world) :timeout 10))
        (is eq nil (fk-report! world "alpha" :worker-terminal "w" t))
        ;; reported, and the start has not found it yet
        (is eq :starting (application-state application))
        (is equal '("APP-01" "APP-02" "APP-03") (application-rows application))
        (false (fk-stop-requested? application))
        (sb-thread:signal-semaphore gate)
        (is eq :stopped (fk-join starter)))
      (is equal '("APP-01" "APP-02" "APP-03" "APP-17" "APP-07" "APP-14")
          (application-rows application))
      (is = 1 (application-exit-status application))
      (let ((report (application-final-report application)))
        (is equal (list (cons "alpha" +fk-worker-reason+)) (final-report-failures report))
        ;; the step in progress found the condition at its own next check
        (is equal '("beta") (final-report-aborts report))
        (true (final-report-complete? report)))
      (is equal '("SVC-01" "SVC-02" "SVC-03" "SVC-04" "SVC-07" "SVC-10" "SVC-12" "SVC-15")
          (fk-service-rows application "beta"))
      (true (fk-handles-released-once? world)))))

(define-test coordinator-a-terminal-condition-before-the-start-steps-is-refused
  (dolist (stage (list (list "gamma" :construct) (list "beta" :preflight)))
    (multiple-value-bind (world profile application)
        (fk-setup :scripts (fk-one-service-scripts (first stage) (second stage)
                                                   (fk-terminal-report "alpha")))
      (declare (ignore profile))
      (is eq :running (start-application! application))
      (let ((errors (fk-world-report-errors world)))
        (is = 1 (length errors) "~(~A~)" stage)
        (true (typep (first errors) 'invalid-lifecycle-transition)))
      (is equal '("APP-01" "APP-02" "APP-03" "APP-04") (application-rows application))
      (stop-application! application)
      (is = 0 (application-exit-status application))
      (is equal '() (final-report-failures (application-final-report application))))))

(define-test coordinator-the-terminal-condition-wins-over-a-request-found-at-the-same-check
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts
                          "beta" :start (list :all (fk-terminal-report "alpha")
                                              :request-stop-silent)))
    (declare (ignore profile))
    (is eq :stopped (start-application! application))
    (fk-check-terminal-startup world application)))

(define-test coordinator-the-terminal-condition-wins-over-a-passed-deadline-found-at-the-same-check
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts
                          "beta" :start (list :all (fk-terminal-report "alpha") :overrun)))
    (declare (ignore profile))
    (is eq :stopped (start-application! application))
    (fk-check-terminal-startup world application)))

(define-test coordinator-the-terminal-condition-wins-over-a-request-and-a-deadline-together
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts
                          "beta" :start (list :all (fk-terminal-report "alpha")
                                              :request-stop-silent :overrun)))
    (declare (ignore profile))
    (is eq :stopped (start-application! application))
    (fk-check-terminal-startup world application)))

(define-test coordinator-a-terminal-condition-in-the-last-step-wins-over-a-request-and-a-deadline
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts
                          "gamma" :health (list :all (fk-terminal-report "alpha")
                                                :request-stop-silent :overrun)))
    (declare (ignore profile))
    (is eq :stopped (start-application! application))
    (fk-check-terminal-startup world application)))

(define-test coordinator-a-terminal-condition-found-just-before-the-listen-binds-no-listener
  ;; The report arrives during the last service's health, after the last
  ;; check of the readiness report, so only the check just before the listen
  ;; call stands between the condition and the bind (ADR 0007, criterion 35).
  (multiple-value-bind (world profile application listener)
      (fk-listened-setup :scripts (fk-one-service-scripts
                                   "gamma" :health (fk-terminal-report "alpha")))
    (declare (ignore profile))
    (is eq :stopped (start-application! application))
    (fk-check-terminal-startup world application)
    (is = 0 (fk-listener-binds listener))
    (is = 0 (fk-listener-stops listener))
    (is eq nil (fk-gate-open? application))))

(defun fk-race-fixture-starts? ()
  "True when the application of the race below starts with nothing reported."
  (multiple-value-bind (world profile application) (fk-setup :names '("alpha"))
    (declare (ignore world profile))
    (prog1 (eq :running (start-application! application))
      (stop-application! application))))

(define-test coordinator-a-terminal-condition-racing-app-04-is-app-17-or-app-10-never-both
  (let ((startup-won 0)
        (running-won 0))
    ;; A start that is refused never signals the gate, and each round would
    ;; wait out its reporter's 10 seconds: ask once first.
    (dotimes (round (if (true (fk-race-fixture-starts?)) 200 0))
      (let ((gate (sb-thread:make-semaphore)))
        (multiple-value-bind (world profile application)
            (fk-setup :names '("alpha") :scripts (fk-one-service-scripts
                                                  "alpha" :health (list :signal gate)))
          (declare (ignore profile))
          (let* ((reporter (sb-thread:make-thread
                            (lambda ()
                              (sb-thread:wait-on-semaphore gate :timeout 10)
                              (fk-report! world "alpha" :worker-terminal "w" t))
                            :name "test reporter"))
                 (result (start-application! application)))
            (is eq nil (fk-join reporter))
            (ecase result
              (:stopped
               (incf startup-won)
               (is equal '("APP-01" "APP-02" "APP-03" "APP-17" "APP-07" "APP-14")
                   (application-rows application) "round ~D" round)
               (is = 1 (application-exit-status application)))
              ;; The report can land before the start returns or after it:
              ;; the start answers :DRAINING or :RUNNING (FL-APP-10).
              ((:running :draining)
               (incf running-won)
               (is eq :draining (application-state application) "round ~D" round)
               (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-10")
                   (application-rows application) "round ~D" round)
               (stop-application! application)
               (is = 1 (application-exit-status application))))
            (is = 1 (count-if (lambda (row) (member row '("APP-10" "APP-17") :test #'string=))
                              (application-rows application)))
            (true (fk-handles-released-once? world))))))
    (is = 200 (+ startup-won running-won))))

;;; A critical terminal condition while tearing down (APP-18) and after (APP-19)

(define-test coordinator-a-critical-terminal-condition-in-teardown-is-app-18
  (dolist (operation '(:drain :stop))
    (multiple-value-bind (world profile application)
        (fk-setup :scripts (fk-one-service-scripts "beta" operation (fk-terminal-report "alpha")))
      (declare (ignore profile))
      (start-application! application)
      (is eq :stopped (stop-application! application))
      (is equal '() (fk-world-report-errors world))
      (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-09" "APP-11" "APP-18" "APP-14")
          (application-rows application) "~(~A~)" operation)
      (is = 1 (application-exit-status application))
      (let ((report (application-final-report application)))
        (is equal (list (cons "alpha" +fk-worker-reason+)) (final-report-failures report))
        (true (final-report-complete? report)))
      (is equal (mapcar (lambda (name) (cons name (append +fk-clean-rows+ +fk-stop-rows+)))
                        +fk-names+)
          (fk-rows-by-name application))
      (true (fk-handles-released-once? world)))))

(define-test coordinator-a-critical-terminal-condition-in-a-cleanup-is-app-18
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (list (cons "beta" '(:start :error))
                               (cons "gamma" (list :drain (fk-terminal-report "alpha")))))
    (declare (ignore profile))
    (is eq :stopped (start-application! application))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-05" "APP-07" "APP-18" "APP-14")
        (application-rows application))
    (is equal '(("beta" . "start_failed") ("alpha" . "worker_restart_budget_exhausted"))
        (final-report-failures (application-final-report application)))
    (is = 1 (application-exit-status application))
    (true (fk-handles-released-once? world))))

(define-test coordinator-a-critical-terminal-condition-after-stopped-is-app-19-and-changes-nothing
  (dolist (scripts (list '() (fk-one-service-scripts "beta" :drain :error)))
    (multiple-value-bind (world profile application) (fk-setup :scripts scripts)
      (declare (ignore profile))
      (start-application! application)
      (stop-application! application)
      (let* ((before (application-final-report application))
             (failures (copy-tree (final-report-failures before)))
             (exit (application-exit-status application))
             (rows (application-rows application))
             (service-rows (fk-rows-by-name application)))
        (is eq nil (fk-report! world "alpha" :worker-terminal "w" t))
        (is equal (append rows '("APP-19")) (application-rows application))
        (let ((after (application-final-report application)))
          (is equal failures (final-report-failures after))
          (is eq (final-report-complete? before) (final-report-complete? after))
          (is equal (final-report-aborts before) (final-report-aborts after))
          (is equal (final-report-unreleased before) (final-report-unreleased after)))
        (is = exit (application-exit-status application))
        (is equal service-rows (fk-rows-by-name application))
        (is eq :stopped (application-state application))))))

;;; Many threads

(define-test coordinator-worker-failures-reported-from-eight-threads-are-all-recorded
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (let* ((go (sb-thread:make-semaphore))
           (threads (mapcar (lambda (index)
                              (sb-thread:make-thread
                               (lambda ()
                                 (sb-thread:wait-on-semaphore go :timeout 10)
                                 (dotimes (count 200)
                                   (fk-report! world "alpha" :worker-failure "w" nil))
                                 index)
                               :name "test failure reporter"))
                            (alexandria:iota 8))))
      (sb-thread:signal-semaphore go 8)
      (is equal (alexandria:iota 8) (mapcar #'fk-join threads)))
    (is = 1600 (fk-world-report-calls world))
    (is equal '() (fk-world-report-errors world))
    (let ((rows (fk-service-rows application "alpha")))
      (is = 1605 (length rows))
      (is = 1600 (count "SVC-08" rows :test #'string=))
      (is equal +fk-clean-rows+ (subseq rows 0 5)))
    (is eq :running (service-runtime-state (fk-entry application "alpha")))
    (stop-application! application)))

(define-test coordinator-failures-reported-while-the-coordinator-works-are-all-recorded
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (let* ((go (sb-thread:make-semaphore))
           (threads (mapcar (lambda (index)
                              (sb-thread:make-thread
                               (lambda ()
                                 (sb-thread:wait-on-semaphore go :timeout 10)
                                 (dotimes (count 500)
                                   (fk-report! world (nth (mod (+ index count) 3) +fk-names+)
                                               :worker-failure "w" nil))
                                 index)
                               :name "test failure reporter"))
                            (alexandria:iota 4))))
      (sb-thread:signal-semaphore go 4)
      ;; the coordinator tears down while they report
      (stop-application! application)
      (mapc #'fk-join threads))
    (is = 2000 (fk-world-report-calls world))
    (is equal '() (fk-world-report-errors world))
    (is = (+ (* 3 8) 2000)
        (reduce #'+ (mapcar (lambda (entry) (length (service-runtime-rows entry)))
                            (application-services application))))))

(define-test coordinator-a-step-aborted-while-a-terminal-condition-is-pending-is-app-17
  ;; the abort comes from the step (OPERATION-ABORTED), not from a check
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts
                          "beta" :start (list :all (fk-terminal-report "alpha") :request-stop)))
    (declare (ignore profile))
    (is eq :stopped (start-application! application))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-17" "APP-07" "APP-14") (application-rows application))
    (is = 1 (application-exit-status application))
    (let ((report (application-final-report application)))
      (is equal (list (cons "alpha" +fk-worker-reason+)) (final-report-failures report))
      (is equal '("beta") (final-report-aborts report)))
    (true (fk-handles-released-once? world))))

;;; After the review of 2026-12-22

(define-test coordinator-a-terminal-condition-ends-the-step-in-progress-at-its-next-check
  ;; The step's context answers the condition as it answers a request, so a
  ;; long start does not run on to the startup deadline.
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts
                          "beta" :start (list :all (fk-terminal-report "alpha") :check)))
    (declare (ignore profile))
    (is eq :stopped (start-application! application))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-17" "APP-07" "APP-14") (application-rows application))
    (false (fk-stop-requested? application))
    (is = 1 (application-exit-status application))
    (let ((report (application-final-report application)))
      (is equal (list (cons "alpha" +fk-worker-reason+)) (final-report-failures report))
      (is equal '("beta") (final-report-aborts report)))
    (true (fk-handles-released-once? world))))

(define-test coordinator-a-step-that-fails-while-a-terminal-condition-is-pending-is-app-17
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts
                          "beta" :start (list :all (fk-terminal-report "alpha") :error)))
    (declare (ignore profile))
    (is eq :stopped (start-application! application))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-17" "APP-07" "APP-14") (application-rows application))
    (is = 0 (fk-count "APP-05" application))
    (is = 1 (application-exit-status application))
    (true (member (cons "alpha" +fk-worker-reason+)
                  (final-report-failures (application-final-report application))
                  :test #'equal))
    (true (fk-handles-released-once? world))))

(define-test coordinator-app-10-sets-the-shutdown-deadline
  ;; ADR 0007: the deadline is set once, by the first transition that enters
  ;; :draining. A stop that comes after it has passed releases nothing.
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (is eq nil (fk-report! world "beta" :worker-terminal "w" t))
    (fk-advance! world)
    (is eq :stopped (stop-application! application))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-10" "APP-11" "APP-15")
        (application-rows application))
    (true (member '("application" . "shutdown_deadline_exceeded")
                  (final-report-failures (application-final-report application))
                  :test #'equal))
    (is = 1 (application-exit-status application))))


;;; Work package 10: the listener, the gate, the route table and the drain

(defun fk-gate (application)
  "The admission gate of APPLICATION, or NIL."
  (konbini.app::application-runtime-gate application))

(defun fk-gate-open? (application)
  "True when the gate of APPLICATION exists and is open."
  (let ((gate (fk-gate application)))
    (and gate (admission-gate-open? gate))))

(defun fk-stages (function)
  "The operation stages of one handler: FUNCTION, called with the request, answers
the response."
  (konbini.lib.http:make-operation-stages
   :handler (lambda (context request input)
              (declare (ignore context input))
              (funcall function request))))

(defun fk-x-provider (world name &optional (log? t))
  "A handler factory for the service NAME: GET /x answers 200 with NAME as its
body. It notes its call in WORLD, and in the event log when LOG?."
  (lambda (service context)
    (declare (ignore context))
    (when log? (fk-log! world name :routes))
    (sb-ext:atomic-push (cons name service) (fk-world-routed world))
    (fk-stages (lambda (request)
                 (declare (ignore request))
                 (list 200 '() name)))))

(defun fk-all-providers (world)
  "Handler factories for every service of the standard chain."
  (mapcar (lambda (name) (cons name (fk-x-provider world name))) +fk-names+))

(defun fk-listened-setup (&rest arguments &key (listener (make-fk-listener))
                                            (providers nil providers?) &allow-other-keys)
  "FK-SETUP with the fake LISTENER as the listen function and the event
recorder as the event function; the listener is the fourth value."
  (let ((rest (alexandria:remove-from-plist arguments :listener :providers)))
    (let ((world-cell (list nil)))
      (multiple-value-bind (world profile application)
          (apply #'fk-setup
                 :listen-function (fk-listen-function listener)
                 :on-event (lambda (&rest event)
                             (apply (fk-recording-on-event (car world-cell)) event))
                 :providers (if providers? providers (lambda (world) (fk-all-providers world)))
                 rest)
        (setf (car world-cell) world
              (fk-listener-world listener) world)
        (values world profile application listener)))))

(defun fk-teardown-events (names)
  "The drain, stop and release events of the services NAMES, newest first."
  (mapcan (lambda (name)
            (list (list name :drain) (list name :stop)
                  (list name :release-worker) (list name :release-pool)))
          (reverse names)))

;;; Step 6: the route table

(define-test coordinator-a-service-without-a-provider-has-no-routes
  (multiple-value-bind (world profile application)
      (fk-listened-setup :providers (lambda (world) (list (cons "beta" (fk-x-provider world "beta")))))
    (declare (ignore profile world))
    (is eq :running (start-application! application))
    (is = 200 (first (handle-request! application :get "/api/v1/beta/x")))
    (is = 404 (first (handle-request! application :get "/api/v1/alpha/x")))
    (stop-application! application)))

;;; Step 6: the handler factories

(defun fk-check-routes-invalid (factory)
  "Start an application whose service beta has the handler FACTORY and check
the failure: routes_invalid against beta, after construction, with nothing bound."
  (multiple-value-bind (world profile application listener)
      (fk-listened-setup :providers (lambda (world)
                                      (list (cons "alpha" (fk-x-provider world "alpha"))
                                            (cons "beta" factory))))
    (declare (ignore profile))
    (is eq :stopped (start-application! application))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-05" "APP-07" "APP-14")
        (application-rows application))
    (is equal '(("beta" . "routes_invalid"))
        (final-report-failures (application-final-report application)))
    (is = 1 (application-exit-status application))
    (is = 0 (fk-listener-binds listener))
    (is eq nil (fk-gate-open? application))
    (is equal (append (fk-clean-startup-events +fk-names+) '(("alpha" :routes))
                      (fk-teardown-events +fk-names+))
        (fk-events world))
    (true (fk-handles-released-once? world))
    (is equal '(:error "startup_refused")
        (subseq (first (fk-reported world)) 0 2))))

(define-test coordinator-a-factory-that-signals-fails-the-start-with-routes-invalid
  "ADR 0003, \"Provider route validation\": a handler factory's error ends the
start with routes_invalid against its service."
  (fk-check-routes-invalid (lambda (service context)
                             (declare (ignore service context))
                             (error 'fk-error))))

(define-test coordinator-a-factory-that-answers-no-operation-stages-fails-the-start
  (dolist (answer (list nil :stages '(1 2) "stages" #'identity))
    (fk-check-routes-invalid (let ((answer answer))
                               (lambda (service context)
                                 (declare (ignore service context))
                                 answer)))))

(define-test coordinator-stages-that-differ-from-the-manifest-about-a-budget-fail-the-start
  ;; the manifest declares none, so the document promises no 429 for it
  (flet ((pass (&rest arguments) (declare (ignore arguments)) (values :pass nil)))
    (fk-check-routes-invalid (lambda (service context)
                               (declare (ignore service context))
                               (konbini.lib.http:make-operation-stages
                                :budget-admission #'pass :budget-release #'pass
                                :handler #'pass)))))

(define-test coordinator-route-factories-run-after-the-health-reports-in-construction-order
  "ADR 0007, startup step 6: each factory is called once, in construction
order, with its service's value and a context holding the URL builder."
  (let ((contexts '()))
    (multiple-value-bind (world profile application)
        (fk-listened-setup
         :providers (lambda (world)
                      (mapcar (lambda (name)
                                (let ((inner (fk-x-provider world name)))
                                  (cons name (lambda (service context)
                                               (push (cons name context) contexts)
                                               (funcall inner service context)))))
                              +fk-names+)))
      (declare (ignore profile))
      (is eq :running (start-application! application))
      (is equal (append (fk-clean-startup-events +fk-names+)
                        (mapcar (lambda (name) (list name :routes)) +fk-names+))
          (fk-events world))
      (is equal +fk-names+ (mapcar #'car (reverse contexts)) "each, once, in order")
      (dolist (name +fk-names+)
        (is eq (service-runtime-service (fk-entry application name))
            (cdr (assoc name (fk-world-routed world) :test #'string=)))
        (let ((context (cdr (assoc name contexts :test #'string=))))
          (is equal '(:cursor-key :url-builder :wall-clock)
              (sort (mapcar #'car (alexandria:plist-alist context)) #'string<))
          (is equal (format nil "/api/v1/~A/items/7" name)
              (funcall (getf context :url-builder) "/items/7"))))
      (stop-application! application))))

(define-test coordinator-the-url-builder-puts-the-configured-mount-in-front
  "ADR 0003, \"Provider route validation\": the application supplies a
capability URL builder; the path it answers follows the configured mount."
  (let ((builder nil))
    (multiple-value-bind (world profile application)
        (fk-listened-setup
         :pairs '(("application.capability.beta.mount" . "/api/v1/archives"))
         :providers (lambda (world)
                      (list (cons "beta" (let ((inner (fk-x-provider world "beta")))
                                           (lambda (service context)
                                             (setf builder (getf context :url-builder))
                                             (funcall inner service context)))))))
      (declare (ignore world profile))
      (is eq :running (start-application! application))
      (is equal "/api/v1/archives/items/7" (funcall builder "/items/7"))
      (dolist (bad (list "items" "" "/" "/items/" "/a//b" nil :items 7))
        (fail (funcall builder bad) type-error))
      (stop-application! application))))

;;; Step 2: the mounts and the manifests

(defun fk-check-start-refused (world application listener component reason)
  "Check that the start of APPLICATION ended as APP-05 with REASON against
COMPONENT, after the locks and before any construction."
  (is eq :stopped (application-state application))
  (is equal '("APP-05" "APP-07" "APP-14") (application-rows application))
  (is equal (list (cons component reason))
      (final-report-failures (application-final-report application)))
  (is equal '() (fk-world-constructions world) "no constructor was called")
  (is equal '() (fk-world-constructor-calls world))
  (is equal '() (application-services application))
  (is = 0 (count :construct (fk-events world) :key #'second))
  (is = 0 (count :routes (fk-events world) :key #'second) "no factory was called")
  (is = 0 (fk-listener-binds listener))
  (is eq nil (fk-gate-open? application))
  (is = 1 (application-exit-status application)))

(defun fk-field (fields name)
  "The value of NAME, a string, in FIELDS, a property list of string names."
  (second (member name fields :test #'equal)))

(defun fk-refusal-event (world)
  "The \"startup_refused\" event of WORLD, as a property list of its fields, or NIL."
  (let ((event (find "startup_refused" (fk-reported world) :key #'second :test #'string=)))
    (and event (cddr event))))

(defun fk-text-in-reports? (world application text)
  "True when TEXT is in an event WORLD kept or in the final report of APPLICATION."
  (or (some (lambda (event) (search text (format nil "~S" event))) (fk-reported world))
      (search text (format nil "~S" (final-report-failures (application-final-report
                                                            application))))))

(define-test coordinator-two-capabilities-at-one-path-call-no-constructor
  "WP11's starting test. ADR 0007 AC 2 (a route-mount collision prevents
public request admission and calls no constructor) and ADR 0001 EV 13: the
mounts are validated before any service is constructed."
  (multiple-value-bind (world profile application listener)
      (fk-listened-setup :pairs '(("application.capability.alpha.mount" . "/api/v1/shared")
                                  ("application.capability.beta.mount" . "/api/v1/shared")))
    (declare (ignore profile))
    (is eq :stopped (start-application! application))
    (fk-check-start-refused world application listener "application" "mounts_invalid")
    (let ((fields (fk-refusal-event world)))
      (is equal "mounts_invalid" (fk-field fields "reason"))
      (is equal "application" (fk-field fields "component"))
      (is eq nil (member "key" fields :test #'equal) "two capabilities: no one key"))
    (false (fk-text-in-reports? world application "shared"))))

(define-test coordinator-each-mount-rule-the-configuration-can-break-fails-the-start
  "ADR 0003, \"Mount validation\", rules 1 to 6, through configuration: each
bad mount ends the start as mounts_invalid against the service that owns the
capability, and neither the log nor the report holds the mount's text."
  (dolist (mount '("/api/v1" "/api/v1/" "/api/v1/zq/" "/Api/v1/zq" "/api/V1/zq" "/api/v1/ZQ"
                   "/api/v2/zq" "/zq" "/health" "/health/ready" "api/v1/zq" "/api/v1/zq?x"
                   "/api/v1/zq#x"
                   "/api/v1/zq%2Fx" "/api/v1/zq\\x" "/api/v1/{zq}" "/api/v1/zq:x" "/api/v1/zq*"
                   "/api/v1//zq" "/api/v1/./zq" "/api/v1/../zq" "/api/v1/-zq" "/api/v1/zq_x"
                   "/api/v1/zq x"))
    (multiple-value-bind (world profile application listener)
        (fk-listened-setup :pairs (list (cons "application.capability.beta.mount" mount)))
      (declare (ignore profile))
      (is eq :stopped (start-application! application) "~S" mount)
      (fk-check-start-refused world application listener "beta" "mounts_invalid")
      (is equal "beta" (fk-field (fk-refusal-event world) "component") "~S" mount)
      (is equal "application.capability.beta.mount"
          (fk-field (fk-refusal-event world) "key") "~S: the key, never the value" mount)
      (false (fk-text-in-reports? world application mount) "~S" mount))))

(define-test coordinator-mounts-that-are-equal-or-overlap-fail-the-start
  "ADR 0003, rules 7 and 8: equal mounts, and a mount below another, end the
start before any construction, against the application."
  (dolist (pairs '((("application.capability.alpha.mount" . "/api/v1/zq")
                    ("application.capability.beta.mount" . "/api/v1/zq"))
                   (("application.capability.alpha.mount" . "/api/v1/zq")
                    ("application.capability.beta.mount" . "/api/v1/zq/deep"))
                   (("application.capability.alpha.mount" . "/api/v1/zq/deep")
                    ("application.capability.gamma.mount" . "/api/v1/zq"))))
    (multiple-value-bind (world profile application listener) (fk-listened-setup :pairs pairs)
      (declare (ignore profile))
      (is eq :stopped (start-application! application) "~S" pairs)
      (fk-check-start-refused world application listener "application" "mounts_invalid")
      (false (fk-text-in-reports? world application "zq")))))

(define-test coordinator-mounts-that-differ-by-whole-segments-start
  (multiple-value-bind (world profile application)
      (fk-listened-setup :pairs '(("application.capability.alpha.mount" . "/api/v1/arch")
                                  ("application.capability.beta.mount" . "/api/v1/archives")))
    (declare (ignore world profile))
    (is eq :running (start-application! application))
    (stop-application! application)))

(defun fk-manifest-of (&rest operations)
  "A function of no argument answering a manifest of OPERATIONS, property lists
of the keys of an operation."
  (lambda () (list :operations operations)))

(defun fk-operation (name template &rest overrides)
  "The data of one valid GET operation of the fake NAME at TEMPLATE, with the keys
OVERRIDES replaced; its factory is that of NAME. When OVERRIDES asks for
authentication and gives no policy, the policy is the plainest one."
  (let ((plist (list :method :get :template template
                     :operation-id (format nil "~A.op~A" name
                                           (remove-if-not #'alphanumericp template))
                     :kind :non-json :policy :public :contract "fake.x"
                     :request '(:authentication :none)
                     :handler-factory (lambda (service context)
                                        (declare (ignore service context))
                                        (fk-stages (lambda (request)
                                                     (declare (ignore request))
                                                     (list 200 '() name)))))))
    (when (eq :required (getf (getf overrides :request) :authentication))
      (setf (getf plist :policy) '(:authentication)))
    (alexandria:doplist (key value overrides plist)
      (setf (getf plist key) value))))

(defun fk-check-manifest-refused (name manifest)
  "Start an application whose capability NAME has the MANIFEST function and
check that it ends as routes_invalid against NAME with nothing constructed."
  (multiple-value-bind (world profile application listener)
      (fk-listened-setup :manifests (list (cons name manifest)) :providers nil)
    (declare (ignore profile))
    (is eq :stopped (start-application! application))
    (fk-check-start-refused world application listener name "routes_invalid")
    (is equal name (fk-field (fk-refusal-event world) "component")
        "~A" (fk-field (fk-refusal-event world) "report"))
    (false (fk-text-in-reports? world application "/api/v1") "no mount text")
    (fk-refusal-event world)))

(define-test coordinator-a-manifest-that-is-invalid-fails-the-start-with-routes-invalid
  "ADR 0003, \"Provider route validation\": a manifest the library refuses ends
the start before any construction, against the service that owns the capability."
  (dolist (manifest
           (list (lambda () :junk)
                 (lambda () '(:operations :junk))
                 (lambda () (list :operations (list (list :method :get))))
                 (lambda () (list :operations (list (fk-operation "beta" "/x" :method :options))))
                 (lambda () (list :operations (list (fk-operation "beta" "/X"))))
                 (lambda () (list :operations (list (fk-operation "beta" "/x" :policy nil))))
                 (lambda () (list :operations (list (fk-operation "beta" "/x"
                                                                  :handler-factory :no))))
                 (lambda () (error 'fk-error))))
    (fk-check-manifest-refused "beta" manifest)))

(define-test coordinator-a-manifest-that-does-not-compose-fails-the-start
  "ADR 0003, \"Route composition and collision detection\": operations the
library refuses to compose end the start as routes_invalid; the report names
the operation and never the mount."
  (dolist (operations
           (list (list (fk-operation "beta" "/x") (fk-operation "beta" "/x"))
                 (list (fk-operation "beta" "/x")
                       (fk-operation "beta" "/y" :operation-id "beta.opx"))
                 (list (fk-operation "beta" "/x" :operation-id "gamma.x"))
                 (list (fk-operation "beta" "/items/{item_id}")
                       (fk-operation "beta" "/items/{id}" :operation-id "beta.other"))))
    (let ((fields (fk-check-manifest-refused "beta" (lambda () (list :operations operations)))))
      (true (search "operations" (fk-field fields "report"))))))

(define-test coordinator-the-report-of-a-refusal-names-the-capability-and-the-reason
  (multiple-value-bind (world profile application)
      (fk-listened-setup :pairs '(("application.capability.beta.mount" . "/api/v1/zq/")))
    (declare (ignore profile))
    (start-application! application)
    (let ((report (fk-field (fk-refusal-event world) "report")))
      (true (search "beta" report))
      (true (search "trailing-slash" report))
      (false (search "zq" report)))))

(define-test coordinator-a-disabled-capability-is-not-mounted-and-answers-404
  "ADR 0003, \"Disabled and absent capabilities\" and EV 8: a disabled
capability registers no route and answers the ordinary 404; its factory is
never called and its mount is not validated."
  (multiple-value-bind (world profile application)
      (fk-listened-setup :pairs '(("application.service.gamma.enabled" . "false")))
    (declare (ignore profile))
    (is eq :running (start-application! application))
    (is equal '("alpha" "beta") (reverse (mapcar #'car (fk-world-routed world))))
    (is = 0 (count '("gamma" :routes) (fk-events world) :test #'equal))
    (is equal '(404 "not_found")
        (dp-summary (handle-request! application :get "/api/v1/gamma/x")))
    (is equal (dp-summary (handle-request! application :get "/api/v1/nowhere/x"))
        (dp-summary (handle-request! application :get "/api/v1/gamma/x"))
        "the answer is that of any unknown path")
    (stop-application! application)))

(define-test coordinator-the-mount-of-a-disabled-capability-is-not-configurable
  "ADR 0009, \"Ownership and applicability\": a disabled capability rejects
its owned configuration."
  (multiple-value-bind (world profile) (fk-setup)
    (declare (ignore world))
    (fail (st-assemble-profile-configuration
           profile
           :reader (lambda ()
                     (list (cons "KONBINI_ALPHA_DATABASE_PATH" "/data/a.db")
                           (cons "KONBINI_BETA_DATABASE_PATH" "/data/b.db")
                           (cons "KONBINI_GAMMA_DATABASE_PATH" "/data/g.db")
                           (cons "KONBINI_APPLICATION_SERVICE_GAMMA_ENABLED" "false")
                           (cons "KONBINI_APPLICATION_CAPABILITY_GAMMA_MOUNT" "/api/v1/g"))))
          'konbini.lib.config:invalid-configuration)))

(define-test coordinator-a-configured-mount-moves-the-routes-and-leaves-no-alias
  "ADR 0003 AC 3 and AC 4 and ADR 0002 AC 12: a mount is application
configuration, independent of the service and package names; a capability has
one canonical mount, and the default and the service's name are not aliases."
  (multiple-value-bind (world profile application)
      (fk-listened-setup :pairs '(("application.capability.beta.mount" . "/api/v1/archives")))
    (declare (ignore world profile))
    (is eq :running (start-application! application))
    (is = 200 (first (handle-request! application :get "/api/v1/archives/x")))
    (is equal "beta" (third (handle-request! application :get "/api/v1/archives/x")))
    (is = 404 (first (handle-request! application :get "/api/v1/beta/x")) "no alias: the default")
    (is = 404 (first (handle-request! application :get "/api/beta/x")) "no alias: the service")
    (is = 404 (first (handle-request! application :get "/api/v1/archives")))
    (is = 200 (first (handle-request! application :get "/api/v1/alpha/x")) "others stay")
    (stop-application! application)))

(define-test coordinator-the-default-mount-applies-when-nothing-is-configured
  "ADR 0003 AC 1 and AC 2: the root is /api/v1 and a capability keeps its
profile's default mount when the configuration says nothing."
  (multiple-value-bind (world profile application) (fk-listened-setup)
    (declare (ignore world))
    (dolist (spec (profile-services profile))
      (dolist (capability (service-spec-capabilities spec))
        (true (eql 0 (search "/api/v1/" (capability-spec-default-mount capability))))))
    (is eq :running (start-application! application))
    (is = 200 (first (handle-request! application :get "/api/v1/alpha/x")))
    (stop-application! application)))

(define-test coordinator-a-method-the-path-does-not-have-is-405-with-allow
  "ADR 0003, \"Method errors and unknown paths\": a known path under another
method answers 405 with the methods that would be found."
  (multiple-value-bind (world profile application) (fk-listened-setup)
    (declare (ignore world profile))
    (is eq :running (start-application! application))
    (is equal '(405 "method_not_allowed")
        (dp-summary (handle-request! application :post "/api/v1/beta/x")))
    (is equal "GET, HEAD" (getf (second (handle-request! application :delete "/api/v1/beta/x"))
                                :allow))
    (stop-application! application)))

(define-test coordinator-a-head-request-is-the-get-without-a-body
  "ADR 0003: HEAD has the GET status and headers without a body."
  (let ((seen nil))
    (multiple-value-bind (world profile application)
        (fk-listened-setup
         :providers (lambda (world)
                      (declare (ignore world))
                      (list (cons "beta" (lambda (service context)
                                           (declare (ignore service context))
                                           (fk-stages (lambda (request)
                                                        (setf seen (getf request :method))
                                                        (list 200 '(:content-type "text/plain")
                                                              "body"))))))))
      (declare (ignore world profile))
      (is eq :running (start-application! application))
      (is equal '(200 (:content-type "text/plain") "")
          (dp-without-id (handle-request! application :head "/api/v1/beta/x")))
      (is eq :head seen)
      (is equal '(200 (:content-type "text/plain") "body")
          (dp-without-id (handle-request! application :get "/api/v1/beta/x")))
      (stop-application! application))))

(define-test coordinator-the-handler-gets-the-request-value-with-the-path-parameters
  "The request value is Phase 1's property list with :path-parameters, what
FIND-ROUTE answered."
  (let ((seen '()))
    (multiple-value-bind (world profile application)
        (fk-listened-setup
         :manifests
         (list (cons "beta"
                     (fk-manifest-of
                      (fk-operation "beta" "/items/{item_id}/parts/{part_id}"
                                    :operation-id "beta.part"
                                    :request '(:authentication :none :query ("q"))
                                    :handler-factory
                                    (lambda (service context)
                                      (declare (ignore service context))
                                      (fk-stages (lambda (request)
                                                   (push request seen)
                                                   (list 200 '() "part")))))
                      (fk-operation "beta" "/plain" :operation-id "beta.plain"
                                    :handler-factory
                                    (lambda (service context)
                                      (declare (ignore service context))
                                      (fk-stages (lambda (request)
                                                   (push request seen)
                                                   (list 200 '() "plain"))))))))
         :providers nil)
      (declare (ignore world profile))
      (is eq :running (start-application! application))
      (is = 200 (first (handle-request! application :get "/api/v1/beta/items/42/parts/p-7?q=1")))
      (let ((request (first seen)))
        (is equal '(:method :path :path-parameters :query :query-string :headers :request-id
                   :cancelled?)
            (serapeum:plist-keys request))
        (is eq :get (getf request :method))
        (is equal "/api/v1/beta/items/42/parts/p-7" (getf request :path))
        (is equal '(("q" . "1")) (getf request :query))
        (is equal '(("item_id" . "42") ("part_id" . "p-7")) (getf request :path-parameters))
        (is eq nil (funcall (getf request :cancelled?))))
      (handle-request! application :get "/api/v1/beta/plain")
      (is equal '() (getf (first seen) :path-parameters))
      (stop-application! application))))

;;; Step 6: the listener

(defun fk-check-bind-failure (listener)
  "Start an application that LISTENER makes fail; return the application."
  (multiple-value-bind (world profile application) (fk-listened-setup :listener listener)
    (declare (ignore profile))
    (is eq :stopped (start-application! application))
    (is = 1 (fk-listener-binds listener))
    (is = 0 (fk-listener-stops listener))
    (is eq nil (fk-gate-open? application))
    (true (fk-gate application) "the gate was made, and never opened")
    (is equal (append (fk-clean-startup-events +fk-names+)
                      (mapcar (lambda (name) (list name :routes)) +fk-names+)
                      (fk-teardown-events +fk-names+))
        (fk-events world))
    (true (fk-handles-released-once? world))
    (is equal '() (fk-reported world))
    application))

(define-test coordinator-a-bind-failure-is-app-05-and-every-service-is-torn-down
  (let* ((listener (make-fk-listener
                    :on-bind (lambda (listener)
                               (declare (ignore listener))
                               (error 'fk-error))))
         (application (fk-check-bind-failure listener)))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-05" "APP-07" "APP-14")
        (application-rows application))
    (is equal '(("application" . "listener_bind_failed"))
        (final-report-failures (application-final-report application)))
    (is equal '() (final-report-aborts (application-final-report application)))
    (true (final-report-complete? (application-final-report application)))
    (is = 1 (application-exit-status application))))

(define-test coordinator-a-listen-function-that-returns-nil-is-a-bind-failure
  (let ((application (fk-check-bind-failure (make-fk-listener :bind-result :nil))))
    (is equal '(("application" . "listener_bind_failed"))
        (final-report-failures (application-final-report application)))
    (is = 1 (application-exit-status application))))

(define-test coordinator-a-listen-function-that-returns-a-non-function-is-a-bind-failure
  (let ((application (fk-check-bind-failure (make-fk-listener :bind-result :junk))))
    (is equal '(("application" . "listener_bind_failed"))
        (final-report-failures (application-final-report application)))))

(define-test coordinator-an-aborted-listen-function-is-app-08-with-no-abort-listed
  (let* ((listener (make-fk-listener
                    :on-bind (lambda (listener)
                               (declare (ignore listener))
                               (error 'konbini.lib.lifecycle:operation-aborted))))
         (application (fk-check-bind-failure listener)))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-08" "APP-14") (application-rows application))
    (is equal '() (final-report-failures (application-final-report application)))
    (is equal '() (final-report-aborts (application-final-report application)))
    (is = 0 (application-exit-status application))))

(define-test coordinator-a-listen-function-that-finds-the-deadline-is-app-06
  (let* ((listener (make-fk-listener
                    :on-bind (lambda (listener)
                               (declare (ignore listener))
                               (error 'konbini.lib.lifecycle:operation-deadline-exceeded))))
         (application (fk-check-bind-failure listener)))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-06" "APP-07" "APP-14")
        (application-rows application))
    (is equal '(("application" . "startup_deadline_exceeded"))
        (final-report-failures (application-final-report application)))
    (is = 1 (application-exit-status application))))

(define-test coordinator-a-stop-request-made-while-the-listen-function-runs
  (let* ((cell (list nil))
         (listener (make-fk-listener
                    :on-bind (lambda (listener)
                               (declare (ignore listener))
                               (request-stop! (car cell))))))
    (multiple-value-bind (world profile application) (fk-listened-setup :listener listener)
      (declare (ignore profile))
      (setf (car cell) application)
      (is eq :stopped (start-application! application))
      (is equal '("APP-01" "APP-02" "APP-03" "APP-08" "APP-14") (application-rows application))
      (is = 1 (fk-listener-binds listener))
      (is = 1 (fk-listener-stops listener))
      (is eq nil (fk-gate-open? application))
      (is = 0 (application-exit-status application))
      (is equal '() (final-report-failures (application-final-report application)))
      (is equal '() (fk-reported world))
      (true (fk-handles-released-once? world))
      ;; the listener stopped before the first service was torn down
      (is = 1 (fk-listener-stops listener)))))

(define-test coordinator-the-listener-is-stopped-before-any-service-is-torn-down
  (let* ((cell (list nil))
         (listener (make-fk-listener
                    :on-stop (lambda (world) (count :drain (fk-events world) :key #'second))
                    :on-bind (lambda (listener)
                               (declare (ignore listener))
                               (request-stop! (car cell))))))
    (multiple-value-bind (world profile application) (fk-listened-setup :listener listener)
      (declare (ignore profile))
      (setf (car cell) application)
      (start-application! application)
      (is equal '(0) (fk-listener-stop-observations listener))
      (is = 3 (count :drain (fk-events world) :key #'second))))
  ;; and from :RUNNING, before the services are drained
  (multiple-value-bind (world profile application listener)
      (fk-listened-setup :listener (make-fk-listener
                                    :on-stop (lambda (world)
                                               (count :drain (fk-events world) :key #'second))))
    (declare (ignore profile))
    (start-application! application)
    (stop-application! application)
    (is equal '(0) (fk-listener-stop-observations listener))
    (is = 3 (count :drain (fk-events world) :key #'second))))

(define-test coordinator-a-request-before-the-listener-ends-the-start-without-a-bind
  (let* ((cell (list nil))
         (listener (make-fk-listener)))
    (multiple-value-bind (world profile application)
        (fk-listened-setup
         :listener listener
         :providers (lambda (world)
                      (list (cons "beta" (lambda (service context)
                                           (declare (ignore service context))
                                           (request-stop! (car cell))
                                           (fk-log! world "beta" :routes)
                                           (fk-stages #'identity))))))
      (declare (ignore profile))
      (setf (car cell) application)
      (is eq :stopped (start-application! application))
      (is equal '("APP-01" "APP-02" "APP-03" "APP-08" "APP-14") (application-rows application))
      (is = 0 (fk-listener-binds listener))
      (is = 0 (fk-listener-stops listener))
      (is eq nil (fk-gate-open? application))
      (is = 0 (application-exit-status application))
      (true (fk-handles-released-once? world)))))

(define-test coordinator-a-deadline-found-after-the-bind-stops-the-listener
  (let* ((cell (list nil))
         (listener (make-fk-listener
                    :on-bind (lambda (listener)
                               (declare (ignore listener))
                               (fk-advance! (car cell))))))
    (multiple-value-bind (world profile application) (fk-listened-setup :listener listener)
      (declare (ignore profile))
      (setf (car cell) world)
      (is eq :stopped (start-application! application))
      (is equal '("APP-01" "APP-02" "APP-03" "APP-06" "APP-07" "APP-14")
          (application-rows application))
      (is equal '(("application" . "startup_deadline_exceeded"))
          (final-report-failures (application-final-report application)))
      (is = 1 (fk-listener-stops listener))
      (is eq nil (fk-gate-open? application))
      (is equal '() (fk-reported world)))))

(define-test coordinator-the-listen-function-gets-the-settings-and-the-startup-context
  (multiple-value-bind (world profile application listener)
      (fk-listened-setup
       :pairs '(("application.listener.address" . "127.0.0.1")
                ("application.listener.port" . "5123")
                ("application.listener.max-threads" . "20")
                ("application.listener.io-timeout-seconds" . "7")
                ("application.startup.deadline-ms" . "45000")))
    (declare (ignore world profile))
    (is eq :running (start-application! application))
    (is equal '(:address "127.0.0.1" :port 5123 :max-threads 20 :io-timeout-seconds 7)
        (fk-listener-settings listener))
    (let ((context (fk-listener-context listener)))
      (is = 45000 (operation-context-deadline-ms context))
      (is eq nil (funcall (operation-context-stop-requested? context)))
      (request-stop! application)
      (is eq t (and (funcall (operation-context-stop-requested? context)) t)))
    (stop-application! application)))

(define-test coordinator-began-ms-moves-the-startup-deadline
  (multiple-value-bind (world profile application listener) (fk-listened-setup)
    (declare (ignore world profile))
    (is eq :running (start-application! application :began-ms 5000))
    (is = 65000 (operation-context-deadline-ms (fk-listener-context listener)))
    (stop-application! application))
  ;; a start that began long ago is found late at the first check
  (multiple-value-bind (world profile application listener) (fk-listened-setup)
    (declare (ignore profile))
    (setf (fk-world-now world) 100000)
    (is eq :stopped (start-application! application :began-ms 0))
    ;; the deadline is found before APP-01: the table has APP-06 from :NEW
    (is equal '("APP-06" "APP-07" "APP-14") (application-rows application))
    (is = 0 (fk-listener-binds listener)))
  (multiple-value-bind (world profile application) (fk-listened-setup)
    (declare (ignore world profile))
    (fail (start-application! application :began-ms "now") type-error)))

(define-test coordinator-the-handler-answers-while-the-application-starts
  (let* ((cell (list nil))
         (answers '())
         (listener (make-fk-listener
                    :on-bind (lambda (listener)
                               (let ((handler (fk-listener-handler listener)))
                                 (push (list (application-state (car cell))
                                             (funcall handler (fk-arrival "/health"))
                                             (funcall handler (fk-arrival "/health/ready"))
                                             (funcall handler (fk-arrival "/api/v1/beta/x")))
                                       answers))))))
    (multiple-value-bind (world profile application) (fk-listened-setup :listener listener)
      (declare (ignore world profile))
      (setf (car cell) application)
      (is eq :running (start-application! application))
      (destructuring-bind (state health ready api) (first answers)
        (is eq :starting state)
        (is = 200 (first health))
        (is equal "{\"status\":\"live\"}" (third health))
        (is = 503 (first ready))
        (is = 503 (first api))
        (is equal "1" (getf (second api) :retry-after)))
      (is = 0 (application-in-flight application))
      ;; and when it runs, through the same handler
      (let ((handler (fk-listener-handler listener)))
        (is = 200 (first (funcall handler (fk-arrival "/health/ready"))))
        (is = 200 (first (funcall handler (fk-arrival "/api/v1/beta/x"))))
        (is = 404 (first (funcall handler (fk-arrival "/api/v1/beta/zzz?q=1")))))
      (stop-application! application))))

(define-test coordinator-the-gate-is-closed-until-app-04-and-open-after
  (let* ((cell (list nil))
         (seen '())
         (listener (make-fk-listener
                    :on-bind (lambda (listener)
                               (declare (ignore listener))
                               (push (list (application-state (car cell))
                                           (fk-gate-open? (car cell))
                                           (and (fk-gate (car cell)) t))
                                     seen)))))
    (multiple-value-bind (world profile application) (fk-listened-setup :listener listener)
      (declare (ignore world profile))
      (setf (car cell) application)
      (is eq nil (fk-gate application))
      (start-application! application)
      (is equal '((:starting nil t)) seen)
      (true (fk-gate-open? application))
      (stop-application! application)
      (is eq nil (fk-gate-open? application)))))

(define-test coordinator-app-04-and-the-opening-of-the-gate-are-one-step
  ;; The starting thread is paused in the listen function; the test holds the
  ;; gate's own mutex, so the opening of the gate waits inside the step. No
  ;; reader of the rows may see APP-04 before the gate is open.
  (let* ((cell (list nil))
         (reached (sb-thread:make-semaphore))
         (proceed (sb-thread:make-semaphore))
         (listener (make-fk-listener
                    :on-bind (lambda (listener)
                               (declare (ignore listener))
                               (sb-thread:signal-semaphore reached)
                               (sb-thread:wait-on-semaphore proceed :timeout 10)))))
    (multiple-value-bind (world profile application) (fk-listened-setup :listener listener)
      (declare (ignore world profile))
      (setf (car cell) application)
      (let ((starter (dp-safe-thread (lambda () (start-application! application)) "starter")))
        (true (sb-thread:wait-on-semaphore reached :timeout 10))
        (let ((gate (fk-gate application)))
          (sb-thread:grab-mutex (konbini.app::%gate-mutex gate))
          (unwind-protect
               (progn
                 (sb-thread:signal-semaphore proceed)
                 (true (fk-wait-until (lambda () (eq :running (application-state application)))))
                 (let* ((probe (dp-safe-thread (lambda () (application-rows application)) "probe"))
                        (rows (sb-thread:join-thread probe :timeout 0.3 :default :timeout)))
                   (true (or (eq rows :timeout)
                             (not (member "APP-04" rows :test #'string=))
                             (konbini.app::%gate-open? gate))
                         "APP-04 was visible while the gate was closed")
                   (sb-thread:join-thread probe :timeout 0.1 :default nil)))
            (sb-thread:release-mutex (konbini.app::%gate-mutex gate))))
        (is eq :running (fk-join starter))
        (true (fk-gate-open? application))
        (stop-application! application)))))

(define-test coordinator-app-09-and-the-closing-of-the-gate-are-one-step
  (multiple-value-bind (world profile application) (fk-listened-setup)
    (declare (ignore world profile))
    (start-application! application)
    (let ((gate (fk-gate application)))
      (sb-thread:grab-mutex (konbini.app::%gate-mutex gate))
      (let ((stopper (dp-stop-thread application)))
        (unwind-protect
             (progn
               (true (fk-wait-until (lambda () (eq :draining (application-state application)))))
               (let* ((probe (dp-safe-thread (lambda () (application-rows application)) "probe"))
                      (rows (sb-thread:join-thread probe :timeout 0.3 :default :timeout)))
                 (true (or (eq rows :timeout)
                           (not (member "APP-09" rows :test #'string=))
                           (not (konbini.app::%gate-open? gate)))
                       "APP-09 was visible while the gate was open")))
          (sb-thread:release-mutex (konbini.app::%gate-mutex gate)))
        (is eq :stopped (fk-join stopper))
        (is eq nil (fk-gate-open? application))))))

(define-test coordinator-app-10-and-the-closing-of-the-gate-are-one-step
  (multiple-value-bind (world profile application) (fk-listened-setup)
    (declare (ignore profile))
    (start-application! application)
    (let ((gate (fk-gate application)))
      (is eq t (fk-gate-open? application))
      (sb-thread:grab-mutex (konbini.app::%gate-mutex gate))
      (let ((reporter (dp-safe-thread (lambda () (fk-report! world "beta" :worker-terminal "w" t))
                                      "reporter")))
        (unwind-protect
             (progn
               (true (fk-wait-until (lambda () (eq :draining (application-state application)))))
               (let* ((probe (dp-safe-thread (lambda () (application-rows application)) "probe"))
                      (rows (sb-thread:join-thread probe :timeout 0.3 :default :timeout)))
                 (true (or (eq rows :timeout)
                           (not (member "APP-10" rows :test #'string=))
                           (not (konbini.app::%gate-open? gate)))
                       "APP-10 was visible while the gate was open")))
          (sb-thread:release-mutex (konbini.app::%gate-mutex gate)))
        (is eq nil (fk-join reporter))
        (is eq nil (fk-gate-open? application))
        (stop-application! application)))))

;;; Shutdown and the listener (ADR 0007, AC 53)

(define-test coordinator-the-listener-is-stopped-once-with-the-shutdown-deadline
  (multiple-value-bind (world profile application listener) (fk-listened-setup)
    (declare (ignore profile))
    (fk-tick! world 100)
    (start-application! application)
    (is = 0 (fk-listener-stops listener))
    (is eq :stopped (stop-application! application))
    (is = 1 (fk-listener-stops listener))
    (is = 30100 (operation-context-deadline-ms (first (fk-listener-stop-contexts listener))))
    (let ((context (first (fk-listener-stop-contexts listener))))
      (is eq nil (funcall (operation-context-stop-requested? context))))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-09" "APP-11" "APP-14")
        (application-rows application))
    (is = 0 (application-exit-status application))
    ;; a second and third stop, and requests, call it no more
    (is eq :stopped (stop-application! application))
    (is eq :stopped (stop-application! application))
    (request-stop! application)
    (is = 1 (fk-listener-stops listener))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-09" "APP-11" "APP-14" "APP-16"
                "APP-16" "APP-16")
        (application-rows application))))

(define-test coordinator-a-request-during-the-teardown-does-not-stop-the-listener-again
  (let ((gate (sb-thread:make-semaphore)))
    (multiple-value-bind (world profile application listener)
        (fk-listened-setup :scripts (fk-one-service-scripts "beta" :drain (list :block gate)))
      (declare (ignore profile))
      (start-application! application)
      (let ((stopper (dp-stop-thread application)))
        (true (sb-thread:wait-on-semaphore (fk-world-entered world) :timeout 10))
        (is = 1 (fk-listener-stops listener))
        (request-stop! application)
        (sb-thread:signal-semaphore gate)
        (is eq :stopped (fk-join stopper)))
      (is = 1 (fk-listener-stops listener))
      (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-09" "APP-11" "APP-13" "APP-14")
          (application-rows application)))))

(defun fk-check-listener-stop-failure (answer)
  "Stop an application whose listener's stop function does ANSWER."
  (multiple-value-bind (world profile application listener)
      (fk-listened-setup :listener (make-fk-listener :stop-answer answer))
    (declare (ignore profile))
    (start-application! application)
    (is eq :stopped (stop-application! application))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-09" "APP-11" "APP-12" "APP-15")
        (application-rows application))
    (let ((report (application-final-report application)))
      (false (final-report-complete? report))
      (is equal '(("application" . "listener_stop_failed")
                  ("application" . "resources_still_held"))
          (final-report-failures report))
      (is equal '(("application" :listener)) (final-report-unreleased report)))
    (is = 1 (application-exit-status application))
    ;; the services were torn down all the same
    (is equal (append (fk-clean-startup-events +fk-names+)
                      (mapcar (lambda (name) (list name :routes)) +fk-names+)
                      (fk-teardown-events +fk-names+))
        (fk-events world))
    (true (fk-handles-released-once? world))
    (is equal '(:error "listener_stop_failed") (first (last (fk-reported world))))
    ;; never called again
    (stop-application! application)
    (request-stop! application)
    (is = 1 (fk-listener-stops listener))))

(define-test coordinator-a-listener-stop-that-answers-nil-is-recorded
  (fk-check-listener-stop-failure :nil))

(define-test coordinator-a-listener-stop-that-signals-is-recorded
  (fk-check-listener-stop-failure :error))

(define-test coordinator-a-failed-start-stops-a-listener-that-fails-to-stop
  (let* ((cell (list nil))
         (listener (make-fk-listener
                    :stop-answer :nil
                    :on-bind (lambda (listener)
                               (declare (ignore listener))
                               (request-stop! (car cell))))))
    (multiple-value-bind (world profile application) (fk-listened-setup :listener listener)
      (declare (ignore profile world))
      (setf (car cell) application)
      (is eq :stopped (start-application! application))
      (is equal '("APP-01" "APP-02" "APP-03" "APP-08" "APP-12" "APP-15")
          (application-rows application))
      (is equal '(("application" :listener))
          (final-report-unreleased (application-final-report application)))
      (is = 1 (application-exit-status application))
      (is = 1 (fk-listener-stops listener)))))

(define-test coordinator-the-final-report-lists-its-application-entry-fresh-each-time
  (multiple-value-bind (world profile application)
      (fk-listened-setup :listener (make-fk-listener :stop-answer :nil))
    (declare (ignore world profile))
    (start-application! application)
    (stop-application! application)
    (let ((first (final-report-unreleased (application-final-report application))))
      (setf (cdr (first first)) '(:changed))
      (is equal '(("application" :listener))
          (final-report-unreleased (application-final-report application))))))

(define-test coordinator-the-internal-listener-stop-calls-the-stop-function-at-most-once
  ;; %STOP-LISTENER! is what the shutdown and the cleanup of a start call. It
  ;; keeps its own count, so that no path of the coordinator can stop twice.
  (multiple-value-bind (world profile application listener) (fk-listened-setup)
    (declare (ignore world profile))
    (start-application! application)
    (is = 0 (fk-listener-stops listener))
    ;; the precondition of %STOP-LISTENER!: the shutdown deadline is set
    (konbini.app::%set-shutdown-deadline! application)
    (konbini.app::%stop-listener! application)
    (konbini.app::%stop-listener! application)
    (is = 1 (fk-listener-stops listener))
    (stop-application! application)
    (is = 1 (fk-listener-stops listener))))

;;; wait-for-stop-request!

(define-test coordinator-wait-for-stop-request-returns-at-once-when-the-request-is-set
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore world profile))
    (request-stop! application)
    (is eq :returned (fk-join (dp-safe-thread (lambda ()
                                                (wait-for-stop-request! application)
                                                :returned)
                                              "waiter")))
    (fail (wait-for-stop-request! :application) type-error)))

(defun fk-blocked-waiter (application)
  "A thread blocked in WAIT-FOR-STOP-REQUEST!, once it has had time to block."
  (let ((thread (dp-safe-thread (lambda ()
                                  (wait-for-stop-request! application)
                                  :woken)
                                "waiter")))
    (sleep 0.1)
    thread))

(define-test coordinator-wait-for-stop-request-is-woken-by-request-stop
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore world profile))
    (start-application! application)
    (let ((waiter (fk-blocked-waiter application)))
      (true (sb-thread:thread-alive-p waiter))
      (request-stop! application)
      (is eq :woken (fk-join waiter)))
    (stop-application! application)))

(define-test coordinator-wait-for-stop-request-is-woken-by-stop-application
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore world profile))
    (start-application! application)
    (let ((waiters (list (fk-blocked-waiter application) (fk-blocked-waiter application))))
      (true (every #'sb-thread:thread-alive-p waiters))
      (is eq :stopped (stop-application! application))
      (dolist (waiter waiters)
        (is eq :woken (fk-join waiter))))))

(define-test coordinator-wait-for-stop-request-is-woken-by-app-10
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (let ((waiter (fk-blocked-waiter application)))
      (true (sb-thread:thread-alive-p waiter))
      (fk-report! world "beta" :worker-terminal "w" t)
      (is eq :woken (fk-join waiter)))
    (stop-application! application)))

(define-test coordinator-wait-for-stop-request-is-not-woken-by-a-noncritical-terminal-condition
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (let ((waiter (fk-blocked-waiter application)))
      (fk-report! world "beta" :worker-terminal "w" nil)
      (fk-report! world "beta" :worker-failure "w" t)
      (sleep 0.1)
      (true (sb-thread:thread-alive-p waiter))
      (request-stop! application)
      (is eq :woken (fk-join waiter)))
    (stop-application! application)))

;;; Events

(define-test coordinator-application-running-is-reported-after-app-04
  (let* ((cell (list nil))
         (states '())
         (world-cell (list nil)))
    (multiple-value-bind (world profile application)
        (fk-setup :on-event (lambda (&rest event)
                              (push (list (application-state (car cell))
                                          (application-rows (car cell)))
                                    states)
                              (apply (fk-recording-on-event (car world-cell)) event)))
      (declare (ignore profile))
      (setf (car cell) application
            (car world-cell) world)
      (start-application! application)
      (is equal (list (list :info "application_running" "generation" (application-process-generation application))) (fk-reported world))
      (is equal '((:running ("APP-01" "APP-02" "APP-03" "APP-04"))) states)
      (stop-application! application))))

(define-test coordinator-shutdown-started-names-its-cause
  (multiple-value-bind (world profile application listener) (fk-listened-setup)
    (declare (ignore profile listener))
    (start-application! application)
    (stop-application! application)
    (stop-application! application)
    (is equal (list (list :info "application_running" "generation" (application-process-generation application)) '(:info "shutdown_started" "cause" "stop_request"))
        (fk-reported world)))
  (multiple-value-bind (world profile application) (fk-listened-setup)
    (declare (ignore profile))
    (start-application! application)
    (report-thread-failure! application)
    (stop-application! application)
    (is equal '(:info "shutdown_started" "cause" "thread_failed")
        (second (fk-reported world))))
  ;; the cause is what began the shutdown: a worker's condition, then a thread
  (multiple-value-bind (world profile application) (fk-listened-setup)
    (declare (ignore profile))
    (start-application! application)
    (fk-report! world "alpha" :worker-terminal "w" t)
    (report-thread-failure! application)
    (stop-application! application)
    (is equal '(:info "shutdown_started" "cause" "worker_terminal")
        (third (fk-reported world)))
    (true (member '("application" . "thread_failed")
                  (final-report-failures (application-final-report application))
                  :test #'equal)))
  (multiple-value-bind (world profile application) (fk-listened-setup)
    (declare (ignore profile))
    (start-application! application)
    (fk-report! world "alpha" :worker-terminal "w" t)
    (stop-application! application)
    (is equal '("application_running" "worker_terminal" "shutdown_started")
        (fk-reported-codes world))
    (is equal '(:info "shutdown_started" "cause" "worker_terminal")
        (third (fk-reported world)))))

(define-test coordinator-worker-events-are-reported-with-their-fields
  (multiple-value-bind (world profile application) (fk-listened-setup)
    (declare (ignore profile))
    (start-application! application)
    (fk-report! world "beta" :worker-failure "pump" nil)
    (fk-report! world "gamma" :worker-failure "pump" t)
    (fk-report! world "alpha" :worker-terminal "scan" nil)
    (is equal (list (list :info "application_running" "generation" (application-process-generation application))
                    '(:warn "worker_failure" "service" "beta" "worker" "pump" "critical" :false)
                    '(:warn "worker_failure" "service" "gamma" "worker" "pump" "critical" :true)
                    '(:error "worker_terminal" "service" "alpha" "worker" "scan" "critical" :false))
        (fk-reported world))
    ;; a critical terminal condition: reported after the row is applied
    (fk-report! world "beta" :worker-terminal "pump" t)
    (is equal '(:error "worker_terminal" "service" "beta" "worker" "pump" "critical" :true)
        (first (last (fk-reported world))))
    (is eq :draining (application-state application))
    ;; a report that is refused reports nothing
    (let ((before (length (fk-reported world))))
      (true (fk-report! world "nobody" :worker-failure "pump" nil))
      (is = before (length (fk-reported world))))
    (stop-application! application)))

(define-test coordinator-the-event-function-is-never-called-under-the-record-mutex
  ;; Every event passes through FK-RECORDING-ON-EVENT, which takes the record
  ;; mutex: an event reported under it signals an ERROR that nothing handles.
  ;; Here every producer of this package's events runs once.
  (multiple-value-bind (world profile application listener)
      (fk-listened-setup :listener (make-fk-listener :stop-answer :nil))
    (declare (ignore profile listener))
    (is eq :running (start-application! application))
    (fk-report! world "alpha" :worker-failure "w" t)
    (fk-report! world "alpha" :worker-terminal "w" t)
    (is eq :stopped (stop-application! application))
    (is equal '("application_running" "worker_failure" "worker_terminal" "shutdown_started"
                "listener_stop_failed")
        (fk-reported-codes world))))

(define-test coordinator-an-error-from-the-event-function-is-not-handled
  (multiple-value-bind (world profile application)
      (fk-setup :on-event (lambda (&rest event)
                            (declare (ignore event))
                            (error 'fk-error)))
    (declare (ignore world profile))
    (fail (start-application! application) fk-error)))

;;; A failed thread of the shell (owner decision of 2026-12-22, failure
;;; ledger FL-APP-04): the worker-terminal rows, against the application.

(define-test coordinator-a-thread-failure-in-running-is-app-10-against-the-application
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (is eq nil (report-thread-failure! application))
    (is eq :draining (application-state application))
    (true (fk-stop-requested? application))
    (is eq :stopped (stop-application! application))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-10" "APP-11" "APP-14")
        (application-rows application))
    (is = 1 (application-exit-status application))
    (let ((report (application-final-report application)))
      (is equal '(("application" . "thread_failed")) (final-report-failures report))
      (true (final-report-complete? report)))
    (true (fk-handles-released-once? world))))

(define-test coordinator-a-thread-failure-before-the-start-requests-the-stop
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore world profile))
    (is eq nil (report-thread-failure! application))
    (is eq :new (application-state application))
    (true (fk-stop-requested? application))
    (is eq :stopped (start-application! application))
    (true (member '("application" . "thread_failed")
                  (final-report-failures (application-final-report application))
                  :test #'equal))))

(define-test coordinator-a-thread-failure-after-the-stop-changes-no-report
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore world profile))
    (start-application! application)
    (stop-application! application)
    (is eq nil (report-thread-failure! application))
    (is eq :stopped (application-state application))
    (is equal '() (final-report-failures (application-final-report application)))
    (is = 0 (application-exit-status application))))

(define-test coordinator-a-thread-failure-wants-an-application
  (fail (report-thread-failure! :nope) type-error))

;;; Capabilities that are not named for their service, and services with two
;;; (WP11 review, item A)

(defun fk-cap (id factory)
  "The capability ID, a keyword, mounted by default at /api/v1/<id>, with one
operation GET /x made by FACTORY."
  (let ((name (string-downcase (symbol-name id))))
    (make-test-capability
     :id id :default-mount (format nil "/api/v1/~A" name)
     :manifest (lambda ()
                 (list :operations (list (fk-operation name "/x" :handler-factory factory)))))))

(defun fk-builder-factory (cell body)
  "A handler factory that keeps its context's URL builder in the car of CELL and
answers 200 with BODY."
  (lambda (service context)
    (declare (ignore service))
    (setf (car cell) (getf context :url-builder))
    (fk-stages (lambda (request)
                 (declare (ignore request))
                 (list 200 '() body)))))

(defun fk-shaped-application (world entries &optional pairs)
  "An application of the fakes of ENTRIES, an alist from a service name to its
capabilities, each service depending on the one before."
  (let ((profile (make-profile
                  :id :fake
                  :services (mapcar (lambda (entry before)
                                      (fk-spec world (car entry)
                                               :depends (and before (list before))
                                               :capabilities (cdr entry)))
                                    entries (cons nil (mapcar #'car entries))))))
    (fk-application world profile pairs)))

(defun fk-shaped-entries (feeds tags archives)
  "Entries for FK-SHAPED-APPLICATION: alpha provides :feeds and :tags, beta
provides :archives; the arguments are the cells that keep their URL builders."
  (list (cons "alpha" (list (fk-cap :feeds (fk-builder-factory feeds "feeds"))
                            (fk-cap :tags (fk-builder-factory tags "tags"))))
        (cons "beta" (list (fk-cap :archives (fk-builder-factory archives "archives"))))))

(define-test coordinator-a-capability-is-mounted-by-its-own-name-not-its-services
  "ADR 0003 AC 3 and ADR 0002 AC 12: the mount belongs to the capability, and the
service's name plays no part in the key or the path."
  (let* ((world (make-fk-world))
         (feeds (list nil)) (tags (list nil)) (archives (list nil))
         (application (fk-shaped-application
                       world (fk-shaped-entries feeds tags archives)
                       '(("application.capability.archives.mount" . "/api/v1/shelf")
                         ("application.capability.tags.mount" . "/api/v1/labels")))))
    (is eq :running (start-application! application))
    (is equal "archives" (third (handle-request! application :get "/api/v1/shelf/x")))
    (is = 404 (first (handle-request! application :get "/api/v1/archives/x")))
    (is = 404 (first (handle-request! application :get "/api/v1/beta/x")))
    (is equal "feeds" (third (handle-request! application :get "/api/v1/feeds/x")))
    (is equal "tags" (third (handle-request! application :get "/api/v1/labels/x")))
    ;; each operation has the URL builder of its own capability
    (is equal "/api/v1/shelf/a" (funcall (car archives) "/a"))
    (is equal "/api/v1/feeds/a" (funcall (car feeds) "/a"))
    (is equal "/api/v1/labels/a" (funcall (car tags) "/a"))
    (stop-application! application)))

(define-test coordinator-a-key-named-for-the-service-is-unknown
  (let ((world (make-fk-world)))
    (fail (fk-shaped-application world (fk-shaped-entries (list nil) (list nil) (list nil))
                                 '(("application.capability.beta.mount" . "/api/v1/shelf")))
          konbini.lib.config:invalid-configuration)
    (fail (fk-shaped-application world (fk-shaped-entries (list nil) (list nil) (list nil))
                                 '(("application.capability.alpha.mount" . "/api/v1/shelf")))
          konbini.lib.config:invalid-configuration)))

(define-test coordinator-the-mount-key-follows-the-enabled-state-of-the-owning-service
  "ADR 0009: a disabled capability rejects its owned configuration, and the
owner is the service that provides it, whatever the capability is called."
  (let ((world (make-fk-world)))
    ;; enabled owner: the key of a capability named otherwise is applicable
    (is eq :running
        (start-application!
         (fk-shaped-application world (fk-shaped-entries (list nil) (list nil) (list nil))
                                '(("application.capability.archives.mount" . "/api/v1/shelf")))))
    ;; disabled owner: refused as inapplicable
    (fail (fk-shaped-application world (fk-shaped-entries (list nil) (list nil) (list nil))
                                 '(("application.service.beta.enabled" . "false")
                                   ("application.capability.archives.mount" . "/api/v1/shelf")))
          konbini.lib.config:invalid-configuration)
    ;; one of the two capabilities of an enabled service is not refused with its sibling
    (let ((application (fk-shaped-application
                        world (fk-shaped-entries (list nil) (list nil) (list nil))
                        '(("application.capability.tags.mount" . "/api/v1/labels")))))
      (is eq :running (start-application! application))
      (stop-application! application))))

(define-test coordinator-a-disabled-owner-leaves-its-capability-with-a-404-and-no-factory-call
  (let* ((world (make-fk-world))
         (feeds (list nil)) (tags (list nil)) (archives (list nil))
         (application (fk-shaped-application
                       world (fk-shaped-entries feeds tags archives)
                       '(("application.service.beta.enabled" . "false")))))
    (is eq :running (start-application! application))
    (is = 404 (first (handle-request! application :get "/api/v1/archives/x")))
    (is eq nil (car archives) "its factory never ran")
    (is equal "feeds" (third (handle-request! application :get "/api/v1/feeds/x")))
    (stop-application! application)))

;;; Locks before mounts (item B)

(define-test coordinator-a-held-lock-wins-over-an-invalid-mount
  "ADR 0007, step 2: the database locks are the first thing, then the mounts."
  (multiple-value-bind (world profile application listener)
      (fk-listened-setup :lock-script (list (cons (fk-path "beta") :held))
                         :pairs '(("application.capability.alpha.mount" . "/api/v1/zq/")))
    (declare (ignore profile listener))
    (is eq :stopped (start-application! application))
    (is equal '(("beta" . "database_lock_held"))
        (final-report-failures (application-final-report application)))
    (is equal '() (fk-world-constructions world))
    (is eq nil (fk-refusal-event world) "the mounts were never looked at")))

;;; A configuration that does not fit the profile (item E)

(define-test coordinator-a-configuration-of-another-profile-is-invalid-activation
  "A configuration assembled for a profile without the capabilities has no mount
keys: step 2 ends the start as invalid_activation, as the plan does for a
configuration that does not fit the profile, and signals nothing."
  (let* ((world (make-fk-world))
         (with (fk-chain-profile world nil :providers (fk-all-providers world)))
         (without (fk-chain-profile world nil))
         (configuration (st-assemble-profile-configuration
                         without :reader (lambda () (fk-database-pairs without))))
         (application (make-application with configuration
                                        :clock (fk-clock world)
                                        :random-octets (fk-random world)
                                        :lock-function (fk-lock-function world)
                                        :listen-function (fk-null-listen-function))))
    (is eq :stopped (start-application! application))
    (is equal '(("application" . "invalid_activation"))
        (final-report-failures (application-final-report application)))
    (is equal '() (fk-world-constructions world))
    (is equal '("APP-05" "APP-07" "APP-14") (application-rows application))))

;;; What a service is constructed with (Phase 3, WP3), and the worker's safe
;;; reason and the lock waits (CD-25, CD-27)

(defclass sc-service ()
  ((log-event :initarg :log-event :reader sc-service-log-event)
   (act :initarg :act :reader sc-service-act)
   (report :initarg :report :reader sc-service-report)
   (supervisor :initform nil :accessor sc-service-supervisor)))

(defmethod preflight-service! ((service sc-service) context)
  (declare (ignore context))
  (values))

(defmethod start-service! ((service sc-service) context ledger)
  (declare (ignore ledger))
  (funcall (sc-service-act service) service context)
  (values))

(defmethod service-health ((service sc-service) &optional context)
  (declare (ignore context))
  (make-health :ready? t))

(defmethod drain-service! ((service sc-service))
  (values))

(defmethod stop-service! ((service sc-service) context)
  (let ((supervisor (sc-service-supervisor service)))
    (when supervisor
      (konbini.lib.lifecycle:stop-supervisor! supervisor context)))
  (values))

(defun sc-profile (act &optional (keep (constantly nil)))
  "A profile of one service, \"kept\", whose start calls ACT with the service and
the context. KEEP is called with the keyword arguments of its constructor."
  (make-profile
   :id :sc
   :services
   (list (make-service-spec
          :id :kept
          :constructor (lambda (&rest arguments &key log-event report-worker-event
                                                &allow-other-keys)
                         (funcall keep arguments)
                         (make-instance 'sc-service :act act :log-event log-event
                                                    :report report-worker-event))))))

(defun sc-serve-lines (act)
  "The lines `serve` logs for (SC-PROFILE ACT), which must end the run by a
signal it notes itself. ACT is called with the service and the box."
  (let* ((box (make-signal-box))
         (output (make-string-output-stream))
         (profile (sc-profile (lambda (service context)
                                (declare (ignore context))
                                (funcall act service)
                                (note-signal! box)))))
    (serve! profile :environment (lambda () (st-entries '())) :output output :signal-box box
                    :install-signal-handlers? nil :listen-function (fk-null-listen-function)
                    :heap-bytes (* 1024 1024 1024))
    (uiop:split-string (string-right-trim '(#\Newline) (get-output-stream-string output))
                       :separator '(#\Newline))))

(defun sc-lines-with (lines text)
  (remove-if-not (lambda (line) (search text line)) lines))

(define-test coordinator-a-services-event-is-one-line-that-names-the-service
  (let* ((canary "sc-canary-7f3a")
         (handle (konbini.lib.config:make-secret-handle canary))
         (lines (sc-serve-lines
                 (lambda (service)
                   (funcall (sc-service-log-event service)
                            (konbini.lib.logging:make-event
                             0 :warn "kept_noted"
                             (list (cons "count" 3) (cons "key" handle)
                                   (cons "service" "koseki"))))
                   (funcall (sc-service-log-event service)
                            (konbini.lib.logging:make-event 0 :debug "kept_hidden")))))
         (found (sc-lines-with lines "\"event\":\"kept_noted\"")))
    (is = 1 (length found))
    (true (search "\"service\":\"kept\"" (first found)))
    (true (search "\"level\":\"warn\"" (first found)))
    (true (search "\"count\":3" (first found)))
    (false (search "koseki" (first found)))
    ;; the sink's level holds for a service's events too
    (is = 0 (length (sc-lines-with lines "kept_hidden")))
    (is = 0 (length (sc-lines-with lines canary)))))

(define-test coordinator-constructors-receive-the-wall-clock-and-the-random-source
  (let* ((wall-clock (lambda () 1234))
         (random-octets (lambda (count)
                          (make-array count :element-type '(unsigned-byte 8)
                                            :initial-element 9)))
         (arguments nil)
         (profile (sc-profile (lambda (service context) (declare (ignore service context)))
                              (lambda (given) (setf arguments given))))
         (application (make-application
                       profile (st-assemble-profile-configuration profile :reader (lambda () '()))
                       :wall-clock wall-clock :random-octets random-octets
                       :listen-function (fk-null-listen-function))))
    (is eq :running (start-application! application))
    (is eq wall-clock (getf arguments :wall-clock))
    (is eq random-octets (getf arguments :random-octets))
    (true (functionp (getf arguments :log-event)))
    (stop-application! application)))

(define-condition sc-worker-fault (error) ()
  (:report "sc-free-text-canary of the worker"))

(defun sc-fail-a-worker! (service context)
  "Start one noncritical worker of SERVICE that fails, wait for its thread to
end and tick once, so the failure is reported on this thread."
  (let ((supervisor
          (konbini.lib.lifecycle:make-supervisor
           (list (konbini.lib.lifecycle:make-worker-declaration
                  :name "scan" :critical? nil :stall-threshold-ms 60000
                  :function (lambda (worker)
                              (declare (ignore worker))
                              (error 'sc-worker-fault))))
           :clock #'monotonic-ms :restart-max 3 :restart-window-seconds 600
           :cancel-wait-ms 1000 :jitter (constantly 0) :autonomous? nil
           :on-event (sc-service-report service))))
    (setf (sc-service-supervisor service) supervisor)
    (konbini.lib.lifecycle:start-supervisor! supervisor context)
    (fk-wait-until
     (lambda ()
       (notany #'konbini.lib.lifecycle:worker-observation-thread-alive?
               (konbini.lib.lifecycle:supervisor-observations supervisor))))
    (konbini.lib.lifecycle:supervisor-tick! supervisor)))

(define-test coordinator-a-failed-workers-safe-reason-is-logged
  (let* ((box (make-signal-box))
         (output (make-string-output-stream))
         (profile (sc-profile (lambda (service context)
                                (sc-fail-a-worker! service context)
                                (note-signal! box)))))
    (serve! profile :environment (lambda () (st-entries '())) :output output :signal-box box
                    :install-signal-handlers? nil :listen-function (fk-null-listen-function)
                    :heap-bytes (* 1024 1024 1024))
    (let* ((text (get-output-stream-string output))
           (found (sc-lines-with (uiop:split-string text :separator '(#\Newline))
                                 "\"event\":\"worker_failure\"")))
      (is = 1 (length found))
      (true (search "\"service\":\"kept\"" (first found)))
      (true (search "\"worker\":\"scan\"" (first found)))
      (true (search "\"reason\":\"error\"" (first found)))
      (false (search "sc-free-text-canary" text)))))

;;; The waits for the lifecycle mutex. Each waiting round reads the application's
;;; clock, so a test counts the reads of the thread named "sc stopper" to know
;;; that it looked at the bound and went on waiting.

(defun sc-counting-clock ()
  "Three values: a clock, the cons whose car it answers, and a cons whose car
counts the reads made by a thread named \"sc stopper\"."
  (let ((now (list 0))
        (reads (list 0)))
    (values (lambda ()
              (when (equal (sb-thread:thread-name sb-thread:*current-thread*) "sc stopper")
                (sb-ext:atomic-incf (car reads)))
              (car now))
            now
            reads)))

(defun sc-still-waiting? (thread reads)
  "True when THREAD has read the clock three more times and is alive; false as
soon as it has ended."
  (let ((wanted (+ 3 (car reads))))
    (fk-wait-until (lambda ()
                     (sb-thread:barrier (:read))
                     (or (>= (car reads) wanted) (not (sb-thread:thread-alive-p thread)))))
    (and (>= (car reads) wanted) (sb-thread:thread-alive-p thread))))

(defun sc-stopper (application)
  (sb-thread:make-thread (lambda () (stop-application! application)) :name "sc stopper"))

(defun sc-setup (clock operation gate)
  "The world and the application of the chain whose beta blocks in OPERATION on
GATE. The startup deadline is 60000 on the clock and the grace period 20000."
  (multiple-value-bind (world profile application)
      (fk-setup :scripts (fk-one-service-scripts "beta" operation (list :block gate))
                :clock clock
                :pairs '(("application.startup.deadline-ms" . "60000")
                         ("application.shutdown.grace-ms" . "20000")
                         ("application.shutdown.request-drain-ms" . "1000")))
    (declare (ignore profile))
    (values world application)))

(defun sc-blocked-start (clock)
  "An application whose start is blocked inside beta's start step, the gate
that releases it and the thread that starts it, as three values."
  (let ((gate (sb-thread:make-semaphore)))
    (multiple-value-bind (world application) (sc-setup clock :start gate)
      (let ((starter (sb-thread:make-thread (lambda () (start-application! application))
                                            :name "sc starter")))
        (sb-thread:wait-on-semaphore (fk-world-entered world) :timeout 10)
        (values application gate starter)))))

(define-test coordinator-a-stop-behind-a-start-that-does-not-return-gives-up-at-the-bound
  (multiple-value-bind (clock now reads) (sc-counting-clock)
    (multiple-value-bind (application gate starter) (sc-blocked-start clock)
      (let ((stopper (sc-stopper application)))
        (setf (car now) 79999)
        (true (sc-still-waiting? stopper reads))
        (setf (car now) 80000)
        (is eq :starting (sb-thread:join-thread stopper :timeout 5 :default :waiting))
        ;; The request it recorded still aborts the start when the step
        ;; returns: an abort, though the startup deadline has passed too.
        (sb-thread:signal-semaphore gate)
        (fk-join starter)
        (fk-join stopper)
        (is eq :stopped (application-state application))
        (true (member "APP-08" (application-rows application) :test #'string=))
        (false (member "APP-06" (application-rows application) :test #'string=))
        (is equal '("beta") (final-report-aborts (application-final-report application)))))))

(define-test coordinator-a-second-stop-behind-a-stop-that-does-not-return-gives-up-at-the-shutdown-deadline
  (multiple-value-bind (clock now reads) (sc-counting-clock)
    (let ((gate (sb-thread:make-semaphore)))
      (multiple-value-bind (world application) (sc-setup clock :stop gate)
        (start-application! application)
        (let ((first (sb-thread:make-thread (lambda () (stop-application! application))
                                            :name "sc first stopper")))
          (true (sb-thread:wait-on-semaphore (fk-world-entered world) :timeout 10))
          (let ((second (sc-stopper application)))
            (setf (car now) 19999)
            (true (sc-still-waiting? second reads))
            (setf (car now) 20000)
            (is eq :stopping (sb-thread:join-thread second :timeout 5 :default :waiting))
            (sb-thread:signal-semaphore gate)
            (fk-join first)
            (fk-join second)))))))

(define-test coordinator-a-stop-on-a-running-application-waits-while-no-shutdown-deadline-is-set
  (multiple-value-bind (clock now reads) (sc-counting-clock)
    (multiple-value-bind (world application) (sc-setup clock :stop (sb-thread:make-semaphore))
      (declare (ignore world))
      (start-application! application)
      ;; long after the startup deadline and its grace period
      (setf (car now) 1000000)
      (let ((mutex (konbini.app::application-runtime-mutex application))
            (stopper nil))
        (sb-thread:grab-mutex mutex)
        (unwind-protect
             (progn
               (setf stopper (sc-stopper application))
               (true (sc-still-waiting? stopper reads))
               (setf (konbini.app::application-runtime-shutdown-deadline-ms application) 1000000)
               (is eq :running (sb-thread:join-thread stopper :timeout 5 :default :waiting)))
          (sb-thread:release-mutex mutex))
        (fk-join stopper)))))

(define-test coordinator-a-second-start-behind-a-start-that-does-not-return-is-refused
  (multiple-value-bind (clock now) (sc-counting-clock)
    (multiple-value-bind (application gate starter) (sc-blocked-start clock)
      (let ((second (sb-thread:make-thread
                     (lambda ()
                       (handler-case (start-application! application)
                         (invalid-lifecycle-transition () :refused)))
                     :name "sc second starter")))
        (setf (car now) 80000)
        (is eq :refused (sb-thread:join-thread second :timeout 5 :default :waiting))
        (sb-thread:signal-semaphore gate)
        (fk-join starter)
        (fk-join second)
        (stop-application! application)))))

(define-test coordinator-each-worker-reason-has-its-text-on-both-lines
  (let* ((world (make-fk-world))
         (profile (fk-chain-profile world '()))
         (application (fk-application world profile nil nil nil nil
                                      (fk-recording-on-event world))))
    (start-application! application)
    (mapc (lambda (reason text)
            (setf (fk-world-event-list world) '())
            (report-worker-event! application "alpha" :worker-failure "w" nil reason)
            (report-worker-event! application "alpha" :worker-terminal "w" nil reason)
            (is equal
                (list (list :warn "worker_failure" "service" "alpha" "worker" "w"
                            "critical" :false "reason" text)
                      (list :error "worker_terminal" "service" "alpha" "worker" "w"
                            "critical" :false "reason" text))
                (fk-reported world)))
          '(:error :exited :stalled :restart-budget-exhausted :stall-outlasted-cancel-wait)
          '("error" "exited" "stalled" "restart_budget_exhausted" "stall_outlasted_cancel_wait"))
    (stop-application! application)))

;;; The reconciliation of deletions (WP38; ADR 0007, "Deletion reconciliation at startup"). Every ending of it
;;; is in the generated histories; here is what is logged.

(defun fk-reconciled (pass)
  "Start and stop an application of two fakes, alpha, which has a port, and beta, while PASS, a function of
what RECONCILE-AT-START! is given, is called in its place. The state the start reached, the failures of
the report, the events of a reconciliation and the operations of beta."
  (let* ((world (make-fk-world))
         (port (mappend (lambda (key) (list key (constantly nil))) +reconciliation-operations+))
         (application (fk-application
                       world
                       (make-profile :id :fake
                                     :services (list (fk-spec world "alpha" :reconciliation port)
                                                     (fk-spec world "beta" :depends '("alpha"))))
                       nil nil nil nil (fk-recording-on-event world))))
    (sb-int:encapsulate 'konbini.app::reconcile-at-start! 'fk-pass
                        (lambda (next &rest arguments)
                          (declare (ignore next))
                          (apply pass arguments)))
    (let ((state (unwind-protect (start-application! application)
                   (sb-int:unencapsulate 'konbini.app::reconcile-at-start! 'fk-pass))))
      (stop-application! application)
      (values state
              (final-report-failures (application-final-report application))
              (remove-if-not (lambda (event)
                               (member (second event) '("startup_refused" "unknown_subject_data")
                                       :test #'string=))
                             (fk-reported world))
              (mapcar #'second (remove "beta" (fk-events world) :key #'first :test-not #'string=))))))

(define-test coordinator-a-failed-reconciliation-refuses-the-start-and-says-whose
  ;; ADR 0007 AC 40; ADR 0012, "Rules". WATCHED: the answer of the pass not read
  (multiple-value-bind (state failures events operations)
      (fk-reconciled (lambda (&rest arguments)
                       (declare (ignore arguments))
                       (values :failed nil "database_busy")))
    (is eq :stopped state)
    (is equal '(("alpha" . "deletion_reconciliation_failed")) failures)
    (is equal '((:error "startup_refused" "component" "alpha"
                 "reason" "deletion_reconciliation_failed"
                 "report" "The reconciliation of deletions did not finish."
                 "detail" "database_busy"))
        events)
    (false (member :start operations))))

(define-test coordinator-data-of-unknown-subjects-is-one-warning-with-the-counts
  ;; ADR 0012 AC 36. WATCHED: the event without an unknown subject
  (flet ((events (counts)
           (multiple-value-bind (state failures events)
               (fk-reconciled (lambda (spec service &key on-unknown &allow-other-keys)
                                (declare (ignore spec service))
                                (funcall on-unknown counts)
                                :reconciled))
             (is eq :running state)
             (is equal '() failures)
             events)))
    (is equal '((:warn "unknown_subject_data" "subjects" "archives=2,reader=0"))
        (events '(("archives" . 2) ("reader" . 0))))
    (is equal '() (events '(("archives" . 0))))
    (is equal '() (events '()))))
