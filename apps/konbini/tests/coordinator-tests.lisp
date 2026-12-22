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
  (lambda () (fk-world-now world)))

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

(defmethod service-health ((service fk-service))
  (fk-log! (fk-service-world service) (fk-service-name service) :health)
  (let ((action (getf (fk-service-script service) :health :ok)))
    (if (eq action :not-ready)
        (make-health :ready? nil :reasons '(:fake))
        (progn (fk-act! (fk-service-world service) action nil)
               (make-health :ready? t)))))

(defmethod drain-service! ((service fk-service))
  (fk-step service :drain nil)
  (values))

(defmethod stop-service! ((service fk-service) context)
  (fk-step service :stop context)
  (values))

(defun fk-spec (world name &key depends scripts (default-enabled? t) required?)
  "A service spec for the fake NAME. SCRIPTS is an alist from name to script."
  (let ((script (cdr (assoc name scripts :test #'string=))))
    (make-service-spec
     :id (fk-id name) :database? t :required? required?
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

(defun fk-chain-profile (world scripts &key (names +fk-names+) required-names)
  "A profile of the fakes NAMES, each depending on the one before."
  (make-profile :id :fake
                :services (mapcar (lambda (name before)
                                    (fk-spec world name :depends (and before (list before))
                                                        :scripts scripts
                                                        :required? (member name required-names
                                                                           :test #'string=)))
                                  names (cons nil names))))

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

(defun fk-application (world profile &optional pairs clock jitter)
  "A new application of PROFILE over the fakes of WORLD; PAIRS are further
environment pairs, CLOCK and JITTER replace the fake clock and the default
jitter."
  (let* ((configuration (assemble-profile-configuration
                         profile :reader (lambda () (append (fk-database-pairs profile) pairs))))
         (application (make-application profile configuration
                                        :clock (or clock (fk-clock world))
                                        :jitter jitter
                                        :random-octets (fk-random world)
                                        :lock-function (fk-lock-function world))))
    (setf (fk-world-application world) application)
    application))

(defun fk-setup (&key scripts lock-script pairs (names +fk-names+) required-names clock jitter)
  "A world, the chain profile and an application over them, as three values."
  (let* ((world (make-fk-world :lock-script lock-script))
         (profile (fk-chain-profile world scripts :names names :required-names required-names)))
    (values world profile (fk-application world profile pairs clock jitter))))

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
    (let ((configuration (assemble-profile-configuration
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
      (is = 1 (fk-world-generation-counter world))
      (let ((configuration (assemble-profile-configuration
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
    (is = 2 (fk-world-generation-counter world))))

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
         (configuration (assemble-profile-configuration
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
    ("KONBINI_APPLICATION_WORKER_CANCEL_WAIT_MS" . "12345"))
  "Distinctive values for the three worker keys.")

(defun fk-terminal-report (name &optional (critical? t))
  "The script action: report a terminal condition for the service NAME."
  (list :report name :worker-terminal critical?))

(defun fk-service-rows (application name)
  "The rows of the service NAME of APPLICATION."
  (service-runtime-rows (fk-entry application name)))

(defun fk-count (row application)
  "How often the application row ROW was applied."
  (count row (application-rows application) :test #'string=))

(define-test coordinator-constructors-receive-the-seven-arguments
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
                          :jitter :report-worker-event)
                  (mapcar #'car (alexandria:plist-alist call)))
              (is string= name (getf call :name))
              (is eq clock (getf call :clock))
              (is eq jitter (getf call :jitter))
              (is equal '(:restart-max 7 :restart-window-seconds 7777 :cancel-wait-ms 12345)
                  (getf call :worker-settings))
              (is eq (cdr (assoc name (fk-world-reporters world) :test #'string=))
                  (getf call :report-worker-event))
              (true (functionp (getf call :report-worker-event))))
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
    (is equal '(:restart-max 5 :restart-window-seconds 3600 :cancel-wait-ms 10000)
        (getf (first (fk-world-constructor-calls world)) :worker-settings))
    (stop-application! application)))

(define-test coordinator-the-default-clock-reaches-the-constructors
  (let* ((world (make-fk-world))
         (profile (fk-chain-profile world '()))
         (configuration (assemble-profile-configuration
                         profile :reader (lambda () (fk-database-pairs profile))))
         (application (make-application profile configuration
                                        :random-octets (fk-random world)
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
         (configuration (assemble-profile-configuration
                         profile :reader (lambda () (fk-database-pairs profile))))
         (application (make-application
                       profile configuration :clock (fk-clock world)
                       :lock-function (fk-lock-function world)
                       :random-octets (lambda (count)
                                        (push count counts)
                                        (if (= count 16)
                                            (make-array 16 :element-type '(unsigned-byte 8)
                                                           :initial-element 0)
                                            (apply #'fk-octets octets))))))
    (start-application! application)
    (let ((jitter (getf (first (fk-world-constructor-calls world)) :jitter)))
      (is equal '(16) counts)
      (values (funcall jitter) (funcall jitter) counts))))

(define-test coordinator-the-default-jitter-is-four-octets-over-two-to-the-32
  (multiple-value-bind (first second counts) (fk-default-jitter '(1 2 3 4))
    (is = (/ #x01020304 (expt 2 32)) first)
    (is = first second)
    (is equal '(4 4 16) counts))
  (multiple-value-bind (value) (fk-default-jitter '(255 255 255 255))
    (is = (/ #xFFFFFFFF (expt 2 32)) value)
    (true (< value 1)))
  (is = 0 (fk-default-jitter '(0 0 0 0))))

(define-test coordinator-the-default-jitter-draws-nothing-before-it-is-called
  (multiple-value-bind (world profile application) (fk-setup)
    (declare (ignore profile))
    (start-application! application)
    (is = 1 (fk-world-generation-counter world))
    (let ((value (funcall (getf (first (fk-world-constructor-calls world)) :jitter))))
      (is = 2 (fk-world-generation-counter world))
      (is = (/ (* 2 #x01010101) (expt 2 32)) value))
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

(define-test coordinator-a-terminal-condition-racing-app-04-is-app-17-or-app-10-never-both
  (let ((startup-won 0)
        (running-won 0))
    (dotimes (round 200)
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
              (:running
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
