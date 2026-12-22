;;;; The application runtime and its instance-local registry (ADR 0002,
;;;; "Instance-local registration"; ADR 0007). Everything mutable that a
;;;; running application owns hangs from one APPLICATION-RUNTIME value. No
;;;; variable of this system, and none of a service, holds runtime state:
;;;; two applications in one image share nothing.

(in-package #:konbini.app)

(defstruct (final-report (:constructor %make-final-report) (:copier nil))
  "What a finished application reports (APP-14, APP-15).

- COMPLETE?: every recorded handle of every service was released before the
  shutdown deadline: the coordinator's flag, and no ledger holding a handle
  when the report is made. A handle a service recorded after teardown makes
  the report incomplete. COMPLETE? can also be false with UNRELEASED empty:
  the shutdown deadline was found passed before a service's turn, so a
  service was not stopped though no handle is left.
- FAILURES: a list of (COMPONENT . REASON) pairs in the order they were
  recorded. COMPONENT is \"application\" or a service name; REASON is one of
  the safe reason strings listed at START-APPLICATION!.
- ABORTS: the names of the services whose preflight or start the shutdown
  request aborted (SVC-07, startup_aborted), in the order recorded. An abort
  is not a failure and is never in FAILURES.
- UNRELEASED: a list of (NAME . KINDS) pairs, one for each service that
  still holds a handle, with the kinds of its handles; empty when COMPLETE?
  (but COMPLETE? can be false while it is empty).

All four are fresh on each call of APPLICATION-FINAL-REPORT and hold only
names, reason strings and kind keywords: no path, no value, no condition."
  (complete? nil :read-only t :type boolean)
  (failures '() :read-only t :type list)
  (aborts '() :read-only t :type list)
  (unreleased '() :read-only t :type list))

(defstruct (service-runtime (:constructor %make-service-runtime) (:copier nil))
  "One entry of an application's registry: a service the application
constructed, with its lifecycle state. Use the exported readers; the slots
change only inside the coordinator."
  (spec nil :read-only t)
  (service nil)
  (ledger nil :read-only t)
  (state :new :type keyword)
  (preflight-passed? nil :type boolean)
  (applied-rows '() :type list)
  (reason nil :type (or null string)))

(defun service-runtime-name (entry)
  "The name of ENTRY's service."
  (check-type entry service-runtime)
  (service-spec-name (service-runtime-spec entry)))

(defun service-runtime-rows (entry)
  "The IDs of the service table's rows applied to ENTRY, oldest first, as a
fresh list, for example (\"SVC-01\" \"SVC-02\" \"SVC-03\" \"SVC-04\"
\"SVC-05\")."
  (check-type entry service-runtime)
  (reverse (service-runtime-applied-rows entry)))

(defstruct (application-runtime (:constructor %make-application-runtime) (:copier nil)
                                (:predicate application-runtime?))
  "One application instance. Use the exported readers."
  (profile nil :read-only t)
  (configuration nil :read-only t)
  (clock nil :read-only t)
  (random-octets nil :read-only t)
  (lock-function nil :read-only t)
  (mutex (sb-thread:make-mutex :name "application lifecycle") :read-only t)
  (record-mutex (sb-thread:make-mutex :name "application record") :read-only t)
  (stop-requested? nil)
  (state :new :type keyword)
  (plan nil)
  (generation nil)
  ;; The slots below hold their lists newest first. Rows, failures and
  ;; aborts are changed only under RECORD-MUTEX; the readers copy them.
  (registry '() :type list)
  (locks '() :type list)
  (applied-rows '() :type list)
  (failures '() :type list)
  (aborts '() :type list)
  (release-error-during-abort? nil :type boolean)
  (startup-deadline-ms nil)
  (shutdown-deadline-ms nil)
  (complete? nil :type boolean))

(defun monotonic-ms ()
  "Monotonic milliseconds: the default clock of an application."
  (floor (* 1000 (get-internal-real-time)) internal-time-units-per-second))

(defun make-application (profile configuration &key (clock #'monotonic-ms) random-octets
                                                 lock-function)
  "A fresh APPLICATION-RUNTIME in :NEW for PROFILE and CONFIGURATION, an
EFFECTIVE-CONFIG assembled for that profile. It has no side effect: nothing
is read, opened, locked or constructed, and no random octet is drawn.

- CLOCK: a function of no arguments returning monotonic milliseconds. Every
  deadline of this application is read against it.
- RANDOM-OCTETS: as MAKE-PROCESS-GENERATION takes it; the default is
  KONBINI.LIB.RANDOM:RANDOM-OCTETS.
- LOCK-FUNCTION: a function of one argument, a database path, that takes the
  database lock without waiting and returns it, or signals
  KONBINI.LIB.SQLITE:DATABASE-LOCK-HELD or another ERROR; the default is
  KONBINI.LIB.SQLITE:ACQUIRE-DATABASE-LOCK!.

TYPE-ERROR for an argument of another type."
  (check-type profile profile)
  (check-type configuration konbini.lib.config:effective-config)
  (check-type clock function)
  (check-type random-octets (or null function))
  (check-type lock-function (or null function))
  (%make-application-runtime
   :profile profile :configuration configuration :clock clock
   :random-octets (or random-octets #'konbini.lib.random:random-octets)
   :lock-function (or lock-function #'konbini.lib.sqlite:acquire-database-lock!)))

(defun application-state (application)
  "The lifecycle state of APPLICATION. Safe to call from any thread."
  (check-type application application-runtime)
  (application-runtime-state application))

(defun application-rows (application)
  "The IDs of the application table's rows applied to APPLICATION, oldest
first, as a fresh list. Safe to call from any thread."
  (check-type application application-runtime)
  (sb-thread:with-mutex ((application-runtime-record-mutex application))
    (reverse (application-runtime-applied-rows application))))

(defun application-process-generation (application)
  "The process generation of APPLICATION, or NIL before START-APPLICATION!
chose it."
  (check-type application application-runtime)
  (application-runtime-generation application))

(defun application-plan (application)
  "The ACTIVATION-PLAN of APPLICATION, or NIL before startup step 1 selected
it."
  (check-type application application-runtime)
  (application-runtime-plan application))

(defun application-services (application)
  "The registry of APPLICATION: its SERVICE-RUNTIMEs in the order they were
constructed, as a fresh list. A service is in it only once its constructor
returned; a disabled service is never in it."
  (check-type application application-runtime)
  (sb-thread:with-mutex ((application-runtime-record-mutex application))
    (reverse (application-runtime-registry application))))

(defun %unreleased (application)
  "The (NAME . KINDS) of every service of APPLICATION that still holds a
handle, in construction order. The caller holds the record mutex."
  (mapcan (lambda (entry)
            (let ((kinds (konbini.lib.lifecycle:ledger-held-kinds
                          (service-runtime-ledger entry))))
              (and kinds (list (cons (service-runtime-name entry) kinds)))))
          (reverse (application-runtime-registry application))))

(defun application-final-report (application)
  "The FINAL-REPORT of APPLICATION, which must be :STOPPED, else
APPLICATION-NOT-STOPPED."
  (check-type application application-runtime)
  (let ((state (application-state application)))
    (unless (eq state :stopped)
      (error 'application-not-stopped :state state)))
  (sb-thread:with-mutex ((application-runtime-record-mutex application))
    (let ((unreleased (%unreleased application)))
      (%make-final-report
       :complete? (and (application-runtime-complete? application) (null unreleased))
       :failures (copy-tree (reverse (application-runtime-failures application)))
       :aborts (reverse (application-runtime-aborts application))
       :unreleased unreleased))))

(defun application-exit-status (application)
  "The exit status of `serve` for APPLICATION, which must be :STOPPED, else
APPLICATION-NOT-STOPPED: KONBINI.LIB.LIFECYCLE:EXIT-STATUS of its applied
rows, with the release-error-during-abort flag the coordinator recorded. It
is 0 only when the final report is complete and records no failure."
  (check-type application application-runtime)
  (let ((state (application-state application)))
    (unless (eq state :stopped)
      (error 'application-not-stopped :state state)))
  (konbini.lib.lifecycle:exit-status
   (application-rows application)
   :release-error-during-abort? (application-runtime-release-error-during-abort? application)))
