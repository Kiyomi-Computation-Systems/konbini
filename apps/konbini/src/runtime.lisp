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
  the safe reason strings listed at START-APPLICATION!, among them
  \"worker_restart_budget_exhausted\", recorded against the service whose
  critical worker reported a terminal condition (APP-10, APP-17, APP-18). A
  terminal condition reported after :STOPPED (APP-19) is not recorded: the
  report is final and does not change.
- ABORTS: the names of the services whose preflight or start the shutdown
  request aborted (SVC-07, startup_aborted), in the order recorded. An abort
  is not a failure and is never in FAILURES.
- UNRELEASED: a list of (NAME . KINDS) pairs. It begins with one entry
  (\"application\" . KINDS) when the application itself left something
  behind: KINDS holds :REQUESTS when requests were still in flight when the
  shutdown ended, and :LISTENER when the listener did not stop (in that
  order). Then comes one pair for each service that still holds a handle,
  with the kinds of its handles. It is empty when COMPLETE? (but COMPLETE?
  can be false while it is empty).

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
  ;; The application's record mutex: state and rows are written by the
  ;; coordinator's thread and by threads that report worker events.
  (record-mutex nil :read-only t)
  (service nil)
  (ledger nil :read-only t)
  (state :new :type keyword)
  (preflight-passed? nil :type boolean)
  (applied-rows '() :type list)
  ;; Counts the deletion openings in progress on this service's database: always open and
  ;; without a limit, since CALL-WITH-DELETION-OPENING asks for the state (deletion.lisp)
  (openings (let ((gate (make-admission-gate most-positive-fixnum)))
              (open-admission-gate! gate)
              gate)
   :read-only t)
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
  (sb-thread:with-mutex ((service-runtime-record-mutex entry))
    (reverse (service-runtime-applied-rows entry))))

(defstruct (publication (:constructor %make-publication (octets entity-tag))
                        (:copier nil))
  "The document the application publishes: the UTF-8 OCTETS of its canonical
JSON and the ENTITY-TAG, its digest in double quotes. Immutable; the octets are
never changed."
  (octets nil :read-only t)
  (entity-tag "" :read-only t))

(defstruct (application-runtime (:constructor %make-application-runtime) (:copier nil)
                                (:predicate application-runtime?))
  "One application instance. Use the exported readers."
  (profile nil :read-only t)
  (configuration nil :read-only t)
  (clock nil :read-only t)
  (random-octets nil :read-only t)
  ;; Unix milliseconds, for request identifiers; the problem catalog as plain
  ;; data, and the PROBLEM-CATALOG read of it at startup step 2, to which the
  ;; composition of the document adds the services' own problems.
  (wall-clock nil :read-only t)
  (problems nil :read-only t)
  (catalog nil)
  (lock-function nil :read-only t)
  (mutex (sb-thread:make-mutex :name "application lifecycle") :read-only t)
  (record-mutex (sb-thread:make-mutex :name "application record") :read-only t)
  (stop-requested? nil)
  ;; A readiness-critical worker reported a terminal condition while the
  ;; application was :STARTING; the starting thread applies APP-17 when it
  ;; next looks. Changed only under RECORD-MUTEX.
  (worker-terminal? nil)
  ;; APP-10 left the application :DRAINING and no STOP-APPLICATION! has taken
  ;; the shutdown over yet. Changed only under RECORD-MUTEX.
  (worker-shutdown-pending? nil)
  ;; REPORT-THREAD-FAILURE! applied APP-10. Changed only under RECORD-MUTEX.
  (thread-failed? nil)
  (jitter nil :read-only t)
  ;; The listener's seam and the event function (see MAKE-APPLICATION).
  (listen-function nil :read-only t)
  (on-event nil :read-only t)
  ;; What /health/ready has reported (see %REPORT-READINESS!). ASKED numbers
  ;; the probes. REPORTED, the number of the last probe whose answer was
  ;; taken, and REASONS, an alist from the name of a degraded service to its
  ;; reasons' text, are changed only under READINESS-MUTEX.
  (readiness-asked 0 :type sb-ext:word)
  (readiness-mutex (sb-thread:make-mutex :name "application readiness") :read-only t)
  (readiness-reported 0 :type unsigned-byte)
  (readiness-reasons '() :type list)
  ;; Stage 1 (see authentication.lisp): the function a test gave, or NIL; the
  ;; name of the enabled service that authenticates, or NIL, set at step 2; and
  ;; the function that service answered when it had started, NIL before. The
  ;; last two are set and read under RECORD-MUTEX.
  (authenticator nil :read-only t)
  (authenticating-service nil)
  (service-authenticator nil)
  ;; Set at startup step 1: the CURSOR-KEY of this start. A secret.
  (cursor-key nil)
  ;; Woken, with RECORD-MUTEX, whenever the shutdown request is set.
  (stop-queue (sb-thread:make-waitqueue :name "application stop request") :read-only t)
  ;; Set at startup step 6 from the transport keys of ADR 0014: the trusted
  ;; proxies, parsed once, and whether plain HTTP passes.
  (trusted-addresses nil)
  (allow-insecure? nil)
  ;; Set at startup step 6: the windows of stage 3, one RATE-LIMITER.
  (rate-limiter nil)
  ;; Set at startup step 6: the gate (closed until APP-04), the route table
  ;; and the function that stops the bound listener.
  (gate nil)
  ;; The ROUTE-TABLE of the library, and a table (hash, EQ) from each of its
  ;; routes to (OPERATION-STAGES . SERVICE-NAME): set together, under
  ;; RECORD-MUTEX, at step 6.
  (route-table nil)
  (route-stages nil)
  ;; Set at step 2, by the starting thread alone: the COMPOSITION.
  (composition nil)
  ;; The base document's octets and the build's version, for step 2.
  (base nil :read-only t)
  (build-version "" :read-only t)
  ;; Set once at step 2, under RECORD-MUTEX: the PUBLICATION that GET
  ;; /openapi.json answers for the life of the process.
  (publication nil)
  (listener-stop nil)
  ;; True once request work has been asked to stop (after APP-11); every
  ;; request's :CANCELLED? function reads it.
  (requests-cancelled? nil)
  ;; The listener's stop function is called once in the application's life:
  ;; LISTENER-STOP-CALLED? is set under RECORD-MUTEX by the call that makes it,
  ;; LISTENER-STOP-FAILED? by the same call when the stop did not succeed.
  (listener-stop-called? nil)
  (listener-stop-failed? nil)
  ;; The kinds of the application's own entry in the final report, set when
  ;; the shutdown ends, under RECORD-MUTEX.
  (unreleased-kinds '() :type list)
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

(defun %four-octets? (object)
  "True when OBJECT is a vector of exactly four octets of any element type."
  (and (vectorp object)
       (= 4 (length object))
       (every (lambda (element) (typep element '(unsigned-byte 8))) object)))

(defun %default-jitter (random-octets)
  "A jitter function over RANDOM-OCTETS: four octets as a big-endian integer
over 2^32, so a real number from 0 up to but not including 1."
  (lambda ()
    (let ((octets (funcall random-octets 4)))
      (check-type octets (satisfies %four-octets?))
      (/ (reduce (lambda (sum octet) (+ (* 256 sum) octet)) octets :initial-value 0)
         (expt 2 32)))))

(defun make-application (profile configuration &key (clock #'monotonic-ms) random-octets
                                                 lock-function jitter listen-function
                                                 on-event (wall-clock #'%wall-clock-ms)
                                                 authenticator
                                                 (problems (application-problems))
                                                 (base (application-base-document))
                                                 (build-version "0.0.0-dev"))
  "A fresh APPLICATION-RUNTIME in :NEW for PROFILE and CONFIGURATION, an
EFFECTIVE-CONFIG assembled for that profile. It has no side effect: nothing
is read, opened, locked or constructed, and no random octet is drawn.

- CLOCK: a function of no arguments returning monotonic milliseconds. Every
  deadline of this application is read against it.
- RANDOM-OCTETS: as MAKE-PROCESS-GENERATION takes it; the default is
  KONBINI.LIB.RANDOM:RANDOM-OCTETS. Each start draws the process generation
  (16 octets) and then the cursor key (32).
- LOCK-FUNCTION: a function of one argument, a database path, that takes the
  database lock without waiting and returns it, or signals
  KONBINI.LIB.SQLITE:DATABASE-LOCK-HELD or another ERROR; the default is
  KONBINI.LIB.SQLITE:ACQUIRE-DATABASE-LOCK!.
- JITTER: a function of no arguments returning a real number from 0 up to
  but not including 1; every service constructor receives it (see
  MAKE-SERVICE-SPEC). The default draws four octets from RANDOM-OCTETS, as a
  big-endian integer, and divides by 2^32; it draws nothing until it is
  called.
- LISTEN-FUNCTION: a function of three arguments, (HANDLER SETTINGS CONTEXT),
  that brings a listener up and returns a stop function, as
  MAKE-LISTEN-FUNCTION describes it; the default is what that returns, the
  real listener. HANDLER is a function of one argument, as START-LISTENER!
  describes it, that calls HANDLE-ARRIVAL! on this application; SETTINGS is a fresh property
  list (:ADDRESS :PORT :MAX-THREADS :IO-TIMEOUT-SECONDS) of the four
  application.listener keys; CONTEXT is the startup context. A test passes a
  fake, and calls HANDLE-REQUEST! itself.
- ON-EVENT: a function called as (funcall on-event LEVEL CODE &rest FIELDS)
  for each event the application reports: LEVEL a KONBINI.LIB.LOGGING level,
  CODE an event code, FIELDS a property list of field names and values that
  are strings, integers, :TRUE or :FALSE. It is called from any thread and
  never while the application's record mutex or the admission gate's mutex
  is held; the default does nothing. START-APPLICATION! and STOP-APPLICATION!
  report from a thread that holds the lifecycle mutex they take, so a function
  that calls either of them from ON-EVENT waits for itself: do not. An ERROR
  that it signals is not handled: it leaves the operation that reported.
  The events, with their levels and fields:

  | :INFO \"application_running\" | after APP-04 |
  | :INFO \"deletion_repaired\" \"action\" A \"operation_id\" O | the reconciliation of a start repaired a deletion, right after the commit: A is \"readmitted\", \"tombstone_recorded\", or \"purged\" with \"participant\" P besides; O is the operation that the receipt or the tombstone names |
  | :INFO \"deletions_reconciled\" \"readmitted\" R \"tombstones_recorded\" T \"purged\" P | their numbers, once after such a reconciliation, one that failed too; not when nothing was repaired |
  | :WARN \"unknown_subject_data\" \"subjects\" T | a start found data of subjects that the service with the tombstones does not know: T is \"archives=1,reader=0\" (ADR 0012). The start goes on |
  | :INFO \"shutdown_started\" \"cause\" C | C is \"stop_request\" (APP-09) or \"worker_terminal\" (STOP-APPLICATION! continuing after APP-10) |
  | :WARN \"worker_failure\" \"service\" S \"worker\" W \"critical\" B | REPORT-WORKER-EVENT!, after its mutex was released |
  | :ERROR \"worker_terminal\" and the same fields | likewise |
  | :ERROR \"request_failed\" \"service\" S \"request_id\" I | a request could not be answered: 500; \"problem_code\" and \"problem_fault\" besides when a refusal's code is \"undeclared\" or \"foreign\", or its extension members are not the code's: \"undeclared_member\" or \"missing_member\" |
  | :WARN \"request_busy\" and the same fields, with \"condition\" C | a database stayed busy, or no connection came free in time: 503. S of this event and of \"request_failed\" is the service that failed: the one that authenticates when it was authentication |
  | :WARN or :ERROR \"authentication_unavailable\" \"service\" S \"request_id\" I | the service S, which authenticates, could not be asked: 503; \"condition\" besides when its authenticator signalled one. :ERROR when S is running and its database cannot be used |
  | :WARN \"origin_refused\" \"service\" S \"request_id\" I \"reason\" R | a session's unsafe request to an operation of S was refused for its Origin: R is \"absent\" or \"mismatch\" |
  | :WARN \"readiness_degraded\" \"service\" S \"reasons\" R | /health/ready found S degraded, and before it was not, or for other reasons |
  | :INFO \"readiness_recovered\" \"service\" S | /health/ready found S, reported degraded, no longer so |
  | :INFO \"request_completed\" | each request (see HANDLE-REQUEST!) |
  | :INFO \"client_request_id\" | a client's own identifier, recorded apart |
  | :WARN \"server_warning\" | a warning on a request thread |
  | :INFO \"response_write_failed\" | a response could not be written |
  | :ERROR \"server_answer_failed\" | an answer in the server's place failed: empty body |
  | :ERROR \"listener_stop_failed\" | the listener's stop function answered false or signalled |

  B is :TRUE or :FALSE.

- WALL-CLOCK: a function of no arguments returning Unix milliseconds, which
  request identifiers carry and the handler factories are given. CLOCK is
  monotonic and cannot serve.
- PROBLEMS: the problem catalog as plain data (APPLICATION-PROBLEMS), read at
  startup step 2.
- BASE: the octets of the base document, composed with the fragments of the
  enabled capabilities at startup step 2 (ADR 0008); the default is the
  compiled-in APPLICATION-BASE-DOCUMENT.
- BUILD-VERSION: a non-empty string, the composed document's info.version; the
  default \"0.0.0-dev\" is a build with no release version.
- AUTHENTICATOR: NIL, the default, for the authenticator of the profile: that of
  the enabled service that has one, else one that denies every request (see
  authentication.lisp). A test gives a function, which is used in its place; the
  checks the application makes after it, Origin among them, are made all the
  same, and its private value goes to the operations of the enabled
  authenticating service alone.

TYPE-ERROR for an argument of another type."
  (check-type profile profile)
  (check-type configuration konbini.lib.config:effective-config)
  (check-type clock function)
  (check-type random-octets (or null function))
  (check-type lock-function (or null function))
  (check-type jitter (or null function))
  (check-type listen-function (or null function))
  (check-type on-event (or null function))
  (check-type wall-clock function)
  (check-type authenticator (or null function))
  (check-type base (vector (unsigned-byte 8)))
  (check-type build-version (and string (not (string 0)) (satisfies %scalar-text?)))
  (%make-application-runtime
   :base base :build-version (copy-seq build-version)
   :wall-clock wall-clock :problems problems :authenticator authenticator
   :listen-function (or listen-function (make-listen-function))
   :on-event (or on-event (lambda (level code &rest fields)
                            (declare (ignore level code fields))
                            (values)))
   :profile profile :configuration configuration :clock clock
   :random-octets (or random-octets #'konbini.lib.random:random-octets)
   :lock-function (or lock-function #'konbini.lib.sqlite:acquire-database-lock!)
   :jitter (or jitter (%default-jitter (or random-octets #'konbini.lib.random:random-octets)))))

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
  "The (NAME . KINDS) of APPLICATION: first its own entry
(\"application\" . KINDS), when it has kinds, then every service that still
holds a handle, in construction order. The caller holds the record mutex."
  (append (let ((kinds (application-runtime-unreleased-kinds application)))
            (and kinds (list (cons "application" (copy-list kinds)))))
          (mapcan (lambda (entry)
                    (let ((kinds (konbini.lib.lifecycle:ledger-held-kinds
                                  (service-runtime-ledger entry))))
                      (and kinds (list (cons (service-runtime-name entry) kinds)))))
                  (reverse (application-runtime-registry application)))))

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
is 0 only when the final report is complete and no row records a failure. A
failure recorded with no row (REPORT-THREAD-FAILURE! before a start) does
not change it: SERVE! makes the process's status nonzero then."
  (check-type application application-runtime)
  (let ((state (application-state application)))
    (unless (eq state :stopped)
      (error 'application-not-stopped :state state)))
  (konbini.lib.lifecycle:exit-status
   (application-rows application)
   :release-error-during-abort? (application-runtime-release-error-during-abort? application)))
