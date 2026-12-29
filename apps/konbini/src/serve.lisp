;;;; The `serve` command (ADR 0007, "Startup and partial-failure ordering"
;;;; and "Request admission and bounded shutdown"): the signal adapter, the
;;;; wait for the shutdown request, and the process edge around the
;;;; coordinator. Shell code.
;;;;
;;;; process.lisp holds what ADR 0015 adds at the process edge: the streams,
;;;; the random state, the heap check, the collector's hook and the failure
;;;; hook. Work package 11b adds the other commands.

(in-package #:konbini.app)

;;; The signal adapter. The raw signal path does one thing: it adds one to a
;;; counter. It takes no lock, allocates nothing, logs nothing and calls
;;; nothing of the application (ADR 0007: "The raw signal path does not close
;;; a listener, acquire application or service locks ..."). An ordinary
;;; thread, the relay, carries each counted signal to REQUEST-STOP!.

(defstruct (signal-box (:constructor make-signal-box ()) (:copier nil)
                       (:predicate signal-box?))
  "The count of termination signals a process has received. MAKE-SIGNAL-BOX
makes a fresh one at 0."
  (count 0 :type sb-ext:word))

(defun note-signal! (box)
  "Add one to BOX's count, atomically, and do nothing else. This is the whole
of what a signal handler does; a test calls it in place of a signal. Return no
value."
  (check-type box signal-box)
  (sb-ext:atomic-incf (signal-box-count box))
  (values))

(defun signals-noted (box)
  "The count of BOX."
  (check-type box signal-box)
  (signal-box-count box))

(defun install-signal-handlers! (box)
  "Make SIGTERM and SIGINT call NOTE-SIGNAL! on BOX, with
SB-SYS:ENABLE-INTERRUPT, and return no value. It changes the process's signal
handling, which is global: the toplevel of the executable calls it once, for
`serve`, and no test in the test image calls it (the process tests cover
it)."
  (check-type box signal-box)
  (flet ((handler (signal information context)
           (declare (ignore signal information context))
           (note-signal! box)))
    (sb-sys:enable-interrupt sb-unix:sigterm #'handler)
    (sb-sys:enable-interrupt sb-unix:sigint #'handler))
  (values))

(defstruct (signal-relay (:constructor %make-signal-relay) (:copier nil)
                         (:predicate signal-relay?))
  "A running or stopped relay. Use the exported functions."
  (thread nil)
  (stop? nil))

;;; The relay's thread

(defun %relay-signals! (relay box application on-look)
  "The body of the relay's thread: every 20 ms, call REQUEST-STOP! on
APPLICATION once for each signal BOX counted since the last look, then call
ON-LOOK. The request to stop is read before the count, so a signal counted
before STOP-SIGNAL-RELAY! was called is relayed by the last look, which is
made after the request is seen. Run only as the relay's thread."
  (nlet look ((relayed 0))
    (let* ((stopping? (signal-relay-stop? relay))
           (counted (signals-noted box)))
      (dotimes (n (- counted relayed))
        (request-stop! application))
      (funcall on-look)
      (unless stopping?
        (sleep 0.02)
        (look counted)))))

(defun start-signal-relay! (box application &key (on-look (constantly nil)))
  "Start the relay of BOX to APPLICATION and return it: one thread, named
\"konbini signal relay\", that looks at BOX's count every 20 ms and calls
REQUEST-STOP! on APPLICATION once for each signal counted since its last
look, however many arrived between two looks. So the first signal is the
shutdown request (APP-08 before :RUNNING, the wake of the wait in :RUNNING),
and each later one is recorded as the tables say (APP-13, APP-16) and
re-enters nothing. Signals counted before the relay started are relayed at its
first look. ON-LOOK, a function of no arguments, is called on the relay's
thread at the end of every look, the last one included: it is how the other
things a handler or a hook may only count (a failed thread, a collection)
reach an ordinary thread. An ERROR it signals ends the relay's thread; in the
executable the relay is one of the threads whose failure ends the process."
  (check-type box signal-box)
  (check-type application application-runtime)
  (check-type on-look function)
  (let ((relay (%make-signal-relay)))
    (setf (signal-relay-thread relay)
          (sb-thread:make-thread (lambda () (%relay-signals! relay box application on-look))
                                 :name "konbini signal relay"))
    relay))

(defun signal-relay-thread-of (relay)
  "The thread of RELAY."
  (check-type relay signal-relay)
  (signal-relay-thread relay))

(defun stop-signal-relay! (relay)
  "Ask RELAY's thread to end and wait until it has; signals counted before
the call are relayed first. Return no value. A second call does nothing."
  (check-type relay signal-relay)
  ;; Only the first call sees NIL here, so only it waits for the thread.
  (unless (sb-ext:compare-and-swap (signal-relay-stop? relay) nil t)
    (sb-thread:join-thread (signal-relay-thread relay) :default nil))
  (values))

;;; Running one application

(defun run-application! (application &key began-ms)
  "Run APPLICATION, which must be :NEW, on the calling thread until it is
:STOPPED, and return its exit status (APPLICATION-EXIT-STATUS).

1. START-APPLICATION! with BEGAN-MS.
2. Unless that left it :STOPPED: WAIT-FOR-STOP-REQUEST!, which returns when a
   shutdown is requested (REQUEST-STOP!, from the signal relay or a test) or
   when a readiness-critical worker's terminal condition or a thread's
   failure has made the application :DRAINING (APP-10).
3. STOP-APPLICATION!, at once: APP-10 has already set the shutdown deadline.

When START-APPLICATION! left it :STOPPED (a failed or aborted start), steps 2
and 3 are skipped: cleanup has run. A start can also return :DRAINING, when
APP-10 was applied just after it reached :RUNNING: step 2 then returns at
once and step 3 carries that shutdown out. It handles no condition."
  (check-type application application-runtime)
  (check-type began-ms (or null integer))
  (unless (eq :stopped (start-application! application :began-ms began-ms))
    (wait-for-stop-request! application)
    (stop-application! application))
  (application-exit-status application))

;;; The command

;;; The log of `serve`

(defun %make-sink (writer level)
  "A sink on WRITER, a stream writer, that passes events at or above LEVEL."
  (konbini.lib.logging:make-sink
   level #'%wall-clock-ms
   (lambda (line) (konbini.lib.logging:write-line! writer line))))

(defun %joined (strings)
  "STRINGS joined by commas."
  (format nil "~{~A~^,~}" strings))

(defun %log-configuration-problems! (sink problems)
  "Log PROBLEMS, the problems of an INVALID-CONFIGURATION, to SINK: their
number, then the class and the names of each. No value is logged."
  (konbini.lib.logging:log-event! sink :error "configuration_invalid"
                                  "problems" (length problems))
  (dolist (problem problems)
    (apply #'konbini.lib.logging:log-event!
           sink :error "configuration_problem"
           "class" (string-downcase (symbol-name (konbini.lib.config:config-problem-class problem)))
           "names" (%joined (konbini.lib.config:config-problem-names problem))
           (let ((limit (konbini.lib.config:config-problem-limit problem)))
             (if limit (list "limit" limit) '()))))
  (values))

(defun %log-final-report! (sink application status signal-box failure-box writer)
  "Log the event \"application_stopped\" of APPLICATION, which is :STOPPED
with exit status STATUS, to SINK."
  (let ((report (application-final-report application))
        (observations (process-observations writer)))
    (konbini.lib.logging:log-event!
     sink (if (zerop status) :info :error) "application_stopped"
     "exit_status" status
     "complete" (if (final-report-complete? report) :true :false)
     "failures" (%joined (mapcar (lambda (failure)
                                   (format nil "~A:~A" (car failure) (cdr failure)))
                                 (final-report-failures report)))
     "aborts" (%joined (final-report-aborts report))
     "unreleased" (%joined (mapcar (lambda (entry)
                                     (format nil "~A:~{~(~A~)~^+~}" (car entry) (cdr entry)))
                                   (final-report-unreleased report)))
     "stop_requests" (signals-noted signal-box)
     "thread_failures" (failures-noted failure-box)
     "dropped_lines" (getf observations :dropped-lines)
     "gc_time_ms" (getf observations :gc-time-ms)
     "heap_bytes" (getf observations :heap-bytes)))
  (values))

(defun %relay-failures! (failure-box application relayed)
  "Call REPORT-THREAD-FAILURE! on APPLICATION once for each failure
FAILURE-BOX counted beyond RELAYED, a cons whose car is the count already
relayed, and bring the car up to date. Run only on the relay's thread."
  (let ((counted (failures-noted failure-box)))
    (dotimes (n (- counted (car relayed)))
      (report-thread-failure! application))
    (setf (car relayed) counted))
  (values))

(defun %serve-configured! (profile configuration writer signal-box failure-box gc-box
                           clock listen-function began-ms facts)
  "Steps 4 to 7 of SERVE!: run an application of PROFILE and CONFIGURATION,
logging through WRITER, and return the exit status."
  (let* ((sink (%make-sink writer (configured-log-level configuration)))
         (application (progn
                        (when facts
                          (konbini.lib.logging:log-event!
                           sink :info "application_starting"
                           "version" (build-facts-version facts)
                           "profile" (build-facts-profile facts)
                           "revision" (build-facts-revision facts)))
                        (make-application
                       profile configuration
                       :clock clock
                       :build-version (if facts (build-facts-version facts) "0.0.0-dev")
                       :listen-function listen-function
                       :on-event (lambda (level code &rest fields)
                                   (apply #'konbini.lib.logging:log-event!
                                          sink level code fields)))))
         (relayed (list 0))
         (relay (start-signal-relay! signal-box application
                                     :on-look (lambda ()
                                                (%relay-failures! failure-box application
                                                                  relayed)
                                                (log-collections! gc-box sink))))
         (status (unwind-protect
                      (progn
                        (arm-failure-box! failure-box
                                          (list sb-thread:*current-thread*
                                                (signal-relay-thread-of relay)))
                        (run-application! application :began-ms began-ms))
                   (disarm-failure-box! failure-box)
                   (stop-signal-relay! relay)))
         ;; The rows give 0 for a thread that failed before any row could
         ;; say so: a process in which a thread failed never exits 0.
         (status (if (zerop (failures-noted failure-box)) status (max 1 status))))
    (%log-final-report! sink application status signal-box failure-box writer)
    status))

(defun serve! (profile &key (environment #'sb-ext:posix-environ)
                         (output *standard-output*)
                         (signal-box (make-signal-box))
                         (install-signal-handlers? t)
                         (clock #'monotonic-ms)
                         listen-function
                         (heap-bytes (sb-ext:dynamic-space-size))
                         (failure-box (make-failure-box))
                         (gc-box (make-gc-box (gc-total-ms)))
                         facts)
  "Run the `serve` command for PROFILE, a PROFILE, on the calling thread, and
return the exit status of the process, an integer. It does not exit.

- ENVIRONMENT: the source MAKE-ENVIRONMENT-READER and MAKE-SECRET-RESOLVER
  take.
- OUTPUT: the stream of the log. One KONBINI.LIB.LOGGING stream writer is
  made on it, here and so at run time, and everything this function and the
  application log goes through it: one JSON event per line and nothing else.
- SIGNAL-BOX and INSTALL-SIGNAL-HANDLERS?: the box the relay reads; when
  INSTALL-SIGNAL-HANDLERS? is true INSTALL-SIGNAL-HANDLERS! is called on it
  before anything else, so a signal that arrives while the configuration is
  read is already counted. A test passes NIL and calls NOTE-SIGNAL!.
- CLOCK: the application's clock.
- LISTEN-FUNCTION: as MAKE-APPLICATION takes it; NIL for the default.
- HEAP-BYTES: the size of the running heap, in bytes.
- FAILURE-BOX: the box the process's failure hook counts failed threads in
  (MAKE-FAILURE-HOOK). SERVE! installs no hook: the toplevel does.
- GC-BOX: the box the collector's hook records in (INSTALL-GC-HOOK!).
  SERVE! installs no hook either.

In order:

1. The signal handlers, then the time on CLOCK: the startup deadline counts
   from here (ADR 0007, step 1).
2. ASSEMBLE-PROFILE-CONFIGURATION of PROFILE with the reader and the resolver.
   On INVALID-CONFIGURATION it logs, at :ERROR, one event
   \"configuration_invalid\" with the field \"problems\", the number of
   problems, then one event \"configuration_problem\" for each, with the
   fields \"class\" (the problem's class, lowercase) and \"names\" (its names
   joined by a comma), and \"limit\", the limit in octets, for a secret over
   it; it constructs nothing and returns 1. No value of any
   variable is logged, valid or not.
3. The heap check (ADR 0015, \"Heap size\"): when application.runtime.heap-mb
   is not the size of HEAP-BYTES in MiB, it logs, at :ERROR, the event
   \"heap_mismatch\" with the fields \"configured_mb\" and \"running_mb\",
   constructs nothing and returns 1.
4. The sink's minimum level is CONFIGURED-LOG-LEVEL of the configuration.
   Until the configuration is valid it is :INFO. With FACTS, the BUILD-FACTS
   of the executable, it then logs, at :INFO, the event
   \"application_starting\" with the fields \"version\", \"profile\" and
   \"revision\" (ADR 0015, \"Release\"); without, as a test calls it, no such
   event.
5. MAKE-APPLICATION with the clock, the listen function and an ON-EVENT that
   logs each event the application reports, with its level, code and fields.
6. The signal relay, then RUN-APPLICATION! with the time of step 1, then the
   relay is stopped, in the cleanup of an UNWIND-PROTECT. While the
   application runs FAILURE-BOX is armed with the calling thread and the
   relay's, so an ERROR that ends any other thread is counted there and the
   relay calls REPORT-THREAD-FAILURE! for it: a coordinated shutdown. At
   every look the relay also logs the collections of GC-BOX whose pause is
   above the threshold, as \"gc_pause\". When FAILURE-BOX counted any failure,
   before, during or after the run, the exit status is at least 1.
7. One last event, \"application_stopped\", at :INFO when the exit status is
   0 and at :ERROR otherwise, with the fields

   | \"exit_status\" | the integer |
   | \"complete\" | :TRUE or :FALSE: FINAL-REPORT-COMPLETE? |
   | \"failures\" | the failures as \"component:reason\" joined by commas, \"\" when none |
   | \"aborts\" | the aborted services' names joined by commas |
   | \"unreleased\" | each as \"name:kind+kind\" (kinds lowercase), joined by commas |
   | \"stop_requests\" | the number of signals the box counted |
   | \"thread_failures\" | the number of failed threads FAILURE-BOX counted |
   | \"dropped_lines\" | the lines the log's writer dropped |
   | \"gc_time_ms\" | the collector's cumulative time |
   | \"heap_bytes\" | the bytes of the heap in use |

   and it returns the exit status.

It handles INVALID-CONFIGURATION and nothing else."
  (check-type profile profile)
  (check-type environment function)
  (check-type output stream)
  (check-type signal-box signal-box)
  (check-type clock function)
  (check-type listen-function (or null function))
  (check-type heap-bytes (integer 1))
  (check-type failure-box failure-box)
  (check-type gc-box gc-box)
  (check-type facts (or null build-facts))
  (when install-signal-handlers?
    (install-signal-handlers! signal-box))
  (let* ((began-ms (funcall clock))
         (writer (konbini.lib.logging:make-stream-writer output))
         (configuration (handler-case
                            (assemble-profile-configuration
                             profile
                             :reader (make-environment-reader environment)
                             :resolver (make-secret-resolver environment))
                          (konbini.lib.config:invalid-configuration (condition)
                            (%log-configuration-problems!
                             (%make-sink writer :info)
                             (konbini.lib.config:invalid-configuration-problems condition))
                            nil)))
         (configured-mb (and configuration
                             (konbini.lib.config:config-value
                              configuration "application.runtime.heap-mb"))))
    (cond ((null configuration) 1)
          ((heap-mismatch? configured-mb heap-bytes)
           (konbini.lib.logging:log-event!
            (%make-sink writer :info) :error "heap_mismatch"
            "configured_mb" configured-mb "running_mb" (running-heap-mb heap-bytes))
           1)
          (t
           (%serve-configured! profile configuration writer signal-box failure-box gc-box
                               clock listen-function began-ms facts)))))
