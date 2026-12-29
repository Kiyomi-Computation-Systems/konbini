(in-package #:konbini.app.tests)

;;;; The signal box and the signal relay (ADR 0007, "Request admission and
;;;; bounded shutdown"). The tests call NOTE-SIGNAL! in place of a signal and
;;;; never install a signal handler.

;;; Helpers

(defun relay-threads ()
  "The live threads named \"konbini signal relay\"."
  (remove-if-not (lambda (thread) (equal "konbini signal relay" (sb-thread:thread-name thread)))
                 (sb-thread:list-all-threads)))

(defun relay-row-count (application row)
  "How many rows ROW, a string, APPLICATION has applied."
  (count row (application-rows application) :test #'string=))

(defun relay-stopped-application ()
  "A fresh application that STOP-APPLICATION! left :STOPPED."
  (let ((application (dp-application)))
    (stop-application! application)
    application))

(defmacro with-relay ((relay box application) &body body)
  "Run BODY with RELAY bound to a started relay of BOX to APPLICATION, and
stop it afterwards."
  `(let ((,relay (start-signal-relay! ,box ,application)))
     (unwind-protect (progn ,@body)
       (stop-signal-relay! ,relay))))

;;; The box

(define-test relay-a-box-starts-at-zero-and-counts-each-note
  (let ((box (make-signal-box)))
    (true (signal-box? box))
    (is = 0 (signals-noted box))
    (is equal '() (multiple-value-list (note-signal! box)))
    (is = 1 (signals-noted box))
    (note-signal! box)
    (note-signal! box)
    (is = 3 (signals-noted box))))

(define-test relay-a-box-is-refused-when-it-is-not-one
  (fail (signals-noted 3) 'type-error)
  (fail (start-signal-relay! (make-signal-box) 3) 'type-error)
  (fail (start-signal-relay! 3 (dp-application)) 'type-error)
  (fail (stop-signal-relay! 3) 'type-error))

(define-test relay-eight-threads-noting-a-thousand-signals-each-count-exactly-8000
  (let* ((box (make-signal-box))
         (threads (mapcar (lambda (index)
                            (declare (ignore index))
                            (sb-thread:make-thread
                             (lambda () (dotimes (i 1000) (note-signal! box)))
                             :name "relay noter"))
                          '(1 2 3 4 5 6 7 8))))
    (mapc #'sb-thread:join-thread threads)
    (is = 8000 (signals-noted box))))

;;; The relay

(define-test relay-one-signal-before-running-is-the-shutdown-request
  (let ((box (make-signal-box)) (application (dp-application)))
    (with-relay (relay box application)
      (note-signal! box))
    ;; The request made before START-APPLICATION! is applied by it as APP-08.
    (false (member "APP-08" (application-rows application) :test #'string=))
    (is eq :stopped (start-application! application))
    (true (member "APP-08" (application-rows application) :test #'string=))))

(define-test relay-without-a-signal-requests-nothing
  (let ((box (make-signal-box)) (application (dp-application)))
    (with-relay (relay box application)
      (sleep 0.1))
    (is eq :running (start-application! application))
    (false (member "APP-08" (application-rows application) :test #'string=))
    (stop-application! application)))

(define-test relay-three-signals-together-give-three-rows-on-a-stopped-application
  (let* ((box (make-signal-box)) (application (relay-stopped-application))
         (before (relay-row-count application "APP-16")))
    (with-relay (relay box application)
      (note-signal! box)
      (note-signal! box)
      (note-signal! box)
      (true (dp-wait-until (lambda () (= (+ before 3) (relay-row-count application "APP-16")))))
      (sleep 0.1)
      (is = (+ before 3) (relay-row-count application "APP-16")))))

(define-test relay-three-signals-apart-give-three-rows-on-a-stopped-application
  (let* ((box (make-signal-box)) (application (relay-stopped-application))
         (before (relay-row-count application "APP-16")))
    (with-relay (relay box application)
      (dotimes (n 3)
        (note-signal! box)
        (true (dp-wait-until (lambda ()
                               (= (+ before n 1) (relay-row-count application "APP-16")))))
        (sleep 0.05))
      (is = (+ before 3) (relay-row-count application "APP-16")))))

(define-test relay-signals-noted-before-the-relay-starts-are-relayed
  (let* ((box (make-signal-box)) (application (relay-stopped-application))
         (before (relay-row-count application "APP-16")))
    (note-signal! box)
    (note-signal! box)
    (with-relay (relay box application)
      (true (dp-wait-until (lambda () (= (+ before 2) (relay-row-count application "APP-16")))))
      (sleep 0.1)
      (is = (+ before 2) (relay-row-count application "APP-16")))))

(define-test relay-stopping-it-relays-what-was-counted-before-the-call
  (dotimes (round 5)
    (let* ((box (make-signal-box)) (application (relay-stopped-application))
           (before (relay-row-count application "APP-16"))
           (relay (start-signal-relay! box application)))
      ;; Let the relay look once and go to sleep, so that these signals are
      ;; waiting for the next look when the stop call comes.
      (sleep 0.05)
      (note-signal! box)
      (note-signal! box)
      (note-signal! box)
      (stop-signal-relay! relay)
      (is = (+ before 3) (relay-row-count application "APP-16")))))

(define-test relay-stopping-it-ends-its-thread
  (let ((threads-before (sb-thread:list-all-threads))
        (box (make-signal-box)) (application (relay-stopped-application)))
    (is = 0 (length (relay-threads)))
    (let ((relay (start-signal-relay! box application)))
      (true (signal-relay? relay))
      (is = 1 (length (relay-threads)))
      (is = 1 (length (set-difference (sb-thread:list-all-threads) threads-before)))
      (is equal '() (multiple-value-list (stop-signal-relay! relay)))
      ;; By name at once, so a stop that does not wait is seen; then every
      ;; new thread, waited for, so one of another name is too.
      (is = 0 (length (relay-threads)))
      (is equal '() (ls-threads-left threads-before)))))

(define-test relay-a-second-stop-does-nothing
  (let* ((box (make-signal-box)) (application (relay-stopped-application))
         (before (relay-row-count application "APP-16"))
         (relay (start-signal-relay! box application)))
    (note-signal! box)
    (stop-signal-relay! relay)
    (is = (+ before 1) (relay-row-count application "APP-16"))
    (is equal '() (multiple-value-list (stop-signal-relay! relay)))
    (is = (+ before 1) (relay-row-count application "APP-16"))
    (is = 0 (length (relay-threads)))))

(define-test relay-a-relay-does-not-count-a-signal-twice
  (let* ((box (make-signal-box)) (application (relay-stopped-application))
         (before (relay-row-count application "APP-16")))
    (with-relay (relay box application)
      (note-signal! box)
      (true (dp-wait-until (lambda () (= (+ before 1) (relay-row-count application "APP-16")))))
      (sleep 0.1))
    (is = (+ before 1) (relay-row-count application "APP-16"))))

(define-test relay-two-relays-keep-their-own-counts
  (let* ((box-a (make-signal-box)) (box-b (make-signal-box))
         (application-a (relay-stopped-application))
         (application-b (relay-stopped-application))
         (before-a (relay-row-count application-a "APP-16"))
         (before-b (relay-row-count application-b "APP-16")))
    (note-signal! box-a)
    (note-signal! box-b)
    (note-signal! box-b)
    (let ((relay-a (start-signal-relay! box-a application-a))
          (relay-b (start-signal-relay! box-b application-b)))
      (stop-signal-relay! relay-a)
      (stop-signal-relay! relay-b))
    (is = (+ before-a 1) (relay-row-count application-a "APP-16"))
    (is = (+ before-b 2) (relay-row-count application-b "APP-16"))))

(define-test relay-looks-often-enough-to-relay-a-signal-within-a-fraction-of-a-second
  (let* ((box (make-signal-box)) (application (relay-stopped-application))
         (before (relay-row-count application "APP-16")))
    (with-relay (relay box application)
      ;; Past the first look, so the signal waits for the next one (every 20 ms).
      (sleep 0.1)
      (note-signal! box)
      (true (dp-wait-until (lambda () (= (+ before 1) (relay-row-count application "APP-16")))
                           0.3)))))

;;; RUN-APPLICATION! and SERVE! (work package 10). No test here installs a
;;; signal handler: a test calls NOTE-SIGNAL!, and the process tests of
;;; scripts/tests/serve-test.sh send the real signals.

(alexandria:define-constant +sv-heap-bytes+ (* 1024 1024 1024)
  :documentation "The heap the tests tell SERVE! it runs in: the default of
application.runtime.heap-mb. The test image's own heap is whatever SBCL
defaults to.")

(defun sv-lines (stream-or-string)
  "The lines of a log, as a list of strings."
  (let ((text (if (stringp stream-or-string)
                  stream-or-string
                  (get-output-stream-string stream-or-string))))
    (with-input-from-string (in text)
      (do ((line (read-line in nil) (read-line in nil))
           (lines '() (cons line lines)))
          ((null line) (nreverse lines))))))

(defun sv-json-line? (line)
  "True when LINE has the shape of one encoded event."
  (and (> (length line) 2)
       (char= #\{ (char line 0))
       (char= #\} (char line (1- (length line))))
       (search "\"event\":\"" line)
       (search "\"level\":\"" line)
       t))

(defun sv-line-with (lines code)
  "The first of LINES that is the event CODE, or NIL."
  (find-if (lambda (line) (search (format nil "\"event\":\"~A\"" code) line)) lines))

(defun sv-relay-threads ()
  (count-if (lambda (thread) (string= "konbini signal relay" (sb-thread:thread-name thread)))
            (sb-thread:list-all-threads)))

(defun sv-serve-thread (output box &rest entries)
  "A thread that runs SERVE! for DP-PROFILE with the environment ENTRIES,
writing its log to OUTPUT and reading BOX; its result is the exit status."
  (dp-safe-thread (lambda ()
                    (serve! (dp-profile)
                            :environment (lambda () (st-entries entries))
                            :output output
                            :signal-box box
                            :install-signal-handlers? nil
                            :heap-bytes +sv-heap-bytes+
                            :listen-function (dp-null-listen-function)))
                  "sv serve"))

(define-test serve-run-application-returns-the-exit-status-after-a-stop-request
  (let* ((application (dp-application))
         (thread (dp-safe-thread (lambda () (run-application! application)) "sv run")))
    (true (dp-wait-until (lambda () (eq :running (application-state application)))))
    ;; It waits: nothing stops the application by itself
    (sleep 0.1)
    (is eq :running (application-state application))
    (request-stop! application)
    (is eql 0 (sb-thread:join-thread thread :default :timeout :timeout 10))
    (is eq :stopped (application-state application))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-09" "APP-11" "APP-14")
        (application-rows application))))

(define-test serve-run-application-of-a-failed-start-returns-nonzero-without-waiting
  (let* ((application (dp-application-with
                       :listen-function (lambda (handler settings context)
                                          (declare (ignore handler settings context))
                                          (error 'listener-start-failed :reason :bind-failed))))
         (thread (dp-safe-thread (lambda () (run-application! application)) "sv run")))
    (is eql 1 (sb-thread:join-thread thread :default :timeout :timeout 10))
    (is eq :stopped (application-state application))))

(defun sv-application-reporting-when-running (report)
  "A fresh application of DP-PROFILE that calls REPORT, a function of the
application, when it reports application_running: after APP-04 and before
START-APPLICATION! reads the state it returns."
  (let* ((profile (dp-profile))
         (configuration (st-assemble-profile-configuration profile :reader (lambda () '())))
         (cell (list nil))
         (application
           (make-application profile configuration
                             :listen-function (dp-null-listen-function)
                             :on-event (lambda (level code &rest fields)
                                         (declare (ignore level fields))
                                         (when (string= code "application_running")
                                           (funcall report (car cell)))
                                         (values)))))
    (setf (car cell) application)
    application))

(defun sv-shut-down-from-running? (application)
  "Assert that APPLICATION, run on another thread, ends :STOPPED with status 1
by the rows of a failure in :RUNNING."
  (let ((thread (dp-safe-thread (lambda () (run-application! application)) "sv run")))
    (is eql 1 (sb-thread:join-thread thread :default :timeout :timeout 10))
    (is eq :stopped (application-state application))
    (is equal '("APP-01" "APP-02" "APP-03" "APP-04" "APP-10" "APP-11" "APP-14")
        (application-rows application))))

(define-test serve-a-thread-failure-just-after-running-is-a-coordinated-shutdown
  ;; The failure lands between APP-04 and the start's last look at the state:
  ;; the start returns :DRAINING, and the shutdown must still be carried out.
  (sv-shut-down-from-running?
   (sv-application-reporting-when-running #'report-thread-failure!)))

(define-test serve-a-worker-s-terminal-condition-just-after-running-is-a-coordinated-shutdown
  (sv-shut-down-from-running?
   (sv-application-reporting-when-running
    (lambda (application)
      (report-worker-event! application "held" :worker-terminal "w" t)))))

(define-test serve-run-application-passes-began-ms-on
  ;; A start that began longer ago than the startup deadline allows fails.
  (let ((application (dp-application)))
    (is eql 1 (run-application! application :began-ms (- (monotonic-ms) 3600000)))
    (true (member "APP-06" (application-rows application) :test #'string=))))

(define-test serve-runs-until-a-signal-and-logs-one-event-per-line
  (let* ((output (make-string-output-stream))
         (box (make-signal-box))
         (relays (sv-relay-threads))
         (thread (sv-serve-thread output box))
         (seen ""))
    (true (dp-wait-until
           (lambda ()
             (setf seen (concatenate 'string seen (get-output-stream-string output)))
             (search "application_running" seen))))
    (note-signal! box)
    (note-signal! box)
    (is eql 0 (sb-thread:join-thread thread :default :timeout :timeout 10))
    (let* ((lines (sv-lines (concatenate 'string seen (get-output-stream-string output))))
           (last-line (first (last lines))))
      (true (every #'sv-json-line? lines) "every line is one event")
      (true (sv-line-with lines "application_running"))
      (true (sv-line-with lines "shutdown_started"))
      (is eq last-line (sv-line-with lines "application_stopped"))
      (true (search "\"level\":\"info\"" last-line))
      (true (search "\"exit_status\":0" last-line))
      (true (search "\"complete\":true" last-line))
      (true (search "\"failures\":\"\"" last-line))
      (true (search "\"aborts\":\"\"" last-line))
      (true (search "\"unreleased\":\"\"" last-line))
      (true (search "\"stop_requests\":2" last-line)))
    (is = relays (sv-relay-threads) "the relay's thread has ended")))

(define-test serve-reports-the-build-before-the-application-starts
  ;; ADR 0015, "Release": the binary reports its source revision at startup.
  (multiple-value-bind (status lines)
      (sv-run (list :facts (make-build-facts :version "1.2.3" :profile "spine"
                                             :revision "0123abc"))
              :after-running #'note-signal!)
    (is eql 0 status)
    (let ((line (first lines)))
      (true (search "\"event\":\"application_starting\"" line) "~S" line)
      (true (search "\"level\":\"info\"" line))
      (true (search "\"version\":\"1.2.3\"" line))
      (true (search "\"profile\":\"spine\"" line))
      (true (search "\"revision\":\"0123abc\"" line))))
  ;; Without facts, as the tests call it, no such event
  (multiple-value-bind (status lines) (sv-run '() :after-running #'note-signal!)
    (is eql 0 status)
    (false (sv-line-with lines "application_starting")))
  (fail (serve! (dp-profile) :facts "1.2.3") 'type-error))

(define-test serve-reports-an-invalid-configuration-and-constructs-nothing
  (let* ((output (make-string-output-stream))
         (status (serve! (dp-profile)
                         :environment (lambda ()
                                        (st-entries
                                         (list "KONBINI_NO_SUCH_KEY=sekret-value"
                                               "KONBINI_APPLICATION_LISTENER_PORT=notanumber"
                                               "HOME=/somewhere")))
                         :output output
                         :install-signal-handlers? nil
                            :heap-bytes +sv-heap-bytes+
                         :listen-function (lambda (handler settings context)
                                            (declare (ignore handler settings context))
                                            (error 'listener-start-failed :reason :bind-failed))))
         (text (get-output-stream-string output))
         (lines (sv-lines text)))
    (is eql 1 status)
    (true (every #'sv-json-line? lines))
    (is = 3 (length lines))
    (let ((first-line (first lines)))
      (true (search "\"event\":\"configuration_invalid\"" first-line))
      (true (search "\"level\":\"error\"" first-line))
      (true (search "\"problems\":2" first-line)))
    (true (find-if (lambda (line)
                     (and (search "\"event\":\"configuration_problem\"" line)
                          (search "\"class\":\"unknown-variable\"" line)
                          (search "KONBINI_NO_SUCH_KEY" line)))
                   lines))
    (true (find-if (lambda (line)
                     (and (search "\"class\":\"malformed\"" line)
                          (search "\"names\":\"application.listener.port\"" line)))
                   lines))
    ;; No value of a variable is logged, valid or not
    (false (search "sekret-value" text))
    (false (search "notanumber" text))
    (false (search "/somewhere" text))
    (false (sv-line-with lines "application_stopped"))))

(define-test serve-logs-the-limit-of-a-secret-over-it
  (let* ((output (make-string-output-stream))
         (secret (make-string 4097 :initial-element #\q))
         (status (serve! (dp-profile)
                         :environment
                         (lambda ()
                           (st-entries
                            (list "KONBINI_APPLICATION_CURSOR_KEY_REF=env:SV_BIG"
                                  (format nil "SV_BIG=~A" secret))))
                         :output output
                         :install-signal-handlers? nil
                         :heap-bytes +sv-heap-bytes+
                         :listen-function (dp-null-listen-function)))
         (text (get-output-stream-string output))
         (line (sv-line-with (sv-lines text) "configuration_problem")))
    (is eql 1 status)
    (true (search "\"class\":\"secret-too-large\"" line))
    (true (search "\"names\":\"application.cursor-key-ref\"" line))
    (true (search "\"limit\":4096" line))
    (false (search "qqqq" text))))

(define-test serve-honours-the-configured-log-level
  ;; At error, a clean run logs nothing: every event of it is info.
  (let* ((output (make-string-output-stream))
         (box (make-signal-box))
         (thread (sv-serve-thread output box "KONBINI_APPLICATION_LOG_LEVEL=error")))
    (note-signal! box)
    (is eql 0 (sb-thread:join-thread thread :default :timeout :timeout 10))
    (is string= "" (get-output-stream-string output))))

(define-test serve-a-failed-start-logs-the-failure-at-error-and-returns-1
  (let* ((output (make-string-output-stream))
         (status (serve! (dp-profile)
                         :environment (lambda () (st-entries '()))
                         :output output
                         :install-signal-handlers? nil
                            :heap-bytes +sv-heap-bytes+
                         :listen-function (lambda (handler settings context)
                                            (declare (ignore handler settings context))
                                            (error 'listener-start-failed :reason :bind-failed))))
         (lines (sv-lines output))
         (last-line (first (last lines))))
    (is eql 1 status)
    (true (every #'sv-json-line? lines))
    (true (search "\"event\":\"application_stopped\"" last-line))
    (true (search "\"level\":\"error\"" last-line))
    (true (search "\"exit_status\":1" last-line))
    (true (search "\"failures\":\"application:listener_bind_failed\"" last-line))
    (true (search "\"complete\":true" last-line))))

(define-test serve-a-signal-before-the-start-aborts-it-with-status-0
  ;; ADR 0007 AC 13: a signal counted before the application starts is the
  ;; shutdown request; the start is aborted and cleanup completes.
  (let* ((output (make-string-output-stream))
         (box (make-signal-box)))
    (note-signal! box)
    ;; The relay needs a look before the start reaches APP-04: the listen
    ;; function waits for the request, as a slow bind would.
    (let ((status (serve! (dp-profile)
                          :environment (lambda () (st-entries '()))
                          :output output :signal-box box
                          :install-signal-handlers? nil
                            :heap-bytes +sv-heap-bytes+
                          :listen-function
                          (lambda (handler settings context)
                            (declare (ignore handler settings))
                            (dp-wait-until
                             (lambda ()
                               (funcall (operation-context-stop-requested? context))))
                            (check-operation! context)
                            (constantly t)))))
      (is eql 0 status))
    (let ((last-line (first (last (sv-lines output)))))
      (true (search "\"event\":\"application_stopped\"" last-line))
      (true (search "\"exit_status\":0" last-line)))))

;;; The process edge inside SERVE! (ADR 0015; work package 11a)

(defun sv-run (keys &key after-running entries)
  "Run SERVE! for DP-PROFILE in a thread with the extra keyword arguments
KEYS; once it logged application_running call AFTER-RUNNING, a function of no
arguments, when given. Return its exit status (or :TIMEOUT) and its lines."
  (let* ((output (make-string-output-stream))
         (signal-box (make-signal-box))
         (thread (dp-safe-thread
                  (lambda ()
                    ;; KEYS first: the first of two equal keywords wins.
                    (apply #'serve! (dp-profile)
                           (append keys
                                   (list :environment (lambda () (st-entries entries))
                                         :output output
                                         :signal-box signal-box
                                         :install-signal-handlers? nil
                                         :listen-function (dp-null-listen-function)
                                         :heap-bytes +sv-heap-bytes+))))
                  "sv serve"))
         (seen ""))
    (when after-running
      (true (dp-wait-until
             (lambda ()
               (setf seen (concatenate 'string seen (get-output-stream-string output)))
               (search "application_running" seen))))
      (funcall after-running signal-box))
    (let ((status (sb-thread:join-thread thread :default :timeout :timeout 10)))
      (values status
              (sv-lines (concatenate 'string seen (get-output-stream-string output)))))))

(define-test serve-a-heap-of-another-size-stops-the-start
  ;; ADR 0015 AC 7: nonzero, before anything is constructed or bound.
  (let ((listened? nil))
    (multiple-value-bind (status lines)
        (sv-run (list :heap-bytes (* 512 1024 1024)
                      :listen-function (lambda (handler settings context)
                                         (declare (ignore handler settings context))
                                         (setf listened? t)
                                         (constantly t))))
      (is eql 1 status)
      (false listened?)
      (true (every #'sv-json-line? lines))
      (is = 1 (length lines))
      (let ((line (sv-line-with lines "heap_mismatch")))
        (true line)
        (true (search "\"level\":\"error\"" line))
        (true (search "\"configured_mb\":1024" line))
        (true (search "\"running_mb\":512" line)))
      (false (sv-line-with lines "application_running")))))

(define-test serve-a-heap-of-the-configured-size-starts
  (multiple-value-bind (status lines)
      (sv-run (list :heap-bytes (* 512 1024 1024))
              :entries '("KONBINI_APPLICATION_RUNTIME_HEAP_MB=512")
              :after-running #'note-signal!)
    (is eql 0 status)
    (false (sv-line-with lines "heap_mismatch"))))

(define-test serve-names-the-process-generation-when-running
  (multiple-value-bind (status lines) (sv-run '() :after-running #'note-signal!)
    (is eql 0 status)
    (let* ((line (sv-line-with lines "application_running"))
           (start (search "\"generation\":\"" line)))
      (true start)
      (let ((generation (subseq line (+ start 14) (+ start 14 32))))
        (true (every (lambda (character) (digit-char-p character 16)) generation))
        (is char= #\" (char line (+ start 14 32)))))))

(define-test serve-a-failed-thread-is-a-coordinated-shutdown-and-a-nonzero-exit
  (let ((box (make-failure-box)))
    (multiple-value-bind (status lines)
        (sv-run (list :failure-box box)
                :after-running (lambda (signal-box)
                                 (declare (ignore signal-box))
                                 ;; armed: the serving thread and the relay
                                 (is = 2 (length (konbini.app::failure-box-coordinators box)))
                                 (note-failure! box)))
      (is eql 1 status)
      (true (search "\"cause\":\"thread_failed\"" (sv-line-with lines "shutdown_started")))
      (let ((last-line (first (last lines))))
        (true (search "\"event\":\"application_stopped\"" last-line))
        (true (search "\"exit_status\":1" last-line))
        (true (search "\"level\":\"error\"" last-line))
        (true (search "\"complete\":true" last-line))
        (true (search "\"failures\":\"application:thread_failed\"" last-line))
        (true (search "\"thread_failures\":1" last-line)))
      (is equal '() (konbini.app::failure-box-coordinators box)
          "disarmed when serve returns"))))

(define-test serve-a-thread-that-failed-before-the-start-makes-the-exit-nonzero
  (let ((box (make-failure-box)))
    (note-failure! box)
    ;; The relay needs a look before the start reaches APP-04: the listen
    ;; function waits for the request, as a slow bind would. Without the wait
    ;; a start may reach :RUNNING first and then shut down, which is right too.
    (multiple-value-bind (status lines)
        (sv-run (list :failure-box box
                      :listen-function
                      (lambda (handler settings context)
                        (declare (ignore handler settings))
                        (dp-wait-until
                         (lambda ()
                           (funcall (operation-context-stop-requested? context))))
                        (check-operation! context)
                        (constantly t))))
      (is eql 1 status)
      (false (sv-line-with lines "application_running"))
      (true (search "\"exit_status\":1" (first (last lines)))))))

(define-test serve-logs-a-long-collection-from-an-ordinary-thread
  (let ((box (make-gc-box 0)))
    (multiple-value-bind (status lines)
        (sv-run (list :gc-box box)
                :after-running (lambda (signal-box)
                                 (note-collection! box 5000 123456 0)
                                 (note-collection! box 5001 123456 0)
                                 (true (dp-wait-until
                                        (lambda () (null (konbini.app::gc-box-pending box)))))
                                 (note-signal! signal-box)))
      (is eql 0 status)
      (is = 1 (count-if (lambda (line) (search "\"event\":\"gc_pause\"" line)) lines))
      (true (search "\"pause_ms\":5000" (sv-line-with lines "gc_pause")))
      (true (search "\"heap_bytes\":123456" (sv-line-with lines "gc_pause"))))))

(define-test serve-the-last-event-holds-the-internal-observations
  (multiple-value-bind (status lines) (sv-run '() :after-running #'note-signal!)
    (is eql 0 status)
    (let ((last-line (first (last lines))))
      (true (search "\"dropped_lines\":0" last-line))
      (true (search "\"gc_time_ms\":" last-line))
      (true (search "\"heap_bytes\":" last-line))
      (true (search "\"thread_failures\":0" last-line)))))
