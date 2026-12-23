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
  (let ((threads-before (length (sb-thread:list-all-threads)))
        (box (make-signal-box)) (application (relay-stopped-application)))
    (is = 0 (length (relay-threads)))
    (let ((relay (start-signal-relay! box application)))
      (true (signal-relay? relay))
      (is = 1 (length (relay-threads)))
      (is = (1+ threads-before) (length (sb-thread:list-all-threads)))
      (is equal '() (multiple-value-list (stop-signal-relay! relay)))
      (is = 0 (length (relay-threads)))
      (is = threads-before (length (sb-thread:list-all-threads))))))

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
                            :environment (lambda () entries)
                            :output output
                            :signal-box box
                            :install-signal-handlers? nil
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

(define-test serve-reports-an-invalid-configuration-and-constructs-nothing
  (let* ((output (make-string-output-stream))
         (status (serve! (dp-profile)
                         :environment (lambda ()
                                        (list "KONBINI_NO_SUCH_KEY=sekret-value"
                                              "KONBINI_APPLICATION_LISTENER_PORT=notanumber"
                                              "HOME=/somewhere"))
                         :output output
                         :install-signal-handlers? nil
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
                         :environment (lambda () '())
                         :output output
                         :install-signal-handlers? nil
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
                          :environment (lambda () '())
                          :output output :signal-box box
                          :install-signal-handlers? nil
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
