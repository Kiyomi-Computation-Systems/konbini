(in-package #:konbini.lib.logging.tests)

(defun recording-sink (minimum &key (time 1000))
  "Three values: a sink at MINIMUM whose clock returns TIME (a number, or a function of no arguments)
and whose writer collects lines, a function returning the log of calls in
order, and a function returning the lines written."
  (let ((calls '()) (lines '()))
    (values
     (make-sink minimum
                (lambda ()
                  (push :clock calls)
                  (if (functionp time) (funcall time) time))
                (lambda (line)
                  (push :writer calls)
                  (push line lines)))
     (lambda () (reverse calls))
     (lambda () (reverse lines)))))

(define-test make-sink-keeps-the-minimum-level
  (dolist (level +levels+)
    (is eq level (sink-minimum-level (make-sink level (constantly 0) #'identity)))))

(define-test make-sink-refuses-what-is-not-a-level
  (dolist (bad (list :fatal "info" nil 5))
    (is eq :level (reason-of (make-sink bad (constantly 0) #'identity)))))

(define-test make-sink-checks-its-functions
  (fail (make-sink :info 5 #'identity) type-error)
  (fail (make-sink :info (constantly 0) "writer") type-error)
  (fail (make-sink :info nil #'identity) type-error))

(define-test a-sink-prints-its-minimum-level-only
  (dolist (level +levels+)
    (let ((sink (make-sink level (constantly 0) #'identity)))
      (is string= (format nil "#<SINK ~A>" (level-name level)) (prin1-to-string sink))
      (is string= (format nil "#<SINK ~A>" (level-name level)) (princ-to-string sink))))
  (let ((*print-case* :upcase) (*print-readably* nil) (*print-pretty* t))
    (is string= "#<SINK warn>" (princ-to-string (make-sink :warn (constantly 0) #'identity)))))

(define-test a-sink-printing-returns-the-sink
  (let ((sink (make-sink :warn (constantly 0) #'identity)))
    (is eq sink (print-object sink (make-broadcast-stream)))))

(define-test log-event!-below-the-minimum-reads-no-clock-and-calls-no-writer
  (dolist (case '((:info :debug) (:warn :debug) (:warn :info) (:error :debug) (:error :info)
                  (:error :warn)))
    (destructuring-bind (minimum level) case
      (multiple-value-bind (sink calls lines) (recording-sink minimum)
        (is equal '() (multiple-value-list (log-event! sink level "some_event" "a" 1)))
        (is equal '() (funcall calls) "~S below ~S" level minimum)
        (is equal '() (funcall lines))))))

(define-test log-event!-at-or-above-the-minimum-calls-each-once
  (dolist (case '((:debug :debug) (:debug :info) (:debug :error) (:info :info) (:info :warn)
                  (:info :error) (:warn :warn) (:warn :error) (:error :error)))
    (destructuring-bind (minimum level) case
      (multiple-value-bind (sink calls lines) (recording-sink minimum)
        (is equal '() (multiple-value-list (log-event! sink level "some_event" "a" 1)))
        (is equal '(:clock :writer) (funcall calls) "~S at ~S" level minimum)
        (is = 1 (length (funcall lines)))))))

(define-test log-event!-writes-the-encoded-event
  (multiple-value-bind (sink calls lines) (recording-sink :info :time 86400000)
    (declare (ignore calls))
    (log-event! sink :warn "no_active_admin")
    (log-event! sink :info "gc_pause" "pause_ms" 140 "heap_bytes" 5 "note" "x
y" "ok" :true)
    (is equal
        (list "{\"time\":\"1970-01-02T00:00:00.000Z\",\"level\":\"warn\",\"event\":\"no_active_admin\"}"
              "{\"time\":\"1970-01-02T00:00:00.000Z\",\"level\":\"info\",\"event\":\"gc_pause\",\"pause_ms\":140,\"heap_bytes\":5,\"note\":\"x\\ny\",\"ok\":true}")
        (funcall lines))
    (false (some (lambda (line) (find #\Newline line)) (funcall lines)))))

(define-test log-event!-reads-the-clock-once-per-event
  (let ((reads 0))
    (multiple-value-bind (sink calls lines)
        (recording-sink :debug :time (lambda () (incf reads) (* 1000 reads)))
      (log-event! sink :info "one_a")
      (log-event! sink :info "two_b")
      (is = 2 reads)
      (is equal '(:clock :writer :clock :writer) (funcall calls))
      (true (contains? "00:00:01.000Z" (first (funcall lines))))
      (true (contains? "00:00:02.000Z" (second (funcall lines)))))))

(define-test log-event!-never-leaks-a-secret
  (multiple-value-bind (sink calls lines) (recording-sink :info)
    (declare (ignore calls))
    (log-event! sink :info "has_secret" "token" (make-test-handle "s3cr3t-value"))
    (let ((line (first (funcall lines))))
      (false (contains? "s3cr3t-value" line))
      (true (contains? "\"token\":\"<unprintable>\"" line)))))

(define-test log-event!-never-prints-an-object
  (let ((*print-calls* 0))
    (multiple-value-bind (sink calls lines) (recording-sink :info)
      (declare (ignore calls))
      (log-event! sink :info "has_object" "o" (make-noisy))
      (is = 0 *print-calls*)
      (true (contains? "<unprintable>" (first (funcall lines)))))))

(define-test log-event!-refuses-an-odd-field-list
  (multiple-value-bind (sink calls lines) (recording-sink :info)
    (is eq :fields (reason-of (log-event! sink :info "x_y" "a")))
    (is eq :fields (reason-of (log-event! sink :info "x_y" "a" 1 "b")))
    (is equal '() (funcall calls))
    (is equal '() (funcall lines))))

(define-test log-event!-signals-what-make-event-signals
  (multiple-value-bind (sink calls lines) (recording-sink :info)
    (declare (ignore calls))
    (is eq :field-name (reason-of (log-event! sink :info "x_y" "Bad" 1)))
    (is eq :field-name (reason-of (log-event! sink :info "x_y" :a 1)))
    (is eq :reserved-field-name (reason-of (log-event! sink :info "x_y" "time" 1)))
    (is eq :duplicate-field-name (reason-of (log-event! sink :info "x_y" "a" 1 "a" 2)))
    (is eq :code (reason-of (log-event! sink :info "Bad")))
    (is eq :level (reason-of (log-event! sink :nope "x_y")))
    (is equal '() (funcall lines))))

(define-test log-event!-refuses-a-wrong-level-or-code-below-the-minimum
  (multiple-value-bind (sink calls lines) (recording-sink :error)
    (is eq :level (reason-of (log-event! sink :nope "x_y")))
    (is eq :level (reason-of (log-event! sink "debug" "x_y")))
    (is eq :code (reason-of (log-event! sink :debug "Bad Code")))
    (is eq :code (reason-of (log-event! sink :debug nil)))
    (is equal '() (funcall calls))
    (is equal '() (funcall lines))))

(define-test log-event!-a-bad-clock-value-is-an-invalid-time
  (multiple-value-bind (sink calls lines) (recording-sink :info :time -5)
    (is eq :time (reason-of (log-event! sink :info "x_y")))
    (is equal '(:clock) (funcall calls))
    (is equal '() (funcall lines))))

(define-test log-event!-checks-its-sink
  (fail (log-event! nil :info "x_y") type-error))

(define-test log-event!-property-below-the-minimum-is-silent
  (true (check-property
         "an event below the minimum touches neither the clock nor the writer"
         (gen-tuple (gen-choice +levels+) (gen-choice +levels+))
         (lambda (case)
           (destructuring-bind (minimum level) case
             (multiple-value-bind (sink calls) (recording-sink minimum)
               (log-event! sink level "prop_case" "n" 1)
               (equal (funcall calls)
                      (if (level-enabled? level minimum) '(:clock :writer) '()))))))))

(define-test log-event!-checks-the-fields-below-the-minimum
  (multiple-value-bind (sink calls lines) (recording-sink :info)
    (is eq :reserved-field-name (reason-of (log-event! sink :debug "x_y" "time" 1)))
    (is eq :field-name (reason-of (log-event! sink :debug "x_y" "Bad" 1)))
    (is eq :duplicate-field-name (reason-of (log-event! sink :debug "x_y" "a" 1 "a" 2)))
    (is eq :fields (reason-of (log-event! sink :debug "x_y" "a")))
    (is eq :fields (reason-of (log-event! sink :debug "x_y" "a" 1 "b")))
    ;; the order of the reasons is MAKE-EVENT's: code, then an odd list, then names
    (is eq :code (reason-of (log-event! sink :debug "Bad" "a")))
    (is eq :fields (reason-of (log-event! sink :debug "x_y" "Bad" 1 "c")))
    (is eq :field-name (reason-of (log-event! sink :debug "x_y" "Bad" 1 "time" 2)))
    (is eq :reserved-field-name (reason-of (log-event! sink :debug "x_y" "time" 1 "time" 2)))
    (is eq :no-error (reason-of (log-event! sink :debug "x_y" "a" 1)))
    (is equal '() (funcall calls))
    (is equal '() (funcall lines))))
