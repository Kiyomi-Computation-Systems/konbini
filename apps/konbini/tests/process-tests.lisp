;;;; Tests of the process edge (ADR 0015): streams, the random state, the
;;;; heap check, the collector's records and the failure hook. What changes
;;;; the process's global state (USE-UTF-8-STREAMS!, INSTALL-GC-HOOK!,
;;;; INSTALL-FAILURE-HOOK!) is driven by scripts/tests/runtime-test.sh
;;;; against the built executable.

(in-package #:konbini.app.tests)

(defun pr-octets (&rest values)
  "A function of a count that returns that many octets, cycling VALUES."
  (lambda (count)
    (let ((octets (make-array count :element-type '(unsigned-byte 8))))
      (dotimes (index count octets)
        (setf (aref octets index) (nth (mod index (length values)) values))))))

(defun pr-test-condition () (make-condition 'simple-error :format-control "client text"))

;;; Streams

(define-test process-a-utf-8-stream-ignores-the-default-external-format
  (let* ((sb-impl::*default-external-format* :latin-1)
         (stream (make-utf-8-output-stream 1 "pr test")))
    (is eq :utf-8 (stream-external-format stream))
    (true (output-stream-p stream))))

;;; The random state

(define-test process-equal-octets-give-equal-random-states
  (let ((one (fresh-random-state (pr-octets 1 2 3)))
        (two (fresh-random-state (pr-octets 1 2 3))))
    (true (random-state-p one))
    (is = (random 1000000000 one) (random 1000000000 two))))

(define-test process-different-octets-give-different-random-states
  (let ((one (fresh-random-state (pr-octets 1 2 3)))
        (two (fresh-random-state (pr-octets 3 2 1))))
    (false (equal (list (random 1000000000 one) (random 1000000000 one))
                  (list (random 1000000000 two) (random 1000000000 two))))))

(define-test process-the-random-state-asks-for-32-octets
  (let ((asked nil))
    (fresh-random-state (lambda (count)
                          (setf asked count)
                          (funcall (pr-octets 7) count)))
    (is eql 32 asked)))

(define-test process-reseeding-replaces-the-random-state
  (let ((*random-state* (make-random-state nil)))
    (let ((before *random-state*))
      (reseed-random-state! (pr-octets 9 8 7))
      (false (eq before *random-state*))
      (is = (random 1000000000 (fresh-random-state (pr-octets 9 8 7)))
          (random 1000000000 *random-state*)))))

;;; The heap check

(define-test process-the-heap-check-compares-whole-mebibytes
  (false (heap-mismatch? 1024 (* 1024 1024 1024)))
  (true (heap-mismatch? 512 (* 1024 1024 1024)))
  (true (heap-mismatch? 1024 (* 512 1024 1024)))
  (is = 256 (running-heap-mb (* 256 1024 1024)))
  (is = (floor (sb-ext:dynamic-space-size) (* 1024 1024)) (running-heap-mb)))

;;; The collector's records

(define-test process-a-collection-s-pause-is-the-growth-of-the-total
  (let ((box (make-gc-box 1000)))
    (note-collection! box 1030 500 7000)
    (note-collection! box 1230 600 8000)
    (is equal '((7000 30 500) (8000 200 600)) (take-collections! box))
    (is equal '() (take-collections! box))
    (note-collection! box 1231 700 9000)
    (is equal '((9000 1 700)) (take-collections! box))))

(define-test process-only-a-long-collection-is-logged
  (let* ((box (make-gc-box 0))
         (lines '())
         (sink (konbini.lib.logging:make-sink :info (constantly 5)
                                              (lambda (line) (push line lines)))))
    (note-collection! box 20 111 1)
    (note-collection! box (+ 21 konbini.lib.logging:+gc-pause-threshold-ms+) 222 2)
    (log-collections! box sink)
    (is = 1 (length lines))
    (true (search "\"event\":\"gc_pause\"" (first lines)))
    (true (search (format nil "\"pause_ms\":~D" (1+ konbini.lib.logging:+gc-pause-threshold-ms+))
                  (first lines)))
    (true (search "\"heap_bytes\":222" (first lines)))
    (log-collections! box sink)
    (is = 1 (length lines))))

(define-test process-the-observations-name-the-collector-the-heap-and-the-dropped-lines
  (let* ((writer (konbini.lib.logging:make-stream-writer (make-string-output-stream)))
         (observations (process-observations writer)))
    (true (typep (getf observations :gc-time-ms) '(integer 0)))
    (true (plusp (getf observations :heap-bytes)))
    (is eql 0 (getf observations :dropped-lines))
    ;; A collection may end between two readings: the total only grows.
    (let* ((before (gc-total-ms))
           (observed (getf (process-observations writer) :gc-time-ms))
           (after (gc-total-ms)))
      (true (<= before observed after)))))

;;; The failure hook

(define-test process-an-error-off-the-coordinators-is-a-shutdown
  (let ((error (pr-test-condition))
        (storage (make-condition 'sb-kernel::heap-exhausted-error)))
    (is eq :shutdown (failure-action error :worker '(:main :relay)))
    (is eq :exit (failure-action error :main '(:main :relay)))
    (is eq :exit (failure-action error :relay '(:main :relay)))
    ;; nobody to carry a shutdown out
    (is eq :exit (failure-action error :worker '()))
    ;; a storage condition is never coordinated
    (is eq :exit (failure-action storage :worker '(:main :relay)))
    (is eq :exit (failure-action (make-condition 'sb-sys:interactive-interrupt)
                                 :worker '(:main :relay)))))

(define-test process-a-failure-line-holds-the-type-and-no-report
  (let ((line (failure-line 0 "thread_failed" (pr-test-condition) "a \"thread\""
                            '("FOO" "(FLET BAR :IN BAZ)"))))
    (is string= (concatenate 'string
                             "{\"time\":\"1970-01-01T00:00:00.000Z\",\"level\":\"error\","
                             "\"event\":\"thread_failed\",\"condition\":\"SIMPLE-ERROR\","
                             "\"thread\":\"a \\\"thread\\\"\","
                             "\"frames\":\"FOO < (FLET BAR :IN BAZ)\"}")
        line)
    (false (search "client text" line))))

(defun pr-frames-with-argument (argument)
  (declare (notinline failure-frames))
  (let ((frames (failure-frames)))
    (values frames (length argument))))

(define-test process-the-frames-name-functions-and-no-argument
  (let ((frames (pr-frames-with-argument "a-secret-argument")))
    (true (<= 1 (length frames) 16))
    (true (every #'stringp frames))
    (true (find "PR-FRAMES-WITH-ARGUMENT" frames :test #'search))
    (false (find "a-secret-argument" frames :test #'search))))

(defun pr-run-hook (box condition)
  "Run the failure hook of BOX on CONDITION in a fresh thread named \"pr
worker\"; return what it wrote and the effects it called, in order."
  (let* ((written '())
         (effects '())
         (hook (make-failure-hook box
                                  :write (lambda (line) (push line written))
                                  :exit (lambda () (push :exit effects))
                                  :abort (lambda () (push :abort effects))
                                  :clock (constantly 0))))
    (sb-thread:join-thread
     (sb-thread:make-thread (lambda () (funcall hook condition nil)) :name "pr worker"))
    (values (reverse written) (reverse effects))))

(define-test process-the-hook-ends-the-process-when-nothing-coordinates
  (let ((box (make-failure-box)))
    (multiple-value-bind (written effects) (pr-run-hook box (pr-test-condition))
      (is equal '(:exit) effects)
      (is = 1 (length written))
      (true (search "\"event\":\"process_failed\"" (first written)))
      (true (search "\"thread\":\"pr worker\"" (first written)))
      (true (search "\"condition\":\"SIMPLE-ERROR\"" (first written)))
      (false (search "client text" (first written)))
      ;; every failure is counted, whatever follows
      (is = 1 (failures-noted box)))))

(define-test process-the-hook-notes-an-error-and-ends-the-thread-when-armed
  (let ((box (make-failure-box)))
    (arm-failure-box! box (list sb-thread:*current-thread*))
    (multiple-value-bind (written effects) (pr-run-hook box (pr-test-condition))
      (is equal '(:abort) effects)
      (true (search "\"event\":\"thread_failed\"" (first written)))
      (is = 1 (failures-noted box)))
    (disarm-failure-box! box)
    (multiple-value-bind (written effects) (pr-run-hook box (pr-test-condition))
      (declare (ignore written))
      (is equal '(:exit) effects)
      (is = 2 (failures-noted box)))))

(define-test process-the-hook-ends-the-process-on-a-storage-condition-with-no-frames
  (let ((box (make-failure-box)))
    (arm-failure-box! box (list sb-thread:*current-thread*))
    (multiple-value-bind (written effects)
        (pr-run-hook box (make-condition 'sb-kernel::heap-exhausted-error))
      (is equal '(:exit) effects)
      (true (search "\"event\":\"process_failed\"" (first written)))
      (true (search "\"condition\":\"HEAP-EXHAUSTED-ERROR\"" (first written)))
      (true (search "\"frames\":\"\"" (first written)))
      (is = 1 (failures-noted box)))))

(defun pr-through-the-debugger (hook condition &key (name "pr debugged"))
  "Signal CONDITION unhandled in a fresh thread whose debugger hook is HOOK,
as SBCL would call it; the thread's value is what was thrown to :PR-OUT, so
an EXIT or ABORT that throws there ends the thread and nothing reaches the
test image's own debugger."
  (sb-thread:join-thread
   (sb-thread:make-thread
    (lambda ()
      (catch :pr-out
        (let ((sb-ext:*invoke-debugger-hook* hook))
          (invoke-debugger condition))))
    :name name)
   :default :timeout :timeout 10))

(define-test process-a-failure-inside-the-hook-ends-the-process
  ;; SBCL calls a hook with the hook unbound: a failing write must not reach
  ;; the debugger behind it.
  (let* ((box (make-failure-box))
         (hook (make-failure-hook
                box
                :write (lambda (line)
                         (declare (ignore line))
                         (error 'simple-error :format-control "the write failed"))
                :exit (lambda () (throw :pr-out :exit))
                :abort (lambda () (throw :pr-out :abort))
                :clock (constantly 0))))
    (arm-failure-box! box (list sb-thread:*current-thread*))
    (is eq :exit (pr-through-the-debugger hook (pr-test-condition)))))

(define-test process-the-hook-called-by-the-debugger-names-the-signalling-frames-first
  (let* ((box (make-failure-box))
         (written '())
         (hook (make-failure-hook box
                                  :write (lambda (line) (push line written))
                                  :exit (lambda () (throw :pr-out :exit))
                                  :abort (lambda () (throw :pr-out :abort))
                                  :clock (constantly 0))))
    (arm-failure-box! box (list sb-thread:*current-thread*))
    (is eq :abort (pr-through-the-debugger hook (pr-test-condition)))
    (is = 1 (length written))
    (true (search "\"frames\":\"" (first written)))
    (false (search "MAKE-FAILURE-HOOK" (first written)))
    (false (search "FAILURE-FRAMES" (first written)))
    (false (search "\"frames\":\"INVOKE-DEBUGGER" (first written)))
    (false (search "RUN-HOOK" (first written)))))

(defun pr-deep-frames (depth)
  "FAILURE-FRAMES called under DEPTH frames of this function."
  (declare (notinline failure-frames))
  (if (zerop depth)
      (failure-frames)
      (let ((frames (pr-deep-frames (1- depth))))
        ;; not a tail call
        (if (listp frames) frames nil))))

(define-test process-a-deep-stack-gives-exactly-sixteen-frames
  (let ((frames (pr-deep-frames 40)))
    (is = 16 (length frames))
    (true (search "PR-DEEP-FRAMES" (second frames)))))

(define-test process-a-request-thread-s-name-loses-the-client-s-address
  (is string= "hunchentoot-worker" (failure-thread-name "hunchentoot-worker-203.0.113.9:46658"))
  (is string= "" (failure-thread-name nil))
  (is string= "konbini supervisor ticker" (failure-thread-name "konbini supervisor ticker"))
  (is = 64 (length (failure-thread-name (make-string 200 :initial-element #\a))))
  (let* ((box (make-failure-box))
         (written '())
         (hook (make-failure-hook box
                                  :write (lambda (line) (push line written))
                                  :exit (lambda () (throw :pr-out :exit))
                                  :abort (lambda () (throw :pr-out :abort))
                                  :clock (constantly 0))))
    (pr-through-the-debugger hook (pr-test-condition)
                             :name "hunchentoot-worker-203.0.113.9:46658")
    (true (search "\"thread\":\"hunchentoot-worker\"," (first written)))
    (false (search "203.0.113.9" (first written)))))
