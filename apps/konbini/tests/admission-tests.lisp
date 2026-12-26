(in-package #:konbini.app.tests)

;;;; The request-admission gate (ADR 0007, "Request admission and bounded
;;;; shutdown"): one count under one mutex, a limit, an open and a closed
;;;; state, and a bounded wait for the count to reach zero.

(defun ad-open-gate (limit)
  "A fresh gate of LIMIT that is already open."
  (let ((gate (make-admission-gate limit)))
    (open-admission-gate! gate)
    gate))

(defun ad-admit-n (gate count)
  "Admit COUNT requests through GATE and return the list of the answers."
  (mapcar (lambda (index) (declare (ignore index)) (admit-request! gate))
          (alexandria:iota count)))

(defun ad-spawn (function &key name)
  "Run FUNCTION in a new thread. An ERROR inside it ends the thread with the
value (:DIED TEXT) instead of the unhandled condition that would end the whole
test process."
  (declare (ignore name))
  (sb-thread:make-thread
   (lambda ()
     (handler-case (funcall function)
       (error (condition) (list :died (princ-to-string condition)))))
   :name "admission test"))

(defun ad-await (predicate &optional (seconds 2))
  "True when PREDICATE becomes true within SECONDS; polls every millisecond."
  (let ((end (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (serapeum:nlet poll ()
      (cond ((funcall predicate) t)
            ((> (get-internal-real-time) end) nil)
            (t (sleep 0.001) (poll))))))

;;; The constructor and the state

(define-test admission-a-fresh-gate-is-closed-counts-nothing-and-refuses
  (let ((gate (make-admission-gate 3)))
    (true (admission-gate? gate))
    (false (admission-gate-open? gate))
    (is = 0 (admission-in-flight gate))
    (false (admit-request! gate))
    (is = 0 (admission-in-flight gate))))

(define-test admission-the-limit-must-be-a-positive-integer
  (dolist (bad (list 0 -1 1.0 nil "3" 1/2 :one))
    (fail (make-admission-gate bad) 'type-error)))

(define-test admission-the-functions-check-their-gate-argument
  (fail (open-admission-gate! :nope) 'type-error)
  (fail (close-admission-gate! nil) 'type-error)
  (fail (admission-gate-open? 3) 'type-error)
  (fail (admission-in-flight "x") 'type-error)
  (fail (admit-request! nil) 'type-error)
  (fail (release-request! nil) 'type-error)
  (fail (call-with-admission nil (lambda ()) (lambda ())) 'type-error)
  (fail (wait-for-admitted-requests! nil (lambda () 0) 0) 'type-error))

(define-test admission-call-with-admission-and-wait-check-their-other-arguments
  (let ((gate (ad-open-gate 1)))
    (fail (call-with-admission gate :x (lambda ())) 'type-error)
    (fail (call-with-admission gate (lambda ()) :x) 'type-error)
    (fail (wait-for-admitted-requests! gate :x 0) 'type-error)
    (fail (wait-for-admitted-requests! gate (lambda () 0) 1.5) 'type-error)
    (is = 0 (admission-in-flight gate))))

(define-test admission-open-and-close-return-no-value
  (let ((gate (make-admission-gate 1)))
    (is = 0 (length (multiple-value-list (open-admission-gate! gate))))
    (is = 0 (length (multiple-value-list (close-admission-gate! gate))))
    (admit-request! (ad-open-gate 1))
    (is = 0 (length (multiple-value-list
                     (release-request! (let ((g (ad-open-gate 1)))
                                         (admit-request! g)
                                         g)))))))

(define-test admission-open-opens-and-is-idempotent
  (let ((gate (make-admission-gate 2)))
    (open-admission-gate! gate)
    (true (admission-gate-open? gate))
    (open-admission-gate! gate)
    (true (admission-gate-open? gate))
    (true (admit-request! gate))
    (is = 1 (admission-in-flight gate))
    (open-admission-gate! gate)
    (is = 1 (admission-in-flight gate))))

(define-test admission-close-closes-and-is-idempotent
  (let ((gate (ad-open-gate 2)))
    (close-admission-gate! gate)
    (false (admission-gate-open? gate))
    (close-admission-gate! gate)
    (false (admission-gate-open? gate))
    (false (admit-request! gate))
    (is = 0 (admission-in-flight gate))
    (open-admission-gate! gate)
    (true (admit-request! gate))))

(define-test admission-closing-keeps-the-admitted-requests-counted
  (let ((gate (ad-open-gate 3)))
    (admit-request! gate)
    (admit-request! gate)
    (close-admission-gate! gate)
    (is = 2 (admission-in-flight gate))
    (false (admit-request! gate))
    (is = 2 (admission-in-flight gate))))

;;; Admit and release

(define-test admission-admits-exactly-limit-times
  (dolist (limit '(1 2 5))
    (let ((gate (ad-open-gate limit)))
      (is equal (append (make-list limit :initial-element t) (list nil nil))
          (ad-admit-n gate (+ limit 2)))
      (is = limit (admission-in-flight gate)))))

(define-test admission-a-refusal-changes-nothing
  (let ((gate (ad-open-gate 1)))
    (admit-request! gate)
    (false (admit-request! gate))
    (false (admit-request! gate))
    (is = 1 (admission-in-flight gate))
    (release-request! gate)
    (is = 0 (admission-in-flight gate))))

(define-test admission-release-lowers-the-count-and-makes-room
  (let ((gate (ad-open-gate 2)))
    (ad-admit-n gate 2)
    (false (admit-request! gate))
    (release-request! gate)
    (is = 1 (admission-in-flight gate))
    (true (admit-request! gate))
    (is = 2 (admission-in-flight gate))))

(define-test admission-release-works-on-a-closed-gate
  (let ((gate (ad-open-gate 2)))
    (ad-admit-n gate 2)
    (close-admission-gate! gate)
    (release-request! gate)
    (is = 1 (admission-in-flight gate))
    (release-request! gate)
    (is = 0 (admission-in-flight gate))
    (false (admission-gate-open? gate))))

(define-test admission-release-at-zero-signals-and-changes-nothing
  (let ((gate (ad-open-gate 2)))
    (fail (release-request! gate) 'admission-not-held)
    (is = 0 (admission-in-flight gate))
    (true (admission-gate-open? gate))
    (true (admit-request! gate))
    (release-request! gate)
    (fail (release-request! gate) 'admission-not-held)
    (is = 0 (admission-in-flight gate))
    (let ((closed (make-admission-gate 1)))
      (fail (release-request! closed) 'admission-not-held)
      (false (admission-gate-open? closed)))))

;;; call-with-admission

(define-test admission-call-returns-the-values-of-admitted-and-releases
  (let* ((gate (ad-open-gate 1))
         (inside nil)
         (values (multiple-value-list
                  (call-with-admission
                   gate
                   (lambda () (setf inside (admission-in-flight gate)) (values 1 2 3))
                   (lambda () (values :refused))))))
    (is equal '(1 2 3) values)
    (is = 1 inside)
    (is = 0 (admission-in-flight gate))))

(define-test admission-call-returns-the-values-of-refused-when-closed
  (let* ((gate (make-admission-gate 1))
         (admitted-calls 0)
         (values (multiple-value-list
                  (call-with-admission
                   gate
                   (lambda () (incf admitted-calls) :admitted)
                   (lambda () (values :a :b))))))
    (is equal '(:a :b) values)
    (is = 0 admitted-calls)
    (is = 0 (admission-in-flight gate))))

(define-test admission-call-refuses-at-the-limit-and-counts-nothing-for-it
  (let ((gate (ad-open-gate 1))
        (admitted-inner 0))
    (admit-request! gate)
    (is eq :refused
        (call-with-admission gate (lambda () (incf admitted-inner) :admitted)
                             (lambda () :refused)))
    (is = 0 admitted-inner)
    (is = 1 (admission-in-flight gate))))

(define-test admission-call-releases-after-an-error
  (let ((gate (ad-open-gate 1)))
    (fail (call-with-admission gate (lambda () (error "boom")) (lambda () :refused))
          'simple-error)
    (is = 0 (admission-in-flight gate))
    (true (admit-request! gate))))

(define-test admission-call-releases-after-a-throw
  (let ((gate (ad-open-gate 1)))
    (is eq :thrown
        (catch 'ad-tag
          (call-with-admission gate (lambda () (throw 'ad-tag :thrown))
                               (lambda () :refused))))
    (is = 0 (admission-in-flight gate))))

(define-test admission-call-releases-after-a-return-from
  (let ((gate (ad-open-gate 1)))
    (is eq :out
        (block out
          (call-with-admission gate (lambda () (return-from out :out))
                               (lambda () :refused))))
    (is = 0 (admission-in-flight gate))))

(define-test admission-call-does-not-release-before-admitted-returns
  (let ((gate (ad-open-gate 2))
        (seen '()))
    (call-with-admission
     gate
     (lambda ()
       (push (admission-in-flight gate) seen)
       (push (admit-request! gate) seen)
       (push (admission-in-flight gate) seen)
       (push (admit-request! gate) seen)
       (release-request! gate))
     (lambda () :refused))
    (is equal '(1 t 2 nil) (reverse seen))
    (is = 0 (admission-in-flight gate))))

(define-test admission-call-does-not-hold-the-mutex-while-it-calls-admitted
  (let* ((gate (ad-open-gate 3))
         (result :unset)
         (thread (ad-spawn
                  (lambda ()
                    (setf result
                          (call-with-admission
                           gate
                           (lambda ()
                             (list (admission-in-flight gate)
                                   (admit-request! gate)
                                   (admission-gate-open? gate)
                                   (progn (release-request! gate) :released)))
                           (lambda () :refused))))
                  :name "admission test")))
    (true (ad-await (lambda () (not (sb-thread:thread-alive-p thread)))))
    (when (sb-thread:thread-alive-p thread)
      (sb-thread:terminate-thread thread))
    (sb-thread:join-thread thread :default nil)
    (is equal '(1 t t :released) result)
    (is = 0 (admission-in-flight gate))))

(define-test admission-call-does-not-hold-the-mutex-while-it-calls-refused
  (let* ((gate (make-admission-gate 1))
         (result :unset)
         (thread (ad-spawn
                  (lambda ()
                    (setf result
                          (call-with-admission
                           gate
                           (lambda () :admitted)
                           (lambda ()
                             (open-admission-gate! gate)
                             (list (admission-in-flight gate)
                                   (admission-gate-open? gate)
                                   (admit-request! gate))))))
                  :name "admission test")))
    (true (ad-await (lambda () (not (sb-thread:thread-alive-p thread)))))
    (when (sb-thread:thread-alive-p thread)
      (sb-thread:terminate-thread thread))
    (sb-thread:join-thread thread :default nil)
    (is equal '(0 t t) result)
    (is = 1 (admission-in-flight gate))))

(define-test admission-call-handles-no-condition-of-refused
  (let ((gate (make-admission-gate 1)))
    (fail (call-with-admission gate (lambda () :x) (lambda () (error "refused boom")))
          'simple-error)
    (is = 0 (admission-in-flight gate))))

;;; wait-for-admitted-requests!

(defun ad-fake-clock (cell)
  "A clock that reads the car of CELL and counts its reads in the cdr."
  (lambda () (incf (cdr cell)) (car cell)))

(define-test admission-wait-with-no-request-is-true-and-never-reads-the-clock
  (let ((reads 0))
    (true (wait-for-admitted-requests! (make-admission-gate 1)
                                       (lambda () (incf reads) 0)
                                       -5))
    (is = 0 reads)
    (true (wait-for-admitted-requests! (ad-open-gate 1) (lambda () (incf reads) 0) 1000))
    (is = 0 reads)))

(define-test admission-wait-with-the-deadline-reached-is-false-at-once
  (let ((gate (ad-open-gate 2)))
    (admit-request! gate)
    ;; A wait is a second reading of the clock. The later readings are far
    ;; ahead, so that a wait that should not be ends and is seen here.
    (flet ((wait (deadline)
             (let ((reads 0))
               (false (wait-for-admitted-requests!
                       gate (lambda () (if (= 1 (incf reads)) 100 1000000)) deadline))
               (is = 1 reads))))
      (let ((start (get-internal-real-time)))
        (wait 100)
        (wait 50)
        ;; wide: it only catches a sleep before the clock is read, and a
        ;; loaded machine holds a thread far longer than the calls take
        (true (< (- (get-internal-real-time) start) internal-time-units-per-second))))
    (is = 1 (admission-in-flight gate))
    (true (admission-gate-open? gate))))

(define-test admission-wait-ends-false-when-the-fake-clock-passes-the-deadline
  (let* ((gate (ad-open-gate 2))
         (cell (cons 0 0))
         (answer :unset))
    (admit-request! gate)
    (let ((thread (ad-spawn
                   (lambda ()
                     (setf answer (wait-for-admitted-requests! gate (ad-fake-clock cell) 500)))
                   :name "admission test")))
      (true (ad-await (lambda () (plusp (cdr cell)))))
      (is eq :unset answer)
      (setf (car cell) 499)
      (sleep 0.05)
      (is eq :unset answer)
      (setf (car cell) 500)
      (true (ad-await (lambda () (not (eq answer :unset)))))
      (sb-thread:join-thread thread :default nil)
      (false answer)
      (is = 1 (admission-in-flight gate))
      (true (admission-gate-open? gate)))))

(define-test admission-wait-is-true-when-the-last-release-comes-from-another-thread
  (let* ((gate (ad-open-gate 3))
         (cell (cons 0 0))
         (answer :unset))
    (ad-admit-n gate 2)
    (let ((thread (ad-spawn
                   (lambda ()
                     (setf answer (wait-for-admitted-requests! gate (ad-fake-clock cell) 1000)))
                   :name "admission test")))
      (true (ad-await (lambda () (plusp (cdr cell)))))
      (release-request! gate)
      (sleep 0.05)
      (is eq :unset answer)
      (release-request! gate)
      (true (ad-await (lambda () (not (eq answer :unset)))))
      (sb-thread:join-thread thread :default nil)
      (is eq t answer))))

(define-test admission-wait-wakes-every-waiter-on-a-release
  (let* ((gate (ad-open-gate 1))
         (answers (make-array 4 :initial-element :unset)))
    (admit-request! gate)
    (let ((threads (mapcar (lambda (index)
                             (ad-spawn
                              (lambda ()
                                (setf (aref answers index)
                                      (wait-for-admitted-requests! gate (lambda () 0) 100000)))
                              :name "admission test"))
                           (alexandria:iota 4))))
      (sleep 0.05)
      (release-request! gate)
      (true (ad-await (lambda () (notany (lambda (a) (eq a :unset)) answers))))
      (mapc (lambda (thread) (sb-thread:join-thread thread :default nil)) threads)
      (is equal '(t t t t) (coerce answers 'list)))))

(define-test admission-wait-reads-the-count-once-more-at-the-deadline
  ;; The clock releases the request while it is read: the deadline has come,
  ;; but the count is 0 when read again, so the answer is true.
  (let* ((gate (ad-open-gate 1))
         (reads 0))
    (admit-request! gate)
    (true (wait-for-admitted-requests!
           gate
           (lambda ()
             (incf reads)
             (when (= reads 1) (release-request! gate))
             100)
           100))
    (is = 0 (admission-in-flight gate))))

(define-test admission-wait-rereads-the-clock-in-slices-of-at-most-20-ms
  (let* ((gate (ad-open-gate 1))
         (cell (cons 0 0))
         (start (get-internal-real-time)))
    (admit-request! gate)
    (let ((thread (ad-spawn
                   (lambda () (wait-for-admitted-requests! gate (ad-fake-clock cell) 10000))
                   :name "admission test")))
      (sleep 0.25)
      (setf (car cell) 10000)
      (true (ad-await (lambda () (not (sb-thread:thread-alive-p thread)))))
      (false (sb-thread:join-thread thread :default :none))
      ;; 250 ms of waiting at no more than 20 ms a slice is at least 10 reads.
      (true (>= (cdr cell) 8) "only ~D clock reads" (cdr cell))
      (true (< (- (get-internal-real-time) start)
               (* 1.5 internal-time-units-per-second))))))

(define-test admission-wait-does-not-close-the-gate-or-cancel-anything
  (let ((gate (ad-open-gate 2)))
    (admit-request! gate)
    (false (wait-for-admitted-requests! gate (lambda () 10) 10))
    (true (admission-gate-open? gate))
    (is = 1 (admission-in-flight gate))
    (true (admit-request! gate))))

;;; Concurrency

(define-test admission-many-threads-never-exceed-the-limit
  (let* ((limit 3)
         (gate (ad-open-gate limit))
         (ready (sb-thread:make-semaphore))
         (go (sb-thread:make-semaphore))
         (threads
           (mapcar
            (lambda (index)
              (ad-spawn
               (lambda ()
                 (sb-thread:signal-semaphore ready)
                 (sb-thread:wait-on-semaphore go)
                 (let ((highest 0) (admitted 0))
                   (dotimes (round 300)
                     (call-with-admission
                      gate
                      (lambda ()
                        (incf admitted)
                        (setf highest (max highest (admission-in-flight gate)))
                        (when (zerop (mod round 7)) (sb-thread:thread-yield)))
                      (lambda () nil)))
                   (list highest admitted)))
               :name (format nil "admission test ~D" index)))
            (alexandria:iota 24))))
    (dotimes (index 24) (sb-thread:wait-on-semaphore ready))
    (sb-thread:signal-semaphore go 24)
    (let ((results (mapcar (lambda (thread) (sb-thread:join-thread thread :default nil))
                           threads)))
      (true (every (lambda (r) (and (consp r) (integerp (first r)))) results)
            "a thread died: ~A" results)
      (true (every (lambda (r) (<= (first r) limit)) results)
            "highest counts ~A" (mapcar #'first results))
      (true (plusp (reduce #'+ results :key #'second)))
      (is = 0 (admission-in-flight gate)))))

(define-test admission-many-threads-on-raw-admit-and-release-keep-the-count-right
  (let* ((limit 4)
         (gate (ad-open-gate limit))
         (highest 0)
         (lock (sb-thread:make-mutex))
         (threads
           (mapcar
            (lambda (index)
              (declare (ignore index))
              (ad-spawn
               (lambda ()
                 (dotimes (round 500)
                   (when (admit-request! gate)
                     (let ((now (admission-in-flight gate)))
                       (sb-thread:with-mutex (lock) (setf highest (max highest now))))
                     (release-request! gate))))
               :name "admission test"))
            (alexandria:iota 16))))
    (mapc (lambda (thread) (sb-thread:join-thread thread :default nil)) threads)
    (true (<= highest limit))
    (is = 0 (admission-in-flight gate))))

;;; The gate is one step: a stricter hammer on a limit of one

(define-test admission-raw-admit-is-one-step-under-heavy-contention
  ;; The test counts the requests inside with its own atomic counter, so a gate
  ;; that loses an update of its own count cannot hide an overshoot.
  (let* ((gate (ad-open-gate 1))
         (inside (list 0))
         (peak (list 0))
         (finished (list 0))
         (ready (sb-thread:make-semaphore))
         (go (sb-thread:make-semaphore))
         (threads
           (mapcar
            (lambda (index)
              (declare (ignore index))
              (ad-spawn
               (lambda ()
                 (sb-thread:signal-semaphore ready)
                 (sb-thread:wait-on-semaphore go)
                 (dotimes (round 4000)
                   (when (admit-request! gate)
                     (let ((now (1+ (sb-ext:atomic-incf (car inside)))))
                       (sb-ext:atomic-incf (car finished) 0)
                       (when (> now 1)
                         (sb-ext:atomic-incf (car peak))))
                     (sb-thread:thread-yield)
                     (sb-ext:atomic-decf (car inside))
                     (release-request! gate)))
                 (sb-ext:atomic-incf (car finished)))
               :name "admission test"))
            (alexandria:iota 16))))
    (dotimes (index 16) (sb-thread:wait-on-semaphore ready))
    (sb-thread:signal-semaphore go 16)
    (mapc (lambda (thread) (sb-thread:join-thread thread :default nil)) threads)
    (is = 16 (car finished) "a thread died")
    (is = 0 (car peak) "two requests were inside at once")
    (is = 0 (admission-in-flight gate))))

;;; A release wakes a waiter at once, not at the end of its slice

(define-test admission-release-wakes-a-waiter-before-its-slice-ends
  (let ((total-ms 0))
    (dotimes (round 10)
      (let* ((gate (ad-open-gate 1))
             (answer :unset)
             (released-at 0)
             (woke-at 0))
        (admit-request! gate)
        (let ((thread (ad-spawn
                       (lambda ()
                         (setf answer (wait-for-admitted-requests! gate (lambda () 0) 1000000)
                               woke-at (get-internal-real-time)))
                       :name "admission test")))
          ;; Release at a different phase of the waiter's 20 ms slice each round.
          (sleep (+ 0.03 (* round 0.002)))
          (setf released-at (get-internal-real-time))
          (release-request! gate)
          (sb-thread:join-thread thread :default nil)
          (is eq t answer)
          (incf total-ms (/ (* 1000 (- woke-at released-at)) internal-time-units-per-second)))))
    ;; Woken by the release: a millisecond or so each. Left to its slice
    ;; the waiter would add about 10 ms a round, 100 ms in all.
    (true (< total-ms 60) "ten wake-ups took ~D ms in all" total-ms)))

;;; A property against a pure model

(defun ad-model-step (state op)
  "The model: STATE is (OPEN? COUNT LIMIT); return the new state and the answer
the real gate must give for OP, :OPEN, :CLOSE, :ADMIT or :RELEASE."
  (destructuring-bind (open? count limit) state
    (ecase op
      (:open (values (list t count limit) :none))
      (:close (values (list nil count limit) :none))
      (:admit (if (and open? (< count limit))
                  (values (list open? (1+ count) limit) t)
                  (values state nil)))
      (:release (if (plusp count)
                    (values (list open? (1- count) limit) :released)
                    (values state :not-held))))))

(defun ad-run-ops (limit ops)
  "True when a real gate and the model agree on every step of OPS."
  (let ((gate (make-admission-gate limit))
        (state (list nil 0 limit))
        (codes #(:open :close :admit :release)))
    (every (lambda (code)
             (let ((op (aref codes code)))
               (multiple-value-bind (next expected) (ad-model-step state op)
                 (let ((actual (ecase op
                                 (:open (open-admission-gate! gate) :none)
                                 (:close (close-admission-gate! gate) :none)
                                 (:admit (admit-request! gate))
                                 (:release (handler-case (progn (release-request! gate)
                                                                :released)
                                             (admission-not-held () :not-held))))))
                   (setf state next)
                   (and (eq actual expected)
                        (eq (admission-gate-open? gate) (first state))
                        (= (admission-in-flight gate) (second state)))))))
           ops)))

(define-test admission-random-histories-agree-with-a-pure-model
  (multiple-value-bind (passed? failure)
      (check-property
       "a gate and its model agree on random open, close, admit and release sequences"
       (gen-tuple (gen-integer 1 4) (konbini.lib.test-support:gen-list (gen-integer 0 3) 60))
       (lambda (items) (ad-run-ops (first items) (second items)))
       :cases 1000)
    (declare (ignore failure))
    (true passed? "the property failed")))
