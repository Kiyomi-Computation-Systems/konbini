(in-package #:konbini.lib.sqlite.tests)

(defun readiness-database (directory)
  (make-database directory "ready.db"
                 '("CREATE TABLE schema_migrations (id TEXT PRIMARY KEY, checksum TEXT, applied_at TEXT, application_revision TEXT)"
                   "INSERT INTO schema_migrations VALUES ('0001-a', 'x', 'y', 'z')")))

(defmacro with-readiness ((pool probe path &key (pool-size 1) (checkout-ms 2000)) &body body)
  (let ((path-value (gensym "PATH")))
    `(let* ((,path-value ,path)
          (,pool (make-pool! ,path-value ,pool-size ,checkout-ms))
          (,probe (open-readiness-probe! ,path-value)))
     (unwind-protect (progn ,@body)
       (close-readiness-probe! ,probe)
       (close-pool! ,pool)))))

(define-test a-healthy-database-is-ready-and-the-pool-is-untouched
  (with-temporary-directory (directory)
    (with-readiness (pool probe (readiness-database directory) :pool-size 2)
      (is eq :ready (check-database-readiness pool probe 1000 500))
      (is = 2 (pool-idle-count pool))
      (is = 0 (pool-waiter-count pool))
      (is eq :ready (check-database-readiness pool probe 100000 5000))
      (is = 2 (pool-idle-count pool)))))

(define-test an-empty-history-table-is-still-ready
  (with-temporary-directory (directory)
    (let ((path (make-database directory "empty.db"
                               '("CREATE TABLE schema_migrations (id TEXT PRIMARY KEY)"))))
      (with-readiness (pool probe path)
        (is eq :ready (check-database-readiness pool probe 1000 500))))))

(define-test a-saturated-pool-is-reported-at-once-without-a-waiter
  (with-temporary-directory (directory)
    (with-readiness (pool probe (readiness-database directory) :checkout-ms 2000)
      (with-pooled-connection (held pool)
        (declare (ignore held))
        (let ((watcher-saw-waiter nil)
              (stop nil))
          (let ((watcher (spawn (lambda ()
                                  (serapeum:nlet watch ()
                                    (when (plusp (pool-waiter-count pool))
                                      (setf watcher-saw-waiter t))
                                    (unless stop (sleep 0.001) (watch)))))))
            (multiple-value-bind (outcome ms)
                (call-timed (lambda () (check-database-readiness pool probe 5000 50)))
              (setf stop t)
              (finish watcher)
              (is eq :pool-saturated outcome)
              (true (< ms 500) "took ~D ms" ms)
              (false watcher-saw-waiter "the readiness check queued as a waiter")
              (is = 0 (pool-waiter-count pool)))))))))

(define-test an-exhausted-budget-touches-nothing
  (with-temporary-directory (directory)
    (with-readiness (pool probe (readiness-database directory))
      (let ((lock (konbini.lib.sqlite::readiness-probe-lock probe)))
        (sb-thread:with-mutex (lock)
          ;; the probe is held, the pool is open and idle: still the budget decides
          (is eq :budget-exhausted (check-database-readiness pool probe 0 500))
          (is eq :budget-exhausted (check-database-readiness pool probe -40 500))))
      (close-readiness-probe! probe)
      (is eq :budget-exhausted (check-database-readiness pool probe 0 500))
      (close-pool! pool)
      (is eq :budget-exhausted (check-database-readiness pool probe 0 500)))))

(defun probe-busy-timeout (probe)
  "The busy timeout the probe's connection has now."
  (getf (connection-settings (konbini.lib.sqlite::readiness-probe-connection probe))
        :busy-timeout))

(define-test the-budget-is-the-shorter-bound
  (with-temporary-directory (directory)
    (with-readiness (pool probe (readiness-database directory))
      ;; The value is the bound less the time the check itself used, so it is
      ;; a range, and the two bounds are told apart by the range.
      (is eq :ready (check-database-readiness pool probe 30 5000))
      (let ((value (probe-busy-timeout probe)))
        (true (<= 1 value 30) "budget 30, timeout 5000: ~D" value))
      (is eq :ready (check-database-readiness pool probe 30 250))
      (let ((value (probe-busy-timeout probe)))
        (true (<= 1 value 30) "budget 30, timeout 250: ~D" value))
      (is eq :ready (check-database-readiness pool probe 5000 250))
      (let ((value (probe-busy-timeout probe)))
        (true (<= 1 value 250) "budget 5000, timeout 250: ~D" value)
        (true (> value 30) "the timeout, not the budget, bounds it: ~D" value)))))

(define-test a-closed-pool-is-reported-closed
  (with-temporary-directory (directory)
    (with-readiness (pool probe (readiness-database directory))
      (close-pool! pool)
      (is eq :pool-closed (check-database-readiness pool probe 1000 500)))))

(define-test a-closed-probe-is-database-unavailable
  (with-temporary-directory (directory)
    (with-readiness (pool probe (readiness-database directory))
      (close-readiness-probe! probe)
      (close-readiness-probe! probe)
      (is eq :database-unavailable (check-database-readiness pool probe 1000 500))
      (is = 1 (pool-idle-count pool)))))

(define-test a-database-without-a-history-table-is-unavailable
  (with-temporary-directory (directory)
    (let ((path (make-database directory "nohistory.db" *items-schema*)))
      (with-readiness (pool probe path)
        (is eq :database-unavailable (check-database-readiness pool probe 1000 500))))))

(define-test a-probe-held-by-another-thread-is-probe-busy-within-the-bound
  (with-temporary-directory (directory)
    (with-readiness (pool probe (readiness-database directory))
      (let ((lock (konbini.lib.sqlite::readiness-probe-lock probe))
            (held (sb-thread:make-semaphore))
            (release (sb-thread:make-semaphore)))
        (let ((holder (spawn (lambda ()
                               (sb-thread:with-mutex (lock)
                                 (sb-thread:signal-semaphore held)
                                 (wait-for release))
                               :released))))
          (await held "the holder")
          (multiple-value-bind (outcome ms)
              (call-timed (lambda () (check-database-readiness pool probe 5000 300)))
            (is eq :probe-busy outcome)
            (true (>= ms 270) "gave up after ~D ms" ms)
            (true (< ms 1500) "took ~D ms: the wait is not ten times the bound" ms))
          (sb-thread:signal-semaphore release)
          (is equal '(:ok :released) (finish holder))
          (is eq :ready (check-database-readiness pool probe 1000 500)))))))

(define-test the-probe-connection-keeps-the-bound-it-was-given
  (with-temporary-directory (directory)
    (with-readiness (pool probe (readiness-database directory))
      (is = 5000 (probe-busy-timeout probe))
      (is eq :ready (check-database-readiness pool probe 100000 700))
      (let ((value (probe-busy-timeout probe)))
        (true (<= 1 value 700) "bound 700: ~D" value)
        (true (> value 250) "bound 700 is not the next bound: ~D" value))
      (is eq :ready (check-database-readiness pool probe 250 5000))
      (let ((value (probe-busy-timeout probe)))
        (true (<= 1 value 250) "bound 250: ~D" value)))))

(define-test the-probe-is-not-a-request-connection
  (with-temporary-directory (directory)
    (let ((path (readiness-database directory)))
      (with-readiness (pool probe path :pool-size 2)
        (is eq :probe (connection-role (konbini.lib.sqlite::readiness-probe-connection probe)))
        (with-pooled-connection (connection pool)
          (is = 5000 (getf (connection-settings connection) :busy-timeout))
          (is eq :ready (check-database-readiness pool probe 50 50)))))))
