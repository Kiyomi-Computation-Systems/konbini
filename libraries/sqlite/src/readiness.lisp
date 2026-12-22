(in-package #:konbini.lib.sqlite)

;;;; The readiness probe (ADR 0005, "Connection and transaction contract";
;;;; ADR 0007, "Health"). It never takes a request connection and never
;;;; waits behind request checkouts.

(defstruct (readiness-probe (:copier nil) (:constructor %make-readiness-probe)
                            (:predicate nil))
  "A :PROBE connection of its own and the lock that lets one health request
at a time use it."
  (connection nil :read-only t)
  (lock nil :read-only t))

(defun open-readiness-probe! (path)
  "A READINESS-PROBE for the database at PATH: one :PROBE connection."
  (check-type path string)
  (%make-readiness-probe :connection (open-connection! path :probe)
                         :lock (sb-thread:make-mutex :name "konbini readiness probe")))

(defun close-readiness-probe! (probe)
  "Close PROBE's connection. Idempotent. Return no value."
  (check-type probe readiness-probe)
  (close-connection! (readiness-probe-connection probe))
  (values))

(defun check-database-readiness (pool probe budget-ms readiness-timeout-ms)
  "Whether the database behind POOL can serve now, decided within
(MIN BUDGET-MS READINESS-TIMEOUT-MS) milliseconds. BUDGET-MS is what is
left of the health request's budget, an integer that may be zero or
negative; READINESS-TIMEOUT-MS is 1 to 5000. Return one keyword, the first
that applies:

- :BUDGET-EXHAUSTED when BUDGET-MS is below 1; nothing is touched;
- :POOL-CLOSED when POOL is closed;
- :POOL-SATURATED when POOL has no idle connection. No connection is
  checked out, no waiter is added and no query runs;
- :PROBE-BUSY when another thread holds PROBE for the whole bound;
- :DATABASE-BUSY when the probe's query waited for a lock for the whole of
  what was left of the bound. The probe sets its own connection's busy
  timeout to that remainder first, so the wait ends by itself;
- :DATABASE-UNAVAILABLE for any other DATABASE-ERROR from the query, or
  when PROBE is closed;
- :READY otherwise.

The query reads one row of the migration history. It signals nothing for
a state of the database or the pool."
  (check-type pool pool)
  (check-type probe readiness-probe)
  (check-type budget-ms integer)
  (check-type readiness-timeout-ms (integer 1 5000))
  (let ((bound-ms (min budget-ms readiness-timeout-ms))
        (start (get-internal-real-time)))
    (cond ((< budget-ms 1) :budget-exhausted)
          ((pool-closed? pool) :pool-closed)
          ((zerop (pool-idle-count pool)) :pool-saturated)
          ((not (sb-thread:grab-mutex (readiness-probe-lock probe)
                                      :timeout (/ bound-ms 1000)))
           :probe-busy)
          (t (unwind-protect
                  (%probe-query (readiness-probe-connection probe)
                                (max 1 (- bound-ms (%elapsed-ms start))))
               (sb-thread:release-mutex (readiness-probe-lock probe)))))))

(defun %elapsed-ms (start)
  "Whole milliseconds since START, a GET-INTERNAL-REAL-TIME reading."
  (floor (* 1000 (- (get-internal-real-time) start)) internal-time-units-per-second))

(defun %probe-query (connection remaining-ms)
  "Lower CONNECTION's busy timeout to REMAINING-MS and read a history row."
  (handler-case
      (progn (set-connection-busy-timeout! connection remaining-ms)
             (query-rows connection "SELECT id FROM schema_migrations ORDER BY id LIMIT 1")
             :ready)
    (database-busy () :database-busy)
    (database-error () :database-unavailable)))
