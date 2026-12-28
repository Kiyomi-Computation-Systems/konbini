(in-package #:konbini.lib.sqlite)

;;;; The request pool (ADR 0005, "Connection and transaction contract").
;;;; A pool is a value its service owns; nothing here is global.

(defstruct (pool (:copier nil) (:constructor %make-pool) (:predicate nil))
  "A fixed set of :REQUEST connections to one database. Internal slots."
  (path "" :read-only t :type string)
  (size 0 :read-only t :type (integer 0))
  (checkout-timeout-ms 0 :read-only t :type (integer 0))
  (lock nil :read-only t)
  (available nil :read-only t)
  (idle '() :type list)
  (waiters 0 :type (integer 0))
  (lost 0 :type (integer 0))
  (closed? nil :type boolean))

(defmethod print-object ((pool pool) stream)
  "Print the size, the idle count and whether it is closed."
  (print-unreadable-object (pool stream :type t)
    (format stream "~D connections, ~D idle~:[~; closed~]" (pool-size pool)
            (length (pool-idle pool)) (pool-closed? pool))))

(defun make-pool! (path size checkout-timeout-ms &key (opener #'open-connection!))
  "A pool of SIZE (1 to 64) :REQUEST connections to PATH, all opened before
this returns. CHECKOUT-TIMEOUT-MS is 1 to 30000. OPENER is called as
(OPENER PATH :REQUEST) for each connection; it exists so a test can make
the third opening fail. When an opening signals, every connection already
opened is closed, each one even when another's close signals, and the
opener's condition continues."
  (check-type path string)
  (check-type size (integer 1 64))
  (check-type checkout-timeout-ms (integer 1 30000))
  (check-type opener (or function symbol))
  (let ((connections (%open-connections opener path size)))
    (%make-pool :path path :size size :checkout-timeout-ms checkout-timeout-ms
                :lock (sb-thread:make-mutex :name "konbini pool")
                :available (sb-thread:make-waitqueue :name "konbini pool")
                :idle connections)))

(defun %close-all! (connections)
  "Close every one of CONNECTIONS, a list, even when a close signals a
DATABASE-ERROR; then the first such condition continues."
  (let ((conditions (remove nil
                            (mapcar (lambda (connection)
                                      (handler-case (progn (close-connection! connection) nil)
                                        (database-error (condition) condition)))
                                    connections))))
    (unless (endp conditions)
      (error (first conditions)))))

(defun %open-or-close (opener path opened)
  "Call OPENER once; when it leaves without a connection, close OPENED. The
condition of the opener is the one that continues: one a close signals is
not worth masking it."
  (let ((connection nil))
    (unwind-protect
         (progn (setf connection (funcall opener path :request))
                connection)
      (unless connection
        (handler-case (%close-all! opened)
          (database-error () nil))))))

(defun %open-connections (opener path count)
  "COUNT connections from OPENER; all closed again if one opening leaves."
  (nlet next ((remaining count) (opened '()))
    (if (zerop remaining)
        (nreverse opened)
        (next (1- remaining) (cons (%open-or-close opener path opened) opened)))))

(defun close-pool! (pool)
  "Close POOL: mark it closed, wake every waiting acquirer, close the idle
connections. A connection checked out now is closed when it is returned.
Every idle connection is closed even when the close of one signals a
DATABASE-ERROR; the first such condition then continues. Closing a closed
pool does nothing. Return no value."
  (check-type pool pool)
  (let ((idle (sb-thread:with-mutex ((pool-lock pool))
                (prog1 (if (pool-closed? pool) '() (pool-idle pool))
                  (setf (pool-closed? pool) t
                        (pool-idle pool) '())
                  (sb-thread:condition-broadcast (pool-available pool))))))
    (%close-all! idle))
  (values))

(defun pool-idle-count (pool)
  "The number of idle connections now. It takes no lease and does not wait."
  (check-type pool pool)
  (length (pool-idle pool)))

(defun pool-waiter-count (pool)
  "The number of threads waiting for a connection now."
  (check-type pool pool)
  (pool-waiters pool))

(defun pool-lost-count (pool)
  "The number of connections POOL has lost: ones a borrower closed or broke,
so that they were closed on return and not put back (see %RELEASE!). The pool
never replaces one. A leased connection is no loss, and neither is one closed
because the pool is closed. It takes no lease and does not wait."
  (check-type pool pool)
  (pool-lost pool))

(defun call-with-pooled-connection (pool function)
  "Check a connection out of POOL, call FUNCTION with it, return it to the
pool whatever way FUNCTION leaves, and return FUNCTION's values.

When no connection is idle, wait up to the pool's checkout timeout, then
signal DATABASE-POOL-EXHAUSTED. On a closed pool, and for a waiter woken
by CLOSE-POOL!, signal DATABASE-POOL-CLOSED without waiting.

A connection is handed to one thread at a time. One that comes back inside
a transaction is rolled back before it is made available to another thread;
one whose rollback failed or left it in a transaction, one that comes back to
a closed pool, and one that comes back closed, is closed and not put back.
FUNCTION and POOL are checked, as a TYPE-ERROR, before a connection is
checked out."
  (check-type pool pool)
  (check-type function function)
  (let ((connection (%acquire! pool)))
    (unwind-protect (funcall function connection)
      (%release! pool connection))))

(defun %closed-error (pool)
  (error 'database-pool-closed :path (pool-path pool)))

(defun %acquire! (pool)
  "An idle connection of POOL, waiting for one up to the checkout timeout."
  (let* ((lock (pool-lock pool))
         (units (/ internal-time-units-per-second 1000))
         (deadline (+ (get-internal-real-time)
                      (* units (pool-checkout-timeout-ms pool)))))
    (sb-thread:with-mutex (lock)
      (nlet wait ()
        (cond ((pool-closed? pool) (%closed-error pool))
              ((pool-idle pool)
               (let ((connection (first (pool-idle pool))))
                 (setf (pool-idle pool) (rest (pool-idle pool)))
                 connection))
              (t
               (let ((remaining (- deadline (get-internal-real-time))))
                 (when (<= remaining 0)
                   (error 'database-pool-exhausted :path (pool-path pool)))
                 (incf (pool-waiters pool))
                 (unwind-protect
                      (sb-thread:condition-wait (pool-available pool) lock
                                                :timeout (/ remaining
                                                            internal-time-units-per-second))
                   ;; CONDITION-WAIT with a timeout can return without the mutex.
                   (unless (sb-thread:holding-mutex-p lock)
                     (sb-thread:grab-mutex lock))
                   (decf (pool-waiters pool)))
                 (wait))))))))

(defun %usable-on-return? (connection)
  "Roll back what CONNECTION has open; true when it can go back to the pool:
it is open, the rollback did not signal, and SQLite reports no transaction."
  (and (connection-open? connection)
       (handler-case
           (with-connection-guard (connection)
             (%rollback! connection)
             (not (%sqlite-in-transaction? connection)))
         (database-error () nil))))

(defun %release! (pool connection)
  "Put CONNECTION back, or close it when POOL is closed or it is not usable."
  (let* ((usable? (%usable-on-return? connection))
         (keep? (sb-thread:with-mutex ((pool-lock pool))
                  (cond ((pool-closed? pool) nil)
                        (usable?
                         (setf (pool-idle pool) (cons connection (pool-idle pool)))
                         (sb-thread:condition-notify (pool-available pool))
                         t)
                        (t (incf (pool-lost pool))
                           nil)))))
    (unless keep?
      (handler-case (close-connection! connection)
        (database-error () nil)))))

(defmacro with-pooled-connection ((connection pool) &body body)
  "BODY with CONNECTION bound to a connection checked out of POOL. The
connection must not be used or kept outside BODY."
  `(call-with-pooled-connection ,pool (lambda (,connection) ,@body)))
