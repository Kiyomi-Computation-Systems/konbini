(in-package #:konbini.lib.sqlite)

;;;; Lexical transactions (ADR 0005, "Connection and transaction contract").

;;; The depth counts the transaction (1) and the savepoints inside it; the
;;; savepoint of depth N is named konbini_sp_N.

(defun %savepoint-name (depth)
  (format nil "konbini_sp_~D" depth))

(defun %call-in-transaction (connection mode function)
  "The shared body of the two forms. MODE is :READ or :WRITE."
  (with-connection-guard (connection)
    (unless (connection-handle connection)
      (%misuse connection :closed))
    (let ((depth (connection-transaction-depth connection)))
      (%require-transaction-alive! connection)
      (cond ((zerop depth)
             (%call-in-outer-transaction connection mode function))
            ((and (eq mode :write) (eq (connection-transaction-mode connection) :read))
             (%misuse connection :write-inside-read))
            (t (%call-in-savepoint connection (1+ depth) function))))))

(defun %call-in-outer-transaction (connection mode function)
  "BEGIN, FUNCTION, COMMIT; a rollback unless the COMMIT went through."
  (%exec connection (ecase mode (:read "BEGIN") (:write "BEGIN IMMEDIATE")) '() nil
         :library? t)
  (setf (connection-transaction-depth connection) 1
        (connection-transaction-mode connection) mode)
  (let ((committed? nil))
    (unwind-protect
         (multiple-value-prog1 (funcall function)
           (%require-transaction-alive! connection)
           (%exec connection "COMMIT" '() nil :library? t)
           (setf committed? t))
      (unless committed?
        (%rollback! connection))
      (setf (connection-transaction-depth connection) 0
            (connection-transaction-mode connection) nil))))

(defun %call-in-savepoint (connection depth function)
  "SAVEPOINT, FUNCTION, RELEASE; ROLLBACK TO and RELEASE unless it went through."
  (let ((name (%savepoint-name depth))
        (released? nil))
    (%exec connection (format nil "SAVEPOINT ~A" name) '() nil :library? t)
    (setf (connection-transaction-depth connection) depth)
    (unwind-protect
         (multiple-value-prog1 (funcall function)
           (%require-transaction-alive! connection)
           (%exec connection (format nil "RELEASE ~A" name) '() nil :library? t)
           (setf released? t))
      (unless released?
        (when (and (connection-open? connection) (%sqlite-in-transaction? connection))
          (handler-case
              (progn (%exec connection (format nil "ROLLBACK TO ~A" name) '() nil :library? t)
                     (%exec connection (format nil "RELEASE ~A" name) '() nil :library? t))
            (database-error () nil))))
      (setf (connection-transaction-depth connection) (1- depth)))))

(defun call-with-read-transaction (connection function)
  "Call FUNCTION, of no arguments, inside a read transaction on CONNECTION
and return its values: a stable snapshot for several queries.

Outside any transaction this is BEGIN ... COMMIT. Inside a transaction of
either kind it is a savepoint with a name the library makes, released at
the end; no second BEGIN is ever sent. When FUNCTION leaves by a condition
or any other non-local exit, the transaction (or the savepoint) is rolled
back before the exit continues. FUNCTION and CONNECTION are checked, as a
TYPE-ERROR, before anything is begun."
  (check-type connection connection)
  (check-type function function)
  (%call-in-transaction connection :read function))

(defun call-with-write-transaction (connection function)
  "Call FUNCTION, of no arguments, inside a write transaction on CONNECTION
and return its values. Use it for every operation that might write, before
its first read.

Outside any transaction this is BEGIN IMMEDIATE ... COMMIT: the write lock
is taken at once, waiting up to the busy timeout, and a wait that fails is
DATABASE-BUSY with nothing begun. It never begins as a reader and upgrades,
so no stale-snapshot failure can occur. Inside a write transaction it is a
savepoint. Inside a read transaction it signals CONNECTION-MISUSE
:WRITE-INSIDE-READ and does not call FUNCTION.

A non-local exit rolls back (the whole transaction, or to the savepoint,
which is then released) before the exit continues. A COMMIT that fails is
followed by a rollback and its condition is signalled. FUNCTION and
CONNECTION are checked, as a TYPE-ERROR, before anything is begun."
  (check-type connection connection)
  (check-type function function)
  (%call-in-transaction connection :write function))

(defmacro with-read-transaction ((connection) &body body)
  "BODY inside CALL-WITH-READ-TRANSACTION on CONNECTION."
  `(call-with-read-transaction ,connection (lambda () ,@body)))

(defmacro with-write-transaction ((connection) &body body)
  "BODY inside CALL-WITH-WRITE-TRANSACTION on CONNECTION."
  `(call-with-write-transaction ,connection (lambda () ,@body)))
