(in-package #:konbini.service.koseki.tests)

;;;; The database file of a test, and a service on it.

(defvar *directory-name* (format nil "konbini-koseki-~36R-~36R/" (get-universal-time)
                                 (random (expt 36 8) (make-random-state t)))
  "The one name, below the temporary directory, of each test's directory in turn. The lock
of a database is never given back: its file stays open for the life of the process, once for
each name (ADR 0005), and `make test` runs every suite in one process.")

(defun call-with-directory (function)
  "Call FUNCTION with the path koseki.db in a new empty directory, a native namestring, and
remove the directory afterwards. One call at a time: a second inside it would get the same
directory."
  (let ((directory (ensure-directories-exist
                    (uiop:ensure-directory-pathname
                     (merge-pathnames *directory-name* (uiop:temporary-directory))))))
    (unwind-protect
         (funcall function (concatenate 'string
                                        (sb-ext:native-namestring (truename directory))
                                        "koseki.db"))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

(defmacro with-path ((path) &body body)
  "BODY with PATH the path of a database that does not exist yet."
  `(call-with-directory (lambda (,path) ,@body)))

(defun migrate! (path &optional (registry (koseki-registry)))
  "Bring the database at PATH up to REGISTRY; the identifiers applied."
  (migrate-database! (acquire-database-lock! path) registry
                     (constantly "2026-01-01T00:00:00Z") "test"))

(defmacro with-database ((path) &body body)
  "BODY with PATH the path of a new database at Koseki's current history."
  `(with-path (,path) (migrate! ,path) ,@body))

(defun call-with-connection (path role function)
  (let ((connection (open-connection! path role)))
    (unwind-protect (funcall function connection)
      (close-connection! connection))))

(defmacro with-connection ((connection path &optional (role :worker)) &body body)
  "BODY with CONNECTION a connection of ROLE to the database at PATH."
  `(call-with-connection ,path ,role (lambda (,connection) ,@body)))

(defun slice-for (path &key (name "koseki") (pool-size 2) (checkout-timeout-ms 500)
                         (readiness-timeout-ms 500))
  "The configuration slice of the service NAME, in the application's form."
  (flet ((entry (suffix value) (cons (concatenate 'string name ".database." suffix) value)))
    (list (entry "checkout-timeout-ms" checkout-timeout-ms)
          (entry "path" path)
          (entry "pool-size" pool-size)
          (entry "readiness-timeout-ms" readiness-timeout-ms))))

(defun service-of (slice &optional (name "koseki"))
  "A service with the configuration SLICE, constructed as the application constructs one."
  (make-koseki-service :name name :process-generation "generation-1" :configuration slice
                       :wall-clock (constantly 1789309531482)))

(defun service-at (path &key (name "koseki"))
  "A service on the database at PATH."
  (service-of (slice-for path :name name) name))

(defun open-context (&key (clock (constantly 0)) (deadline-ms 1000000)
                       (stop-requested? (constantly nil)))
  "An operation context that neither aborts nor expires unless told to."
  (make-operation-context :deadline-ms deadline-ms :clock clock
                          :stop-requested? stop-requested?))

(defun aborted-at-check (number)
  "An operation context whose stop request is seen by check NUMBER of CHECK-OPERATION!,
counted from 1, and by every later one."
  (let ((checks 0))
    (open-context :stop-requested? (lambda () (>= (incf checks) number)))))

(defun call-with-started-service (path-or-service function)
  (let ((service (if (stringp path-or-service) (service-at path-or-service) path-or-service))
        (ledger (make-handle-ledger)))
    (unwind-protect (progn (start-service! service (open-context) ledger)
                           (funcall function service ledger))
      (release-handles! ledger))))

(defmacro with-started-service ((service ledger path-or-service) &body body)
  "BODY with SERVICE, the one given or one on the database at the path given, started and LEDGER its handles, which are
released afterwards."
  `(call-with-started-service ,path-or-service (lambda (,service ,ledger)
                                      (declare (ignorable ,ledger))
                                      ,@body)))

(defun milliseconds-of (function)
  "Two values: the first value of FUNCTION and the milliseconds its call took."
  (let* ((start (get-internal-real-time))
         (value (funcall function)))
    (values value (floor (* 1000 (- (get-internal-real-time) start))
                         internal-time-units-per-second))))

(defun lock-byte! (descriptor offset)
  "Take a write lock on the byte at OFFSET of DESCRIPTOR: fcntl F_OFD_SETLK (37) with a
struct flock of type F_WRLCK (1), SEEK_SET, one byte."
  (sb-alien:with-alien ((lock (sb-alien:array (sb-alien:unsigned 8) 32)))
    (let ((sap (sb-alien:alien-sap lock)))
      (dotimes (index 32) (setf (sb-sys:sap-ref-8 sap index) 0))
      (setf (sb-sys:signed-sap-ref-16 sap 0) 1
            (sb-sys:signed-sap-ref-64 sap 8) offset
            (sb-sys:signed-sap-ref-64 sap 16) 1)
      (unless (zerop (sb-alien:alien-funcall
                      (sb-alien:extern-alien "fcntl" (function sb-alien:int sb-alien:int
                                                               sb-alien:int (* t)))
                      descriptor 37 (sb-alien:addr (sb-alien:deref lock 0))))
        (error "the lock of byte ~D was not had" offset)))))

(defun call-with-busy-database (path function)
  "Call FUNCTION while a reader of the open database at PATH finds it busy. In WAL a read
does not wait for a writer, so this imitates another process that holds the recovery lock of
the write-ahead log's index, as the application's readiness tests do."
  (let* ((index (concatenate 'string path "-shm"))
         (descriptor (sb-unix:unix-open index sb-unix:o_rdwr 0)))
    (unwind-protect
         (progn
           (lock-byte! descriptor 120)
           (lock-byte! descriptor 122)
           (with-open-file (stream index :direction :io :element-type '(unsigned-byte 8)
                                         :if-exists :overwrite)
             (write-sequence (make-array 96 :element-type '(unsigned-byte 8) :initial-element 0)
                             stream))
           (funcall function))
      (sb-unix:unix-close descriptor))))

(defun open-descriptors ()
  "How many file descriptors this process has open."
  (length (directory "/proc/self/fd/*" :resolve-symlinks nil)))

(defun file-names (path)
  "The sorted names of the files beside PATH, itself included."
  (sort (mapcar #'file-namestring (uiop:directory-files (directory-namestring path)))
        #'string<))

(defun octets-of (path)
  (alexandria:read-file-into-byte-vector path))

(defun call-with-logged-copy (function)
  (with-database (path)
    (with-connection (keeper path)
      ;; a connection that has read keeps the log of the next one from being moved
      (query-rows keeper "SELECT subject FROM accounts")
      (with-connection (connection path)
        (execute! connection "INSERT INTO accounts VALUES ('s-1', 'hana', 'Hana', 'active', 1, 1, 1)"))
      (uiop:copy-file path (concatenate 'string path ".copy"))
      (uiop:copy-file (concatenate 'string path "-wal") (concatenate 'string path ".copy-wal")))
    (funcall function (concatenate 'string path ".copy"))))

(defmacro with-logged-copy ((path) &body body)
  "BODY with PATH the path of a database that no process has open and whose one account is in
its write-ahead log only, as after a kill."
  `(call-with-logged-copy (lambda (,path) ,@body)))

(defun file-contents (path)
  "The octets of the database at PATH and of its log, NIL for one that is absent."
  (mapcar (lambda (file) (and (probe-file file) (octets-of file)))
          (list path (concatenate 'string path "-wal"))))
