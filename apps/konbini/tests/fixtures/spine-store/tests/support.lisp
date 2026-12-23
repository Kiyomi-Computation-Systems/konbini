(in-package #:konbini.service.spine-store.tests)

;;;; Helpers shared by the test files: temporary directories, migrated
;;;; databases, slices, contexts and a count of this process's open
;;;; descriptors on a database.

(defun call-with-temporary-directory (function)
  "Call FUNCTION with the native namestring, ending in a slash, of a new
empty directory below the temporary directory, and remove the directory
afterwards."
  (let* ((base (uiop:ensure-directory-pathname
                (merge-pathnames (format nil "konbini-spine-store-~36R-~36R/"
                                         (get-universal-time)
                                         (random (expt 36 8) (make-random-state t)))
                                 (uiop:temporary-directory))))
         (directory (ensure-directories-exist base)))
    (unwind-protect (funcall function (sb-ext:native-namestring (truename directory)))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

(defmacro with-temporary-directory ((directory) &body body)
  "BODY with DIRECTORY bound as CALL-WITH-TEMPORARY-DIRECTORY gives it."
  `(call-with-temporary-directory (lambda (,directory) ,@body)))

(defun path-in (directory name)
  "The path of NAME in DIRECTORY."
  (concatenate 'string directory name))

(defun migrate-with! (path registry)
  "Take the lock of PATH and bring its database up to REGISTRY."
  (migrate-database! (acquire-database-lock! path) registry
                     (constantly "2026-01-01T00:00:00Z") "test"))

(defun migrated-database (directory &optional (name "app.db"))
  "The path of a database in DIRECTORY at the current history of the store."
  (let ((path (path-in directory name)))
    (migrate-with! path (spine-store-registry))
    path))

(defun slice-for (path &key (name "spine-store") (pool-size 2) (checkout-timeout-ms 500)
                         (readiness-timeout-ms 500) (fail-step "none") (hold-start-ms 0)
                         (worker-fault "none") (worker-fault-generations 0)
                         (worker-critical :true) (worker-fault-armed :true)
                         (hold-connection-ms 0))
  "The slice of NAME for the database at PATH, as CONFIG-SLICE returns it."
  (flet ((key (suffix) (concatenate 'string name suffix)))
    (list (cons (key ".database.checkout-timeout-ms") checkout-timeout-ms)
          (cons (key ".database.path") path)
          (cons (key ".database.pool-size") pool-size)
          (cons (key ".database.readiness-timeout-ms") readiness-timeout-ms)
          (cons (key ".test.fail-step") fail-step)
          (cons (key ".test.hold-connection-ms") hold-connection-ms)
          (cons (key ".test.hold-start-ms") hold-start-ms)
          (cons (key ".test.worker-critical") worker-critical)
          (cons (key ".test.worker-fault") worker-fault)
          (cons (key ".test.worker-fault-armed") worker-fault-armed)
          (cons (key ".test.worker-fault-generations") worker-fault-generations))))

(defun store-at (path &rest options &key (name "spine-store") &allow-other-keys)
  "A store of NAME on PATH; OPTIONS are those of SLICE-FOR."
  (make-spine-store :name name :configuration (apply #'slice-for path options)
                    :process-generation "generation-1"))

(defun open-context (&key (stop-requested? (constantly nil)) (clock (constantly 0))
                       (deadline-ms 1000000))
  "An operation context that neither aborts nor expires unless told to."
  (make-operation-context :deadline-ms deadline-ms :clock clock
                          :stop-requested? stop-requested?))

(defun descriptors-on (path)
  "The number of descriptors this process holds on the file at PATH or on its
-wal or -shm companion (not its .lock file)."
  (let ((real (concatenate 'string (sb-ext:native-namestring (truename (directory-namestring path)))
                           (file-namestring path))))
    (count-if (lambda (descriptor)
                (let ((target (sb-unix:unix-readlink
                               (format nil "/proc/self/fd/~D" descriptor))))
                  (and target
                       (member target (list real (concatenate 'string real "-wal")
                                            (concatenate 'string real "-shm"))
                               :test #'string=))))
              (alexandria:iota 1024))))

(defun directory-names (directory)
  "The sorted names of the files and subdirectories of DIRECTORY."
  (sort (mapcar (lambda (entry)
                  (string-right-trim "/" (sb-ext:native-namestring entry)))
                (append (uiop:directory-files directory) (uiop:subdirectories directory)))
        #'string<))

(defun octets-of (path)
  "The octets of the file at PATH."
  (read-file-into-byte-vector path))

(defun join-or-fail (thread)
  "Join THREAD within five seconds; true when it ended."
  (not (eq :timeout (sb-thread:join-thread thread :timeout 5 :default :timeout))))

(defun only-empty-companions-added? (names directory path)
  "True when DIRECTORY holds NAMES, its content before a preflight of PATH,
and at most the -wal and -shm of PATH besides, with the -wal empty. The
preflight's connection never checkpoints, so that it cannot change the main
file; SQLite then leaves an empty -wal and a -shm when it closes."
  (let ((wal (concatenate 'string path "-wal"))
        (shm (concatenate 'string path "-shm")))
    (and (equal names (remove-if (lambda (name)
                                   (and (member name (list wal shm) :test #'string=)
                                        (not (member name names :test #'string=))))
                                 (directory-names directory)))
         (or (not (probe-file (sb-ext:parse-native-namestring wal)))
             (member wal names :test #'string=)
             (zerop (with-open-file (stream (sb-ext:parse-native-namestring wal)
                                            :element-type '(unsigned-byte 8))
                      (file-length stream)))))))

(defun settle! (store)
  "Drain and stop STORE so its worker ends, as the coordinator does before it
releases the handles. A fault the test asked for at either step is passed
over: the store stops its worker before it signals one."
  (handler-case (drain-service! store) (spine-store-fault () nil))
  (handler-case (stop-service! store (open-context)) (spine-store-fault () nil))
  (values))
