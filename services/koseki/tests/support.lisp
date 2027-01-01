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

;;; The configuration of a service. The secrets are canaries, so a leak of one can be found.

(defparameter *blocklist-line* "canary~~~blocklisted~~~"
  "The one line of the blocklist of a test's service.")

(defun key-text (name)
  "The octets of the canary NAME as the text of a verifier key: 64 hexadecimal digits."
  ;; the structure is defined in a later file
  (declare (notinline canary-name canary-octets))
  (map 'string #'code-char
       (hex-text (canary-octets (find name (koseki-canaries) :key #'canary-name :test #'string=))
                 nil)))

(defun secret (text) (konbini.lib.config:make-secret-handle text))

(defun slice-for (path &key (name "koseki") (pool-size 2) (checkout-timeout-ms 500)
                         (readiness-timeout-ms 500) (settings '()))
  "The configuration slice of the service NAME, in the application's form: a value for each
required key and the default, or a small number, of every other that has one. SETTINGS, a list of
\(SUFFIX . VALUE), goes before those: it adds an optional key or gives another value."
  (sort (mapcar (lambda (entry) (cons (concatenate 'string name "." (car entry)) (cdr entry)))
                (remove-duplicates
                 (append
                  settings
                  (list (cons "database.checkout-timeout-ms" checkout-timeout-ms)
                        (cons "database.path" path)
                        (cons "database.pool-size" pool-size)
                        (cons "database.readiness-timeout-ms" readiness-timeout-ms)
                        (cons "session-verifier-key-ref" (secret (key-text "session-verifier-key")))
                        (cons "session-verifier-key-label" "s2")
                        (cons "token-verifier-key-ref" (secret (key-text "token-verifier-key")))
                        (cons "token-verifier-key-label" "t2")
                        (cons "password-blocklist-ref" (secret *blocklist-line*)))
                  (copy-list '(("session.absolute-ttl-seconds" . 2592000)
                               ("session.idle-ttl-seconds" . 604800)
                               ("password-setup.ttl-seconds" . 86400)
                               ("api-tokens.max-per-subject" . 25)
                               ("auth.max-failures-per-login-and-client" . 10)
                               ("auth.max-failures-per-client" . 100)
                               ("auth.window-seconds" . 900)
                               ("auth.max-tracked-keys" . 100000)
                               ("auth.max-concurrent-hashes" . 2)
                               ("auth.hash-wait-ms" . 2000)
                               ("maintenance.interval-hours" . 24)
                               ("audit.retention-days" . 365)
                               ("deletion.lease-seconds" . 300)
                               ("deletion.retry-base-seconds" . 60)
                               ("deletion.max-attempts" . 10))))
                 :key #'car :test #'string= :from-end t))
        #'string< :key #'car))

(defun service-of (slice &key (name "koseki") (clock (constantly 0))
                           (random-octets (make-fake-entropy 1))
                           (wall-clock (constantly 1789309531482)) (log-event (constantly nil))
                           (worker-settings '(:restart-max 5 :restart-window-seconds 3600
                                              :cancel-wait-ms 10000 :max-free-recoveries 2))
                           (jitter (constantly 0)) (report-worker-event (constantly nil))
                           (claims-open? (constantly nil)) (process-generation "generation-1")
                           (deletion-participants '())
                           (purge-participant (constantly :not-running)))
  "A service with the configuration SLICE, constructed as the application constructs one, but that its
claim gate is closed: the two workers run and claim and change nothing, unless a test is about one of
them and gives a CLAIMS-OPEN? of its own. The build has no participant, and the port calls nobody."
  (make-koseki-service :name name :process-generation process-generation :configuration slice
                       :wall-clock wall-clock :clock clock
                       :random-octets random-octets :log-event log-event
                       :worker-settings worker-settings :jitter jitter
                       :report-worker-event report-worker-event :claims-open? claims-open?
                       :deletion-participants deletion-participants
                       :purge-participant purge-participant))

(defun service-at (path &key (name "koseki"))
  "A service on the database at PATH."
  (service-of (slice-for path :name name) :name name))

(defun call-with-opening (opening function)
  "The values of FUNCTION while OPEN-ARGON2! is OPENING, a function of the real one."
  (sb-int:encapsulate 'open-argon2! 'support-opening opening)
  (unwind-protect (funcall function)
    (sb-int:unencapsulate 'open-argon2! 'support-opening)))

(defun open-and-fake (open)
  "The OPENING of a start in a test: libargon2 is opened, and the fake is what hashes."
  (funcall open)
  (fake-argon2-value (make-fake-argon2)))

(defun await-or-nil! (function &key (tries 12000))
  "The first true value of FUNCTION, asked again every 5 ms, or NIL after TRIES, 60 s: a bound for a
test that would never end, not one that a slow machine meets."
  (nlet again ((tries tries))
    (let ((value (funcall function)))
      (cond (value value)
            ((zerop tries) nil)
            (t (sleep 0.005)
               (again (1- tries)))))))

(defun await! (what function)
  "The first true value of FUNCTION, as AWAIT-OR-NIL! asks for it, or an error that names WHAT."
  (or (await-or-nil! function) (error "it never came: ~A" what)))

(defun worker-healthy? (service)
  "True when both workers of SERVICE, which is started, have reported and are well."
  (null (health-reasons (konbini.lib.lifecycle:supervisor-health
                         (konbini.service.koseki::%supervisor service)))))

(defun start! (service context ledger &key (opening #'open-and-fake))
  "START-SERVICE!, which makes a hash of 64 MiB, with the fake library in its place. No value. The
start does not wait for the report of a worker that is not critical, so this does: a service is
degraded until then."
  (call-with-opening opening (lambda () (start-service! service context ledger)))
  (await! "the report of the worker" (lambda () (worker-healthy? service)))
  (values))

(defun stop-in-time! (service)
  "STOP-SERVICE!, which waits for the end of the worker. One that has not ended after a minute, as
AWAIT! waits, never will: its thread is ended here, so that the suite goes on, and the test fails. No
value."
  (let* ((start (get-internal-real-time))
         (context (open-context
                   :deadline-ms 60000
                   :clock (lambda ()
                            (floor (* 1000 (- (get-internal-real-time) start))
                                   internal-time-units-per-second)))))
    (stop-service! service context)
    (let ((stuck (and (zerop (operation-remaining-ms context)) (worker-threads))))
      (when stuck
        (mapc #'sb-thread:terminate-thread stuck)
        (await! "the end of a thread that was ended" (lambda () (null (worker-threads))))
        (error "the worker did not end")))
    (values)))

(defun worker-threads (&optional (names '("maintenance" "deletion")))
  "The threads of the workers called NAMES of every service that this process has started."
  (remove-if-not (lambda (thread)
                   (and (sb-thread:thread-alive-p thread)
                        (some (lambda (name)
                                (search (format nil "worker ~A generation" name)
                                        (sb-thread:thread-name thread)))
                              names)))
                 (sb-thread:list-all-threads)))

(defun stop-and-release! (service ledger)
  "Drain and stop SERVICE and release LEDGER, as the application does: the handle of the worker refuses
while its thread is alive. What RELEASE-HANDLES! answers. Also for a start that failed."
  (drain-service! service)
  (let ((released '()))
    (unwind-protect (stop-in-time! service)
      (setf released (multiple-value-list (release-handles! ledger))))
    ;; a thread that has ended may still be listed for a moment
    (await! "the end of the worker's threads"
            (lambda () (every #'sb-thread:thread-alive-p (sb-thread:list-all-threads))))
    (values-list released)))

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
    (unwind-protect (progn (start! service (open-context) ledger)
                           (funcall function service ledger))
      (stop-and-release! service ledger))))

(defmacro with-started-service ((service ledger path-or-service) &body body)
  "BODY with SERVICE, the one given or one on the database at the path given, started and LEDGER its handles, which are
released afterwards."
  `(call-with-started-service ,path-or-service (lambda (,service ,ledger)
                                      (declare (ignorable ,service ,ledger))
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
