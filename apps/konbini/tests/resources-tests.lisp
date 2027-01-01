;;;; What a real constructor, a start and a release take (ADR 0001, enforcement
;;;; checks "Prove construction performs no listener, thread, or database side
;;;; effect" and "Verify each service opens only its configured database path";
;;;; CD-03 and CD-04). The process's threads, its open descriptors (a socket is
;;;; one) and the files of the database's directory are compared by identity
;;;; before and after. What a call opens and closes again, or a thread that ends
;;;; inside it, is not seen.

(in-package #:konbini.app.tests)

;;; What the process holds

(defun rs-descriptors ()
  "(DESCRIPTOR . TARGET) of every open descriptor below 1024."
  (remove nil (mapcar (lambda (number)
                        (let ((target (sb-unix:unix-readlink
                                       (format nil "/proc/self/fd/~D" number))))
                          (and target (cons number target))))
                      (alexandria:iota 1024))))

(defun rs-threads ()
  "The live threads but SBCL's finalizer, which it starts when it likes: that
thread itself, not a thread of its name."
  (remove sb-impl::*finalizer-thread* (sb-thread:list-all-threads)))

(defun rs-files (directory)
  "The names of the files of DIRECTORY, a namestring ending in a slash."
  (sort (mapcar #'sb-ext:native-namestring
                (directory (concatenate 'string directory "*.*") :resolve-symlinks nil))
        #'string<))

(defstruct (rs-held (:copier nil))
  "What the process held at one moment."
  (descriptors '() :read-only t)
  (threads '() :read-only t)
  (files '() :read-only t))

(defun rs-hold (directory)
  (make-rs-held :descriptors (rs-descriptors) :threads (rs-threads)
                :files (rs-files directory)))

(defun rs-new-descriptors (before)
  "The targets of the descriptors open now that were not open in BEFORE."
  (mapcar #'cdr (set-difference (rs-descriptors) (rs-held-descriptors before)
                                :test #'equal)))

(defun rs-new-threads (before)
  (set-difference (rs-threads) (rs-held-threads before)))

(defun rs-count (name targets)
  (count name targets :test #'string=))

;;; One service of a profile, made as the coordinator makes it

(defun rs-koseki-pairs (profile directory)
  "Koseki's keys besides its database path, when PROFILE has it."
  (and (find "koseki" (profile-services profile) :key #'service-spec-name :test #'string=)
       (remove "koseki.database.path" (ks-pairs directory) :key #'car :test #'string=)))

(defun rs-configuration (profile path)
  "PROFILE's configuration with every database at PATH-or-beside it, each pool
of two connections."
  (let* ((directory (directory-namestring path))
         (pairs (append
                 (mapcan (lambda (name)
                           (list (cons (format nil "~A.database.path" name)
                                       (concatenate 'string directory name ".db"))
                                 (cons (format nil "~A.database.pool-size" name) "2")))
                         (mapcar #'service-spec-name
                                 (remove-if-not #'service-spec-database?
                                                (profile-services profile))))
                 (rs-koseki-pairs profile directory)))
         (variables (mapcar (lambda (pair)
                              (cons (konbini.lib.config:environment-name (car pair))
                                    (cdr pair)))
                            (st-allowing-insecure pairs))))
    (st-assemble-profile-configuration profile :reader (lambda () variables)
                                               :resolver #'ctf-secret)))

(defun rs-construct (profile name directory &key (clock (constantly 0))
                                             (configuration
                                              (rs-configuration
                                               profile (concatenate 'string directory "x"))))
  "The service NAME of PROFILE, from its constructor with what the coordinator
gives one, its databases under DIRECTORY, and CLOCK for its clock and jitter."
  (let ((spec (find name (profile-services profile) :key #'service-spec-name :test #'string=)))
    (funcall (service-spec-constructor spec)
             :name name
             :configuration (konbini.lib.config:config-slice configuration name)
             :process-generation "generation-1"
             :clock clock
             :worker-settings '(:restart-max 5 :restart-window-seconds 3600
                                :cancel-wait-ms 10000 :max-free-recoveries 2)
             :jitter clock
             :report-worker-event (constantly nil)
             :random-octets (lambda (count)
                              (make-array count :element-type '(unsigned-byte 8)
                                                :initial-element 1))
             :wall-clock (constantly 0)
             :log-event (constantly nil)
             :claims-open? (constantly nil)
             :deletion-participants (participant-identifiers profile)
             :purge-participant (constantly :not-running))))

;;; What a constructor calls (ADR 0001: construction has no side effect). What
;;; it opens and closes again, or starts and joins, leaves nothing to find, so
;;; the calls themselves are watched.

(defvar *rs-on-socket* nil
  "A function called when this thread makes a socket, while a test watches.")

(defmethod initialize-instance :before ((socket sb-bsd-sockets:socket) &key)
  ;; a method, not an encapsulation: SB-BSD-SOCKETS calls socket(2) by a call
  ;; that no encapsulation sees
  (when *rs-on-socket*
    (funcall *rs-on-socket*)))

(defun rs-watched ()
  "The functions a constructor has no business calling: opening a file (CL's
OPEN goes through SB-UNIX:UNIX-OPEN), reading the environment or a clock,
starting a thread and opening a database. A socket is watched apart
(*RS-ON-SOCKET*)."
  (list 'sb-unix:unix-open 'sb-posix:open 'sb-posix:getenv 'sb-ext:posix-getenv
        'get-universal-time 'get-internal-real-time 'sb-thread::start-thread
        'konbini.lib.sqlite:open-connection! 'sqlite:connect))

(defun rs-call-watching (function)
  "Call FUNCTION and answer the names of RS-WATCHED that this thread called
meanwhile, :SOCKET when it made one, and :GIVEN-CLOCK for the clock or the jitter FUNCTION is called
with."
  (let ((thread sb-thread:*current-thread*)
        (hits '())
        (names (remove-if-not #'fboundp (rs-watched))))
    (flet ((watch (name)
             (sb-int:encapsulate name 'rs-watch
                                 (lambda (called &rest arguments)
                                   (when (eq thread sb-thread:*current-thread*)
                                     (pushnew name hits))
                                   (apply called arguments)))))
      (unwind-protect
           (progn
             (sb-ext:without-package-locks (mapc #'watch names))
             (let ((*rs-on-socket* (lambda () (pushnew :socket hits))))
               (funcall function (lambda () (pushnew :given-clock hits) 0))))
        (sb-ext:without-package-locks
          (mapc (lambda (name) (sb-int:unencapsulate name 'rs-watch)) names))))
    (reverse hits)))

(defun rs-context ()
  (konbini.lib.lifecycle:make-operation-context :deadline-ms 1000000 :clock (constantly 0)))

(defun rs-call-with-migrated-directory (profile function)
  "Call FUNCTION with a directory holding a migrated database for each database
owner of PROFILE."
  (call-with-spine-directory
   (lambda (directory)
     (dolist (spec (profile-services profile))
       (when (service-spec-database? spec)
         (ctf-migrate! directory (service-spec-name spec)
                       (funcall (konbini.app::service-spec-migration-registry spec)))))
     (funcall function directory))))

(defun rs-check-service (profile name &key (connections 0) (threads 0) pool)
  "Construct NAME of PROFILE, start it and release it. Construction takes
nothing and calls nothing of RS-WATCHED, seen on a third construction, the
first two having loaded what is loaded once. The start takes CONNECTIONS connections to NAME's database, with their
files, and THREADS threads, and nothing else. The release lets go of all of it
and closes the pool, which POOL, a function of the started service, reads."
  (rs-call-with-migrated-directory
   profile
   (lambda (directory)
     (let* ((path (concatenate 'string directory name ".db"))
            (configuration (rs-configuration profile (concatenate 'string directory "x"))))
       (dotimes (i 2)
         (rs-construct profile name directory :configuration configuration))
       ;; started now, so that a collection during the construction does not
       (unless (typep sb-impl::*finalizer-thread* (quote sb-thread:thread))
         (sb-impl::finalizer-thread-start))
       (let* ((before (rs-hold directory))
              (service nil)
              (called (rs-call-watching
                       (lambda (clock)
                         (setf service (rs-construct profile name directory
                                                     :clock clock
                                                     :configuration configuration))))))
       (is equal '() called "construction called")
       (is equal '() (rs-new-descriptors before) "construction opened a descriptor")
       (is equal '() (rs-new-threads before) "construction made a thread")
       (is equal (rs-held-files before) (rs-files directory) "construction made a file")
       (let ((ledger (konbini.lib.lifecycle:make-handle-ledger))
             (held nil))
         (konbini.lib.lifecycle:start-service! service (rs-context) ledger)
         (unwind-protect
              (let ((opened (progn
                              ;; a worker opens its connection in its own thread, and the start does not
                              ;; wait for one that is not readiness-critical
                              (fk-wait-until (lambda ()
                                               (<= connections (rs-count path (rs-new-descriptors before)))))
                              (rs-new-descriptors before))))
                (is = connections (rs-count path opened) "connections: ~S" opened)
                (is equal '()
                    (remove-if (lambda (target)
                                 (member target (list path (format nil "~A-wal" path)
                                                      (format nil "~A-shm" path))
                                         :test #'string=))
                               opened)
                    "a start opened something that is not its database")
                (is = threads (length (rs-new-threads before)))
                (when pool (setf held (funcall pool service))))
           (konbini.lib.lifecycle:drain-service! service)
           (konbini.lib.lifecycle:stop-service! service (rs-context))
           (konbini.lib.lifecycle:release-handles! ledger))
         (true (fk-wait-until (lambda () (null (rs-new-threads before))))
               "a thread outlived the release")
         (is equal '() (rs-new-descriptors before) "the release left a descriptor open")
         (when pool
           (true held "the started service has no pool")
           (fail (konbini.lib.sqlite:with-pooled-connection (connection held) connection)
               'konbini.lib.sqlite:database-pool-closed))))))))

(define-test resources-of-koseki
  ;; the two pooled connections and the probe, and each worker's own; the supervisor's thread and
  ;; those of the two workers
  (rs-check-service (konbini.app.full:make-full-profile) "koseki"
                    :connections 5 :threads 3 :pool #'konbini.service.koseki:koseki-pool))

(define-test resources-of-fake-akaibu
  (rs-check-service (konbini.app.full:make-full-profile) "fake-akaibu"
                    :connections 3 :pool #'konbini.service.fake-akaibu::%pool))

(define-test resources-of-fake-shimbun
  (rs-check-service (konbini.app.full:make-full-profile) "fake-shimbun"))

(define-test resources-of-fake-tenki
  (rs-check-service (konbini.app.full:make-full-profile) "fake-tenki"))

(define-test resources-of-spine-store
  ;; two pooled connections, the probe and the worker's; the supervisor's
  ;; thread and the worker's
  (rs-check-service (konbini.app.spine:make-spine-profile) "spine-store"
                    :connections 4 :threads 2 :pool #'konbini.service.spine-store:spine-store-pool))

(define-test resources-of-spine-echo
  (rs-check-service (konbini.app.spine:make-spine-profile) "spine-echo"))

;;; The paths a started application has open (CD-04)

(defun rs-database-files (path)
  "The files a started application may hold of the database at PATH: the
database, SQLite's two companions and the lock file the application takes
(ADR 0005, \"Database lock\")."
  (list path (concatenate 'string path "-shm") (concatenate 'string path "-wal")
        (concatenate 'string path ".lock")))

(defun rs-unlocked-database (directory spec)
  "A migrated database of SPEC in a directory of DIRECTORY named after it, its
path. It is migrated elsewhere and copied: a migration takes the database's
lock, which this process then holds for good, so the lock file of a start
would not show."
  (let ((name (service-spec-name spec)))
    (ctf-migrate! (ctf-directory directory (concatenate 'string "made-" name)) name
                  (funcall (konbini.app::service-spec-migration-registry spec)))
    (let ((path (concatenate 'string (ctf-directory directory name) name ".db")))
      (uiop:copy-file (concatenate 'string directory "made-" name "/" name ".db") path)
      path)))

(defun rs-paths (targets)
  "The distinct files among TARGETS, descriptor targets: a socket or a pipe is
no path."
  (sort (remove-duplicates (remove-if-not (lambda (target) (char= #\/ (char target 0))) targets)
                           :test #'string=)
        #'string<))

(defun rs-check-paths (profile owners &rest pairs)
  "Start PROFILE with the database of each of its database owners in a
directory of its own, PAIRS set besides: the files opened are those of the
databases of OWNERS and the lock file of each other owner that is a deletion participant
(ADR 0005 AC 8), and no other file is opened or made."
  (call-with-spine-directory
   (lambda (directory)
     (let* ((specs (remove-if-not #'service-spec-database? (profile-services profile)))
            (names (mapcar #'service-spec-name specs))
            (paths (mapcar (lambda (spec)
                             (rs-unlocked-database directory spec))
                           specs))
            (variables (mapcar (lambda (pair)
                                 (cons (konbini.lib.config:environment-name (car pair))
                                       (cdr pair)))
                               (st-allowing-insecure
                                (append (mapcar (lambda (name path)
                                                  (cons (format nil "~A.database.path" name) path))
                                                names paths)
                                        (rs-koseki-pairs profile directory)
                                        pairs))))
            (application (make-application
                          profile
                          (st-assemble-profile-configuration profile
                                                          :reader (lambda () variables)
                                                          :resolver #'ctf-secret)
                          :listen-function (lambda (handler settings context)
                                             (declare (ignore handler settings context))
                                             (constantly t))))
            (locks (mapcar (lambda (spec path)
                             (and (service-spec-deletion-participant spec)
                                  (list (concatenate 'string path ".lock"))))
                           specs paths))
            (expected (sort (mappend (lambda (name path lock)
                                       (if (member name owners :test #'string=)
                                           (rs-database-files path)
                                           lock))
                                     names paths locks)
                            #'string<))
            (before (rs-hold directory)))
       (unwind-protect
            (progn
              (is eq :running (start-application! application))
              (is equal expected (rs-paths (rs-new-descriptors before)))
              ;; an owner that is off has its database alone, and a participant
              ;; its lock file: no companion
              (mapc (lambda (name path lock)
                      (unless (member name owners :test #'string=)
                        (is equal (cons path lock)
                            (rs-files (ctf-directory directory name)))))
                    names paths locks))
         (stop-application! application))))))

(define-test paths-of-the-full-profile
  (rs-check-paths (konbini.app.full:make-full-profile) '("koseki" "fake-akaibu")))

(define-test paths-of-the-full-profile-with-a-database-owner-disabled
  (rs-check-paths (konbini.app.full:make-full-profile) '("koseki")
                  '("application.service.fake-akaibu.enabled" . "false")))

(define-test paths-of-the-spine-profile
  (rs-check-paths (konbini.app.spine:make-spine-profile) '("spine-store")))
