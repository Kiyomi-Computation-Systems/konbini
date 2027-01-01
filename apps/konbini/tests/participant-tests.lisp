;;;; The deletion participants in the application (Phase 3 plan, WP33; ADR 0002, "Deletion
;;;; participants"; ADR 0005, "Who takes the lock"; ADR 0007, "Drain and leased work"): the
;;;; locks of the disabled ones, the deletion-only opening and the work-claim gate. The
;;;; full profile has one, fake-akaibu, with the identifier archives. The keys of the
;;;; specification are profile-tests.lisp's; what a purge deletes and what its fence
;;;; refuses is the service's own tests'. Helpers of this file are prefixed PT-.

(in-package #:konbini.app.tests)

(alexandria:define-constant +pt-off+ '("application.service.fake-akaibu.enabled" . "false")
  :test #'equal)

(alexandria:define-constant +pt-operation+ "0190f5a1-7c3e-7b21-9d44-00000000d001"
  :test #'string=)

(defun pt-koseki-pairs (path)
  "Koseki's keys, its database at PATH."
  (cons (cons "koseki.database.path" path)
        (remove "koseki.database.path" (ks-pairs (directory-namestring path))
                :key #'car :test #'string=)))

(defun pt-environment (pairs)
  (mapcar (lambda (pair) (cons (konbini.lib.config:environment-name (car pair)) (cdr pair)))
          pairs))

(defun pt-variables (koseki akaibu &rest pairs)
  "The environment of a full application whose databases are at KOSEKI and AKAIBU, with
the configuration PAIRS besides."
  (pt-environment
   (st-allowing-insecure (append (pt-koseki-pairs koseki)
                                 (list (cons "fake-akaibu.database.path" akaibu))
                                 pairs))))

(defun pt-configuration (koseki akaibu &rest pairs)
  "The configuration of the full profile under PT-VARIABLES."
  (st-assemble-profile-configuration
   (konbini.app.full:make-full-profile)
   :reader (lambda () (apply #'pt-variables koseki akaibu pairs))
   :resolver #'ctf-secret))

(defun pt-participant ()
  "The specification of the participant archives."
  (first (profile-participants (konbini.app.full:make-full-profile))))

;;; The configuration of a disabled participant (ADR 0009 AC 6)

(define-test pt-the-path-of-a-disabled-participant-is-required-and-no-other-key-is-taken
  (flet ((problems (&rest pairs)
           (assembly-problems
            (konbini.app.full:make-full-profile)
            :resolver #'ctf-secret
            :reader (lambda ()
                      (append (pt-environment (pt-koseki-pairs "/data/koseki.db"))
                              (cons '("KONBINI_APPLICATION_SERVICE_FAKE_AKAIBU_ENABLED" . "false")
                                    pairs))))))
    (is equal '((:missing-required "fake-akaibu.database.path")) (problems))
    (is equal '((:malformed "fake-akaibu.database.path"))
        (problems '("KONBINI_FAKE_AKAIBU_DATABASE_PATH" . "akaibu.db")))
    ;; neither the file nor its directory need be there
    (is eq :assembled (problems '("KONBINI_FAKE_AKAIBU_DATABASE_PATH" . "/no/such/akaibu.db")))
    (is equal '((:inapplicable "fake-akaibu.database.pool-size"))
        (problems '("KONBINI_FAKE_AKAIBU_DATABASE_PATH" . "/no/such/akaibu.db")
                  '("KONBINI_FAKE_AKAIBU_DATABASE_POOL_SIZE" . "2")))))

;;; The locks

(defun pt-locks (koseki akaibu &key (pairs (list +pt-off+)) refuse)
  "Start and stop a full application whose lock function takes nothing, but signals the
condition that REFUSE, a function of a path, answers. The state it reached, the paths whose
lock it asked for, and the failures of its report."
  (let ((asked '()) (application nil) (state nil))
    (setf application
           (make-application
            (konbini.app.full:make-full-profile)
            (apply #'pt-configuration koseki akaibu pairs)
            :lock-function (lambda (path)
                             (push path asked)
                             ;; ADR 0005 AC 6: every lock before any service, and so
                             ;; before any database
                             (is equal '() (application-services application) "~A" path)
                             (let ((condition (and refuse (funcall refuse path))))
                               (when condition (error condition)))
                             path)
            :listen-function (fk-null-listen-function))
          state (start-application! application))
    (stop-application! application)
    (values state (reverse asked)
            (final-report-failures (application-final-report application)))))

(defmacro pt-with-koseki ((directory koseki) &body body)
  "BODY with the native namestring of a new DIRECTORY and the path of a migrated database of
Koseki in it."
  `(call-with-spine-directory
    (lambda (,directory)
      (let ((,koseki (ctf-migrate! ,directory "koseki"
                                   (konbini.service.koseki:koseki-registry))))
        ,@body))))

(define-test pt-a-disabled-participants-database-is-locked-and-is-not-made
  (pt-with-koseki (directory koseki)
    (let ((akaibu (concatenate 'string directory "akaibu.db")))
      (is equal (list :running (list koseki akaibu) '())
          (multiple-value-list (pt-locks koseki akaibu)))
      (false (probe-file akaibu)))))

(define-test pt-a-lock-of-a-disabled-participant-that-is-not-had-refuses-the-start
  (pt-with-koseki (directory koseki)
    (let ((akaibu (concatenate 'string directory "akaibu.db")))
      (flet ((failures (condition)
               (nth-value 2 (pt-locks koseki akaibu
                                      :refuse (lambda (path)
                                                (and (string= path akaibu) condition))))))
        (is equal '(("fake-akaibu" . "database_lock_held"))
            (failures (make-condition 'database-lock-held :path akaibu)))
        (is equal '(("fake-akaibu" . "database_lock_unavailable"))
            (failures (make-condition 'konbini.lib.sqlite:database-lock-unavailable
                                      :path akaibu :errno 40)))))))

(define-test pt-a-disabled-participant-whose-directory-takes-no-file-has-no-lock
  (pt-with-koseki (directory koseki)
    (let ((akaibu (concatenate 'string directory "absent/akaibu.db")))
      (is equal (list :running (list koseki) '())
          (multiple-value-list (pt-locks koseki akaibu)))
      (false (probe-file (concatenate 'string directory "absent/")))
      ;; nor one whose directory is there and cannot be written
      (let ((unwritable (ctf-directory directory "unwritable")))
        (pt-chmod! "500" unwritable)
        (unwind-protect
             (is equal (list :running (list koseki) '())
                 (multiple-value-list
                  (pt-locks koseki (concatenate 'string unwritable "akaibu.db"))))
          (pt-chmod! "700" unwritable)))
      ;; an enabled one's is asked for, whose failure stops the start
      (is equal (list :stopped (list koseki akaibu)
                      '(("fake-akaibu" . "database_lock_unavailable")))
          (multiple-value-list
           (pt-locks koseki akaibu
                     :pairs '()
                     :refuse (lambda (path)
                               (and (string= path akaibu)
                                    (make-condition 'konbini.lib.sqlite:database-lock-unavailable
                                                    :path path :errno 2)))))))))

;;; The deletion-only opening

(defun pt-open (akaibu function)
  "The opening of the participant at AKAIBU without an application, its values as a list."
  (multiple-value-list
   (konbini.app::%call-with-deletion-opening
    (pt-participant) (pt-configuration "/data/koseki.db" akaibu +pt-off+) function)))

(defun pt-not-called (connection)
  (declare (ignore connection))
  (error 'fk-error))

(defun pt-purge! (akaibu subject)
  "Purge SUBJECT through the deletion-only opening, by the specification's function."
  (pt-open akaibu (lambda (connection)
                    (funcall (service-spec-deletion-purge (pt-participant)) connection
                             :subject subject :operation +pt-operation+))))

(define-test pt-the-opening-runs-the-operations-of-the-specification-and-closes
  (call-with-spine-directory
   (lambda (directory)
     (let ((akaibu (ctf-migrate! directory "akaibu"
                                 (konbini.service.fake-akaibu:fake-akaibu-registry)))
           (receipt (cons +fixture-subject-id+ +pt-operation+))
           (kept nil))
       (is equal (list :opened :purged receipt) (pt-purge! akaibu +fixture-subject-id+))
       (is equal (list :opened :already-purged receipt) (pt-purge! akaibu +fixture-subject-id+))
       (is equal (list :opened (list receipt))
           (pt-open akaibu (service-spec-deletion-receipts (pt-participant))))
       (is equal '(:opened ()) (pt-open akaibu (service-spec-deletion-subjects (pt-participant))))
       ;; the connection is this call's own, and ends with it, however that ends
       (pt-open akaibu (lambda (connection)
                         (is eq :worker (konbini.lib.sqlite:connection-role connection))
                         (true (konbini.lib.sqlite:connection-open? connection))
                         (setf kept connection)))
       (false (konbini.lib.sqlite:connection-open? kept))
       (fail (pt-open akaibu (lambda (connection)
                               (setf kept connection)
                               (error 'fk-error)))
           fk-error)
       (false (konbini.lib.sqlite:connection-open? kept))))))

(defun pt-history (path)
  "The number of migrations the database at PATH has."
  (let ((connection (konbini.lib.sqlite:open-connection! path :verifier)))
    (unwind-protect (values (konbini.lib.sqlite:query-value
                             connection "SELECT count(*) FROM schema_migrations"))
      (konbini.lib.sqlite:close-connection! connection))))

(defun pt-chmod! (mode directory)
  (uiop:run-program (list "chmod" mode directory)))

(defun pt-copy! (database path)
  "Copy the file DATABASE to PATH, whose lock this process does not hold: a migration
takes the lock of the path it works on."
  (ensure-directories-exist path)
  (uiop:copy-file database path)
  path)

(defun pt-take-lock-file! (path)
  "The lock of the database at PATH taken as another process does, by an open file of its
own: the descriptor, or NIL when the lock is held. Closing it lets go of the lock."
  (let ((descriptor (sb-unix:unix-open (concatenate 'string path ".lock")
                                       (logior sb-unix:o_creat sb-unix:o_rdwr) #o600)))
    ;; LOCK_EX and LOCK_NB
    (cond ((zerop (sb-alien:alien-funcall
                   (sb-alien:extern-alien "flock" (function sb-alien:int sb-alien:int
                                                            sb-alien:int))
                   descriptor 6))
           descriptor)
          (t (sb-unix:unix-close descriptor) nil))))

(defun pt-lock-free? (path)
  "True when another process could take the lock of the database at PATH."
  (let ((descriptor (pt-take-lock-file! path)))
    (and descriptor (sb-unix:unix-close descriptor) t)))

(define-test pt-no-database-file-is-no-data-and-none-is-made
  ;; ADR 0002 and ADR 0012, "Database file absent", whatever the directory is like
  (call-with-spine-directory
   (lambda (directory)
     (flet ((path (name) (concatenate 'string directory name "/akaibu.db")))
       (is equal '(:absent) (pt-open (path "missing") #'pt-not-called) "no directory")
       (false (probe-file (concatenate 'string directory "missing/")))
       (ctf-directory directory "empty")
       (is equal '(:absent) (pt-open (path "empty") #'pt-not-called) "no file")
       (is equal '("akaibu.db.lock")
           (mapcar #'file-namestring
                   (uiop:directory-files (concatenate 'string directory "empty/"))))
       (let ((unwritable (ctf-directory directory "unwritable")))
         (pt-chmod! "500" unwritable)
         (unwind-protect
              (is equal '(:absent) (pt-open (path "unwritable") #'pt-not-called)
                  "no file, unwritable")
           (pt-chmod! "700" unwritable)))))))

(define-test pt-a-database-that-is-there-and-cannot-be-used-now-is-unavailable
  (call-with-spine-directory
   (lambda (directory)
     (let ((whole (ctf-migrate! directory "whole"
                                (konbini.service.fake-akaibu:fake-akaibu-registry))))
       (flet ((unavailable (reason akaibu)
                (is equal (list :unavailable reason) (pt-open akaibu #'pt-not-called)
                    "~A" akaibu)
                (true (konbini.lib.logging:event-code? reason))
                (is equal '() (%spine-descriptors-under akaibu) "a connection is left open")))
         ;; not whole: it is not migrated either
         (let ((pending (ctf-migrate!
                         directory "pending"
                         (konbini.lib.sqlite:make-registry
                          "fake-akaibu"
                          (butlast (konbini.lib.sqlite:registry-migrations
                                    (konbini.service.fake-akaibu:fake-akaibu-registry)))))))
           (unavailable "database_not_migrated" pending)
           (is = 2 (pt-history pending)))
         ;; another service's history
         (unavailable "migration_history_mismatch"
                      (ctf-migrate! directory "other"
                                    (konbini.service.koseki:koseki-registry)))
         (let ((damaged (concatenate 'string directory "damaged.db")))
           (alexandria:write-string-into-file
            (make-string 5000 :initial-element #\x) damaged)
           (unavailable "database_unavailable" damaged))
         ;; a directory that cannot be written, or not even looked into, with the file in it;
         ;; the lock file is there or it is not
         (dolist (row '(("500" "read" nil "database_lock_unavailable")
                        ("000" "blind" nil "database_lock_unavailable")
                        ("500" "locked" t "database_unavailable")))
           (destructuring-bind (mode name lock-file? reason) row
             (let* ((inner (ctf-directory directory name))
                    (path (pt-copy! whole (concatenate 'string inner "akaibu.db"))))
               (when lock-file?
                 (true (pt-lock-free? path)))
               (pt-chmod! mode inner)
               (unwind-protect (unavailable reason path)
                 (pt-chmod! "700" inner))))))))))

(define-test pt-an-opening-refused-while-another-process-has-the-lock-runs-nothing
  (call-with-spine-directory
   (lambda (directory)
     (let* ((path (pt-copy! (ctf-migrate! directory "whole"
                                          (konbini.service.fake-akaibu:fake-akaibu-registry))
                            (concatenate 'string directory "akaibu.db")))
            (other (pt-take-lock-file! path)))
       (true other)
       (unwind-protect
            (is equal '(:unavailable "database_lock_held") (pt-open path #'pt-not-called))
         (sb-unix:unix-close other))
       (is equal '(:opened ()) (pt-open path (constantly '())))))))

(define-test pt-an-opening-takes-the-lock-the-start-could-not-and-keeps-it
  ;; the volume of a disabled participant is mounted while the application runs
  (pt-with-koseki (directory koseki)
    (let* ((akaibu (concatenate 'string directory "late/akaibu.db"))
           (application (make-application (konbini.app.full:make-full-profile)
                                          (pt-configuration koseki akaibu +pt-off+)
                                          :listen-function (fk-null-listen-function))))
      (is eq :running (start-application! application))
      (pt-copy! (ctf-migrate! directory "whole"
                              (konbini.service.fake-akaibu:fake-akaibu-registry))
                akaibu)
      (true (pt-lock-free? akaibu) "the start had no directory to lock in")
      (is equal '(:opened nil)
          (pt-open akaibu (lambda (connection)
                            (declare (ignore connection))
                            (pt-lock-free? akaibu)))
          "during the opening")
      (false (pt-lock-free? akaibu) "after the opening")
      (stop-application! application)
      (false (pt-lock-free? akaibu) "after the stop"))))

(define-test pt-the-opening-is-of-a-participant
  (fail (konbini.app::%call-with-deletion-opening
         (profile-service (konbini.app.full:make-full-profile) :koseki)
         (pt-configuration "/data/koseki.db" "/data/akaibu.db")
         #'pt-not-called)
      type-error))

(defun pt-open-of (application function)
  "CALL-WITH-DELETION-OPENING of the archives of APPLICATION, its values as a list."
  (multiple-value-list
   (call-with-deletion-opening application
                               (first (profile-participants
                                       (activation-plan-profile (application-plan application))))
                               function)))

(defun pt-call-with-disabled-archives (function)
  "Call FUNCTION with a running full application whose archives are disabled and hold an
item of the fixture subject, its port, and the path of their database."
  (call-with-spine-directory
   (lambda (directory)
     ;; an earlier start of the service, enabled, made the data
     (let ((made (ctf-directory directory "made")))
       (ctf-call-with-application
        made '()
        (lambda (application port)
          (declare (ignore application))
          (is eql 201 (hc-parse-response
                       (hc-exchange port (ct-request-text
                                          :post "/api/v1/archives/items"
                                          (ct-post-headers (ct-authorization))
                                          "{\"title\":\"a\"}")
                                    :timeout 30)))))
       (let ((akaibu (concatenate 'string made "akaibu.db"))
             (koseki (concatenate 'string made "koseki.db")))
         (ct-call-with-served-application
          (konbini.app.full:make-full-profile)
          (lambda (port)
            (pt-configuration koseki akaibu +pt-off+
                              (cons "application.listener.port" (princ-to-string port))))
          (lambda (application port) (funcall function application port akaibu))))))))

(define-test pt-an-opening-starts-nothing-and-serves-no-request
  ;; ADR 0002 AC 11, the second sentence
  (pt-call-with-disabled-archives
   (lambda (application port akaibu)
     (flet ((served ()
              (list (hc-parse-response
                     (hc-exchange port (ct-request-text :get "/api/v1/archives/items"
                                                        (list (ct-authorization)) nil)
                                  :timeout 30))
                    (mapcar #'service-runtime-name (application-services application))
                    (mapcar (lambda (entry) (getf entry :name))
                            (application-health-report application))
                    (length (sw-routes application))
                    (length (sb-thread:list-all-threads)))))
       (let ((before (served)))
         (is eql 404 (first before))
         (false (member "fake-akaibu" (second before) :test #'string=))
         (is equal (second before) (third before))
         (is equal (list :opened (list +fixture-subject-id+))
             (pt-open-of application
                         (lambda (connection)
                           (is equal (subseq before 0 4) (subseq (served) 0 4)
                               "while it is open")
                           (funcall (service-spec-deletion-subjects (pt-participant))
                                    connection))))
         (is equal (list :opened :purged (cons +fixture-subject-id+ +pt-operation+))
             (pt-purge! akaibu +fixture-subject-id+))
         (is equal '(:opened ())
             (pt-open akaibu (service-spec-deletion-subjects (pt-participant))))
         (is equal (subseq before 0 4) (subseq (served) 0 4)))))))

(define-test pt-a-purged-subject-of-a-running-service-is-unauthorized-to-its-clients
  ;; ADR 0012 AC 43 as a client sees it; the operations are in the service's own tests
  (call-with-spine-directory
   (lambda (directory)
     (ctf-call-with-application
      directory '()
      (lambda (application port)
        (let ((recorder (make-ct-recorder :document (ct-document port))))
          (ctf-create! recorder port "a")
          (is eq :purged
              (second (pt-open-of application
                                  (lambda (connection)
                                    (funcall (service-spec-deletion-purge (pt-participant))
                                             connection :subject +ct-full-owner-id+
                                                        :operation +pt-operation+)))))
          (ct-check! recorder port :post "/api/v1/archives/items" 401 "archives.createItem"
                     :headers (ct-post-headers (ctf-owner)) :body "{\"title\":1}")
          ;; the fence is this service's and this subject's
          (ct-check! recorder port :get "/api/v1/archives/items" 200 "archives.listItems"
                     :headers (list (ct-authorization)))))))))

;;; The work-claim gate

(defclass pt-service ()
  ((claims-open? :initarg :claims-open? :reader pt-claims-open?)
   (seen :initarg :seen :reader pt-seen
         :documentation "A function that is given each operation and what the gate said."))
  (:documentation "A service that looks at its work-claim gate in every operation."))

(defun pt-look (service operation)
  (funcall (pt-seen service) operation (funcall (pt-claims-open? service))))

(defmethod preflight-service! ((service pt-service) context)
  (declare (ignore context))
  (pt-look service :preflight)
  (values))

(defmethod start-service! ((service pt-service) context ledger)
  (declare (ignore context ledger))
  (pt-look service :start)
  (values))

(defmethod service-health ((service pt-service) &optional context)
  (declare (ignore context))
  (pt-look service :health)
  (make-health :ready? t))

(defmethod drain-service! ((service pt-service))
  (pt-look service :drain)
  (values))

(defmethod stop-service! ((service pt-service) context)
  (declare (ignore context))
  (pt-look service :stop)
  (values))

(defun pt-call-with-gate (function)
  "Call FUNCTION with an application of the two services a and b, not started; the gate that
a's constructor was given, a function that calls it; and a function that answers what the
gates said in each operation so far, as (OPERATION OPEN?), oldest first."
  (let ((seen '()) (gate nil))
    (flet ((service (id)
             (make-service-spec
              :id id
              :constructor (lambda (&key claims-open? &allow-other-keys)
                             (when (eq id :a) (setf gate claims-open?))
                             (push (list :construct (funcall claims-open?)) seen)
                             (make-instance 'pt-service
                                            :claims-open? claims-open?
                                            :seen (lambda (operation open?)
                                                    (push (list operation open?) seen)))))))
      (let* ((profile (make-profile :id :p :services (list (service :a) (service :b))))
             (application
               (make-application
                profile (st-assemble-profile-configuration profile :reader (constantly '()))
                :listen-function (lambda (handler settings context)
                                   (declare (ignore handler settings context))
                                   (push (list :listen (funcall gate)) seen)
                                   (constantly t)))))
        (funcall function application (lambda () (funcall gate)) (lambda () (reverse seen)))))))

(define-test pt-the-claim-gate-is-open-while-the-application-runs-and-at-no-other-time
  ;; ADR 0007 APP-04 and APP-09, AC 42
  (pt-call-with-gate
   (lambda (application gate seen)
     (is eq :running (start-application! application))
     (is equal '((:construct nil) (:construct nil) (:preflight nil) (:preflight nil)
                 (:start nil) (:start nil) (:health nil) (:health nil) (:listen nil))
         (funcall seen))
     (true (funcall gate))
     (let ((before (length (funcall seen))))
       (stop-application! application)
       ;; closed before the first service drains
       (is equal '((:drain nil) (:drain nil) (:stop nil) (:stop nil))
           (sort (nthcdr before (funcall seen)) #'string< :key #'first)))
     (false (funcall gate)))))

(define-test pt-the-claim-gate-closes-when-a-critical-worker-ends-the-application
  ;; APP-10, on the thread that reports it, before any shutdown is asked for
  (pt-call-with-gate
   (lambda (application gate seen)
     (declare (ignore seen))
     (start-application! application)
     (true (funcall gate))
     (report-worker-event! application "b" :worker-terminal "w" t)
     (is eq :draining (application-state application))
     (false (funcall gate))
     (stop-application! application))))

(define-test pt-the-claim-gate-of-an-operator-command-is-closed
  (let ((gate nil))
    (konbini.app::%construct-for-command
     (make-service-spec :id :a
                        :constructor (lambda (&key claims-open? &allow-other-keys)
                                       (setf gate claims-open?)
                                       :service))
     (st-assemble-profile-configuration
      (make-profile :id :p :services (list (spec :a))) :reader (constantly '()))
     (constantly 0) nil '())
    (true (functionp gate))
    (false (funcall gate))))

;;; An opening on an enabled participant and the lifecycle of its service

(defun pt-call-with-enabled-participant (clock seen function)
  "Call FUNCTION with an application, not started, of the one service a, an enabled
participant with a database, on CLOCK. SEEN is called with each operation of the service."
  (call-with-spine-directory
   (lambda (directory)
     (let* ((path (ctf-migrate! directory "a"
                                (konbini.service.fake-akaibu:fake-akaibu-registry)))
            (profile
              (make-profile
               :id :p
               :services
               (list (make-service-spec
                      :id :a :database? t
                      :migration-registry #'konbini.service.fake-akaibu:fake-akaibu-registry
                      :deletion-participant "archives" :deletion-purge (constantly nil)
                      :deletion-receipts (constantly nil) :deletion-subjects (constantly nil)
                      :constructor (lambda (&key claims-open? &allow-other-keys)
                                     (make-instance 'pt-service
                                                    :claims-open? claims-open?
                                                    :seen (lambda (operation open?)
                                                            (declare (ignore open?))
                                                            (funcall seen operation)))))))))
       (funcall function
                (make-application
                 profile
                 (st-assemble-profile-configuration
                  profile :reader (constantly (list (cons "KONBINI_A_DATABASE_PATH" path))))
                 :clock clock :listen-function (fk-null-listen-function)))))))

(defun pt-refusal-of-opening (application spec)
  "(SERVICE STATE) of the PARTICIPANT-NOT-RUNNING of an opening, or its values."
  (handler-case (multiple-value-list
                 (call-with-deletion-opening application spec (constantly :called)))
    (participant-not-running (condition)
      (list (participant-not-running-service condition)
            (participant-not-running-state condition)))))

(define-test pt-an-enabled-participant-is-opened-while-its-service-runs-only
  ;; ADR 0007, "Drain and leased work": a programming error at any other time
  (let ((application nil) (spec nil) (told '()))
    (pt-call-with-enabled-participant
     (constantly 0)
     (lambda (operation)
       (push (list operation (pt-refusal-of-opening application spec)) told))
     (lambda (made)
       (setf application made
             spec (first (profile-participants (konbini.app::application-runtime-profile made))))
       (is equal '("a" nil) (pt-refusal-of-opening application spec) "not started")
       (is eq :running (start-application! application))
       (is equal '(:opened :called) (pt-refusal-of-opening application spec))
       (stop-application! application)
       (is equal '("a" :stopped) (pt-refusal-of-opening application spec))
       (is equal '((:preflight ("a" :preflighting)) (:start ("a" :starting))
                   (:health (:opened :called))
                   (:drain ("a" :draining)) (:stop ("a" :stopping)))
           (reverse told))
       (true (final-report-complete? (application-final-report application)))))))

(defun pt-call-with-opening-in-progress (application function)
  "Start APPLICATION, and call FUNCTION with a function that lets go an opening that is in
progress on another thread, and that thread."
  (let ((entered (sb-thread:make-semaphore))
        (go (sb-thread:make-semaphore)))
    (is eq :running (start-application! application))
    (let ((thread (sb-thread:make-thread
                   (lambda ()
                     (pt-open-of application
                                 (lambda (connection)
                                   (declare (ignore connection))
                                   (sb-thread:signal-semaphore entered)
                                   (true (sb-thread:wait-on-semaphore go :timeout 60))
                                   :finished))))))
      (unwind-protect
           (progn (true (sb-thread:wait-on-semaphore entered :timeout 60))
                  (funcall function (lambda () (sb-thread:signal-semaphore go)) thread))
        (sb-thread:signal-semaphore go)
        (sb-thread:join-thread thread :default nil)))))

(define-test pt-the-stop-of-an-enabled-participant-waits-for-an-opening-in-progress
  ;; The clock is what the wait reads: it lets the opening finish at its first reading after
  ;; the service drained. A stop that does not wait stops the service before that.
  (let ((let-go nil) (drained? nil) (running nil) (left nil))
    (pt-call-with-enabled-participant
     (lambda ()
       (when (and drained? let-go) (funcall let-go))
       0)
     (lambda (operation)
       (case operation
         (:drain (setf drained? t))
         (:stop (setf left (admission-in-flight
                            (konbini.app::service-runtime-openings
                             (first (application-services running))))))))
     (lambda (application)
       (pt-call-with-opening-in-progress
        application
        (lambda (go thread)
          (setf running application let-go go)
          (is eq :stopped (stop-application! application))
          (is eql 0 left "the openings in progress when the service was told to stop")
          (is equal '(:opened :finished) (sb-thread:join-thread thread :default nil))
          (let ((report (application-final-report application)))
            (true (final-report-complete? report))
            (is equal '() (final-report-unreleased report)))))))))

(define-test pt-an-opening-that-outlasts-the-deadline-is-reported-as-not-released
  (let ((now 0) (drained? nil))
    (pt-call-with-enabled-participant
     (lambda () (when drained? (incf now 1000)) now)
     (lambda (operation) (when (eq :drain operation) (setf drained? t)))
     (lambda (application)
       (pt-call-with-opening-in-progress
        application
        (lambda (go thread)
          (is eq :stopped (stop-application! application))
          (let ((report (application-final-report application)))
            (false (final-report-complete? report))
            (is equal '(("a" :deletion-opening)) (final-report-unreleased report))
            (is = 1 (application-exit-status application)))
          (funcall go)
          ;; nothing was forced: the call goes on to its end
          (is equal '(:opened :finished) (sb-thread:join-thread thread :default nil))))))))
