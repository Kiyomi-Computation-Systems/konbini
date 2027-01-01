;;;; The deletion-only opening (ADR 0002, "Deletion participants"; ADR 0012,
;;;; "Participants"): how the application reaches the database of a participant beside its
;;;; service, or without one. It constructs and starts nothing. Shell code.

(in-package #:konbini.app)

(defun %lock-for-opening! (path)
  "Take the lock of the database at PATH, or find that this process has it. True then, and
NIL when no lock file can be made or opened there. DATABASE-LOCK-HELD passes through."
  (handler-case (and (konbini.lib.sqlite:acquire-database-lock! path) t)
    (konbini.lib.sqlite:database-lock-unavailable () nil)))

(defun %open-locked! (path registry-function role)
  "What %OPEN-CURRENT! answers for the file at PATH, whose lock this process has. A
KONBINI.LIB.SQLITE:DATABASE-ERROR passes through."
  (let ((connection (konbini.lib.sqlite:open-connection! path role))
        (current? nil))
    (unwind-protect
         (progn
           (setf current? (eq :current (konbini.lib.sqlite:database-history-state
                                        connection (funcall registry-function))))
           (if current?
               (values connection nil)
               (values nil "database_not_migrated")))
      (unless current?
        (konbini.lib.sqlite:close-connection! connection)))))

(defun %open-current! (path registry-function role)
  "A connection of ROLE on the database at PATH whose history is that of the registry that
REGISTRY-FUNCTION answers, or NIL and the reason there is none: :ABSENT when there is no
file, else a string that KONBINI.LIB.LOGGING:EVENT-CODE? takes. Nothing is left open with a
reason. The lock comes first: while another process has it, a RESTORE for example, a file
that is not there is not known to be absent."
  (handler-case
      (let ((locked? (%lock-for-opening! path)))
        (cond ((konbini.lib.sqlite:database-file-absent? path) (values nil :absent))
              ((not locked?) (values nil "database_lock_unavailable"))
              (t (%open-locked! path registry-function role))))
    (konbini.lib.sqlite:database-lock-held () (values nil "database_lock_held"))
    (konbini.lib.sqlite:database-error (condition)
      (values nil (first (%database-reason condition))))))

(defun %call-with-deletion-opening (spec configuration function &key (role :worker))
  "CALL-WITH-DELETION-OPENING without an application, at the path that CONFIGURATION, an
EFFECTIVE-CONFIG, holds for SPEC. The caller sees to it that the service of SPEC is not
started or stopped meanwhile: this is for a time when no participant runs, the
reconciliation of a start and an operator command (ADR 0002, \"Startup
reconciliation\"). ROLE is that of the connection. With :VERIFIER, for a FUNCTION that only
reads, the close moves no log that a killed process left into the database file; an empty
log, such as the reading itself makes, is removed."
  (check-type spec service-spec)
  (check-type (service-spec-deletion-participant spec) string)
  (check-type function function)
  (let ((path (konbini.lib.config:config-value
               configuration (database-path-key (service-spec-name spec)))))
    (multiple-value-bind (connection reason)
        (%open-current! path (service-spec-migration-registry spec) role)
      (cond (connection
             (unwind-protect (multiple-value-call #'values :opened (funcall function connection))
               (konbini.lib.sqlite:close-connection! connection)
               (when (eq :verifier role)
                 (%remove-empty-companions! path))))
            ((eq :absent reason) :absent)
            (t (values :unavailable reason))))))

(defun %admit-opening! (application spec)
  "Count an opening on the database of SPEC, an enabled service of APPLICATION, and return
its SERVICE-RUNTIME. PARTICIPANT-NOT-RUNNING unless that is :RUNNING. The look and the
count are one step, so the stop of the service misses no opening."
  (let* ((entry (find spec (application-services application) :key #'service-runtime-spec))
         (state (sb-thread:with-mutex ((application-runtime-record-mutex application))
                  (let ((state (and entry (service-runtime-state entry))))
                    (when (eq :running state)
                      (admit-request! (service-runtime-openings entry)))
                    state))))
    (unless (eq :running state)
      (error 'participant-not-running :service (service-spec-name spec) :state state))
    entry))

(defun call-with-deletion-opening (application spec function)
  "Call FUNCTION with a connection on the database of SPEC, a SERVICE-SPEC of APPLICATION
with a DELETION-PARTICIPANT, enabled or not. The connection is made for this call, with the
settings of every connection, and is closed when FUNCTION is left in any way. Nothing else
of the service exists for it: no service is constructed, and there is no pool, worker,
route or health observation. No database is created or migrated. The values are one of

  :OPENED VALUE...     FUNCTION was called, and answered the VALUEs;
  :ABSENT              there is no database file, whatever its directory is like: there is
                       nothing to delete;
  :UNAVAILABLE REASON  the database cannot be used now, a retryable failure. REASON is a
                       fixed word that KONBINI.LIB.LOGGING:EVENT-CODE? takes and holds no
                       path: \"database_lock_held\", another process has the lock;
                       \"database_lock_unavailable\", the lock file cannot be made or opened;
                       \"database_not_migrated\", the history is not whole;
                       \"migration_history_mismatch\", it is another's; and for a file that
                       cannot be opened \"database_unavailable\" or another of the words that
                       an operator command gives.

Under the last two FUNCTION was not called. A condition that FUNCTION signals passes
through.

The lock of the database is taken before anything is looked at, and is this process's until
it exits. START-APPLICATION! has taken it already, but for a disabled participant whose
directory took no file then: until the first call finds a directory there, another process
can have that lock.

An enabled participant is called only while its service is :RUNNING. At any other time, and
before APPLICATION has a plan, the call signals PARTICIPANT-NOT-RUNNING and opens nothing.
A call in progress is counted, and the stop of that service waits for it within the
shutdown deadline (STOP-APPLICATION!, 6), so FUNCTION must not stop APPLICATION. For a
disabled one the caller's own service waits (ADR 0007, \"Drain and leased work\")."
  (check-type application application-runtime)
  (check-type spec service-spec)
  (flet ((open! ()
           (%call-with-deletion-opening spec (application-runtime-configuration application)
                                        function))
         (disabled? ()
           (let ((plan (application-plan application)))
             (and plan (member spec (activation-plan-disabled plan) :test #'eq)))))
    (if (disabled?)
        (open!)
        (let ((entry (%admit-opening! application spec)))
          (unwind-protect (open!)
            (release-request! (service-runtime-openings entry)))))))
