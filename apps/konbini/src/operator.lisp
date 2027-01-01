;;;; The operator commands (ADR 0005, "Verification, backup, and recovery",
;;;; "Upgrade, rollback, and restore" and "Operator command lock"): migrate,
;;;; verify-db, backup and restore; the operator commands of the services
;;;; (ADR 0014, "First administrator"); and the call of purge-unknown-subjects,
;;;; which is in unknown-subjects.lisp. Shell code: command.lisp reads the
;;;; command line, konbini.lib.sqlite does the work on the files.

(in-package #:konbini.app)

(define-condition command-interrupted (serious-condition)
  ((signal-number :initarg :signal-number :reader command-interrupted-signal-number
                  :documentation "The number of the signal: 15 or 2."))
  (:report (lambda (condition stream)
             (format stream "The command was interrupted by signal ~D."
                     (command-interrupted-signal-number condition))))
  (:documentation "SIGTERM or SIGINT arrived while an operator command ran.
It is signalled on the command's thread, so the command unwinds and its
cleanup forms run. It is not an ERROR: a handler of ERROR on the command's
path does not take a signal for a failure of its own."))

(define-condition operator-refusal (error)
  ((reason :initarg :reason :reader operator-refusal-reason
           :documentation "The safe reason, a string.")
   (fields :initarg :fields :initform '() :reader operator-refusal-fields
           :documentation "More fields of the event, a property list."))
  (:report (lambda (condition stream)
             (format stream "The command is refused (~A)."
                     (operator-refusal-reason condition))))
  (:documentation "An operator command found a reason of its own not to go on."))

(alexandria:define-constant +command-reasons+
    '("answer_invalid" "backup_destination_exists" "backup_failed"
      "backup_fingerprint_mismatch" "backup_modified" "backup_of_another_service"
      "backup_required" "backup_verification_failed" "command_error" "construction_failed"
      "database_busy" "database_error" "database_not_migrated" "database_setting_rejected"
      "database_unavailable" "deletion_reconciliation_failed" "lock_unavailable" "manifest_invalid" "manifest_missing"
      "migration_failed" "migration_history_mismatch" "migration_locked"
      "migration_registry_invalid" "operator_lock_held" "path_belongs_to_database"
      "restore_failed" "secret_too_large" "secret_unresolvable" "service_disabled"
      "service_has_no_database" "sqlite_runtime_unsupported" "unknown_command"
      "unknown_service")
  :test #'equal
  :documentation "Every reason the application itself gives in \"command_failed\", in
alphabetical order, and \"answer_invalid\", a detail of one. A service's command may not
answer them, so that a reason says who gave it. A test reads the sources of this system
and holds the list to them.")

(defun %refuse (reason &rest fields)
  "Signal OPERATOR-REFUSAL with REASON and FIELDS."
  (error 'operator-refusal :reason reason :fields fields))

(defun make-command-interrupter (thread)
  "A function of one argument, a signal's number, that signals
COMMAND-INTERRUPTED with it on THREAD the first time it is called and does
nothing afterwards: a second signal must not interrupt the cleanup the first
one began. The condition is signalled where THREAD may be interrupted: a
call into SQLite returns first (KONBINI.LIB.SQLITE defers interrupts around
each)."
  (check-type thread sb-thread:thread)
  (let ((used (list nil)))
    (lambda (signal-number)
      (unless (sb-ext:compare-and-swap (car used) nil t)
        (sb-thread:interrupt-thread
         thread (lambda () (error 'command-interrupted :signal-number signal-number))))
      (values))))

(defun install-command-signal-handlers! (&optional (thread sb-thread:*current-thread*))
  "Make SIGTERM and SIGINT call a MAKE-COMMAND-INTERRUPTER of THREAD, the
thread that runs an operator command, and return no value. It changes the
process's signal handling, which is global: the toplevel of the executable
calls it, for an operator command, and no test in the test image does."
  (check-type thread sb-thread:thread)
  (let ((interrupter (make-command-interrupter thread)))
    (flet ((handler (signal information context)
             (declare (ignore information context))
             (funcall interrupter signal)))
      (sb-sys:enable-interrupt sb-unix:sigterm #'handler)
      (sb-sys:enable-interrupt sb-unix:sigint #'handler)))
  (values))

;;; Files

(defun %file-there? (path)
  "True when anything is at PATH; a link is not followed."
  (and (sb-unix:unix-lstat path) t))

(defun %file-size (path)
  "The size in octets of the file at PATH, or NIL when nothing is there."
  (multiple-value-bind (ok device inode mode links uid gid rdev size) (sb-unix:unix-stat path)
    (declare (ignore device inode mode links uid gid rdev))
    (and ok size)))

(defun %write-new-file! (path text)
  "Create the file PATH with open(2) O_CREAT|O_EXCL, mode 0600, write TEXT to
it as UTF-8, sync it and close it. True when all of that was done. NIL, and
nothing removed, when something was there or the file could not be created.
A file this call created and could not finish is removed, on a non-local
exit too."
  (let ((descriptor (sb-unix:unix-open path
                                       (logior sb-unix:o_creat sb-unix:o_excl sb-unix:o_wronly)
                                       #o600))
        (written? nil))
    (when descriptor
      (let ((stream (sb-sys:make-fd-stream descriptor :output t :external-format :utf-8
                                                      :buffering :full :auto-close nil)))
        (unwind-protect
             (progn (write-string text stream)
                    (finish-output stream)
                    (setf written?
                          (zerop (sb-alien:alien-funcall
                                  (sb-alien:extern-alien "fsync"
                                                         (function sb-alien:int sb-alien:int))
                                  descriptor))))
          (close stream)
          (unless written?
            (sb-unix:unix-unlink path))))
      written?)))

(defun %parent-directory (path)
  "The directory part of the absolute native namestring PATH."
  (subseq path 0 (max 1 (position #\/ path :from-end t))))

(defun %remove-empty-companions! (path)
  "Remove the -wal and -shm that reading the database at PATH left beside
it, when the -wal holds nothing."
  (when (eql 0 (%file-size (concatenate 'string path "-wal")))
    (sb-unix:unix-unlink (concatenate 'string path "-wal"))
    (sb-unix:unix-unlink (concatenate 'string path "-shm")))
  (values))

(defun %belongs-to-database? (path database-path)
  "True when PATH begins with DATABASE-PATH: the database itself, or a name
beside it that SQLite or REPLACE-DATABASE! takes for the database's own (its
-wal, -shm and -journal, its lock file, its temporary file)."
  (and (<= (length database-path) (length path))
       (string= database-path path :end2 (length database-path))))

(defun %read-small-file (path)
  "The text of the file at PATH as UTF-8, or NIL when nothing is there, it
is not a regular file, it holds more than +MANIFEST-LIMIT+ octets, or it is
not UTF-8."
  (let ((size (%file-size path)))
    (when (and size (<= size +manifest-limit+) (%regular-file? path))
      (handler-case
          (with-open-file (stream (sb-ext:parse-native-namestring path)
                                  :external-format :utf-8)
            (let* ((text (make-string size))
                   (end (read-sequence text stream)))
              (subseq text 0 end)))
        (file-error () nil)
        (stream-error () nil)))))

;;; What a command works on

(defstruct (operator-context (:constructor %make-operator-context) (:copier nil))
  "What every step of an operator command needs."
  (service "" :type string :read-only t)
  (path "" :type string :read-only t)
  (registry nil :read-only t)
  (revision "" :type string :read-only t)
  (version "" :type string :read-only t)
  (clock #'get-universal-time :type function :read-only t)
  (lock-function #'identity :type function :read-only t)
  ;; the service has the reconciliation port: its database holds the accounts
  (reconciler? nil :type boolean :read-only t)
  (sink nil :read-only t))

(defun %context-time (context)
  "The time of CONTEXT's clock as RFC 3339."
  (rfc-3339-utc (funcall (operator-context-clock context))))

(defun %take-lock! (context)
  "The database lock of CONTEXT's database (ADR 0005, \"Operator command
lock\"). DATABASE-LOCK-HELD when another process holds it."
  (funcall (operator-context-lock-function context) (operator-context-path context)))

(defun %history (context path)
  "The history of the database at PATH against CONTEXT's registry, as two
values: the state, :FRESH, :PENDING or :CURRENT, and the identifiers
applied, in order. An absent file is :FRESH. MIGRATION-HISTORY-MISMATCH as
DATABASE-HISTORY-STATE signals it."
  (let ((registry (operator-context-registry context)))
    (if (not (%file-there? path))
        (values :fresh '())
        (let ((connection (konbini.lib.sqlite:open-connection! path :verifier)))
          (unwind-protect
               (multiple-value-bind (state pending)
                   (konbini.lib.sqlite:database-history-state connection registry)
                 (let ((ids (mapcar #'konbini.lib.sqlite:migration-id
                                    (konbini.lib.sqlite:registry-migrations registry))))
                   (values state (subseq ids 0 (- (length ids) (length pending))))))
            (konbini.lib.sqlite:close-connection! connection))))))

(defun %log! (context level code &rest fields)
  "Log the event CODE of CONTEXT's command, with the service first."
  (apply #'konbini.lib.logging:log-event! (operator-context-sink context) level code
         "service" (operator-context-service context) fields))

(defun %state-name (keyword)
  "KEYWORD as it stands in an event: lowercase, a hyphen as an underscore."
  (substitute #\_ #\- (string-downcase (symbol-name keyword))))

;;; backup

(defun %copy-history (context destination report)
  "The identifiers of the migrations the copy at DESTINATION holds, whose
verification gave REPORT, or NIL when it could not be read; the empty list
for a history CONTEXT's registry cannot judge. What reading the copy leaves
beside it is removed."
  (prog1 (if (and report
                  (member (konbini.lib.sqlite:verification-report-history report)
                          '(:current :pending :fresh)))
             (nth-value 1 (%history context destination))
             '())
    (%remove-empty-companions! destination)))

(defun %take-backup! (context destination &key (require-sound? t))
  "Back up CONTEXT's database to the new file DESTINATION and write its
manifest beside it (ADR 0005, `backup`); return the manifest. The copy is
verified by BACKUP-DATABASE!. With REQUIRE-SOUND? false a copy that does not
verify is kept, and its manifest says so (BACKUP-MANIFEST-VERIFIED?). A
destination or a manifest that exists is refused with
\"backup_destination_exists\" and left alone. When anything fails or
interrupts after the copy was made, the copy and a manifest this call made
are removed."
  (let ((manifest-path (manifest-path destination))
        (copied? nil)
        (manifest-written? nil)
        (done? nil))
    (when (%file-there? manifest-path)
      (%refuse "backup_destination_exists"))
    (unwind-protect
         (let ((report (konbini.lib.sqlite:backup-database!
                        (operator-context-path context) destination
                        (operator-context-registry context) :require-sound? require-sound?)))
           (setf copied? t)
           (let ((manifest
                   (make-backup-manifest
                    :service (operator-context-service context)
                    :fingerprint (concatenate 'string "sha256:"
                                              (konbini.lib.sqlite:file-sha-256 destination))
                    :revision (operator-context-version context)
                    :sqlite-version (konbini.lib.sqlite:loaded-sqlite-version)
                    :history (%copy-history context destination report)
                    :completed-at (%context-time context)
                    :verified? (and report
                                    (konbini.lib.sqlite:verification-sound? report)))))
             (unless (%write-new-file! manifest-path (manifest-text manifest))
               (%refuse "backup_failed" "detail" "manifest"))
             (setf manifest-written? t)
             ;; restore refuses a backup whose manifest is gone, so the
             ;; manifest's name has to be on disk too
             (unless (konbini.lib.sqlite:sync-path! (%parent-directory manifest-path))
               (%refuse "backup_failed" "detail" "manifest"))
             (setf done? t)
             manifest))
      (unless done?
        (when manifest-written?
          (sb-unix:unix-unlink manifest-path))
        (when copied?
          (dolist (suffix '("" "-wal" "-shm"))
            (sb-unix:unix-unlink (concatenate 'string destination suffix))))))))

(defun %backup! (context destination)
  "The `backup` command: 0 and the event \"backup_completed\"."
  (let ((manifest (%take-backup! context destination)))
    (%log! context :info "backup_completed"
           "history" (%joined (backup-manifest-history manifest))
           "fingerprint" (backup-manifest-fingerprint manifest)
           "sqlite_version" (backup-manifest-sqlite-version manifest)
           "completed_at" (backup-manifest-completed-at manifest))
    0))

;;; verify-db

(defun %report-fields (report)
  "The fields of a verification report, for an event."
  (list "sqlite_version" (konbini.lib.sqlite:verification-report-sqlite-version report)
        "journal_mode" (konbini.lib.sqlite:verification-report-journal-mode report)
        "history" (%state-name (konbini.lib.sqlite:verification-report-history report))
        "integrity" (%state-name (konbini.lib.sqlite:verification-report-integrity report))
        "foreign_key_tables" (%joined
                              (konbini.lib.sqlite:verification-report-foreign-key-tables
                               report))))

(defun %verify-db! (context)
  "The `verify-db` command: the event \"database_verified\" with the report,
and 0 when the report is VERIFICATION-SOUND?, 1 when it is not."
  (let* ((report (konbini.lib.sqlite:verify-database (operator-context-path context)
                                                     (operator-context-registry context)))
         (sound? (konbini.lib.sqlite:verification-sound? report)))
    (apply #'%log! context (if sound? :info :error) "database_verified"
           (append (%report-fields report) (list "sound" (if sound? :true :false))))
    (if sound? 0 1)))

;;; migrate

(defun %migrate! (context backup)
  "The `migrate` command: 0 and the event \"migration_completed\"."
  (let ((lock (%take-lock! context)))
    (multiple-value-bind (state applied) (%history context (operator-context-path context))
      (let ((backup-needed? (and (eq state :pending) (consp applied))))
        (when backup-needed?
          (unless backup
            (%refuse "backup_required"))
          (%take-backup! context backup))
        (let ((newly (konbini.lib.sqlite:migrate-database!
                      lock (operator-context-registry context)
                      (lambda () (%context-time context)) (operator-context-revision context))))
          (%log! context :info "migration_completed"
                 "applied" (%joined newly)
                 "backup" (if backup-needed? :true :false))
          0)))))

;;; restore

(defun %read-manifest (context source)
  "The manifest of the backup at SOURCE, after the checks of restore's step
1: it is there, it is a manifest, it is of CONTEXT's service, and SOURCE is
the file it was written for and has not been written to since."
  (let* ((text (or (%read-small-file (manifest-path source))
                   (%refuse (if (%file-there? (manifest-path source))
                                "manifest_invalid"
                                "manifest_missing"))))
         (manifest (or (parse-manifest text) (%refuse "manifest_invalid"))))
    (unless (string= (backup-manifest-service manifest) (operator-context-service context))
      (%refuse "backup_of_another_service"))
    (unless (string= (backup-manifest-fingerprint manifest)
                     (concatenate 'string "sha256:" (konbini.lib.sqlite:file-sha-256 source)))
      (%refuse "backup_fingerprint_mismatch"))
    (when (plusp (or (%file-size (concatenate 'string source "-wal")) 0))
      (%refuse "backup_modified"))
    manifest))

(defun %verify-source (context source)
  "Restore's step 2: the report of the backup at SOURCE, which must be
VERIFICATION-SOUND?: a history this build does not know is refused."
  (let ((report (konbini.lib.sqlite:verify-database source (operator-context-registry context))))
    (%remove-empty-companions! source)
    (unless (konbini.lib.sqlite:verification-sound? report)
      (apply #'%refuse "backup_verification_failed" (%report-fields report)))
    report))

(defun %say-when-reconciled! (context)
  "The event \"reconciliation_at_next_start\" after the database of any service was replaced: `restore` does not
reconcile (ADR 0005, \"Restore and account deletion\": \"It prints a notice that the next start will\")."
  (%log! context :info "reconciliation_at_next_start" "notice" "The next start reconciles deletions."))

(defun %say-what-to-repeat! (context)
  "The event \"deletions_to_repeat\" after the database of the service with the reconciliation port was
replaced: an account deleted since the backup can be back, and no receipt need be left that says so (ADR
0005, `restore`; ADR 0012, \"Limits after restoring Koseki\"). Nothing for another service."
  (when (operator-context-reconciler? context)
    (%log! context :warn "deletions_to_repeat"
           "instruction" "Repeat every deletion made since this backup was taken.")))

(defun %restore! (context source backup confirm?)
  "The `restore` command (ADR 0005, the six steps). Without CONFIRM? it does
steps 1 and 2, which change nothing, logs \"restore_planned\" and returns 0.
With it: 0 and \"restore_completed\" when the restored database is sound, 1
and the same event at :ERROR when it is not.

The copy of the present database (step 4) must be made whole, but need not
verify: a database this build cannot judge, one with a later history or with
damage, is what a restore is for (owner decision, 2026-12-23). The event and
the copy's manifest say whether it verified.

Every \"restore_completed\" is followed by \"reconciliation_at_next_start\" (%SAY-WHEN-RECONCILED!), and that
of the service with the reconciliation port then by \"deletions_to_repeat\" (%SAY-WHAT-TO-REPEAT!).

From the replacement to its event, interrupts are deferred: a signal that
arrives once the replacement began waits for it, and a replacement that goes
through is reported before the signal is acted on. One that fails while a
signal waits, after the busy timeout for one, logs only
\"command_interrupted\", which does not say what became of the database."
  (%read-manifest context source)
  (let ((source-report (%verify-source context source))
        (path (operator-context-path context)))
    (cond ((not confirm?)
           (%log! context :info "restore_planned"
                  "confirmed" :false
                  "backup_history" (%state-name
                                    (konbini.lib.sqlite:verification-report-history
                                     source-report))
                  "database_exists" (if (%file-there? path) :true :false)
                  "would" (if (%file-there? path)
                              "backup_database,replace_database"
                              "replace_database"))
           0)
          (t
           (let* ((lock (%take-lock! context))
                  (previous? (%file-there? path))
                  (previous-verified? (and previous?
                                           (backup-manifest-verified?
                                            (%take-backup! context backup
                                                           :require-sound? nil)))))
             (sb-sys:without-interrupts
               (let* ((report (konbini.lib.sqlite:replace-database!
                               lock source (operator-context-registry context)))
                      (sound? (konbini.lib.sqlite:verification-sound? report)))
                 (apply #'%log! context (if sound? :info :error) "restore_completed"
                        (append (%report-fields report)
                                (list "migrate_needed"
                                      (if (eq :pending
                                              (konbini.lib.sqlite:verification-report-history
                                               report))
                                          :true :false)
                                      "previous_backup" (if previous? :true :false)
                                      "previous_backup_verified"
                                      (if previous-verified? :true :false)
                                      "completed_at" (%context-time context))))
                 (%say-when-reconciled! context)
                 (%say-what-to-repeat! context)
                 (if sound? 0 1))))))))

;;; The command of a service

(defun %construct-for-command (spec configuration wall-clock sink participants)
  "The service of SPEC, constructed as `serve` constructs it and not started, for one
of its operator commands: its log goes to SINK. PARTICIPANTS are the PARTICIPANT-IDENTIFIERS
of the profile. It has no worker, so a report of one is dropped and no participant is called. A constructor that signals an ERROR or returns NIL is refused with
\"construction_failed\"."
  (let ((random-octets #'konbini.lib.random:random-octets))
    (or (handler-case
            (%construct-service
             spec configuration
             :generation (make-process-generation random-octets)
             :clock #'monotonic-ms
             :jitter (%default-jitter random-octets)
             :report-worker-event (constantly nil)
             :wall-clock wall-clock
             :random-octets random-octets
             :on-event (lambda (level code &rest fields)
                         (apply #'konbini.lib.logging:log-event! sink level code fields))
             ;; no worker, so nothing is claimed
             :claims-open? (constantly nil)
             :deletion-participants participants
             :purge-participant #'closed-participant-port)
          (error () nil))
        (%refuse "construction_failed"))))

(defun %require-current! (context)
  "Refuse, with \"database_not_migrated\", a database of CONTEXT that is absent or
whose history is not whole: a service's command does not migrate (ADR 0014)."
  (let ((state (%history context (operator-context-path context))))
    (unless (eq state :current)
      (%refuse "database_not_migrated" "detail" (%state-name state))))
  (values))

(defun %resolved-options (command options resolver)
  "OPTIONS, the property list of an action of the OPERATOR-COMMAND COMMAND, with each
SECRET-REFERENCE replaced by the SECRET-HANDLE of what RESOLVER gives for it. One that
cannot be resolved is refused with \"secret_unresolvable\" or \"secret_too_large\", and
the option's name."
  (mappend
   (lambda (option)
     (let* ((id (command-option-id option))
            (value (getf options id)))
       (cond ((null value) '())
             ((not (command-option-secret? option)) (list id value))
             (t (multiple-value-bind (handle fault)
                    (konbini.lib.config:resolve-secret-reference value resolver)
                  (case fault
                    ((nil) (list id handle))
                    (:secret-too-large
                     (%refuse "secret_too_large" "option" (command-option-name option)))
                    (t (%refuse "secret_unresolvable"
                                "option" (command-option-name option)))))))))
   (operator-command-options command)))

(defun %commands-own-reason? (object)
  "True when OBJECT is a reason the function of a service's command may answer."
  (and (konbini.lib.logging:event-code? object)
       (not (member object +command-reasons+ :test #'string=))))

(defun %call-command! (command service connection options)
  "Call COMMAND's function and return the exit status 0 for :DONE. A refusal of its own
is refused with its reason. An ERROR that is not a DATABASE-ERROR, and an answer
outside the protocol of MAKE-OPERATOR-COMMAND, is refused with \"command_error\"; the
event has the condition's type and never its report, which could hold a value."
  (multiple-value-bind (answer reason)
      (handler-case (apply (operator-command-function command) service connection options)
        ((and error (not konbini.lib.sqlite:database-error)) (condition)
          (%refuse "command_error" "condition" (symbol-name (type-of condition)))))
    (cond ((eq :done answer) 0)
          ((and (eq :refused answer) (%commands-own-reason? reason))
           (%refuse reason))
          (t (%refuse "command_error" "detail" "answer_invalid")))))

(defun %service-command! (context spec configuration name options resolver wall-clock
                          participants)
  "Run the operator command NAME of the service of SPEC with OPTIONS, in the order of ADR
0014, \"First administrator\". PARTICIPANTS are what %CONSTRUCT-FOR-COMMAND takes. The service is constructed; the database lock is taken
when the command writes; the database must be migrated; the secrets are resolved; the
function is called with a connection, which is closed whatever becomes of it. The
function of a command that does not write is called inside a read transaction, in which
the library refuses every statement that writes: no lock was taken for one. Return the
exit status."
  (let ((command (or (find name (service-spec-commands spec)
                           :key #'operator-command-name :test #'string=)
                     (%refuse "unknown_command")))
        (path (operator-context-path context)))
    (unless (konbini.lib.config:config-true?
             configuration (service-enabled-key (service-spec-name spec)))
      (%refuse "service_disabled"))
    (let ((service (%construct-for-command spec configuration wall-clock
                                           (operator-context-sink context) participants)))
      (when (operator-command-writes? command)
        (%take-lock! context))
      (%require-current! context)
      (let* ((options (%resolved-options command options resolver))
             (connection (konbini.lib.sqlite:open-connection!
                          path (if (operator-command-writes? command) :worker :verifier))))
        (unwind-protect
             (if (operator-command-writes? command)
                 (%call-command! command service connection options)
                 (konbini.lib.sqlite:with-read-transaction (connection)
                   (%call-command! command service connection options)))
          (konbini.lib.sqlite:close-connection! connection))))))

;;; Reasons

(defun %database-reason (condition)
  "The safe reason of CONDITION, a KONBINI.LIB.SQLITE:DATABASE-ERROR, and the
fields that go with it, as a list: the reason first."
  (flet ((detail (keyword) (list "detail" (%state-name keyword))))
    (typecase condition
      (konbini.lib.sqlite:database-lock-held (list "operator_lock_held"))
      (konbini.lib.sqlite:database-lock-unavailable (list "lock_unavailable"))
      (konbini.lib.sqlite:database-unavailable
       (list* "database_unavailable"
              (detail (konbini.lib.sqlite:database-unavailable-reason condition))))
      (konbini.lib.sqlite:database-setting-rejected
       (list* "database_setting_rejected"
              (detail (konbini.lib.sqlite:database-setting-rejected-setting condition))))
      (konbini.lib.sqlite:migration-history-mismatch
       (list* "migration_history_mismatch"
              (detail (konbini.lib.sqlite:migration-history-mismatch-reason condition))))
      (konbini.lib.sqlite:migration-locked (list "migration_locked"))
      (konbini.lib.sqlite:migration-failed
       (list "migration_failed"
             "migration" (konbini.lib.sqlite:migration-failed-id condition)
             "statement" (konbini.lib.sqlite:migration-failed-statement-index condition)))
      (konbini.lib.sqlite:migration-registry-invalid (list "migration_registry_invalid"))
      (konbini.lib.sqlite:backup-destination-exists (list "backup_destination_exists"))
      (konbini.lib.sqlite:backup-failed
       (list "backup_failed"
             "detail" (%state-name (konbini.lib.sqlite:backup-failed-cause condition))))
      (konbini.lib.sqlite:restore-failed
       (list "restore_failed"
             "detail" (%state-name (konbini.lib.sqlite:restore-failed-cause condition))))
      (konbini.lib.sqlite:sqlite-runtime-unsupported (list "sqlite_runtime_unsupported"))
      (konbini.lib.sqlite:database-busy (list "database_busy"))
      (t (list "database_error" "condition" (symbol-name (type-of condition)))))))

;;; The command

(defun %operator-action? (object)
  "True when OBJECT has the form of an action of COMMAND-OUTCOME for an
operator command."
  (and (alexandria:proper-list-p object)
       (member (first object) '(:migrate :verify-db :backup :restore :service-command
                                :purge-unknown-subjects))
       (evenp (length (rest object)))
       ;; the one command that works on the databases of several services
       (or (eq :purge-unknown-subjects (first object))
           (stringp (getf (rest object) :service)))
       (or (not (eq :service-command (first object)))
           (stringp (getf (rest object) :command)))))

(defun %action-command (action)
  "The name, as the command line gives it, of the command of ACTION."
  (ecase (first action)
    (:migrate "migrate")
    (:verify-db "verify-db")
    (:backup "backup")
    (:restore "restore")
    (:purge-unknown-subjects "purge-unknown-subjects")
    (:service-command (getf (rest action) :command))))

(defun %service-context (action profile configuration facts clock lock-function sink)
  "The OPERATOR-CONTEXT of ACTION, and the SERVICE-SPEC of its service, which must be
in PROFILE and have a database and a registry function."
  (let* ((service (getf (rest action) :service))
         (spec (find service (profile-services profile)
                     :key #'service-spec-name :test #'string=)))
    (cond ((null spec) (%refuse "unknown_service"))
          ((not (and (service-spec-database? spec) (service-spec-migration-registry spec)))
           (%refuse "service_has_no_database"))
          (t (values (%make-operator-context
                      :service service
                      :path (konbini.lib.config:config-value
                             configuration (format nil "~A.database.path" service))
                      :registry (funcall (service-spec-migration-registry spec))
                      :revision (build-facts-revision facts)
                      :version (build-facts-version facts)
                      :clock clock
                      :lock-function lock-function
                      :reconciler? (and (service-spec-reconciliation spec) t)
                      :sink sink)
                     spec)))))

(defun %run-action! (action context)
  "Run ACTION on CONTEXT and return the exit status. A SOURCE or a
DESTINATION that is a file of the database itself is refused first, with
\"path_belongs_to_database\"."
  (dolist (key '(:source :destination :backup))
    (let ((path (getf (rest action) key)))
      (when (and path (%belongs-to-database? path (operator-context-path context)))
        (%refuse "path_belongs_to_database"))))
  (ematch action
    ((list :verify-db :service _) (%verify-db! context))
    ((list :backup :service _ :destination destination) (%backup! context destination))
    ((list :migrate :service _ :backup backup) (%migrate! context backup))
    ((list :restore :service _ :source source :backup backup :confirm? confirm?)
     (%restore! context source backup confirm?))))

(defun run-operator-command! (action profile facts
                              &key (environment #'sb-ext:posix-environ)
                                (output *standard-output*)
                                (clock #'get-universal-time)
                                (wall-clock #'%wall-clock-ms)
                                (lock-function #'konbini.lib.sqlite:acquire-database-lock!)
                                (write-failure #'%write-descriptor-2!))
  "Run the operator command ACTION, an action of COMMAND-OUTCOME, for
PROFILE as the build FACTS describes, on the calling thread, and return the
exit status of the process. It does not exit.

- ENVIRONMENT and OUTPUT: as SERVE! takes them. Every line written is one
  JSON event, at :INFO or :ERROR whatever application.log.level says: a
  command's result is not a log line to be filtered.
- CLOCK: a function of no arguments returning the universal time, for the
  times a manifest and a migration's history record.
- WALL-CLOCK: as MAKE-APPLICATION takes it, for the service of a service's command.
- LOCK-FUNCTION: a function of a database path that takes its database lock,
  as ACQUIRE-DATABASE-LOCK! does.
- WRITE-FAILURE: a function of one string that writes the line of an ERROR
  nothing expected; the default writes to file descriptor 2.

First the configuration is assembled as `serve` assembles it; an invalid one
is logged as `serve` logs it, and the status is 1. Then the service the
action names must be in PROFILE and have a database (MAKE-SERVICE-SPEC,
DATABASE? and MIGRATION-REGISTRY). The four commands of the table work on the
database of a disabled service too.

| Command | What it does | Event when it went through |
| verify-db | VERIFY-DATABASE; takes no lock | database_verified, with the report |
| backup | BACKUP-DATABASE! to DESTINATION, then the manifest beside it; takes no lock | backup_completed |
| migrate | the lock; a backup to --backup first when the database has a history and something is pending; MIGRATE-DATABASE! | migration_completed |
| restore | the manifest and the backup are checked; with --confirm: the lock, a backup of the present database to --backup when there is one, REPLACE-DATABASE! | restore_planned, or restore_completed and reconciliation_at_next_start; then deletions_to_repeat for the database with the accounts |

`purge-unknown-subjects` names no service: it is PURGE-UNKNOWN-SUBJECTS!, on the databases of the service with
the reconciliation port and of every deletion participant, enabled or not, and takes all their locks.

For :SERVICE-COMMAND, a command of a service itself (MAKE-OPERATOR-COMMAND), the
steps of %SERVICE-COMMAND! follow. Nothing listens, no worker runs, and no database but
the service's own is opened or locked. The status is 0 when its function answers :DONE;
the application adds no event to those the function logged.

The status is 0 when the command went through, and also for a restore
without --confirm; 1 when `verify-db` or a restore found the database not
VERIFICATION-SOUND?. Every other end is one event at :ERROR and a nonzero
status:

- \"command_failed\" with the fields \"command\", \"service\" (not for
  `purge-unknown-subjects`, unless the refusal is about one service) and
  \"reason\", status 1, for a refusal: \"unknown_service\",
  \"service_has_no_database\", \"path_belongs_to_database\" (a SOURCE or
  DESTINATION that begins with the database's path),
  \"operator_lock_held\" (ADR 0005),
  \"backup_required\" (a migrate that needs --backup), \"manifest_missing\",
  \"manifest_invalid\", \"backup_of_another_service\",
  \"backup_fingerprint_mismatch\", \"backup_modified\" (a WAL with content
  beside the backup), \"backup_verification_failed\", and the reason of each
  condition of KONBINI.LIB.SQLITE (\"database_unavailable\",
  \"migration_history_mismatch\", \"backup_destination_exists\" and so on),
  some with a \"detail\". No path, SQL text or row is in any of them. A
  service's command has besides: \"service_disabled\" (MD-LIF-104),
  \"construction_failed\", \"database_not_migrated\", \"secret_unresolvable\" and
  \"secret_too_large\" with the \"option\", the reason its function answered, and
  \"command_error\" for any other ERROR of the function, with the \"condition\", or for
  an answer that is none. No value of an option is in any of them.
  `purge-unknown-subjects` has \"deletion_reconciliation_failed\" with the \"detail\" and the
  \"participant\" (ADR 0012), and with the detail \"record_invalid\" the \"service\" of the accounts instead.
  With --confirm, the lines of what it had done come first (PURGE-UNKNOWN-SUBJECTS!);
- \"command_interrupted\" with \"command\" and \"signal\", status 128 plus
  the signal's number, for COMMAND-INTERRUPTED;
- for any other ERROR, no event: the line \"process_failed\" of FAILURE-LINE
  is given to WRITE-FAILURE, and the status is 1.

In each of the three the command has unwound: a backup it had not finished
is removed and its connections are closed (Phase 1 plan, work package 11b,
owner decisions). A storage condition is not handled here."
  (check-type action (satisfies %operator-action?))
  (check-type profile profile)
  (check-type facts build-facts)
  (check-type environment function)
  (check-type output stream)
  (check-type clock function)
  (check-type wall-clock function)
  (check-type lock-function function)
  (check-type write-failure function)
  (let* ((writer (konbini.lib.logging:make-stream-writer output))
         (sink (%make-sink writer :info))
         (command (%action-command action))
         (resolver (make-secret-resolver environment))
         (service (getf (rest action) :service))
         (named (append (list "command" command)
                        (and service (list "service" (%safe-argument service)))))
         (failure nil))
    (flet ((failed (reason &rest fields)
             (apply #'konbini.lib.logging:log-event! sink :error "command_failed"
                    (append named (list* "reason" reason fields)))
             1))
      (handler-case
          (handler-bind
              ((error (lambda (condition)
                        (unless (typep condition '(or operator-refusal
                                                   konbini.lib.sqlite:database-error
                                                   konbini.lib.config:invalid-configuration))
                          (setf failure (failure-line
                                         (%wall-clock-ms) "process_failed" condition
                                         (failure-thread-name
                                          (sb-thread:thread-name sb-thread:*current-thread*))
                                         (failure-frames)))))))
            (let ((configuration (assemble-profile-configuration
                                  profile :reader (make-environment-reader environment)
                                          :resolver resolver)))
              (ematch action
                ((list :purge-unknown-subjects :confirm? confirm?)
                 (purge-unknown-subjects! profile configuration sink
                                          :confirm? confirm? :lock-function lock-function
                                          :wall-clock wall-clock))
                (_
                 (multiple-value-bind (context spec)
                     (%service-context action profile configuration facts clock lock-function
                                       sink)
                   (ematch action
                     ((list :service-command :service _ :command name :options options)
                      (%service-command! context spec configuration name options resolver
                                         wall-clock (participant-identifiers profile)))
                     (_ (%run-action! action context))))))))
        (command-interrupted (condition)
          (apply #'konbini.lib.logging:log-event!
                 sink :error "command_interrupted"
                 (append named
                         (list "signal" (command-interrupted-signal-number condition))))
          (+ 128 (command-interrupted-signal-number condition)))
        (konbini.lib.config:invalid-configuration (condition)
          (%log-configuration-problems!
           sink (konbini.lib.config:invalid-configuration-problems condition))
          1)
        (operator-refusal (condition)
          (apply #'failed (operator-refusal-reason condition)
                 (operator-refusal-fields condition)))
        (konbini.lib.sqlite:database-error (condition)
          (apply #'failed (%database-reason condition)))
        (error ()
          (funcall write-failure failure)
          1)))))

;;; effective-config: no service, no database, no lock

(defun run-effective-config! (profile &key (environment #'sb-ext:posix-environ)
                                         (output *standard-output*))
  "Run the command `effective-config` for PROFILE on the calling thread and
return the exit status of the process. It does not exit. ADR 0009, \"Secret
handling and inspection\".

The configuration is assembled as `serve` assembles it, from ENVIRONMENT, so
secret references are resolved and validated. No service is constructed, no
database is opened, no lock is taken and nothing listens. Every line written to
OUTPUT is one JSON event, whatever application.log.level says.

An assembled configuration gives one event \"configuration_key\" for each
declaration, sorted by key, with the fields \"key\", \"owner\", \"applicable\"
(:TRUE or :FALSE), \"origin\" (\"environment\", \"default\" or \"none\") and
\"value\", and status 0. The rows, redaction included, are
KONBINI.LIB.CONFIG:EFFECTIVE-CONFIG-REPORT's. An invalid configuration is
logged as `serve` logs it, keys and error classes and no value, and the status
is 1. It handles INVALID-CONFIGURATION and nothing else."
  (check-type profile profile)
  (check-type environment function)
  (check-type output stream)
  (let ((sink (%make-sink (konbini.lib.logging:make-stream-writer output) :info)))
    (handler-case
        (dolist (row (konbini.lib.config:effective-config-report
                      (assemble-profile-configuration
                       profile
                       :reader (make-environment-reader environment)
                       :resolver (make-secret-resolver environment)))
                     0)
          (konbini.lib.logging:log-event!
           sink :info "configuration_key"
           "key" (konbini.lib.config:report-row-key row)
           "owner" (konbini.lib.config:report-row-owner row)
           "applicable" (if (konbini.lib.config:report-row-applicable? row) :true :false)
           "origin" (string-downcase
                     (symbol-name (konbini.lib.config:report-row-origin row)))
           "value" (konbini.lib.config:report-row-value row)))
      (konbini.lib.config:invalid-configuration (condition)
        (%log-configuration-problems!
         sink (konbini.lib.config:invalid-configuration-problems condition))
        1))))
