;;;; The command `purge-unknown-subjects` (WP38; ADR 0012, "Operator commands that write subject data" and
;;;; "Limits after restoring Koseki"): the data of subjects that the accounts service does not know. It is a
;;;; command of the application and of no service, since it writes the database of every participant. Shell
;;;; code; operator.lisp calls it and turns its refusals into lines.

(in-package #:konbini.app)

(defun report-unknown-subjects! (sink lists confirmed?
                                 &key (unrecorded 0) (recorded '()) (tombstoned 0) cut-off?)
  "THE ONE FUNCTION that decides the lines of `purge-unknown-subjects`, and its exit status when nothing
failed: option A of question 2 of the plan of WP38. Another answer changes this function, its test, and the
sentence on the command in the README.

LISTS are those of LIST-UNKNOWN-SUBJECTS, (PARTICIPANT . SUBJECTS), and CONFIRMED? says that they have been
purged. UNRECORDED and RECORDED are what the reconciliation repaired, or would repair without CONFIRMED?:
the number of the deletions that a receipt proves and the accounts did not hold, and (PARTICIPANT . NUMBER)
of the purges that a recorded deletion still lacked, as a command that was cut off leaves them. Nobody of
these is an unknown subject, so each has a line of its own, and no run says 0 alone while it changes something
or would. It writes to SINK, each at :INFO:

- for each participant, in the order of LISTS, \"unknown_subjects_purged\" when CONFIRMED?, else
  \"unknown_subjects_counted\", with \"participant\" and \"subjects\", the number of the unknown subjects that
  it held data of, 0 too;
- for each participant of RECORDED whose NUMBER is not 0, \"recorded_subjects_purged\" when CONFIRMED?, else
  \"recorded_subjects_counted\", with the same two fields;
- when UNRECORDED is not 0, \"unrecorded_deletions_recorded\" when CONFIRMED?, else
  \"unrecorded_deletions_counted\", with \"subjects\";
- last \"purge_completed\" with \"subjects\" when CONFIRMED?, else \"purge_planned\" with \"confirmed\", false,
  and \"subjects\": how many different unknown subjects they are together.

With CUT-OFF?, a run with CONFIRMED? that failed or was interrupted says what it had done, before the caller's
line of that: LISTS, RECORDED and UNRECORDED are what was purged and recorded so far, no line has the number 0,
TOMBSTONED, the number of the unknown subjects that were recorded as deleted, has the line
\"unknown_subjects_recorded\" with \"subjects\", since the next start purges them, and there is no last line.

It answers 0, also when somebody was found and CONFIRMED? is false. No line holds the identifier of a subject."
  (dolist (entry lists)
    (unless (and cut-off? (endp (cdr entry)))
      (konbini.lib.logging:log-event!
       sink :info (if confirmed? "unknown_subjects_purged" "unknown_subjects_counted")
       "participant" (car entry) "subjects" (length (cdr entry)))))
  (dolist (entry recorded)
    (when (plusp (cdr entry))
      (konbini.lib.logging:log-event!
       sink :info (if confirmed? "recorded_subjects_purged" "recorded_subjects_counted")
       "participant" (car entry) "subjects" (cdr entry))))
  (when (plusp unrecorded)
    (konbini.lib.logging:log-event!
     sink :info (if confirmed? "unrecorded_deletions_recorded" "unrecorded_deletions_counted")
     "subjects" unrecorded))
  (when (and cut-off? (plusp tombstoned))
    (konbini.lib.logging:log-event! sink :info "unknown_subjects_recorded" "subjects" tombstoned))
  (unless cut-off?
    (let ((different (make-hash-table :test 'equal)))
      (dolist (entry lists)
        (dolist (subject (cdr entry))
          (setf (gethash subject different) t)))
      (if confirmed?
          (konbini.lib.logging:log-event! sink :info "purge_completed"
                                          "subjects" (hash-table-count different))
          (konbini.lib.logging:log-event! sink :info "purge_planned"
                                          "confirmed" :false
                                          "subjects" (hash-table-count different)))))
  0)

(defun %refuse-failed-pass (participant reason)
  "Refuse the command with \"deletion_reconciliation_failed\" for the two last values of a :FAILED pass: the
word REASON is the detail, and PARTICIPANT is named unless it is NIL. With \"record_invalid\" the service of
the accounts is named."
  (cond (participant
         (%refuse "deletion_reconciliation_failed" "participant" participant "detail" reason))
        ;; a row of the accounts database is to be mended, so the line names its service
        ((string= "record_invalid" reason)
         (%refuse "deletion_reconciliation_failed" "service" "koseki" "detail" reason))
        (t (%refuse "deletion_reconciliation_failed" "detail" reason))))

(defun %lock-for-purge! (spec configuration lock-function)
  "Take the lock of the database of SPEC with LOCK-FUNCTION, without waiting. A lock that another process
holds is refused with \"operator_lock_held\" and the service of SPEC. A database that is absent in a
directory that takes no file has no lock and no data, as at a start."
  (let* ((name (service-spec-name spec))
         (path (konbini.lib.config:config-value configuration (database-path-key name))))
    (unless (and (konbini.lib.sqlite:database-file-absent? path)
                 (not (konbini.lib.sqlite:database-directory-writable? path)))
      (handler-case (funcall lock-function path)
        (konbini.lib.sqlite:database-lock-held ()
          (%refuse "operator_lock_held" "service" name))))))

(defun %unknown-lists (reconciler service connection participants configuration &key (role :worker))
  "The LISTS of LIST-UNKNOWN-SUBJECTS; a failure is %REFUSE-FAILED-PASS."
  (multiple-value-bind (outcome detail reason)
      (list-unknown-subjects reconciler service connection
                             :participants participants :configuration configuration :role role)
    (ecase outcome
      (:listed detail)
      (:failed (%refuse-failed-pass detail reason)))))

(defun %count-unknown! (reconciler service connection participants configuration sink)
  "Step 4 of PURGE-UNKNOWN-SUBJECTS!: what step 5 would do now. The exit status."
  (multiple-value-bind (outcome actions-or-participant additions-or-reason purges)
      (plan-reconciliation reconciler service connection
                           :participants participants :configuration configuration :role :verifier)
    (ecase outcome
      (:failed (%refuse-failed-pass actions-or-participant additions-or-reason))
      (:planned
       ;; the pass records the deletion of these before it looks for the unknown ones
       (let ((recorded (%subjects-of additions-or-reason)))
         (report-unknown-subjects!
          sink
          (mapcar (lambda (entry)
                    (cons (car entry)
                          (remove-if (lambda (subject) (gethash subject recorded)) (cdr entry))))
                  (%unknown-lists reconciler service connection participants configuration :role :verifier))
          nil
          :unrecorded (length actions-or-participant)
          :recorded (mapcar (lambda (entry) (cons (car entry) (length (cdr entry)))) purges)))))))

(defstruct (purge-tally (:constructor %make-purge-tally (recorded)) (:copier nil))
  "What a run with --confirm has done so far, for its lines also when it is cut off. Mutable: each repair and
each purge is counted right after its transaction has committed. RECORDED is (PARTICIPANT . NUMBER) of the
purges of the pass, PURGED (PARTICIPANT . SUBJECTS), for each that has a database file, of the unknown subjects
that it held data of and has purged."
  (unrecorded 0 :type (integer 0))
  (recorded '() :type list :read-only t)
  (tombstoned 0 :type (integer 0))
  (purged '() :type list))

(defun %new-purge-tally (participants)
  "A PURGE-TALLY of nothing done, with an entry for each of PARTICIPANTS, in their order."
  (%make-purge-tally (mapcar (lambda (spec) (cons (service-spec-deletion-participant spec) 0)) participants)))

(defun %report-tally! (sink tally &key cut-off?)
  "REPORT-UNKNOWN-SUBJECTS! of what TALLY holds, for a run with --confirm. Its exit status."
  (report-unknown-subjects!
   sink (purge-tally-purged tally) t
   :unrecorded (purge-tally-unrecorded tally) :recorded (purge-tally-recorded tally)
   :tombstoned (purge-tally-tombstoned tally) :cut-off? cut-off?))

(defun %tombstone-for-purge! (reconciler service connection subject tally)
  "(SUBJECT . OPERATION), with the operation that the tombstone of SUBJECT names, once Koseki holds SUBJECT as
deleted. A subject that has an account after all is never purged: the command fails."
  (multiple-value-bind (answer operation)
      (funcall (%reconciliation-operation reconciler :record-tombstone) service connection
               :subject subject :operation nil)
    (ecase answer
      (:recorded (incf (purge-tally-tombstoned tally))
                 (cons subject operation))
      (:already-recorded (cons subject operation))
      (:has-account (%refuse-failed-pass nil "reconciliation_error")))))

(defun %reconcile-for-purge! (reconciler service connection participants configuration tally)
  "The pass of step 5 of PURGE-UNKNOWN-SUBJECTS!. It counts what it did in TALLY."
  (multiple-value-bind (outcome detail reason)
      (reconcile-deletions! reconciler service connection
                            :participants participants :configuration configuration
                            :on-repair (lambda (action participant operation)
                                         (declare (ignore operation))
                                         (if (eq :purged action)
                                             (incf (cdr (assoc participant (purge-tally-recorded tally)
                                                               :test #'string=)))
                                             (incf (purge-tally-unrecorded tally)))))
    (ecase outcome
      (:reconciled)
      (:failed (%refuse-failed-pass detail reason)))))

(defun %purge-unknown! (reconciler service connection participants configuration tally)
  "The tombstones of step 5 of PURGE-UNKNOWN-SUBJECTS!, then its purges, each counted in TALLY."
  (let* ((lists (%unknown-lists reconciler service connection participants configuration))
         (subjects (remove-duplicates (mappend #'rest lists) :test #'equal))
         ;; every tombstone before the first purge, so that the next start finishes what a failure cuts off
         (purges (mapcar (lambda (subject)
                           (%tombstone-for-purge! reconciler service connection subject tally))
                         subjects))
         (subject-of (make-hash-table :test 'equal)))
    (dolist (purge purges)
      (setf (gethash (cdr purge) subject-of) (car purge)))
    ;; each participant that has a database file has its line, with 0 too
    (setf (purge-tally-purged tally) (mapcar (lambda (entry) (list (car entry))) lists))
    (dolist (participant participants)
      (let* ((identifier (service-spec-deletion-participant participant))
             (entry (assoc identifier (purge-tally-purged tally) :test #'string=))
             (held (make-hash-table :test 'equal)))
        (dolist (subject (rest (assoc identifier lists :test #'string=)))
          (setf (gethash subject held) t))
        (multiple-value-bind (outcome detail reason)
            (purge-subjects! participant purges
                             :configuration configuration
                             :on-repair (lambda (action name operation)
                                          (declare (ignore action name))
                                          (let ((subject (gethash operation subject-of)))
                                            (when (gethash subject held)
                                              (push subject (cdr entry))))))
          (ecase outcome
            ((:purged :absent))
            (:failed (%refuse-failed-pass detail reason))))))))

(defun %confirmed-purge! (reconciler service connection participants configuration sink)
  "Step 5 of PURGE-UNKNOWN-SUBJECTS! and its lines. The exit status. However it is left, what it had done is
said."
  (let ((tally (%new-purge-tally participants))
        (done? nil))
    (unwind-protect
         (progn
           (%reconcile-for-purge! reconciler service connection participants configuration tally)
           (%purge-unknown! reconciler service connection participants configuration tally)
           (setf done? t))
      (unless done?
        (%report-tally! sink tally :cut-off? t)))
    (%report-tally! sink tally)))

(defun purge-unknown-subjects! (profile configuration sink &key confirm? lock-function wall-clock)
  "Run the command on the databases that CONFIGURATION holds for PROFILE, and answer the exit status. Every
way out but the last line is an OPERATOR-REFUSAL or a DATABASE-ERROR, which RUN-OPERATOR-COMMAND! logs as one
\"command_failed\" with status 1. LOCK-FUNCTION and WALL-CLOCK are that function's. In this order:

1. The specification with :RECONCILIATION is the coordinator. A profile without one is refused with
   \"unknown_command\".
2. The database lock of the coordinator and of every participant, enabled or not, without waiting and before
   any database is read, with CONFIRM? or not (ADR 0005, \"Operator command lock\"). One that is held is refused with
   \"operator_lock_held\" and \"service\", the name of the service whose database it is. A participant whose
   directory does not exist has no lock and no data, as at a start.
3. The coordinator's database must be there and current, else \"database_not_migrated\" (%REQUIRE-CURRENT!).
   Then its service is constructed (%CONSTRUCT-FOR-COMMAND) and not started, and one connection is opened, a
   :WORKER with CONFIRM?, which is closed however this ends.
4. Without CONFIRM?: PLAN-RECONCILIATION and LIST-UNKNOWN-SUBJECTS, and REPORT-UNKNOWN-SUBJECTS! of what step
   5 would do. NOTHING is written in any database, and so no reconciliation is run. Every connection is a
   :VERIFIER, so that the log that a killed `serve` left stays as it is too.
5. With it: RECONCILE-DELETIONS!; then LIST-UNKNOWN-SUBJECTS; then the operation :RECORD-TOMBSTONE with no
   operation for each different subject of the LISTS, which answers a new one; and only when every tombstone
   is written, PURGE-SUBJECTS! of every participant for every one of these subjects with its operation, those
   that hold nothing of the subject too (ADR 0012: \"runs every participant's purge\"). Then
   REPORT-UNKNOWN-SUBJECTS!. So the next start finishes a purge that a failure cut off. When this step is left
   by a failure or an interruption, REPORT-UNKNOWN-SUBJECTS! says first what it had done, with CUT-OFF?
   (%CONFIRMED-PURGE!), so no run changes something and reports nothing.

A failure of step 4 or 5 is %REFUSE-FAILED-PASS of its two values."
  (let ((reconciler (or (profile-reconciler profile) (%refuse "unknown_command")))
        (participants (profile-participants profile)))
    (dolist (spec (cons reconciler participants))
      (%lock-for-purge! spec configuration lock-function))
    (let ((name (service-spec-name reconciler)))
      (%require-current!
       (%make-operator-context
        :service name
        :path (konbini.lib.config:config-value configuration (database-path-key name))
        :registry (funcall (service-spec-migration-registry reconciler)))))
    (let* ((service (%construct-for-command reconciler configuration wall-clock sink
                                            (participant-identifiers profile)))
           (path (konbini.lib.config:config-value
                  configuration (database-path-key (service-spec-name reconciler))))
           (connection (konbini.lib.sqlite:open-connection! path (if confirm? :worker :verifier))))
      (unwind-protect
           (if confirm?
               (%confirmed-purge! reconciler service connection participants configuration sink)
               (%count-unknown! reconciler service connection participants configuration sink))
        (konbini.lib.sqlite:close-connection! connection)
        (unless confirm?
          (%remove-empty-companions! path))))))
