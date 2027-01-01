;;;; The command `purge-unknown-subjects` (WP38; ADR 0012, "Operator commands that write subject data" and
;;;; "Limits after restoring Koseki"): the data of subjects that the accounts service does not know. It is a
;;;; command of the application and of no service, since it writes the database of every participant. Shell
;;;; code; operator.lisp calls it and turns its refusals into lines.

(in-package #:konbini.app)

(defun report-unknown-subjects! (sink lists confirmed?)
  "THE ONE FUNCTION that decides the lines and the exit status of `purge-unknown-subjects` when nothing
failed. The owner has not answered question 2 of the plan of WP38: this is its recommended option A. Another
answer changes this function, its test, and the sentence on the command in the README.

LISTS are those of LIST-UNKNOWN-SUBJECTS, (PARTICIPANT . SUBJECTS), and CONFIRMED? says that they have been
purged. It writes to SINK, each at :INFO:

- for each participant, in the order of LISTS, \"unknown_subjects_purged\" when CONFIRMED?, else
  \"unknown_subjects_counted\", with \"participant\" and \"subjects\", the number of the unknown subjects that
  it held data of, 0 too;
- last \"purge_completed\" with \"subjects\" when CONFIRMED?, else \"purge_planned\" with \"confirmed\", false,
  and \"subjects\": how many different subjects they are together.

It answers 0, also when somebody was found and CONFIRMED? is false. No line holds the identifier of a subject."
  (dolist (entry lists)
    (konbini.lib.logging:log-event!
     sink :info (if confirmed? "unknown_subjects_purged" "unknown_subjects_counted")
     "participant" (car entry) "subjects" (length (cdr entry))))
  (let ((different (make-hash-table :test 'equal)))
    (dolist (entry lists)
      (dolist (subject (cdr entry))
        (setf (gethash subject different) t)))
    (if confirmed?
        (konbini.lib.logging:log-event! sink :info "purge_completed"
                                        "subjects" (hash-table-count different))
        (konbini.lib.logging:log-event! sink :info "purge_planned"
                                        "confirmed" :false
                                        "subjects" (hash-table-count different))))
  0)

(defun %refuse-failed-pass (participant reason)
  "Refuse the command with \"deletion_reconciliation_failed\" for the two last values of a :FAILED pass: the
word REASON is the detail, and PARTICIPANT is named unless it is NIL."
  (if participant
      (%refuse "deletion_reconciliation_failed" "participant" participant "detail" reason)
      (%refuse "deletion_reconciliation_failed" "detail" reason)))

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
   Then its service is constructed (%CONSTRUCT-FOR-COMMAND) and not started, and one :WORKER connection is
   opened, which is closed however this ends.
4. Without CONFIRM?: LIST-UNKNOWN-SUBJECTS, and REPORT-UNKNOWN-SUBJECTS! of its LISTS. NOTHING is written in
   any database, and so no reconciliation is run.
5. With it: RECONCILE-DELETIONS!; then LIST-UNKNOWN-SUBJECTS; then the operation :RECORD-TOMBSTONE with no
   operation for each different subject of the LISTS, which answers a new one; and only when every tombstone
   is written, PURGE-SUBJECTS! of every participant for every one of these subjects with its operation, those
   that hold nothing of the subject too (ADR 0012: \"runs every participant's purge\"). Then
   REPORT-UNKNOWN-SUBJECTS!. So the next start finishes a purge that a failure cut off.

A failure of step 4 or 5 is %REFUSE-FAILED-PASS of its two values."
  (declare (ignore profile configuration sink confirm? lock-function wall-clock))
  (error 'application-not-built :name 'purge-unknown-subjects!))
