(in-package #:konbini.service.koseki)

;;;; A deletion operation as a value, and the decisions of the deletion-work machine that no lease
;;;; decides (KAC-07, KAC-10, DEL-02, DEL-04, DEL-07, DEL-08; ADR 0012, "Finalization" and "Leases,
;;;; retries, and blocking"). Pure. The rules of the lease itself are konbini.lib.leases'.
;;;;
;;;; BUILD is everywhere the list of the running build's participant identifiers, enabled or not.

(alexandria:define-constant +deletion-trigger-texts+
    '((:administrator . "administrator") (:owner . "owner") (:reconciliation . "reconciliation"))
  :test #'equal
  :documentation "Each trigger of a deletion operation and its text, in the table and on the wire.")

(alexandria:define-constant +deletion-state-texts+
    '((:pending . "pending") (:leased . "leased") (:retry . "retry") (:blocked . "blocked")
      (:completed . "completed"))
  :test #'equal
  :documentation "Each state of a deletion operation and its text, in the table and on the wire.")

(alexandria:define-constant +participant-status-texts+
    '((:unacknowledged . "unacknowledged") (:acknowledged . "acknowledged")
      (:not-in-build . "not_in_build"))
  :test #'equal
  :documentation "Each status of a participant and its text, in the table and on the wire.")

(defstruct (deletion-participant (:copier nil))
  "What a deletion operation knows of one participant. ID is the build's identifier of it, STATUS
:UNACKNOWLEDGED, :ACKNOWLEDGED or :NOT-IN-BUILD, FAILURES the number of failures charged to it since
the last resumption, and SETTLED-AT the Unix milliseconds at which it stopped being unacknowledged,
or NIL."
  (id "" :type string :read-only t)
  (status :unacknowledged :type (member :unacknowledged :acknowledged :not-in-build) :read-only t)
  (failures 0 :type (integer 0) :read-only t)
  (settled-at nil :type (or null integer) :read-only t))

(defstruct (deletion-operation (:copier nil))
  "A deletion operation as it is stored. SUBJECT is the account's, TRIGGER what asked for it, STATE a
key of +DELETION-STATE-TEXTS+. ATTEMPTS counts the claims and is information only;
FINALIZATION-FAILURES and PROCESS-RECOVERIES are the counts of ADR 0012. NEXT-DUE is the time from
which a pending or retried operation may be claimed, REASON the safe word of the last failure or NIL.
The three LEASE slots are set while it is leased and NIL otherwise. PARTICIPANTS is a list of
DELETION-PARTICIPANT, ascending by identifier. Times are Unix milliseconds. It prints its type and its
identifier only, since it holds the token of a lease."
  (id "" :type string :read-only t)
  (subject "" :type string :read-only t)
  (trigger :administrator :type (member :administrator :owner :reconciliation) :read-only t)
  (state :pending :type (member :pending :leased :retry :blocked :completed) :read-only t)
  (attempts 0 :type (integer 0) :read-only t)
  (finalization-failures 0 :type (integer 0) :read-only t)
  (process-recoveries 0 :type (integer 0) :read-only t)
  (next-due nil :type (or null integer) :read-only t)
  (reason nil :type (or null string) :read-only t)
  (lease-token nil :type (or null string) :read-only t)
  (lease-expires-at nil :type (or null integer) :read-only t)
  (lease-generation nil :type (or null string) :read-only t)
  (created-at 0 :type integer :read-only t)
  (completed-at nil :type (or null integer) :read-only t)
  (participants '() :type list :read-only t))

(defmethod print-object ((operation deletion-operation) stream)
  (print-unreadable-object (operation stream)
    (format stream "DELETION-OPERATION ~A" (deletion-operation-id operation))))

(defmethod describe-object ((operation deletion-operation) stream)
  "As PRINT-OBJECT: the default description would show the token of the lease."
  (format stream "~&~S~%" operation))

(defun deletion-policy (lease-seconds retry-base-seconds max-attempts free-recovery-limit)
  "The LEASE-POLICY of deletion work, for konbini.lib.leases: it charges :FAILURES, not attempts, the
limit is MAX-ATTEMPTS, a lease lives LEASE-SECONDS, and the pause after the n-th failure is
RETRY-BASE-SECONDS * 2^(n-1), at most 3600 s. That cap is ADR 0012's and no key of the configuration.
FREE-RECOVERY-LIMIT is application.worker.max-free-recoveries."
  (declare (ignore lease-seconds retry-base-seconds max-attempts free-recovery-limit))
  (%not-built 'deletion-policy))

(defun judge-deletion-request (&key (account (alexandria:required-argument :account))
                                 (operation (alexandria:required-argument :operation))
                                 (last-administrator?
                                  (alexandria:required-argument :last-administrator?)))
  "What becomes of a request to delete an account (KAC-07, KAC-10), the first that holds of:

  :EXISTING-OPERATION  OPERATION is there, a DELETION-OPERATION: the subject's own, whatever became of
                       it, also once the account is gone
  :NOT-FOUND           ACCOUNT, an ACCOUNT or NIL, is NIL
  :LAST-ADMIN          LAST-ADMINISTRATOR?, a generalized boolean
  :ACCEPTED

An active and a disabled account are accepted alike. Each argument has no default: one left out is an
error."
  (declare (ignore account operation last-administrator?))
  (%not-built 'judge-deletion-request))

(defun snapshot-at-claim (participants build)
  "PARTICIPANTS, a list of DELETION-PARTICIPANT, as a claim leaves them (DEL-02), ascending by
identifier. An identifier of BUILD that is absent is added, unacknowledged and without a failure. One
that is :NOT-IN-BUILD and in BUILD becomes unacknowledged, its failures as they were. Nothing else
changes: none is ever removed, and an acknowledged one stays so."
  (declare (ignore participants build))
  (%not-built 'snapshot-at-claim))

(defun charge-target (participants build)
  "The identifier of the participant that a failure or an expiry is charged to: the first of
PARTICIPANTS, ascending, that is unacknowledged and in BUILD. NIL when there is none, and then the
operation's own finalization count is charged (ADR 0012, \"What a failure is charged to\"). One that is
:NOT-IN-BUILD is never charged (AC 27)."
  (declare (ignore participants build))
  (%not-built 'charge-target))

(defun finalization-permitted? (participants build)
  "The guard of a finalization (ADR 0012, \"Finalization\"; DEL-08), and the one place of it: true when
each of PARTICIPANTS is acknowledged or :NOT-IN-BUILD, and each identifier of BUILD is among them and
acknowledged. It compares identifiers and never counts (FL-KOS-DEL-01). It is true of '() and '()."
  (declare (ignore participants build))
  (%not-built 'finalization-permitted?))

(defun judge-purge-answer (answer subject)
  "What the answer of the participant port means for the operation of SUBJECT. ANSWER is the list of the
values of :PURGE-PARTICIPANT (MAKE-KOSEKI-SERVICE). One of

  (:ACKNOWLEDGED)   :PURGED or :ALREADY-PURGED with a receipt, a cons of two strings, whose subject is
                    SUBJECT, whatever operation it names; or :ACKNOWLEDGED-NO-DATA, which has none
  (:NOT-IN-BUILD)   :NOT-IN-BUILD
  (:NOT-CALLED)     :NOT-RUNNING
  (:FAILED REASON)  :UNAVAILABLE REASON, with REASON; a success whose receipt is missing or another's,
                    \"receipt_invalid\" (the owner's answer 15A); anything else, \"participant_error\",
                    a REASON that is no EVENT-CODE? too"
  (declare (ignore answer subject))
  (%not-built 'judge-purge-answer))
