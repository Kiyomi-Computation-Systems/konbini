;;;; The reconciliation of deletions (WP38; ADR 0012, "Tombstone authority and reconciliation"; ADR 0007,
;;;; "Deletion reconciliation at startup"; ADR 0002, "Startup reconciliation"): the one full pass over every
;;;; participant of the running build, for a start and for an operator command that writes subject data.
;;;; Shell code; what is to be repaired is decided in reconciliation-plan.lisp.
;;;;
;;;; SPEC is the specification that has :RECONCILIATION, SERVICE its service, constructed and started or
;;;; not, and CONNECTION a :WORKER connection on its database, whose history is current, with no
;;;; transaction open. PARTICIPANTS are the PROFILE-PARTICIPANTS, enabled or not. CONFIGURATION is the
;;;; EFFECTIVE-CONFIG. No participant's service runs, so each database is reached by
;;;; %CALL-WITH-DELETION-OPENING. CHECKPOINT is a function of no argument that returns, or leaves the pass
;;;; by a non-local exit: a start's deadline or stop.
;;;;
;;;; A failure is (values :FAILED PARTICIPANT REASON): PARTICIPANT the identifier, or NIL when it is the
;;;; service of SPEC that failed; REASON a fixed word that KONBINI.LIB.LOGGING:EVENT-CODE? takes, never a
;;;; path, an identifier of a person or a condition's report.

(in-package #:konbini.app)

(defun %reconciliation-operation (spec key)
  "The function KEY, one of +RECONCILIATION-OPERATIONS+, of the port of SPEC."
  (getf (service-spec-reconciliation spec) key))

(defun %failure-word (condition)
  "The fixed word for CONDITION, an ERROR: the reason of a DATABASE-ERROR, else \"reconciliation_error\"."
  (if (typep condition 'konbini.lib.sqlite:database-error)
      (first (%database-reason condition))
      "reconciliation_error"))

(defun purge-subjects! (spec purges &key configuration (checkpoint (constantly nil)))
  "Have the participant of SPEC, its own specification, purge each of PURGES, a list of (SUBJECT .
OPERATION), through its :DELETION-PURGE, each in the one transaction that makes its receipt. All in one
opening; none is made for no PURGES. CHECKPOINT is called before the opening and before each subject. One of

  :PURGED                         every one was purged, or had been;
  :ABSENT                         there is no database file, and none was made;
  :FAILED PARTICIPANT REASON      an :UNAVAILABLE opening, an ERROR of the purge, or an answer that is no
                                  purge's. What was purged before it stays purged, with its receipt."
  (declare (ignore spec purges configuration checkpoint))
  (error 'application-not-built :name 'purge-subjects!))

(defun list-unknown-subjects (spec service connection
                              &key participants configuration (checkpoint (constantly nil)))
  "The subjects that the participants hold data of and the service of SPEC does not know: for each of
PARTICIPANTS, in their order, its :DELETION-SUBJECTS, given to the operation :UNKNOWN-SUBJECTS, which alone
decides \"unknown\". It writes nothing. CHECKPOINT is called before each opening. One of

  :LISTED LISTS                   LISTS has (PARTICIPANT . SUBJECTS) for each participant, SUBJECTS ascending
                                  and often empty. One whose database file is absent is not in it;
  :FAILED PARTICIPANT REASON."
  (declare (ignore spec service connection participants configuration checkpoint))
  (error 'application-not-built :name 'list-unknown-subjects))

(defun reconcile-deletions! (spec service connection
                             &key participants configuration (checkpoint (constantly nil)))
  "The pass. In this order, each step finished for every participant before the next begins:

  1. the :DELETION-RECEIPTS of each participant. One whose database file is absent is out of the whole pass:
     nothing is opened or created;
  2. the operations :LIST-TOMBSTONES and :LIST-PENDING-DELETIONS, then for each of RECEIPT-ACTIONS
     :READMIT-ACCOUNT-DELETION, and after :NO-ACCOUNT :RECORD-TOMBSTONE with the receipt's operation;
  3. the two lists AGAIN (the owner's answer 16A), then PURGE-SUBJECTS! of each participant's
     MISSING-PURGES;
  4. LIST-UNKNOWN-SUBJECTS.

CHECKPOINT is called before each opening and before each subject (ADR 0007: \"observes the shutdown request
between subjects\"). It signals no ERROR. One of

  :RECONCILED COUNTS              COUNTS has (PARTICIPANT . NUMBER) for each of the LISTS of step 4, the
                                  number of its unknown subjects;
  :FAILED PARTICIPANT REASON      an :UNAVAILABLE opening, or any ERROR. Every repair is a transaction of its
                                  own, so what was done stays, and the next pass does the rest."
  ;; NOT BUILT: it answers, and reads nothing, since every start of the full profile calls it
  (declare (ignore spec service connection participants configuration checkpoint))
  (values :reconciled '()))

;;; At a start

(defun %open-coordinator! (spec configuration)
  "A :WORKER connection on the database of SPEC, which the caller closes, or NIL and the word of the failure."
  (handler-case (konbini.lib.sqlite:open-connection!
                 (konbini.lib.config:config-value
                  configuration (database-path-key (service-spec-name spec)))
                 :worker)
    (konbini.lib.sqlite:database-error (condition) (values nil (%failure-word condition)))))

(defun %call-after-reconciliation! (spec service connection)
  "Call the :AFTER-RECONCILIATION of SPEC, when it has one: :RECONCILED, or the values of a failure."
  (let ((function (service-spec-after-reconciliation spec)))
    (handler-case (progn (when function (funcall function service connection))
                         :reconciled)
      (error (condition) (values :failed nil (%failure-word condition))))))

(defun reconcile-at-start! (spec service &key participants configuration checkpoint on-unknown)
  "What a start does between the start of SERVICE, which is that of SPEC, and the next (ADR 0007, \"Deletion
reconciliation at startup\"), on one connection of its own: RECONCILE-DELETIONS!; ON-UNKNOWN, a function of
its COUNTS; and the function :AFTER-RECONCILIATION of SPEC, when it has one. CHECKPOINT is called before the
connection is made, by the pass, and before that last function. :RECONCILED, or :FAILED PARTICIPANT REASON,
also for an ERROR of the last function and for a database that cannot be opened. ON-UNKNOWN reports: an ERROR
of it passes through, as that of every event function does."
  (funcall checkpoint)
  (multiple-value-bind (connection reason) (%open-coordinator! spec configuration)
    (if (null connection)
        (values :failed nil reason)
        (unwind-protect
             (multiple-value-bind (outcome detail reason)
                 (reconcile-deletions! spec service connection
                                       :participants participants :configuration configuration
                                       :checkpoint checkpoint)
               (ecase outcome
                 (:failed (values :failed detail reason))
                 (:reconciled (funcall on-unknown detail)
                              (funcall checkpoint)
                              (%call-after-reconciliation! spec service connection))))
          (konbini.lib.sqlite:close-connection! connection)))))
