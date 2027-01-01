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
;;;;
;;;; ON-REPAIR is told of each repair right after its transaction has committed, as (funcall ON-REPAIR ACTION
;;;; PARTICIPANT OPERATION): ACTION is :READMITTED or :TOMBSTONE-RECORDED, with the PARTICIPANT NIL, or :PURGED
;;;; with that participant's identifier; OPERATION is the identifier of the deletion operation that the receipt
;;;; or the tombstone names. It is never told a subject. An ERROR of it ends the pass as a failure.

(in-package #:konbini.app)

(defun %reconciliation-operation (spec key)
  "The function KEY, one of +RECONCILIATION-OPERATIONS+, of the port of SPEC."
  (getf (service-spec-reconciliation spec) key))

(defun %failure-word (condition)
  "The fixed word for CONDITION, an ERROR: the reason of a DATABASE-ERROR, else \"reconciliation_error\"."
  (if (typep condition 'konbini.lib.sqlite:database-error)
      (first (%database-reason condition))
      "reconciliation_error"))

(defun %call-guarded (function fail participant)
  "The values of FUNCTION, of no argument. An ERROR of it is given to FAIL, a function of PARTICIPANT and the
%FAILURE-WORD that leaves by a non-local exit. A CHECKPOINT inside FUNCTION leaves past this."
  (handler-case (funcall function)
    (error (condition) (funcall fail participant (%failure-word condition)))))

(defun %ask-participant (spec function &key configuration checkpoint fail)
  "Call CHECKPOINT, then FUNCTION with an open connection on the database of SPEC, a participant's
specification: true and the value of FUNCTION, or NIL when there is no database file. An :UNAVAILABLE opening
and an ERROR are given to FAIL, as %CALL-GUARDED gives one."
  (let ((participant (service-spec-deletion-participant spec)))
    (funcall checkpoint)
    (multiple-value-bind (opened answer)
        (%call-guarded (lambda () (%call-with-deletion-opening spec configuration function))
                       fail participant)
      (ecase opened
        (:opened (values t answer))
        (:absent (values nil nil))
        ;; ADR 0012: "a participant database cannot be opened, has a pending migration or invalid history"
        (:unavailable (funcall fail participant answer))))))

(defun %list-of? (predicate object)
  "True when OBJECT is a proper list of which PREDICATE holds for each member."
  (and (alexandria:proper-list-p object) (every predicate object)))

(defun %receipt? (object)
  "True when OBJECT is a receipt as a participant has to answer one, (SUBJECT . OPERATION), two UUIDv7s. A
receipt deletes an account, so nothing else is taken for one."
  (and (consp object)
       (konbini.lib.uuidv7:uuidv7? (car object))
       (konbini.lib.uuidv7:uuidv7? (cdr object))))

(defun %purge-confirmed? (outcome receipt subject)
  "True when OUTCOME and RECEIPT, the values of a :DELETION-PURGE, say that the data of SUBJECT is gone: the
receipt is that of SUBJECT, whatever operation it names."
  (and (member outcome '(:purged :already-purged))
       (%receipt? receipt)
       (string= subject (car receipt))))

(defun purge-subjects! (spec purges &key configuration (checkpoint (constantly nil))
                                      (on-repair (constantly nil)))
  "Have the participant of SPEC, its own specification, purge each of PURGES, a list of (SUBJECT .
OPERATION), through its :DELETION-PURGE, each in the one transaction that makes its receipt. All in one
opening; none is made for no PURGES. CHECKPOINT is called before the opening and before each subject, and
ON-REPAIR, with :PURGED, after each that was purged now. One of

  :PURGED                         every one was purged, or had been;
  :ABSENT                         there is no database file, and none was made;
  :FAILED PARTICIPANT REASON      an :UNAVAILABLE opening, an ERROR of the purge, or an answer that is no
                                  purge's, \"receipt_invalid\": also one with the receipt of another subject.
                                  What was purged before it stays purged, with its receipt."
  (let ((participant (service-spec-deletion-participant spec)))
    (flet ((fail (participant reason)
             (return-from purge-subjects! (values :failed participant reason))))
      (cond ((endp purges) :purged)
            ((%ask-participant
              spec
              (lambda (connection)
                (dolist (purge purges)
                  (funcall checkpoint)
                  (multiple-value-bind (outcome receipt)
                      (funcall (service-spec-deletion-purge spec) connection
                               :subject (car purge) :operation (cdr purge))
                    (unless (%purge-confirmed? outcome receipt (car purge))
                      (fail participant "receipt_invalid"))
                    (when (eq :purged outcome)
                      (funcall on-repair :purged participant (cdr purge))))))
              :configuration configuration :checkpoint checkpoint :fail #'fail)
             :purged)
            (t :absent)))))

(defun list-unknown-subjects (spec service connection
                              &key participants configuration (checkpoint (constantly nil)))
  "The subjects that the participants hold data of and the service of SPEC does not know: for each of
PARTICIPANTS, in their order, its :DELETION-SUBJECTS, given to the operation :UNKNOWN-SUBJECTS, which alone
decides \"unknown\". It writes nothing. CHECKPOINT is called before each opening. One of

  :LISTED LISTS                   LISTS has (PARTICIPANT . SUBJECTS) for each participant, SUBJECTS ascending
                                  and often empty. One whose database file is absent is not in it;
  :FAILED PARTICIPANT REASON      also \"subjects_invalid\", for a list that is not one of UUIDv7s."
  (flet ((fail (participant reason)
           (return-from list-unknown-subjects (values :failed participant reason))))
    (values
     :listed
     (alexandria:mappend
      (lambda (participant-spec)
        (let ((participant (service-spec-deletion-participant participant-spec)))
          (multiple-value-bind (there? subjects)
              (%ask-participant participant-spec (service-spec-deletion-subjects participant-spec)
                                :configuration configuration :checkpoint checkpoint :fail #'fail)
            (when there?
              (unless (%list-of? #'konbini.lib.uuidv7:uuidv7? subjects)
                (fail participant "subjects_invalid"))
              (list (cons participant
                          (%call-guarded
                           (lambda ()
                             (funcall (%reconciliation-operation spec :unknown-subjects)
                                      service connection subjects))
                           #'fail nil)))))))
      participants))))

(defun %list-receipts (participants &key configuration checkpoint fail)
  "The :DELETION-RECEIPTS of each of PARTICIPANTS, as (SPEC . RECEIPTs), without one whose database file is
absent. A list that is not one of receipts is \"receipt_invalid\"."
  (alexandria:mappend
   (lambda (spec)
     (multiple-value-bind (there? receipts)
         (%ask-participant spec (service-spec-deletion-receipts spec)
                           :configuration configuration :checkpoint checkpoint :fail fail)
       (when there?
         (unless (%list-of? #'%receipt? receipts)
           (funcall fail (service-spec-deletion-participant spec) "receipt_invalid"))
         (list (cons spec receipts)))))
   participants))

(defun %repair-from-receipt! (spec service connection receipt on-repair)
  "REC-01 or REC-02 for RECEIPT, (SUBJECT . OPERATION), of a subject that the service of SPEC holds neither as
deleted nor as being deleted. Which one it is, the service finds in the transaction that writes. An answer
that is none of the operation's is an ERROR."
  (destructuring-bind (subject . operation) receipt
    (flet ((call! (key &rest arguments)
             (apply (%reconciliation-operation spec key) service connection :subject subject arguments)))
      ;; ADR 0012: "if the account is =active= or =disabled=, Koseki re-admits the deletion ... The
      ;; last-administrator guard is not applied, because the deletion already happened"
      (ecase (values (call! :readmit-account-deletion))
        (:readmitted (funcall on-repair :readmitted nil operation))
        (:already-deleting nil)
        ;; "if Koseki has no account with that subject ID, Koseki writes a tombstone holding the subject ID and
        ;; the receipt's deletion operation ID". :HAS-ACCOUNT cannot be: nothing makes an account during a start
        (:no-account (ecase (values (call! :record-tombstone :operation operation))
                       (:recorded (funcall on-repair :tombstone-recorded nil operation))
                       (:already-recorded nil)))))))

(defun reconcile-deletions! (spec service connection
                             &key participants configuration (checkpoint (constantly nil))
                               (on-repair (constantly nil)))
  "The pass. In this order, each step finished for every participant before the next begins:

  1. the :DELETION-RECEIPTS of each participant. One whose database file is absent is out of the whole pass:
     nothing is opened or created. Nothing is written before every list has been read and is one of receipts;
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
  (labels ((fail (participant reason)
             (return-from reconcile-deletions! (values :failed participant reason)))
           (ask (key)
             (%call-guarded (lambda () (funcall (%reconciliation-operation spec key) service connection))
                            #'fail nil)))
    (let* ((receipts (%list-receipts participants :configuration configuration
                                                  :checkpoint checkpoint :fail #'fail))
           (there (mapcar #'car receipts)))
      (dolist (receipt (receipt-actions
                        (mapcar (lambda (entry)
                                  (cons (service-spec-deletion-participant (car entry)) (cdr entry)))
                                receipts)
                        (ask :list-tombstones) (ask :list-pending-deletions)))
        (funcall checkpoint)
        (%call-guarded (lambda () (%repair-from-receipt! spec service connection receipt on-repair))
                       #'fail nil))
      ;; ADR 0012: "Step 1 finishes for every participant before step 2 starts, so a tombstone written in step 1
      ;; is purged from the other participants in the same pass"
      (let ((tombstones (ask :list-tombstones))
            (pending (ask :list-pending-deletions)))
        (dolist (entry receipts)
          (multiple-value-bind (outcome participant reason)
              (purge-subjects! (car entry)
                               (missing-purges (service-spec-deletion-participant (car entry))
                                               (cdr entry) tombstones pending)
                               :configuration configuration :checkpoint checkpoint
                               :on-repair on-repair)
            (when (eq :failed outcome)
              (fail participant reason)))))
      ;; ADR 0012: "Reconciliation does not purge it automatically, because a missing account alone does not
      ;; prove a deletion"
      (multiple-value-bind (outcome detail reason)
          (list-unknown-subjects spec service connection
                                 :participants there :configuration configuration
                                 :checkpoint checkpoint)
        (ecase outcome
          (:failed (fail detail reason))
          (:listed (values :reconciled
                           (mapcar (lambda (entry) (cons (car entry) (length (cdr entry))))
                                   detail))))))))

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

(defun %call-counting-repairs (function on-repair on-summary)
  "The values of FUNCTION, called with the ON-REPAIR of a pass, which tells ON-REPAIR and counts. Then
ON-SUMMARY has been called once with the numbers of the accounts that were deleted again, of the tombstones
that were recorded and of the purges that ran; not at all when there was no repair."
  (let ((counts (list :readmitted 0 :tombstone-recorded 0 :purged 0)))
    (multiple-value-prog1
        (funcall function (lambda (action participant operation)
                            (incf (getf counts action))
                            (funcall on-repair action participant operation)))
      (when (some #'plusp (remove-if #'keywordp counts))
        (funcall on-summary (getf counts :readmitted) (getf counts :tombstone-recorded)
                 (getf counts :purged))))))

(defun reconcile-at-start! (spec service &key participants configuration checkpoint on-unknown
                                           (on-repair (constantly nil)) (on-summary (constantly nil)))
  "What a start does between the start of SERVICE, which is that of SPEC, and the next (ADR 0007, \"Deletion
reconciliation at startup\"), on one connection of its own: RECONCILE-DELETIONS!; ON-UNKNOWN, a function of
its COUNTS; and the function :AFTER-RECONCILIATION of SPEC, when it has one. CHECKPOINT is called before the
connection is made, by the pass, and before that last function. :RECONCILED, or :FAILED PARTICIPANT REASON,
also for an ERROR of the last function and for a database that cannot be opened. ON-UNKNOWN reports: an ERROR
of it passes through, as that of every event function does.

ON-REPAIR is that of the pass. ON-SUMMARY is called right after a pass that repaired something, one that
failed too, as (funcall ON-SUMMARY READMITTED TOMBSTONES PURGED), three numbers; not after one that
CHECKPOINT left."
  (funcall checkpoint)
  (multiple-value-bind (connection reason) (%open-coordinator! spec configuration)
    (if (null connection)
        (values :failed nil reason)
        (unwind-protect
             (multiple-value-bind (outcome detail reason)
                 (%call-counting-repairs
                  (lambda (on-repair)
                    (reconcile-deletions! spec service connection
                                          :participants participants :configuration configuration
                                          :checkpoint checkpoint :on-repair on-repair))
                  on-repair on-summary)
               (ecase outcome
                 (:failed (values :failed detail reason))
                 (:reconciled (funcall on-unknown detail)
                              (funcall checkpoint)
                              (%call-after-reconciliation! spec service connection))))
          (konbini.lib.sqlite:close-connection! connection)))))
