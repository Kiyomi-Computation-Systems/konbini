;;;; A toy Koseki: accounts, deletion operations and tombstones, in one SQLite
;;;; file. Source: the Koseki account state model (KAC-07 to KAC-12, DEL-01
;;;; to DEL-03, DEL-05, DEL-08) and ADR 0012, "Participants" and "Tombstone
;;;; authority and reconciliation".
;;;;
;;;; Left out: leases, tokens, attempt and failure counts, backoff, blocked,
;;;; process-recoveries, audit events, idempotency records, credentials, the
;;;; last-administrator guard, revisions. A guard that reads a lease (DEL-02,
;;;; DEL-03, DEL-05, DEL-08) is read here as "the operation is pending".
;;;;
;;;; Every function that writes is one transaction on the connection it is
;;;; given, and reads what it decides on inside that transaction. The reads
;;;; (KOSEKI-ACCOUNT-STATE and the like) are not transactions.

(in-package #:deletion-fence)

(defun koseki-create-file! (env)
  "Koseki creates its database file, as a first start does. Returns the path."
  (create-file! (koseki-path env) *koseki-schema*))

;;; Helpers that run inside a caller's transaction or read-only.

(defun %keyword-of (string)
  (intern (string-upcase string) :keyword))

(defun %account-state (db subject)
  "The state of SUBJECT, as KOSEKI-ACCOUNT-STATE says it."
  (let ((state (one db "select state from accounts where subject = ?" subject)))
    (cond (state (%keyword-of state))
          ((one db "select 1 from tombstones where subject = ?" subject) :deleted)
          (t nil))))

(defun %existing-operation-id (db subject state)
  "The one operation ID of a deletion-pending subject (its operation row) or
of a deleted one (its tombstone: KAC-10 says the tombstone keeps it)."
  (ecase state
    (:deletion-pending (one db "select id from operations where subject = ?" subject))
    (:deleted (one db "select operation from tombstones where subject = ?" subject))))

(defun %start-operation! (db subject operation participants trigger)
  "The effects shared by KAC-07 and KAC-11 (DEL-01): the account becomes
deletion-pending and one pending operation holds the participants, all
unacknowledged. Preconditions: the account is active or disabled."
  (check-type trigger string)
  (run! db "update accounts set state = 'deletion-pending' where subject = ?" subject)
  (run! db "insert into operations (id, subject, state, trigger) values (?, ?, 'pending', ?)"
        operation subject trigger)
  (dolist (participant (remove-duplicates participants :test #'string=))
    (run! db "insert into operation_participants (operation, participant, status)
              values (?, ?, 'unacknowledged')"
          operation participant)))

;;; Reads.

(defun koseki-account-state (db subject)
  ":ACTIVE, :DISABLED, :DELETION-PENDING, :DELETED (a tombstone), or NIL."
  (%account-state db subject))

(defun koseki-authenticates? (db subject)
  "True only for an active account."
  (eq (%account-state db subject) :active))

(defun koseki-operation (db operation)
  "(id subject state trigger ((participant status) ...)), the participants in
ascending order, or NIL."
  (let ((row (first (rows db "select id, subject, state, trigger from operations where id = ?"
                          operation))))
    (when row
      (destructuring-bind (id subject state trigger) row
        (list id subject (%keyword-of state) trigger
              (mapcar (lambda (entry) (list (first entry) (%keyword-of (second entry))))
                      (rows db "select participant, status from operation_participants
                                where operation = ? order by participant"
                            id)))))))

(defun koseki-pending-operations (db)
  "Port operation 2: every pending operation, in the shape of KOSEKI-OPERATION,
by ID."
  (mapcar (lambda (id) (koseki-operation db id))
          (mapcar #'first (rows db "select id from operations where state = 'pending' order by id"))))

(defun koseki-tombstones (db)
  "Port operation 1: ((subject operation) ...) by subject."
  (rows db "select subject, operation from tombstones order by subject"))

(defun koseki-unknown-subjects (db subjects)
  "Port operation 5: the subjects with no account in any state and no
tombstone, in the order given."
  (remove-if-not (lambda (subject) (null (%account-state db subject))) subjects))

;;; Accounts.

(defun koseki-provision! (db subject)
  "KAC-01: a new active account. :EXISTS when an account or a tombstone has
that ID: a deleted subject's ID is never provisioned again."
  (with-transaction (db)
    (cond ((%account-state db subject) :exists)
          (t (run! db "insert into accounts (subject, state) values (?, 'active')" subject)
             :provisioned))))

(defun koseki-disable! (db subject)
  "KAC-05: an active account becomes disabled."
  (with-transaction (db)
    (cond ((eq (%account-state db subject) :active)
           (run! db "update accounts set state = 'disabled' where subject = ?" subject)
           :disabled)
          (t :not-active))))

;;; Deletion.

(defun koseki-admit-deletion! (db subject operation participants trigger)
  "KAC-07 / DEL-01, and KAC-10 for a repeat. OPERATION comes from
NEXT-OPERATION-ID! and is stored only on admission."
  (with-transaction (db)
    (let ((state (%account-state db subject)))
      (ecase state
        ;; KAC-07: only for an active or disabled account.
        ((:active :disabled)
         (%start-operation! db subject operation participants trigger)
         :admitted)
        ;; KAC-10: no write; the one operation ID, also from the tombstone.
        ((:deletion-pending :deleted)
         (values :existing-operation (%existing-operation-id db subject state)))
        ((nil) :no-account)))))

(defun koseki-claim! (db operation build)
  "DEL-02, the snapshot effects only. A snapshot gains the participants of
BUILD that it lacks and never loses one; a participant recorded not-in-build
that BUILD contains goes back to unacknowledged."
  ;; JUDGEMENT: DEL-02 also guards on "account deletion-pending". An operation
  ;; here is pending only while its account is, so the guard is not read.
  (with-transaction (db)
    (cond ((not (equal (one db "select state from operations where id = ?" operation)
                       "pending"))
           :not-pending)
          (t
           (dolist (participant build)
             (let ((status (one db "select status from operation_participants
                                    where operation = ? and participant = ?"
                                operation participant)))
               (cond ((null status)
                      (run! db "insert into operation_participants (operation, participant, status)
                                values (?, ?, 'unacknowledged')"
                            operation participant))
                     ((string= status "not-in-build")
                      (run! db "update operation_participants set status = 'unacknowledged'
                                where operation = ? and participant = ?"
                            operation participant)))))
           :claimed))))

(defun %receipt-for? (receipt subject)
  "DEL-03: a receipt names its subject and an operation; only the subject
must match."
  (and (consp receipt)
       (stringp (first receipt))
       (stringp (second receipt))
       (string= (first receipt) subject)))

(defun koseki-record-result! (db operation participant result &optional receipt)
  "DEL-03 and DEL-05. RESULT is :PURGED, :ALREADY-PURGED, :ACKNOWLEDGED-NO-DATA
or :NOT-IN-BUILD; RECEIPT is (subject operation)."
  (with-transaction (db)
    (let ((row (first (rows db "select subject, state from operations where id = ?" operation)))
          (status (one db "select status from operation_participants
                           where operation = ? and participant = ?"
                       operation participant)))
      (flet ((settle! (new-status)
               (run! db "update operation_participants set status = ?
                         where operation = ? and participant = ?"
                     new-status operation participant)
               :recorded))
        (cond
          ;; The lease guard is read as "the operation is pending"; the
          ;; participant must belong to the snapshot (DEL-03, DEL-05).
          ((or (null row) (string/= (second row) "pending") (null status)) :refused)
          (t
           (case result
             ((:purged :already-purged)
              (cond ((not (%receipt-for? receipt (first row))) :refused)
                    ((string= status "acknowledged") :no-op)
                    (t (settle! "acknowledged"))))
             (:acknowledged-no-data
              (cond ((string= status "acknowledged") :no-op)
                    (t (settle! "acknowledged"))))
             ;; DEL-05: only for an unacknowledged participant. An
             ;; acknowledgement is never turned into not-in-build.
             (:not-in-build
              (cond ((string= status "unacknowledged") (settle! "not-in-build"))
                    ((string= status "not-in-build") :no-op)
                    ;; JUDGEMENT: a call that answers not-in-build for an
                    ;; acknowledged participant is refused, not a no-op: the
                    ;; guard "unacknowledged" fails, and nothing changes.
                    (t :refused)))
             (t :refused))))))))

(defun koseki-finalize! (db operation build)
  "DEL-08 with KAC-08, in one transaction: the accounts row is deleted, the
tombstone is inserted, the operation becomes completed."
  (with-transaction (db)
    (let ((subject (one db "select subject from operations where id = ? and state = 'pending'"
                        operation))
          (entries (rows db "select participant, status from operation_participants
                             where operation = ?"
                         operation)))
      (cond
        ((null subject) :not-pending)
        ;; The finalization guard of ADR 0012, as written: (1) every
        ;; snapshotted participant is acknowledged or not-in-build, and (2) no
        ;; participant that BUILD contains is unacknowledged.
        ;; JUDGEMENT: "unacknowledged" in clause 2 means "not acknowledged", so
        ;; a not-in-build participant that BUILD contains blocks until DEL-02
        ;; resets it and the worker has it acknowledged. A participant of
        ;; BUILD that the snapshot lacks is not read at all: DEL-02 adds it
        ;; at the claim, which the worker makes before it finalizes.
        ((not (every (lambda (entry)
                       (member (second entry) '("acknowledged" "not-in-build") :test #'string=))
                     entries))
         :not-ready)
        ((some (lambda (entry)
                 (and (member (first entry) build :test #'string=)
                      (string/= (second entry) "acknowledged")))
               entries)
         :not-ready)
        ;; ADR 0012, acceptance criteria: a participant "that the build
        ;; contains but the snapshot lacked must acknowledge first". The
        ;; state model's DEL-08 says an empty snapshot passes, without that
        ;; qualifier; the decision record wins.
        ((notevery (lambda (participant) (assoc participant entries :test #'string=))
                   build)
         :not-ready)
        (t
         (run! db "delete from accounts where subject = ?" subject)
         (run! db "insert into tombstones (subject, operation) values (?, ?)" subject operation)
         (run! db "update operations set state = 'completed' where id = ?" operation)
         :completed)))))

(defun koseki-readmit! (db subject operation participants)
  "Port operation 3, KAC-11: the effects of KAC-07 with the trigger
reconciliation, only for an active or disabled account."
  (with-transaction (db)
    (cond ((member (%account-state db subject) '(:active :disabled))
           (%start-operation! db subject operation participants "reconciliation")
           :readmitted)
          (t :nothing-to-do))))

(defun koseki-record-tombstone! (db subject operation)
  "Port operation 4, KAC-12: only when no account in any state and no
tombstone exists. The tombstone and a completed operation row with the same
ID, trigger reconciliation and no participants."
  (with-transaction (db)
    (cond ((null (%account-state db subject))
           (run! db "insert into tombstones (subject, operation) values (?, ?)" subject operation)
           (run! db "insert into operations (id, subject, state, trigger)
                     values (?, ?, 'completed', 'reconciliation')"
                 operation subject)
           :recorded)
          (t :nothing-to-do))))

;;; Examples.

(defmacro with-koseki ((db) &body body)
  "Create Koseki's file in ENV and run BODY with DB connected to it."
  `(progn (koseki-create-file! env)
          (with-db (,db (koseki-path env))
            ,@body)))

(defun admit-new! (env db subject participants &optional (trigger "administrator"))
  "Provision SUBJECT and admit its deletion with a new operation ID; returns it."
  (let ((operation (next-operation-id! env)))
    (koseki-provision! db subject)
    (koseki-admit-deletion! db subject operation participants trigger)
    operation))

(defun %statuses (db operation)
  (fifth (koseki-operation db operation)))

(define-example "koseki" "KAC-01" "a subject is provisioned once; a deleted subject's ID cannot be provisioned again"
  (with-koseki (db)
    (expect (eq (koseki-provision! db "a") :provisioned))
    (expect (eq (koseki-account-state db "a") :active))
    (expect (eq (koseki-provision! db "a") :exists))
    (let ((operation (admit-new! env db "b" '())))
      (expect (eq (koseki-finalize! db operation '()) :completed))
      (expect (eq (koseki-provision! db "b") :exists))
      (expect (null (rows db "select * from accounts where subject = 'b'")))
      (expect (eq (koseki-account-state db "b") :deleted)))))

(define-example "koseki" "KAC-05" "only an active account is disabled, and a disabled account does not authenticate"
  (with-koseki (db)
    (expect (eq (koseki-disable! db "nobody") :not-active))
    (koseki-provision! db "a")
    (expect (koseki-authenticates? db "a"))
    (expect (eq (koseki-disable! db "a") :disabled))
    (expect (eq (koseki-account-state db "a") :disabled))
    (expect (not (koseki-authenticates? db "a")))
    (expect (eq (koseki-disable! db "a") :not-active))))

(define-example "koseki" "KAC-07" "admission of an active account: deletion-pending, one pending operation, all unacknowledged"
  (with-koseki (db)
    (koseki-provision! db "a")
    (expect (eq (koseki-admit-deletion! db "a" "op-0001" '("reader" "archives") "administrator")
                :admitted))
    (expect (eq (koseki-account-state db "a") :deletion-pending))
    (expect (not (koseki-authenticates? db "a")))
    (expect (equal (koseki-operation db "op-0001")
                   '("op-0001" "a" :pending "administrator"
                     (("archives" :unacknowledged) ("reader" :unacknowledged)))))
    (expect (equal (mapcar #'first (koseki-pending-operations db)) '("op-0001")))
    (expect (null (koseki-tombstones db)))))

(define-example "koseki" "KAC-07" "a disabled account is admitted, with an empty participant list"
  (with-koseki (db)
    (koseki-provision! db "a")
    (koseki-disable! db "a")
    (expect (eq (koseki-admit-deletion! db "a" "op-0001" '() "owner") :admitted))
    (expect (eq (koseki-account-state db "a") :deletion-pending))
    (expect (equal (koseki-operation db "op-0001") '("op-0001" "a" :pending "owner" ())))))

(define-example "koseki" "KAC-07" "refusal: no account in any state is admitted nowhere, and nothing is written"
  (with-koseki (db)
    (expect (eq (koseki-admit-deletion! db "ghost" "op-0001" '("archives") "administrator")
                :no-account))
    (expect (null (rows db "select * from operations")))
    (expect (null (rows db "select * from operation_participants")))
    (expect (null (koseki-account-state db "ghost"))))
  )

(define-example "koseki" "KAC-10" "a repeat while deletion-pending writes nothing and returns the one operation ID"
  (with-koseki (db)
    (let ((operation (admit-new! env db "a" '("archives"))))
      (multiple-value-bind (result id)
          (koseki-admit-deletion! db "a" "op-9999" '("archives" "reader") "owner")
        (expect (eq result :existing-operation))
        (expect (equal id operation)))
      (expect (equal (rows db "select id from operations") (list (list operation))))
      (expect (equal (%statuses db operation) '(("archives" :unacknowledged))))
      (expect (null (koseki-operation db "op-9999"))))))

(define-example "koseki" "KAC-10" "a repeat for a deleted subject returns the tombstone's operation and writes nothing"
  (with-koseki (db)
    (let ((operation (admit-new! env db "a" '())))
      (koseki-finalize! db operation '())
      (multiple-value-bind (result id)
          (koseki-admit-deletion! db "a" "op-9999" '("archives") "administrator")
        (expect (eq result :existing-operation))
        (expect (equal id operation)))
      (expect (equal (rows db "select id from operations") (list (list operation))))
      (expect (equal (koseki-tombstones db) (list (list "a" operation))))
      (expect (null (rows db "select * from accounts"))))))

(define-example "koseki" "KAC-10" "a repeat for a tombstone that KAC-12 wrote returns the receipt's operation, readable as a row"
  (with-koseki (db)
    (koseki-record-tombstone! db "a" "op-0042")
    (multiple-value-bind (result id)
        (koseki-admit-deletion! db "a" "op-9999" '("archives") "administrator")
      (expect (eq result :existing-operation))
      (expect (equal id "op-0042"))
      (expect (koseki-operation db id)))))

(define-example "koseki" "DEL-02" "a claim adds the build's participants the snapshot lacks and removes none"
  (with-koseki (db)
    (let ((operation (admit-new! env db "a" '("reader"))))
      (expect (eq (koseki-claim! db operation '("archives")) :claimed))
      (expect (equal (%statuses db operation)
                     '(("archives" :unacknowledged) ("reader" :unacknowledged)))))))

(define-example "koseki" "DEL-02" "a claim sets a not-in-build participant that the build contains back to unacknowledged"
  (with-koseki (db)
    (let ((operation (admit-new! env db "a" '("archives" "reader"))))
      (koseki-record-result! db operation "reader" :not-in-build)
      (expect (equal (%statuses db operation)
                     '(("archives" :unacknowledged) ("reader" :not-in-build))))
      ;; The build still lacks reader: it stays recorded.
      (koseki-claim! db operation '("archives"))
      (expect (equal (second (second (%statuses db operation))) :not-in-build))
      ;; The build contains it again.
      (koseki-claim! db operation '("archives" "reader"))
      (expect (equal (%statuses db operation)
                     '(("archives" :unacknowledged) ("reader" :unacknowledged)))))))

(define-example "koseki" "DEL-02" "a claim keeps an acknowledgement of a participant the build dropped"
  (with-koseki (db)
    (let ((operation (admit-new! env db "a" '("archives" "reader"))))
      (koseki-record-result! db operation "reader" :purged '("a" "op-0001"))
      (expect (eq (koseki-claim! db operation '("archives")) :claimed))
      (expect (equal (%statuses db operation)
                     '(("archives" :unacknowledged) ("reader" :acknowledged))))
      (expect (eq (koseki-claim! db operation '()) :claimed))
      (expect (equal (second (second (%statuses db operation))) :acknowledged)))))

(define-example "koseki" "DEL-02" "refusal: a completed operation is not claimed, and nothing changes"
  (with-koseki (db)
    (let ((operation (admit-new! env db "a" '())))
      (koseki-finalize! db operation '())
      (expect (eq (koseki-claim! db operation '("archives")) :not-pending))
      (expect (null (%statuses db operation)))
      (expect (eq (koseki-claim! db "op-9999" '("archives")) :not-pending)))))

(define-example "koseki" "DEL-03" "a purge with a receipt is recorded once; a duplicate is a no-op"
  (with-koseki (db)
    (let ((operation (admit-new! env db "a" '("archives" "reader"))))
      (expect (eq (koseki-record-result! db operation "archives" :purged (list "a" operation))
                  :recorded))
      (expect (equal (%statuses db operation)
                     '(("archives" :acknowledged) ("reader" :unacknowledged))))
      (expect (eq (koseki-record-result! db operation "archives" :purged (list "a" operation))
                  :no-op))
      (expect (eq (koseki-record-result! db operation "archives" :already-purged
                                         (list "a" operation))
                  :no-op))
      (expect (equal (%statuses db operation)
                     '(("archives" :acknowledged) ("reader" :unacknowledged)))))))

(define-example "koseki" "DEL-03" "an already-purged receipt may name an earlier operation"
  (with-koseki (db)
    (let ((operation (admit-new! env db "a" '("archives"))))
      (expect (eq (koseki-record-result! db operation "archives" :already-purged
                                         '("a" "op-0007"))
                  :recorded))
      (expect (equal (%statuses db operation) '(("archives" :acknowledged)))))))

(define-example "koseki" "DEL-03" "an acknowledged-no-data result needs no receipt"
  (with-koseki (db)
    (let ((operation (admit-new! env db "a" '("archives"))))
      (expect (eq (koseki-record-result! db operation "archives" :acknowledged-no-data)
                  :recorded))
      (expect (equal (%statuses db operation) '(("archives" :acknowledged))))
      (expect (eq (koseki-record-result! db operation "archives" :acknowledged-no-data)
                  :no-op)))))

(define-example "koseki" "DEL-03" "refusal: a purge without a receipt, or with another subject's, records nothing"
  (with-koseki (db)
    (let ((operation (admit-new! env db "a" '("archives" "reader"))))
      (expect (eq (koseki-record-result! db operation "archives" :purged) :refused))
      (expect (eq (koseki-record-result! db operation "archives" :already-purged) :refused))
      (expect (eq (koseki-record-result! db operation "archives" :purged '("b" "op-0001"))
                  :refused))
      (expect (eq (koseki-record-result! db operation "reader" :already-purged '("b" "op-0001"))
                  :refused))
      (expect (equal (%statuses db operation)
                     '(("archives" :unacknowledged) ("reader" :unacknowledged)))))))

(define-example "koseki" "DEL-03" "refusal: a participant outside the snapshot, an unknown result, a completed operation"
  (with-koseki (db)
    (let ((operation (admit-new! env db "a" '("archives"))))
      (expect (eq (koseki-record-result! db operation "reader" :acknowledged-no-data) :refused))
      (expect (eq (koseki-record-result! db operation "reader" :not-in-build) :refused))
      (expect (eq (koseki-record-result! db operation "archives" :failed) :refused))
      (expect (eq (koseki-record-result! db "op-9999" "archives" :acknowledged-no-data)
                  :refused))
      (expect (equal (%statuses db operation) '(("archives" :unacknowledged))))
      (koseki-record-result! db operation "archives" :acknowledged-no-data)
      (koseki-finalize! db operation '("archives"))
      (expect (eq (koseki-record-result! db operation "archives" :acknowledged-no-data)
                  :refused))
      (expect (equal (%statuses db operation) '(("archives" :acknowledged)))))))

(define-example "koseki" "DEL-05" "not-in-build is recorded for an unacknowledged participant, once"
  (with-koseki (db)
    (let ((operation (admit-new! env db "a" '("archives" "reader"))))
      (expect (eq (koseki-record-result! db operation "reader" :not-in-build) :recorded))
      (expect (equal (%statuses db operation)
                     '(("archives" :unacknowledged) ("reader" :not-in-build))))
      (expect (eq (koseki-record-result! db operation "reader" :not-in-build) :no-op))
      (expect (eq (koseki-account-state db "a") :deletion-pending)))))

(define-example "koseki" "DEL-05" "refusal: an acknowledgement is never turned into not-in-build"
  (with-koseki (db)
    (let ((operation (admit-new! env db "a" '("archives"))))
      (koseki-record-result! db operation "archives" :purged (list "a" operation))
      (expect (eq (koseki-record-result! db operation "archives" :not-in-build) :refused))
      (expect (equal (%statuses db operation) '(("archives" :acknowledged)))))))

(define-example "koseki" "DEL-03" "a not-in-build participant that is called after the build regained it can acknowledge"
  (with-koseki (db)
    (let ((operation (admit-new! env db "a" '("reader"))))
      (koseki-record-result! db operation "reader" :not-in-build)
      (koseki-claim! db operation '("reader"))
      (expect (eq (koseki-record-result! db operation "reader" :purged (list "a" operation))
                  :recorded))
      (expect (equal (%statuses db operation) '(("reader" :acknowledged)))))))

(define-example "koseki" "DEL-08" "finalization: the accounts row goes, the tombstone and a completed operation stay"
  (with-koseki (db)
    (let ((operation (admit-new! env db "a" '("archives" "reader"))))
      (koseki-record-result! db operation "archives" :purged (list "a" operation))
      (koseki-record-result! db operation "reader" :acknowledged-no-data)
      (expect (eq (koseki-finalize! db operation '("archives" "reader")) :completed))
      (expect (null (rows db "select * from accounts where subject = 'a'")))
      (expect (equal (koseki-tombstones db) (list (list "a" operation))))
      (expect (eq (koseki-account-state db "a") :deleted))
      (expect (equal (koseki-operation db operation)
                     (list operation "a" :completed "administrator"
                           '(("archives" :acknowledged) ("reader" :acknowledged)))))
      (expect (null (koseki-pending-operations db))))))

(define-example "koseki" "DEL-08" "an empty snapshot passes, and so does one that is entirely not-in-build"
  (with-koseki (db)
    (let ((empty (admit-new! env db "a" '()))
          (dropped (admit-new! env db "b" '("archives" "reader"))))
      (expect (eq (koseki-finalize! db empty '()) :completed))
      (koseki-record-result! db dropped "archives" :not-in-build)
      (koseki-record-result! db dropped "reader" :not-in-build)
      (expect (eq (koseki-finalize! db dropped '()) :completed))
      (expect (equal (koseki-tombstones db) (list (list "a" empty) (list "b" dropped)))))))

(define-example "koseki" "DEL-08" "refusal: an unacknowledged participant blocks finalization, and nothing is written"
  (with-koseki (db)
    (let ((operation (admit-new! env db "a" '("archives" "reader"))))
      (koseki-record-result! db operation "archives" :purged (list "a" operation))
      (expect (eq (koseki-finalize! db operation '("archives" "reader")) :not-ready))
      ;; Even when the build lacks the unacknowledged participant: clause 1
      ;; wants it acknowledged or recorded not-in-build.
      (expect (eq (koseki-finalize! db operation '("archives")) :not-ready))
      (expect (eq (koseki-account-state db "a") :deletion-pending))
      (expect (null (koseki-tombstones db)))
      (expect (eq (first (cddr (koseki-operation db operation))) :pending))
      (expect (rows db "select * from accounts where subject = 'a'")))))

(define-example "koseki" "DEL-08" "refusal: a completed operation is not finalized again"
  (with-koseki (db)
    (let ((operation (admit-new! env db "a" '())))
      (koseki-finalize! db operation '())
      (expect (eq (koseki-finalize! db operation '()) :not-pending))
      (expect (eq (koseki-finalize! db "op-9999" '()) :not-pending))
      (expect (equal (koseki-tombstones db) (list (list "a" operation)))))))

(define-example "koseki" "DEL-08" "a participant dropped from the build after acknowledging stays acknowledged through claim and finalize"
  (with-koseki (db)
    (let ((operation (admit-new! env db "a" '("archives" "reader"))))
      (koseki-record-result! db operation "reader" :purged (list "a" operation))
      (koseki-record-result! db operation "archives" :purged (list "a" operation))
      ;; The next build lacks reader.
      (koseki-claim! db operation '("archives"))
      (expect (equal (%statuses db operation)
                     '(("archives" :acknowledged) ("reader" :acknowledged))))
      (expect (eq (koseki-finalize! db operation '("archives")) :completed))
      (expect (equal (%statuses db operation)
                     '(("archives" :acknowledged) ("reader" :acknowledged)))))))

(define-example "koseki" "DEL-08" "a not-in-build participant that the build lacks does not block finalization"
  (with-koseki (db)
    (let ((operation (admit-new! env db "a" '("archives" "reader"))))
      (koseki-record-result! db operation "archives" :purged (list "a" operation))
      (koseki-record-result! db operation "reader" :not-in-build)
      ;; The build lacks reader: it does not block.
      (expect (eq (koseki-finalize! db operation '("archives")) :completed)))))

(define-example "koseki" "DEL-08" "a not-in-build participant that the build contains again blocks finalization until claimed and acknowledged"
  (with-koseki (db)
    (let ((operation (admit-new! env db "b" '("archives" "reader"))))
      (koseki-record-result! db operation "archives" :purged (list "b" operation))
      (koseki-record-result! db operation "reader" :not-in-build)
      ;; The build contains reader again, before any claim.
      (expect (eq (koseki-finalize! db operation '("archives" "reader")) :not-ready))
      (expect (eq (koseki-account-state db "b") :deletion-pending))
      (koseki-claim! db operation '("archives" "reader"))
      (expect (eq (koseki-finalize! db operation '("archives" "reader")) :not-ready))
      (koseki-record-result! db operation "reader" :purged (list "b" operation))
      (expect (eq (koseki-finalize! db operation '("archives" "reader")) :completed)))))

(define-example "koseki" "KAC-11" "re-admission of an active account: a new pending operation, trigger reconciliation, all unacknowledged"
  (with-koseki (db)
    (koseki-provision! db "a")
    (expect (eq (koseki-readmit! db "a" "op-0001" '("archives" "reader")) :readmitted))
    (expect (eq (koseki-account-state db "a") :deletion-pending))
    (expect (equal (koseki-operation db "op-0001")
                   '("op-0001" "a" :pending "reconciliation"
                     (("archives" :unacknowledged) ("reader" :unacknowledged)))))))

(define-example "koseki" "KAC-11" "a disabled account is re-admitted too"
  (with-koseki (db)
    (koseki-provision! db "a")
    (koseki-disable! db "a")
    (expect (eq (koseki-readmit! db "a" "op-0001" '("reader")) :readmitted))
    (expect (equal (koseki-operation db "op-0001")
                   '("op-0001" "a" :pending "reconciliation" (("reader" :unacknowledged)))))))

(define-example "koseki" "KAC-11" "refusal: a deletion-pending, deleted or unknown subject is not re-admitted, and nothing is written"
  (with-koseki (db)
    (let ((pending (admit-new! env db "a" '("archives")))
          (done (admit-new! env db "b" '())))
      (koseki-finalize! db done '())
      (expect (eq (koseki-readmit! db "a" "op-9001" '("reader")) :nothing-to-do))
      (expect (eq (koseki-readmit! db "b" "op-9002" '("reader")) :nothing-to-do))
      (expect (eq (koseki-readmit! db "c" "op-9003" '("reader")) :nothing-to-do))
      (expect (equal (mapcar #'first (rows db "select id from operations order by id"))
                     (list pending done)))
      (expect (equal (%statuses db pending) '(("archives" :unacknowledged))))
      (expect (null (koseki-account-state db "c"))))))

(define-example "koseki" "KAC-12" "a tombstone for an unknown subject comes with a completed operation row of the same ID"
  (with-koseki (db)
    (expect (eq (koseki-record-tombstone! db "a" "op-0042") :recorded))
    (expect (equal (koseki-tombstones db) '(("a" "op-0042"))))
    (expect (equal (koseki-operation db "op-0042")
                   '("op-0042" "a" :completed "reconciliation" ())))
    (expect (null (rows db "select * from accounts")))
    (expect (eq (koseki-account-state db "a") :deleted))
    (expect (eq (koseki-provision! db "a") :exists))))

(define-example "koseki" "KAC-12" "refusal: an account in any state, or an existing tombstone, blocks it, and nothing is written"
  (with-koseki (db)
    (koseki-provision! db "active")
    (koseki-provision! db "disabled")
    (koseki-disable! db "disabled")
    (let ((pending (admit-new! env db "pending" '("archives")))
          (done (admit-new! env db "done" '())))
      (koseki-finalize! db done '())
      (expect (eq (koseki-record-tombstone! db "active" "op-9001") :nothing-to-do))
      (expect (eq (koseki-record-tombstone! db "disabled" "op-9002") :nothing-to-do))
      (expect (eq (koseki-record-tombstone! db "pending" "op-9003") :nothing-to-do))
      (expect (eq (koseki-record-tombstone! db "done" "op-9004") :nothing-to-do))
      (expect (equal (koseki-tombstones db) (list (list "done" done))))
      (expect (equal (mapcar #'first (rows db "select id from operations order by id"))
                     (list pending done)))
      (expect (eq (koseki-account-state db "active") :active))
      (expect (eq (koseki-account-state db "pending") :deletion-pending)))))

(define-example "koseki" "KAC-12" "a second record for the same subject finds the tombstone and does nothing"
  (with-koseki (db)
    (koseki-record-tombstone! db "a" "op-0042")
    (expect (eq (koseki-record-tombstone! db "a" "op-0043") :nothing-to-do))
    (expect (equal (koseki-tombstones db) '(("a" "op-0042"))))
    (expect (null (koseki-operation db "op-0043")))))

(define-example "koseki" "REC-05" "unknown subjects: no account in any state and no tombstone, in the order given"
  (with-koseki (db)
    (koseki-provision! db "active")
    (koseki-provision! db "disabled")
    (koseki-disable! db "disabled")
    (admit-new! env db "pending" '("archives"))
    (let ((done (admit-new! env db "done" '())))
      (koseki-finalize! db done '()))
    (koseki-record-tombstone! db "recorded" "op-0042")
    (expect (equal (koseki-unknown-subjects
                    db '("zzz" "active" "disabled" "pending" "done" "recorded" "aaa"))
                   '("zzz" "aaa")))
    (expect (null (koseki-unknown-subjects db '())))))
