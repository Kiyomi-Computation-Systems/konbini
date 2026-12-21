;;;; Startup reconciliation, one transaction per step, and the operator
;;;; command purge-unknown-subjects. Source: ADR 0012 "Tombstone authority and
;;;; reconciliation" and "Limits after restoring Koseki"; ADR 0007 "Deletion
;;;; reconciliation at startup"; the Koseki state model KAC-11, KAC-12 and
;;;; REC-01 to REC-05.
;;;;
;;;; RECONCILE-STEP! keeps nothing between calls. Each call reads the
;;;; databases, picks the first thing that is due, and does it in one
;;;; transaction on one database (the Koseki and participant operations it
;;;; calls are each one transaction).

(in-package #:deletion-fence)

(define-condition reconciliation-stalled (error)
  ((action :initarg :action :reader reconciliation-stalled-action)
   (result :initarg :result :reader reconciliation-stalled-result))
  (:report (lambda (condition stream)
             (format stream "reconciliation action ~S answered ~S, so it would repeat"
                     (reconciliation-stalled-action condition)
                     (reconciliation-stalled-result condition)))))

;;; Reading what is due.

(defun %receipt-finding (db receipt)
  "REC-01 / REC-02 for one receipt (subject operation), or NIL."
  (destructuring-bind (subject operation) receipt
    (ecase (koseki-account-state db subject)
      ;; REC-01
      ((:active :disabled) (list :readmit subject))
      ;; REC-02
      ((nil) (list :tombstone subject operation))
      ;; "A receipt whose subject is deletion-pending or deleted needs no
      ;; action."
      ((:deletion-pending :deleted) nil))))

(defun %first-receipt-finding (env db participants)
  "The first REC-01 or REC-02 finding, participants in ascending order and
each one's receipts by subject."
  ;; JUDGEMENT: the records give no order among findings of step 1. Participant
  ;; ID, then subject, is the order of the ports' listings.
  ;; JUDGEMENT: two receipts for one unknown subject that name different
  ;; operation IDs: the first one met wins; the tombstone then makes the other
  ;; a receipt of a deleted subject, which needs no action.
  (some (lambda (participant)
          (some (lambda (receipt) (%receipt-finding db receipt))
                (port-receipts env participant)))
        participants))

(defun %receipt-subjects (env participant)
  "The subjects that PARTICIPANT's database holds a receipt for, as a set."
  (let ((set (make-hash-table :test 'equal)))
    (dolist (receipt (port-receipts env participant) set)
      (setf (gethash (first receipt) set) t))))

(defun %first-purge-finding (env db participants)
  "The first REC-03 or REC-04 finding."
  (let ((receipt-sets (mapcar (lambda (participant)
                                (cons participant (%receipt-subjects env participant)))
                              participants)))
    (flet ((receipt? (participant subject)
             (gethash subject (cdr (assoc participant receipt-sets :test #'string=)))))
      (or
       ;; REC-03: a tombstone with no receipt in this participant's database.
       (let ((tombstones (koseki-tombstones db)))
         (some (lambda (participant)
                 (some (lambda (tombstone)
                         (destructuring-bind (subject operation) tombstone
                           (unless (receipt? participant subject)
                             (list :purge participant subject operation))))
                       tombstones))
               participants))
       ;; REC-04: a pending operation that records this participant as
       ;; acknowledged, with no receipt for the subject in its database. The
       ;; recorded acknowledgement stays: Koseki is not written.
       ;; JUDGEMENT: REC-03 findings of every participant come before REC-04
       ;; ones; the records give no order between the two.
       (some (lambda (operation)
               (destructuring-bind (id subject state trigger entries) operation
                 (declare (ignore state trigger))
                 (some (lambda (entry)
                         (destructuring-bind (participant status) entry
                           (when (and (eq status :acknowledged)
                                      (member participant participants :test #'string=)
                                      (not (receipt? participant subject)))
                             (list :purge participant subject id))))
                       entries)))
             (koseki-pending-operations db))))))

(defun %next-action (env)
  "What is due now, or NIL. Every REC-01 and REC-02 finding, in every
participant, comes before any REC-03 or REC-04 purge."
  ;; JUDGEMENT: the decision is read outside the transaction that acts on it.
  ;; Nothing else writes while reconciliation runs (ADR 0007: it runs before
  ;; any worker claims or service starts), and the Koseki operations check
  ;; their own guards inside their transaction.
  (let ((participants (reconciled-participants env)))
    (with-db (db (koseki-path env))
      (or (%first-receipt-finding env db participants)
          (%first-purge-finding env db participants)))))

;;; Doing it.

(defun %apply-action! (env action)
  "One transaction on one database. A result that would leave the same finding
due at the next call is a stall: signalled, never looped on."
  (let ((result
          (ecase (first action)
            (:readmit
             ;; KAC-11: a new ID; the snapshot is the full participant set of
             ;; the running build.
             (with-db (db (koseki-path env))
               (koseki-readmit! db (second action) (next-operation-id! env) (env-build env))))
            (:tombstone
             ;; KAC-12 from REC-02: the receipt's operation ID.
             (with-db (db (koseki-path env))
               (koseki-record-tombstone! db (second action) (third action))))
            (:purge
             (destructuring-bind (participant subject operation) (rest action)
               (port-purge env participant subject operation))))))
    (unless (member result '(:readmitted :recorded :purged :already-purged))
      (error 'reconciliation-stalled :action action :result result))
    result))

(defun reconcile-step! (env)
  "Do the one thing that is due and return :MORE, or do nothing and return
:DONE. ADR 0012 steps 1 and 2; REC-01 to REC-04."
  (let ((action (%next-action env)))
    (cond ((null action) :done)
          (t (%apply-action! env action)
             :more))))

(defun reconcile! (env)
  "The full pass: steps until there is nothing left. Returns :DONE."
  (nlet next ()
    (ecase (reconcile-step! env)
      (:more (next))
      (:done :done))))

;;; REC-05 and the operator command.

(defun unknown-subject-counts (env)
  "REC-05: for each reconciled participant, how many of the subjects it holds
data for Koseki does not know. Writes nothing."
  ;; JUDGEMENT: this function does not reconcile first; the application calls
  ;; it after the pass (ADR 0012), and REC-05 "runs last".
  (with-db (db (koseki-path env))
    (mapcar (lambda (participant)
              (list participant
                    (length (koseki-unknown-subjects db (port-data-subjects env participant)))))
            (reconciled-participants env))))

(defun purge-unknown-subjects! (env)
  "ADR 0012, \"Limits after restoring Koseki\": the full pass, then a tombstone
with a new operation ID for each unknown subject and every reconciled
participant's purge of it. Returns ((participant count) ...)."
  (reconcile! env)
  (let* ((participants (reconciled-participants env))
         (held (mapcar (lambda (participant)
                         (cons participant (port-data-subjects env participant)))
                       participants))
         ;; JUDGEMENT: the records say "for each subject that operation
         ;; returns". Here the subjects of all participants are joined, each
         ;; once, in ascending order, so one subject gets one operation ID.
         (candidates (sort (remove-duplicates (reduce #'append (mapcar #'cdr held))
                                              :test #'string=)
                           #'string<))
         (unknown (with-db (db (koseki-path env))
                    (koseki-unknown-subjects db candidates)))
         (unknown-set (make-hash-table :test 'equal)))
    (dolist (subject unknown)
      (setf (gethash subject unknown-set) t))
    (dolist (subject unknown)
      (let ((operation (next-operation-id! env)))
        (let ((result (with-db (db (koseki-path env))
                        (koseki-record-tombstone! db subject operation))))
          (unless (eq result :recorded)
            (error 'reconciliation-stalled :action (list :tombstone subject operation)
                                           :result result)))
        ;; JUDGEMENT: every reconciled participant is called, also one that
        ;; holds no data for the subject (it then only gets the receipt: the
        ;; fence), because the record says "every participant's purge".
        (dolist (participant participants)
          (%apply-action! env (list :purge participant subject operation)))))
    ;; JUDGEMENT: the count per participant is the number of purged subjects
    ;; whose data that participant held, not the number of purge calls.
    (mapcar (lambda (entry)
              (list (car entry)
                    (count-if (lambda (subject) (gethash subject unknown-set)) (cdr entry))))
            held)))

;;; Examples.

(defmacro with-k ((db) &body body)
  `(with-db (,db (koseki-path env)) ,@body))

(defmacro with-p ((db participant) &body body)
  `(with-db (,db (participant-path env ,participant)) ,@body))

(defun %world! (env &key (participants '("archives" "reader")))
  "Koseki's file and one file per participant of PARTICIPANTS."
  (koseki-create-file! env)
  (dolist (participant participants)
    (participant-create-file! env participant)))

(defun %data! (env participant subject)
  (with-p (db participant)
    (expect (eq (participant-write! db subject "row") :written))))

(defun %receipt! (env participant subject operation)
  "SUBJECT had data in PARTICIPANT and was purged there with OPERATION."
  (%data! env participant subject)
  (with-p (db participant)
    (participant-purge! db subject operation)))

(defun %provision! (env subject)
  (with-k (db) (koseki-provision! db subject)))

(defun %delete-fully! (env subject participants)
  "Admit the deletion of SUBJECT, acknowledge PARTICIPANTS without data and
finalize it: a tombstone, and no receipt anywhere. Returns the operation ID."
  (with-k (db)
    (let ((operation (admit-new! env db subject participants)))
      (dolist (participant participants)
        (koseki-record-result! db operation participant :acknowledged-no-data))
      ;; Finalized under a build of exactly PARTICIPANTS: a participant the
      ;; build contains and the snapshot lacks would have to acknowledge first.
      (expect (eq (koseki-finalize! db operation participants) :completed))
      operation)))

(defun %krows (env table)
  (with-k (db)
    (rows db (ecase (intern (string-upcase table) :keyword)
               (:accounts "select subject, state from accounts order by subject")
               (:operations "select id, subject, state, trigger from operations order by id")
               (:operation_participants
                "select operation, participant, status from operation_participants
                 order by operation, participant")
               (:tombstones "select subject, operation from tombstones order by subject")))))

(defun %prows (env participant table)
  (with-p (db participant)
    (rows db (ecase (intern (string-upcase table) :keyword)
               (:data "select subject, payload from data order by subject, payload")
               (:receipts "select subject, operation from receipts order by subject")))))

(defun %snapshot (env)
  "Every table of the three files, :ABSENT for a missing file."
  (list (table-content (koseki-path env)
                       '("accounts" "operations" "operation_participants" "tombstones"))
        (table-content (participant-path env "archives") '("data" "receipts"))
        (table-content (participant-path env "reader") '("data" "receipts"))))

(defun %steps-until-done (env)
  "How many :MORE steps run before :DONE, and the snapshots after each."
  (nlet next ((count 0) (snapshots '()))
    (ecase (reconcile-step! env)
      (:more (next (1+ count) (cons (%snapshot env) snapshots)))
      (:done (values count (nreverse snapshots))))))

(define-example "reconcile" "REC-01" "a receipt of an active subject re-admits the deletion with a new operation"
  (%world! env)
  (%provision! env "a")
  (%receipt! env "archives" "a" "op-0900")
  (expect (equal (%krows env "accounts") '(("a" "active"))))
  (expect (null (%krows env "operations")))
  (expect (eq (reconcile-step! env) :more))
  (expect (equal (%krows env "accounts") '(("a" "deletion-pending"))))
  (expect (equal (%krows env "operations") '(("op-0001" "a" "pending" "reconciliation"))))
  (expect (equal (%krows env "operation_participants")
                 '(("op-0001" "archives" "unacknowledged")
                   ("op-0001" "reader" "unacknowledged"))))
  (expect (null (%krows env "tombstones")))
  (expect (equal (%prows env "archives" "receipts") '(("a" "op-0900"))))
  (expect (null (%prows env "reader" "receipts")))
  (expect (eq (reconcile-step! env) :done)))

(define-example "reconcile" "REC-01" "a disabled account is re-admitted too"
  (%world! env)
  (%provision! env "a")
  (with-k (db) (expect (eq (koseki-disable! db "a") :disabled)))
  (%receipt! env "reader" "a" "op-0900")
  (expect (equal (%krows env "accounts") '(("a" "disabled"))))
  (expect (eq (reconcile-step! env) :more))
  (expect (equal (%krows env "accounts") '(("a" "deletion-pending"))))
  (expect (equal (%krows env "operations") '(("op-0001" "a" "pending" "reconciliation"))))
  (expect (eq (reconcile-step! env) :done)))

(define-example "reconcile" "KAC-11" "receipts of one subject in two participants give one operation"
  (%world! env)
  (%provision! env "a")
  (%receipt! env "archives" "a" "op-0900")
  (%receipt! env "reader" "a" "op-0901")
  (expect (eq (reconcile! env) :done))
  (expect (equal (%krows env "operations") '(("op-0001" "a" "pending" "reconciliation"))))
  (expect (= (length (%krows env "operation_participants")) 2))
  (expect (equal (%krows env "accounts") '(("a" "deletion-pending"))))
  (expect (equal (%prows env "archives" "receipts") '(("a" "op-0900"))))
  (expect (equal (%prows env "reader" "receipts") '(("a" "op-0901")))))

(define-example "reconcile" "REC-02" "a receipt of a subject Koseki does not know writes a tombstone and its completed operation"
  (%world! env :participants '("archives"))
  (%receipt! env "archives" "a" "op-0900")
  (expect (null (%krows env "tombstones")))
  (expect (null (%krows env "operations")))
  (expect (eq (reconcile-step! env) :more))
  (expect (equal (%krows env "tombstones") '(("a" "op-0900"))))
  (expect (equal (%krows env "operations") '(("op-0900" "a" "completed" "reconciliation"))))
  (expect (null (%krows env "operation_participants")))
  (expect (null (%krows env "accounts")))
  (expect (equal (%prows env "archives" "receipts") '(("a" "op-0900"))))
  (expect (eq (reconcile-step! env) :done)))

(define-example "reconcile" "REC-01/02" "a receipt of a deletion-pending or deleted subject, and an unacknowledged or not-in-build participant, need nothing"
  (%world! env)
  ;; "d": deleted, a receipt in archives.
  (let ((operation (%delete-fully! env "d" '("archives" "reader"))))
    (%receipt! env "archives" "d" operation)
    (%receipt! env "reader" "d" operation))
  ;; "p": deletion-pending; archives acknowledged and holds the receipt,
  ;; reader is not-in-build in the record and holds data of p.
  (%provision! env "p")
  (with-k (db)
    (let ((operation (admit-new! env db "p" '("archives" "reader"))))
      (expect (eq (koseki-record-result! db operation "archives" :acknowledged-no-data)
                  :recorded))
      (expect (eq (koseki-record-result! db operation "reader" :not-in-build) :recorded))
      (%receipt! env "archives" "p" operation)))
  (%data! env "reader" "p")
  ;; "q": deletion-pending with both unacknowledged; data in both.
  (%provision! env "q")
  (with-k (db) (admit-new! env db "q" '("archives" "reader")))
  (%data! env "archives" "q")
  (%data! env "reader" "q")
  (let ((before (%snapshot env)))
    (expect (eq (reconcile-step! env) :done))
    (expect (equal (%snapshot env) before))))

(define-example "reconcile" "REC-03" "a tombstone with no receipt is purged with the tombstone's operation, and Koseki is not changed"
  (%world! env)
  (%provision! env "a")
  (%provision! env "b")
  (let ((operation (%delete-fully! env "a" '("archives" "reader"))))
    (%data! env "archives" "a")
    (%data! env "archives" "b")
    (%data! env "reader" "a")
    (expect (equal (%prows env "archives" "data") '(("a" "row") ("b" "row"))))
    (expect (null (%prows env "archives" "receipts")))
    (let ((koseki-before (table-content (koseki-path env)
                                        '("accounts" "operations" "operation_participants"
                                          "tombstones"))))
      (expect (eq (reconcile-step! env) :more))
      (expect (equal (%prows env "archives" "data") '(("b" "row"))))
      (expect (equal (%prows env "archives" "receipts") (list (list "a" operation))))
      (expect (equal (%prows env "reader" "data") '(("a" "row"))))
      (expect (eq (reconcile-step! env) :more))
      (expect (null (%prows env "reader" "data")))
      (expect (equal (%prows env "reader" "receipts") (list (list "a" operation))))
      (expect (eq (reconcile-step! env) :done))
      (expect (equal (table-content (koseki-path env)
                                    '("accounts" "operations" "operation_participants"
                                      "tombstones"))
                     koseki-before))
      (expect (equal (%prows env "archives" "data") '(("b" "row")))))))

(define-example "reconcile" "REC-04" "an acknowledgement with no receipt is purged with the operation's ID; the acknowledgement stays"
  (%world! env)
  (%provision! env "a")
  (%data! env "archives" "a")
  (%data! env "reader" "a")
  (let ((operation
          (with-k (db)
            (let ((operation (admit-new! env db "a" '("archives" "reader"))))
              (koseki-record-result! db operation "archives" :acknowledged-no-data)
              operation))))
    (let ((koseki-before (table-content (koseki-path env)
                                        '("accounts" "operations" "operation_participants"
                                          "tombstones"))))
      (expect (null (%prows env "archives" "receipts")))
      (expect (eq (reconcile-step! env) :more))
      (expect (null (%prows env "archives" "data")))
      (expect (equal (%prows env "archives" "receipts") (list (list "a" operation))))
      ;; The unacknowledged reader is the worker's: untouched.
      (expect (equal (%prows env "reader" "data") '(("a" "row"))))
      (expect (null (%prows env "reader" "receipts")))
      (expect (eq (reconcile-step! env) :done))
      (expect (equal (table-content (koseki-path env)
                                    '("accounts" "operations" "operation_participants"
                                      "tombstones"))
                     koseki-before))
      (expect (equal (%krows env "operation_participants")
                     (list (list operation "archives" "acknowledged")
                           (list operation "reader" "unacknowledged")))))))

(define-example "reconcile" "REC-02/03" "order: a tombstone written in step 1 is purged from the other participant, with its operation ID, and not before"
  (%world! env)
  (%receipt! env "archives" "a" "op-0900")
  (%data! env "reader" "a")
  (%data! env "reader" "b")
  (expect (eq (reconcile-step! env) :more))
  ;; Step 1 only: the tombstone is written, nothing is purged yet.
  (expect (equal (%krows env "tombstones") '(("a" "op-0900"))))
  (expect (equal (%prows env "reader" "data") '(("a" "row") ("b" "row"))))
  (expect (null (%prows env "reader" "receipts")))
  (expect (eq (reconcile-step! env) :more))
  (expect (equal (%prows env "reader" "data") '(("b" "row"))))
  (expect (equal (%prows env "reader" "receipts") '(("a" "op-0900"))))
  (expect (equal (%prows env "archives" "receipts") '(("a" "op-0900"))))
  (expect (eq (reconcile-step! env) :done)))

(define-example "reconcile" "REC-01/03" "order: a REC-01 finding in a later participant comes before a REC-03 purge in an earlier one"
  (%world! env)
  ;; "t" is deleted and archives still holds its data (REC-03, archives).
  (%provision! env "t")
  (%delete-fully! env "t" '("archives" "reader"))
  (%data! env "archives" "t")
  ;; "x" is active and reader holds a receipt for it (REC-01, reader).
  (%provision! env "x")
  (%receipt! env "reader" "x" "op-0900")
  (expect (eq (reconcile-step! env) :more))
  (expect (equal (%krows env "accounts") '(("x" "deletion-pending"))))
  (expect (equal (%prows env "archives" "data") '(("t" "row"))))
  (expect (null (%prows env "archives" "receipts")))
  (expect (eq (reconcile! env) :done))
  (expect (null (%prows env "archives" "data")))
  (expect (= (length (%prows env "archives" "receipts")) 1)))

(define-example "reconcile" "step" "one step is one transaction: three findings take three steps and no step writes two databases"
  (%world! env :participants '("archives"))
  (%provision! env "x")
  (%receipt! env "archives" "x" "op-0900")          ; REC-01
  (%receipt! env "archives" "y" "op-0901")          ; REC-02
  (%provision! env "t")
  (%delete-fully! env "t" '("archives"))            ; REC-03 for t
  (%data! env "archives" "t")
  (let ((before (%snapshot env)))
    (multiple-value-bind (count snapshots) (%steps-until-done env)
      (expect (= count 3))
      (expect (= (length snapshots) 3))
      (nlet check ((previous before) (remaining snapshots))
        (unless (endp remaining)
          (let ((changed (count nil (mapcar #'equal previous (first remaining)))))
            (expect (= changed 1)))
          (check (first remaining) (rest remaining))))
      (expect (eq (reconcile-step! env) :done)))))

(define-example "reconcile" "idempotence" "after :done another step is :done and changes nothing"
  (%world! env)
  (%provision! env "x")
  (%receipt! env "archives" "x" "op-0900")
  (%receipt! env "reader" "y" "op-0901")
  (%provision! env "t")
  (%delete-fully! env "t" '("archives" "reader"))
  (%data! env "archives" "t")
  (expect (eq (reconcile! env) :done))
  (let ((after (%snapshot env)))
    (expect (eq (reconcile-step! env) :done))
    (expect (eq (reconcile! env) :done))
    (expect (equal (%snapshot env) after))))

(define-example "reconcile" "scope" "a participant outside the build is not touched"
  (%world! env)
  (%provision! env "z")
  (%provision! env "t")
  (%delete-fully! env "t" '("archives" "reader"))
  (%data! env "archives" "t")
  (%data! env "reader" "t")
  (%receipt! env "reader" "z" "op-0900")            ; would be REC-01 if reconciled
  (setf (env-build env) '("archives"))
  (let ((reader-before (table-content (participant-path env "reader") '("data" "receipts"))))
    (expect (eq (reconcile! env) :done))
    (expect (null (%prows env "archives" "data")))
    (expect (equal (%prows env "archives" "receipts") (list (list "t" "op-0001"))))
    (expect (equal (table-content (participant-path env "reader") '("data" "receipts"))
                   reader-before))
    (expect (equal (%krows env "accounts") '(("z" "active"))))))

(define-example "reconcile" "scope" "a participant whose file is absent is skipped and no file is created"
  (%world! env :participants '("archives"))
  (%provision! env "t")
  (%delete-fully! env "t" '("archives"))
  (%data! env "archives" "t")
  (expect (eq (reconcile! env) :done))
  (expect (null (%prows env "archives" "data")))
  (expect (not (probe-file (participant-path env "reader"))))
  (expect (= (length (directory (merge-pathnames "*.*" (env-directory env)))) 2)))

(defun %unknown-world! (env)
  "Known: d (disabled) in archives, p (deletion-pending) in reader, k (active)
in both. Unknown: u1 in both, u2 in archives."
  (%world! env)
  (dolist (subject '("d" "p" "k"))
    (%provision! env subject))
  (with-k (db)
    (koseki-disable! db "d")
    (admit-new! env db "p" '("archives" "reader")))
  (dolist (entry '(("archives" "d") ("archives" "k") ("archives" "u1") ("archives" "u2")
                   ("reader" "p") ("reader" "k") ("reader" "u1")))
    (%data! env (first entry) (second entry))))

(define-example "reconcile" "REC-05" "unknown subjects are counted per participant; a disabled or deletion-pending subject is not unknown; nothing is written"
  (%unknown-world! env)
  (let ((before (%snapshot env)))
    (expect (equal (unknown-subject-counts env) '(("archives" 2) ("reader" 1))))
    (expect (equal (%snapshot env) before))
    (expect (equal (unknown-subject-counts env) '(("archives" 2) ("reader" 1)))))
  ;; A participant without a file is not listed.
  (delete-file (participant-path env "reader"))
  (expect (equal (unknown-subject-counts env) '(("archives" 2)))))

(define-example "reconcile" "purge-unknown" "purge-unknown-subjects! tombstones each unknown subject with a new ID and purges every participant; a second run does nothing"
  (%unknown-world! env)
  (expect (equal (purge-unknown-subjects! env) '(("archives" 2) ("reader" 1))))
  (expect (equal (%krows env "tombstones") '(("u1" "op-0002") ("u2" "op-0003"))))
  (expect (equal (remove-if-not (lambda (row) (string= (fourth row) "reconciliation"))
                                (%krows env "operations"))
                 '(("op-0002" "u1" "completed" "reconciliation")
                   ("op-0003" "u2" "completed" "reconciliation"))))
  (expect (equal (%prows env "archives" "receipts") '(("u1" "op-0002") ("u2" "op-0003"))))
  (expect (equal (%prows env "reader" "receipts") '(("u1" "op-0002") ("u2" "op-0003"))))
  (expect (equal (%prows env "archives" "data") '(("d" "row") ("k" "row"))))
  (expect (equal (%prows env "reader" "data") '(("k" "row") ("p" "row"))))
  (expect (equal (%krows env "accounts")
                 '(("d" "disabled") ("k" "active") ("p" "deletion-pending"))))
  (let ((after (%snapshot env)))
    (expect (equal (purge-unknown-subjects! env) '(("archives" 0) ("reader" 0))))
    (expect (equal (%snapshot env) after))
    (expect (equal (unknown-subject-counts env) '(("archives" 0) ("reader" 0))))))

(define-example "reconcile" "purge-unknown" "the full pass runs first: a receipt's subject gets the receipt's operation ID, not a new one"
  (%world! env)
  (%receipt! env "reader" "r" "op-0900")
  (%data! env "archives" "r")
  (%data! env "archives" "u")
  (expect (equal (purge-unknown-subjects! env) '(("archives" 1) ("reader" 0))))
  (expect (equal (%krows env "tombstones") '(("r" "op-0900") ("u" "op-0001"))))
  (expect (equal (%prows env "archives" "receipts") '(("r" "op-0900") ("u" "op-0001"))))
  (expect (null (%prows env "archives" "data"))))
