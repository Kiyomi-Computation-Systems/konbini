;;;; A toy deletion participant and the application's port to it.
;;;; Source: ADR 0012, "Participants" and "Participant purge, receipt, and
;;;; fence". A participant database holds data rows owned by subjects and at
;;;; most one deletion receipt per subject.
;;;;
;;;; Left out: migrations (so the retryable failures for a pending migration
;;;; or invalid history never occur), storage errors, idempotency records,
;;;; the HTTP edge (the first fence check stands for "directly after
;;;; authentication"), and every cleanup rule beyond "the subject's rows".

(in-package #:deletion-fence)

;;; The participant's own operations. Each takes an open connection to its
;;; database and is one transaction.

(defun participant-create-file! (env participant)
  "The service creates its database file, as a first start does."
  (create-file! (participant-path env participant) *participant-schema*))

(defun participant-receipt (db subject)
  "The receipt for SUBJECT as (subject operation), or NIL."
  (first (rows db "select subject, operation from receipts where subject = ?" subject)))

(defun participant-fenced? (db subject)
  "The first fence check, made directly after authentication."
  (and (participant-receipt db subject) t))

(defun participant-write! (db subject payload)
  "A subject-scoped write by a request or a worker. The transaction checks the
receipt as its first step. Returns :WRITTEN or :SUBJECT-DELETED."
  (with-transaction (db)
    (cond ((participant-receipt db subject) :subject-deleted)
          (t (run! db "insert or ignore into data (subject, payload) values (?, ?)"
                   subject payload)
             :written))))

(defun participant-purge! (db subject operation)
  "Remove SUBJECT's data and write the receipt, in one transaction. Returns
:PURGED or :ALREADY-PURGED, and the stored receipt as (subject operation)."
  (with-transaction (db)
    (let ((stored (participant-receipt db subject)))
      (cond (stored (values :already-purged stored))
            (t (run! db "delete from data where subject = ?" subject)
               (run! db "insert into receipts (subject, operation) values (?, ?)"
                     subject operation)
               (values :purged (list subject operation)))))))

(defun participant-receipts (db)
  "Every receipt as (subject operation), by subject."
  (rows db "select subject, operation from receipts order by subject"))

(defun participant-data-subjects (db)
  "list-data-subjects: every subject that owns a row other than a receipt."
  (mapcar #'first (rows db "select distinct subject from data order by subject")))

;;; The application's port. It looks at the build and the file before it
;;; calls the participant.

(defun port-purge (env participant subject operation)
  "One purge call through the port. Returns one of :PURGED, :ALREADY-PURGED,
:ACKNOWLEDGED-NO-DATA, :NOT-IN-BUILD, and with the first two the receipt as
(subject operation)."
  (let ((path (participant-path env participant)))
    (cond ((not (in-build? env participant)) :not-in-build)
          ((not (probe-file path)) :acknowledged-no-data)
          (t (with-db (db path) (participant-purge! db subject operation))))))

(defun port-receipts (env participant)
  "The receipts of PARTICIPANT's database; NIL when the file is absent."
  (let ((path (participant-path env participant)))
    (when (probe-file path)
      (with-db (db path) (participant-receipts db)))))

(defun port-data-subjects (env participant)
  "list-data-subjects for PARTICIPANT; NIL when the file is absent."
  (let ((path (participant-path env participant)))
    (when (probe-file path)
      (with-db (db path) (participant-data-subjects db)))))

(defun reconciled-participants (env)
  "The participants reconciliation covers: those of the running build whose
database file exists."
  (remove-if-not (lambda (participant) (probe-file (participant-path env participant)))
                 (env-build env)))

;;; Examples.

(define-example "participant" "purged" "a purge removes the subject's rows, keeps others, writes the receipt"
  (participant-create-file! env "archives")
  (with-db (db (participant-path env "archives"))
    (expect (eq (participant-write! db "a" "1") :written))
    (expect (eq (participant-write! db "b" "1") :written))
    (multiple-value-bind (result receipt) (participant-purge! db "a" "op-1")
      (expect (eq result :purged))
      (expect (equal receipt '("a" "op-1"))))
    (expect (equal (participant-data-subjects db) '("b")))
    (expect (equal (participant-receipts db) '(("a" "op-1"))))))

(define-example "participant" "already-purged" "a second purge returns the stored receipt unchanged, also for another operation"
  (participant-create-file! env "archives")
  (with-db (db (participant-path env "archives"))
    (participant-purge! db "a" "op-1")
    (multiple-value-bind (result receipt) (participant-purge! db "a" "op-2")
      (expect (eq result :already-purged))
      (expect (equal receipt '("a" "op-1"))))
    (expect (equal (participant-receipts db) '(("a" "op-1"))))))

(define-example "participant" "fence" "after the receipt both checks refuse, and nothing is written"
  (participant-create-file! env "archives")
  (with-db (db (participant-path env "archives"))
    (expect (not (participant-fenced? db "a")))
    (participant-purge! db "a" "op-1")
    (expect (participant-fenced? db "a"))
    (expect (eq (participant-write! db "a" "2") :subject-deleted))
    (expect (null (participant-data-subjects db)))
    (expect (eq (participant-write! db "b" "1") :written))))

(define-example "participant" "acknowledged-no-data" "an absent file is acknowledged and nothing is created"
  (expect (eq (port-purge env "archives" "a" "op-1") :acknowledged-no-data))
  (expect (not (probe-file (participant-path env "archives"))))
  (expect (null (port-receipts env "archives")))
  (expect (null (reconciled-participants env))))

(define-example "participant" "not-in-build" "a participant outside the build is not called, file or no file"
  (participant-create-file! env "reader")
  (with-db (db (participant-path env "reader")) (participant-write! db "a" "1"))
  (setf (env-build env) '("archives"))
  (expect (eq (port-purge env "reader" "a" "op-1") :not-in-build))
  (expect (equal (port-data-subjects env "reader") '("a")))
  (expect (null (port-receipts env "reader"))))
