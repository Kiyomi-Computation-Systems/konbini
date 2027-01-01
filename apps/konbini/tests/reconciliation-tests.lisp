;;;; The reconciliation of deletions over real files (WP38; ADR 0012, "Tombstone authority and
;;;; reconciliation"; ADR 0007, "Deletion reconciliation at startup"): Koseki and two participants, archives
;;;; and reader, each with a database of its own. The coordinator's part is in coordinator-tests.lisp and
;;;; history-tests.lisp, with fakes. The helpers are prefixed RC-.

(in-package #:konbini.app.tests)

(defvar *rc-directory-name* (spine-directory-name)
  "The one directory of these tests, empty at each call of RC-CALL.")

(alexandria:define-constant +rc-subject+ "0199d0c5-7a10-7c3e-9f10-2b8e6a4d3c01" :test #'string=)
(alexandria:define-constant +rc-other+ "0199d0c5-7a10-7c3e-9f10-2b8e6a4d3c02" :test #'string=)
(alexandria:define-constant +rc-operation+ "0199d0c5-7a10-7c3e-9f10-2b8e6a4d3d01" :test #'string=)

(defun rc-profile (&key (purge #'konbini.service.fake-akaibu:purge-items!)
                     (receipts #'konbini.service.fake-akaibu:item-receipts)
                     (subjects #'konbini.service.fake-akaibu:item-subjects))
  "Koseki and fake-akaibu as `full` composes them, and the same implementation once more as the participant
reader, without a capability. PURGE, RECEIPTS and SUBJECTS are what the reader gives the application."
  (let ((full (konbini.app.full:make-full-profile)))
    (make-profile
     :id :reconciliation-test
     :services
     (list (profile-service full :koseki)
           (profile-service full :fake-akaibu)
           (make-service-spec
            :id :fake-reader :database? t :depends-on '(:koseki)
            :migration-registry #'konbini.service.fake-akaibu:fake-akaibu-registry
            :constructor #'konbini.service.fake-akaibu:make-fake-akaibu
            :deletion-participant "reader"
            :deletion-purge purge :deletion-receipts receipts :deletion-subjects subjects)))))

(defun rc-koseki (directory) (concatenate 'string directory "koseki.db"))
(defun rc-archives (directory) (concatenate 'string directory "akaibu.db"))
(defun rc-reader (directory) (concatenate 'string directory "reader.db"))

(defun rc-pairs (directory)
  "The configuration keys of RC-PROFILE with its databases in DIRECTORY."
  (append (ks-pairs directory)
          (list (cons "fake-akaibu.database.path" (rc-archives directory))
                (cons "fake-reader.database.path" (rc-reader directory)))))

(defun rc-configuration (directory &optional pairs)
  (st-assemble-profile-configuration
   (rc-profile)
   :reader (lambda () (pt-environment (st-allowing-insecure (append pairs (rc-pairs directory)))))
   :resolver #'ctf-secret))

(defun rc-call (function)
  "Call FUNCTION with a directory in which the three databases are migrated and empty."
  (call-with-spine-directory
   (lambda (directory)
     (ctf-migrate! directory "koseki" (konbini.service.koseki:koseki-registry))
     (dolist (name '("akaibu" "reader"))
       (ctf-migrate! directory name (konbini.service.fake-akaibu:fake-akaibu-registry)))
     (funcall function directory))
   *rc-directory-name*))

(defun rc-add-item! (path subject)
  "One item of SUBJECT in the participant's database at PATH."
  (kss-execute! path "INSERT INTO items (id, subject, title, revision, created_at) VALUES (?, ?, 't', 1, 't')"
                (format nil "item of ~A" subject) subject))

(defun rc-purge! (path subject &optional (operation +rc-operation+))
  "The purge of SUBJECT in the participant's database at PATH, with its receipt."
  (pp-with-database path (lambda (connection)
                           (konbini.service.fake-akaibu:purge-items!
                            connection :subject subject :operation operation))))

(defun rc-service (directory)
  "Koseki on the database in DIRECTORY, constructed as for an operator command and not started."
  (let ((profile (rc-profile)))
    (konbini.app::%construct-for-command
     (profile-service profile :koseki) (rc-configuration directory) #'konbini.app::%wall-clock-ms
     (konbini.lib.logging:make-sink :info (constantly 1) (constantly nil)) (participant-identifiers profile))))

(defun rc-pass (directory &key (checkpoint (constantly nil)) (on-repair (constantly nil))
                            (profile (rc-profile)))
  "RECONCILE-DELETIONS! on the databases in DIRECTORY, as an operator command calls it; its values as a list."
  (let* ((spec (profile-service profile :koseki))
         (configuration (rc-configuration directory))
         (service (rc-service directory)))
    (pp-with-database
     (rc-koseki directory)
     (lambda (connection)
       (multiple-value-list
        (konbini.app::reconcile-deletions! spec service connection
                                           :participants (profile-participants profile)
                                           :configuration configuration
                                           :checkpoint checkpoint :on-repair on-repair))))))

(define-test a-tombstone-of-step-1-is-purged-from-the-other-participant-in-the-same-pass
  ;; ADR 0012: "Step 1 finishes for every participant before step 2 starts, so a tombstone written in step 1
  ;; is purged from the other participants in the same pass". Koseki was restored from before the person
  ;; joined, and the reader from before the deletion. WATCHED: Koseki's lists read once
  (rc-call
   (lambda (directory)
     (rc-purge! (rc-archives directory) +rc-subject+)
     (rc-add-item! (rc-reader directory) +rc-subject+)
     (dolist (pass '("the first" "the second"))
       (is equal '(:reconciled (("archives" . 0) ("reader" . 0))) (rc-pass directory) "~A" pass)
       (is equal (list (list +rc-subject+ +rc-operation+))
           (ks-rows (rc-koseki directory) "SELECT subject, operation FROM tombstones") "~A" pass)
       (is equal (list '() (list (cons +rc-subject+ +rc-operation+)))
           (pp-data (rc-reader directory)) "~A" pass)
       (is = 1 (caar (ks-rows (rc-koseki directory) "SELECT count(*) FROM audit_events")) "~A" pass)))))

(define-test data-of-a-subject-that-nobody-knows-is-counted-and-left
  ;; ADR 0012 AC 36; ADR 0007 AC 37. WATCHED: the unknown subjects purged; a participant without any left out
  (rc-call
   (lambda (directory)
     (rc-add-item! (rc-archives directory) +rc-other+)
     (is equal '(:reconciled (("archives" . 1) ("reader" . 0))) (rc-pass directory))
     (is equal (list (list +rc-other+) '()) (pp-data (rc-archives directory))))))

(define-test a-participant-whose-history-is-not-whole-fails-the-pass
  ;; ADR 0012, "Rules"; ADR 0007 AC 40. WATCHED: an :UNAVAILABLE opening skipped as an absent one is
  (rc-call
   (lambda (directory)
     (kss-execute! (rc-reader directory) "DELETE FROM schema_migrations WHERE id = '0003-deletion-receipts'")
     (is equal '(:failed "reader" "database_not_migrated") (rc-pass directory)))))

(define-test what-follows-a-pass-at-a-start-is-called-in-order-and-its-failure-is-one
  ;; the plan of WP38, section 3.2; ADR 0007, "no_active_admin" after the pass.
  ;; WATCHED: the last function called before ON-UNKNOWN; its ERROR let through
  (rc-call
   (lambda (directory)
     (let ((calls '()))
       (flet ((run (after)
                (setf calls '())
                (multiple-value-list
                 (konbini.app::reconcile-at-start!
                  (make-service-spec
                   :id :koseki :required? t :database? t :migration-registry (constantly nil)
                   :constructor (constantly nil)
                   :reconciliation (service-spec-reconciliation (profile-service (rc-profile) :koseki))
                   :after-reconciliation after)
                  :service
                  :participants '() :configuration (rc-configuration directory)
                  :checkpoint (lambda () (push :checkpoint calls))
                  :on-unknown (lambda (counts) (push (list :unknown counts) calls))))))
         (sb-int:encapsulate 'konbini.app::reconcile-deletions! 'rc-pass
                             (lambda (next &rest arguments)
                               (declare (ignore next arguments))
                               (push :pass calls)
                               (values :reconciled '(("archives" . 1)))))
         (unwind-protect
              (progn
                (is equal '(:reconciled) (run (lambda (service connection)
                                                (declare (ignore connection))
                                                (push service calls))))
                (is equal '(:checkpoint :pass (:unknown (("archives" . 1))) :checkpoint :service)
                    (reverse calls))
                (is equal '(:failed nil "reconciliation_error")
                    (run (lambda (service connection)
                           (declare (ignore service connection))
                           (error 'fk-error))))
                (is equal '(:failed nil "database_busy")
                    (run (lambda (service connection)
                           (declare (ignore service connection))
                           (error 'konbini.lib.sqlite:database-busy)))))
           (sb-int:unencapsulate 'konbini.app::reconcile-deletions! 'rc-pass)))))))

;;; Who is deleted, and who never is

(alexandria:define-constant +rc-third+ "0199d0c5-7a10-7c3e-9f10-2b8e6a4d3c03" :test #'string=)
(alexandria:define-constant +rc-other-operation+ "0199d0c5-7a10-7c3e-9f10-2b8e6a4d3d02" :test #'string=)

(defun rc-add-account! (directory subject &optional (state "active"))
  "An account of SUBJECT in STATE, whose login name is SUBJECT, with the permission admin."
  (kss-execute! (rc-koseki directory) "INSERT INTO accounts VALUES (?, ?, 'canary-name', ?, 1, 1, 1)"
                subject subject state)
  (ksx-administrator! (rc-koseki directory) subject))

(defun rc-add-operation! (directory subject operation state &optional tombstone? (status "acknowledged"))
  "A deletion OPERATION of SUBJECT in STATE, completed or blocked, which both participants have in STATUS, and
its tombstone when TOMBSTONE?."
  (let ((path (rc-koseki directory)))
    (kss-execute! path "INSERT INTO deletion_operations (id, subject, requested_by, state, attempts, finalization_failures, process_recoveries, reason, created_at_ms, completed_at_ms) VALUES (?, ?, 'owner', ?, 0, 0, 0, ?, 1, ?)"
                  operation subject state (if tombstone? nil "participant_error") (if tombstone? 1 nil))
    (dolist (participant '("archives" "reader"))
      (kss-execute! path "INSERT INTO deletion_participants VALUES (?, ?, ?, 0, ?)"
                    operation participant status (if (string= "unacknowledged" status) nil 1)))
    (when tombstone?
      (kss-execute! path "INSERT INTO tombstones VALUES (?, ?, 1)" subject operation))))

(defun rc-accounts (directory)
  "(SUBJECT STATE PERMISSIONS) of each account."
  (ks-rows (rc-koseki directory) "SELECT a.subject, a.state, (SELECT count(*) FROM account_permissions p WHERE p.subject = a.subject) FROM accounts a ORDER BY a.subject"))

(defun rc-tombstones (directory)
  (ks-rows (rc-koseki directory) "SELECT subject, operation FROM tombstones ORDER BY subject"))

(defun rc-events (directory)
  "(KIND SUBJECT) of each audit event."
  (ks-rows (rc-koseki directory) "SELECT kind, subject FROM audit_events ORDER BY subject, kind"))

(defun rc-everything (directory)
  "All three databases as far as a pass can change them, without what differs from run to run, the identifier
of a re-admitted deletion and the times."
  (list (rc-accounts directory) (rc-tombstones directory) (rc-events directory)
        (ks-rows (rc-koseki directory) "SELECT subject, state, requested_by FROM deletion_operations ORDER BY subject")
        (pp-data (rc-archives directory)) (pp-data (rc-reader directory))))

(defparameter *rc-clean* '(:reconciled (("archives" . 0) ("reader" . 0))))

(define-test a-koseki-of-an-old-backup-deletes-again-whom-a-receipt-names-and-nobody-else
  ;; KAC-11; ADR 0012, step 1: "if the account is active or disabled, Koseki re-admits the deletion"; ADR 0005,
  ;; restore case 2: "Koseki re-admits the deletion when at least one participant database of the running build
  ;; still holds a receipt for the subject, because a receipt proves the deletion was carried out and deletion
  ;; is irreversible". All three accounts came back; the third person never was deleted.
  ;; WATCHED: the subjects with data taken for subjects with a receipt; the receipts of the archives alone read
  (rc-call
   (lambda (directory)
     (rc-add-account! directory +rc-subject+)
     (rc-add-account! directory +rc-other+ "disabled")
     (rc-add-account! directory +rc-third+)
     (rc-purge! (rc-archives directory) +rc-subject+)
     (rc-purge! (rc-reader directory) +rc-subject+ +rc-other-operation+)
     (rc-purge! (rc-reader directory) +rc-other+)
     (rc-add-item! (rc-archives directory) +rc-third+)
     (is equal *rc-clean* (rc-pass directory))
     (is equal (list (list +rc-subject+ "deletion-pending" 0) (list +rc-other+ "deletion-pending" 0)
                     (list +rc-third+ "active" 1))
         (rc-accounts directory))
     (is equal (list (list "deletion_readmitted" +rc-subject+) (list "deletion_readmitted" +rc-other+))
         (rc-events directory))
     (is equal '() (rc-tombstones directory))
     (is equal (list (list +rc-third+) (list (cons +rc-subject+ +rc-operation+)))
         (pp-data (rc-archives directory)))
     ;; the second pass has nothing to do: neither deletion is acknowledged, so the worker calls everybody
     (let ((before (rc-everything directory)))
       (is equal *rc-clean* (rc-pass directory))
       (is equal before (rc-everything directory))))))

(define-test a-participant-of-an-old-backup-deletes-no-account-and-loses-the-data-that-came-back
  ;; ADR 0012, step 2; ADR 0005, restore case 1: "it purges the subject again and writes the receipt". The
  ;; archives have fewer receipts than Koseki has tombstones. The live person without a receipt keeps
  ;; account and data. WATCHED: the tombstones left out of step 2
  (rc-call
   (lambda (directory)
     (rc-add-account! directory +rc-third+)
     (rc-add-operation! directory +rc-subject+ +rc-operation+ "completed" t)
     (rc-purge! (rc-reader directory) +rc-subject+)
     (dolist (subject (list +rc-subject+ +rc-third+))
       (rc-add-item! (rc-archives directory) subject))
     (is equal *rc-clean* (rc-pass directory))
     (is equal (list (list +rc-third+ "active" 1)) (rc-accounts directory))
     (is equal '() (rc-events directory))
     (is equal (list (list +rc-third+) (list (cons +rc-subject+ +rc-operation+)))
         (pp-data (rc-archives directory))))))

(define-test both-of-an-old-backup-leave-the-account-since-nothing-says-it-was-deleted
  ;; ADR 0012, "Limits after restoring Koseki": "Reconciliation re-admits the deletion only from a receipt ...
  ;; This is a known limit". WATCHED: the subjects with data taken for subjects with a receipt
  (rc-call
   (lambda (directory)
     (rc-add-account! directory +rc-subject+)
     (rc-add-item! (rc-archives directory) +rc-subject+)
     (let ((before (rc-everything directory)))
       (is equal *rc-clean* (rc-pass directory))
       (is equal before (rc-everything directory))))))

(define-test a-receipt-of-another-operation-than-the-tombstone-changes-nothing
  ;; the state model, "Reconciliation": "A receipt whose subject is deletion-pending or deleted in Koseki needs
  ;; no action"; ADR 0012: "The stored receipt may name an earlier deletion operation than the one that is
  ;; asking". The tombstone and each receipt keep their own. WATCHED: the operations compared
  (rc-call
   (lambda (directory)
     (rc-add-operation! directory +rc-subject+ +rc-operation+ "completed" t)
     (rc-purge! (rc-archives directory) +rc-subject+ +rc-other-operation+)
     (rc-purge! (rc-reader directory) +rc-subject+)
     (let ((before (rc-everything directory))
           (calls 0))
       (is equal *rc-clean* (rc-pass directory :checkpoint (lambda () (incf calls))))
       ;; two openings for the receipts and two for the subjects: nobody was even asked to purge
       (is = 4 calls)
       (is equal before (rc-everything directory))))))

(define-test an-acknowledgement-without-a-receipt-is-purged-and-one-not-yet-given-is-the-workers
  ;; REC-04; ADR 0012, step 2: "for every deletion-pending operation that records an acknowledgement of this
  ;; participant while no receipt for the subject exists there". Neither pending person is unknown.
  ;; WATCHED: the unacknowledged one purged; the pending deletions left out of step 2
  (rc-call
   (lambda (directory)
     (rc-add-account! directory +rc-subject+ "deletion-pending")
     (rc-add-account! directory +rc-other+ "deletion-pending")
     (rc-add-operation! directory +rc-subject+ +rc-operation+ "blocked")
     (rc-add-operation! directory +rc-other+ +rc-other-operation+ "blocked" nil "unacknowledged")
     (dolist (subject (list +rc-subject+ +rc-other+))
       (rc-add-item! (rc-archives directory) subject))
     (is equal *rc-clean* (rc-pass directory))
     (is equal (list (list +rc-other+) (list (cons +rc-subject+ +rc-operation+)))
         (pp-data (rc-archives directory)))
     (is equal '() (rc-events directory)))))

;;; A participant that answers what it should not

(define-test a-list-that-is-not-one-of-receipts-deletes-nobody
  ;; A receipt deletes an account, so what is not one is no proof, and it ends the pass before the first
  ;; write: the true receipt of the archives waits too. WATCHED: the list not looked at; the operation not
  ;; looked at
  (rc-call
   (lambda (directory)
     (rc-add-account! directory +rc-subject+)
     (rc-add-account! directory +rc-other+)
     (rc-purge! (rc-archives directory) +rc-other+)
     (let ((before (rc-everything directory)))
       (dolist (answer (list (list +rc-subject+)
                             (list (cons +rc-subject+ nil))
                             (list (cons +rc-subject+ "o1"))
                             (list (list +rc-subject+ +rc-operation+))
                             (list (cons (string-upcase +rc-subject+) +rc-operation+))
                             (cons +rc-subject+ +rc-operation+)
                             :none))
         (is equal '(:failed "reader" "receipt_invalid")
             (rc-pass directory :profile (rc-profile :receipts (constantly answer)))
             "~S" answer))
       (is equal before (rc-everything directory))))))

(define-test a-receipt-with-the-operation-of-another-subject-fails-the-pass-before-it-writes
  ;; An operation deletes one subject, and Koseki's table refuses a second: that was "database_error", which
  ;; named nobody. The other subject of the operation is in a receipt of the same participant, in one of
  ;; another, in a tombstone or in a pending deletion. WATCHED: CLASHING-RECEIPT not asked
  (dolist (row (list (list "reader" (lambda (directory)
                                      (rc-purge! (rc-reader directory) +rc-subject+)
                                      (rc-purge! (rc-reader directory) +rc-other+)))
                     (list "reader" (lambda (directory)
                                      (rc-purge! (rc-archives directory) +rc-other+)
                                      (rc-purge! (rc-reader directory) +rc-subject+)))
                     (list "archives" (lambda (directory)
                                        (rc-add-operation! directory +rc-subject+ +rc-operation+ "completed" t)
                                        (rc-purge! (rc-archives directory) +rc-other+)))
                     (list "archives" (lambda (directory)
                                        (rc-add-account! directory +rc-subject+ "deletion-pending")
                                        (rc-add-operation! directory +rc-subject+ +rc-operation+ "blocked")
                                        (rc-purge! (rc-archives directory) +rc-other+)))))
    (destructuring-bind (participant seed!) row
      (rc-call
       (lambda (directory)
         (funcall seed! directory)
         ;; a good receipt waits too
         (rc-purge! (rc-archives directory) +rc-third+ +rc-other-operation+)
         (let ((before (rc-everything directory)))
           (is equal (list :failed participant "receipt_invalid") (rc-pass directory))
           (is equal before (rc-everything directory))))))))

(define-test one-operation-in-two-receipts-is-no-failure-where-no-tombstone-takes-it
  ;; as before this was looked at: an account that is deleted again gets a new operation, and one subject's
  ;; receipts at two participants name one. WATCHED: the accounts not asked about
  (rc-call
   (lambda (directory)
     (rc-add-account! directory +rc-subject+)
     (rc-add-account! directory +rc-other+)
     (dolist (subject (list +rc-subject+ +rc-other+ +rc-third+))
       (rc-purge! (rc-reader directory) subject))
     (rc-purge! (rc-archives directory) +rc-third+)
     (is equal *rc-clean* (rc-pass directory))
     (is equal (list (list +rc-third+ +rc-operation+)) (rc-tombstones directory))
     (is equal '("deletion-pending" "deletion-pending") (mapcar #'second (rc-accounts directory))))))

(define-test a-purge-that-answers-for-another-subject-or-nothing-fails-the-pass
  ;; "receipt_invalid" is the owner's answer 15A, for the deletion worker. WATCHED: the subject of the receipt
  ;; not compared; any answer taken for a purge
  (rc-call
   (lambda (directory)
     (rc-add-operation! directory +rc-subject+ +rc-operation+ "completed" t)
     (dolist (values (list (list :purged (cons +rc-other+ +rc-operation+))
                           (list :already-purged nil)
                           (list :unavailable "database_busy")
                           (list (cons +rc-subject+ +rc-operation+))
                           '()))
       (is equal '(:failed "reader" "receipt_invalid")
           (rc-pass directory
                    :profile (rc-profile :purge (lambda (connection &key subject operation)
                                                  (declare (ignore connection subject operation))
                                                  (values-list values))))
           "~S" values))
     ;; an earlier operation in the receipt is an answer
     (is equal *rc-clean*
         (rc-pass directory
                  :profile (rc-profile :purge (lambda (connection &key subject operation)
                                                (declare (ignore connection operation))
                                                (values :already-purged
                                                        (cons subject +rc-other-operation+)))))))))

(defun rc-failing-operation (key failing function)
  "Call FUNCTION while the operation KEY of the reconciliation port is FAILING."
  (sb-int:encapsulate 'konbini.app::%reconciliation-operation 'rc-fails
                      (lambda (next spec asked)
                        (if (eq key asked) failing (funcall next spec asked))))
  (unwind-protect (funcall function)
    (sb-int:unencapsulate 'konbini.app::%reconciliation-operation 'rc-fails)))

(define-test an-error-says-whose-it-is-and-never-what-it-says
  ;; ADR 0012: "a read or write fails"; "A failed list-data-subjects read is a reconciliation failure".
  ;; WATCHED: an ERROR let through; that of Koseki laid at the participant's door
  (rc-call
   (lambda (directory)
     (rc-add-operation! directory +rc-subject+ +rc-operation+ "completed" t)
     (flet ((fails (&rest arguments) (declare (ignore arguments)) (error 'fk-error))
            (busy (&rest arguments) (declare (ignore arguments))
              (error 'konbini.lib.sqlite:database-busy)))
       (is equal '(:failed "reader" "reconciliation_error")
           (rc-pass directory :profile (rc-profile :receipts #'fails)))
       (is equal '(:failed "reader" "database_busy")
           (rc-pass directory :profile (rc-profile :purge #'busy)))
       (is equal '(:failed "reader" "database_busy")
           (rc-pass directory :profile (rc-profile :subjects #'busy)))
       (is equal '(:failed "reader" "subjects_invalid")
           (rc-pass directory :profile (rc-profile :subjects (constantly '("hana")))))
       (rc-purge! (rc-archives directory) +rc-other+ +rc-other-operation+)
       (dolist (key '(:list-tombstones :list-pending-deletions :readmit-account-deletion
                      :record-tombstone :unknown-subjects))
         (when (eq :readmit-account-deletion key)
           (rc-add-account! directory +rc-third+)
           (rc-purge! (rc-archives directory) +rc-third+ "0199d0c5-7a10-7c3e-9f10-2b8e6a4d3d03"))
         (rc-failing-operation key #'busy
                               (lambda ()
                                 (is equal '(:failed nil "database_busy") (rc-pass directory) "~A" key))))
       ;; what was done stayed, and the next pass does the rest
       (is equal *rc-clean* (rc-pass directory))
       ;; nothing is left for step 1, so this is the question of step 4, in the name of a participant's subjects
       (rc-failing-operation :unknown-subjects #'busy
                             (lambda () (is equal '(:failed nil "database_busy") (rc-pass directory))))
       (is equal (list (list +rc-subject+ +rc-operation+) (list +rc-other+ +rc-other-operation+))
           (rc-tombstones directory))))))

;;; A record of the accounts that no participant is to be handed

(defun rc-mend-operation! (directory subject)
  "Replace the planted deletion of SUBJECT, its tombstone included, by one of +RC-OPERATION+."
  (dolist (table '("tombstones" "deletion_participants" "deletion_operations"))
    (kss-execute! (rc-koseki directory) (format nil "DELETE FROM ~A" table)))
  (rc-add-operation! directory subject +rc-operation+ "completed" t))

(define-test a-malformed-record-of-the-accounts-fails-the-pass-before-it-writes
  ;; A participant that is handed one commits a receipt that no later pass takes. A tombstone, and a pending
  ;; deletion that a participant acknowledged. WATCHED: the accounts' lists checked after the purge
  (dolist (seed! (list (lambda (directory)
                         (rc-add-operation! directory +rc-subject+ "op-7" "completed" t))
                       (lambda (directory)
                         (rc-add-operation! directory "hana" +rc-operation+ "completed" t))
                       (lambda (directory)
                         (rc-add-account! directory +rc-subject+ "deletion-pending")
                         (rc-add-operation! directory +rc-subject+ "op-7" "blocked"))))
    (rc-call
     (lambda (directory)
       (funcall seed! directory)
       (rc-add-item! (rc-archives directory) +rc-subject+)
       (let ((before (rc-everything directory)))
         (is equal '(:failed nil "record_invalid") (rc-pass directory))
         (is equal before (rc-everything directory)))))))

(define-test a-start-over-a-malformed-record-of-the-accounts-writes-nothing-and-names-them
  ;; WATCHED: the accounts' lists checked after the purge
  (rc-call
   (lambda (directory)
     (rc-add-item! (rc-archives directory) +rc-subject+)
     (rc-add-operation! directory +rc-subject+ "op-7" "completed" t)
     (flet ((participants ()
              (mapcar #'konbini.lib.sqlite:file-sha-256
                      (list (rc-archives directory) (rc-reader directory)))))
       (let ((files (participants))
             (rows (rc-everything directory)))
         (multiple-value-bind (state failures events) (rc-start directory)
           (false (eq :running state))
           (true (search "deletion_reconciliation_failed" (prin1-to-string failures)))
           (let ((refused (find "startup_refused" events :key #'second :test #'string=)))
             (is equal '("koseki" nil "record_invalid")
                 (mapcar (lambda (name) (second (member name refused :test #'equal)))
                         '("component" "participant" "detail")))))
         (is equal files (participants))
         (is equal rows (rc-everything directory))))
     (rc-mend-operation! directory +rc-subject+)
     (is eq :running (rc-start directory))
     (is equal '() (first (pp-data (rc-archives directory)))))))

;;; A participant without a file

(define-test a-participant-without-a-file-is-skipped-and-no-file-is-made
  ;; ADR 0012 AC 39: "nothing is opened or created"; ADR 0007 AC 41. WATCHED: an absent one a failure
  (rc-call
   (lambda (directory)
     (rc-purge! (rc-archives directory) +rc-subject+)
     (dolist (suffix '("" "-wal" "-shm"))
       (uiop:delete-file-if-exists (concatenate 'string (rc-reader directory) suffix)))
     (is equal '(:reconciled (("archives" . 0))) (rc-pass directory))
     (is equal (list (list +rc-subject+ +rc-operation+)) (rc-tombstones directory))
     (false (probe-file (rc-reader directory))))))

(define-test purges-of-nobody-open-nothing-and-an-absent-file-is-no-failure
  ;; the contract of PURGE-SUBJECTS!, which the command purge-unknown-subjects shares.
  ;; WATCHED: an opening for no purge; :ABSENT answered as a failure; one :ALREADY-PURGED told as a repair
  (rc-call
   (lambda (directory)
     (let* ((spec (profile-service (rc-profile) :fake-reader))
            (configuration (rc-configuration directory))
            (calls 0)
            (told 0))
       (flet ((purge (purges)
                (setf calls 0 told 0)
                (multiple-value-list
                 (konbini.app::purge-subjects! spec purges :configuration configuration
                                                           :checkpoint (lambda () (incf calls))
                                                           :on-repair (lambda (&rest repair)
                                                                        (declare (ignore repair))
                                                                        (incf told))))))
         (is equal '(:purged) (purge '()))
         (is = 0 calls)
         (is equal '(:purged) (purge (list (cons +rc-subject+ +rc-operation+)
                                           (cons +rc-other+ +rc-other-operation+))))
         (is equal '(3 2) (list calls told))
         (is equal '(:purged) (purge (list (cons +rc-subject+ +rc-other-operation+))))
         (is equal '(2 0) (list calls told))
         (is equal (list '() (list (cons +rc-subject+ +rc-operation+)
                                   (cons +rc-other+ +rc-other-operation+)))
             (pp-data (rc-reader directory)))
         (dolist (suffix '("" "-wal" "-shm"))
           (uiop:delete-file-if-exists (concatenate 'string (rc-reader directory) suffix)))
         (is equal '(:purged) (purge '()))
         (is equal '(:absent) (purge (list (cons +rc-subject+ +rc-operation+))))
         (false (probe-file (rc-reader directory))))))))

(define-test the-unknown-subjects-are-listed-for-each-participant-that-has-a-file
  ;; the contract of LIST-UNKNOWN-SUBJECTS, which purge-unknown-subjects calls with every participant.
  ;; WATCHED: a participant without a file listed with nobody; every subject with data listed
  (rc-call
   (lambda (directory)
     (rc-add-account! directory +rc-subject+)
     (dolist (subject (list +rc-third+ +rc-subject+ +rc-other+))
       (rc-add-item! (rc-reader directory) subject))
     (let ((profile (rc-profile)))
       (flet ((unknown ()
                (pp-with-database
                 (rc-koseki directory)
                 (lambda (connection)
                   (multiple-value-list
                    (konbini.app::list-unknown-subjects
                     (profile-service profile :koseki) (rc-service directory) connection
                     :participants (profile-participants profile)
                     :configuration (rc-configuration directory)))))))
         (is equal (list :listed (list (list "archives") (list "reader" +rc-other+ +rc-third+)))
             (unknown))
         (dolist (suffix '("" "-wal" "-shm"))
           (uiop:delete-file-if-exists (concatenate 'string (rc-archives directory) suffix)))
         (is equal (list :listed (list (list "reader" +rc-other+ +rc-third+))) (unknown))
         (false (probe-file (rc-archives directory))))))))

(define-test data-of-an-account-in-any-state-is-not-unknown
  ;; the verification plan: "REC-05 does not count it". WATCHED: every subject with data counted
  (rc-call
   (lambda (directory)
     (rc-add-account! directory +rc-subject+ "disabled")
     (rc-add-account! directory +rc-other+ "deletion-pending")
     (rc-add-operation! directory +rc-other+ +rc-operation+ "blocked" nil "unacknowledged")
     (dolist (subject (list +rc-subject+ +rc-other+ +rc-third+))
       (rc-add-item! (rc-reader directory) subject))
     (is equal '(:reconciled (("archives" . 0) ("reader" . 1))) (rc-pass directory))
     (is equal (list +rc-subject+ +rc-other+ +rc-third+) (first (pp-data (rc-reader directory)))))))

;;; A pass that is cut off

(defun rc-disagree! (directory)
  "One of each disagreement: an account with a receipt, a receipt that nobody knows, a tombstone without a
receipt at either participant, an acknowledgement without one, and data of nobody."
  (let ((fourth "0199d0c5-7a10-7c3e-9f10-2b8e6a4d3c04")
        (fifth "0199d0c5-7a10-7c3e-9f10-2b8e6a4d3c05")
        (third-operation "0199d0c5-7a10-7c3e-9f10-2b8e6a4d3d03")
        (fourth-operation "0199d0c5-7a10-7c3e-9f10-2b8e6a4d3d04"))
    (rc-add-account! directory +rc-subject+)
    (rc-purge! (rc-archives directory) +rc-subject+)
    (rc-purge! (rc-reader directory) +rc-other+ +rc-other-operation+)
    (rc-add-operation! directory +rc-third+ third-operation "completed" t)
    (rc-add-account! directory fourth "deletion-pending")
    (rc-add-operation! directory fourth fourth-operation "blocked")
    (dolist (subject (list +rc-other+ +rc-third+ fourth fifth))
      (rc-add-item! (rc-archives directory) subject))
    (rc-add-item! (rc-reader directory) +rc-third+)))

(defun rc-cut-off (directory count)
  "A pass that its checkpoint leaves, by a throw, at call COUNT: :CUT, or its values."
  (let ((calls 0))
    (catch 'rc-cut
      (rc-pass directory :checkpoint (lambda ()
                                       (when (= count (incf calls))
                                         (throw 'rc-cut :cut)))))))

(define-test a-pass-that-is-cut-off-anywhere-is-finished-by-the-next
  ;; ADR 0007: "an aborted or failed run leaves every subject either purged with a receipt or untouched, and
  ;; the next start repeats the rest". The checkpoint stands before each opening and each subject, so the cuts
  ;; stand between any two repairs. The end is that of a pass that nobody cut: no second tombstone, operation
  ;; or event. WATCHED: no checkpoint before a purge; none before a repair of step 1
  (let ((whole nil)
        (cuts 0))
    (rc-call (lambda (directory)
               (rc-disagree! directory)
               (is equal '(:reconciled (("archives" . 1) ("reader" . 0))) (rc-pass directory))
               (setf whole (rc-everything directory))))
    (serapeum:nlet next ((count 1))
      (when (eq :cut (rc-call
                      (lambda (directory)
                        (rc-disagree! directory)
                        (let ((outcome (rc-cut-off directory count)))
                          (is equal '(:reconciled (("archives" . 1) ("reader" . 0))) (rc-pass directory)
                              "after cut ~D" count)
                          (is equal whole (rc-everything directory) "after cut ~D" count)
                          (if (eq :cut outcome) :cut :whole)))))
        (setf cuts count)
        (next (1+ count))))
    ;; two lists of receipts; two subjects of step 1; the openings of the purges with three subjects and two
    ;; of them; two lists of subjects
    (is = 13 cuts)))

(define-test a-crash-right-after-each-repair-loses-none-and-repeats-none
  ;; The process dies after the commit and before anything else is done: here a throw out of ON-REPAIR, which
  ;; is told right after the commit. WATCHED: ON-REPAIR told before the repair
  (rc-call
   (lambda (directory)
     (rc-disagree! directory)
     (let ((told '()))
       (serapeum:nlet next ((left 20))
         (when (and (plusp left)
                    (eq :died (catch 'rc-died
                                (rc-pass directory :on-repair (lambda (&rest repair)
                                                                (push repair told)
                                                                (throw 'rc-died :died))))))
           (next (1- left))))
       ;; one repair for each start, each of them once
       (is = 7 (length told))
       (is = 7 (length (remove-duplicates told :test #'equal)))
       (is equal '(("deletion_readmitted" 1) ("tombstone_recorded" 1))
           (ks-rows (rc-koseki directory) "SELECT kind, count(*) FROM audit_events GROUP BY kind ORDER BY kind"))
       (is = 2 (length (rc-tombstones directory)))
       (is = 4 (caar (ks-rows (rc-koseki directory) "SELECT count(*) FROM deletion_operations")))))))

(define-test each-repair-is-told-once-with-identifiers-of-operations-alone
  ;; Nothing that is told holds a subject (ADR 0012 on the warning: "no subject ID") or a name.
  ;; WATCHED: the subject told; the purges not told
  (rc-call
   (lambda (directory)
     (rc-disagree! directory)
     (let ((told '()))
       (rc-pass directory :on-repair (lambda (&rest repair) (push repair told)))
       (is equal (list (list :readmitted nil +rc-operation+)
                       (list :tombstone-recorded nil +rc-other-operation+)
                       (list :purged "archives" +rc-other-operation+)
                       (list :purged "archives" "0199d0c5-7a10-7c3e-9f10-2b8e6a4d3d03")
                       (list :purged "archives" "0199d0c5-7a10-7c3e-9f10-2b8e6a4d3d04")
                       (list :purged "reader" "0199d0c5-7a10-7c3e-9f10-2b8e6a4d3d03")
                       (list :purged "reader" "0199d0c5-7a10-7c3e-9f10-2b8e6a4d3d04"))
           (reverse told))
       (false (search "2b8e6a4d3c" (prin1-to-string told)))
       (false (search "canary" (prin1-to-string told)))
       (setf told '())
       (rc-pass directory :on-repair (lambda (&rest repair) (push repair told)))
       (is equal '() told)))))

(define-test a-start-sums-the-repairs-up-once
  ;; WATCHED: the summary of a pass that repaired nothing; none of one that failed
  (rc-call
   (lambda (directory)
     (let ((sums '())
           (repairs 0))
       (flet ((run (profile)
                (setf sums '() repairs 0)
                (multiple-value-list
                 (konbini.app::reconcile-at-start!
                  (profile-service profile :koseki)
                  (rc-service directory)
                  :participants (profile-participants profile)
                  :configuration (rc-configuration directory)
                  :checkpoint (constantly nil) :on-unknown (constantly nil)
                  :on-repair (lambda (&rest repair) (declare (ignore repair)) (incf repairs))
                  :on-summary (lambda (&rest counts) (push counts sums))))))
         (is equal '(:reconciled) (run (rc-profile)))
         (is equal '() sums)
         (rc-disagree! directory)
         (is equal '(:failed "reader" "database_busy")
             (run (rc-profile :purge (lambda (&rest arguments)
                                       (declare (ignore arguments))
                                       (error 'konbini.lib.sqlite:database-busy)))))
         (is equal '((1 1 3)) sums)
         (is = 5 repairs)
         (is equal '(:reconciled) (run (rc-profile)))
         (is equal '((0 0 2)) sums))))))

;;; The start of an application over the three databases

(defun rc-start (directory &optional pairs)
  "Start an application of RC-PROFILE on the databases in DIRECTORY, with the configuration PAIRS besides,
which binds nothing, and stop it: the state that the start reached, the failures of the report and the
events, in order. The start makes one real hash."
  ;; a worker reports from its own thread
  (let* ((events (list '()))
         (application (make-application (rc-profile) (rc-configuration directory pairs)
                                        :on-event (lambda (level code &rest fields)
                                                    (sb-ext:atomic-push (list* level code fields)
                                                                        (car events)))
                                        :listen-function (fk-null-listen-function)))
         (state (start-application! application)))
    (stop-application! application)
    (values state (final-report-failures (application-final-report application))
            (reverse (car events)))))

(define-test a-start-logs-each-repair-once-and-their-numbers-once
  ;; The operator has to see that a start deleted an account again. WATCHED: the callbacks not passed; the
  ;; participant left out
  (flet ((told (events)
           (remove-if-not (lambda (event)
                            (member (second event) '("deletion_repaired" "deletions_reconciled") :test #'string=))
                          events))
         (repaired (action operation &rest more)
           (list* :info "deletion_repaired" "action" action "operation_id" operation more)))
    (rc-call
     (lambda (directory)
       (rc-disagree! directory)
       (multiple-value-bind (state failures events) (rc-start directory)
         (is eq :running state)
         (is equal '() failures)
         (is equal (list (repaired "readmitted" +rc-operation+)
                         (repaired "tombstone_recorded" +rc-other-operation+)
                         (repaired "purged" +rc-other-operation+ "participant" "archives")
                         (repaired "purged" "0199d0c5-7a10-7c3e-9f10-2b8e6a4d3d03" "participant" "archives")
                         (repaired "purged" "0199d0c5-7a10-7c3e-9f10-2b8e6a4d3d04" "participant" "archives")
                         (repaired "purged" "0199d0c5-7a10-7c3e-9f10-2b8e6a4d3d03" "participant" "reader")
                         (repaired "purged" "0199d0c5-7a10-7c3e-9f10-2b8e6a4d3d04" "participant" "reader")
                         '(:info "deletions_reconciled" "readmitted" 1 "tombstones_recorded" 1 "purged" 5))
             (told events))
         ;; no subject and no name, in any event of the start
         (false (search "2b8e6a4d3c" (prin1-to-string events)))
         (false (search "canary" (prin1-to-string events))))
       ;; nothing is left to repair
       (is equal '() (told (nth-value 2 (rc-start directory))))))))

(define-test a-start-asks-for-the-administrators-when-the-pass-is-over
  ;; ADR 0007 and ADR 0014, AC 18: one event, and the start goes on. Koseki's own start does not ask any more.
  ;; WATCHED: :AFTER-RECONCILIATION left out of the profile
  (rc-call
   (lambda (directory)
     (kss-execute! (rc-koseki directory) "INSERT INTO accounts VALUES (?, 'hana', 'Hana', 'active', 1, 1, 1)"
                   +ks-subject+)
     (multiple-value-bind (state failures events) (rc-start directory)
       (is eq :running state)
       (is equal '() failures)
       (is equal '((:warn "no_active_admin" "service" "koseki"))
           (remove "no_active_admin" events :key #'second :test-not #'string=))))))

(define-test a-start-over-an-old-backup-deletes-the-administrator-again-before-anything-works
  ;; KAC-11 and ADR 0007: "A second read-only check follows ... The check comes after reconciliation so that a
  ;; deletion re-admitted in step 1 of the same start is seen", and "claims no work while reconciliation runs".
  ;; The one administrator came back with Koseki's backup. WATCHED: the last function called before the pass;
  ;; the gate open from the beginning
  (rc-call
   (lambda (directory)
     (rc-add-account! directory +rc-subject+)
     (kss-execute! (rc-koseki directory)
                   "INSERT INTO password_credentials (subject, phc, version) VALUES (?, 'x', 1)" +rc-subject+)
     (rc-purge! (rc-archives directory) +rc-subject+)
     (let ((gate nil)
           (seen nil))
       (sb-int:encapsulate 'konbini.app::%claim-gate 'rc-gate
                           (lambda (next application) (setf gate (funcall next application))))
       (sb-int:encapsulate 'konbini.app::reconcile-deletions! 'rc-gate
                           (lambda (next &rest arguments)
                             (multiple-value-prog1 (apply next arguments)
                               (setf seen (list (funcall gate) (rc-accounts directory)
                                                (ks-rows (rc-koseki directory)
                                                         "SELECT state, attempts FROM deletion_operations"))))))
       (multiple-value-bind (state failures events)
           (unwind-protect (rc-start directory)
             (sb-int:unencapsulate 'konbini.app::reconcile-deletions! 'rc-gate)
             (sb-int:unencapsulate 'konbini.app::%claim-gate 'rc-gate))
         (is eq :running state)
         (is equal '() failures)
         (is equal (list nil (list (list +rc-subject+ "deletion-pending" 0)) '(("pending" 0))) seen)
         (is = 1 (count "no_active_admin" events :key #'second :test #'string=)))))))

(define-test a-start-whose-participant-cannot-be-read-goes-no-further-and-the-next-is-whole
  ;; ADR 0012: "the application start fails with the safe reason deletion_reconciliation_failed and no
  ;; participant service starts"; ADR 0007 AC 40. The reader is disabled, so nothing looks at its file before. WATCHED: an :UNAVAILABLE opening skipped; a participant's failure laid at Koseki
  (rc-call
   (lambda (directory)
     (rc-purge! (rc-archives directory) +rc-subject+)
     (let ((row (first (ks-rows (rc-reader directory) "SELECT * FROM schema_migrations WHERE id = '0003-deletion-receipts'"))))
       (kss-execute! (rc-reader directory) "DELETE FROM schema_migrations WHERE id = '0003-deletion-receipts'")
       (multiple-value-bind (state failures events)
           (rc-start directory '(("application.service.fake-reader.enabled" . "false")))
         (false (eq :running state))
         (true (search "deletion_reconciliation_failed" (prin1-to-string failures)))
         (let ((refused (find "startup_refused" events :key #'second :test #'string=)))
           (is equal '("fake-reader" "reader" "database_not_migrated")
               (mapcar (lambda (name) (second (member name refused :test #'equal)))
                       '("component" "participant" "detail")))))
       (is equal '() (rc-tombstones directory))
       (pp-with-database (rc-reader directory)
                         (lambda (connection)
                           (apply #'konbini.lib.sqlite:execute! connection
                                  (format nil "INSERT INTO schema_migrations VALUES (~{~A~^, ~})"
                                          (substitute-if "?" (constantly t) row))
                                  row))))
     (is eq :running (rc-start directory))
     (is equal (list (list +rc-subject+ +rc-operation+)) (rc-tombstones directory)))))
