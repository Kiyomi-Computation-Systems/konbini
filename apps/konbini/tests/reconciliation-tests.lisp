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

(defun rc-profile ()
  "Koseki and fake-akaibu as `full` composes them, and the same implementation once more as the participant
reader, without a capability."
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
            :deletion-purge #'konbini.service.fake-akaibu:purge-items!
            :deletion-receipts #'konbini.service.fake-akaibu:item-receipts
            :deletion-subjects #'konbini.service.fake-akaibu:item-subjects)))))

(defun rc-koseki (directory) (concatenate 'string directory "koseki.db"))
(defun rc-archives (directory) (concatenate 'string directory "akaibu.db"))
(defun rc-reader (directory) (concatenate 'string directory "reader.db"))

(defun rc-pairs (directory)
  "The configuration keys of RC-PROFILE with its databases in DIRECTORY."
  (append (ks-pairs directory)
          (list (cons "fake-akaibu.database.path" (rc-archives directory))
                (cons "fake-reader.database.path" (rc-reader directory)))))

(defun rc-configuration (directory)
  (st-assemble-profile-configuration
   (rc-profile)
   :reader (lambda () (pt-environment (st-allowing-insecure (rc-pairs directory))))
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

(defun rc-pass (directory &key (checkpoint (constantly nil)))
  "RECONCILE-DELETIONS! on the databases in DIRECTORY, as an operator command calls it; its values as a list."
  (let* ((profile (rc-profile))
         (spec (profile-service profile :koseki))
         (configuration (rc-configuration directory))
         (service (konbini.app::%construct-for-command
                   spec configuration #'konbini.app::%wall-clock-ms
                   (konbini.app::%make-sink (constantly nil) :info)
                   (participant-identifiers profile))))
    (pp-with-database
     (rc-koseki directory)
     (lambda (connection)
       (multiple-value-list
        (konbini.app::reconcile-deletions! spec service connection
                                           :participants (profile-participants profile)
                                           :configuration configuration
                                           :checkpoint checkpoint))))))

(define-test a-tombstone-of-step-1-is-purged-from-the-other-participant-in-the-same-pass
  ;; ADR 0012: "Step 1 finishes for every participant before step 2 starts, so a tombstone written in step 1
  ;; is purged from the other participants in the same pass". Koseki was restored from before the person
  ;; joined, and the reader from before the deletion. TO WATCH: Koseki's lists read once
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
  ;; ADR 0012 AC 36; ADR 0007 AC 37. TO WATCH: the unknown subjects purged; a participant without any left out
  (rc-call
   (lambda (directory)
     (rc-add-item! (rc-archives directory) +rc-other+)
     (is equal '(:reconciled (("archives" . 1) ("reader" . 0))) (rc-pass directory))
     (is equal (list (list +rc-other+) '()) (pp-data (rc-archives directory))))))

(define-test a-participant-whose-history-is-not-whole-fails-the-pass
  ;; ADR 0012, "Rules"; ADR 0007 AC 40. TO WATCH: an :UNAVAILABLE opening skipped as an absent one is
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

;;; The start of an application over the three databases

(defun rc-start (directory)
  "Start an application of RC-PROFILE on the databases in DIRECTORY, which binds nothing, and stop it: the
state that the start reached, the failures of the report and the events, in order. The start makes one real
hash."
  ;; a worker reports from its own thread
  (let* ((events (list '()))
         (application (make-application (rc-profile) (rc-configuration directory)
                                        :on-event (lambda (level code &rest fields)
                                                    (sb-ext:atomic-push (list* level code fields)
                                                                        (car events)))
                                        :listen-function (fk-null-listen-function)))
         (state (start-application! application)))
    (stop-application! application)
    (values state (final-report-failures (application-final-report application))
            (reverse (car events)))))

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
