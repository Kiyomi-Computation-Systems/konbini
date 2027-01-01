(in-package #:konbini.service.koseki.tests)

;;;; Koseki's reconciliation port (WP38; ADR 0012, "Tombstone authority and reconciliation"; KAC-11,
;;;; KAC-12): src/reconciliation.lisp. The helpers are prefixed RECONCILIATION-.

(defun reconciliation-service (path &rest options)
  "A service on PATH, constructed and not started, in a build of +DELETION-BUILD+ at +STORE-NOW+."
  (apply #'service-of (slice-for path) :wall-clock (constantly +store-now+)
                                       :deletion-participants +deletion-build+ options))

(define-test an-account-in-any-state-and-a-tombstone-are-known
  ;; ADR 0012 AC 29: "An account in any state, disabled and deletion-pending included, is an account".
  ;; TO WATCH: state = 'active' in the query; the tombstones not looked at; a subject given twice answered
  ;; twice
  (with-database (path)
    (with-connection (connection path)
      (dolist (row '((1 "hana" "active") (2 "ren" "disabled") (3 "nao" "deletion-pending")))
        (destructuring-bind (number login-name state) row
          (store-account! connection :subject (invariant-uuid number) :login-name login-name
                                     :state state)))
      (deletion-add! connection :subject (invariant-uuid 4) :state "completed" :participants '())
      (execute! connection
                "INSERT INTO tombstones (subject, operation, deleted_at_ms) VALUES (?, ?, 1)"
                (invariant-uuid 4) +deletion-id+)
      (is equal (list (invariant-uuid 5) (invariant-uuid 6))
          (unknown-subjects (reconciliation-service path) connection
                            (mapcar #'invariant-uuid '(6 1 2 3 4 5 6))))
      (is equal '() (unknown-subjects (reconciliation-service path) connection '())))))

(define-test the-pending-deletions-are-listed-with-what-was-acknowledged
  ;; ADR 0012, operation 2. WATCHED: every participant listed, whatever its status; the completed one listed
  (with-database (path)
    (with-connection (connection path)
      (is equal '() (list-pending-deletions (reconciliation-service path) connection))
      (dolist (row '((3 13 "pending") (1 11 "blocked" ("weather" "acknowledged" 0 5)
                                       ("archives" "acknowledged" 0 5) ("reader" "unacknowledged" 2)
                                       ("gone" "not_in_build" 0 5))
                     (2 12 "completed" ("archives" "acknowledged" 0 5))
                     (4 14 "retry" ("archives" "unacknowledged" 1))))
        (destructuring-bind (subject operation state &rest participants) row
          (deletion-add! connection :subject (invariant-uuid subject) :id (invariant-uuid operation)
                                    :state state :participants participants)))
      (is equal (list (list (invariant-uuid 1) (invariant-uuid 11) "archives" "weather")
                      (list (invariant-uuid 3) (invariant-uuid 13))
                      (list (invariant-uuid 4) (invariant-uuid 14)))
          (list-pending-deletions (reconciliation-service path) connection)))))

(define-test a-receipt-of-the-last-administrator-deletes-the-account-again
  ;; KAC-11; ADR 0012, step 1: "The last-administrator guard is not applied". TO WATCH: the guard applied;
  ;; the trigger "administrator"
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection :permissions '("admin") :phc (history-phc 1))
      (let ((service (reconciliation-service path)))
        (is eq :readmitted (readmit-account-deletion! service connection :subject +store-subject+))
        (is eq :already-deleting
            (readmit-account-deletion! service connection :subject +store-subject+))
        (is eq :no-account
            (readmit-account-deletion! service connection :subject +store-other-subject+))
        (is equal '(("reconciliation" "pending"))
            (query-rows connection "SELECT requested_by, state FROM deletion_operations"))
        (is equal '(("deletion_readmitted" nil nil))
            (query-rows connection "SELECT kind, actor, request_id FROM audit_events"))))))

(define-test a-tombstone-for-nobodys-account-has-a-completed-operation-that-can-be-read
  ;; KAC-12; ADR 0012 AC 30; ADR 0014 AC 23. TO WATCH: the operation of the receipt replaced by a new one;
  ;; the tombstone written beside an account
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection :state "disabled")
      (let ((service (reconciliation-service path))
            (subject (invariant-uuid 7)))
        (flet ((record! (subject operation)
                 (multiple-value-list
                  (record-tombstone! service connection :subject subject :operation operation))))
          (is equal (list :recorded +deletion-id+) (record! subject +deletion-id+))
          (is equal (list :already-recorded +deletion-id+) (record! subject (invariant-uuid 8)))
          (is equal '(:has-account nil) (record! +store-subject+ nil))
          (is equal (list +store-now+ +deletion-id+)
              (multiple-value-list (find-tombstone connection subject)))
          (is equal (list "completed" 0 0 0 nil nil nil +store-now+) (deletion-row connection))
          (is equal '(("tombstone_recorded" nil nil))
              (query-rows connection "SELECT kind, actor, request_id FROM audit_events"))
          ;; a receipt whose operation is no UUIDv7 is refused before anything is written, and not shown
          (true (replacement-silent-type-error?
                 (lambda () (record! (invariant-uuid 9) "canary-operation"))))
          (is = 1 (query-value connection "SELECT count(*) FROM tombstones")))))))

(define-test the-tombstones-are-listed-by-subject
  ;; ADR 0012, operation 1. TO WATCH: the order of the rows, by operation
  (with-database (path)
    (with-connection (connection path)
      (dolist (row '((2 11) (1 12)))
        (destructuring-bind (subject operation) (mapcar #'invariant-uuid row)
          (deletion-add! connection :subject subject :id operation :state "completed"
                                    :participants '())
          (execute! connection
                    "INSERT INTO tombstones (subject, operation, deleted_at_ms) VALUES (?, ?, 1)"
                    subject operation)))
      (is equal (list (cons (invariant-uuid 1) (invariant-uuid 12))
                      (cons (invariant-uuid 2) (invariant-uuid 11)))
          (list-tombstones (reconciliation-service path) connection)))))
