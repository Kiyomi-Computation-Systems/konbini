(in-package #:konbini.service.koseki.tests)

;;;; Reading deletion operations (WP34): src/deletion-records.lisp.

(define-test an-operation-is-read-with-its-participants-by-either-identifier
  ;; ADR 0014, "Administration API".
  ;; WATCHED: the participants in the order of their rows
  (with-deletion-database (connection)
    (deletion-add! connection :participants '(("reader" "acknowledged" 1 7) "archives"))
    (dolist (operation (list (find-deletion-operation connection +deletion-id+)
                             (find-subject-deletion connection +store-subject+)))
      (is equal +deletion-id+ (deletion-operation-id operation))
      (is eq :owner (deletion-operation-trigger operation))
      (is eq :pending (deletion-operation-state operation))
      (is equal '(("archives" :unacknowledged) ("reader" :acknowledged))
          (mapcar (lambda (participant)
                    (list (deletion-participant-id participant)
                          (deletion-participant-status participant)))
                  (deletion-operation-participants operation))))
    (false (find-deletion-operation connection +store-event-id+))))

(define-test the-limit-of-a-list-counts-operations-and-not-their-participants
  ;; THE DEFECT TO PLANT: the limit outside the join
  (with-deletion-database (connection)
    (deletion-add! connection)
    (deletion-add! connection :id +store-event-id+ :subject +store-other-subject+ :state "completed")
    (is equal (list +deletion-id+ +store-event-id+)
        (mapcar #'deletion-operation-id (list-deletion-operations connection :limit 2)))
    (is equal (list +store-event-id+)
        (mapcar #'deletion-operation-id
                (list-deletion-operations connection :state :completed :limit 2)))))

;;; The helpers are prefixed OPERATION-.

(defun operation-slots (operation)
  "Every slot of OPERATION but its participants, in the order of the table's columns."
  (list (deletion-operation-id operation) (deletion-operation-subject operation)
        (deletion-operation-trigger operation) (deletion-operation-state operation)
        (deletion-operation-attempts operation)
        (deletion-operation-finalization-failures operation)
        (deletion-operation-process-recoveries operation) (deletion-operation-next-due operation)
        (deletion-operation-reason operation) (deletion-operation-lease-token operation)
        (deletion-operation-lease-expires-at operation)
        (deletion-operation-lease-generation operation) (deletion-operation-created-at operation)
        (deletion-operation-completed-at operation)))

(defun operation-participant-slots (operation)
  (mapcar (lambda (participant)
            (list (deletion-participant-id participant) (deletion-participant-status participant)
                  (deletion-participant-failures participant)
                  (deletion-participant-settled-at participant)))
          (deletion-operation-participants operation)))

(define-test every-column-of-an-operation-is-read-into-its-own-slot
  ;; Every number differs, so that no two columns can be exchanged unseen.
  ;; THE DEFECT TO PLANT: the recoveries read as the finalization failures
  (with-deletion-database (connection)
    (deletion-add! connection :trigger "administrator" :state "retry" :attempts 11
                              :finalization-failures 12 :process-recoveries 13 :next-due 14
                              :reason "a_reason" :created-at 15
                              :participants '(("archives" "not_in_build" 16 17)
                                              ("reader" "unacknowledged" 18)))
    (let ((operation (find-deletion-operation connection +deletion-id+)))
      (is equal (list +deletion-id+ +store-subject+ :administrator :retry 11 12 13 14 "a_reason"
                      nil nil nil 15 nil)
          (operation-slots operation))
      (is equal '(("archives" :not-in-build 16 17) ("reader" :unacknowledged 18 nil))
          (operation-participant-slots operation)))
    (deletion-lease! connection :expires-at 19 :generation "generation-7")
    (let ((operation (find-deletion-operation connection +deletion-id+)))
      (is equal (list +deletion-id+ +store-subject+ :administrator :leased 12 12 13 nil nil
                      +deletion-token+ 19 "generation-7" 15 nil)
          (operation-slots operation))
      ;; the token is not shown
      (false (search +deletion-token+ (prin1-to-string operation))))
    (deletion-add! connection :id (invariant-uuid 2) :subject +store-other-subject+
                              :trigger "reconciliation" :state "completed" :created-at 20
                              :completed-at 21 :participants '())
    (let ((operation (find-deletion-operation connection (invariant-uuid 2))))
      (is equal (list (invariant-uuid 2) +store-other-subject+ :reconciliation :completed 0 0 0 nil
                      nil nil nil nil 20 21)
          (operation-slots operation))
      (is equal '() (deletion-operation-participants operation)))))

(define-test the-operation-of-a-subject-is-read-once-its-account-is-gone-and-its-tombstone-too
  ;; ADR 0014, "That identifier can always be read".
  ;; THE DEFECT TO PLANT: the operation joined to its account
  (with-deletion-database (connection)
    (is eq nil (find-subject-deletion connection +store-subject+))
    (is equal '(nil) (multiple-value-list (find-tombstone connection +store-subject+)))
    (deletion-add! connection :state "completed" :completed-at 30)
    (execute! connection "INSERT INTO tombstones (subject, operation, deleted_at_ms) VALUES (?, ?, 31)"
              +store-subject+ +deletion-id+)
    (execute! connection "DELETE FROM accounts")
    (is equal +deletion-id+
        (deletion-operation-id (find-subject-deletion connection +store-subject+)))
    (is eq nil (find-subject-deletion connection +store-other-subject+))
    ;; an identifier of one kind is none of the other
    (is eq nil (find-subject-deletion connection +deletion-id+))
    (is eq nil (find-deletion-operation connection +store-subject+))
    (is equal (list 31 +deletion-id+)
        (multiple-value-list (find-tombstone connection +store-subject+)))
    (is equal '(nil) (multiple-value-list (find-tombstone connection +store-other-subject+)))))

(defun operation-add-many! (connection)
  "Five operations, 1 to 5, whose times say another order: 2 and 4 are blocked, 3 has no participant."
  (dolist (number '(3 1 5 2 4))
    (deletion-add! connection :id (invariant-uuid number) :subject (invariant-uuid (+ 20 number))
                              :state (if (evenp number) "blocked" "pending")
                              :created-at (- 100 number)
                              :participants (if (= 3 number) '() +deletion-build+))))

(defun operation-numbers (connection &rest arguments)
  (mapcar (lambda (operation) (parse-integer (deletion-operation-id operation) :start 24))
          (apply #'list-deletion-operations connection arguments)))

(define-test the-operations-are-listed-newest-first-after-a-position-and-in-a-state
  ;; the owner's answer 1A. WATCHED: the position included; oldest first; an inner join, which loses
  ;; the operation without a participant. THE DEFECTS TO PLANT: ordered by time; the state not asked
  (with-deletion-database (connection)
    (is equal '() (list-deletion-operations connection :limit 1))
    (operation-add-many! connection)
    (flet ((is-listed (expected &rest arguments)
             (is equal expected (apply #'operation-numbers connection arguments) "~S" arguments)))
      (is-listed '(5 4 3 2 1) :limit 9)
      (is-listed '(5 4) :limit 2)
      (is-listed '(3 2) :limit 2 :after (invariant-uuid 4))
      (is-listed '() :limit 2 :after (invariant-uuid 1))
      (is-listed '(4 2) :limit 9 :state :blocked)
      (is-listed '(2) :limit 9 :state :blocked :after (invariant-uuid 4))
      (is-listed '(5 3 1) :limit 9 :state :pending)
      (is-listed '() :limit 9 :state :leased))
    (is equal '(2 2 0 2 2)
        (mapcar (lambda (operation) (length (deletion-operation-participants operation)))
                (list-deletion-operations connection :limit 9)))))

(define-test a-page-of-operations-takes-one-statement
  ;; THE DEFECT TO PLANT: the participants read for each operation
  (with-deletion-database (connection)
    (operation-add-many! connection)
    (let ((statements 0))
      (sb-int:encapsulate 'query-rows 'operation-count
                          (lambda (next &rest arguments)
                            (incf statements)
                            (apply next arguments)))
      (unwind-protect (is = 5 (length (list-deletion-operations connection :limit 9)))
        (sb-int:unencapsulate 'query-rows 'operation-count))
      (is = 1 statements))))

(define-test a-stored-word-that-no-code-knows-is-an-error-that-does-not-show-it
  ;; The CHECKs of the table keep such a word out, so the tables are made again without them.
  ;; THE DEFECT TO PLANT: the word looked up and NIL taken for an answer
  (dolist (words '(("canary" "pending" "unacknowledged") ("owner" "canary" "unacknowledged")
                   ("owner" "pending" "canary")))
    (destructuring-bind (trigger state status) words
      (with-deletion-database (connection)
        (dolist (statement '("DROP TABLE tombstones" "DROP TABLE deletion_participants"
                             "DROP TABLE deletion_operations"
                             "CREATE TABLE deletion_operations (id TEXT, subject TEXT, requested_by TEXT, state TEXT, attempts INTEGER, finalization_failures INTEGER, process_recoveries INTEGER, next_due_ms INTEGER, reason TEXT, lease_token TEXT, lease_expires_at_ms INTEGER, lease_generation TEXT, created_at_ms INTEGER, completed_at_ms INTEGER) STRICT"
                             "CREATE TABLE deletion_participants (operation TEXT, participant TEXT, status TEXT, failures INTEGER, settled_at_ms INTEGER) STRICT"))
          (execute! connection statement))
        (deletion-add! connection :trigger trigger :state state
                                  :participants (list (list "archives" status)))
        (redaction-silent words (lambda () (find-deletion-operation connection +deletion-id+)))
        (redaction-silent words (lambda () (find-subject-deletion connection +store-subject+)))
        (redaction-silent words (lambda () (list-deletion-operations connection :limit 1)))))))

(define-test an-argument-of-a-reading-of-operations-is-refused-and-not-shown
  (with-deletion-database (connection)
    (redaction-each (find-deletion-operation connection m) (find-deletion-operation m +deletion-id+)
                    (find-subject-deletion connection m) (find-subject-deletion m +store-subject+)
                    (find-tombstone connection m) (find-tombstone m +store-subject+)
                    (list-deletion-operations m :limit 1)
                    (list-deletion-operations connection :limit m)
                    (list-deletion-operations connection :limit 0)
                    (list-deletion-operations connection :limit 1 :after m)
                    (list-deletion-operations connection :limit 1 :state m))))
