(in-package #:konbini.service.koseki.tests)

;;;; Reading deletion operations (WP34): src/deletion-records.lisp.

(define-test an-operation-is-read-with-its-participants-by-either-identifier
  ;; ADR 0014, "Administration API".
  ;; THE DEFECT TO PLANT: the participants in the order of their rows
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
