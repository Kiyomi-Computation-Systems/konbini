(in-package #:konbini.service.koseki.http)

;;;; A deletion operation on the wire (ADR 0014, "Administration API"). Pure.

(defun deletion-operation-body (operation)
  "The representation of OPERATION, a DELETION-OPERATION, as an object of KONBINI.LIB.JSON:

  id            its identifier
  subject_id    the account's, which may be gone
  state         \"pending\", \"leased\", \"retry\", \"blocked\" or \"completed\"
  trigger       \"administrator\", \"owner\" or \"reconciliation\"
  reason        the safe word of the last failure, or null
  participants  an array of {\"id\", \"status\"}, ascending by id; a status is \"unacknowledged\",
                \"acknowledged\" or \"not_in_build\"
  created_at, completed_at  timestamps; the second is null until the deletion is completed

All eight are always there. It shows no count, no due time and nothing of the lease.

The choice of members is made here and in one other place, the schema accounts.DeletionOperation of
administration.yaml, both by the recommended option A of question 1 of the batch's plan, which the owner
has not yet answered."
  (%require-unprinted operation 'deletion-operation)
  (flet ((word (key words) (cdr (assoc key words))))
    (let ((completed-at (deletion-operation-completed-at operation)))
      (json-object-from-alist
       (list (cons "id" (deletion-operation-id operation))
             (cons "subject_id" (deletion-operation-subject operation))
             (cons "state" (word (deletion-operation-state operation) +deletion-state-texts+))
             (cons "trigger" (word (deletion-operation-trigger operation)
                                   +deletion-trigger-texts+))
             (cons "reason" (or (deletion-operation-reason operation) :null))
             (cons "participants"
                   (json-array-from-list
                    (mapcar (lambda (participant)
                              (json-object-from-alist
                               (list (cons "id" (deletion-participant-id participant))
                                     (cons "status"
                                           (word (deletion-participant-status participant)
                                                 +participant-status-texts+)))))
                            (deletion-operation-participants operation))))
             (cons "created_at" (format-wire-timestamp (deletion-operation-created-at operation)))
             (cons "completed_at"
                   (if completed-at (format-wire-timestamp completed-at) :null)))))))

(defun deletion-accepted-body (operation-id)
  "The body of each 202 of a deletion and of a resumption: {\"operation_id\"}, OPERATION-ID a UUIDv7."
  (%require-unprinted operation-id '(satisfies uuidv7?))
  (json-object-from-alist (list (cons "operation_id" operation-id))))
