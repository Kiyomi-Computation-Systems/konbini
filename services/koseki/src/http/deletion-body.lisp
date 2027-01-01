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

THE ONE PLACE OF THIS CHOICE, with the schema accounts.DeletionOperation of administration.yaml: the
owner has not yet answered question 1 of the batch's plan, and both follow its recommended option A."
  (declare (ignore operation))
  (%not-built 'deletion-operation-body))

(defun deletion-accepted-body (operation-id)
  "The body of each 202 of a deletion and of a resumption: {\"operation_id\"}, OPERATION-ID a UUIDv7."
  (declare (ignore operation-id))
  (%not-built 'deletion-accepted-body))
