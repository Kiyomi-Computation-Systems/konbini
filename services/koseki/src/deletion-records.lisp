(in-package #:konbini.service.koseki)

;;;; Reading deletion operations and tombstones (ADR 0014, "Administration API"; ADR 0012). Shell; as
;;;; accounts.lisp, every function takes a connection its caller opened, reads no clock and makes no
;;;; identifier. An argument of another type is a TYPE-ERROR that does not hold it. A stored state,
;;;; trigger or status outside its vocabulary is an error too, and never dropped.

(defun find-deletion-operation (connection id)
  "The DELETION-OPERATION of the identifier ID, a UUIDv7, with its participants, or NIL. One statement,
or one read transaction."
  (declare (ignore connection id))
  (%not-built 'find-deletion-operation))

(defun find-subject-deletion (connection subject)
  "The one DELETION-OPERATION of the account SUBJECT, a UUIDv7, with its participants, or NIL. It is
there after the account is gone too."
  (declare (ignore connection subject))
  (%not-built 'find-subject-deletion))

(defun list-deletion-operations (connection &key after state
                                              (limit (alexandria:required-argument :limit)))
  "The deletion operations as a list of DELETION-OPERATION, newest first: by identifier, descending (the
owner's answer 1A).

- AFTER: an identifier, or NIL; only operations whose identifier is below it.
- STATE: a key of +DELETION-STATE-TEXTS+, or NIL for every state.
- LIMIT: the most operations to answer, a positive integer. It counts operations and not their
  participants. The caller asks for one more than its page shows.

The participants come by one join, never by one statement for each operation. An operation without a
participant is listed with none."
  (declare (ignore connection after state limit))
  (%not-built 'list-deletion-operations))

(defun find-tombstone (connection subject)
  "The tombstone of SUBJECT, a UUIDv7: (values DELETED-AT OPERATION), Unix milliseconds and the
identifier of the deletion operation, or NIL."
  (declare (ignore connection subject))
  (%not-built 'find-tombstone))
