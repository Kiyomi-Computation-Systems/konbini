(in-package #:konbini.service.koseki)

;;;; Reading deletion operations and tombstones (ADR 0014, "Administration API"; ADR 0012). Shell; as
;;;; accounts.lisp, every function takes a connection its caller opened, reads no clock and makes no
;;;; identifier. An argument of another type is a TYPE-ERROR that does not hold it. A stored state,
;;;; trigger or status outside its vocabulary is an error too, and never dropped.

;;; A row is one of %OPERATION-STATEMENT: the columns of the operation, then those of one participant.

(defun %word-key (text words)
  "The key whose text in WORDS, one of the tables of deletion-rules.lisp, is TEXT. A TEXT that is none
of them is a TYPE-ERROR that does not hold it."
  (let ((entry (rassoc text words :test #'equal)))
    (%require-unprinted entry '(not null))
    (car entry)))

(defun %participant-of-row (row)
  "The DELETION-PARTICIPANT of ROW, or NIL when its operation has none."
  (multiple-value-bind (id status failures settled-at) (values-list (nthcdr 14 row))
    (and id
         (make-deletion-participant :id id :status (%word-key status +participant-status-texts+)
                                    :failures failures :settled-at settled-at))))

(defun %operation-of-rows (rows)
  "The DELETION-OPERATION of ROWS, one for each of its participants, ascending, or one without any."
  ;; no DESTRUCTURING-BIND: its condition would hold the token of a lease
  (multiple-value-bind (id subject trigger state attempts finalization-failures process-recoveries
                        next-due reason lease-token lease-expires-at lease-generation created-at
                        completed-at)
      (values-list (first rows))
    (make-deletion-operation
     :id id :subject subject
     :trigger (%word-key trigger +deletion-trigger-texts+)
     :state (%word-key state +deletion-state-texts+)
     :attempts attempts :finalization-failures finalization-failures
     :process-recoveries process-recoveries :next-due next-due :reason reason
     :lease-token lease-token :lease-expires-at lease-expires-at
     :lease-generation lease-generation :created-at created-at :completed-at completed-at
     :participants (remove nil (mapcar #'%participant-of-row rows)))))

(defun %operation-statement (source)
  "The statement that reads the operations of SOURCE, a table or a query in parentheses, newest first,
each with its participants ascending."
  (concatenate 'string "SELECT o.id, o.subject, requested_by, state, attempts, finalization_failures, process_recoveries, next_due_ms, reason, lease_token, lease_expires_at_ms, lease_generation, created_at_ms, completed_at_ms, participant, status, failures, settled_at_ms FROM "
               source
               " o LEFT JOIN deletion_participants p ON p.operation = o.id ORDER BY o.id DESC, p.participant"))

(defun %find-operation (connection column identifier)
  "The DELETION-OPERATION whose COLUMN, a text of this file, is IDENTIFIER, a UUIDv7, or NIL."
  (%require-unprinted connection 'connection)
  (%require-unprinted identifier '(satisfies uuidv7?))
  (let ((rows (query-rows connection
                          (%operation-statement
                           (format nil "(SELECT * FROM deletion_operations WHERE ~A = ?)" column))
                          identifier)))
    (and rows (%operation-of-rows rows))))

(defun find-deletion-operation (connection id)
  "The DELETION-OPERATION of the identifier ID, a UUIDv7, with its participants, or NIL. One statement,
or one read transaction."
  (%find-operation connection "id" id))

(defun find-subject-deletion (connection subject)
  "The one DELETION-OPERATION of the account SUBJECT, a UUIDv7, with its participants, or NIL. It is
there after the account is gone too."
  (%find-operation connection "subject" subject))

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
  (%require-unprinted connection 'connection)
  (%require-unprinted after '(or null (satisfies uuidv7?)))
  (%require-unprinted state `(member nil ,@(mapcar #'car +deletion-state-texts+)))
  (%require-unprinted limit '(integer 1))
  ;; only the conditions that were asked for, as in LIST-ACCOUNTS; the limit is inside
  (let* ((filters (append (and state (list (cons "state = ?"
                                                 (cdr (assoc state +deletion-state-texts+)))))
                          (and after (list (cons "id < ?" after)))))
         (rows (apply #'query-rows connection
                      (%operation-statement
                       (format nil "(SELECT * FROM deletion_operations~@[ WHERE ~{~A~^ AND ~}~] ORDER BY id DESC LIMIT ?)"
                               (mapcar #'car filters)))
                      (append (mapcar #'cdr filters) (list limit)))))
    ;; RUNS makes one empty run of no rows
    (and rows (mapcar #'%operation-of-rows (serapeum:runs rows :key #'first :test #'equal)))))

(defun find-tombstone (connection subject)
  "The tombstone of SUBJECT, a UUIDv7: (values DELETED-AT OPERATION), Unix milliseconds and the
identifier of the deletion operation, or NIL."
  (%require-unprinted connection 'connection)
  (%require-unprinted subject '(satisfies uuidv7?))
  (let ((row (first (query-rows connection
                                "SELECT deleted_at_ms, operation FROM tombstones WHERE subject = ?"
                                subject))))
    (and row (values-list row))))
