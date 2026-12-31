(in-package #:konbini.service.koseki)

;;;; Reading the audit events (AUD-01; ADR 0014, "Audit access and retention"). Shell. No function
;;;; changes an event, and none reads one by its identifier.

(defstruct (audit-event (:copier nil) (:predicate nil))
  "One audit event. KIND is a key of +AUDIT-EVENT-KINDS+, OUTCOME a text and CREATED-AT Unix
milliseconds. SUBJECT, RESOURCE, ACTOR and REQUEST-ID are UUIDv7s or NIL (APPEND-AUDIT-EVENT!)."
  (id "" :type string :read-only t)
  (kind nil :type symbol :read-only t)
  (outcome "" :type string :read-only t)
  (subject nil :type (or null string) :read-only t)
  (resource nil :type (or null string) :read-only t)
  (actor nil :type (or null string) :read-only t)
  (request-id nil :type (or null string) :read-only t)
  (created-at 0 :type integer :read-only t))

(defun %audit-event-kind-text? (value)
  (and (stringp value) (rassoc value +audit-event-kinds+ :test #'string=) t))

(defun %audit-event-of-row (row)
  "The AUDIT-EVENT of ROW, in the order of the columns of LIST-AUDIT-EVENTS."
  (destructuring-bind (id kind outcome subject resource actor request-id occurred-at) row
    (%require-unprinted kind '(satisfies %audit-event-kind-text?))
    (make-audit-event :id id :kind (car (rassoc kind +audit-event-kinds+ :test #'string=))
                      :outcome outcome :subject subject :resource resource :actor actor
                      :request-id request-id :created-at occurred-at)))

(defun list-audit-events (connection &key after subject kind from until
                                       (limit (alexandria:required-argument :limit)))
  "A list of AUDIT-EVENT, newest first: by identifier, descending (the owner's answer 1A).

- AFTER: a UUIDv7, or NIL; only events below it.
- SUBJECT: a UUIDv7, or NIL; events about that account, and not those it performed.
- KIND: a key of +AUDIT-EVENT-KINDS+, or NIL.
- FROM and UNTIL: Unix milliseconds, or NIL; both ends are included.
- LIMIT: the most events to answer. The caller asks for one more than its page shows.

Only the conditions that were asked for are in the statement. A stored kind outside the vocabulary is
a TYPE-ERROR that does not hold it."
  (%require-unprinted connection 'connection)
  (%require-unprinted after '(or null (satisfies uuidv7?)))
  (%require-unprinted subject '(or null (satisfies uuidv7?)))
  (%require-unprinted kind `(member nil ,@(mapcar #'car +audit-event-kinds+)))
  (%require-unprinted from '(or null integer))
  (%require-unprinted until '(or null integer))
  (%require-unprinted limit '(integer 1))
  (let ((filters (append (and after (list (cons "id < ?" after)))
                         (and subject (list (cons "subject = ?" subject)))
                         (and kind
                              (list (cons "kind = ?" (cdr (assoc kind +audit-event-kinds+)))))
                         (and from (list (cons "occurred_at_ms >= ?" from)))
                         (and until (list (cons "occurred_at_ms <= ?" until))))))
    (mapcar #'%audit-event-of-row
            (apply #'query-rows connection
                   (format nil "SELECT id, kind, outcome, subject, resource, actor, request_id, occurred_at_ms FROM audit_events~@[ WHERE ~{~A~^ AND ~}~] ORDER BY id DESC LIMIT ?"
                           (mapcar #'car filters))
                   (append (mapcar #'cdr filters) (list limit))))))
