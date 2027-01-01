(in-package #:konbini.service.koseki.http)

;;;; GET /audit-events of the administration (ADR 0014, "Audit access and retention"). A handler
;;;; factory, as in account-routes.lisp.

(defun audit-event-body (event)
  "The representation of EVENT, an AUDIT-EVENT, as an object of KONBINI.LIB.JSON: id, kind (the word
of +AUDIT-EVENT-KINDS+), outcome, subject_id, resource_id, actor_id, request_id and created_at. All
eight are always there; the four in the middle are null when the event has none.

This function and the schema accounts.AuditEvent of administration.yaml are the only two places that
name the members: the owner has not yet answered question 1 of the plan, and they follow the
recommended answer A."
  (flet ((or-null (identifier) (or identifier :null)))
    (json-object-from-alist
     (list (cons "id" (audit-event-id event))
           (cons "kind" (cdr (assoc (audit-event-kind event) +audit-event-kinds+)))
           (cons "outcome" (audit-event-outcome event))
           (cons "subject_id" (or-null (audit-event-subject event)))
           (cons "resource_id" (or-null (audit-event-resource event)))
           (cons "actor_id" (or-null (audit-event-actor event)))
           (cons "request_id" (or-null (audit-event-request-id event)))
           (cons "created_at" (format-wire-timestamp (audit-event-created-at event)))))))

(defun %identifier-filter (text)
  (and (uuidv7? text) text))

(defun %kind-filter (text)
  (car (rassoc text +audit-event-kinds+ :test #'string=)))

(defun %time-filter (text)
  "The Unix milliseconds of TEXT, or NIL."
  (handler-case (parse-wire-timestamp text)
    (wire-timestamp-malformed () nil)))

(alexandria:define-constant +audit-filters+
    '(("subject_id" :subject %identifier-filter "invalid_identifier"
       "Must be a UUIDv7 in lower case.")
      ("kind" :kind %kind-filter "unknown_kind" "Must be the name of a kind of event.")
      ("created_after" :from %time-filter "invalid_timestamp"
       "Must be an RFC 3339 timestamp with an offset.")
      ("created_before" :until %time-filter "invalid_timestamp"
       "Must be an RFC 3339 timestamp with an offset."))
  :test #'equal
  :documentation "Each filter of the list: its parameter, the argument of LIST-AUDIT-EVENTS that it
is, its reader for %READ-FILTER, and the code and the detail of its issue.")

(defun %read-audit-filters (query)
  "Two values: the filters that QUERY gives, a property list for LIST-AUDIT-EVENTS, and their issues."
  (let ((readings (mapcar (lambda (filter)
                            (destructuring-bind (name argument read code detail) filter
                              (multiple-value-bind (value issue)
                                  (%read-filter query name read code detail)
                                (list argument value issue))))
                          +audit-filters+)))
    (values (alexandria:mappend (lambda (reading) (and (second reading) (subseq reading 0 2)))
                                readings)
            (remove nil (mapcar #'third readings)))))

(defun %audit-page-scope (context filters)
  "The LIST-PAGE-SCOPE of the principal of CONTEXT and FILTERS, of %READ-AUDIT-FILTERS. One instant is
one filter, however its offset was written."
  (list-page-scope
   :subject (context-subject-id context) :operation "accounts.listAuditEvents"
   :filters (alexandria:mappend
             (lambda (filter)
               (destructuring-bind (name argument &rest reading) filter
                 (declare (ignore reading))
                 (let ((value (getf filters argument)))
                   (and value
                        (list (cons name
                                    (ecase argument
                                      (:subject value)
                                      (:kind (cdr (assoc value +audit-event-kinds+)))
                                      ((:from :until) (format-wire-timestamp value)))))))))
             +audit-filters+)))

(defun list-audit-events-stages (service context)
  "GET /audit-events, for a session or a token of an administrator. :VALIDATE reads the filters with
%READ-FILTER and then READ-LIST-PAGE with their issues, in the LIST-PAGE-SCOPE of the administrator,
\"accounts.listAuditEvents\" and the filters that were given, normalized: a cursor of another filter
is invalid_cursor.

- subject_id: a canonical UUIDv7; else invalid_identifier. Events about that account.
- kind: a word of +AUDIT-EVENT-KINDS+; else unknown_kind.
- created_after and created_before: a time that PARSE-WIRE-TIMESTAMP reads, both ends included; else
  invalid_timestamp. The first later than the second is an empty page and no issue.
- any given twice: repeated_parameter.

The handler asks LIST-AUDIT-EVENTS for one more than the limit and answers LIST-PAGE-ANSWER of
AUDIT-EVENT-BODY."
  (let ((key (getf context :cursor-key))
        (wall-clock (getf context :wall-clock)))
    (make-operation-stages
     :validate
     (lambda (context request body)
       (declare (ignore body))
       (let ((query (getf request :query)))
         (multiple-value-bind (filters issues) (%read-audit-filters query)
           (multiple-value-bind (outcome page)
               (read-list-page query key (%audit-page-scope context filters)
                               :now (funcall wall-clock) :issues issues)
             (values outcome (if (eq :pass outcome) (cons page filters) page))))))
     :handler
     (lambda (context request input)
       (declare (ignore request))
       (destructuring-bind (page &rest filters) input
         (list-page-answer
          (with-pooled-connection (connection (koseki-pool service))
            (apply #'list-audit-events connection
                   :after (list-page-after page) :limit (1+ (page-request-limit page)) filters))
          page key (%audit-page-scope context filters) #'audit-event-body #'audit-event-id
          :now (funcall wall-clock)))))))
