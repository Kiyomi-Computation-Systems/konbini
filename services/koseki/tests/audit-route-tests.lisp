(in-package #:konbini.service.koseki.tests)

;;;; GET /audit-events without the application: the body of an event and the documented kinds. The
;;;; answers over HTTP are in the application's koseki-audit-tests.lisp.

(define-test every-member-of-an-event-is-there-and-null-when-it-is-absent
  ;; The plan's question 1, answer A. WATCHED: an absent identifier as an empty text
  (let ((body (audit-event-body (make-audit-event :id (invariant-uuid 1) :kind :verifier-key-changed
                                                  :outcome "succeeded" :created-at 0))))
    (is equal '(("actor_id" . :null) ("created_at" . "1970-01-01T00:00:00.000Z")
                ("kind" . "verifier_key_changed") ("outcome" . "succeeded") ("request_id" . :null)
                ("resource_id" . :null) ("subject_id" . :null))
        (sort (remove "id" (copy-alist (konbini.lib.json:json-object-members body))
                      :key #'car :test #'string=)
              #'string< :key #'car))
    (is equal (invariant-uuid 1) (json-object-get body "id"))))

(define-test the-documented-kinds-are-those-that-are-stored
  ;; a package that adds a kind adds it to administration.yaml too
  (flet ((at (value &rest names) (reduce #'json-object-get names :initial-value value)))
    (is equal (mapcar #'cdr +audit-event-kinds+)
        (coerce (at (parse-json (konbini.service.koseki.http:koseki-administration-fragment))
                    "components" "schemas" "accounts.AuditEventKind" "enum")
                'list))))

(define-test an-event-is-shown-by-eight-members-and-each-identifier-by-its-own
  ;; WATCHED: the actor shown as the subject
  (is equal (format nil "{\"id\":\"~A\",\"kind\":\"password_changed\",\"outcome\":\"succeeded\",\"subject_id\":\"~A\",\"resource_id\":\"~A\",\"actor_id\":\"~A\",\"request_id\":\"~A\",\"created_at\":\"2026-09-13T14:25:31.482Z\"}"
                    (invariant-uuid 1) (invariant-uuid 2) (invariant-uuid 3) (invariant-uuid 4)
                    (invariant-uuid 5))
      (write-json (audit-event-body
                   (make-audit-event :id (invariant-uuid 1) :kind :password-changed
                                     :outcome "succeeded" :subject (invariant-uuid 2)
                                     :resource (invariant-uuid 3) :actor (invariant-uuid 4)
                                     :request-id (invariant-uuid 5) :created-at +store-now+)))))

(define-test every-kind-has-its-stored-word-in-an-answer
  (dolist (entry +audit-event-kinds+)
    (is equal (cdr entry)
        (json-object-get (audit-event-body (make-audit-event :id (invariant-uuid 1)
                                                             :kind (car entry)
                                                             :outcome "succeeded" :created-at 0))
                         "kind"))))

(define-test no-operation-writes-an-audit-event-or-reads-one-alone
  ;; ADR 0014 AC 53, "No API operation edits or deletes an audit event".
  ;; THE DEFECT TO PLANT: DELETE /audit-events in the manifest
  (is equal '((:get "/audit-events" (:permission :admin)))
      (alexandria:mappend
       (lambda (manifest)
         (mapcar (lambda (operation)
                   (list (getf operation :method) (getf operation :template)
                         (getf operation :policy)))
                 (remove-if-not (lambda (operation) (search "audit" (getf operation :template)))
                                (getf manifest :operations))))
       (list (koseki-manifest) (koseki-administration-manifest)))))
