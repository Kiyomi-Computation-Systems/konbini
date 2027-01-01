(in-package #:konbini.service.koseki.tests)

;;;; The deletions of the administration without the application (WP34, WP35):
;;;; src/http/deletion-routes.lisp. The answers over HTTP are in the application's
;;;; koseki-deletion-tests.lisp.

(defun deletion-route-answer (world factory operation-path input keyed)
  "The answer of the handler of the stages that FACTORY makes, for an administrator's session."
  (let ((stages (funcall factory (world-service world)
                         (list :url-builder
                               (lambda (path)
                                 (concatenate 'string "/api/v1/admin/accounts" path))))))
    (funcall (konbini.lib.http::operation-stages-%handler stages)
             (fixture-request-context :subject-id +store-other-subject+ :principal-kind :session
                                      :permissions '(:admin))
             (list :method :post :path operation-path :request-id +store-request-id+)
             input keyed)))

(define-test a-deleted-subject-is-answered-with-its-old-operation-and-its-key-is-kept
  ;; KAC-10; ADR 0014, "Repeated deletion"; the plan, 2.9: the record is about nobody, since there is no
  ;; account row to refer to. THE DEFECT TO PLANT: ABOUT given for a deleted subject, which the foreign
  ;; key refuses
  (with-sign-in-world (world)
    (let ((connection (world-connection world)))
      (store-account! connection :subject +store-other-subject+ :login-name "ada"
                                 :permissions '("admin"))
      (deletion-add! connection :state "completed" :participants '())
      (execute! connection "INSERT INTO tombstones (subject, operation, deleted_at_ms) VALUES (?, ?, 5)"
                +store-subject+ +deletion-id+)
      (destructuring-bind (status headers body)
          (deletion-route-answer world #'request-deletion-stages "/x" +store-subject+
                                 (keyed-request-of "one" :subject +store-other-subject+))
        (is eql 202 status)
        (is equal (concatenate 'string "/api/v1/admin/accounts/deletion-operations/" +deletion-id+)
            (getf headers :location))
        (is equal +deletion-id+ (json-object-get body "operation_id")))
      (is = 1 (query-value connection "SELECT count(*) FROM idempotency_records"))
      (is = 0 (query-value connection "SELECT count(*) FROM idempotency_record_subjects")))))
