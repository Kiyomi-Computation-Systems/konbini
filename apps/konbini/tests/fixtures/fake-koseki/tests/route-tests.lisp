(in-package #:konbini.service.fake-koseki.tests)

(defmacro with-client ((client &key (signed-in? t)) &body body)
  (let ((directory (gensym "DIRECTORY"))
        (service (gensym "SERVICE")))
    `(with-temporary-directory (,directory)
       (with-started-service (,service (migrated-database ,directory))
         (let ((,client (make-test-client ,service)))
           (setf (client-signed-in? ,client) ,signed-in?)
           ,@body)))))

(define-test the-manifest-declares-its-operations
  (let* ((data (konbini.service.fake-koseki.http:fake-koseki-manifest))
         (operations (getf data :operations)))
    (is equal '((:get "/status" "accounts.getStatus" (:authentication :none))
                (:get "/session" "accounts.getSession"
                 (:authentication :required :principal :session))
                (:get "/audit" "accounts.getAudit" (:authentication :required)))
        (mapcar (lambda (operation)
                  (list (getf operation :method) (getf operation :template)
                        (getf operation :operation-id) (getf operation :request)))
                operations))
    (is equal '(:public (:authentication) (:permission :admin))
        (mapcar (lambda (operation) (getf operation :policy)) operations))
    (dolist (operation operations)
      (is eq :normal (getf operation :kind)))
    (konbini.lib.http:read-route-manifest data)
    (false (eq data (konbini.service.fake-koseki.http:fake-koseki-manifest)))))

(define-test the-status-answers-the-count
  (with-client (client :signed-in? nil)
    (multiple-value-bind (status headers body) (request! client :get "/status")
      (declare (ignore headers))
      (is = 200 status)
      (is equal "{\"account_count\":0}" (write-json body)))))

(define-test the-session-answers-a-signed-in-subject
  (with-client (client)
    (multiple-value-bind (status headers body) (request! client :get "/session")
      (declare (ignore headers))
      (is = 200 status)
      (is equal "{\"authenticated\":true}" (write-json body)))))

(define-test the-audit-answers-a-signed-in-subject
  ;; the policy is the application's to hold: these stages have no principal
  (with-client (client)
    (multiple-value-bind (status headers body) (request! client :get "/audit")
      (declare (ignore headers))
      (is = 200 status)
      (is equal "{\"entry_count\":0}" (write-json body)))))

(define-test the-session-refuses-without-a-subject
  (with-client (client :signed-in? nil)
    (is equal '(:refused "unauthorized")
        (subseq (multiple-value-list (request! client :get "/session")) 0 2))))

(define-test the-document-asks-nothing-of-a-request
  (is equal '() (declared-parameters :get "/status"))
  (false (%member-of (composed-document) "paths" (concatenate 'string *mount* "/status")
                     "get" "requestBody"))
  (is equal '() (declared-parameters :get "/audit"))
  (is equal '() (declared-parameters :get "/session"))
  (false (%member-of (composed-document) "paths" (concatenate 'string *mount* "/session")
                     "get" "requestBody")))
