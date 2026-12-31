(in-package #:konbini.service.fake-akaibu.tests)

;;;; Temporary directories, migrated databases, started services, and the
;;;; operations run through the request stages of the library, as the
;;;; application runs them.

(defun call-with-temporary-directory (function)
  "Call FUNCTION with the native namestring, ending in a slash, of a new
empty directory below the temporary directory, and remove it afterwards."
  (let* ((base (uiop:ensure-directory-pathname
                (merge-pathnames (format nil "konbini-fake-akaibu-~36R-~36R/"
                                         (get-universal-time)
                                         (random (expt 36 8) (make-random-state t)))
                                 (uiop:temporary-directory))))
         (directory (ensure-directories-exist base)))
    (unwind-protect (funcall function (sb-ext:native-namestring (truename directory)))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

(defmacro with-temporary-directory ((directory) &body body)
  `(call-with-temporary-directory (lambda (,directory) ,@body)))

(defun migrated-database (directory)
  "The path of a database in DIRECTORY at the service's current history."
  (let ((path (concatenate 'string directory "app.db")))
    (konbini.lib.sqlite:migrate-database!
     (konbini.lib.sqlite:acquire-database-lock! path) (fake-akaibu-registry)
     (constantly "2026-01-01T00:00:00Z") "test")
    path))

(defun slice-for (path &key (name "fake-akaibu") (pool-size 2) (timeout-ms 500))
  "The slice of NAME for the database at PATH, as CONFIG-SLICE returns it."
  (flet ((key (suffix) (concatenate 'string name suffix)))
    (list (cons (key ".database.checkout-timeout-ms") timeout-ms)
          (cons (key ".database.path") path)
          (cons (key ".database.pool-size") pool-size)
          (cons (key ".database.readiness-timeout-ms") 500))))

(defun service-at (path)
  (make-fake-akaibu :name "fake-akaibu" :configuration (slice-for path)
                    :process-generation "generation-1"))

(defun open-context ()
  (make-operation-context :deadline-ms 1000000 :clock (constantly 0)
                          :stop-requested? (constantly nil)))

(defmacro with-started-service ((service path) &body body)
  "BODY with SERVICE started on PATH, then drained, stopped and released."
  (let ((ledger (gensym "LEDGER")))
    `(let ((,service (service-at ,path))
           (,ledger (make-handle-ledger)))
       (start-service! ,service (open-context) ,ledger)
       (unwind-protect (progn ,@body)
         (drain-service! ,service)
         (stop-service! ,service (open-context))
         (release-handles! ,ledger)))))

;;; The document

(defparameter *mount* "/api/v1/archives"
  "What the paths of REQUEST! and of the readers of the document are below; a test
binds it to *GROUP-MOUNT* for the administrative operations.")

(defparameter *group-mount* "/api/v1/admin/archives")

(defun mounts ()
  (konbini.lib.http:validate-mounts '((:archives . "/api/v1/archives") (:admin . "/api/v1/admin"))))

(defun table ()
  "The route table of the service's two manifests."
  (flet ((entry (data) (list (cons :archives (konbini.lib.http:read-route-manifest data)))))
    (konbini.lib.http:compose-route-table
     (mounts) (entry (konbini.service.fake-akaibu.http:fake-akaibu-manifest))
     :groups (entry (konbini.service.fake-akaibu.http:fake-akaibu-administration-manifest)))))

(defun base-octets ()
  "The JSON of the application's base document as `make` last wrote it. It is
read now, so that no compiled copy of it can be stale."
  (let ((path (asdf:system-relative-pathname
               "konbini.service.fake-akaibu"
               (concatenate 'string "../../../../../"
                            (konbini.lib.openapi:generated-document-path
                             "apps/konbini/openapi/base.yaml")))))
    (unless (probe-file path)
      (error "~A is absent: run `make openapi-sources` before these tests." path))
    (with-open-file (in path :element-type '(unsigned-byte 8))
      (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
        (read-sequence octets in)
        octets))))

(defun composed-document ()
  "The application's base composed with this service's two fragments."
  (flet ((fragments (octets) (list (konbini.lib.openapi:check-fragment (parse-json octets)))))
    (konbini.lib.openapi:compose
     (konbini.lib.openapi:check-base (parse-json (base-octets)))
     (fragments (konbini.service.fake-akaibu.http:fake-akaibu-fragment))
     (mounts) (table)
     :groups (fragments (konbini.service.fake-akaibu.http:fake-akaibu-administration-fragment))
     :version "0.0.0-test")))

;;; The requests

(defstruct (client (:constructor %make-client (service context table subject after-fence)))
  service context table subject after-fence)

(defun make-test-client (service &key (subject +fixture-subject-id+)
                                      (after-fence (constantly nil))
                                      (wall-clock (constantly 1789309531482))
                                      (key (make-array 32 :element-type '(unsigned-byte 8)
                                                          :initial-element 7)))
  "A client of SERVICE that sends requests of SUBJECT, with the factory context the
application gives. AFTER-FENCE is called in stage 3 of each request, after the entry check
of the deletion fence and before the rest."
  (%make-client
   service
   (list :url-builder (lambda (path) (concatenate 'string *mount* path))
         :cursor-key (konbini.lib.http:make-cursor-key key)
         :wall-clock wall-clock)
   (table)
   subject
   after-fence))

(defun operation-id-of (client method path)
  (multiple-value-bind (answer route) (konbini.lib.http:find-route
                                       (client-table client) method path)
    (assert (eq :found answer))
    (konbini.lib.http:operation-id (konbini.lib.http:route-operation route))))

(defun documented-statuses (operation-id)
  "The status keys the composed document gives OPERATION-ID."
  (let ((found nil))
    (dolist (path (konbini.lib.json:json-object-members
                   (json-object-get (composed-document) "paths")))
      (dolist (member (konbini.lib.json:json-object-members (cdr path)))
        (when (and (konbini.lib.json:json-object? (cdr member))
                   (equal operation-id (json-object-get (cdr member) "operationId")))
          (setf found (mapcar #'car (konbini.lib.json:json-object-members
                                     (json-object-get (cdr member) "responses")))))))
    found))

(defun request! (client method path &key query headers body)
  "Run the operation of METHOD and PATH, below the mount, through the request
stages. BODY is a string of JSON. Answers (values STATUS HEADERS VALUE) for a
handled or replayed request, VALUE the parsed JSON of the body or NIL, and (values :refused
CODE ISSUES) for a refusal, after checking that the document gives the answer."
  (let* ((full (concatenate 'string *mount* path))
         (header-value (lambda (name) (cdr (assoc name headers :test #'string=))))
         (octets (and body (sb-ext:string-to-octets body :external-format :utf-8))))
    (multiple-value-bind (answer route parameters)
        (konbini.lib.http:find-route (client-table client) method full)
      (assert (eq :found answer))
      (let* ((stages (funcall (konbini.lib.http:operation-handler-factory
                               (konbini.lib.http:route-operation route))
                              (client-service client) (client-context client)))
             (application (konbini.lib.http:make-application-stages
                           :admit (lambda () (values :pass nil))
                           :transport (lambda () (values :pass nil))
                           :authenticate (lambda (route head connection)
                                           (declare (ignore route head connection))
                                           (values :pass (fixture-request-context
                                                          :subject-id (client-subject client))))
                           :rate-limit (lambda (context)
                                         (declare (ignore context))
                                         (funcall (client-after-fence client))
                                         (values :pass nil))))
             (chunk octets))
        (multiple-value-bind (outcome result)
            (konbini.lib.http:run-request-stages
             application
             (konbini.lib.http:make-request-head
              :content-length (and octets (length octets))
              :content-type (and body (or (funcall header-value "content-type")
                                          "application/json"))
              :accept (funcall header-value "accept")
              :if-match (funcall header-value "if-match")
              :idempotency-key (funcall header-value "idempotency-key"))
             answer
             :route route
             :request (list :method method :path full :path-parameters parameters
                            :query query
                            ;; withheld, as the application does
                            :headers (remove "idempotency-key" headers
                                             :key #'car :test #'string=))
             :operation-stages stages :max-body-bytes 100000
             :read-chunk (lambda () (prog1 chunk (setf chunk nil))))
          (let ((id (konbini.lib.http:operation-id
                     (konbini.lib.http:route-operation route))))
            (cond ((or (eq outcome :refused) (konbini.lib.http:refusal? result))
                   (let ((code (konbini.lib.http:refusal-code result)))
                     (true (member (princ-to-string (status-of code)) (documented-statuses id)
                                   :test #'string=)
                           "~A documents no status for ~A" id code)
                     (values :refused code (konbini.lib.http:refusal-issues result))))
                  (t (answered method full result)))))))))

(defun status-of (code)
  "The status of the problem CODE in the application's catalog."
  (cdr (assoc code '(("conflict" . 409) ("not_found" . 404) ("not_acceptable" . 406)
                     ("precondition_failed" . 412) ("precondition_required" . 428)
                     ("idempotency_key_reused" . 409) ("validation_error" . 422) ("invalid_cursor" . 422)
                     ("unauthorized" . 401) ("malformed_request" . 400))
              :test #'string=)))

(defun answered (method path response)
  "Hold the handler's RESPONSE to the composed document and answer it as
\(values STATUS HEADERS VALUE)."
  (destructuring-bind (status headers body) response
    (let* ((document (composed-document))
           (octets (and body (sb-ext:string-to-octets (write-json body)
                                                      :external-format :utf-8)))
           (findings (konbini.lib.openapi:response-findings
                      document
                      (values (konbini.lib.openapi:find-operation document method path))
                      status (and body "application/json")
                      (acons "x-request-id" "0190f5a1-7c3e-7b21-9d44-3f6a2b1c8e5d"
                             (header-alist headers))
                      octets)))
      (is equal '()
          (mapcar (lambda (finding)
                    (list (konbini.lib.openapi:finding-reason finding)
                          (konbini.lib.openapi:finding-detail finding)))
                  findings))
      (values status headers (and octets (parse-json octets))))))

(defun header-alist (headers)
  "The alist (lowercase-name . value) of the header plist HEADERS."
  (if (endp headers)
      '()
      (acons (string-downcase (symbol-name (first headers))) (second headers)
             (header-alist (cddr headers)))))

;;; The documented request

(defun %escape (token)
  "TOKEN as a JSON Pointer reference token."
  (with-output-to-string (out)
    (map nil (lambda (char)
               (case char
                 (#\~ (write-string "~0" out))
                 (#\/ (write-string "~1" out))
                 (t (write-char char out))))
         token)))

(defun %operation-pointer (method template)
  "The pointer of the operation METHOD at TEMPLATE, below the mount."
  (format nil "/paths/~A/~(~A~)" (%escape (concatenate 'string *mount* template)) method))

(defun %member-of (value &rest names)
  "The member of VALUE reached by NAMES, or NIL."
  (if (or (null names) (null value))
      value
      (apply #'%member-of (values (json-object-get value (first names))) (rest names))))

(defun declared-parameters (method template)
  "The parameters the document gives the operation, as lists (NAME IN REQUIRED?
SCHEMA-POINTER), those of the path item first."
  (let* ((document (composed-document))
         (item (%member-of document "paths" (concatenate 'string *mount* template)))
         (item-pointer (format nil "/paths/~A" (%escape (concatenate 'string *mount* template)))))
    (flet ((read-list (holder pointer)
             (%parameter-list (%member-of holder "parameters") (format nil "~A/parameters" pointer)
                        document)))
      (append (read-list item item-pointer)
              (read-list (%member-of item (string-downcase (symbol-name method)))
                         (%operation-pointer method template))))))

(defun %parameter-list (parameters pointer document)
  (let ((index -1))
    (map 'list
         (lambda (given)
           (incf index)
           (let* ((reference (%member-of given "$ref"))
                  (name (and reference (subseq reference (length "#/components/parameters/"))))
                  (parameter (if reference
                                 (%member-of document "components" "parameters" name)
                                 given))
                  (at (if reference
                          (format nil "/components/parameters/~A" name)
                          (format nil "~A/~D" pointer index))))
             (list (%member-of parameter "name")
                   (%member-of parameter "in")
                   (eq :true (%member-of parameter "required"))
                   (format nil "~A/schema" at))))
         (or parameters #()))))

(defun parameter-holds? (method template name instance)
  "True when INSTANCE holds to the schema of the parameter NAME."
  (let ((parameter (assoc name (declared-parameters method template) :test #'string=)))
    (assert parameter () "No parameter ~A is documented." name)
    (null (konbini.lib.openapi:validate (composed-document) (fourth parameter)
                                        instance :fragment))))

(defun body-holds? (method template body)
  "True when BODY, a string of JSON, holds to the documented request body."
  (null (konbini.lib.openapi:validate
         (composed-document)
         (format nil "~A/requestBody/content/application~~1json/schema"
                 (%operation-pointer method template))
         (parse-json (sb-ext:string-to-octets body :external-format :utf-8))
         :fragment)))
