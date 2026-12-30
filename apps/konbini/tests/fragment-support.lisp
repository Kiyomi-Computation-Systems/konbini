;;;; A fragment made from a manifest's data, for the profiles the tests make:
;;;; it documents every operation as COMPOSE asks, with the security, query
;;;; names, path parameters, request body and If-Match of the manifest.

(in-package #:konbini.app.tests)

(defun %json (&rest members)
  (apply #'konbini.lib.json:json-object members))

(defun %json-list (list)
  (konbini.lib.json:json-array-from-list list))

(defun %string-parameter (name in required)
  (%json "name" name "in" in "required" required "schema" (%json "type" "string")))

(defun %template-names (template)
  "The names of the {parameters} of the text TEMPLATE."
  (mapcan (lambda (segment)
            (if (and (plusp (length segment)) (char= #\{ (char segment 0)))
                (list (subseq segment 1 (1- (length segment))))
                '()))
          (uiop:split-string template :separator "/")))

(defun %manifest-security (operation)
  (%json-list
   (if (eq :required (konbini.lib.http:operation-authentication operation))
       (cons (%json "sessionCookie" (%json-list '()))
             (if (eq :session (konbini.lib.http:operation-principal operation))
                 '()
                 (list (%json "bearerToken" (%json-list '())))))
       '())))

(defun %manifest-parameters (operation template)
  (%json-list
   (append
    (mapcar (lambda (name) (%string-parameter name "path" :true))
            (%template-names template))
    (mapcar (lambda (name) (%string-parameter name "query" :false))
            (konbini.lib.http:operation-query operation))
    (if (eq :required (konbini.lib.http:operation-validator operation))
        (list (%string-parameter "If-Match" "header" :true))
        '())
    (if (eq :accepted (konbini.lib.http:operation-idempotency-key operation))
        (list (%json "$ref" "#/components/parameters/IdempotencyKey"))
        '()))))

(defun %manifest-request-body (operation)
  "The requestBody member of OPERATION as a list, empty when it takes none."
  (let ((body (konbini.lib.http:operation-body operation)))
    (if (eq body :none)
        '()
        (let ((type (if (eq body :json) "application/json" "application/merge-patch+json")))
          (list (cons "requestBody" (%json "content" (%json type (%json)))))))))

(defun %manifest-operation-object (tag operation template)
  (konbini.lib.json:json-object-from-alist
   (append
    (list (cons "operationId" (konbini.lib.http:operation-id operation))
          (cons "tags" (%json-list (list tag)))
          (cons "security" (%manifest-security operation))
          (cons "parameters" (%manifest-parameters operation template)))
    (%manifest-request-body operation)
    (list (cons "responses"
                (konbini.lib.json:json-object-from-alist
                 (cons (cons "200" (%json "description" "An answer."))
                       ;; the composer asks for it and does not add it
                       (if (eq :accepted (konbini.lib.http:operation-idempotency-key operation))
                           (list (cons "409" (%json "$ref" "#/components/responses/ProblemResponse")))
                           '()))))))))

(defun manifest-fragment-octets (capability manifest &optional (tag capability))
  "The JSON octets of the fragment of CAPABILITY, a name, that documents the
operations of MANIFEST, plain manifest data, under the one tag TAG."
  (let* ((operations (konbini.lib.http:manifest-operations
                      (konbini.lib.http:read-route-manifest manifest)))
         (paths (make-hash-table :test 'equal))
         (order '()))
    (dolist (operation operations)
      (let ((template (konbini.lib.http:template-string
                       (konbini.lib.http:operation-template operation))))
        (unless (nth-value 1 (gethash template paths))
          (push template order))
        (push operation (gethash template paths))))
    (sb-ext:string-to-octets
     (konbini.lib.openapi:canonical-json
      (%json "x-konbini-fragment" 1
             "capability" capability
             "tags" (%json-list (list (%json "name" tag)))
             "paths"
             (konbini.lib.json:json-object-from-alist
              (mapcar (lambda (template)
                        (cons template
                              (konbini.lib.json:json-object-from-alist
                               (mapcar
                                (lambda (operation)
                                  (cons (string-downcase
                                         (symbol-name
                                          (konbini.lib.http:operation-method operation)))
                                        (%manifest-operation-object tag operation
                                                                    template)))
                                (reverse (gethash template paths))))))
                      (reverse order)))))
     :external-format :utf-8)))

(defun make-test-group (id manifest)
  "An ADMINISTRATION-GROUP of the capability ID with the fragment made of the data of
the function MANIFEST."
  (let ((name (string-downcase (symbol-name id))))
    (make-administration-group
     :manifest manifest
     :fragment (lambda ()
                 (manifest-fragment-octets name (funcall manifest)
                                           (concatenate 'string name " administration"))))))

(defun make-test-capability (&key id default-mount manifest administration)
  "MAKE-CAPABILITY-SPEC with the fragment made of MANIFEST's data. The fragment
uses the data the manifest function answered last, so that the application
calls MANIFEST as often as without it. ADMINISTRATION is NIL or the function of the
administrative manifest of its group (MAKE-TEST-GROUP)."
  (let ((last (list nil)))
    (make-capability-spec
     :id id :default-mount default-mount
     :administration (and administration (make-test-group id administration))
     :manifest (lambda () (setf (car last) (funcall manifest)))
     :fragment (lambda ()
                 (manifest-fragment-octets (string-downcase (symbol-name id))
                                           (or (car last) (funcall manifest)))))))
