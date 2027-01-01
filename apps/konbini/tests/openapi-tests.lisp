;;;; The OpenAPI documents in the application (ADR 0008; Phase 2 work
;;;; package 19).

(in-package #:konbini.app.tests)

(defun octets-of-text (text)
  (sb-ext:string-to-octets text :external-format :utf-8))

(defun fragment-text (capability)
  "The JSON of an empty fragment of CAPABILITY."
  (format nil "{\"x-konbini-fragment\":1,\"capability\":~S,\"tags\":[],\"paths\":{}}" capability))

(defun documents-profile (declared)
  "A profile of one service :a with the capability :a, whose fragment declares
DECLARED."
  (make-profile
   :id :docs
   :services (list (make-service-spec
                    :id :a :constructor #'identity
                    :capabilities
                    (list (make-capability-spec
                           :id :a :default-mount "/api/v1/a"
                           :manifest (lambda () (list :operations '()))
                           :fragment (lambda () (octets-of-text (fragment-text declared)))))))))

(defun documents-fault (thunk)
  "The reason, service and capability of the PROFILE-DOCUMENTS-INVALID that
THUNK signals, or :PASSED."
  (handler-case (progn (funcall thunk) :passed)
    (profile-documents-invalid (condition)
      (list (profile-documents-invalid-reason condition)
            (profile-documents-invalid-service condition)
            (profile-documents-invalid-capability condition)))))

(define-test a-provider-whose-fragment-names-another-capability-must-fail-the-build
  (is equal '(:capability-mismatch "a" "a")
      (documents-fault (lambda () (check-profile-documents (documents-profile "b")))))
  (is equal :passed
      (documents-fault (lambda () (check-profile-documents (documents-profile "a"))))))

(defun one-capability-profile (fragment)
  "A profile of one service :a with the capability :a and the fragment
function FRAGMENT."
  (make-profile
   :id :docs
   :services (list (make-service-spec
                    :id :a :constructor #'identity
                    :capabilities (list (make-capability-spec
                                         :id :a :default-mount "/api/v1/a"
                                         :manifest (lambda () (list :operations '()))
                                         :fragment fragment))))))

(defun fragment-fault (fragment)
  (documents-fault (lambda () (check-profile-documents (one-capability-profile fragment)))))

(define-test the-profile-documents-check-names-what-it-refuses
  (is equal '(:fragment-unreadable "a" "a")
      (fragment-fault (lambda () (error "secret"))))
  (is equal '(:fragment-unreadable "a" "a") (fragment-fault (lambda () "text")))
  (is equal '(:fragment-unreadable "a" "a") (fragment-fault (lambda () (octets-of-text "{"))))
  (is equal '(:fragment-unreadable "a" "a") (fragment-fault (lambda () (octets-of-text "[]"))))
  (is equal '(:fragment-invalid "a" "a") (fragment-fault (lambda () (octets-of-text "{}"))))
  (is equal '(:base-unreadable nil nil)
      (documents-fault (lambda ()
                         (check-profile-documents
                          (documents-profile "a") :base (octets-of-text "{")))))
  (is equal '(:base-invalid nil nil)
      (documents-fault (lambda ()
                         (check-profile-documents
                          (documents-profile "a") :base (octets-of-text "{}"))))))

(define-test the-fragment-of-an-administration-group-is-checked-as-the-others-are
  (flet ((fault (fragment default-enabled?)
           (documents-fault
            (lambda ()
              (check-profile-documents
               (make-profile
                :id :docs
                :services
                (list (make-service-spec
                       :id :a :constructor #'identity :default-enabled? default-enabled?
                       :capabilities
                       (list (make-capability-spec
                              :id :a :default-mount "/api/v1/a"
                              :manifest (lambda () (list :operations '()))
                              :fragment (lambda () (octets-of-text (fragment-text "a")))
                              :administration
                              (make-administration-group
                               :manifest (lambda () (list :operations '()))
                               :fragment fragment)))))))))))
    (dolist (default-enabled? '(t nil))
      (is equal :passed
          (fault (lambda () (octets-of-text (fragment-text "a"))) default-enabled?))
      (is equal '(:capability-mismatch "a" "a")
          (fault (lambda () (octets-of-text (fragment-text "b"))) default-enabled?))
      (is equal '(:fragment-invalid "a" "a")
          (fault (lambda () (octets-of-text "{}")) default-enabled?))
      (is equal '(:fragment-unreadable "a" "a")
          (fault (lambda () (error "secret")) default-enabled?)))))

(define-test every-capability-is-checked-the-disabled-ones-too
  "The build checks what it compiles in, not what a deployment enables."
  (let ((profile (make-profile
                  :id :docs
                  :services (list (make-service-spec
                                   :id :b :constructor #'identity :default-enabled? nil
                                   :capabilities
                                   (list (make-capability-spec
                                          :id :b :default-mount "/api/v1/b"
                                          :manifest (lambda () (list :operations '()))
                                          :fragment (lambda ()
                                                      (octets-of-text (fragment-text "c"))))))))))
    (is equal '(:capability-mismatch "b" "b")
        (documents-fault (lambda () (check-profile-documents profile))))))

;;; The operational routes and the base document

(define-test the-base-documents-the-applications-own-routes-and-no-others
  (is eq t (konbini.lib.openapi:compare-routes
            (konbini.app::%operational-triples)
            (konbini.lib.openapi:document-triples
             (konbini.lib.json:parse-json (application-base-document))))))

(define-test classify-request-reads-the-operational-routes
  (is eq :openapi (classify-request :get "/openapi.json"))
  (is eq :openapi (classify-request :head "/openapi.json"))
  (is eq :method-not-allowed (classify-request :post "/openapi.json"))
  (is eq :not-found (classify-request :get "/openapi.json/"))
  (is eq :not-found (classify-request :get "/openapi.yaml")))

;;; The embedding

(defun source-canonical (source)
  "The canonical JSON of the YAML document SOURCE, read now."
  (konbini.lib.openapi:canonical-json
   (konbini.lib.openapi.source:read-source
    (alexandria:read-file-into-byte-vector
     (asdf:system-relative-pathname "konbini.app" (concatenate 'string "../../" source))))))

(defun embedded-canonical (octets)
  (konbini.lib.openapi:canonical-json (konbini.lib.json:parse-json octets)))

(define-test the-embedded-documents-are-those-of-the-sources
  (is eq t (konbini.lib.openapi:base?
            (konbini.lib.openapi:check-base
             (konbini.lib.json:parse-json (application-base-document)))))
  (is string= (source-canonical "apps/konbini/openapi/base.yaml")
      (embedded-canonical (application-base-document)))
  (is string= (source-canonical "apps/konbini/tests/fixtures/spine-store/openapi.yaml")
      (embedded-canonical (konbini.service.spine-store.http:spine-store-fragment)))
  (is string= (source-canonical "apps/konbini/tests/fixtures/spine-echo/openapi.yaml")
      (embedded-canonical (konbini.service.spine-echo.http:spine-echo-fragment))))

;;; Startup step 2

(defun oa-capability (name &key fragment)
  "The capability of the fake NAME with the manifest GET /x and the fragment
function FRAGMENT."
  (make-capability-spec
   :id (fk-id name) :default-mount (format nil "/api/v1/~A" name)
   :manifest (lambda () (fk-manifest name (lambda (service context)
                                             (declare (ignore service context))
                                             (fk-stages (lambda (request)
                                                          (declare (ignore request))
                                                          (list 200 '() name))))))
   :fragment fragment))

(defun oa-good-fragment (name &key (template "/x"))
  "A fragment function of NAME that documents GET TEMPLATE as NAME.x."
  (lambda ()
    (manifest-fragment-octets
     name (list :operations (list (fk-operation name template
                                                :operation-id (format nil "~A.x" name)))))))

(defun oa-setup (&key (capability (oa-capability "alpha" :fragment (oa-good-fragment "alpha")))
                      pairs base build-version)
  "A world, an application of one fake :alpha with CAPABILITY, over a fake
listener, as three values."
  (let* ((world (make-fk-world))
         (listener (make-fk-listener))
         (profile (make-profile
                   :id :oa
                   :services (list (fk-spec world "alpha" :capabilities (list capability)))))
         (application (apply #'make-application profile
                             (st-assemble-profile-configuration
                              profile
                              :reader (lambda () (append (fk-database-pairs profile)
                                                         (st-allowing-insecure pairs))))
                             :clock (fk-clock world)
                             :random-octets (fk-random world)
                             :lock-function (fk-lock-function world)
                             :listen-function (fk-listen-function listener)
                             :on-event (st-without-insecure-warning
                                        pairs (fk-recording-on-event world))
                             (append (and base (list :base base))
                                     (and build-version (list :build-version build-version))))))
    (setf (fk-world-application world) application
          (fk-listener-world listener) world)
    (values world application listener)))

(defun oa-refused (component &rest arguments)
  "Start the application OA-SETUP makes of ARGUMENTS and check that it was
refused as openapi_invalid against COMPONENT before anything was constructed,
opened or bound. The report of the refusal."
  (multiple-value-bind (world application listener) (apply #'oa-setup arguments)
    (is eq :stopped (start-application! application))
    (is equal (list (cons component "openapi_invalid"))
        (final-report-failures (application-final-report application)))
    (is equal '() (fk-world-constructions world))
    (is equal '() (remove :lock (fk-events world) :key #'second)
        "no service was constructed, preflighted or started")
    (is = 0 (fk-listener-binds listener) "the listen function was not called")
    (let ((fields (fk-refusal-event world)))
      (is equal "openapi_invalid" (fk-field fields "reason"))
      (is equal component (fk-field fields "component"))
      (false (fk-text-in-reports? world application "SECRET"))
      (false (fk-text-in-reports? world application "/api/v1/alpha"))
      (false (fk-text-in-reports? world application "~1api~1v1"))
      (fk-field fields "report"))))

(define-test a-start-whose-document-does-not-match-its-routes-never-listens
  (let ((report (oa-refused "alpha" :capability (oa-capability
                                                 "alpha" :fragment (oa-good-fragment
                                                                    "alpha" :template "/y")))))
    (true (search "undocumented-route" report) "~A" report)
    (true (search "alpha.x" report) "~A" report)))

(define-test a-start-with-a-bad-fragment-is-refused
  (flet ((report (fragment)
           (oa-refused "alpha" :capability (oa-capability "alpha" :fragment fragment))))
    (true (search "fragment-unreadable" (report (lambda () (error "SECRET")))))
    (true (search "fragment-invalid"
                  (report (lambda () (octets-of-text (fragment-text "SECRET!"))))))
    (true (search "capability-mismatch" (report (oa-good-fragment "beta"))))))

(defun oa-required-fragment ()
  "A fragment that says GET /x needs authentication, which the manifest does not."
  (manifest-fragment-octets
   "alpha"
   (list :operations (list (fk-operation "alpha" "/x"
                                         :operation-id "alpha.x"
                                         :request '(:authentication :required))))))

(define-test a-start-with-a-composition-fault-names-the-capability
  (let ((report (oa-refused "alpha" :capability (oa-capability
                                                 "alpha" :fragment #'oa-required-fragment))))
    (true (search "security-mismatch" report) "~A" report)
    (true (search "/security" report) "~A" report)))

(defun oa-dangling-fragment ()
  "A fragment whose answer refers to a response that is nowhere, so that the
composition fails at a pointer of the composed document."
  (octets-of-text
   "{\"x-konbini-fragment\":1,\"capability\":\"alpha\",\"tags\":[{\"name\":\"alpha\"}],
     \"paths\":{\"/x\":{\"get\":{\"operationId\":\"alpha.x\",\"tags\":[\"alpha\"],\"security\":[],
     \"responses\":{\"200\":{\"$ref\":\"#/components/responses/alpha.gone\"}}}}}}"))

(define-test a-report-of-a-composed-pointer-holds-no-mount
  (let ((report (oa-refused "alpha" :capability (oa-capability
                                                 "alpha" :fragment #'oa-dangling-fragment))))
    (true (search "unresolved-reference" report) "~A" report)
    (true (search "/paths/{mount}~1x/get/responses/200" report) "~A" report)))

(defun base-with (path method operation)
  "The octets of the application's base with OPERATION added as METHOD of PATH."
  (let* ((base (konbini.lib.json:parse-json (application-base-document))))
    (labels ((with (object name value)
               (konbini.lib.json:json-object-from-alist
                (append (remove name (konbini.lib.json:json-object-members object)
                                :key #'car :test #'string=)
                        (list (cons name value)))))
             (get-member (object name)
               (values (konbini.lib.json:json-object-get object name))))
      (let ((paths (get-member base "paths")))
        (octets-of-text
         (konbini.lib.openapi:canonical-json
          (with base "paths"
                (with paths path (with (get-member paths path) method operation)))))))))

(define-test a-start-whose-base-has-an-operation-the-application-does-not-is-refused
  "The composition compares only the fragments' operations: the join of the
route table and the application's own routes with the whole document."
  (let ((report (oa-refused
                 "application"
                 :base (base-with "/health" "head"
                                  (%json "operationId" "operational.healthHead"
                                         "security" (%json-list '())
                                         "responses"
                                         (%json "200" (%json "description" "x")))))))
    (true (search "documented-route-missing" report) "~A" report)))

(define-test a-start-with-a-bad-base-is-refused-against-the-application
  (true (search "base-unreadable" (oa-refused "application" :base (octets-of-text "{"))))
  (true (search "base-invalid" (oa-refused "application" :base (octets-of-text "{}")))))

(define-test make-application-checks-the-base-and-the-build-version
  (fail (oa-setup :base "text") type-error)
  (fail (oa-setup :build-version "") type-error)
  (fail (oa-setup :build-version 3) type-error))

;;; GET /openapi.json

(defun oa-ask (application &rest arguments &key (method :get) headers)
  (declare (ignore arguments))
  (handle-request! application method "/openapi.json" :headers headers))

(defun oa-header (response name)
  (getf (second response) name))

(defun oa-document (response)
  (konbini.lib.json:parse-json (third response)))

(defun oa-at (object &rest names)
  "The value at NAMES, one inside the other, in OBJECT, or NIL."
  (if (endp names)
      object
      (multiple-value-bind (value present?)
          (konbini.lib.json:json-object-get object (first names))
        (and present? (apply #'oa-at value (rest names))))))

(define-test openapi-json-is-the-composed-document-with-its-digest
  (multiple-value-bind (world application) (oa-setup)
    (declare (ignore world))
    (is eq :running (start-application! application))
    (let* ((response (oa-ask application))
           (document (oa-document response)))
      (is = 200 (first response))
      (is equal "application/json" (oa-header response :content-type))
      (is equal "no-cache" (oa-header response :cache-control))
      (true (oa-header response :x-request-id))
      (is equal (format nil "\"~A\"" (konbini.lib.openapi:canonical-digest document))
          (oa-header response :etag))
      (is equalp (octets-of-text (konbini.lib.openapi:canonical-json document)) (third response))
      (is equal "0.0.0-dev" (oa-at document "info" "version"))
      (true (oa-at document "paths" "/health/ready" "get"))
      (true (oa-at document "paths" "/openapi.json" "get"))
      (true (oa-at document "paths" "/api/v1/alpha/x" "get" "responses" "503")))
    (stop-application! application)))

(define-test openapi-json-says-the-build-version
  (multiple-value-bind (world application) (oa-setup :build-version "1.2.3")
    (declare (ignore world))
    (start-application! application)
    (is equal "1.2.3" (oa-at (oa-document (oa-ask application)) "info" "version"))
    (stop-application! application)))

(define-test openapi-json-composes-once
  (let ((calls (list 0)))
    (multiple-value-bind (world application)
        (oa-setup :capability (oa-capability "alpha"
                                             :fragment (lambda ()
                                                         (incf (car calls))
                                                         (funcall (oa-good-fragment "alpha")))))
      (declare (ignore world))
      (start-application! application)
      (dotimes (n 3) (oa-ask application))
      (is = 1 (car calls))
      (stop-application! application))))

(define-test openapi-json-answers-304-to-a-matching-if-none-match
  (multiple-value-bind (world application) (oa-setup)
    (declare (ignore world))
    (start-application! application)
    (let ((tag (oa-header (oa-ask application) :etag)))
      (dolist (value (list tag (format nil "W/~A" tag) "*" (format nil "\"other\", ~A" tag)))
        (let ((response (oa-ask application :headers (list (cons "if-none-match" value)))))
          (is = 304 (first response) "~A" value)
          (is eq nil (third response))
          (is equal tag (oa-header response :etag))
          (is equal "no-cache" (oa-header response :cache-control))
          (true (oa-header response :x-request-id))))
      (is = 200 (first (oa-ask application :headers '(("if-none-match" . "\"other\""))))))
    (stop-application! application)))

(define-test openapi-json-takes-get-and-head-alone
  (multiple-value-bind (world application) (oa-setup)
    (declare (ignore world))
    (start-application! application)
    (dolist (method '(:post :put :delete :options))
      (let ((response (oa-ask application :method method)))
        (is = 405 (first response) "~A" method)
        (is equal "GET, HEAD" (oa-header response :allow))))
    (stop-application! application)))

(defun oa-without-id (headers)
  "The header plist HEADERS without X-Request-ID."
  (serapeum:nlet next ((rest headers) (kept '()))
    (cond ((endp rest) (nreverse kept))
          ((eq :x-request-id (first rest)) (next (cddr rest) kept))
          (t (next (cddr rest) (list* (second rest) (first rest) kept))))))

(defun oa-check-head (application path status &key headers)
  "Check that HEAD of PATH is GET of PATH with no body, and that both answer
STATUS."
  (let ((get (handle-request! application :get path :headers headers))
        (head (handle-request! application :head path :headers headers)))
    (is = status (first get) "GET ~A" path)
    (is = status (first head) "HEAD ~A" path)
    (is equal (oa-without-id (second get)) (oa-without-id (second head)) "HEAD ~A" path)
    (true (getf (second head) :x-request-id) "HEAD ~A" path)
    (is equal "" (third head) "HEAD ~A" path)))

(define-test head-on-the-applications-own-routes-is-the-get-without-its-body
  (multiple-value-bind (world application) (oa-setup)
    (declare (ignore world))
    (oa-check-head application "/health/ready" 503)
    ;; the Problem's body names the request, so only the GET has one to compare
    (let ((head (handle-request! application :head "/openapi.json")))
      (is = 503 (first head))
      (is equal "1" (oa-header head :retry-after))
      (is equal "" (third head)))
    (start-application! application)
    (oa-check-head application "/health" 200)
    (oa-check-head application "/health/ready" 200)
    (oa-check-head application "/openapi.json" 200)
    (oa-check-head application "/openapi.json" 304
                   :headers (list (cons "if-none-match" "*")))
    (stop-application! application)))

(defun oa-documented-status? (document path status)
  "True when the GET of PATH in DOCUMENT names STATUS among its responses."
  (and (oa-at document "paths" path "get" "responses" (princ-to-string status)) t))

(define-test each-operational-route-documents-what-it-can-answer
  "A request the application refuses before it looks at the path is answered on
these routes too."
  (multiple-value-bind (world application) (oa-setup)
    (declare (ignore world))
    (start-application! application)
    (let ((document (oa-document (oa-ask application))))
      (dolist (path '("/health" "/health/ready" "/openapi.json"))
        (let ((refused (handle-request! application :get path
                                        :headers '(("content-length" . "x"))))
              (large (handle-request! application :unknown "" :server-status 431))
              (failed (handle-request! application :get path :server-status 500)))
          (is = 400 (first refused) "~A" path)
          (is = 431 (first large) "~A" path)
          (is = 500 (first failed) "~A" path)
          (true (oa-documented-status? document path 400) "400 of ~A" path)
          (true (oa-documented-status? document path 431) "431 of ~A" path)
          (true (oa-documented-status? document path 500) "500 of ~A" path))))
    (stop-application! application)))

(define-test the-base-says-what-a-session-and-the-document-tag-need
  (let* ((base (konbini.lib.json:parse-json (application-base-document)))
         (cookie (oa-at base "components" "securitySchemes" "sessionCookie" "description"))
         (shared (oa-at base "components" "headers" "ETag" "description"))
         (own (oa-at base "paths" "/openapi.json" "get" "responses" "200" "headers" "ETag"
                     "description")))
    (true (search "X-CSRF-Token" cookie) "~A" cookie)
    (true (search "Origin" cookie) "~A" cookie)
    (false (search "document" shared) "~A" shared)
    (true (search "sha256:" own) "~A" own)))

(define-test the-bases-shared-values-are-those-of-the-code-and-adr-0004
  (let ((base (konbini.lib.json:parse-json (application-base-document))))
    (flet ((schema (name)
             (oa-at base "components" "parameters" "PageLimit" "schema" name)))
      (is eql 1 (schema "minimum"))
      (is eql konbini.lib.http:+page-limit-maximum+ (schema "maximum"))
      (is eql konbini.lib.http:+page-limit-default+ (schema "default")))
    (is equal '("apiKey" "cookie" "__Host-konbini_session")
        (mapcar (lambda (name)
                  (oa-at base "components" "securitySchemes" "sessionCookie" name))
                '("type" "in" "name")))))

(define-test openapi-json-before-the-document-exists-is-service-unavailable
  (multiple-value-bind (world application) (oa-setup)
    (declare (ignore world))
    (let ((response (oa-ask application)))
      (is = 503 (first response))
      (is equal "1" (oa-header response :retry-after))
      (is equal "application/problem+json" (oa-header response :content-type))
      (true (search "\"service_unavailable\"" (third response))))))

(define-test openapi-json-does-not-go-through-the-admission-gate
  "ADR 0007 AC 43, the document part: the gate closed, before APP-04 and after
the drain, or full."
  (multiple-value-bind (world application listener)
      (oa-setup :pairs '(("KONBINI_APPLICATION_REQUEST_MAX_IN_FLIGHT" . "1")))
    (declare (ignore world))
    (let ((before-app-04 '()))
      (setf (fk-listener-on-bind listener)
            (lambda (bound)
              (declare (ignore bound))
              (setf before-app-04 (list (fk-gate-open? application) (oa-ask application)))))
      (is eq :running (start-application! application))
      (destructuring-bind (open? response) before-app-04
        (false open?)
        (is = 200 (first response))))
    (let ((gate (fk-gate application)))
      (true (admit-request! gate))
      (is = 200 (first (oa-ask application)))
      (is = 503 (first (handle-request! application :get "/api/v1/alpha/x"))) 
      (is = 1 (application-in-flight application) "the document is not counted")
      (release-request! gate))
    (stop-application! application)
    (is eq :stopped (application-state application))
    (is = 200 (first (oa-ask application)))))

(define-test openapi-json-holds-nothing-of-a-disabled-capability
  (multiple-value-bind (world profile application)
      (fk-setup :names '("alpha" "beta")
                :providers (lambda (world) (fk-all-providers world))
                :pairs (list (cons (service-enabled-key "beta") "false")))
    (declare (ignore world profile))
    (is eq :running (start-application! application))
    (let ((document (oa-document (oa-ask application))))
      (true (oa-at document "paths" "/api/v1/alpha/x"))
      (false (oa-at document "paths" "/api/v1/beta/x")))
    (stop-application! application)))

;;; What a report names

(define-test a-report-of-a-composed-pointer-masks-whole-mounts-only
  (let ((mounts (konbini.lib.http:validate-mounts
                 '((:a . "/api/v1/read") (:b . "/api/v1/reader"))))
        ;; no configuration can nest two mounts: made directly, to pin that
        ;; the longest is the one masked
        (nested (konbini.lib.http::%make-mount-map
                 '((:a . "/api/v1") (:b . "/api/v1/x")))))
    (flet ((masked (pointer &optional (map mounts))
             (konbini.app::%masked-pointer pointer map)))
      (is string= "/paths/{mount}~1x/get" (masked "/paths/~1api~1v1~1reader~1x/get"))
      (is string= "/paths/{mount}~1x/get" (masked "/paths/~1api~1v1~1read~1x/get"))
      (is string= "/paths/{mount}/get" (masked "/paths/~1api~1v1~1read/get"))
      (is string= "/paths/{mount}" (masked "/paths/~1api~1v1~1read"))
      (is string= "/paths/~1api~1v1~1readers~1x" (masked "/paths/~1api~1v1~1readers~1x"))
      (is string= "/x/~1api~1v1~1read" (masked "/x/~1api~1v1~1read"))
      (is string= "/paths/{mount}~1y" (masked "/paths/~1api~1v1~1x~1y" nested)))))

(defun oa-fragment-text (members)
  "The octets of a fragment of alpha that documents GET /x as alpha.x with the
JSON text MEMBERS as the further members of its 200."
  (octets-of-text
   (format nil "{\"x-konbini-fragment\":1,\"capability\":\"alpha\",
     \"tags\":[{\"name\":\"alpha\"}],
     \"paths\":{\"/x\":{\"get\":{\"operationId\":\"alpha.x\",\"tags\":[\"alpha\"],
     \"security\":[],\"responses\":{\"200\":{~A}}}}}}" members)))

(defun oa-start-with-fragment (octets)
  "The report of the start refused for the fragment OCTETS."
  (oa-refused "alpha" :capability (oa-capability "alpha" :fragment (lambda () octets))))

(define-test a-fragment-with-a-number-that-cannot-be-written-is-refused-against-it
  (let ((report (oa-start-with-fragment
                 (oa-fragment-text
                  "\"description\":\"d\",\"content\":{\"text/plain\":{\"schema\":
                   {\"type\":\"integer\"},\"example\":123456789012345678901234567890}}"))))
    (true (search "number-out-of-range" report) "~A" report)))

(define-test make-application-refuses-a-build-version-that-cannot-be-written
  (fail (oa-setup :build-version (string (code-char #xD800))) type-error))

(define-test a-report-of-a-bad-fragment-names-the-pointer
  (let ((report (oa-start-with-fragment
                 (octets-of-text
                  "{\"x-konbini-fragment\":1,\"capability\":\"alpha\",\"tags\":[],
                   \"paths\":{},\"bogus\":1}"))))
    (true (search "at \"/bogus\"" report) "~A" report)))

(define-test the-served-document-is-utf-8
  (multiple-value-bind (world application)
      (oa-setup :capability (oa-capability
                             "alpha" :fragment (lambda ()
                                                 (oa-fragment-text
                                                  (format nil "\"description\":\"~C~C\""
                                                          (code-char #xE9)
                                                          (code-char #x20AC))))))
    (declare (ignore world))
    (is eq :running (start-application! application))
    (true (search (coerce #(#xC3 #xA9 #xE2 #x82 #xAC) '(vector (unsigned-byte 8)))
                  (third (oa-ask application))))
    (stop-application! application)))

(define-test a-refused-start-serves-no-document
  (multiple-value-bind (world application)
      (oa-setup :capability (oa-capability "alpha" :fragment (oa-good-fragment "beta")))
    (declare (ignore world))
    (is eq :stopped (start-application! application))
    (is = 503 (first (oa-ask application)))))

(define-test a-start-whose-fragment-renames-an-operation-is-refused
  (let ((report (oa-start-with-fragment
                 (manifest-fragment-octets
                  "alpha" (list :operations (list (fk-operation "alpha" "/x"
                                                                :operation-id "alpha.other")))))))
    (true (search "operation-contract-mismatch" report) "~A" report)
    (true (search "get alpha.x" report) "~A" report)))

;;; Composing a profile's document, and what `make check-openapi` asks of it

(defun cp-spine ()
  (konbini.app.spine:make-spine-profile))

(define-test the-composed-document-of-a-profile-is-the-one-a-start-serves
  (call-with-spine-directory
   (lambda (directory)
     (let* ((path (concatenate 'string directory "app.db")))
       (spine-migrate! path)
       (let ((application (spine-application path)))
         (is eq :running (start-application! application))
         (is equalp (third (handle-request! application :get "/openapi.json"))
             (octets-of-text
              (konbini.lib.openapi:canonical-json
               (compose-profile-document (cp-spine) '(:spine-store :spine-echo) "0.0.0-dev"))))
         (stop-application! application))))))

(define-test compose-profile-document-takes-mounts-and-leaves-out-the-disabled
  (let ((document (compose-profile-document (cp-spine) '(:spine-store) "1.0.0"
                                            :mounts '((:spine-store . "/api/v1/store")))))
    (true (oa-at document "paths" "/api/v1/store/hold-connection"))
    (false (oa-at document "paths" "/api/v1/spine-echo/ping"))
    (is equal "1.0.0" (oa-at document "info" "version")))
  (fail (compose-profile-document (cp-spine) '(:spine-echo) "1.0.0") 'activation-invalid)
  (fail (compose-profile-document (cp-spine) '(:spine-store :nothing) "1.0.0")
      'activation-invalid))

(define-test profile-enablements-are-the-legal-ones
  (is equal '((:spine-store :spine-echo) (:spine-store)) (profile-enablements (cp-spine))))

(define-test the-spine-has-no-publication-fault
  (is equal '()
      (mapcar (lambda (fault)
                (list (publication-fault-enabled fault) (publication-fault-reason fault)
                      (publication-fault-pointer fault) (publication-fault-detail fault)))
              (profile-publication-faults
               (cp-spine) "0.0.0-dev"
               :own-response-exempt '("spine-echo.exhaust" "spine-echo.exhaustHeap"
                                      "spine-echo.exhaustHeapSlowly")))))

(defun cp-clashing-profile ()
  "A profile whose two fragments are each good and do not compose: both declare
the tag shared."
  (flet ((service (name)
           (make-service-spec
            :id (fk-id name) :constructor #'identity
            :capabilities
            (list (make-capability-spec
                   :id (fk-id name) :default-mount (format nil "/api/v1/~A" name)
                   :manifest (lambda () (list :operations '()))
                   :fragment (lambda ()
                               (octets-of-text
                                (format nil "{\"x-konbini-fragment\":1,\"capability\":~S,~
                                             \"tags\":[{\"name\":\"shared\"}],\"paths\":{}}"
                                        name))))))))
    (make-profile :id :clash :services (list (service "a") (service "b")))))

(define-test a-profile-whose-fragments-do-not-compose-has-a-publication-fault
  "CHECK-PROFILE-DOCUMENTS takes each fragment alone and passes it; only the
composition of an enablement finds the clash (the WP19 review's hole)."
  (let ((profile (cp-clashing-profile)))
    (is eq profile (check-profile-documents profile))
    (is equal '((("a" "b") :duplicate-tag "capability b shared"))
        (mapcar (lambda (fault)
                  (list (publication-fault-enabled fault) (publication-fault-reason fault)
                        (publication-fault-detail fault)))
                (profile-publication-faults profile "0.0.0-dev")))))

(define-test the-publication-rules-reach-the-profiles-faults
  "Without the exemptions, the three operations that end the process have no
response of their own where their service is enabled; an exemption that names
no operation is a fault too."
  (flet ((faults (&rest exempt)
           (mapcar (lambda (fault)
                     (list (publication-fault-enabled fault) (publication-fault-reason fault)))
                   (profile-publication-faults (cp-spine) "0.0.0-dev"
                                               :own-response-exempt exempt))))
    (is equal (make-list 3 :initial-element '(("spine-store" "spine-echo") :no-own-response))
        (faults))
    (is equal '((nil :unused-exemption))
        (faults "spine-echo.exhaust" "spine-echo.exhaustHeap" "spine-echo.exhaustHeapSlowly"
                "spine-echo.nothing"))))

(defun pf-profile (&rest services)
  (make-profile :id :cp :services services))

(defun pf-service (name &key depends (required? nil) (template "/x") documented fragment)
  "A service of one capability NAME that answers GET TEMPLATE and documents
DOCUMENTED, else it, unless FRAGMENT is the text of another."
  (make-service-spec
   :id (fk-id name) :constructor #'identity :required? required?
   :depends-on (mapcar #'fk-id depends)
   :capabilities
   (list (make-capability-spec
          :id (fk-id name) :default-mount (format nil "/api/v1/~A" name)
          :manifest (lambda () (fk-manifest name (lambda (service context)
                                                   (declare (ignore service context)))))
          :fragment (if fragment
                        (lambda () (octets-of-text fragment))
                        (oa-good-fragment name :template (or documented template)))))))

(define-test an-enablement-without-a-dependency-is-not-listed
  (is equal '((:a :b) (:a) ())
      (profile-enablements (pf-profile (pf-service "a") (pf-service "b" :depends '("a"))))))

(define-test a-route-mismatch-is-a-fault-that-names-the-route
  (is equal '((("a") :undocumented-route "get a.x") (nil nil nil))
      (let ((faults (profile-publication-faults
                     (pf-profile (pf-service "a" :required? t :documented "/y")) "1")))
        (append (mapcar (lambda (fault)
                          (list (publication-fault-enabled fault) (publication-fault-reason fault)
                                (publication-fault-detail fault)))
                        faults)
                '((nil nil nil))))))

(define-test a-document-that-cannot-be-written-is-a-fault
  (let ((faults (profile-publication-faults
                 (pf-profile
                  (pf-service "a" :required? t
                                  :fragment "{\"x-konbini-fragment\":1,\"capability\":\"a\",\"tags\":[],\"paths\":{},\"components\":{\"schemas\":{\"a.N\":{\"const\":1152921504606846976}}}}"))
                 "1")))
    (is = 1 (length faults))
    (is eq 'konbini.app:profile-documents-invalid (publication-fault-reason (first faults)))
    (true (search "number-out-of-range" (publication-fault-detail (first faults))))))
