(in-package #:konbini.lib.openapi.tests)

;;;; Composition (ADR 0008, "Composition and boot contract"; AC 3 to 7).

(defun compose-policy (request)
  "The plainest policy that the :REQUEST declaration REQUEST allows."
  (if (eq :none (getf request :authentication)) :public '(:authentication)))

(defun compose-table (bindings operations)
  "A mount map of BINDINGS and the route table of OPERATIONS, an alist from a
capability to a list of (METHOD TEMPLATE OPERATION-ID . REQUEST): two values."
  (let ((mounts (konbini.lib.http:validate-mounts bindings)))
    (values mounts
            (konbini.lib.http:compose-route-table
             mounts
             (mapcar (lambda (entry)
                       (cons (car entry)
                             (konbini.lib.http:read-route-manifest
                              (list :operations
                                    (mapcar (lambda (operation)
                                              (destructuring-bind (method template id . request)
                                                  operation
                                                (list* :method method :template template
                                                       :operation-id id :kind :normal
                                                       :policy (compose-policy request)
                                                       :contract "c"
                                                       :handler-factory (constantly nil)
                                                       (and request (list :request request)))))
                                            (cdr entry))))))
                     operations)))))

(define-test two-fragments-that-define-one-tag-differently-fail-composition
  ;; A composer that merges tags by name, the last one winning, answers a
  ;; document here.
  (multiple-value-bind (mounts table)
      (compose-table '((:archives . "/api/v1/archives") (:reader . "/api/v1/reader"))
                     '((:archives (:get "/bookmarks" "archives.listBookmarks"))
                       (:reader (:get "/articles" "reader.listArticles"))))
    (flet ((fragment (capability tag-description path id)
             (check-fragment
              (read-source
               (join-lines
                (list "x-konbini-fragment: 1"
                      (format nil "capability: ~A" capability)
                      (format nil "tags: [{name: Library, description: ~A}]" tag-description)
                      "paths:"
                      (format nil "  ~A:" path)
                      "    get:"
                      (format nil "      operationId: ~A" id)
                      "      tags: [Library]"
                      "      security: [{session: []}, {bearer: []}]"
                      "      responses:"
                      "        \"200\": {description: ok}"))))))
      (let ((condition
              (handler-case
                  (progn (compose (check-base (read-source (base-source)))
                                  (list (fragment "reader" "Things to read" "/articles"
                                                  "reader.listArticles")
                                        (fragment "archives" "Things kept" "/bookmarks"
                                                  "archives.listBookmarks"))
                                  mounts table :version "0.0.0-dev")
                         nil)
                (composition-failed (condition) condition))))
        (true condition)
        (when condition
          (is eq :duplicate-tag (composition-failed-reason condition))
          (is equal "reader" (composition-failed-capability condition))
          (is equal "Library" (composition-failed-detail condition)))))))

;;; Fixtures: a base and fragments written as sources, and the manifests that
;;; go with them. A source is block YAML at the root and flow YAML inside.

(defparameter *compose-response-names*
  '("MalformedRequestResponse" "UnauthorizedResponse" "ForbiddenResponse" "NotAcceptableResponse"
    "PayloadTooLargeResponse" "UnsupportedMediaTypeResponse" "ValidationErrorResponse"
    "PreconditionRequiredResponse" "RateLimitedResponse"
    "RequestHeaderFieldsTooLargeResponse" "InternalErrorResponse"))

(defun compose-base-operation (id &optional callback-id)
  "The path item of a base operation ID; with CALLBACK-ID it has a callback
whose operation has that identifier."
  (format nil "{get: {operationId: ~A, tags: [Operations], security: [], responses: {\"200\": {description: ok}}~@[, callbacks: {c: {e: {post: {operationId: ~A}}}}~]}}" id callback-id))

(defparameter *compose-shared-key*
  "  parameters: {IdempotencyKey: {name: Idempotency-Key, in: header, required: false, schema: {type: string, minLength: 1, maxLength: 128}}}"
  "The section of a base that has the shared parameter of an idempotency key.")

(defun compose-base-source (&key (info "info: {title: Konbini, version: \"0.0.0-base\", description: d}")
                                 (tags "tags: [{name: Operations}]")
                                 (health (compose-base-operation "operational.health"))
                                 (schemas "") (responses "") (schemes "") schemes-first
                                 (sections '()))
  (join-lines
   (append
    (list "openapi: \"3.1.2\"" info)
    (and tags (list tags))
    (list "paths:"
          (format nil "  /health: ~A" health)
          (format nil "  /health/ready: ~A" (compose-base-operation "operational.ready"))
          (format nil "  /openapi.json: ~A" (compose-base-operation "operational.openapi"))
          "components:")
    (let ((named (list (format nil "  schemas: {Problem: {type: object}, Uuid: {type: string}, RequestId: {type: string}, HealthLive: {type: object}, HealthReady: {type: object}, HealthNotReady: {type: object}~A}" schemas)
                       (format nil "  responses: {ProblemResponse: {description: problem}, NotFoundResponse: {description: none}, MethodNotAllowedResponse: {description: none}, ServiceUnavailableResponse: {description: unavailable, headers: {Retry-After: {schema: {type: integer}}}, content: {application/problem+json: {schema: {$ref: \"#/components/schemas/Problem\"}}}}, RateLimitedResponse: {description: added, headers: {Retry-After: {schema: {type: integer}}}}, ~{~A: {description: added}~^, ~}~A}"
                  (remove "RateLimitedResponse" *compose-response-names* :test #'string=)
                  responses)))
          (secured (format nil "  securitySchemes: {session: {type: apiKey, name: sid, in: cookie}, bearer: {type: http, scheme: bearer}~A}" schemes)))
      (if schemes-first
          (cons secured named)
          (append named (list secured))))
    sections)))

(defun compose-base (&rest arguments)
  (check-base (read-source (apply #'compose-base-source arguments))))

(defun compose-op (id &key (tag "Archives") (security "[{session: []}, {bearer: []}]")
                           (responses "{\"200\": {description: ok}}") extra)
  "The flow source of an operation."
  (format nil "{operationId: ~A, tags: [~A]~@[, security: ~A~]~@[, responses: ~A~]~@[, ~A~]}"
          id tag security responses extra))

(defun compose-body (media-type)
  "The flow source of a requestBody member of MEDIA-TYPE."
  (format nil "requestBody: {content: {~A: {schema: {type: object}}}}" media-type))

(defun compose-if-match (&optional (name "If-Match") (required "true"))
  (format nil "{name: ~A, in: header, required: ~A, schema: {type: string}}" name required))

(defun compose-members (&rest members)
  "The MEMBERS that are not NIL, as more members of a flow object, or NIL."
  (and (some #'identity members)
       (format nil "~{~A~^, ~}" (remove nil members))))

(defun compose-source (capability &key (tags "[{name: Archives}]") (paths "{}") components)
  (join-lines
   (append (list "x-konbini-fragment: 1"
                 (format nil "capability: ~A" capability)
                 (format nil "tags: ~A" tags)
                 (format nil "paths: ~A" paths))
           (and components (list (format nil "components: ~A" components))))))

(defstruct (compose-part (:constructor compose-part (capability source operations)))
  capability source operations)

(defun compose-manifest (operations)
  "OPERATIONS, lists (METHOD TEMPLATE ID &key KIND REQUEST), as a manifest."
  (konbini.lib.http:read-route-manifest
   (list :operations
         (mapcar (lambda (operation)
                   (destructuring-bind (method template id &key (kind :normal) request) operation
                     (list* :method method :template template :operation-id id :kind kind
                            :policy (if (eq :administration kind)
                                        '(:permission :admin)
                                        (compose-policy request))
                            :contract "c"
                            :handler-factory (constantly nil)
                            (and request (list :request request)))))
                 operations))))

(defun compose-mounts (capabilities &optional (prefix "/api/v1/"))
  (konbini.lib.http:validate-mounts
   (mapcar (lambda (capability)
             (cons (intern (string-upcase capability) :keyword)
                   (format nil "~A~A" prefix capability)))
           capabilities)))

(defun compose-route-table-of (mounts parts &optional groups)
  (flet ((manifests (parts)
           (mapcar (lambda (part)
                     (cons (intern (string-upcase (compose-part-capability part)) :keyword)
                           (compose-manifest (compose-part-operations part))))
                   (remove-duplicates parts :key #'compose-part-capability :test #'string=
                                            :from-end t))))
    (konbini.lib.http:compose-route-table mounts (manifests parts) :groups (manifests groups))))

(defun compose-fragments (parts)
  (mapcar (lambda (part) (check-fragment (read-source (compose-part-source part)))) parts))

(defun compose-run (parts &key (base (compose-base)) mounts table (version "1.2.3") groups)
  "GROUPS are the parts of the administration groups, mounted at /api/v1/admin."
  (let* ((mounts (or mounts (compose-mounts (remove-duplicates
                                             (append (mapcar #'compose-part-capability parts)
                                                     (and groups (list "admin")))
                                             :test #'string=))))
         (table (or table (compose-route-table-of mounts parts groups))))
    (compose base (compose-fragments parts) mounts table
             :version version :groups (compose-fragments groups))))

(defun compose-outcome (parts &rest arguments)
  "(REASON CAPABILITY POINTER DETAIL) of the refusal, (:COMPARISON REASON), or
:COMPOSED."
  (handler-case (progn (apply #'compose-run parts arguments) :composed)
    (composition-failed (condition)
      (list (composition-failed-reason condition) (composition-failed-capability condition)
            (composition-failed-pointer condition) (composition-failed-detail condition)))
    (comparison-failed (condition)
      (list :comparison (comparison-failed-reason condition)))))

(defun compose-reason (parts &rest arguments)
  (let ((outcome (apply #'compose-outcome parts arguments)))
    (if (consp outcome) (first outcome) outcome)))

(defun compose-one (&key (capability "archives") (tags "[{name: Archives}]")
                         (paths (format nil "{/b: {get: ~A}}" (compose-op "archives.a")))
                         components (operations '((:get "/b" "archives.a"))))
  (compose-part capability
                (compose-source capability :tags tags :paths paths :components components)
                operations))

(defun compose-reader (&key (tags "[{name: Reader}]")
                            (paths (format nil "{/r: {get: ~A}}" (compose-op "reader.a" :tag "Reader")))
                            components (operations '((:get "/r" "reader.a"))))
  (compose-one :capability "reader" :tags tags :paths paths :components components
               :operations operations))

(defun compose-get (value &rest names)
  "The value at NAMES, strings and indexes, in VALUE; :ABSENT when not there."
  (cond ((endp names) value)
        ((stringp (first names))
         (multiple-value-bind (inner found?) (json-object-get value (first names))
           (if found? (apply #'compose-get inner (rest names)) :absent)))
        (t (apply #'compose-get (svref value (first names)) (rest names)))))

(defun compose-names (value &rest names)
  (let ((object (apply #'compose-get value names)))
    (if (eq object :absent) :absent (mapcar #'car (json-object-members object)))))

(defun compose-ordered= (left right)
  "JSON equality with the order of members."
  (cond ((json-object? left)
         (and (json-object? right)
              (let ((a (json-object-members left))
                    (b (json-object-members right)))
                (and (= (length a) (length b))
                     (every (lambda (x y)
                              (and (string= (car x) (car y)) (compose-ordered= (cdr x) (cdr y))))
                            a b)))))
        ((json-array? left)
         (and (json-array? right) (= (length left) (length right))
              (every #'compose-ordered= left right)))
        (t (equal left right))))

;;; The four fake capabilities

(defun compose-accounts ()
  (compose-part
   "accounts"
   (compose-source
    "accounts" :tags "[{name: Accounts, description: People}]"
    :paths (format nil "{/sessions: {post: ~A}, /sessions/current: {delete: ~A}}"
                   (compose-op "accounts.signIn" :tag "Accounts" :security "[]"
                               :extra (compose-body "application/json"))
                   (compose-op "accounts.signOut" :tag "Accounts"))
    :components "{schemas: {accounts.Person: {type: object}}}")
   '((:post "/sessions" "accounts.signIn" :request (:authentication :none :body :json))
     (:delete "/sessions/current" "accounts.signOut"))))

(defun compose-archives ()
  (compose-part
   "archives"
   (compose-source
    "archives" :tags "[{name: Archives, description: Saved}, {name: Labels}]"
    :paths (format nil "{/bookmarks: {get: ~A, head: ~A}, \"/bookmarks/{bookmark_id}\": {parameters: [{name: bookmark_id, in: path, required: true, schema: {type: string}}], patch: ~A}}"
                   (compose-op "archives.listBookmarks"
                               :responses "{\"200\": {$ref: \"#/components/responses/archives.Page\"}, \"409\": {$ref: \"#/components/responses/ProblemResponse\"}}")
                   (compose-op "archives.probeBookmarks")
                   (compose-op "archives.changeBookmark" :tag "Labels"
                               :extra (format nil "~A, parameters: [~A]"
                                              (compose-body "application/merge-patch+json")
                                              (compose-if-match))))
    :components "{schemas: {archives.Bookmark: {type: object, properties: {tags: {type: array, items: {type: string}}}}}, responses: {archives.Page: {description: A page, content: {application/json: {schema: {$ref: \"#/components/schemas/archives.Bookmark\"}, examples: {one: {value: {$ref: not-a-reference}}}}, application/problem+json: {schema: {$ref: \"#/components/schemas/Problem\"}}}}}}")
   '((:get "/bookmarks" "archives.listBookmarks")
     (:head "/bookmarks" "archives.probeBookmarks")
     (:patch "/bookmarks/{bookmark_id}" "archives.changeBookmark"
      :request (:validator :required :body :merge-patch)))))

(defun compose-reader-full ()
  (compose-part
   "reader"
   (compose-source
    "reader" :tags "[{name: Reader}]"
    :paths (format nil "{/articles: {get: ~A}, /export: {get: ~A}}"
                   (compose-op "reader.listArticles" :tag "Reader")
                   (compose-op "reader.export" :tag "Reader" :responses nil))
    :components "{parameters: {reader.Limit: {name: limit, in: query, schema: {type: integer}}}}")
   '((:get "/articles" "reader.listArticles")
     (:get "/export" "reader.export" :kind :non-json))))

(defun compose-weather ()
  (compose-part
   "weather"
   (compose-source
    "weather" :tags "[{name: Weather}]"
    :paths (format nil "{/cities: {get: ~A}}"
                   (compose-op "weather.listCities" :tag "Weather" :security "[]"))
    :components "{headers: {weather.Age: {schema: {type: integer}}}, schemas: {weather.City: {type: object}}}")
   '((:get "/cities" "weather.listCities" :request (:authentication :none)))))

(defun compose-four ()
  (list (compose-accounts) (compose-archives) (compose-reader-full) (compose-weather)))

(defparameter *compose-added*
  '(("400" "MalformedRequestResponse" :always)
    ("401" "UnauthorizedResponse" :authenticated-or-budgeted)
    ("403" "ForbiddenResponse" :always)
    ("406" "NotAcceptableResponse" :json-kind)
    ("413" "PayloadTooLargeResponse" :always)
    ("415" "UnsupportedMediaTypeResponse" :body)
    ("422" "ValidationErrorResponse" :always)
    ("428" "PreconditionRequiredResponse" :validator)
    ("429" "RateLimitedResponse" :authenticated-or-budgeted)
    ("431" "RequestHeaderFieldsTooLargeResponse" :always)
    ("500" "InternalErrorResponse" :always)
    ("503" "ServiceUnavailableResponse" :always))
  "The table of the owner's decision 20, as decision 13 of Phase 3 and the
owner on 2027-01-01 (the 431) amend it, written out, so that no test reads it from the code it judges.")

(define-test the-added-responses-are-those-of-the-table
  (is equal *compose-added* +added-responses+))

(defun compose-ref (component)
  (json-object "$ref" (format nil "#/components/responses/~A" component)))

(defun compose-statuses (document path method)
  (compose-names document "paths" path method "responses"))

;;; The shape of the answer

(defparameter *compose-expected*
  "openapi: \"3.1.2\"
info: {title: Konbini, version: \"9.9\", description: d}
tags: [{name: Operations}, {name: Archives}, {name: Weather}]
paths:
  /health: {get: {operationId: operational.health, tags: [Operations], security: [], responses: {\"200\": {description: ok}}}}
  /health/ready: {get: {operationId: operational.ready, tags: [Operations], security: [], responses: {\"200\": {description: ok}}}}
  /openapi.json: {get: {operationId: operational.openapi, tags: [Operations], security: [], responses: {\"200\": {description: ok}}}}
  /api/v1/archives/b: {get: {operationId: archives.a, tags: [Archives], security: [{session: []}, {bearer: []}], responses: {\"200\": {description: ok}, \"400\": {$ref: \"#/components/responses/MalformedRequestResponse\"}, \"401\": {$ref: \"#/components/responses/UnauthorizedResponse\"}, \"403\": {$ref: \"#/components/responses/ForbiddenResponse\"}, \"406\": {$ref: \"#/components/responses/NotAcceptableResponse\"}, \"413\": {$ref: \"#/components/responses/PayloadTooLargeResponse\"}, \"422\": {$ref: \"#/components/responses/ValidationErrorResponse\"}, \"429\": {$ref: \"#/components/responses/RateLimitedResponse\"}, \"431\": {$ref: \"#/components/responses/RequestHeaderFieldsTooLargeResponse\"}, \"500\": {$ref: \"#/components/responses/InternalErrorResponse\"}, \"503\": {$ref: \"#/components/responses/ServiceUnavailableResponse\"}}, summary: s}, summary: item}
  /api/v1/weather/c: {get: {operationId: weather.a, tags: [Weather], security: [], responses: {\"400\": {$ref: \"#/components/responses/MalformedRequestResponse\"}, \"403\": {$ref: \"#/components/responses/ForbiddenResponse\"}, \"406\": {$ref: \"#/components/responses/NotAcceptableResponse\"}, \"413\": {$ref: \"#/components/responses/PayloadTooLargeResponse\"}, \"422\": {$ref: \"#/components/responses/ValidationErrorResponse\"}, \"431\": {$ref: \"#/components/responses/RequestHeaderFieldsTooLargeResponse\"}, \"500\": {$ref: \"#/components/responses/InternalErrorResponse\"}, \"503\": {$ref: \"#/components/responses/ServiceUnavailableResponse\"}}}}
")

(defun compose-small-parts ()
  (list (compose-part
         "weather"
         (compose-source "weather" :tags "[{name: Weather}]"
                         :paths "{/c: {get: {operationId: weather.a, tags: [Weather], security: []}}}"
                         :components "{examples: {weather.E: {value: 1}}, schemas: {weather.City: {type: object}}, links: {weather.L: {operationId: weather.a}}}")
         '((:get "/c" "weather.a" :request (:authentication :none))))
        (compose-one :paths (format nil "{/b: {get: ~A, summary: item}}"
                                    (compose-op "archives.a" :extra "summary: s"))
                     :components "{pathItems: {archives.I: {}}, schemas: {archives.S: {type: string}}}")))

(define-test the-composed-document-has-the-base-then-the-fragments-in-order
  (let* ((document (compose-run (compose-small-parts) :version "9.9"))
         (expected (read-source *compose-expected*)))
    (is equal '("openapi" "info" "tags" "paths" "components") (compose-names document))
    (true (compose-ordered= (compose-get expected "openapi") (compose-get document "openapi")))
    (true (compose-ordered= (compose-get expected "info") (compose-get document "info")))
    (true (compose-ordered= (compose-get expected "tags") (compose-get document "tags")))
    (true (compose-ordered= (compose-get expected "paths") (compose-get document "paths")))
    (is equal '("schemas" "responses" "securitySchemes" "examples" "links" "pathItems")
        (compose-names document "components"))
    (is equal '("Problem" "Uuid" "RequestId" "HealthLive" "HealthReady" "HealthNotReady"
                "archives.S" "weather.City")
        (compose-names document "components" "schemas"))
    (is equal '("weather.E") (compose-names document "components" "examples"))
    (is equal '("archives.I") (compose-names document "components" "pathItems"))
    (is equal '("session" "bearer") (compose-names document "components" "securitySchemes"))))

(define-test the-sections-only-fragments-have-follow-in-the-order-of-the-list
  (let ((document (compose-run (list (compose-one :components "{pathItems: {archives.I: {}}, links: {archives.L: {operationId: archives.a}}, requestBodies: {archives.B: {content: {}}}, parameters: {archives.P: {name: q, in: query, schema: {}}}}")))))
    (is equal '("schemas" "responses" "securitySchemes" "parameters" "requestBodies" "links" "pathItems")
        (compose-names document "components"))))

(define-test a-base-with-no-tags-gets-them-after-its-members
  (let ((document (compose-run (list (compose-one)) :base (compose-base :tags nil))))
    (is equal '("openapi" "info" "paths" "components" "tags") (compose-names document))))

(define-test the-base-alone-composes-with-its-version-replaced
  (let ((document (compose-run '() :version "7")))
    (is equal "7" (compose-get document "info" "version"))
    (is equal '("/health" "/health/ready" "/openapi.json") (compose-names document "paths"))))

(define-test an-info-without-a-version-gets-one
  (let ((document (compose-run '() :base (compose-base :info "info: {title: Konbini}") :version "7")))
    (is equal '("title" "version") (compose-names document "info"))))

(define-test each-fact-of-an-operation-calls-for-its-responses
  (flet ((statuses (request &key (kind :normal) (method :post) (security "[{session: []}, {bearer: []}]"))
           (let* ((name (string-downcase (symbol-name method)))
                  (body (case (getf request :body)
                          (:json (compose-body "application/json"))
                          (:merge-patch (compose-body "application/merge-patch+json"))))
                  (validator (cond ((eq :required (getf request :validator))
                                    (compose-params (compose-if-match)))
                                   ((eq :accepted (getf request :idempotency-key))
                                    (compose-params (compose-key)))))
                  (responses (if (eq :accepted (getf request :idempotency-key))
                                 "{\"200\": {description: ok}, \"409\": {description: conflict}}"
                                 "{\"200\": {description: ok}}"))
                  (part (compose-one :paths (format nil "{/b: {~A: ~A}}" name
                                                    (compose-op "archives.a" :security security
                                                                :responses responses
                                                                :extra (compose-members body validator)))
                                     :operations (list (list method "/b" "archives.a" :kind kind
                                                                                     :request request)))))
             (compose-statuses (compose-run (list part)
                                            :base (compose-base
                                                   :sections (list *compose-shared-key*)))
                               "/api/v1/archives/b" name))))
    (is equal '("200" "400" "403" "406" "413" "422" "431" "500" "503")
        (statuses '(:authentication :none) :security "[]"))
    (is equal '("200" "400" "401" "403" "406" "413" "422" "429" "431" "500" "503")
        (statuses '()))
    (is equal '("200" "400" "403" "406" "413" "415" "422" "431" "500" "503")
        (statuses '(:authentication :none :body :json) :security "[]"))
    ;; a malformed idempotency key is a 422, so an operation with no body has one too
    (is equal '("200" "409" "400" "401" "403" "406" "413" "422" "429" "431" "500" "503")
        (statuses '(:idempotency-key :accepted)))
    ;; an anonymous operation with a budget answers a 401 and a 429
    (is equal '("200" "400" "401" "403" "406" "413" "415" "422" "429" "431" "500" "503")
        (statuses '(:authentication :none :body :json :budget :after-parse) :security "[]"))
    (is equal '("200" "400" "401" "403" "406" "413" "415" "422" "428" "429" "431" "500" "503")
        (statuses '(:validator :required :body :merge-patch) :method :patch))
    (is equal '("200" "400" "401" "403" "413" "422" "428" "429" "431" "500" "503")
        (statuses '(:validator :required) :kind :non-json))))

(define-test an-administration-operation-answers-406
  (let* ((part (compose-part "admin"
                             (compose-source "admin" :tags "[{name: Admin}]"
                                             :paths (format nil "{/b: {get: ~A}}" (compose-op "admin.a" :tag "Admin")))
                             '((:get "/b" "admin.a" :kind :administration))))
         (document (compose-run (list part))))
    (true (member "406" (compose-statuses document "/api/v1/admin/b" "get") :test #'string=))))

(define-test an-added-response-is-a-reference-to-the-component-of-its-status
  (let* ((document (compose-run (compose-four)))
         (responses (compose-get document "paths" "/api/v1/archives/bookmarks/{bookmark_id}" "patch" "responses")))
    (dolist (row *compose-added*)
      (true (compose-ordered= (compose-ref (second row)) (compose-get responses (first row)))
            "~A" (first row)))))

(define-test responses-follow-the-operations-own-and-the-base-gets-none
  (let ((document (compose-run (compose-four))))
    (is equal '("200" "409" "400" "401" "403" "406" "413" "422" "429" "431" "500" "503")
        (compose-statuses document "/api/v1/archives/bookmarks" "get"))
    ;; a declared HEAD has what its facts say
    (is equal '("200" "400" "401" "403" "406" "413" "422" "429" "431" "500" "503")
        (compose-statuses document "/api/v1/archives/bookmarks" "head"))
    ;; an operation with no responses of its own gets the member at its end
    (is equal '("400" "401" "403" "413" "422" "429" "431" "500" "503")
        (compose-statuses document "/api/v1/reader/export" "get"))
    (is equal '("operationId" "tags" "security" "responses")
        (compose-names document "paths" "/api/v1/reader/export" "get"))
    (dolist (path '("/health" "/health/ready" "/openapi.json"))
      (is equal '("200") (compose-statuses document path "get") "~A" path))))

(define-test a-callback-operation-is-given-no-response-and-may-write-its-own
  (let* ((callback "callbacks: {done: {\"{$request.body#/u}\": {post: {operationId: archives.done, tags: [Archives], responses: {\"401\": {description: no}}}}}}")
         (part (compose-one :paths (format nil "{/b: {get: ~A}}" (compose-op "archives.a" :extra callback))))
         (document (compose-run (list part))))
    (is equal '("401")
        (compose-names document "paths" "/api/v1/archives/b" "get" "callbacks" "done"
                       "{$request.body#/u}" "post" "responses"))))

(defun compose-permutations (items)
  (if (endp items)
      (list '())
      (mapcan (lambda (item)
                (mapcar (lambda (rest) (cons item rest))
                        (compose-permutations (remove item items :test #'eq))))
              items)))

(define-test the-answer-does-not-depend-on-the-order-of-the-fragments
  (let* ((parts (compose-four))
         (mounts (compose-mounts '("accounts" "archives" "reader" "weather")))
         (table (compose-route-table-of mounts parts))
         (first-document (compose-run parts :mounts mounts :table table)))
    (dolist (order (compose-permutations parts))
      (true (compose-ordered= first-document (compose-run order :mounts mounts :table table))
            "~{~A ~}" (mapcar #'compose-part-capability order)))
    (is equal '("Operations" "Accounts" "Archives" "Labels" "Reader" "Weather")
        (map 'list (lambda (tag) (compose-get tag "name")) (compose-get first-document "tags")))
    (is equal '("/health" "/health/ready" "/openapi.json" "/api/v1/accounts/sessions"
                "/api/v1/accounts/sessions/current" "/api/v1/archives/bookmarks"
                "/api/v1/archives/bookmarks/{bookmark_id}" "/api/v1/reader/articles"
                "/api/v1/reader/export" "/api/v1/weather/cities")
        (compose-names first-document "paths"))))

(define-test the-answer-shares-nothing-that-can-be-changed-with-the-arguments
  (let* ((parts (compose-four))
         (fragments (compose-fragments parts))
         (base (compose-base))
         (mounts (compose-mounts '("accounts" "archives" "reader" "weather")))
         (document (compose base fragments mounts (compose-route-table-of mounts parts)
                            :version "1"))
         (mine (make-hash-table :test 'eq)))
    (labels ((walk (value visit)
               (funcall visit value)
               (cond ((json-object? value)
                      (dolist (member (json-object-members value)) (walk (cdr member) visit)))
                     ((json-array? value) (map nil (lambda (item) (walk item visit)) value)))))
      (dolist (argument (cons (base-document base) (mapcar #'fragment-document fragments)))
        (walk argument (lambda (value)
                         (when (or (json-object? value) (json-array? value) (stringp value))
                           (setf (gethash value mine) t)))))
      (let ((shared 0))
        (walk document (lambda (value) (when (gethash value mine) (incf shared))))
        (is = 0 shared)))))

(define-test the-version-is-a-string-that-is-not-empty
  (dolist (version (list "" nil 1 (string (code-char 0))))
    (fail (compose-run '() :version version) type-error))
  (let ((mounts (compose-mounts '())))
    (fail (compose (compose-base) '() mounts (compose-route-table-of mounts '())) type-error)))

(define-test compose-checks-its-arguments
  (let* ((mounts (compose-mounts '()))
         (table (compose-route-table-of mounts '()))
         (base (compose-base)))
    (fail (compose (read-source (compose-base-source)) '() mounts table :version "1") type-error)
    (fail (compose base (list 1) mounts table :version "1") type-error)
    (fail (compose base (vector) mounts table :version "1") type-error)
    (fail (compose base (cons (first (compose-fragments (list (compose-one)))) 2) mounts table :version "1")
        type-error)
    (fail (compose base (let ((list (list (first (compose-fragments (list (compose-one)))))))
                          (setf (cdr list) list))
                   mounts table :version "1")
        type-error)
    (fail (compose base '() '() table :version "1") type-error)
    (fail (compose base '() mounts '() :version "1") type-error)))

;;; The rules before the comparison

(define-test two-fragments-of-one-capability-fail
  (is equal '(:duplicate-capability "archives" "/capability" "archives")
      (compose-outcome (list (compose-one) (compose-reader) (compose-one)))))

(define-test a-fragment-whose-capability-is-not-mounted-fails
  (let ((mounts (compose-mounts '("archives"))))
    (is equal '(:unmounted-capability "reader" "/capability" nil)
        (compose-outcome (list (compose-reader) (compose-one))
                         :mounts mounts :table (compose-route-table-of mounts (list (compose-one))))))
  ;; the first capability, whatever the order
  (let* ((mounts (compose-mounts '()))
         (table (compose-route-table-of mounts '())))
    (dolist (parts (list (list (compose-reader) (compose-one)) (list (compose-one) (compose-reader))))
      (is equal '(:unmounted-capability "archives" "/capability" nil)
          (compose-outcome parts :mounts mounts :table table)))))

(define-test the-segments-of-a-mount-in-a-path-are-whole
  ;; COMPOSE cannot be given such a path: CHECK-FRAGMENT refuses every
  ;; /api/v1/ first, and every mount is under it. So the test is of the rule's
  ;; predicate.
  (flet ((holds? (path) (konbini.lib.openapi::%holds-segments? path "/api/v1/archives")))
    (true (holds? "/api/v1/archives"))
    (true (holds? "/x/api/v1/archives/y"))
    (false (holds? "/api/v1/archives2"))
    (false (holds? "/api/v1"))))

(define-test a-tag-is-never-merged
  (is equal '(:duplicate-tag "reader" "/tags/1" "Archives")
      (compose-outcome (list (compose-reader :tags "[{name: Reader}, {name: Archives}]")
                             (compose-one))))
  ;; equal in every member, and still a fault
  (is equal '(:duplicate-tag "reader" "/tags/0" "Archives")
      (compose-outcome (list (compose-one)
                             (compose-reader :tags "[{name: Archives}]"
                                             :paths (format nil "{/r: {get: ~A}}" (compose-op "reader.a"))))))
  (is equal '(:duplicate-tag "archives" "/tags/0" "Operations")
      (compose-outcome (list (compose-one :tags "[{name: Operations}]"
                                          :paths (format nil "{/b: {get: ~A}}" (compose-op "archives.a" :tag "Operations")))))))

;;; The administration groups (Phase 3 plan, WP10)

(defun compose-group (&key (capability "archives") (tags "[{name: Kept}]")
                           (paths (format nil "{/b: {get: ~A}}" (compose-op "archives.z" :tag "Kept")))
                           components
                           (operations '((:get "/b" "archives.z" :kind :administration))))
  (compose-one :capability capability :tags tags :paths paths :components components
               :operations operations))

(define-test a-group-composes-below-the-administration-mount-after-its-capability
  (flet ((composed (parts groups)
           (let ((document (compose-run parts :groups groups)))
             (list (mapcar #'car (konbini.lib.json:json-object-members
                                  (compose-get document "paths")))
                   (map 'list (lambda (tag) (compose-get tag "name"))
                        (compose-get document "tags"))))))
    (let ((reader-group (compose-group :capability "reader" :tags "[{name: Read}]"
                                       :paths (format nil "{/b: {get: ~A}}"
                                                      (compose-op "reader.z" :tag "Read"))
                                       :operations '((:get "/b" "reader.z" :kind :administration))))
          (expected '(("/health" "/health/ready" "/openapi.json"
                       "/api/v1/archives/b" "/api/v1/admin/archives/b"
                       "/api/v1/reader/r" "/api/v1/admin/reader/b")
                      ("Operations" "Archives" "Kept" "Reader" "Read"))))
      (is equal expected
          (composed (list (compose-one) (compose-reader)) (list (compose-group) reader-group)))
      ;; whatever the order of either list
      (is equal expected
          (composed (list (compose-reader) (compose-one)) (list reader-group (compose-group)))))))

(define-test the-two-fragments-of-a-capability-share-one-namespace-and-each-others-components
  (let ((shared "{schemas: {archives.S: {type: object}}, parameters: {archives.P: {name: x, in: path, required: true, schema: {type: string}}}}"))
    (is equal '(:duplicate-component "archives" "/components/schemas/archives.S" "archives.S")
        (compose-outcome (list (compose-one :components "{schemas: {archives.S: {type: object}}}"))
                         :groups (list (compose-group
                                        :components "{schemas: {archives.S: {type: object}}}"))))
    ;; a parameter and a schema that the other fragment has
    (flet ((user (tag id kind)
             (list :tags (format nil "[{name: ~A}]" tag)
                   :paths (format nil "{\"/c/{x}\": {parameters: [{$ref: \"#/components/parameters/archives.P\"}], get: ~A}}"
                                  (compose-op id :tag tag :responses "{\"200\": {description: ok, content: {application/json: {schema: {$ref: \"#/components/schemas/archives.S\"}}}}}"))
                   :operations (list (list :get "/c/{x}" id :kind kind)))))
      (is eq :composed
          (compose-outcome (list (compose-one :components shared))
                           :groups (list (apply #'compose-group
                                                (user "Kept" "archives.z" :administration)))))
      (is eq :composed
          (compose-outcome (list (apply #'compose-one (user "Archives" "archives.a" :normal)))
                           :groups (list (compose-group :components shared)))))))

(define-test an-operations-facts-are-not-read-from-another-capabilitys-components
  ;; The parameter q is there, but it is the reader's.
  (flet ((outcome (owner)
           (let ((components (format nil "{parameters: {~A.Q: {name: q, in: query, schema: {type: string}}}}"
                                     owner)))
             (compose-reason
              (list (compose-one
                     :paths (format nil "{/b: {get: ~A}}"
                                    (compose-op "archives.a"
                                                :extra (format nil "parameters: [{$ref: \"#/components/parameters/~A.Q\"}]" owner)))
                     :operations '((:get "/b" "archives.a" :request (:query ("q"))))
                     :components (and (string= owner "archives") components))
                    (compose-reader :components (and (string= owner "reader") components)))))))
    (is eq :composed (outcome "archives"))
    (is eq :query-mismatch (outcome "reader"))))

(define-test the-two-fragments-of-a-capability-repeat-no-tag-identifier-or-capability
  (is equal '(:duplicate-tag "archives" "/tags/0" "Archives")
      (compose-outcome (list (compose-one))
                       :groups (list (compose-group
                                      :tags "[{name: Archives}]"
                                      :paths (format nil "{/b: {get: ~A}}"
                                                     (compose-op "archives.z"))))))
  (let ((mounts (compose-mounts '("archives" "admin"))))
    (is equal '(:duplicate-operation-id "archives" "/paths/~1c/get/operationId" "archives.a")
        (compose-outcome (list (compose-one))
                         :mounts mounts
                         :table (compose-route-table-of mounts (list (compose-one)))
                         :groups (list (compose-group
                                        :paths (format nil "{/c: {get: ~A}}"
                                                       (compose-op "archives.a" :tag "Kept"))))))
    (is equal '(:duplicate-capability "archives" "/capability" "archives")
        (compose-outcome (list (compose-one)) :groups (list (compose-group) (compose-group))))
    (is eq :unmounted-capability
        (compose-reason (list (compose-one))
                        :mounts (compose-mounts '("archives"))
                        :table (compose-route-table-of (compose-mounts '("archives"))
                                                       (list (compose-one)))
                        :groups (list (compose-group))))
    ;; the fragments of a capability the wrong way round are not its routes
    (is equal '(:comparison :mismatch)
        (let ((outcome (compose-outcome
                        (list (compose-group))
                        :mounts mounts
                        :table (compose-route-table-of mounts (list (compose-one))
                                                       (list (compose-group)))
                        :groups (list (compose-one)))))
          (if (eq :comparison (first outcome)) '(:comparison :mismatch) outcome)))))

(define-test an-operation-identifier-is-unique-in-the-whole-document
  (flet ((taken (&rest base-arguments)
           (compose-outcome (list (compose-one)) :base (apply #'compose-base base-arguments))))
    (let ((expected '(:duplicate-operation-id "archives" "/paths/~1b/get/operationId" "archives.a")))
      ;; a base operation with a fragment's identifier
      (is equal '(:duplicate-operation-id "operational" "/paths/~1b/get/operationId"
                  "operational.health")
          (compose-outcome
           (list (compose-one :capability "operational"
                              :paths (format nil "{/b: {get: ~A}}" (compose-op "operational.health"))
                              :operations '((:get "/b" "operational.health"))))))
      ;; a path item and a callback of the base's components
      (is equal expected (taken :sections '("  pathItems: {Item: {get: {operationId: archives.a}}}")))
      (is equal expected (taken :sections '("  callbacks: {Done: {\"e\": {post: {operationId: archives.a}}}}")))
      ;; a callback of a base operation
      (is equal expected (taken :health (compose-base-operation "operational.health" "archives.a")))))
  ;; two of the base's
  (is equal '(:duplicate-operation-id nil "/paths/~1health~1ready/get/operationId" "operational.ready")
      (compose-outcome '() :base (compose-base :health (compose-base-operation "operational.health"
                                                              "operational.ready")))))

(define-test two-paths-of-one-structure-fail
  (flet ((paths (first-path second-path)
           (format nil "{\"~A\": {get: ~A}, \"~A\": {post: ~A}}" first-path
                   (compose-op "archives.a" :extra "parameters: [{name: x, in: path, required: true, schema: {}}]")
                   second-path (compose-op "archives.b"))))
    (is equal '(:duplicate-path "archives" "/paths/~1a~1{y}" "/api/v1/archives/a/{y}")
        (compose-outcome (list (compose-one :paths (paths "/a/{x}" "/a/{y}")
                                            :operations '((:get "/a/{x}" "archives.a"))))))
    ;; literal against parameter is another structure
    (is eq :composed
        (compose-outcome (list (compose-one :paths (paths "/a/{x}" "/a/y")
                                            :operations '((:get "/a/{x}" "archives.a")
                                                          (:post "/a/y" "archives.b"))))))))

;;; The comparison

(define-test the-routes-and-the-operations-are-compared
  (let ((mounts (compose-mounts '("archives"))))
    (is equal '(:comparison :documented-route-missing)
        (compose-outcome (list (compose-one)) :table (compose-route-table-of mounts '()))))
  (is equal '(:comparison :undocumented-route)
      (compose-outcome (list (compose-one :operations '((:get "/b" "archives.a") (:post "/b" "archives.b"))))))
  (is equal '(:comparison :operation-contract-mismatch)
      (compose-outcome (list (compose-one :operations '((:get "/b" "archives.other")))))))

;;; The composer's statuses

(define-test a-fragment-writes-no-status-of-the-composer
  (dolist (row *compose-added*)
    (let* ((status (first row))
           (part (compose-one :paths (format nil "{/b: {get: ~A}}"
                                             (compose-op "archives.a" :security "[]"
                                                         :responses (format nil "{\"200\": {description: ok}, \"~A\": {description: x}}" status)))
                              :operations '((:get "/b" "archives.a" :request (:authentication :none))))))
      (is equal (list :composer-owned-status "archives"
                      (format nil "/paths/~~1b/get/responses/~A" status) status)
          (compose-outcome (list part)) "~A" status)))
  ;; nor when the operation's budget calls for it
  (dolist (status '("401" "429"))
    (is equal (list :composer-owned-status "archives"
                    (format nil "/paths/~~1b/post/responses/~A" status) status)
        (compose-outcome
         (list (compose-one
                :paths (format nil "{/b: {post: ~A}}"
                               (compose-op "archives.a" :security "[]"
                                                        :responses (format nil "{\"200\": {description: ok}, \"~A\": {description: x}}" status)
                                                        :extra (compose-body "application/json")))
                :operations '((:post "/b" "archives.a"
                               :request (:authentication :none :body :json
                                         :budget :after-parse))))))
        "~A" status))
  ;; 409 and 412 are the fragment's own
  (is eq :composed
      (compose-outcome (list (compose-one :paths (format nil "{/b: {get: ~A}}" (compose-op "archives.a" :responses "{\"409\": {description: c}, \"412\": {description: p}}"))))))
  ;; the first capability's first
  (is equal '(:composer-owned-status "archives" "/paths/~1b/get/responses/503" "503")
      (compose-outcome (list (compose-reader :paths (format nil "{/r: {get: ~A}}" (compose-op "reader.a" :tag "Reader" :responses "{\"400\": {description: x}}")))
                             (compose-one :paths (format nil "{/b: {get: ~A}}" (compose-op "archives.a" :responses "{\"503\": {description: x}, \"400\": {description: x}}")))))))

;;; Security

(defun compose-security-outcome (security authentication &key (principal :any) (schemes ""))
  "The outcome of an operation with SECURITY whose manifest declares
AUTHENTICATION and PRINCIPAL, on a base with SCHEMES besides."
  (compose-outcome
   (list (compose-one :paths (format nil "{/b: {get: ~A}}" (compose-op "archives.a" :security security))
                      :operations (list (list :get "/b" "archives.a"
                                              :request (list :authentication authentication
                                                             :principal principal)))))
   :base (compose-base :schemes schemes)))

(define-test security-says-what-the-route-declares
  (let ((missing '(:security-mismatch "archives" "/paths/~1b/get" nil))
        (wrong '(:security-mismatch "archives" "/paths/~1b/get/security" nil)))
    (is equal missing (compose-security-outcome nil :required))
    (is equal missing (compose-security-outcome nil :none))
    (is eq :composed (compose-security-outcome "[{session: []}, {bearer: []}]" :required))
    (is eq :composed (compose-security-outcome "[{bearer: []}, {session: []}]" :required))
    (is eq :composed (compose-security-outcome "[]" :none))
    (dolist (security '("[{session: []}]" "[{bearer: []}]"
                        "[]" "[{}]" "[{session: []}, {}]" "[{other: []}]" "[{session: [], other: []}]"
                        "[{session: []}, {other: []}]" "{session: []}"
                        "[{session: [], bearer: []}]" "[{bearer: [root]}]" "[{bearer: []}, {bearer: []}]"
                        "[{bearer: null}]" "[{bearer: {}}]" "session" "[session]" "[[session]]" "null"))
      (is equal wrong (compose-security-outcome security :required) "~A" security))
    (dolist (security '("[{session: []}]" "[{}]" "{}" "null"))
      (is equal wrong (compose-security-outcome security :none) "~A" security))))

(define-test a-session-only-operation-offers-the-session-alone
  "ADR 0008: an operation that refuses an API-token principal whatever the
request declares the session alternative alone, and no other operation does."
  (let ((wrong '(:security-mismatch "archives" "/paths/~1b/get/security" nil))
        (key ", key: {type: apiKey, name: k, in: header}"))
    (flet ((outcome (security &rest more)
             (apply #'compose-security-outcome security :required :principal :session more)))
      (is eq :composed (outcome "[{session: []}]"))
      (dolist (security '("[{session: []}, {bearer: []}]" "[{bearer: []}, {session: []}]"
                          "[{bearer: []}]" "[]" "[{}]" "[{session: []}, {session: []}]"
                          "[{session: [], bearer: []}]" "[{session: [root]}]" "null"))
        (is equal wrong (outcome security) "~A" security))
      (is equal '(:security-mismatch "archives" "/paths/~1b/get" nil) (outcome nil))
      ;; an API key that no cookie holds is no session
      (is equal wrong (outcome "[{key: []}]" :schemes key)))
    ;; any other authenticated operation offers every scheme there is
    (is equal wrong
        (compose-security-outcome "[{session: []}, {bearer: []}]" :required :schemes key))
    (is eq :composed (compose-security-outcome "[{session: []}, {bearer: []}, {key: []}]"
                                               :required :schemes key))))

;;; References

(define-test a-reference-to-a-missing-component-fails-in-every-section
  (dolist (section '("schemas" "responses" "parameters" "examples" "requestBodies" "headers"
                     "callbacks" "links" "pathItems"))
    (is equal (list :unresolved-reference "archives" (format nil "/components/~A/archives.X" section)
                    (format nil "#/components/~A/archives.Y" section))
        (compose-outcome (list (compose-one :components (format nil "{~A: {archives.X: {$ref: \"#/components/~A/archives.Y\"}}}" section section))))
        "~A" section)))

(defun compose-cycle (components)
  (compose-outcome (list (compose-one :components components))))

(define-test a-reference-is-looked-for-where-it-stands
  (flet ((missing (components pointer &optional (target "#/components/schemas/archives.Y"))
           (is equal (list :unresolved-reference "archives" pointer target)
               (compose-cycle components) "~A" components)))
    (missing "{schemas: {archives.S: {properties: {a: {$ref: \"#/components/schemas/archives.Y\"}}}}}"
             "/components/schemas/archives.S/properties/a")
    (missing "{schemas: {archives.S: {properties: {default: {$ref: \"#/components/schemas/archives.Y\"}}}}}"
             "/components/schemas/archives.S/properties/default")
    (missing "{schemas: {archives.S: {allOf: [{type: object}, {$ref: \"#/components/schemas/archives.Y\"}]}}}"
             "/components/schemas/archives.S/allOf/1")
    (missing "{schemas: {archives.S: {discriminator: {propertyName: k, mapping: {a: \"#/components/schemas/archives.Y\"}}}}}"
             "/components/schemas/archives.S/discriminator/mapping")
    (missing "{callbacks: {archives.C: {e: {post: {operationId: archives.c, tags: [Archives], responses: {\"200\": {$ref: \"#/components/responses/archives.Y\"}}}}}}}"
             "/components/callbacks/archives.C/e/post/responses/200" "#/components/responses/archives.Y")
    (missing "{responses: {archives.R: {description: d, headers: {X: {$ref: \"#/components/headers/archives.Y\"}}}}}"
             "/components/responses/archives.R/headers/X" "#/components/headers/archives.Y")
    (missing "{responses: {archives.R: {description: d, content: {a/b: {examples: {one: {$ref: \"#/components/examples/archives.Y\"}}}}}}}"
             "/components/responses/archives.R/content/a~1b/examples/one" "#/components/examples/archives.Y")
    (missing "{schemas: {archives.S: {$ref: \"#/components/schemas/archives.S/properties/nothing\"}}}"
             "/components/schemas/archives.S" "#/components/schemas/archives.S/properties/nothing")))

(define-test a-reference-in-data-is-none
  (let ((data "{$ref: \"#/components/schemas/archives.Y\", discriminator: {mapping: {a: \"#/components/schemas/archives.Y\"}}}"))
    (is eq :composed
        (compose-cycle
         (format nil "{schemas: {archives.S: {example: ~A, default: ~A, const: ~A, enum: [~A], examples: [~A]}}, examples: {archives.E: {value: ~A}}, links: {archives.L: {operationId: archives.a, parameters: {p: x, schema: nonsense}, requestBody: ~A}}, responses: {archives.R: {description: d, content: {application/json: {example: ~A}}}}}"
                 data data data data data data data data)))))

(define-test a-reference-resolves-in-the-composed-document
  (is eq :composed
      (compose-outcome (list (compose-one :components "{schemas: {archives.S: {$ref: \"#/components/schemas/reader.T\"}}}")
                             (compose-reader :components "{schemas: {reader.T: {type: object}}}"))))
  (is equal '(:unresolved-reference "archives" "/components/schemas/archives.S" "#/components/schemas/reader.T")
      (compose-cycle "{schemas: {archives.S: {$ref: \"#/components/schemas/reader.T\"}}}"))
  ;; to an added response, and to an escaped name
  (is eq :composed
      (compose-cycle "{responses: {archives.R: {$ref: \"#/components/responses/ForbiddenResponse\"}}, schemas: {archives.a-b: {properties: {\"a/b\": {type: string}}}, archives.S: {$ref: \"#/components/schemas/archives.a-b/properties/a~1b\"}}}")))

(define-test a-reference-of-a-path-is-checked-at-its-composed-path
  (is equal '(:unresolved-reference "archives" "/paths/~1api~1v1~1archives~1b/get/responses/200"
              "#/components/responses/archives.Y")
      (compose-outcome (list (compose-one :paths (format nil "{/b: {get: ~A}}" (compose-op "archives.a" :responses "{\"200\": {$ref: \"#/components/responses/archives.Y\"}}")))))))

(define-test the-first-missing-reference-is-the-first-capabilitys
  (let ((archives (compose-one :components "{schemas: {archives.S: {$ref: \"#/components/schemas/archives.Y\"}}}"))
        (reader (compose-reader :components "{schemas: {reader.S: {$ref: \"#/components/schemas/reader.Y\"}}}")))
    (is equal "archives" (second (compose-outcome (list reader archives))))
    (is equal "archives" (second (compose-outcome (list archives reader))))
    ;; the base's comes before a fragment's
    (is equal '(:unresolved-reference nil "/components/schemas/Problem2" "#/components/schemas/Nothing")
        (compose-outcome (list archives)
                         :base (compose-base :schemas ", Problem2: {$ref: \"#/components/schemas/Nothing\"}")))))

(define-test a-ring-of-references-is-a-cycle
  (dolist (section '("responses" "parameters" "examples" "requestBodies" "headers" "callbacks"
                     "links" "pathItems" "schemas"))
    (is equal (list :reference-cycle "archives" (format nil "/components/~A/archives.A" section)
                    (format nil "#/components/~A/archives.B" section))
        (compose-cycle (format nil "{~A: {archives.A: {$ref: \"#/components/~A/archives.B\"}, archives.B: {$ref: \"#/components/~A/archives.A\"}}}" section section section))
        "~A" section))
  (is equal '(:reference-cycle "archives" "/components/responses/archives.A" "#/components/responses/archives.A")
      (compose-cycle "{responses: {archives.A: {$ref: \"#/components/responses/archives.A\"}}}"))
  ;; what only leads to a ring is not on it
  (is equal '(:reference-cycle "archives" "/components/responses/archives.B" "#/components/responses/archives.C")
      (compose-cycle "{responses: {archives.A: {$ref: \"#/components/responses/archives.B\"}, archives.B: {$ref: \"#/components/responses/archives.C\"}, archives.C: {$ref: \"#/components/responses/archives.B\"}}}"))
  ;; across capabilities
  (is equal '(:reference-cycle "archives" "/components/responses/archives.A" "#/components/responses/reader.A")
      (compose-outcome (list (compose-reader :components "{responses: {reader.A: {$ref: \"#/components/responses/archives.A\"}}}")
                             (compose-one :components "{responses: {archives.A: {$ref: \"#/components/responses/reader.A\"}}}")))))

(define-test a-ring-of-in-place-keywords-is-a-cycle
  (is equal '(:reference-cycle "archives" "/components/schemas/archives.A/allOf/0" nil)
      (compose-cycle "{schemas: {archives.A: {allOf: [{$ref: \"#/components/schemas/archives.A\"}]}}}"))
  (is eq :reference-cycle
      (first (compose-cycle "{schemas: {archives.A: {not: {anyOf: [{$ref: \"#/components/schemas/archives.B\"}]}}, archives.B: {oneOf: [{$ref: \"#/components/schemas/archives.A\"}]}}}"))))

(define-test a-schema-that-reaches-itself-through-properties-or-items-composes
  (is eq :composed
      (compose-cycle "{schemas: {archives.Tree: {type: object, properties: {children: {type: array, items: {$ref: \"#/components/schemas/archives.Tree\"}}, next: {$ref: \"#/components/schemas/archives.Tree\"}}, additionalProperties: {$ref: \"#/components/schemas/archives.Tree\"}}}}")))

(define-test a-response-that-is-a-ref-to-a-response-composes
  (is eq :composed
      (compose-cycle "{responses: {archives.A: {$ref: \"#/components/responses/archives.B\"}, archives.B: {description: b, content: {application/json: {schema: {$ref: \"#/components/schemas/Problem\"}}}}}}")))

;; The expressions of a Callback Object are names, whatever they spell: none of
;; them makes what stands under it data.
(define-test an-expression-of-a-callback-hides-no-reference
  (dolist (expression '("example" "default" "enum"))
    (is eq :unresolved-reference
        (first (compose-cycle (format nil "{callbacks: {archives.C: {~A: {post: {operationId: archives.c, tags: [Archives], responses: {\"200\": {$ref: \"#/components/responses/archives.Y\"}}}}}}}" expression)))
        "~A" expression)))

;; Two tails into one ring, one before it in the document and one after: a
;; walk from the later one passes the earlier, which is on no ring.
(define-test a-tail-that-is-walked-through-is-not-on-the-ring
  (is equal '(:reference-cycle "archives" "/components/responses/archives.B" "#/components/responses/archives.C")
      (compose-cycle "{responses: {archives.A: {$ref: \"#/components/responses/archives.B\"}, archives.B: {$ref: \"#/components/responses/archives.C\"}, archives.C: {$ref: \"#/components/responses/archives.B\"}, archives.D: {$ref: \"#/components/responses/archives.A\"}}}")))

;; an inline callback, of an operation, reaches its expressions another way
(define-test an-expression-of-an-inline-callback-hides-no-reference
  (dolist (expression '("example" "default" "enum"))
    (let ((callback (format nil "callbacks: {c: {~A: {post: {operationId: archives.c, tags: [Archives], responses: {\"200\": {$ref: \"#/components/responses/archives.Y\"}}}}}}" expression)))
      (is eq :unresolved-reference
          (compose-reason (list (compose-one :paths (format nil "{/b: {get: ~A}}" (compose-op "archives.a" :extra callback)))))
          "~A" expression))))

;; A capability's components come before the paths of a later one.
(define-test a-fault-of-an-earlier-capabilitys-component-comes-before-a-later-ones-path
  (is equal '(:unresolved-reference "archives" "/components/schemas/archives.S" "#/components/schemas/archives.Y")
      (compose-outcome
       (list (compose-reader :paths (format nil "{/r: {get: ~A}}" (compose-op "reader.a" :tag "Reader" :responses "{\"200\": {$ref: \"#/components/responses/reader.Y\"}}")))
             (compose-one :components "{schemas: {archives.S: {$ref: \"#/components/schemas/archives.Y\"}}}")))))

;; /tags/1 is no part of /tags/10.
(define-test the-capability-of-a-place-is-that-of-the-whole-token
  (let ((tags (format nil "[{name: Archives}~{, {name: A~D}~}]" (alexandria:iota 8))))
    (is equal '(:structure "reader")
        (subseq (compose-outcome
                 (list (compose-one :tags tags)
                       (compose-reader :tags "[{name: Reader, externalDocs: {}}]")))
                0 2))))

;;; Schemas

(define-test every-schema-object-is-judged
  (flet ((judged (components pointer)
           (is equal (list :schema-outside-profile "archives" pointer "unknown-keyword")
               (compose-cycle components) "~A" components)))
    (judged "{schemas: {archives.Unused: {bogus: 1}}}" "/components/schemas/archives.Unused")
    (judged "{parameters: {archives.P: {name: q, in: query, schema: {bogus: 1}}}}" "/components/parameters/archives.P/schema")
    (judged "{headers: {archives.H: {schema: {bogus: 1}}}}" "/components/headers/archives.H/schema")
    (judged "{requestBodies: {archives.B: {content: {a/b: {schema: {bogus: 1}}}}}}" "/components/requestBodies/archives.B/content/a~1b/schema")
    (judged "{responses: {archives.R: {description: d, content: {a/b: {schema: {bogus: 1}}}}}}" "/components/responses/archives.R/content/a~1b/schema")
    (judged "{responses: {archives.R: {description: d, headers: {schema: {schema: {bogus: 1}}}}}}" "/components/responses/archives.R/headers/schema/schema")
    (judged "{responses: {archives.R: {description: d, content: {a/b: {encoding: {f: {headers: {H: {schema: {bogus: 1}}}}}}}}}}" "/components/responses/archives.R/content/a~1b/encoding/f/headers/H/schema")
    (judged "{pathItems: {archives.I: {parameters: [{name: q, in: query, schema: {bogus: 1}}]}}}" "/components/pathItems/archives.I/parameters/0/schema")
    (judged "{callbacks: {archives.C: {e: {parameters: [{name: q, in: query, schema: {bogus: 1}}]}}}}" "/components/callbacks/archives.C/e/parameters/0/schema")
    (judged "{schemas: {archives.S: {properties: {a: {bogus: 1}}}}}" "/components/schemas/archives.S/properties/a"))
  (flet ((at-path (operation pointer &optional (method :get) request)
           (let ((name (string-downcase (symbol-name method))))
             (is equal (list :schema-outside-profile "archives"
                             (format nil "/paths/~~1api~~1v1~~1archives~~1b/~A~A" name pointer)
                             "unknown-keyword")
                 (compose-outcome
                  (list (compose-one :paths (format nil "{/b: {~A: ~A}}" name operation)
                                     :operations (list (list method "/b" "archives.a" :request request)))))
                 "~A" operation))))
    (at-path (compose-op "archives.a" :extra "parameters: [{name: q, in: query, schema: {bogus: 1}}]")
             "/parameters/0/schema" :get '(:query ("q")))
    (at-path (compose-op "archives.a" :extra "requestBody: {content: {application/json: {schema: {bogus: 1}}}}")
             "/requestBody/content/application~1json/schema" :post '(:body :json))
    (at-path (compose-op "archives.a" :responses "{\"200\": {description: d, content: {a/b: {schema: {bogus: 1}}}}}")
             "/responses/200/content/a~1b/schema")
    (at-path (compose-op "archives.a" :extra "callbacks: {c: {e: {post: {operationId: archives.c, tags: [Archives], requestBody: {content: {a/b: {schema: {bogus: 1}}}}}}}}")
             "/callbacks/c/e/post/requestBody/content/a~1b/schema")))

(define-test a-schema-of-the-base-is-judged
  (is equal '(:schema-outside-profile nil "/components/schemas/Bad" "unknown-keyword")
      (compose-outcome (list (compose-one)) :base (compose-base :schemas ", Bad: {bogus: 1}")))
  (is equal '(:schema-outside-profile nil "/components/responses/Extra/content/a~1b/schema" "bad-keyword-value")
      (compose-outcome (list (compose-one))
                       :base (compose-base :responses ", Extra: {description: e, content: {a/b: {schema: {type: 1}}}}"))))

(define-test the-detail-is-the-reason-of-the-schema
  (flet ((detail (schema)
           (fourth (compose-cycle (format nil "{schemas: {archives.S: ~A}}" schema)))))
    (is equal "bad-reference" (detail "{$ref: \"#/components/responses/ForbiddenResponse\"}"))
    (is equal "bad-pattern" (detail "{pattern: \"(\"}"))
    (is equal "unknown-format" (detail "{format: nothing}"))
    (is equal "not-a-schema" (detail "{items: 1}"))))

;; What stands inside a Schema Object is CHECK-SCHEMA's to judge: a member
;; named schema inside a note of it is no Schema Object of its own.
(define-test a-schema-member-inside-a-schema-is-not-judged-by-itself
  (is eq :composed
      (compose-cycle "{schemas: {archives.S: {externalDocs: {url: \"https://x\", schema: {bogus: 1}}}}}")))

;;; Service names

(define-test no-service-name-stands-anywhere
  (flet ((named (components pointer)
           (is equal (list :service-name "archives" pointer nil) (compose-cycle components)
               "~A" components)))
    (named "{schemas: {archives.Akaibu: {type: object}}}" "/components/schemas/archives.Akaibu")
    (named "{schemas: {archives.S: {properties: {koseki_id: {type: string}}}}}" "/components/schemas/archives.S/properties/koseki_id")
    (named "{schemas: {archives.S: {description: \"From SHIMBUN\"}}}" "/components/schemas/archives.S/description")
    (named "{schemas: {archives.S: {example: {a: [myTenkiThing]}}}}" "/components/schemas/archives.S/example/a/0")
    (named "{schemas: {archives.S: {enum: [myAkaibuThing]}}}" "/components/schemas/archives.S/enum/0")
    (named "{examples: {archives.E: {value: {Akaibu: 1}}}}" "/components/examples/archives.E/value/Akaibu")
    (named "{schemas: {archives.S: {externalDocs: {url: \"https://x\", description: akaibu}}}}"
           "/components/schemas/archives.S/externalDocs/description"))
  (is equal '(:service-name "archives" "/paths/~1api~1v1~1archives~1akaibu" nil)
      (compose-outcome (list (compose-one :paths (format nil "{/akaibu: {get: ~A}}" (compose-op "archives.a"))
                                          :operations '((:get "/akaibu" "archives.a"))))))
  (is equal '(:service-name "archives" "/tags/2/name" nil)
      (compose-outcome (list (compose-one :tags "[{name: Archives}, {name: Akaibu}]"))))
  (is equal '(:service-name nil "/components/x-tenki" nil)
      (compose-outcome (list (compose-one)) :base (compose-base :sections '("  x-tenki: 1"))))
  (is equal '(:service-name nil "/info/version" nil)
      (compose-outcome '() :version "akaibu-1"))
  (is eq :composed (compose-outcome (compose-four))))

;;; Deployment details (ADR 0008: the document "does not contain environment
;;; names, absolute listener URLs, database paths, ... secret references")

(defun compose-deployed (&key components (base (compose-base)))
  (compose-outcome (list (compose-one :components components)) :base base))

(define-test no-deployment-detail-stands-anywhere
  (flet ((fragment (components pointer detail)
           (is equal (list :deployment-detail "archives" pointer detail)
               (compose-deployed :components components)
               "~A" components))
         (base (pointer detail &rest arguments)
           (is equal (list :deployment-detail nil pointer detail)
               (compose-deployed :base (apply #'compose-base arguments))
               "~A" arguments)))
    (dolist (row '(("set KONBINI_DB" "KONBINI_") ("from env:TOKEN" "env:")
                   ("at file:/var/db" "file:/")))
      (destructuring-bind (text detail) row
        ;; a value of the fragment, a member name, data
        (fragment (format nil "{schemas: {archives.S: {description: ~S}}}" text)
                  "/components/schemas/archives.S/description" detail)
        (fragment (format nil "{schemas: {archives.S: {properties: {~S: {}}}}}" text)
                  (format nil "/components/schemas/archives.S/properties/~A"
                          (cl-ppcre:regex-replace-all "/" text "~1"))
                  detail)
        (fragment (format nil "{schemas: {archives.S: {example: [~S]}}}" text)
                  "/components/schemas/archives.S/example/0" detail)
        (base "/info/title" detail
              :info (format nil "info: {title: ~S}" text))
        (base (format nil "/components/schemas/~A" (cl-ppcre:regex-replace-all "/" text "~1"))
              detail
              :schemas (format nil ", ~S: {}" text))))
    (fragment "{schemas: {archives.S: {externalDocs: {url: \"http://listener:8080/x\"}}}}"
              "/components/schemas/archives.S/externalDocs/url" "externalDocs")
    (fragment "{schemas: {archives.S: {externalDocs: {url: \"/relative\"}}}}"
              "/components/schemas/archives.S/externalDocs/url" "externalDocs")
    (is equal '(:deployment-detail "archives" "/tags/1/externalDocs/url" "externalDocs")
        (compose-outcome
         (list (compose-one :tags "[{name: Archives, externalDocs: {url: \"http://x\"}}]"))))
    (is equal '(:deployment-detail nil "/tags/0/externalDocs/url" "externalDocs")
        (compose-deployed
         :base (compose-base :tags "tags: [{name: Operations, externalDocs: {url: \"ftp://x\"}}]")))))

(define-test a-document-with-no-deployment-detail-composes
  (is eq :composed
      (compose-deployed
       :components "{schemas: {archives.S: {description: \"The environment and the profile: of a file. konbini_x ENV\", externalDocs: {url: \"https://example.org/x\"}, properties: {externalDocs: {type: object}}}}}")))

(define-test a-service-name-comes-before-a-deployment-detail
  (is eq :service-name
      (first (compose-deployed
              :components "{schemas: {archives.A: {description: \"env:X\"}, archives.B: {description: akaibu}}}")))
  (is eq :deployment-detail
      (first (compose-deployed
              :components "{responses: {archives.R: {content: {env:x/y: {}}}}}"))))

;;; Structure

(define-test a-document-the-official-schema-refuses-fails
  (let ((outcome (compose-cycle "{responses: {archives.R: {}}}")))
    (is equal '(:structure "archives") (subseq outcome 0 2))
    (is equal "/components/responses/archives.R" (third outcome))
    (true (search "/$defs/" (fourth outcome))))
  (is equal '(:structure nil)
      (subseq (compose-outcome '() :base (compose-base :info "info: {version: \"1\"}")) 0 2)))

(define-test a-responses-member-that-is-no-object-is-left-to-the-structure
  (is eq :structure
      (compose-reason (list (compose-one :paths (format nil "{/b: {get: ~A}}" (compose-op "archives.a" :responses "5")))))))

;;; The order of the rules

(define-test each-rule-is-looked-at-before-the-next
  (let ((two-tags "[{name: Archives}, {name: Operations}]")
        (none (compose-mounts '())))
    ;; duplicate capability, unmounted
    (is eq :duplicate-capability
        (compose-reason (list (compose-one) (compose-one))
                        :mounts none :table (compose-route-table-of none '())))
    ;; unmounted, duplicate tag
    (is eq :unmounted-capability
        (compose-reason (list (compose-one :tags two-tags))
                        :mounts none :table (compose-route-table-of none '())))
    ;; duplicate tag, duplicate operation identifier
    (is eq :duplicate-tag
        (compose-reason (list (compose-one :tags two-tags))
                        :base (compose-base :health (compose-base-operation "operational.health" "archives.a"))))
    ;; duplicate operation identifier, duplicate path
    (let ((paths (format nil "{\"/a/{x}\": {get: ~A}, \"/a/{y}\": {get: ~A}}" (compose-op "archives.a")
                         (compose-op "archives.b"))))
      (is eq :duplicate-operation-id
          (compose-reason (list (compose-one :paths paths :operations '((:get "/a/{x}" "archives.a"))))
                          :base (compose-base :health (compose-base-operation "operational.health" "archives.a"))))
      ;; duplicate path, comparison
      (is eq :duplicate-path
          (compose-reason (list (compose-one :paths paths :operations '()))))))
  ;; comparison, composer-owned status
  (let ((owned (format nil "{/b: {get: ~A}}" (compose-op "archives.a" :responses "{\"500\": {description: x}}" :security nil))))
    (is eq :comparison (compose-reason (list (compose-one :paths owned :operations '()))))
    ;; composer-owned status, security
    (is eq :composer-owned-status (compose-reason (list (compose-one :paths owned)))))
  ;; security, unresolved reference
  (is eq :security-mismatch
      (compose-reason (list (compose-one :paths (format nil "{/b: {get: ~A}}" (compose-op "archives.a" :security "[]"))
                                         :components "{schemas: {archives.S: {$ref: \"#/components/schemas/archives.Y\"}}}"))))
  (flet ((reason (components) (compose-reason (list (compose-one :components components)))))
    ;; unresolved reference, cycle
    (is eq :unresolved-reference
        (reason "{responses: {archives.A: {$ref: \"#/components/responses/archives.A\"}}, schemas: {archives.S: {$ref: \"#/components/schemas/archives.Y\"}}}"))
    ;; cycle, schema outside the profile, whichever stands first
    (is eq :reference-cycle
        (reason "{schemas: {archives.A: {bogus: 1}}, responses: {archives.A: {$ref: \"#/components/responses/archives.A\"}}}"))
    (is eq :reference-cycle
        (reason "{schemas: {archives.A: {bogus: 1}, archives.B: {allOf: [{$ref: \"#/components/schemas/archives.B\"}]}}}"))
    ;; schema, service name
    (is eq :schema-outside-profile
        (reason "{schemas: {archives.A: {description: akaibu}, archives.B: {bogus: 1}}}"))
    ;; service name, structure
    (is eq :service-name (reason "{responses: {archives.R: {content: {akaibu/x: {}}}}}"))))

(define-test a-bad-schema-is-reported-in-the-order-of-capabilities
  (flet ((outcome (archives reader)
           (compose-outcome (list (compose-reader :components reader)
                                  (compose-one :components archives))))
         (schema (text) (format nil "{schemas: {~A}}" text)))
    (let ((bad (schema "reader.A: {bogus: 1}"))
          (through "archives.A: {properties: {a: {$ref: \"#/components/schemas/reader.A\"}}}"))
      (is equal "archives" (second (outcome (schema "archives.A: {bogus: 1}") bad)))
      ;; a fault reached from an earlier capability is the later one's
      (is equal '(:schema-outside-profile "reader" "/components/schemas/reader.A" "unknown-keyword")
          (outcome (schema through) bad))
      ;; and it does not come before an earlier capability's own
      (is equal "archives"
          (second (outcome (schema (format nil "~A, archives.B: {bogus: 1}" through)) bad))))))

;;; AC 3, 6 and 7

(defun compose-subsets (items)
  (if (endp items)
      (list '())
      (let ((rest (compose-subsets (rest items))))
        (append (mapcar (lambda (subset) (cons (first items) subset)) rest) rest))))

(define-test every-subset-of-the-capabilities-composes-to-exactly-its-own
  (let ((own '(("accounts" ("Accounts") ("/api/v1/accounts/sessions" "/api/v1/accounts/sessions/current")
                ("accounts.Person"))
               ("archives" ("Archives" "Labels")
                ("/api/v1/archives/bookmarks" "/api/v1/archives/bookmarks/{bookmark_id}")
                ("archives.Bookmark" "archives.Page"))
               ("reader" ("Reader") ("/api/v1/reader/articles" "/api/v1/reader/export") ("reader.Limit"))
               ("weather" ("Weather") ("/api/v1/weather/cities") ("weather.Age" "weather.City"))))
        (subsets (compose-subsets (compose-four))))
    (is = 16 (length subsets))
    (dolist (parts subsets)
      (let* ((capabilities (mapcar #'compose-part-capability parts))
             (document (compose-run parts))
             (text (canonical-json document))
             (enabled (remove-if-not (lambda (entry) (member (first entry) capabilities :test #'string=)) own)))
        (true (check-structure document) "~A" capabilities)
        (is equal (append '("/health" "/health/ready" "/openapi.json")
                          (mapcan (lambda (e) (copy-list (third e))) enabled))
            (compose-names document "paths") "~A" capabilities)
        (is equal (cons "Operations" (mapcan (lambda (e) (copy-list (second e))) enabled))
            (map 'list (lambda (tag) (compose-get tag "name")) (compose-get document "tags")) "~A" capabilities)
        (is equal (sort (mapcan (lambda (e) (copy-list (fourth e))) enabled) #'string<)
            (sort (mapcan (lambda (section)
                            (remove-if-not (lambda (key) (find #\. key))
                                           (compose-names document "components" section)))
                          (remove "securitySchemes" (compose-names document "components") :test #'string=))
                  #'string<)
            "~A" capabilities)
        (dolist (entry own)
          (unless (member (first entry) capabilities :test #'string=)
            (false (search (format nil "~A." (first entry)) text) "~A ~A" capabilities (first entry))
            (false (search (format nil "/~A" (first entry)) text) "~A ~A" capabilities (first entry))))))))

(define-test one-fragment-under-two-mounts-differs-by-the-prefix-alone
  (let* ((parts (list (compose-archives)))
         (one (compose-run parts :mounts (compose-mounts '("archives"))))
         (other (compose-run parts :mounts (compose-mounts '("archives") "/api/v1/my/")))
         (text (canonical-json other)))
    (is string= (canonical-json one)
        (cl-ppcre:regex-replace-all "/api/v1/my/archives" text "/api/v1/archives"))
    (false (search "akaibu" text))))

;;; The whole document

(define-test the-composed-document-reads-back-and-has-the-routes-of-the-table
  (let* ((parts (compose-four))
         (mounts (compose-mounts '("accounts" "archives" "reader" "weather")))
         (table (compose-route-table-of mounts parts))
         (document (compose-run parts :mounts mounts :table table))
         (back (parse-json (sb-ext:string-to-octets (canonical-json document) :external-format :utf-8))))
    (true (json-equal? document back))
    (true (compare-routes (append (table-triples table)
                                  (mapcar (lambda (path id) (make-route-triple "get" path id))
                                          '("/health" "/health/ready" "/openapi.json")
                                          '("operational.health" "operational.ready" "operational.openapi")))
                          (document-triples document)))
    (is = (+ 3 (length (table-triples table))) (length (document-triples document)))))

;;; Path items with no operations of their own

(define-test a-path-item-has-operations-of-its-own-and-no-ref
  (flet ((outcome (item &optional components)
           (compose-outcome (list (compose-one :paths (format nil "{/b: {get: ~A}, /x: ~A}" (compose-op "archives.a") item)
                                               :components components)))))
    (is equal '(:path-without-operations "archives" "/paths/~1x/$ref" nil)
        (outcome "{$ref: \"#/components/pathItems/archives.I\"}"
                 (format nil "{pathItems: {archives.I: {delete: ~A}}}" (compose-op "archives.hidden"))))
    (is equal '(:path-without-operations "archives" "/paths/~1x/$ref" nil)
        (outcome "{$ref: \"#/paths/~1health\"}"))
    (is equal '(:path-without-operations "archives" "/paths/~1x" nil) (outcome "{summary: ghost}"))
    (is equal '(:path-without-operations "archives" "/paths/~1x" nil) (outcome "{}")))
  (is equal '(:path-without-operations "archives" "/paths/~1b/$ref" nil)
      (compose-outcome (list (compose-one :paths (format nil "{/b: {get: ~A, $ref: \"#/components/pathItems/archives.I\"}}" (compose-op "archives.a"))
                                          :components "{pathItems: {archives.I: {}}}"))))
  ;; a component path item that nothing under paths uses stays
  (is eq :composed (compose-outcome (list (compose-one :components "{pathItems: {archives.I: {}}}"))))
  ;; after the duplicate path, before the comparison
  (is eq :duplicate-path
      (compose-reason (list (compose-one :paths "{\"/a/{x}\": {}, \"/a/{y}\": {}}" :operations '()))))
  (is eq :path-without-operations
      (compose-reason (list (compose-one :paths "{/x: {}}")))))

;;; Kinds of reference, and links

(defun compose-wrong (components pointer reference)
  (is equal (list :wrong-reference-kind "archives" pointer reference)
      (compose-cycle components) "~A" components))

(define-test a-reference-names-the-section-its-position-calls-for
  ;; a response to a schema, to the info and to a path
  (compose-wrong "{responses: {archives.R: {$ref: \"#/components/schemas/Problem\"}}}"
                 "/components/responses/archives.R" "#/components/schemas/Problem")
  (compose-wrong "{responses: {archives.R: {$ref: \"#/info/title\"}}}"
                 "/components/responses/archives.R" "#/info/title")
  (compose-wrong "{responses: {archives.R: {$ref: \"#/paths/~1health\"}}}"
                 "/components/responses/archives.R" "#/paths/~1health")
  (compose-wrong "{parameters: {archives.P: {$ref: \"#/components/responses/ProblemResponse\"}}}"
                 "/components/parameters/archives.P" "#/components/responses/ProblemResponse")
  (compose-wrong "{requestBodies: {archives.B: {$ref: \"#/components/securitySchemes/session\"}}}"
                 "/components/requestBodies/archives.B" "#/components/securitySchemes/session")
  (compose-wrong "{responses: {archives.R: {description: d, headers: {H: {$ref: \"#/components/responses/archives.R\"}}}}}"
                 "/components/responses/archives.R/headers/H" "#/components/responses/archives.R")
  ;; the section and one key, nothing deeper
  (compose-wrong "{responses: {archives.A: {description: a, content: {a/b: {}}}, archives.R: {$ref: \"#/components/responses/archives.A/content\"}}}"
                 "/components/responses/archives.R" "#/components/responses/archives.A/content")
  ;; the other positions
  (compose-wrong "{examples: {archives.E: {value: 1}}, responses: {archives.R: {description: d, content: {a/b: {schema: {}, examples: {one: {$ref: \"#/components/responses/ProblemResponse\"}}}}}}}"
                 "/components/responses/archives.R/content/a~1b/examples/one" "#/components/responses/ProblemResponse")
  (compose-wrong "{responses: {archives.R: {description: d, links: {l: {$ref: \"#/components/responses/ProblemResponse\"}}}}}"
                 "/components/responses/archives.R/links/l" "#/components/responses/ProblemResponse")
  (compose-wrong "{callbacks: {archives.C: {e: {$ref: \"#/components/callbacks/archives.C\"}}}}"
                 "/components/callbacks/archives.C/e" "#/components/callbacks/archives.C")
  (compose-wrong "{callbacks: {archives.C: {$ref: \"#/components/pathItems/archives.I\"}}, pathItems: {archives.I: {}}}"
                 "/components/callbacks/archives.C" "#/components/pathItems/archives.I")
  (compose-wrong "{pathItems: {archives.I: {$ref: \"#/components/callbacks/archives.C\"}}, callbacks: {archives.C: {}}}"
                 "/components/pathItems/archives.I" "#/components/callbacks/archives.C")
  (is equal '(:wrong-reference-kind "archives" "/paths/~1api~1v1~1archives~1b/get/responses/200" "#/components/schemas/Problem")
      (compose-outcome (list (compose-one :paths (format nil "{/b: {get: ~A}}" (compose-op "archives.a" :responses "{\"200\": {$ref: \"#/components/schemas/Problem\"}}"))))))
  (is eq :wrong-reference-kind
      (compose-reason (list (compose-one :paths (format nil "{/b: {get: ~A}}" (compose-op "archives.a" :extra "parameters: [{$ref: \"#/components/responses/ProblemResponse\"}]"))))))
  (is eq :wrong-reference-kind
      (compose-reason (list (compose-one :components "{requestBodies: {archives.B: {$ref: \"#/components/responses/ProblemResponse\"}}}")))))

(define-test a-right-reference-composes-in-every-section
  (is eq :composed
      (compose-cycle
       (format nil "{schemas: {archives.S: {$ref: \"#/components/schemas/Problem\"}}, responses: {archives.R: {$ref: \"#/components/responses/ProblemResponse\"}, archives.T: {description: t, headers: {H: {$ref: \"#/components/headers/archives.H\"}}, links: {l: {$ref: \"#/components/links/archives.L\"}}, content: {a/b: {examples: {one: {$ref: \"#/components/examples/archives.E\"}}}}}}, parameters: {archives.P: {name: q, in: query, schema: {}}, archives.Q: {$ref: \"#/components/parameters/archives.P\"}}, requestBodies: {archives.B: {content: {}}, archives.C: {$ref: \"#/components/requestBodies/archives.B\"}}, headers: {archives.H: {schema: {}}}, examples: {archives.E: {value: 1}}, links: {archives.L: {operationId: archives.a}}, callbacks: {archives.K: {e: {$ref: \"#/components/pathItems/archives.I\"}}, archives.M: {$ref: \"#/components/callbacks/archives.K\"}}, pathItems: {archives.I: {}, archives.J: {$ref: \"#/components/pathItems/archives.I\"}}}"))))

(define-test a-fragment-writes-no-operation-reference
  (compose-wrong "{links: {archives.L: {operationRef: \"#/paths/~1b/get\"}}}"
                 "/components/links/archives.L" "#/paths/~1b/get")
  (compose-wrong "{responses: {archives.R: {description: d, links: {l: {operationRef: \"#/paths/~1health/get\"}}}}}"
                 "/components/responses/archives.R/links/l" "#/paths/~1health/get")
  ;; the base's own link is not a fragment's
  (is eq :composed
      (compose-outcome (list (compose-one))
                       :base (compose-base :sections '("  links: {Live: {operationRef: \"#/paths/~1health/get\"}}")))))

(define-test a-link-names-an-operation-of-the-composed-document
  (is equal '(:unresolved-reference "archives" "/components/links/archives.L" "archives.nothing")
      (compose-cycle "{links: {archives.L: {operationId: archives.nothing}}}"))
  (is equal '(:unresolved-reference "archives" "/components/responses/archives.R/links/l" "reader.a")
      (compose-cycle "{responses: {archives.R: {description: d, links: {l: {operationId: reader.a}}}}}"))
  ;; one of the base, of a component path item, and of another capability
  (is eq :composed
      (compose-outcome
       (list (compose-one :components "{links: {archives.L: {operationId: operational.health}, archives.M: {operationId: reader.a}, archives.N: {operationId: archives.c}}, pathItems: {archives.I: {get: {operationId: archives.c, tags: [Archives]}}}}")
             (compose-reader)))))

(define-test the-kind-of-a-reference-is-looked-at-after-its-target-and-before-rings
  (is eq :unresolved-reference
      (first (compose-cycle "{responses: {archives.A: {$ref: \"#/info/title\"}, archives.B: {$ref: \"#/components/responses/archives.Y\"}}}")))
  (is eq :wrong-reference-kind
      (first (compose-cycle "{responses: {archives.A: {$ref: \"#/components/responses/archives.A\"}, archives.B: {$ref: \"#/info/title\"}}}"))))

;;; The manifest's facts against the documented request

(defun compose-facts (&key (method :get) (path "/b") item extra request components)
  "The outcome of one operation: ITEM is the parameters of its path item,
EXTRA more members of the operation and REQUEST the manifest's."
  (let* ((name (string-downcase (symbol-name method)))
         (operation (compose-op "archives.a" :extra extra)))
    (compose-outcome
     (list (compose-one :paths (format nil "{\"~A\": {~@[parameters: [~A], ~]~A: ~A}}" path item name operation)
                        :components components
                        :operations (list (list method path "archives.a" :request request)))))))

(defun compose-param (name in &optional (more ", schema: {}"))
  (format nil "{name: ~A, in: ~A~A}" name in more))

(defun compose-params (&rest parameters)
  (format nil "parameters: [~{~A~^, ~}]" parameters))

(defun compose-mismatch (reason path method detail)
  (list reason "archives" (format nil "/paths/~~1~A/~A" path method) detail))

(define-test the-query-of-the-manifest-is-that-of-the-parameters
  (flet ((differs (detail) (compose-mismatch :query-mismatch "b" "get" detail)))
    (is eq :composed (compose-facts :request '(:query ("q" "p"))
                                    :extra (compose-params (compose-param "p" "query") (compose-param "q" "query"))))
    (is equal (differs "q") (compose-facts :request '(:query ("q"))))
    (is equal (differs "q") (compose-facts :extra (compose-params (compose-param "q" "query"))))
    ;; the first name, in STRING< order, that is in one and not the other
    (is equal (differs "b") (compose-facts :request '(:query ("a" "c"))
                                            :extra (compose-params (compose-param "d" "query") (compose-param "b" "query") (compose-param "a" "query"))))
    (is equal (differs "a") (compose-facts :request '(:query ("a" "z"))
                                            :extra (compose-params (compose-param "z" "query"))))
    ;; on the path item
    (is eq :composed (compose-facts :request '(:query ("q")) :item (compose-param "q" "query")))
    (is equal (differs "q") (compose-facts :item (compose-param "q" "query")))
    ;; the operation's overrides the path item's, by name and in
    (is eq :composed (compose-facts :request '(:query ("q")) :item (compose-param "q" "query")
                                    :extra (compose-params (compose-param "q" "query" ", description: d, schema: {}"))))
    ;; a header of that name is another parameter
    (is equal (differs "q") (compose-facts :request '(:query ("q"))
                                            :extra (compose-params (compose-param "q" "header"))))
    ;; a reference, to a component of the fragment and of the base
    (is eq :composed (compose-facts :request '(:query ("q"))
                                    :extra (compose-params "{$ref: \"#/components/parameters/archives.Q\"}")
                                    :components (format nil "{parameters: {archives.Q: ~A}}" (compose-param "q" "query"))))
    (is equal (differs "q") (compose-facts
                              :extra (compose-params "{$ref: \"#/components/parameters/archives.Q\"}")
                              :components (format nil "{parameters: {archives.Q: {$ref: \"#/components/parameters/archives.R\"}, archives.R: ~A}}" (compose-param "q" "query"))))))

(define-test a-parameter-component-of-the-base-is-resolved
  (is eq :composed
      (compose-outcome
       (list (compose-one :paths (format nil "{/b: {get: ~A}}" (compose-op "archives.a" :extra (compose-params "{$ref: \"#/components/parameters/Limit\"}")))
                          :operations '((:get "/b" "archives.a" :request (:query ("limit"))))))
       :base (compose-base :sections (list (format nil "  parameters: {Limit: ~A}" (compose-param "limit" "query")))))))

;; A ring of parameter components ends the following, and is then the ring
;; rule's.
(define-test a-ring-of-parameters-ends
  (is eq :reference-cycle
      (first (compose-facts :extra (compose-params "{$ref: \"#/components/parameters/archives.Q\"}")
                            :components "{parameters: {archives.Q: {$ref: \"#/components/parameters/archives.Q\"}}}"))))

;; What does not resolve is the reference rule's.
(define-test an-unresolved-parameter-is-the-reference-rules
  (is eq :unresolved-reference
      (first (compose-facts :extra (compose-params "{$ref: \"#/components/parameters/archives.Y\"}")))))

(define-test the-path-parameters-are-those-of-the-path
  (flet ((differs (path detail) (compose-mismatch :path-parameter-mismatch path "get" detail))
         (in-path (name) (compose-param name "path" ", required: true, schema: {}")))
    (is eq :composed (compose-facts :path "/b/{x}" :item (in-path "x")))
    (is eq :composed (compose-facts :path "/b/{x}" :extra (compose-params (in-path "x"))))
    (is equal (differs "b~1{x}" "x") (compose-facts :path "/b/{x}"))
    (is equal (differs "b" "x") (compose-facts :item (in-path "x")))
    (is equal (differs "b~1{x}" "y") (compose-facts :path "/b/{x}" :extra (compose-params (in-path "y") (in-path "x"))))
    (is equal (differs "b~1{x}~1{y}" "y") (compose-facts :path "/b/{x}/{y}" :item (in-path "x")))))

(define-test the-body-of-the-manifest-is-that-of-the-request-body
  (flet ((facts (body extra &optional (method :post) components)
           (compose-facts :method method :extra extra :components components
                          :request (list :body body)))
         (differs (detail &optional (method "post")) (compose-mismatch :body-mismatch "b" method detail)))
    (is eq :composed (facts :json (compose-body "application/json")))
    (is eq :composed (facts :merge-patch (compose-body "application/merge-patch+json") :patch))
    (is eq :composed (facts :none nil))
    (is equal (differs "none") (facts :none (compose-body "application/json")))
    (is equal (differs "none") (facts :none "requestBody: {content: {}}"))
    (is equal (differs "json") (facts :json nil))
    (is equal (differs "json") (facts :json (compose-body "application/merge-patch+json")))
    (is equal (differs "merge-patch" "patch") (facts :merge-patch (compose-body "application/json") :patch))
    (is equal (differs "merge-patch" "patch") (facts :merge-patch nil :patch))
    (is eq :composed (facts :json "requestBody: {$ref: \"#/components/requestBodies/archives.B\"}" :post
                            "{requestBodies: {archives.B: {content: {application/json: {}}}}}"))
    (is equal (differs "json") (facts :json "requestBody: {$ref: \"#/components/requestBodies/archives.B\"}" :post
                                       "{requestBodies: {archives.B: {content: {a/b: {}}}}}"))
    (is equal (differs "json") (facts :json "requestBody: {$ref: \"#/components/requestBodies/archives.Y\"}"))))

(define-test the-validator-of-the-manifest-is-an-if-match-header
  (flet ((facts (validator &rest parameters)
           (compose-facts :method :post :request (list :validator validator)
                          :extra (and parameters (apply #'compose-params parameters))))
         (differs () (compose-mismatch :validator-mismatch "b" "post" "if-match")))
    (is eq :composed (facts :required (compose-if-match)))
    (is eq :composed (facts :required (compose-if-match "if-MATCH")))
    ;; the operation's overrides the path item's, whatever the case
    (is eq :composed (compose-facts :method :post :request '(:validator :required)
                                    :item (compose-if-match "If-Match" "false")
                                    :extra (compose-params (compose-if-match "if-match"))))
    (is equal (differs) (compose-facts :method :post :request '(:validator :required)
                                       :item (compose-if-match)
                                       :extra (compose-params (compose-if-match "If-Match" "false"))))
    (is eq :composed (facts :none))
    (is equal (differs) (facts :required))
    (is equal (differs) (facts :required (compose-if-match "If-Match" "false")))
    (is equal (differs) (facts :required (compose-param "If-Match" "header")))
    (is equal (differs) (facts :none (compose-if-match)))
    (is equal (differs) (facts :none (compose-if-match "IF-MATCH" "false")))
    ;; another header, and If-Match elsewhere
    (is equal (differs) (facts :required (compose-if-match "If-None-Match")))
    (is eq :composed (compose-facts :method :post
                                    :extra (compose-params (compose-param "If-Match" "cookie"))))))

(defun compose-key ()
  "The flow source of the shared Idempotency-Key parameter, as a real document has it."
  "{$ref: \"#/components/parameters/IdempotencyKey\"}")

(defun compose-inline-key (&key (name "Idempotency-Key") (in "header") (required "false")
                                (schema "{type: string, minLength: 1, maxLength: 128}"))
  "The flow source of a parameter written out in place of the shared one."
  (format nil "{name: ~A, in: ~A, required: ~A, schema: ~A}" name in required schema))

(defun compose-key-op (id parameters &optional (conflict? t))
  "The flow source of a POST with PARAMETERS, sources, that documents a 409 when CONFLICT?."
  (compose-op id :responses (format nil "{\"201\": {description: ok}~@[, ~A~]}"
                                    (and conflict? "\"409\": {description: conflict}"))
                 :extra (and parameters (apply #'compose-params parameters))))

(defun compose-key-facts (key parameters &key (conflict? t) item components
                                              (shared *compose-shared-key*))
  "The outcome of one POST whose manifest declares KEY and whose document has PARAMETERS,
over a base with the section SHARED."
  (compose-outcome
   (list (compose-one
          :paths (format nil "{/b: {~@[parameters: [~A], ~]post: ~A}}" item
                         (compose-key-op "archives.a" parameters conflict?))
          :components components
          :operations (list (list :post "/b" "archives.a" :request (list :idempotency-key key)))))
   :base (compose-base :sections (and shared (list shared)))))

(define-test an-operation-that-declares-a-key-and-has-no-gate-is-refused
  ;; the document declares the key and the manifest no stage for it, and the other way
  (let ((differs (compose-mismatch :idempotency-key-mismatch "b" "post" "idempotency-key")))
    (is eq :composed (compose-key-facts :accepted (list (compose-key))))
    (is eq :composed (compose-key-facts :accepted '() :item (compose-key)))
    (is eq :composed (compose-key-facts :none '()))
    (is equal differs (compose-key-facts :none (list (compose-key))))
    (is equal differs (compose-key-facts :none (list (compose-inline-key :name "IDEMPOTENCY-key"))))
    (is equal differs (compose-key-facts :accepted '()))
    ;; another header, and the name elsewhere
    (is equal differs (compose-key-facts :accepted
                                         (list (compose-inline-key :name "Idempotency-Keys"))))
    (is equal differs (compose-key-facts :accepted (list (compose-inline-key :in "cookie"))))
    (is eq :composed (compose-key-facts :none (list (compose-inline-key :in "cookie"))))))

(define-test a-key-is-declared-by-the-shared-parameter-alone
  (let ((refused (compose-mismatch :idempotency-key-not-shared "b" "post" "idempotency-key")))
    ;; through a component of the fragment, and through two
    (is eq :composed
        (compose-key-facts :accepted '("{$ref: \"#/components/parameters/archives.K\"}")
                           :components (format nil "{parameters: {archives.K: ~A}}" (compose-key))))
    (is eq :composed
        (compose-key-facts :accepted '("{$ref: \"#/components/parameters/archives.J\"}")
                           :components (format nil "{parameters: {archives.J: {$ref: \"#/components/parameters/archives.K\"}, archives.K: ~A}}" (compose-key))))
    ;; written out: the same text, another schema, required
    (is equal refused (compose-key-facts :accepted (list (compose-inline-key))))
    (is equal refused (compose-key-facts :accepted
                                         (list (compose-inline-key
                                                :schema "{type: string, maxLength: 10}"))))
    (is equal refused (compose-key-facts :accepted
                                         (list (compose-inline-key :schema "{type: integer}"))))
    (is equal refused (compose-key-facts :accepted
                                         (list (compose-inline-key :required "true"))))
    ;; written out in a component of the fragment
    (is equal refused
        (compose-key-facts :accepted '("{$ref: \"#/components/parameters/archives.K\"}")
                           :components (format nil "{parameters: {archives.K: ~A}}"
                                               (compose-inline-key))))
    ;; the operation's own takes the place of the path item's shared one
    (is equal refused (compose-key-facts :accepted (list (compose-inline-key :name "idempotency-key"))
                                         :item (compose-key)))
    ;; a base without the shared parameter has none to refer to
    (is equal refused (compose-key-facts :accepted (list (compose-inline-key)) :shared nil))
    ;; a shared parameter that is required does not let a client send no key
    (is equal refused
        (compose-key-facts :accepted (list (compose-key))
                           :shared (format nil "  parameters: {IdempotencyKey: ~A}"
                                           (compose-inline-key :required "true"))))))

(define-test an-operation-that-takes-a-key-documents-a-409
  (is equal (compose-mismatch :idempotency-key-without-conflict "b" "post" "409")
      (compose-key-facts :accepted (list (compose-key)) :conflict? nil))
  ;; the rule is of an operation that takes a key, and the composer adds no 409
  (is eq :composed (compose-key-facts :none '() :conflict? nil)))

(define-test a-fault-about-a-key-names-the-operation-that-has-it
  (flet ((outcome (first second)
           "Of two POSTs, /b and /c, each a list (PARAMETERS CONFLICT?)."
           (compose-outcome
            (list (compose-one
                   :paths (format nil "{/b: {post: ~A}, /c: {post: ~A}}"
                                  (apply #'compose-key-op "archives.a" first)
                                  (apply #'compose-key-op "archives.c" second))
                   :operations '((:post "/b" "archives.a" :request (:idempotency-key :accepted))
                                 (:post "/c" "archives.c" :request (:idempotency-key :accepted)))))
            :base (compose-base :sections (list *compose-shared-key*)))))
    (let ((good (list (list (compose-key)) t)))
      (is eq :composed (outcome good good))
      (dolist (row (list (list (list '() t) :idempotency-key-mismatch "idempotency-key")
                         (list (list (list (compose-inline-key)) t)
                               :idempotency-key-not-shared "idempotency-key")
                         (list (list (list (compose-key)) nil)
                               :idempotency-key-without-conflict "409")))
        (destructuring-bind (bad reason detail) row
          (is equal (compose-mismatch reason "b" "post" detail) (outcome bad good))
          (is equal (compose-mismatch reason "c" "post" detail) (outcome good bad)))))))

(define-test the-facts-are-looked-at-in-their-order
  (let ((query (compose-param "q" "query"))
        (stray (compose-param "x" "path" ", required: true, schema: {}")))
    (flet ((reason (&rest arguments) (first (apply #'compose-facts :method :post arguments))))
      (is eq :security-mismatch
          (compose-reason (list (compose-one :paths (format nil "{/b: {get: ~A}}" (compose-op "archives.a" :security "[]" :extra (compose-params query)))))))
      (is eq :query-mismatch (reason :extra (compose-params query stray)))
      (is eq :path-parameter-mismatch (reason :extra (compose-params stray) :request '(:body :json)))
      (is eq :body-mismatch (reason :request '(:body :json :validator :required)))
      (is eq :validator-mismatch
          (reason :request '(:validator :required)
                  :components "{schemas: {archives.S: {$ref: \"#/components/schemas/archives.Y\"}}}"))
      (is eq :validator-mismatch
          (reason :request '(:validator :required :idempotency-key :accepted)))
      (is eq :idempotency-key-mismatch
          (reason :request '(:idempotency-key :accepted)
                  :components "{schemas: {archives.S: {$ref: \"#/components/schemas/archives.Y\"}}}"))))
  ;; a rule looks at every capability before the next one does
  (is equal '(:query-mismatch "reader" "/paths/~1r/get" "q")
      (compose-outcome
       (list (compose-one :paths (format nil "{/b: {get: ~A}}" (compose-op "archives.a" :extra (compose-body "a/b"))))
             (compose-reader :paths (format nil "{/r: {get: ~A}}" (compose-op "reader.a" :tag "Reader" :extra (compose-params (compose-param "q" "query")))))))))

;;; Rules that had no test of their own

(define-test a-base-callback-and-a-fragment-component-callback-share-no-identifier
  (is equal '(:duplicate-operation-id "archives" "/components/callbacks/archives.C/e/post/operationId" "archives.c")
      (compose-outcome (list (compose-one :components "{callbacks: {archives.C: {e: {post: {operationId: archives.c, tags: [Archives]}}}}}"))
                       :base (compose-base :sections '("  callbacks: {Done: {e: {post: {operationId: archives.c}}}}")))))

(defun compose-head (head-responses head-security &optional request)
  (compose-outcome
   (list (compose-one :paths (format nil "{/b: {get: ~A, head: ~A}}"
                                     (compose-op "archives.a" :security (if request "[]" "[{session: []}]"))
                                     (compose-op "archives.h" :security head-security :responses head-responses))
                      :operations (list (list :get "/b" "archives.a" :request request)
                                        (list :head "/b" "archives.h" :request request))))))

(define-test a-declared-head-writes-no-status-of-the-composer
  (is equal '(:composer-owned-status "archives" "/paths/~1b/head/responses/500" "500")
      (compose-head "{\"500\": {description: x}}" "[{session: []}]")))

(define-test the-security-of-a-declared-head-is-compared
  (is equal '(:security-mismatch "archives" "/paths/~1b/head/security" nil)
      (compose-head "{\"200\": {description: x}}" "[{session: []}]" '(:authentication :none))))

(define-test a-security-fault-is-blamed-on-its-capability
  (is equal '(:security-mismatch "reader" "/paths/~1r/get/security" nil)
      (compose-outcome (list (compose-one)
                             (compose-reader :paths (format nil "{/r: {get: ~A}}" (compose-op "reader.a" :tag "Reader" :security "[]")))))))

(define-test the-sections-of-the-base-keep-their-order
  (let ((document (compose-run (list (compose-one :components "{schemas: {archives.S: {}}}"))
                               :base (compose-base :schemes-first t))))
    (is equal '("securitySchemes" "schemas" "responses") (compose-names document "components"))))

(define-test the-scopes-of-a-flow-are-data
  (is eq :composed
      (compose-outcome (list (compose-one
                              :paths (format nil "{/b: {get: ~A}}"
                                             (compose-op "archives.a" :security "[{session: []}, {bearer: []}, {flow: []}]"))))
                       :base (compose-base :schemes ", flow: {type: oauth2, flows: {implicit: {authorizationUrl: \"https://x\", scopes: {schema: d}}}}"))))

(define-test a-security-requirement-is-data
  (is eq :composed
      (compose-outcome (list (compose-one :paths (format nil "{/b: {get: ~A}}" (compose-op "archives.a" :security "[{session: []}, {bearer: []}, {schema: []}]"))))
                       :base (compose-base :schemes ", schema: {type: http, scheme: bearer}"))))

(define-test the-parameters-of-an-inline-link-are-data
  (is eq :composed
      (compose-cycle "{responses: {archives.R: {description: d, links: {l: {operationId: archives.a, parameters: {schema: x}}}}}}")))

(define-test a-reference-directly-in-a-map-of-names-is-resolved
  (is equal '(:unresolved-reference "archives" "/components/responses/archives.R/headers" "#/components/headers/archives.Y")
      (compose-cycle "{responses: {archives.R: {description: d, headers: {$ref: \"#/components/headers/archives.Y\"}}}}")))

(define-test a-note-of-a-media-types-schema-holds-no-schema-object
  (is eq :composed
      (compose-cycle "{responses: {archives.R: {description: d, content: {a/b: {schema: {externalDocs: {url: \"https://x\", schema: {bogus: 1}}}}}}}}")))

(define-test a-base-section-that-is-no-object-is-left-to-the-structure
  (is equal '(:structure nil "/components/headers")
      (subseq (compose-outcome (list (compose-one)) :base (compose-base :sections '("  headers: 5"))) 0 3)))

(define-test a-chain-of-references-too-long-to-evaluate-fails
  (is equal '(:schema-outside-profile "archives" "/components/schemas/archives.S0" "too-deep")
      (compose-cycle
       (format nil "{schemas: {~{~A, ~}archives.S40: {type: object}}}"
               (mapcar (lambda (i) (format nil "archives.S~D: {$ref: \"#/components/schemas/archives.S~D\"}" i (1+ i)))
                       (alexandria:iota 40))))))

(define-test a-response-key-that-is-no-status-fails
  (dolist (key '("4XX" "5XX" "default" "20" "2000"))
    (is equal (list :bad-response-key "archives"
                    (format nil "/paths/~~1b/get/responses/~A" key) key)
        (compose-outcome
         (list (compose-one :paths (format nil "{/b: {get: ~A}}"
                                           (compose-op "archives.a" :responses (format nil "{\"~A\": {description: d}}" key))))))
        key))
  (let ((callback "callbacks: {done: {\"{$request.body#/u}\": {post: {operationId: archives.done, tags: [Archives], responses: {default: {description: no}}}}}}"))
    (is eq :bad-response-key
        (first (compose-outcome
                (list (compose-one :paths (format nil "{/b: {get: ~A}}"
                                                  (compose-op "archives.a" :extra callback))))))))) 

(define-test the-schemas-under-the-content-of-a-parameter-and-a-header-are-judged
  (is equal '(:schema-outside-profile "archives" "/paths/~1api~1v1~1archives~1b/get/parameters/0/content/a~1b/schema" "unknown-keyword")
      (compose-facts :request '(:query ("p"))
                     :extra "parameters: [{name: p, in: query, content: {a/b: {schema: {bogus: 1}}}}]")
      "the pointer is that of the composed document")
  (is equal '(:schema-outside-profile "archives" "/components/headers/archives.H/content/a~1b/schema" "unknown-keyword")
      (compose-cycle "{headers: {archives.H: {content: {a/b: {schema: {bogus: 1}}}}}}")))

(define-test the-report-of-a-failed-composition-says-all-four
  (is string= "The document cannot be composed (duplicate-tag), capability archives at \"/tags/0\": Operations."
      (handler-case
          (progn (compose-run (list (compose-one :tags "[{name: Operations}]"
                                                 :paths (format nil "{/b: {get: ~A}}" (compose-op "archives.a" :tag "Operations")))))
                 "")
        (composition-failed (condition) (princ-to-string condition)))))

;;; Cost

(define-test five-hundred-operations-and-schemas-compose-in-time
  (flet ((index-list (function)
           (format nil "~{~A~^, ~}" (mapcar function (alexandria:iota 500)))))
    (let* ((paths (format nil "{~A}" (index-list (lambda (i)
                                                   (format nil "/p~D: {get: ~A}" i
                                                           (compose-op (format nil "archives.o~D" i)
                                                                       :responses (format nil "{\"200\": {description: d, content: {application/json: {schema: {$ref: \"#/components/schemas/archives.S~D\"}}}}}" i)))))))
           ;; every schema reaches every other through a property
           (schemas (format nil "{schemas: {~A}}" (index-list (lambda (i)
                                                                (format nil "archives.S~D: {type: object, properties: {next: {$ref: \"#/components/schemas/archives.S~D\"}}}" i (mod (1+ i) 500))))))
           (part (compose-one :paths paths :components schemas
                              :operations (mapcar (lambda (i)
                                                    (list :get (format nil "/p~D" i) (format nil "archives.o~D" i)))
                                                  (alexandria:iota 500))))
           (fragments (compose-fragments (list part)))
           (mounts (compose-mounts '("archives")))
           (table (compose-route-table-of mounts (list part)))
           (base (compose-base))
           (start (get-internal-real-time))
           (outcome (handler-case
                        (sb-ext:with-timeout 15
                          (compose base fragments mounts table :version "1")
                          :composed)
                      (sb-ext:timeout () :timed-out))))
      (format t "~&compose of 500 operations and 500 schemas: ~,2F s~%"
              (/ (- (get-internal-real-time) start) internal-time-units-per-second))
      (is eq :composed outcome))))
