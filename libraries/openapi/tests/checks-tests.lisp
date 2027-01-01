(in-package #:konbini.lib.openapi.tests)

;;;; The checks of one fragment and of the base document (ADR 0008, "Source
;;;; layout and fragment profile" and "Naming, components, and references";
;;;; AC 1 and 2). The fixtures are written as sources and read by the reader,
;;;; so that each check is shown on what a build would give it.

(defun join-lines (lines)
  (format nil "~{~A~%~}" lines))

(defun indent (text)
  "TEXT, lines each ended with a line feed, two spaces further in."
  (with-input-from-string (in text)
    (with-output-to-string (out)
      (do ((line (read-line in nil) (read-line in nil)))
          ((null line))
        (format out "  ~A~%" line)))))

(defparameter *operation-source*
  (join-lines '("operationId: archives.listBookmarks"
                "tags: [Archives]"
                "responses:"
                "  \"200\": {$ref: \"#/components/responses/archives.Page\"}")))

(defun paths-source (path &optional (operation *operation-source*) (method "get"))
  (format nil "~S:~%  ~A:~%~A" path method (indent (indent operation))))

(defun fragment-source (&key (marker "x-konbini-fragment: 1") (capability "capability: archives")
                             (tags "tags: [{name: Archives, description: Saved things}]")
                             (paths (paths-source "/bookmarks/{bookmark_id}"))
                             (components (join-lines '("schemas:" "  archives.Bookmark: {type: object}"
                                                       "responses:" "  archives.Page: {description: A page}")))
                             (extra ""))
  (format nil "~@[~A~%~]~@[~A~%~]~@[~A~%~]~@[paths:~%~A~]~@[components:~%~A~]~A"
          marker capability tags
          (and paths (indent paths)) (and components (indent components)) extra))

(defun fragment-outcome (source)
  "(REASON POINTER) of the refusal of SOURCE as a fragment, or :ACCEPTED."
  (handler-case (progn (check-fragment (read-source source)) :accepted)
    (fragment-invalid (condition)
      (list (document-invalid-reason condition) (document-invalid-pointer condition)))))

(defun fragment-detail (source)
  (handler-case (progn (check-fragment (read-source source)) :accepted)
    (fragment-invalid (condition) (document-invalid-detail condition))))

(defun path-outcome (path)
  (fragment-outcome (fragment-source :paths (paths-source path))))

(defun operation-outcome (&rest lines)
  (fragment-outcome (fragment-source :paths (paths-source "/b" (join-lines lines)))))

(defun components-outcome (&rest lines)
  (fragment-outcome (fragment-source :components (join-lines lines))))

(define-test a-source-with-two-equal-members-must-be-refused-before-any-check
  (fail (check-fragment (read-source (fragment-source :extra (format nil "capability: archives~%"))))
      source-refused))

(define-test a-valid-fragment-is-accepted-and-answers-its-capability-and-value
  (let* ((source (fragment-source))
         (checked (check-fragment (read-source source))))
    (true (fragment? checked))
    (is equal "archives" (fragment-capability checked))
    (true (json-equal? (read-source source) (fragment-document checked)))
    (is eq :accepted (fragment-outcome (fragment-source :components nil)))))

(define-test the-check-takes-a-json-object-and-nothing-else
  (fail (check-fragment (json-array)) type-error)
  (fail (check-fragment 1) type-error)
  (fail (check-base "x") type-error))

(define-test a-fragment-has-the-marker-of-version-one
  (is equal '(:missing-marker "") (fragment-outcome (fragment-source :marker nil)))
  (dolist (marker '("x-konbini-fragment: 2" "x-konbini-fragment: \"1\"" "x-konbini-fragment: 1.0"))
    (is equal '(:bad-marker "/x-konbini-fragment") (fragment-outcome (fragment-source :marker marker))
        "~A" marker)))

(define-test a-fragment-declares-a-public-capability-identifier
  (is equal '(:missing-member "") (fragment-outcome (fragment-source :capability nil)))
  (dolist (text '("Archives" "my_thing" "\"\"" "a b" "7.a" "[archives]" "1"))
    (is equal '(:bad-capability "/capability")
        (fragment-outcome (fragment-source :capability (format nil "capability: ~A" text)))
        "~A" text))
  (dolist (text '("koseki" "akaibu" "shimbun" "tenki"))
    (is equal '(:service-name "/capability")
        (fragment-outcome (fragment-source :capability (format nil "capability: ~A" text)))
        "~A" text)))

(define-test a-fragment-has-no-other-root-member
  (dolist (name '("openapi" "info" "servers" "security" "webhooks" "externalDocs" "x-other"
                  "jsonSchemaDialect"))
    (is equal (list :forbidden-member (format nil "/~A" name))
        (fragment-outcome (fragment-source :extra (format nil "~A: []~%" name)))
        "~A" name)))

(define-test a-fragment-has-tags-and-paths
  (is equal '(:missing-member "") (fragment-outcome (fragment-source :tags nil)))
  (is equal '(:missing-member "") (fragment-outcome (fragment-source :paths nil)))
  (is equal '(:bad-type "/paths") (fragment-outcome (fragment-source :paths nil :extra "paths: []
")))
  (is equal '(:bad-type "/components") (fragment-outcome (fragment-source :components nil :extra "components: 1
"))))

(define-test tags-are-tag-objects-with-distinct-names
  (flet ((tags (text) (fragment-outcome (fragment-source :tags text))))
    (is equal '(:bad-type "/tags") (tags "tags: Archives"))
    (is equal '(:bad-type "/tags/0") (tags "tags: [Archives]"))
    (is equal '(:bad-tag "/tags/0") (tags "tags: [{description: x}]"))
    (is equal '(:bad-tag "/tags/0") (tags "tags: [{name: ''}]"))
    (is equal '(:bad-tag "/tags/0") (tags "tags: [{name: 1}]"))
    (is equal '(:duplicate-tag "/tags/1") (tags "tags: [{name: Archives}, {name: Archives}]"))
    (is equal '(:extension "/tags/0/x-a") (tags "tags: [{name: Archives, x-a: 1}]"))
    (is eq :accepted (tags "tags: [{name: Archives}, {name: Other}]"))))

;;; Paths (AC 2)

(define-test a-fragment-path-is-a-relative-adr-0003-template
  (is eq :accepted (path-outcome "/bookmarks"))
  (is eq :accepted (path-outcome "/bookmarks/{bookmark_id}/tags"))
  (is eq :accepted (path-outcome "/api/v2/x"))
  (dolist (case '(("/bookmarks/" :trailing-slash)
                  ("/" :trailing-slash)
                  ("bookmarks" :no-leading-slash)
                  ("/bookmarks?a=1" :query)
                  ("/bookmarks#a" :fragment)
                  ("/book%20marks" :percent-escape)
                  ("/book\\\\marks" :backslash)
                  ("/*" :wildcard)
                  ("/bookmarks//x" :empty-segment)
                  ("//example.org/x" :empty-segment)
                  ("https://example.org/x" :no-leading-slash)
                  ("/bookmarks/../x" :dot-segment)
                  ("/./x" :dot-segment)
                  ("/bookmarks/{bookmarkId}" :bad-parameter)
                  ("/bookmarks/{}" :bad-parameter)
                  ("/bookmarks/a{id}" :bad-parameter)
                  ("/{id}/{id}" :duplicate-parameter)
                  ("/Bookmarks" :bad-literal)
                  ("/book_marks" :bad-literal)
                  ("/book:marks" :bad-literal)
                  ("" :empty)
                  ("/api/v1" :includes-version-root)
                  ("/api/v1/bookmarks" :includes-version-root)))
    (destructuring-bind (path detail) case
      (let ((source (fragment-source :paths (paths-source path))))
        (is eq :bad-path (first (let ((o (fragment-outcome source))) (if (consp o) o (list o))))
            "~S" path)
        (is eq detail (fragment-detail source) "~S" path))))
  (dolist (path '("/x/api/v1" "/x/api/v1/y" "/api/api/v1"))
    (is eq :includes-api-root (fragment-detail (fragment-source :paths (paths-source path))) "~S" path)))

(define-test the-pointer-of-a-path-is-escaped
  (is equal '(:bad-path "/paths/~1a~1") (path-outcome "/a/"))
  (is equal '(:bad-path "/paths/~1a~0b") (path-outcome "/a~b")))

;;; Path items and operations

(define-test a-path-item-holds-only-its-members
  (flet ((item (&rest lines)
           (fragment-outcome (fragment-source :paths (format nil "/b:~%~A" (indent (join-lines lines)))))))
    (is eq :accepted (item "summary: s" "description: d" "parameters: []"))
    (is equal '(:forbidden-member "/paths/~1b/options") (item "options: {}"))
    (is equal '(:forbidden-member "/paths/~1b/trace") (item "trace: {}"))
    (is equal '(:extension "/paths/~1b/x-a") (item "x-a: 1"))
    (is equal '(:server-url "/paths/~1b/servers") (item "servers: [{url: \"https://x\"}]"))
    (is equal '(:bad-type "/paths/~1b/get") (item "get: 1"))
    (is equal '(:bad-type "/paths/~1b") (fragment-outcome (fragment-source :paths "/b: 1
")))
    (is eq :accepted (item "$ref: \"#/components/pathItems/archives.Item\""))))

(define-test every-operation-has-an-identifier-of-its-capability
  (is eq :accepted (operation-outcome "operationId: archives.list2Things" "tags: [Archives]"))
  (is equal '(:missing-operation-id "/paths/~1b/get") (operation-outcome "tags: [Archives]"))
  (dolist (id '("listBookmarks" "archives." "archives.ListBookmarks" "archives.list_b"
                "archives.list.all" "archives.1a" "1" "[archives.a]"))
    (is equal '(:bad-operation-id "/paths/~1b/get/operationId")
        (operation-outcome (format nil "operationId: ~A" id) "tags: [Archives]") "~A" id))
  (is equal '(:foreign-operation-id "/paths/~1b/get/operationId")
      (operation-outcome "operationId: reader.listArticles" "tags: [Archives]"))
  (is equal '(:foreign-operation-id "/paths/~1b/get/operationId")
      (operation-outcome "operationId: archive.list" "tags: [Archives]"))
  (dolist (id '("archives.listAkaibu" "archives.koseki" "archives.toTenkiNow" "archives.shimbunFeed"))
    (is equal '(:service-name "/paths/~1b/get/operationId")
        (operation-outcome (format nil "operationId: ~A" id) "tags: [Archives]") "~A" id))
  (is equal '(:duplicate-operation-id "/paths/~1c/get/operationId")
      (fragment-outcome
       (fragment-source :paths (concatenate 'string (paths-source "/b") (paths-source "/c")))))
  (is equal '(:duplicate-operation-id "/paths/~1b/post/operationId")
      (fragment-outcome
       (fragment-source :paths (concatenate 'string (paths-source "/b")
                                            (format nil "  post:~%~A" (indent (indent *operation-source*)))))))
  (is eq :accepted
      (fragment-outcome
       (fragment-source :paths (concatenate 'string (paths-source "/b")
                                            (paths-source "/c" (join-lines '("operationId: archives.other"
                                                                             "tags: [Archives]")))))))
  (is eq :accepted
      (fragment-outcome (fragment-source :paths (paths-source "/b" *operation-source* "delete")))))

(define-test every-operation-has-a-tag-of-the-fragment
  (is equal '(:missing-tags "/paths/~1b/get") (operation-outcome "operationId: archives.a"))
  (is equal '(:missing-tags "/paths/~1b/get") (operation-outcome "operationId: archives.a" "tags: []"))
  (is equal '(:bad-type "/paths/~1b/get/tags") (operation-outcome "operationId: archives.a" "tags: Archives"))
  (is equal '(:undeclared-tag "/paths/~1b/get/tags/1")
      (operation-outcome "operationId: archives.a" "tags: [Archives, Reader]"))
  (is equal '(:undeclared-tag "/paths/~1b/get/tags/0") (operation-outcome "operationId: archives.a" "tags: [1]")))

(define-test an-operation-has-no-extension
  (is equal '(:extension "/paths/~1b/get/x-a")
      (operation-outcome "operationId: archives.a" "tags: [Archives]" "x-a: 1")))

;;; No extension anywhere (owner decision 21, point 6)

(define-test a-fragment-holds-no-extension
  (flet ((operation (member pointer)
           (is equal (list :extension (concatenate 'string "/paths/~1b/get" pointer))
               (operation-outcome "operationId: archives.a" "tags: [Archives]" member)
               "~A" member))
         (components (text pointer)
           (is equal (list :extension (concatenate 'string "/components" pointer))
               (components-outcome text)
               "~A" text)))
    (is equal '(:extension "/paths/x-p") (fragment-outcome (fragment-source :paths "x-p: {}
")))
    (is equal '(:extension "/tags/0/externalDocs/x-a")
        (fragment-outcome (fragment-source :tags "tags: [{name: Archives, externalDocs: {url: \"https://x\", x-a: 1}}]")))
    (operation "externalDocs: {url: \"https://x\", x-a: 1}" "/externalDocs/x-a")
    (operation "parameters: [{name: q, in: query, x-a: 1}]" "/parameters/0/x-a")
    (operation "requestBody: {content: {}, x-a: 1}" "/requestBody/x-a")
    (operation "requestBody: {content: {a/b: {x-a: 1}}}" "/requestBody/content/a~1b/x-a")
    (operation "requestBody: {content: {a/b: {encoding: {f: {x-a: 1}}}}}"
               "/requestBody/content/a~1b/encoding/f/x-a")
    (operation "responses: {x-a: {}}" "/responses/x-a")
    (operation "responses: {\"200\": {x-a: 1}}" "/responses/200/x-a")
    (operation "responses: {\"200\": {headers: {H: {x-a: 1}}}}" "/responses/200/headers/H/x-a")
    (operation "responses: {\"200\": {links: {l: {x-a: 1}}}}" "/responses/200/links/l/x-a")
    (operation "callbacks: {c: {x-a: {}}}" "/callbacks/c/x-a")
    (operation "callbacks: {c: {e: {x-a: 1}}}" "/callbacks/c/e/x-a")
    (components "x-a: 1" "/x-a")
    (components "parameters: {archives.P: {name: q, in: query, x-a: 1}}" "/parameters/archives.P/x-a")
    (components "requestBodies: {archives.B: {x-a: 1}}" "/requestBodies/archives.B/x-a")
    (components "responses: {archives.R: {x-a: 1}}" "/responses/archives.R/x-a")
    (components "headers: {archives.H: {x-a: 1}}" "/headers/archives.H/x-a")
    (components "links: {archives.L: {x-a: 1}}" "/links/archives.L/x-a")
    (components "links: {archives.L: {server: {x-a: 1}}}" "/links/archives.L/server/x-a")
    (components "examples: {archives.E: {value: 1, x-a: 1}}" "/examples/archives.E/x-a")
    (components "pathItems: {archives.I: {x-a: 1}}" "/pathItems/archives.I/x-a")
    (components "callbacks: {archives.C: {x-a: {}}}" "/callbacks/archives.C/x-a")
    (components "schemas: {archives.S: {x-a: 1}}" "/schemas/archives.S/x-a")
    (components "schemas: {archives.S: {properties: {a: {x-a: 1}}}}" "/schemas/archives.S/properties/a/x-a")
    (components "schemas: {archives.S: {externalDocs: {url: \"https://x\", x-a: 1}}}"
                "/schemas/archives.S/externalDocs/x-a")
    (components "schemas: {archives.S: {discriminator: {propertyName: k, x-a: 1}}}"
                "/schemas/archives.S/discriminator/x-a")
    ;; the marker is the root's and no other object's
    (operation "x-konbini-fragment: 1" "/x-konbini-fragment")
    ;; a path item hidden in an extension of a parameter (the WP18 review)
    (operation "parameters: [{name: q, in: query, x-p: {get: {operationId: archives.h}}}]"
               "/parameters/0/x-p")))

(define-test a-name-or-data-that-begins-x-is-no-extension
  (flet ((components (&rest lines)
           (is eq :accepted (apply #'components-outcome lines) "~A" lines))
         (operation (member)
           (is eq :accepted (operation-outcome "operationId: archives.a" "tags: [Archives]" member)
               "~A" member)))
    (components "schemas: {archives.S: {properties: {x-thing: {type: string}}, required: [x-thing]}}")
    (components "schemas: {archives.S: {patternProperties: {x-t: {}}, $defs: {x-d: {}}, dependentSchemas: {x-s: {}}, dependentRequired: {x-r: []}}}")
    (components "schemas: {archives.S: {discriminator: {propertyName: k, mapping: {x-k: \"#/components/schemas/archives.S\"}}}}")
    (components "schemas: {archives.S: {example: {x-a: 1}, default: {x-a: 1}, const: {x-a: 1}, enum: [{x-a: 1}], examples: [{x-a: 1}]}}")
    (components "examples: {archives.E: {value: {x-a: 1}}}")
    (components "links: {archives.L: {operationId: archives.a, parameters: {x-a: {x-b: 1}}, requestBody: {x-a: 1}}}")
    (operation "responses: {\"200\": {links: {x-l: {parameters: {x-a: 1}}}}}")
    (operation "responses: {\"200\": {content: {x-custom/type: {encoding: {x-f: {}}, examples: {x-e: {value: 1}}}}, headers: {X-Rate: {}, x-rate: {}}}}")
    (operation "callbacks: {x-c: {}}")
    (operation "security: [{x-scheme: [x-scope]}]")
    (is eq :accepted
        (fragment-outcome
         (fragment-source :capability "capability: x-y"
                          :paths (paths-source "/b" (join-lines '("operationId: x-y.a" "tags: [Archives]")))
                          :components (join-lines '("schemas: {x-y.S: {}}")))))))

;;; Components

(define-test every-component-key-begins-with-the-capability
  (dolist (section '("schemas" "responses" "parameters" "examples" "requestBodies" "headers"
                     "callbacks" "links" "pathItems"))
    (is equal (list :bad-component-name (format nil "/components/~A/Bookmark" section))
        (components-outcome (format nil "~A: {Bookmark: {}}" section)) "~A" section)
    (is eq :accepted (components-outcome (format nil "~A: {archives.Bookmark: {}}" section))
        "~A" section))
  (dolist (name '("reader.X" "archives." "archives" "archivesX" "archivesXfoo" "archives-a.b" "Archives.X" "\"archives.a b\""
                  "\"archives.a/b\"" "Problem" "Uuid"))
    (is eq :bad-component-name
        (let ((o (components-outcome (format nil "schemas: {~A: {}}" name))))
          (if (consp o) (first o) o))
        "~A" name))
  (is eq :accepted (components-outcome "schemas: {archives.a.b-c_D9: {}}")))

(define-test only-the-component-sections-of-a-fragment-are-allowed
  (is equal '(:forbidden-member "/components/securitySchemes")
      (components-outcome "securitySchemes: {archives.x: {}}"))
  (is equal '(:extension "/components/x-a") (components-outcome "x-a: 1"))
  (is equal '(:bad-type "/components/schemas") (components-outcome "schemas: 1")))

(define-test a-path-item-in-the-components-is-checked-as-one-in-paths
  (is equal '(:foreign-operation-id "/components/pathItems/archives.I/get/operationId")
      (components-outcome "pathItems:" "  archives.I:" "    get:"
                          "      operationId: reader.x" "      tags: [Archives]")))

;;; References and servers, wherever they stand

(define-test only-local-references-are-allowed
  (flet ((schema (text) (components-outcome "schemas:" (format nil "  archives.S: ~A" text))))
    (dolist (reference '("\"https://example.org/s.json\"" "\"http://example.org/s\""
                         "\"file:///etc/x\"" "\"data:application/json,{}\"" "\"pkg:x/y\""
                         "\"other.yaml#/components/schemas/archives.S\"" "\"s.yaml\"" "\"#\""
                         "\"#anchor\"" "\"#components/schemas/x\"" "\"#/a~2b\"" "\"#/a~\""
                         "\"#/a%2Fb\"" "\"\"" "1" "{}"))
      (is equal '(:bad-reference "/components/schemas/archives.S/$ref")
          (schema (format nil "{$ref: ~A}" reference)) "~A" reference))
    (is eq :accepted (schema "{$ref: \"#/components/schemas/archives.S~0~1x\"}"))
    (is eq :accepted (schema "{$ref: \"#/components/schemas/Problem\"}"))
    (is equal '(:bad-reference "/components/schemas/archives.S/$dynamicRef")
        (schema "{$dynamicRef: \"https://x\"}"))
    (is equal '(:bad-reference "/components/schemas/archives.S/allOf/0/$ref")
        (schema "{allOf: [{$ref: \"x.json\"}]}"))))

(define-test external-values-and-operation-references-are-refused
  (is equal '(:bad-reference "/components/examples/archives.E/externalValue")
      (components-outcome "examples: {archives.E: {externalValue: \"https://x\"}}"))
  (is equal '(:bad-reference "/components/links/archives.L/operationRef")
      (components-outcome "links: {archives.L: {operationRef: \"https://x#/paths/~1a/get\"}}"))
  (is eq :accepted
      (components-outcome "links: {archives.L: {operationRef: \"#/paths/~1a/get\"}}")))

(define-test a-server-url-is-refused-wherever-it-stands
  (is equal '(:server-url "/paths/~1b/get/servers")
      (operation-outcome "operationId: archives.a" "tags: [Archives]" "servers: [{url: /x}]"))
  (is equal '(:server-url "/components/links/archives.L/server")
      (components-outcome "links: {archives.L: {server: {url: /x}}}"))
  (is equal '(:server-url "/components/callbacks/archives.C/e/servers")
      (components-outcome "callbacks: {archives.C: {e: {servers: []}}}"))
  (is eq :accepted (components-outcome "schemas: {archives.S: {properties: {servers: {type: array}, server: {type: object}}}}")))

(define-test nullable-is-forbidden
  (is equal '(:nullable "/components/schemas/archives.S/properties/a/nullable")
      (components-outcome "schemas: {archives.S: {properties: {a: {type: string, nullable: true}}}}"))
  (is equal '(:nullable "/components/schemas/archives.S/nullable")
      (components-outcome "schemas: {archives.S: {nullable: false}}"))
  (is eq :accepted (components-outcome "schemas: {archives.S: {properties: {nullable: {type: boolean}}}}"))
  (is eq :accepted (components-outcome "schemas: {archives.S: {type: [string, \"null\"]}}")))

;;; The base document

(defparameter *unavailable-source*
  "ServiceUnavailableResponse: {headers: {Retry-After: {}}, content: {application/problem+json: {}}}")

(defparameter *other-added-responses*
  '("MalformedRequestResponse" "UnauthorizedResponse" "ForbiddenResponse" "NotAcceptableResponse"
    "PayloadTooLargeResponse" "UnsupportedMediaTypeResponse" "ValidationErrorResponse"
    "PreconditionRequiredResponse" "RateLimitedResponse"
    "RequestHeaderFieldsTooLargeResponse" "InternalErrorResponse")
  "The response components of +ADDED-RESPONSES+ but the 503's.")

(defun other-responses-source (&optional (names *other-added-responses*)
                                 (limited "{headers: {Retry-After: {}}}"))
  "The components NAMES, each empty but the 429's, which is LIMITED."
  (format nil "~{~A: ~A~^, ~}"
          (alexandria:mappend (lambda (name)
                                (list name (if (string= name "RateLimitedResponse") limited "{}")))
                              names)))

(defparameter *routing-sources* "NotFoundResponse: {}, MethodNotAllowedResponse: {}")

(defun base-operation-source (path)
  "The path item of the base's operation at PATH."
  (format nil "~A: {get: {operationId: ~A, security: []}}" path
          (cdr (assoc path '(("/health" . "operational.health")
                             ("/health/ready" . "operational.ready")
                             ("/openapi.json" . "operational.openapi"))
                      :test #'string=))))

(defun base-source (&key (openapi "openapi: \"3.1.2\"") (info "info: {title: Konbini, version: \"0.0.0-dev\"}")
                         (tags "tags: [{name: Operations}]")
                         (paths (join-lines (mapcar #'base-operation-source
                                                    '("/health" "/health/ready" "/openapi.json"))))
                         (schemas "Problem: {}, Uuid: {}, RequestId: {}, HealthLive: {}, HealthReady: {}, HealthNotReady: {}")
                         (responses (concatenate 'string "ProblemResponse: {}, " *unavailable-source*
                                                        ", " *routing-sources*
                                                        ", " (other-responses-source)))
                         (security "session: {type: apiKey}")
                         (extra ""))
  (format nil "~@[~A~%~]~@[~A~%~]~@[~A~%~]~@[paths:~%~A~]components:~%  schemas: {~A}~%  responses: {~A}~%  securitySchemes: {~A}~%~A"
          openapi info tags (and paths (indent paths)) schemas responses security extra))

(defun base-outcome (source)
  (handler-case (progn (check-base (read-source source)) :accepted)
    (base-invalid (condition)
      (list (document-invalid-reason condition) (document-invalid-pointer condition)))))

(define-test a-valid-base-is-accepted-and-answers-its-value
  (let* ((source (base-source))
         (checked (check-base (read-source source))))
    (true (base? checked))
    (true (json-equal? (read-source source) (base-document checked)))
    (is eq :accepted (base-outcome (base-source :tags nil)))))

(define-test the-base-has-only-its-members
  (dolist (name '("servers" "security" "webhooks" "x-a" "externalDocs" "capability"
                  "x-konbini-fragment"))
    (is equal (list :forbidden-member (format nil "/~A" name))
        (base-outcome (base-source :extra (format nil "~A: []~%" name))) "~A" name)))

(define-test the-base-is-openapi-3-1-2-with-info
  (is equal '(:missing-member "") (base-outcome (base-source :openapi nil)))
  (dolist (openapi '("openapi: \"3.1.0\"" "openapi: \"3.2.0\"" "openapi: 3.1" "openapi: \"3.0.3\""))
    (is equal '(:openapi-version "/openapi") (base-outcome (base-source :openapi openapi)) "~A" openapi))
  (is equal '(:missing-member "") (base-outcome (base-source :info nil)))
  (is equal '(:bad-type "/info") (base-outcome (base-source :info "info: x"))))

(define-test the-base-has-the-three-operational-paths-and-no-other
  (is equal '(:missing-member "") (base-outcome (base-source :paths nil)))
  (check-each-missing-path '("/health" "/health/ready" "/openapi.json"))
  (is equal '(:forbidden-path "/paths/~1debug")
      (base-outcome (base-source :paths (join-lines (list (base-operation-source "/health")
                                                          (base-operation-source "/health/ready")
                                                          (base-operation-source "/openapi.json")
                                                          "/debug: {get: {operationId: a.b, security: []}}"))))))

(defun check-each-missing-path (names)
  (dolist (missing names)
    (let ((paths (join-lines (mapcar #'base-operation-source
                                     (remove missing names :test #'string=)))))
      (is equal '(:missing-path "/paths") (base-outcome (base-source :paths paths)) "~A" missing))))

(define-test the-base-operations-are-anonymous
  (flet ((health (item)
           (base-outcome (base-source :paths (join-lines (list (format nil "/health: ~A" item)
                                                               (base-operation-source "/health/ready")
                                                               (base-operation-source "/openapi.json")))))))
    (is equal '(:not-anonymous "/paths/~1health/get") (health "{get: {}}"))
    (is equal '(:not-anonymous "/paths/~1health/get/security") (health "{get: {security: [{session: []}]}}"))
    (is equal '(:missing-operation "/paths/~1health") (health "{}"))
    (is equal '(:forbidden-member "/paths/~1health/post") (health "{get: {operationId: operational.health, security: []}, post: {}}"))
    (is eq :accepted (health "{get: {operationId: operational.health, security: []}, head: {security: []}}"))
    (is equal '(:not-anonymous "/paths/~1health/head") (health "{get: {operationId: operational.health, security: []}, head: {}}"))))

(define-test every-operation-of-the-base-has-an-identifier
  (flet ((outcome (path member)
           (base-outcome
            (base-source :paths (join-lines
                                 (mapcar (lambda (name)
                                           (if (string= name path)
                                               (format nil "~A: {get: {~@[~A, ~]security: []}}" name member)
                                               (base-operation-source name)))
                                         '("/health" "/health/ready" "/openapi.json")))))))
    (dolist (path '("/health" "/health/ready" "/openapi.json"))
      (dolist (member '(nil "operationId: ''" "operationId: 1" "operationId: null"))
        (is equal (list :missing-operation-id (format nil "/paths/~A/get" (pointer-token path)))
            (outcome path member) "~A ~A" path member)))))

(define-test the-base-supplies-the-shared-components
  (dolist (name '("Problem" "Uuid" "RequestId" "HealthLive" "HealthReady" "HealthNotReady"))
    (let ((schemas (format nil "~{~A: {}~^, ~}"
                           (remove name '("Problem" "Uuid" "RequestId" "HealthLive" "HealthReady"
                                          "HealthNotReady")
                                   :test #'string=))))
      (is equal (list :missing-component (format nil "/components/schemas/~A" name))
          (base-outcome (base-source :schemas schemas)) "~A" name)))
  (is equal '(:missing-component "/components/responses/ProblemResponse")
      (base-outcome (base-source :responses *unavailable-source*)))
  (is equal '(:missing-component "/components/responses/ServiceUnavailableResponse")
      (base-outcome (base-source :responses "ProblemResponse: {}")))
  (dolist (name *other-added-responses*)
    (is equal (list :missing-component (format nil "/components/responses/~A" name))
        (base-outcome (base-source :responses (format nil "ProblemResponse: {}, ~A, ~A, ~A" *unavailable-source*
                                                      *routing-sources*
                                                      (other-responses-source
                                                       (remove name *other-added-responses* :test #'string=)))))
        "~A" name))
  ;; each component of +ADDED-RESPONSES+ is one of these
  (is equal (sort (cons "ServiceUnavailableResponse" (copy-list *other-added-responses*)) #'string<)
      (sort (mapcar #'second +added-responses+) #'string<))
  (is equal '(:missing-component "/components/responses/ServiceUnavailableResponse/headers/Retry-After")
      (base-outcome (base-source :responses "ProblemResponse: {}, ServiceUnavailableResponse: {}")))
  (is equal '(:missing-component "/components/securitySchemes")
      (base-outcome (base-source :security ""))))

(define-test the-base-declares-one-session-scheme-at-most
  ;; ADR 0004: there is one session cookie, so a second cookie scheme would
  ;; leave open which of them a session-only operation offers.
  (let ((session "session: {type: apiKey, in: cookie, name: s}"))
    (flet ((outcome (more) (base-outcome (base-source :security (concatenate 'string session more)))))
      (is eq :accepted (outcome ""))
      (is eq :accepted (outcome ", bearer: {type: http, scheme: bearer}, key: {type: apiKey, in: header, name: k}"))
      (is equal '(:second-session-scheme "/components/securitySchemes/other")
          (outcome ", other: {type: apiKey, in: cookie, name: o}")))))

(define-test the-base-describes-the-answers-of-routing
  ;; owner decision 20: they are in the base and are added to no operation
  (dolist (name '("NotFoundResponse" "MethodNotAllowedResponse"))
    (is equal (list :missing-component (format nil "/components/responses/~A" name))
        (base-outcome
         (base-source :responses (format nil "ProblemResponse: {}, ~A, ~A, ~A: {}" *unavailable-source*
                                         (other-responses-source)
                                         (if (string= name "NotFoundResponse")
                                             "MethodNotAllowedResponse"
                                             "NotFoundResponse"))))
        "~A" name)
    (false (member name (mapcar #'second +added-responses+) :test #'string=))))

(define-test the-base-operations-have-the-operational-identifiers
  (dolist (path '("/health" "/health/ready" "/openapi.json"))
    (dolist (id '("application.health" "operational.other" "operational.Health"
                  ;; the identifier of another of the three
                  "other"))
      (is equal (list :bad-operation-id (format nil "/paths/~A/get" (pointer-token path)))
          (base-outcome
           (base-source
            :paths (join-lines
                    (mapcar (lambda (name)
                              (if (string= name path)
                                  (format nil "~A: {get: {operationId: ~A, security: []}}" name
                                          (if (string= id "other")
                                              (if (string= path "/health")
                                                  "operational.ready"
                                                  "operational.health")
                                              id))
                                  (base-operation-source name)))
                            '("/health" "/health/ready" "/openapi.json")))))
          "~A ~A" path id))))

(define-test the-base-tags-are-distinct-tag-objects
  (is equal '(:duplicate-tag "/tags/1") (base-outcome (base-source :tags "tags: [{name: A}, {name: A}]")))
  (is equal '(:bad-tag "/tags/0") (base-outcome (base-source :tags "tags: [{}]"))))

(define-test the-base-obeys-the-reference-and-server-rules
  (is equal '(:bad-reference "/components/schemas/Problem/$ref")
      (base-outcome (base-source :schemas "Problem: {$ref: \"https://x\"}, Uuid: {}, RequestId: {}, HealthLive: {}, HealthReady: {}, HealthNotReady: {}")))
  (is equal '(:server-url "/paths/~1health/servers")
      (base-outcome (base-source :paths (join-lines (list "/health: {servers: [], get: {security: []}}"
                                                      (base-operation-source "/health/ready")
                                                      (base-operation-source "/openapi.json")))))))

;;; Application-owned paths (ADR 0008: "A fragment must not declare ... an
;;; application-owned path")

(define-test a-fragment-declares-no-application-owned-path
  (dolist (path '("/health" "/health/ready" "/health/live" "/health/{id}" "/health/"
                  "/openapi.json" "/openapi.json/x"))
    (is equal (list :application-path (format nil "/paths/~A" (pointer-token path)))
        (path-outcome path) "~A" path))
  (dolist (path '("/healthz" "/healthy/x" "/bookmarks/health" "/x/openapi"))
    (is eq :accepted (path-outcome path) "~A" path)))

(defun pointer-token (name)
  (with-output-to-string (out)
    (dotimes (index (length name))
      (case (char name index)
        (#\~ (write-string "~0" out))
        (#\/ (write-string "~1" out))
        (t (write-char (char name index) out))))))

;;; Discriminator mappings are references

(defun schema-outcome (text)
  "The outcome of a fragment whose one schema is TEXT."
  (components-outcome "schemas:" (format nil "  archives.S: ~A" text)))

(define-test a-discriminator-mapping-is-a-local-schema-reference
  (flet ((mapping (value)
           (schema-outcome (format nil "{discriminator: {propertyName: k, mapping: {x: ~A}}}" value))))
    (dolist (value '("\"https://example.org/s.json\"" "other.yaml" "Cat" "1" "{}" "[a]"
                     "\"#/components/responses/archives.S\"" "\"#/components/schemas/\""
                     "\"#/components/schemas/a/b\"" "\"#/components/schemas/a%20\""
                     "\"other.yaml#/components/schemas/archives.S\""))
      (is equal '(:bad-reference "/components/schemas/archives.S/discriminator/mapping/x")
          (mapping value) "~A" value))
    (is eq :accepted (mapping "\"#/components/schemas/archives.Cat\""))
    (is eq :accepted (mapping "\"#/components/schemas/Problem\"")))
  (is equal '(:bad-reference "/components/schemas/archives.S/discriminator/mapping")
      (schema-outcome "{discriminator: {propertyName: k, mapping: x.yaml}}"))
  (is eq :accepted (schema-outcome "{discriminator: {propertyName: k}}"))
  ;; a property of that name is a schema
  (is eq :accepted (schema-outcome "{properties: {discriminator: {type: object, properties: {mapping: {type: object}}}}}")))

;;; Names and data

(define-test a-name-is-no-keyword
  (dolist (map '("properties" "patternProperties" "$defs" "dependentSchemas" "headers" "content"
                 "responses" "callbacks" "examples" "links" "variables" "encoding"
                 "dependentRequired"))
    (dolist (name '("$ref" "externalValue" "nullable" "servers" "server" "$dynamicRef"))
      (is eq :accepted (schema-outcome (format nil "{~S: {~S: {type: string}}}" map name))
          "~A ~A" map name))
    ;; one level inside the map, keywords are keywords again, whatever the name
    (dolist (name '("default" "example" "const" "enum" "value" "x"))
      (let ((pointer (format nil "/components/schemas/archives.S/~A/~A" map name)))
        (is equal (list :nullable (concatenate 'string pointer "/nullable"))
            (schema-outcome (format nil "{~S: {~S: {nullable: true}}}" map name))
            "~A ~A" map name)
        (is equal (list :bad-reference (concatenate 'string pointer "/$ref"))
            (schema-outcome (format nil "{~S: {~S: {$ref: \"x.json\"}}}" map name))
            "~A ~A" map name)
        (is equal (list :server-url (concatenate 'string pointer "/servers"))
            (schema-outcome (format nil "{~S: {~S: {servers: []}}}" map name))
            "~A ~A" map name)))
    ;; a string is no named thing: this is a reference
    (is equal (list :bad-reference (format nil "/components/schemas/archives.S/~A/$ref" map))
        (schema-outcome (format nil "{~S: {$ref: \"https://x\"}}" map)) "~A" map)))

(define-test the-value-of-data-is-no-document
  (let ((data "{nullable: true, servers: [{url: x}], $ref: \"https://x\", externalValue: y}"))
    (dolist (member '("example" "default" "const"))
      (is eq :accepted (schema-outcome (format nil "{~A: ~A}" member data)) "~A" member))
    (is eq :accepted (schema-outcome (format nil "{enum: [~A, ~A]}" data data)))
    ;; JSON Schema's examples is an array of data
    (is eq :accepted (schema-outcome (format nil "{examples: [~A]}" data)))
    (is eq :accepted (schema-outcome (format nil "{properties: {a: {example: ~A}}}" data)))
    ;; the value of an Example Object
    (is eq :accepted (components-outcome (format nil "examples: {archives.E: {value: ~A}}" data)))
    (is eq :accepted
        (components-outcome (format nil "responses: {archives.R: {content: {application/json: {examples: {one: {value: ~A}}}}}}" data)))
    (is eq :accepted
        (components-outcome (format nil "parameters: {archives.P: {examples: {value: {value: ~A}}}}" data)))
    ;; value is data only in an Example Object
    (is eq :nullable (first (let ((o (schema-outcome "{value: {nullable: true}}")))
                              (if (consp o) o (list o))))))
  ;; beside its value an Example Object is checked
  (is equal '(:bad-reference "/components/examples/archives.E/$ref")
      (components-outcome "examples: {archives.E: {$ref: \"x.json\"}}"))
  (is equal '(:bad-reference "/components/responses/archives.R/content/a~1b/examples/one/externalValue")
      (components-outcome "responses: {archives.R: {content: {a/b: {examples: {one: {externalValue: x}}}}}}")))

;;; Every operation, wherever it sits

(defun callback-lines (&rest operation-lines)
  "The source of a callbacks member whose one POST is OPERATION-LINES."
  (list* "callbacks:" "  onDone:" "    \"{$request.body#/url}\":" "      post:"
         (mapcar (lambda (line) (concatenate 'string "        " line)) operation-lines)))

(defun callback-operation-outcome (&rest operation-lines)
  (apply #'operation-outcome "operationId: archives.a" "tags: [Archives]"
         (apply #'callback-lines operation-lines)))

(defparameter *callback-pointer* "/paths/~1b/get/callbacks/onDone/{$request.body#~1url}/post")

(define-test an-inline-callback-operation-is-checked-as-any-other
  (flet ((at (member) (concatenate 'string *callback-pointer* member)))
    (is eq :accepted (callback-operation-outcome "operationId: archives.done" "tags: [Archives]"))
    (is equal (list :bad-operation-id (at "/operationId"))
        (callback-operation-outcome "operationId: akaibu.X_bad" "tags: [Archives]"))
    (is equal (list :foreign-operation-id (at "/operationId"))
        (callback-operation-outcome "operationId: reader.done" "tags: [Archives]"))
    (is equal (list :duplicate-operation-id (at "/operationId"))
        (callback-operation-outcome "operationId: archives.a" "tags: [Archives]"))
    (is equal (list :missing-operation-id *callback-pointer*)
        (callback-operation-outcome "tags: [Archives]"))
    (is equal (list :missing-tags *callback-pointer*)
        (callback-operation-outcome "operationId: archives.done"))
    (is equal (list :extension (at "/x-foo"))
        (callback-operation-outcome "operationId: archives.done" "tags: [Archives]" "x-foo: 1"))
    ;; a callback of a callback
    (is equal (list :duplicate-operation-id
                    (at "/callbacks/onDone/{$request.body#~1url}/post/operationId"))
        (apply #'callback-operation-outcome "operationId: archives.done" "tags: [Archives]"
               (callback-lines "operationId: archives.done" "tags: [Archives]")))))

(define-test a-callback-holds-path-items-or-is-a-reference
  (flet ((callback (text)
           (operation-outcome "operationId: archives.a" "tags: [Archives]"
                              (format nil "callbacks: ~A" text))))
    (is eq :accepted (callback "{c: {$ref: \"#/components/callbacks/archives.C\"}}"))
    (is equal '(:bad-reference "/paths/~1b/get/callbacks/c/$ref") (callback "{c: {$ref: \"x.json\"}}"))
    (is equal '(:bad-type "/paths/~1b/get/callbacks") (callback "1"))
    (is equal '(:bad-type "/paths/~1b/get/callbacks/c") (callback "{c: 1}"))
    (is equal '(:bad-type "/paths/~1b/get/callbacks/c/e") (callback "{c: {e: 1}}"))
    (is equal '(:forbidden-member "/paths/~1b/get/callbacks/c/e/trace") (callback "{c: {e: {trace: {}}}}"))
    (is equal '(:extension "/paths/~1b/get/callbacks/c/x-a") (callback "{c: {x-a: {}}}"))))

(define-test a-component-callback-is-checked-as-an-inline-one
  (flet ((pointer (member) (concatenate 'string "/components/callbacks/archives.C/e" member))
         (component (&rest lines)
           (apply #'components-outcome "callbacks:" "  archives.C:" "    e:" lines)))
    (is eq :accepted (component "      get:" "        operationId: archives.c" "        tags: [Archives]"))
    (is equal (list :duplicate-operation-id (pointer "/put/operationId"))
        (component "      get:" "        operationId: archives.c" "        tags: [Archives]"
                   "      put:" "        operationId: archives.c" "        tags: [Archives]"))
    ;; the identifier of the operation in paths
    (is equal (list :duplicate-operation-id (pointer "/get/operationId"))
        (component "      get:" "        operationId: archives.listBookmarks" "        tags: [Archives]"))
    (is equal (list :forbidden-member (pointer "/trace")) (component "      trace: {}"))
    (is equal (list :extension (pointer "/x-foo")) (component "      x-foo: 1")))
  (is equal '(:extension "/components/callbacks/archives.C/x-foo")
      (components-outcome "callbacks: {archives.C: {x-foo: {}}}"))
  (is equal '(:duplicate-operation-id "/components/callbacks/archives.D/e/get/operationId")
      (components-outcome "callbacks:"
                          "  archives.C: {e: {get: {operationId: archives.c, tags: [Archives]}}}"
                          "  archives.D: {e: {get: {operationId: archives.c, tags: [Archives]}}}")))

(define-test a-component-path-item-shares-the-identifiers-of-the-paths
  (is equal '(:duplicate-operation-id "/components/pathItems/archives.I/get/operationId")
      (components-outcome "pathItems:" "  archives.I:"
                          "    get: {operationId: archives.listBookmarks, tags: [Archives]}")))

;;; The base

(define-test the-unavailable-response-is-a-problem
  (dolist (content '("" ", content: {}" ", content: {application/json: {}}" ", content: 1"))
    (is equal '(:missing-component
                "/components/responses/ServiceUnavailableResponse/content/application~1problem+json")
        (base-outcome (base-source :responses (format nil "ProblemResponse: {}, ServiceUnavailableResponse: {headers: {Retry-After: {}}~A}" content)))
        "~A" content)))

(define-test the-rate-limited-response-says-how-long-to-wait
  ;; ADR 0003: Retry-After accompanies a 429; ADR 0014, "Authentication budget"
  (dolist (limited '("{}" "{headers: {}}" "{headers: {X-Request-ID: {}}}" "{headers: 1}" "1"))
    (is equal '(:missing-component "/components/responses/RateLimitedResponse/headers/Retry-After")
        (base-outcome (base-source :responses (format nil "ProblemResponse: {}, ~A, ~A, ~A"
                                                      *unavailable-source* *routing-sources*
                                                      (other-responses-source
                                                       *other-added-responses* limited))))
        "~A" limited)))

(define-test a-component-of-the-base-has-no-capability-prefix
  (is equal '(:capability-prefix "/components/schemas/archives.X")
      (base-outcome (base-source :schemas "Problem: {}, Uuid: {}, RequestId: {}, HealthLive: {}, HealthReady: {}, HealthNotReady: {}, archives.X: {}")))
  (is equal '(:capability-prefix "/components/responses/reader.X")
      (base-outcome (base-source :responses (format nil "ProblemResponse: {}, ~A, ~A, ~A, reader.X: {}"
                                                    *unavailable-source* *routing-sources*
                                                    (other-responses-source)))))
  (is equal '(:capability-prefix "/components/securitySchemes/my-thing.session")
      (base-outcome (base-source :security "my-thing.session: {type: apiKey}")))
  (is eq :accepted
      (base-outcome (base-source :security "Session.v2: {type: apiKey}"))))

;;; Rules that had no test of their own

(define-test every-method-is-an-operation
  (dolist (method '("get" "head" "post" "put" "patch" "delete"))
    (is equal (list :missing-operation-id (format nil "/paths/~~1b/~A" method))
        (fragment-outcome (fragment-source :paths (paths-source "/b" (join-lines '("tags: [Archives]")) method)))
        "~A" method)))

(define-test the-version-is-3-1-2-and-nothing-near-it
  (dolist (version '("3.1.2x" "3.1.20" "3.1.2-rc" "3.1" "3.1." "" " 3.1.2"))
    (is equal '(:openapi-version "/openapi")
        (base-outcome (base-source :openapi (format nil "openapi: ~S" version))) "~S" version)))

(define-test the-base-obeys-the-nullable-rule
  (is equal '(:nullable "/components/schemas/Problem/nullable")
      (base-outcome (base-source :schemas "Problem: {nullable: true}, Uuid: {}, RequestId: {}, HealthLive: {}, HealthReady: {}, HealthNotReady: {}"))))

(define-test a-null-security-is-not-anonymous
  (is equal '(:not-anonymous "/paths/~1health/get/security")
      (base-outcome (base-source :paths (join-lines (list "/health: {get: {security: null}}"
                                                      (base-operation-source "/health/ready")
                                                      (base-operation-source "/openapi.json")))))))

(define-test a-base-path-item-is-no-reference
  (is equal '(:forbidden-member "/paths/~1health/$ref")
      (base-outcome (base-source :paths (join-lines (list "/health: {$ref: \"#/components/pathItems/H\", get: {security: []}}"
                                                      (base-operation-source "/health/ready")
                                                      (base-operation-source "/openapi.json")))))))

(define-test a-fragment-tag-may-have-external-documentation
  (is eq :accepted
      (fragment-outcome (fragment-source :tags "tags: [{name: Archives, externalDocs: {url: \"https://x\"}}]"))))

(define-test the-api-root-is-the-version-one-segment
  (is eq :accepted (path-outcome "/x/api/v10"))
  (is eq :accepted (path-outcome "/x/api/v1x")))

(define-test an-expression-of-a-callback-is-no-keyword
  (dolist (expression '("example" "default" "enum"))
    (is equal (list :nullable (format nil "/components/callbacks/archives.C/~A/n/nullable" expression))
        (components-outcome (format nil "callbacks: {archives.C: {~A: {n: {nullable: true}}}}" expression))
        "~A" expression)))
