(in-package #:konbini.lib.openapi.tests)

;;;; The rules of a published document and of a response against it
;;;; (src/contract.lisp). The fixtures of the ledger's first test are those of
;;;; compose-tests.lisp; the others are written here, as a composed document
;;;; would be, since those hold no examples and no required headers.

;;; The plan's second watched failure of WP20: "a ledger that records
;;; successes only". The four fixture capabilities document refusals for every
;;; operation; a ledger that holds none of them is not a ledger.

(define-test a-ledger-of-successes-only-fails
  (let* ((document (compose-run (compose-four)))
         (findings (ledger-findings document
                                    '(("archives.listBookmarks" 200 "application/json")))))
    (true (find :unobserved-pair findings :key #'finding-reason))
    (false (find :undocumented-pair findings :key #'finding-reason))))

;;; Fixtures

(defun contract-source (&key (paths "{}") (components "{}"))
  (read-source (join-lines (list "openapi: \"3.1.2\""
                                 "info: {title: t, version: \"1\"}"
                                 (format nil "paths: ~A" paths)
                                 (format nil "components: ~A" components)))))

(defun contract-octets (text)
  (sb-ext:string-to-octets text :external-format :utf-8))

(defun contract-brief (findings)
  "(REASON POINTER DETAIL) of each finding."
  (mapcar (lambda (finding)
            (list (finding-reason finding) (finding-pointer finding) (finding-detail finding)))
          findings))

(defun contract-reasons (findings)
  (mapcar #'finding-reason findings))

;;; FIND-OPERATION

(defun contract-routes ()
  (contract-source
   :paths "{/health: {get: {operationId: operational.health}},
  /health/ready: {get: {operationId: operational.ready}},
  /openapi.json: {get: {operationId: operational.openapi}},
  \"/api/v1/a/things/{thing_id}\": {get: {operationId: a.one}, delete: {operationId: a.remove}},
  /api/v1/a/things/current: {get: {operationId: a.current}},
  \"/api/v1/a/things/{thing_id}/parts/{part_id}\": {get: {operationId: a.part}},
  /api/v1/a/probed: {get: {operationId: a.probed}, head: {operationId: a.probe}},
  /api/v1/a/posted: {post: {operationId: a.post}},
  /api/v1/a/first/here: {get: {operationId: a.here}},
  \"/api/v1/a/first/{x}\": {get: {operationId: a.there}}}"))

(defun contract-found (method path)
  (multiple-value-list (find-operation (contract-routes) method path)))

(define-test find-operation-prefers-a-literal-over-a-parameter
  (is equal '("a.current" "/api/v1/a/things/current"
              "/paths/~1api~1v1~1a~1things~1current/get")
      (contract-found :get "/api/v1/a/things/current"))
  (is equal '("a.one" "/api/v1/a/things/{thing_id}"
              "/paths/~1api~1v1~1a~1things~1{thing_id}/get")
      (contract-found :get "/api/v1/a/things/other"))
  ;; whichever of the two stands first in the document
  (is equal "a.here" (first (contract-found :get "/api/v1/a/first/here")))
  (is equal "a.there" (first (contract-found :get "/api/v1/a/first/x")))
  ;; the preferred template alone is asked for the method, as the router does
  (is equal '(nil) (contract-found :delete "/api/v1/a/things/current"))
  (is equal "a.remove" (first (contract-found :delete "/api/v1/a/things/x")))
  (is equal '("a.part" "/api/v1/a/things/{thing_id}/parts/{part_id}"
              "/paths/~1api~1v1~1a~1things~1{thing_id}~1parts~1{part_id}/get")
      (contract-found :get "/api/v1/a/things/current/parts/9")))

(define-test find-operation-answers-head-with-the-head-or-the-get
  (is equal "a.probe" (first (contract-found :head "/api/v1/a/probed")))
  (is equal "a.probed" (first (contract-found :get "/api/v1/a/probed")))
  (is equal '("operational.health" "/health" "/paths/~1health/get")
      (contract-found :head "/health"))
  (is equal '(nil) (contract-found :head "/api/v1/a/posted")))

(define-test find-operation-matches-whole-paths-only
  (is equal "operational.ready" (first (contract-found :get "/health/ready")))
  (is equal "operational.openapi" (first (contract-found :get "/openapi.json")))
  (is equal '(nil) (contract-found :post "/health"))
  (is equal '(nil) (contract-found :get "/health/"))
  (is equal '(nil) (contract-found :get "/api/v1/a/things/"))
  (is equal '(nil) (contract-found :get "/api/v1/a/things//parts/9"))
  (is equal '(nil) (contract-found :get "/api/v1/a/things/1/parts"))
  (is equal '(nil) (contract-found :get "/nothing"))
  (is equal '(nil) (contract-found :get "/")))

(define-test find-operation-checks-its-arguments
  (fail (find-operation (contract-routes) "get" "/health") 'type-error)
  (fail (find-operation (contract-routes) :options "/health") 'type-error)
  (fail (find-operation (contract-routes) :get "health") 'type-error)
  (fail (find-operation "x" :get "/health") 'type-error))

;;; RESPONSE-FINDINGS

(defun contract-answers ()
  (contract-source
   :paths "{/api/v1/a/t: {get: {operationId: a.t, responses: {
  \"200\": {description: d,
    headers: {X-Count: {required: true, schema: {type: integer}},
              X-Ratio: {schema: {type: [number, \"null\"]}},
              X-Id: {$ref: \"#/components/headers/Id\"},
              X-Flag: {schema: {type: string, const: \"on\"}},
              X-Total: {schema: {$ref: \"#/components/schemas/Count\"}}},
    content: {application/json: {schema: {$ref: \"#/components/schemas/Thing\"}},
              text/plain; charset=utf-8: {schema: {type: string, maxLength: 3}},
              application/vnd.a+json: {schema: {type: object}},
              application/octet-stream: {schema: {type: object}},
              application/x-none: {}}},
  \"204\": {description: d},
  \"404\": {$ref: \"#/components/responses/NotFoundResponse\"},
  default: {description: d},
  \"2XX\": {description: d}}}}}"
   :components "{schemas: {Thing: {type: object, properties: {name: {type: string}}, required: [name], additionalProperties: false},
   Name: {type: string, pattern: \"^[0-9]+$\"}, Count: {type: integer}},
 headers: {Id: {required: true, schema: {$ref: \"#/components/schemas/Name\"}},
           RetryAfter: {required: true, schema: {type: integer, minimum: 0}}},
 responses: {
  NotFoundResponse: {description: d, content: {application/problem+json: {schema: {type: object, required: [code]}}}},
  MethodNotAllowedResponse: {description: d, headers: {Allow: {required: true, schema: {type: string}}}},
  MalformedRequestResponse: {description: d},
  UnauthorizedResponse: {description: d},
  ServiceUnavailableResponse: {description: d,
    headers: {Retry-After: {$ref: \"#/components/headers/RetryAfter\"}},
    content: {application/problem+json: {schema: {type: object}}}}}}"))

(defun contract-answer (status content-type body &key (id "a.t") headers head?)
  (contract-brief
   (response-findings (contract-answers) id status content-type headers
                      (and body (contract-octets body)) :head? head?)))

(defun contract-200 (content-type body &key (headers '(("x-count" . "1") ("x-id" . "7"))) head?)
  (mapcar #'first (contract-answer 200 content-type body :headers headers :head? head?)))

(defun contract-503 ()
  "A Problem of status 503, as the base's component answers it."
  "{\"status\":503,\"code\":\"service_unavailable\",\"type\":\"urn:kcs:konbini:problem:service-unavailable\"}")

(define-test the-in-flight-503-without-retry-after-fails
  ;; the plan's first watched failure of WP20
  (is equal '((:missing-header
               "/components/headers/RetryAfter" "Retry-After"))
      (contract-answer 503 "application/problem+json" (contract-503) :id nil))
  (is equal '()
      (contract-answer 503 "application/problem+json" (contract-503) :id nil
                                                          :headers '(("retry-after" . "1")))))

(define-test a-response-that-holds-has-no-finding
  (is equal '() (contract-200 "application/json" "{\"name\":\"n\"}"))
  (is equal '() (contract-200 "application/vnd.a+json" "{}"))
  (is equal '() (contract-200 "text/plain; charset=utf-8" "abc"))
  (is equal '() (contract-200 "application/x-none" "anything"))
  (is equal '() (contract-200 "application/octet-stream" "not json"))
  (is equal '() (contract-answer 204 nil nil))
  (is equal '() (contract-answer 204 nil ""))
  (is equal '() (contract-200 "application/json" nil :head? t))
  (is equal '() (contract-200 nil nil :head? t)))

(define-test an-unknown-operation-or-status-is-found
  (is equal '((:unknown-operation "" "a.gone")) (contract-answer 200 nil nil :id "a.gone"))
  (is equal '((:undocumented-status
               "/paths/~1api~1v1~1a~1t/get/responses" "201"))
      (contract-answer 201 nil nil))
  ;; no range and no default is looked at
  (is equal '(:undocumented-status) (mapcar #'first (contract-answer 299 nil nil)))
  (is equal '((:undocumented-status "" "200")) (contract-answer 200 nil nil :id nil))
  (is equal '((:undocumented-status "/components/responses" "403"))
      (contract-answer 403 nil nil :id nil)))

(defun contract-404 ()
  "A Problem of status 404."
  "{\"status\":404,\"code\":\"not_found\",\"type\":\"urn:kcs:konbini:problem:not-found\"}")

(define-test an-answer-with-no-operation-is-the-base-components
  (is equal '() (contract-answer 404 "application/problem+json" (contract-404) :id nil))
  (is equal '(:invalid-body)
      (mapcar #'first (contract-answer 404 "application/problem+json" "{}" :id nil)))
  (is equal '((:missing-header "/components/responses/MethodNotAllowedResponse/headers/Allow"
               "Allow"))
      (contract-answer 405 nil nil :id nil))
  (is equal '() (contract-answer 400 nil nil :id nil))
  (is equal '() (contract-answer 401 nil nil :id nil)))

(define-test a-reference-to-a-response-component-is-followed
  (is equal '(:invalid-body)
      (mapcar #'first (contract-answer 404 "application/problem+json" "{}")))
  (is equal '() (contract-answer 404 "application/problem+json" (contract-404))))

(define-test a-media-type-that-is-not-exactly-documented-is-found
  (is equal '((:undocumented-media-type
               "/paths/~1api~1v1~1a~1t/get/responses/200" nil))
      (contract-answer 200 "application/json; charset=utf-8" "{}"
                       :headers '(("x-count" . "1") ("x-id" . "7"))))
  (is equal '(:undocumented-media-type) (contract-200 "text/plain; charset=UTF-8" "abc"))
  (is equal '(:undocumented-media-type) (contract-200 "text/plain" "abc"))
  (is equal '(:undocumented-media-type) (contract-200 "Application/json" "{}"))
  (is equal '(:undocumented-media-type) (contract-200 nil "{}"))
  (is equal '(:undocumented-media-type) (mapcar #'first (contract-answer 204 "text/plain" nil)))
  (is equal '(:undocumented-media-type) (mapcar #'first (contract-answer 204 nil "x"))))

(define-test a-missing-body-or-a-body-on-head-is-found
  (is equal '(:missing-body) (contract-200 "application/json" nil))
  (is equal '(:missing-body) (contract-200 "application/json" ""))
  (is equal '(:body-on-head) (contract-200 "application/json" "{\"name\":\"n\"}" :head? t))
  (is equal '() (contract-200 "application/json" "" :head? t))
  (is equal '(:body-on-head :undocumented-media-type)
      (mapcar #'first (contract-answer 204 nil "x" :head? t))))

(define-test a-body-that-does-not-hold-is-found
  (is equal '((:invalid-body
               "/paths/~1api~1v1~1a~1t/get/responses/200/content/application~1json"
               "/components/schemas/Thing/properties/name/type"))
      (contract-answer 200 "application/json" "{\"name\":1}"
                       :headers '(("x-count" . "1") ("x-id" . "7"))))
  (is equal '(:invalid-body) (contract-200 "application/json" "{"))
  (is equal '(:invalid-body) (contract-200 "application/json" "{\"name\":\"n\",\"name\":\"n\"}"))
  (is equal '(:invalid-body) (contract-200 "application/vnd.a+json" "[]"))
  (is equal '(:invalid-body) (contract-200 "text/plain; charset=utf-8" "abcd"))
  (is equal '(:invalid-body)
      (mapcar #'first
              (contract-brief
               (response-findings (contract-answers) "a.t" 200 "text/plain; charset=utf-8"
                                  '(("x-count" . "1") ("x-id" . "7"))
                                  (coerce '(255) '(vector (unsigned-byte 8)))))))
  (is equal '(:invalid-body)
      (contract-200 "text/plain; charset=utf-8" (string (code-char 0)))))

(define-test declared-headers-are-looked-at
  (flet ((headers (&rest headers)
           (mapcar (lambda (finding) (list (first finding) (third finding)))
                   (contract-answer 200 "application/json" "{\"name\":\"n\"}" :headers headers))))
    (is equal '((:missing-header "X-Count") (:missing-header "X-Id")) (headers))
    (is equal '() (headers '("X-COUNT" . "1") '("x-id" . "7")))
    (is equal '((:invalid-header "X-Count")) (headers '("x-count" . "01") '("x-id" . "7")))
    (is equal '((:invalid-header "X-Count")) (headers '("x-count" . "1.5") '("x-id" . "7")))
    (is equal '((:invalid-header "X-Count")) (headers '("x-count" . "x") '("x-id" . "7")))
    (is equal '((:invalid-header "X-Count")) (headers '("x-count" . "\"1\"") '("x-id" . "7")))
    ;; a schema behind a reference, of type string
    (is equal '((:invalid-header "X-Id")) (headers '("x-count" . "1") '("x-id" . "a")))
    (is equal '((:invalid-header "X-Ratio"))
        (headers '("x-count" . "1") '("x-id" . "7") '("x-ratio" . "r")))
    (is equal '() (headers '("x-count" . "1") '("x-id" . "7") '("x-ratio" . "1.5")))
    ;; a header of a numeric type is a number on the wire, not any JSON value
    (is equal '((:invalid-header "X-Ratio"))
        (headers '("x-count" . "1") '("x-id" . "7") '("x-ratio" . "null")))
    ;; a numeric type behind a reference
    (is equal '() (headers '("x-count" . "1") '("x-id" . "7") '("x-total" . "5")))
    (is equal '((:invalid-header "X-Flag"))
        (headers '("x-count" . "1") '("x-id" . "7") '("x-flag" . "off")))
    ;; every value sent under one name
    (is equal '((:invalid-header "X-Count"))
        (headers '("x-count" . "1") '("x-count" . "x") '("x-id" . "7")))
    (is equal '() (headers '("x-count" . "1") '("x-id" . "7") '("x-other" . "?")))))

(define-test response-findings-checks-its-arguments
  (flet ((call (&key (document (contract-answers)) (id "a.t") (status 200) type headers body)
           (response-findings document id status type headers body)))
    (fail (call :document 1) 'type-error)
    (fail (call :id :a) 'type-error)
    (fail (call :status 99) 'type-error)
    (fail (call :type :a) 'type-error)
    (fail (call :headers '(("a" . 1))) 'type-error)
    (fail (call :headers '("a")) 'type-error)
    (fail (call :body "a") 'type-error)))

;;; LEDGER-FINDINGS

(defun contract-ledger-document ()
  (contract-source
   :paths "{/b: {get: {operationId: b.get, responses: {
    \"200\": {description: d, content: {application/json: {}, text/plain: {}}},
    \"204\": {description: d},
    \"503\": {$ref: \"#/components/responses/Gone\"},
    default: {description: d, content: {text/csv: {}}}}}},
  /a: {post: {operationId: a.post, responses: {\"201\": {description: d, content: {}}}}}}"
   :components "{responses: {Gone: {description: d, content: {application/problem+json: {}}}}}"))

(defun contract-ledger (observations &rest arguments)
  (contract-brief (apply #'ledger-findings (contract-ledger-document) observations arguments)))

(defparameter *contract-observed*
  '(("b.get" 200 "application/json") ("b.get" 200 "text/plain") ("b.get" 204 nil)
    ("b.get" 503 "application/problem+json") ("a.post" 201 nil)))

(define-test a-full-ledger-has-no-finding
  (is equal '() (contract-ledger *contract-observed*))
  (is equal '() (contract-ledger (append *contract-observed* (reverse *contract-observed*))))
  (is equal '() (contract-ledger (rest *contract-observed*)
                                 :exemptions '(("b.get" 200 "application/json" "why")))))

(define-test the-ledger-fails-both-ways
  (is equal '((:undocumented-pair "/paths/~1b/get" "200")
              (:undocumented-pair "/paths/~1b/get" "200 text/csv")
              (:unobserved-pair "/paths/~1b/get" "200 text/plain")
              (:unobserved-pair "/paths/~1b/get" "204")
              (:unobserved-pair "/paths/~1b/get" "503 application/problem+json")
              (:undocumented-pair "/paths/~1a/post" "201 application/json"))
      (contract-ledger '(("a.post" 201 "application/json") ("a.post" 201 nil)
                         ("b.get" 200 "text/csv") ("b.get" 200 nil)
                         ("b.get" 200 "application/json") ("b.get" 200 "text/csv"))))
  ;; the order of the observations does not show
  (let ((observations '(("b.get" 418 nil) ("b.get" 200 nil) ("b.get" 302 nil)
                        ("b.get" 200 "text/csv") ("b.get" 200 "a/a"))))
    (dolist (given (list observations (reverse observations)))
      (is equal '("200" "200 a/a" "200 text/csv" "302" "418")
          (mapcar #'third (remove :unobserved-pair (contract-ledger given) :key #'first))))))

(define-test the-ledger-names-unknown-operations-first
  (is equal '((:unknown-operation "" "x.a") (:unknown-operation "" "x.b"))
      (contract-ledger (append '(("x.b" 200 nil) ("x.b" 201 nil)) *contract-observed*)
                       :exemptions '(("x.a" 200 nil "why") ("x.b" 200 nil "why"))))
  (is equal '((:unknown-operation "" "x.a") (:unobserved-pair "/paths/~1a/post" "201"))
      (contract-ledger (cons '("x.a" 200 nil) (butlast *contract-observed*)))))

(define-test an-exemption-that-is-not-needed-is-found
  (is equal '((:unused-exemption "/paths/~1b/get" "204"))
      (contract-ledger *contract-observed* :exemptions '(("b.get" 204 nil "why")
                                                         ("b.get" 204 nil "again"))))
  (is equal '((:unused-exemption "/paths/~1b/get" "418"))
      (contract-ledger *contract-observed* :exemptions '(("b.get" 418 nil "why")))))

(define-test ledger-findings-checks-its-arguments
  (flet ((call (observations &optional exemptions)
           (ledger-findings (contract-ledger-document) observations :exemptions exemptions)))
    (fail (call '(("b.get" 200))) 'type-error)
    (fail (call '(("b.get" "200" nil))) 'type-error)
    (fail (call '((:b 200 nil))) 'type-error)
    (fail (call "x") 'type-error)
    (fail (call '() '(("b.get" 200 nil ""))) 'type-error)
    (fail (call '() '(("b.get" 200 nil))) 'type-error)
    (fail (ledger-findings 1 '()) 'type-error)))

;;; PUBLICATION-FINDINGS

(defun contract-published (&key (paths "{}") (components "{}") exempt)
  (contract-brief (publication-findings (contract-source :paths paths :components components)
                                        :own-response-exempt exempt)))

(defun contract-get (&rest members)
  "Paths with the one operation /p get, id a.p, anonymous with a 200."
  (format nil "{/p: {get: {operationId: a.p, ~{~A, ~}security: []}}}" members))

(defun contract-response (content)
  (format nil "responses: {\"200\": {description: d, content: ~A}}" content))

(define-test every-body-has-an-example
  (flet ((found (content)
           (mapcar (lambda (finding) (list (first finding) (second finding)))
                   (contract-published :paths (contract-get (contract-response content))))))
    (let ((at "/paths/~1p/get/responses/200/content/a~1b"))
      (is equal '() (found "{a/b: {schema: {type: integer}, example: 1}}"))
      (is equal '() (found "{a/b: {schema: {type: integer}, examples: {x: {value: 1}}}}"))
      (is equal `((:missing-example ,at)) (found "{a/b: {schema: {type: integer}}}"))
      (is equal `((:missing-example ,at)) (found "{a/b: {schema: {type: integer}, examples: {}}}"))
      (is equal `((:missing-example ,at))
          (found "{a/b: {schema: {type: integer}, examples: {x: {summary: s}}}}"))
      (is equal `((:missing-schema ,at)) (found "{a/b: {example: 1}}"))
      (is equal `((:missing-example ,at)) (found "{a/b: {}}")))))

(define-test an-example-that-does-not-hold-is-found
  (flet ((found (content &optional (components "{}"))
           (contract-published :paths (contract-get (contract-response content))
                               :components components)))
    (let ((at "/paths/~1p/get/responses/200/content/a~1b"))
      (is equal `((:invalid-example ,(format nil "~A/example" at)
                   ,(format nil "~A/schema/type" at)))
          (found "{a/b: {schema: {type: integer}, example: x}}"))
      (is equal `((:invalid-example ,(format nil "~A/examples/y" at)
                   ,(format nil "~A/schema/type" at)))
          (found "{a/b: {schema: {type: integer}, examples: {x: {value: 1}, y: {value: x}}}}"))
      (is equal `((:invalid-example ,(format nil "~A/examples/x" at)
                   "/components/schemas/N/type"))
          (found "{a/b: {schema: {$ref: \"#/components/schemas/N\"}, examples: {x: {$ref: \"#/components/examples/E\"}}}}"
                 "{schemas: {N: {type: integer}}, examples: {E: {value: x}}}"))
      (is equal '()
          (found "{a/b: {schema: {type: integer}, examples: {x: {$ref: \"#/components/examples/E\"}}}}"
                 "{examples: {E: {value: 1}}}")))))

(define-test the-examples-of-requests-components-and-callbacks-are-looked-at
  (let ((bad "{a/b: {schema: {type: integer}}}"))
    (is equal '((:missing-example "/paths/~1p/get/requestBody/content/a~1b" nil))
        (contract-published
         :paths (contract-get (format nil "requestBody: {content: ~A}" bad)
                              (contract-response "{a/b: {schema: {}, example: 1}}"))))
    (is equal '((:missing-example
                 "/paths/~1p/get/callbacks/c/e/post/requestBody/content/a~1b" nil))
        (contract-published
         :paths (contract-get
                 (format nil "callbacks: {c: {e: {post: {requestBody: {content: ~A}}}}}" bad)
                 (contract-response "{a/b: {schema: {}, example: 1}}"))))
    (is equal '((:missing-example "/components/requestBodies/B/content/a~1b" nil)
                (:missing-example "/components/responses/R/content/a~1b" nil)
                (:missing-example "/components/pathItems/I/put/requestBody/content/a~1b" nil)
                (:missing-example "/components/callbacks/C/e/put/responses/200/content/a~1b" nil))
        (contract-published
         :paths (contract-get "requestBody: {$ref: \"#/components/requestBodies/B\"}"
                              "responses: {\"200\": {$ref: \"#/components/responses/R\"}}")
         :components (format nil "{requestBodies: {B: {content: ~A}},
 responses: {R: {description: d, content: ~:*~A}},
 pathItems: {I: {put: {requestBody: {content: ~:*~A}}}},
 callbacks: {C: {e: {put: {responses: {\"200\": {description: d, content: ~:*~A}}}}}}}" bad)))))

(define-test every-security-scheme-is-an-alternative
  (flet ((found (security)
           (contract-published
            :paths (format nil "{/p: {get: {operationId: a.p, ~@[security: ~A, ~]responses: {\"200\": {description: d}}}}}" security)
            :components "{securitySchemes: {zed: {}, bearer: {}, session: {}}}")))
    (let ((at "/paths/~1p/get/security"))
      (is equal '() (found "[]"))
      (is equal '() (found "[{session: []}, {bearer: []}, {zed: []}]"))
      (is equal '() (found "[{session: [], bearer: []}, {zed: []}]"))
      (is equal `((:missing-alternative ,at "bearer")) (found "[{session: []}]"))
      (is equal `((:missing-alternative ,at "zed")) (found "[{session: []}, {bearer: []}]"))
      (is equal '((:missing-alternative "/paths/~1p/get" "bearer")) (found nil)))))

(define-test the-session-scheme-may-be-the-one-alternative
  ;; the document cannot say why: COMPOSE holds it to the manifest
  (flet ((found (security)
           (contract-published
            :paths (format nil "{/p: {get: {operationId: a.p, security: ~A, responses: {\"200\": {description: d}}}}}" security)
            :components "{securitySchemes: {bearer: {type: http, scheme: bearer}, key: {type: apiKey, in: header, name: k}, session: {type: apiKey, in: cookie, name: sid}}}")))
    (let ((at "/paths/~1p/get/security"))
      (is equal '() (found "[{session: []}]"))
      (is equal `((:missing-alternative ,at "key")) (found "[{bearer: []}]"))
      (is equal `((:missing-alternative ,at "bearer")) (found "[{key: []}]"))
      (is equal `((:missing-alternative ,at "key")) (found "[{session: []}, {bearer: []}]"))
      (is equal `((:missing-alternative ,at "key")) (found "[{session: [], bearer: []}]"))
      (is equal `((:missing-alternative ,at "bearer")) (found "[{}]")))))

(define-test neither-of-two-cookie-schemes-is-the-session
  ;; CHECK-BASE refuses such a base; a document read from elsewhere is judged so
  (is equal '((:missing-alternative "/paths/~1p/get/security" "other"))
      (contract-published
       :paths "{/p: {get: {operationId: a.p, security: [{session: []}], responses: {\"200\": {description: d}}}}}"
       :components "{securitySchemes: {session: {type: apiKey, in: cookie, name: sid}, other: {type: apiKey, in: cookie, name: o}}}")))

(define-test an-example-of-a-parameter-or-a-header-holds-to-its-schema
  (let ((get "/paths/~1p/get"))
    (flet ((parameter (rest)
             (contract-published
              :paths (contract-get (format nil "parameters: [{name: n, in: query, ~A}]" rest)
                                   "responses: {\"200\": {description: d}}")))
           (header (rest)
             (contract-published
              :paths (contract-get
                      (format nil "responses: {\"200\": {description: d, headers: {X-N: {~A}}}}"
                              rest))))
           (wrong (at schema) (list (list :invalid-example at schema))))
      (dolist (case (list (cons #'parameter "/parameters/0")
                          (cons #'header "/responses/200/headers/X-N")))
        (destructuring-bind (found . place) case
          (let ((at (concatenate 'string get place)))
            (flet ((under (&rest parts) (format nil "~A~{~A~}" at parts)))
              ;; none is asked for, and one that holds passes
              (is equal '() (funcall found "schema: {type: integer}"))
              (is equal '() (funcall found "schema: {type: integer}, example: 5"))
              (is equal '() (funcall found "schema: {type: integer}, examples: {a: {value: 5}}"))
              (is equal (wrong (under "/example") (under "/schema/type"))
                  (funcall found "schema: {type: integer}, example: five"))
              (is equal (wrong (under "/examples/b") (under "/schema/type"))
                  (funcall found "schema: {type: integer}, examples: {a: {value: 5}, b: {value: five}}"))
              (is equal (wrong (under "/examples/a") nil)
                  (funcall found "schema: {type: integer}, examples: {a: {externalValue: \"http://e/x\"}}"))
              ;; by a media type of its content
              (is equal (wrong (under "/content/a~1b/example") (under "/content/a~1b/schema/type"))
                  (funcall found "content: {a/b: {schema: {type: integer}, example: five}}"))
              (is equal '() (funcall found "content: {a/b: {schema: {type: integer}, example: 5}}"))))))))
  ;; and in the components
  (is equal '((:invalid-example "/components/parameters/P/example"
               "/components/parameters/P/schema/type")
              (:invalid-example "/components/headers/H/example"
               "/components/headers/H/schema/type"))
      (contract-published
       :components "{parameters: {P: {name: n, in: query, schema: {type: integer}, example: five}}, headers: {H: {schema: {type: integer}, example: five}}}")))

(define-test an-operation-has-a-response-of-its-own
  (flet ((found (responses &optional exempt)
           (contract-published
            :paths (format nil "{/p: {get: {operationId: a.p, security: [], responses: ~A}}}" responses)
            :exempt exempt))
         (added ()
           (format nil "{~{\"~A\": {description: d}~^, ~}}"
                   (mapcar #'first *compose-added*))))
    (let ((at "/paths/~1p/get/responses"))
      (is equal '() (found "{\"200\": {description: d}}"))
      (is equal '() (found "{default: {description: d}}"))
      (is equal `((:no-own-response ,at nil)) (found (added)))
      (is equal `((:no-own-response ,at nil)) (found "{}"))
      (is equal '() (found (added) '("a.p" "a.p")))
      (is equal `((:unused-exemption ,at "a.p")) (found "{\"200\": {description: d}}" '("a.p")))
      (is equal `((:no-own-response ,at nil) (:unused-exemption "" "a.gone")
                  (:unused-exemption "" "b.gone"))
          (found "{}" '("b.gone" "a.gone" "b.gone"))))))

(define-test property-names-are-snake-case
  (flet ((bad? (name)
           (and (contract-published
                 :components (format nil "{schemas: {S: {properties: {\"~A\": {}}}}}" name))
                t)))
    (dolist (name '("a" "a1" "a_b" "a_1" "next_cursor" "a_b_c"))
      (false (bad? name) name))
    (dolist (name '("a__b" "_a" "a_" "aB" "A" "a-b" "1a" "" "a b" "é"))
      (true (bad? name) name)))
  (is equal '((:not-snake-case "/components/schemas/S/properties/aB" nil))
      (contract-published :components "{schemas: {S: {properties: {aB: {}}}}}")))

(define-test property-names-are-looked-at-wherever-a-schema-stands
  (let* ((bad "{properties: {aB: {}}}")
         (nest (reduce (lambda (inner wrapper) (format nil wrapper inner))
                       '("{then: ~A}" "{if: ~A}"
                         "{$ref: \"#/components/schemas/S\", properties: {ok: ~A}}"
                         "{properties: {ok: ~A}}" "{additionalProperties: ~A}" "{not: ~A}"
                         "{oneOf: [~A]}" "{anyOf: [~A]}" "{allOf: [~A]}" "{items: ~A}")
                       :initial-value bad)))
    (is = 1 (length (contract-published :components (format nil "{schemas: {T: ~A}}" nest))))
    (dolist (keyword '("if" "then" "else" "not" "items" "additionalProperties" "propertyNames"
                       "unevaluatedProperties"))
      (is = 1 (length (contract-published
                       :components (format nil "{schemas: {T: {~A: ~A}}}" keyword bad)))
          keyword))
    (dolist (keyword '("$defs" "dependentSchemas" "patternProperties"))
      (is = 1 (length (contract-published
                       :components (format nil "{schemas: {T: {~A: {x: ~A}}}}" keyword bad)))
          keyword))
    ;; data is no schema
    (is equal '()
        (contract-published
         :components (format nil "{schemas: {T: {example: ~A, default: ~:*~A, const: ~:*~A, enum: [~:*~A], examples: [~:*~A]}},
 examples: {E: {value: {schema: ~:*~A}}}}" bad))))
  (is equal '((:not-snake-case "/paths/~1p/parameters/0/schema/properties/aB" nil)
              (:not-snake-case "/paths/~1p/get/parameters/0/schema/properties/aB" nil)
              (:not-snake-case "/paths/~1p/get/responses/200/headers/H/schema/properties/aB" nil)
              (:not-snake-case "/paths/~1p/get/responses/200/content/a~1b/schema/properties/aB" nil)
              (:not-snake-case "/components/parameters/P/schema/properties/aB" nil)
              (:not-snake-case "/components/headers/schema/schema/properties/aB" nil)
              (:not-snake-case "/components/schemas/security/properties/aB" nil))
      (let ((s "{properties: {aB: {}}}"))
        (contract-published
         :paths (format nil "{/p: {parameters: [{name: q, in: query, schema: ~A}], get: {operationId: a.p, security: [], parameters: [{name: r, in: query, schema: ~:*~A}], responses: {\"200\": {description: d, headers: {H: {schema: ~:*~A}}, content: {a/b: {schema: ~:*~A, example: {}}}}}}}}" s)
         :components (format nil "{parameters: {P: {name: p, in: query, schema: ~A}}, headers: {schema: {schema: ~:*~A}}, schemas: {security: ~:*~A}}" s)))))

(define-test enum-and-const-strings-are-snake-case
  (flet ((found (schema)
           (contract-published :components (format nil "{schemas: {S: ~A}}" schema))))
    (let ((at "/components/schemas/S"))
      (is equal '() (found "{enum: [a, api_token, opml_import, v1]}"))
      (is equal '() (found "{const: not_ready}"))
      (is equal `((:enum-not-snake-case ,(format nil "~A/enum/1" at) nil)
                  (:enum-not-snake-case ,(format nil "~A/enum/3" at) nil))
          (found "{enum: [ok, apiToken, fine, \"a-b\"]}"))
      (is equal `((:enum-not-snake-case ,(format nil "~A/const" at) nil))
          (found "{const: NotReady}"))
      (is equal `((:enum-not-snake-case ,(format nil "~A/enum/0" at) nil))
          (found "{enum: [\"\"]}"))
      ;; a value that is no string is not judged, and what it holds is data
      (is equal '() (found "{enum: [1, true, null, [aB], {aB: C}]}"))
      (is equal '() (found "{const: {const: aB, enum: [aB]}}"))
      (is equal '() (found "{example: {const: aB, enum: [aB]}, default: {const: aB}}"))
      ;; a member called enum or const is a property like another
      (is equal '() (found "{properties: {enum: {}, const: {}}}"))
      (is equal `((:enum-not-snake-case ,(format nil "~A/properties/a/items/enum/0" at) nil))
          (found "{properties: {a: {items: {enum: [aB]}}}}"))))
  (is equal '((:enum-not-snake-case "/paths/~1p/get/parameters/0/schema/const" nil))
      (contract-published
       :paths "{/p: {get: {operationId: a.p, security: [], parameters: [{name: r, in: query, schema: {const: aB}}], responses: {\"200\": {description: d}}}}}")))

(define-test the-values-of-a-header-are-not-judged
  (flet ((found (&key (paths "{}") (components "{}"))
           (mapcar #'second (contract-published :paths paths :components components)))
         (operation (&rest members)
           (format nil "{/p: {get: {operationId: a.p, security: [], ~{~A~^, ~}}}}" members))
         (parameter (place schema)
           (format nil "parameters: [{name: q, in: ~A, schema: ~A}]" place schema))
         (response (members)
           (format nil "responses: {\"200\": {description: d, ~A}}" members)))
    (let ((token "{const: no-store}")
          (tokens "{enum: [no-store, no-cache]}")
          (deep "{properties: {a: {items: {const: Bearer}}}}")
          (ok "responses: {\"200\": {description: d}}"))
      ;; a Header Object, wherever it stands
      (is equal '() (found :components (format nil "{headers: {H: {schema: ~A}}}" token)))
      (is equal '() (found :components (format nil "{headers: {H: {schema: ~A}}}" deep)))
      (is equal '() (found :components (format nil "{headers: {H: {content: {a/b: {schema: ~A, example: no-store}}}}}" token)))
      (is equal '() (found :paths (operation (response (format nil "headers: {H: {schema: ~A}}" tokens)))))
      (is equal '() (found :paths (operation (response (format nil "content: {a/b: {schema: {}, example: {}, encoding: {p: {headers: {H: {schema: ~A}}}}}}" token)))))
      ;; a parameter in the header
      (is equal '() (found :paths (operation (parameter "header" tokens) ok)))
      (is equal '() (found :paths (format nil "{/p: {~A}}" (parameter "header" deep))))
      (is equal '() (found :components (format nil "{parameters: {P: {name: p, in: header, schema: ~A}}}" token)))
      (is equal '() (found :paths (operation (format nil "parameters: [{name: q, in: header, content: {a/b: {schema: ~A}}}]" token) ok)))
      ;; every other place is judged
      (dolist (place '("query" "path" "cookie"))
        (is equal '("/paths/~1p/get/parameters/0/schema/const")
            (found :paths (operation (parameter place token) ok))
            place))
      (is equal '("/components/parameters/P/schema/const")
          (found :components (format nil "{parameters: {P: {name: p, in: query, schema: ~A}}}" token)))
      (is equal '("/paths/~1p/get/responses/200/content/a~1b/schema/const")
          (found :paths (operation (response (format nil "content: {a/b: {schema: ~A, example: no-store}}" token)))))
      (is equal '("/components/schemas/S/const")
          (found :components (format nil "{schemas: {S: ~A}}" token)))
      ;; a component that is merely called headers is no header
      (is equal '("/components/responses/headers/content/a~1b/schema/const")
          (found :components (format nil "{responses: {headers: {description: d, content: {a/b: {schema: ~A, example: no-store}}}}}" token)))
      (is equal '("/components/requestBodies/headers/content/a~1b/schema/const")
          (found :components (format nil "{requestBodies: {headers: {content: {a/b: {schema: ~A, example: no-store}}}}}" token)))
      ;; a header's schema that refers to a component: judged where it is defined
      (is equal '("/components/schemas/S/const")
          (found :components (format nil "{headers: {H: {schema: {$ref: \"#/components/schemas/S\"}}}, schemas: {S: ~A}}" token)))
      ;; names inside a header's schema are still names
      (is equal '("/components/headers/H/schema/properties/aB")
          (found :components "{headers: {H: {schema: {properties: {aB: {}}}}}}")))))

(define-test the-keys-of-a-discriminator-mapping-are-values
  (flet ((found (&key (paths "{}") (components "{}"))
           (contract-published :paths paths :components components))
         (mapped (&rest keys)
           (format nil "{discriminator: {propertyName: kind, mapping: {~{~A: \"#/components/schemas/T\"~^, ~}}}}"
                   keys)))
    (let ((at "/components/schemas/S/discriminator/mapping"))
      (is equal '() (found :components (format nil "{schemas: {S: ~A}}" (mapped "cat" "big_dog"))))
      (is equal `((:enum-not-snake-case ,(format nil "~A/FooBar" at) nil)
                  (:enum-not-snake-case ,(format nil "~A/a-b" at) nil))
          (found :components (format nil "{schemas: {S: ~A}}" (mapped "FooBar" "ok" "a-b"))))
      (is equal '() (found :components "{schemas: {S: {discriminator: {propertyName: kind}}}}"))
      ;; a property called discriminator is a property like another
      (is equal '() (found :components "{schemas: {S: {properties: {discriminator: {properties: {mapping: {}}}}}}}")))
    ;; the header exemption holds for it too
    (is equal '() (found :components (format nil "{headers: {H: {schema: ~A}}}" (mapped "FooBar"))))
    (is equal '((:enum-not-snake-case
                 "/paths/~1p/get/parameters/0/schema/discriminator/mapping/FooBar" nil))
        (found :paths (format nil "{/p: {get: {operationId: a.p, security: [], parameters: [{name: q, in: query, schema: ~A}], responses: {\"200\": {description: d}}}}}"
                              (mapped "FooBar"))))))

(define-test publication-findings-are-in-the-order-of-the-document
  (is equal '(:no-own-response :not-snake-case :missing-example :not-snake-case)
      (contract-reasons
       (publication-findings
        (contract-source
         :paths "{/z: {get: {operationId: a.z, security: [], responses: {}}},
  /a: {get: {operationId: a.a, security: [], responses: {\"200\": {description: d, content: {a/b: {schema: {properties: {aB: {}}}, example: {}}}}}},
       put: {operationId: a.b, security: [], requestBody: {content: {a/b: {schema: {}}}}, responses: {\"200\": {description: d}}}}}"
         :components "{schemas: {S: {properties: {aB: {}}}}}")))))

(define-test publication-findings-checks-its-arguments
  (fail (publication-findings 1) 'type-error)
  (fail (publication-findings (contract-source) :own-response-exempt "a") 'type-error)
  (fail (publication-findings (contract-source) :own-response-exempt '(a)) 'type-error)
  (fail (publication-findings (contract-source) :own-response-exempt '(nil)) 'type-error)
  (fail (publication-findings (contract-source) :own-response-exempt '("a" . "b")) 'type-error))

;;; Cost

(define-test five-hundred-operations-are-judged-in-time
  (flet ((index-list (function)
           (format nil "~{~A~^, ~}" (mapcar function (alexandria:iota 500)))))
    (let* ((paths (format nil "{~A}" (index-list (lambda (i)
                                                   (format nil "/p~D: {get: {operationId: a.o~D, security: [{s: []}], responses: {\"200\": {description: d, content: {application/json: {schema: {$ref: \"#/components/schemas/S~D\"}, example: {next: {next: {}}}}}}}}}" i i i)))))
           (components (format nil "{securitySchemes: {s: {}}, schemas: {~A}}"
                               (index-list (lambda (i)
                                             (format nil "S~D: {type: object, properties: {next: {$ref: \"#/components/schemas/S~D\"}}}" i (mod (1+ i) 500))))))
           (document (contract-source :paths paths :components components))
           (observations (mapcar (lambda (i)
                                   (list (format nil "a.o~D" i) 200 "application/json"))
                                 (alexandria:iota 500)))
           (start (get-internal-real-time))
           (outcome (handler-case
                        (sb-ext:with-timeout 15
                          (list (publication-findings document)
                                (ledger-findings document observations)))
                      (sb-ext:timeout () :timed-out))))
      (format t "~&publication and ledger of 500 operations and 500 schemas: ~,3F s~%"
              (/ (- (get-internal-real-time) start) internal-time-units-per-second))
      (is equal '(nil nil) outcome))))

;;; Undeclared headers (ADR 0008 AC 10: "undocumented cache behavior fails")

(defun contract-cached ()
  (contract-source
   :paths "{/api/v1/a/own: {get: {operationId: a.own, security: [{s: []}], responses: {\"200\": {description: d},
  \"304\": {description: d}, \"404\": {description: d},
  \"201\": {description: d, headers: {cache-control: {schema: {type: string}}, ETag: {schema: {type: string}},
     Location: {schema: {type: string}}, Retry-After: {schema: {type: string}},
     WWW-Authenticate: {schema: {type: string}}, Allow: {schema: {type: string}}}}}}},
  /api/v1/a/open: {get: {operationId: a.open, security: [], responses: {\"200\": {description: d}}}}}"
   :components "{responses: {NotFoundResponse: {description: d}}}"))

(defun contract-sent (id status &rest headers)
  "(REASON POINTER DETAIL) of each finding of an empty answer with HEADERS."
  (contract-brief (response-findings (contract-cached) id status nil headers nil)))

(define-test a-header-that-is-not-declared-is-found
  (let ((at "/paths/~1api~1v1~1a~1own/get/responses/200"))
    (dolist (name '("cache-control" "etag" "location" "retry-after" "www-authenticate" "allow"))
      (is equal `((:undocumented-header ,at ,name))
          (contract-sent "a.own" 200 (cons (string-upcase name) "public, max-age=3600"))
          name)
      ;; declared, under any case, whatever the value
      (is equal '() (contract-sent "a.own" 201 (cons name "public, max-age=3600")) name)))
  (is equal '() (contract-sent "a.own" 200 '("x-request-id" . "1") '("x-other" . "2"))))

(define-test the-default-cache-control-passes-undeclared
  (flet ((found (id status value)
           (mapcar #'first (contract-sent id status (cons "cache-control" value)))))
    (is equal '() (found "a.own" 200 "private, no-store"))
    (is equal '() (found "a.own" 304 "private, no-store"))
    (is equal '(:undocumented-header) (found "a.own" 200 "no-store"))
    (is equal '() (found "a.own" 404 "no-store"))
    (is equal '(:undocumented-header) (found "a.own" 404 "private, no-store"))
    (is equal '() (found "a.open" 200 "no-store"))
    (is equal '(:undocumented-header) (found "a.open" 200 "private, no-store"))
    (is equal '() (found nil 404 "no-store"))
    (is equal '(:undocumented-header) (found nil 404 "private, no-store")))
  ;; every value sent under the name
  (is equal '(:undocumented-header)
      (mapcar #'first (contract-sent "a.open" 200 '("cache-control" . "no-store")
                                     '("cache-control" . "public")))))

;;; A Problem that is not of its response (RFC 9457; ADR 0003)

(defparameter *contract-request-id* "0190f5a1-7c3e-7b21-9d44-3f6a2b1c8e5d")

(defun contract-problem-text (&key (status 404) (code "not_found")
                                (type "urn:kcs:konbini:problem:not-found")
                                (request-id *contract-request-id*)
                                (instance (concatenate 'string "urn:kcs:konbini:request:"
                                                       *contract-request-id*)))
  (format nil "{~{~A~^,~}}"
          (remove nil (list (and status (format nil "\"status\":~D" status))
                            (and code (format nil "\"code\":~S" code))
                            (and type (format nil "\"type\":~S" type))
                            (and request-id (format nil "\"request_id\":~S" request-id))
                            (and instance (format nil "\"instance\":~S" instance))))))

(define-test a-problem-of-another-response-is-found
  (flet ((found (text &optional (headers (list (cons "x-request-id" *contract-request-id*))))
           (mapcar (lambda (finding) (list (first finding) (third finding)))
                   (contract-answer 404 "application/problem+json" text :id nil
                                    :headers headers))))
    (is equal '() (found (contract-problem-text)))
    (is equal '() (found (contract-problem-text :request-id "x" :instance "y") '()))
    (is equal '((:invalid-body "status")) (found (contract-problem-text :status 500)))
    (is equal '((:invalid-body "status")) (found (contract-problem-text :status nil)))
    (is equal '((:invalid-body "type"))
        (found (contract-problem-text :type "urn:kcs:konbini:problem:not_found")))
    (is equal '((:invalid-body "type")) (found (contract-problem-text :code "gone")))
    (is equal '((:invalid-body "request_id")) (found (contract-problem-text :request-id "other")))
    (is equal '((:invalid-body "instance")) (found (contract-problem-text :instance "urn:x")))))

(define-test an-example-problem-of-another-status-is-found
  (flet ((found (key text)
           (mapcar (lambda (finding) (list (first finding) (third finding)))
                   (contract-published
                    :paths (contract-get (format nil "responses: {\"200\": {description: d}, \"~A\": {$ref: \"#/components/responses/R\"}}" key))
                    :components (format nil "{responses: {R: {description: d, content: {application/problem+json: {schema: {}, example: ~A}}}}}" text)))))
    (is equal '() (found "404" (contract-problem-text)))
    (is equal '((:invalid-example "status")) (found "409" (contract-problem-text)))
    (is equal '((:invalid-example "type"))
        (found "404" (contract-problem-text :type "urn:x")))))

;;; What a detail holds

(define-test a-detail-holds-nothing-of-a-body-or-a-header
  (is equal '((:invalid-body "/components/schemas/Thing/additionalProperties"))
      (mapcar (lambda (finding) (list (first finding) (third finding)))
              (contract-answer 200 "application/json" "{\"name\":\"n\",\"SECRET\":1}"
                               :headers '(("x-count" . "1") ("x-id" . "7")))))
  (is equal '((:undocumented-media-type nil))
      (mapcar (lambda (finding) (list (first finding) (third finding)))
              (contract-answer 200 "SECRET/x" "{}"
                               :headers '(("x-count" . "1") ("x-id" . "7"))))))

;;; Dot segments

(define-test find-operation-matches-no-dot-segment
  (dolist (path '("/api/v1/a/things/." "/api/v1/a/things/.." "/api/v1/a/things/../parts/9"
                  "/api/v1/a/things/9/parts/."))
    (is equal '(nil) (contract-found :get path) path))
  (is equal "a.one" (first (contract-found :get "/api/v1/a/things/..."))))

;;; Examples

(define-test the-member-names-of-an-example-are-snake-case
  (flet ((found (content)
           (mapcar (lambda (finding) (list (first finding) (second finding)))
                   (contract-published :paths (contract-get (contract-response content))))))
    (let ((at "/paths/~1p/get/responses/200/content/a~1b"))
      (is equal '() (found "{a/b: {schema: {}, example: {a_b: [{c: 1}]}}}"))
      (is equal `((:not-snake-case ,(format nil "~A/example" at)))
          (found "{a/b: {schema: {}, example: {ok: [{aB: 1}]}}}"))
      (is equal `((:not-snake-case ,(format nil "~A/examples/x" at)))
          (found "{a/b: {schema: {}, examples: {x: {value: {A: 1}}}}}")))))

(define-test an-example-that-cannot-be-read-is-invalid
  (flet ((found (examples)
           (mapcar (lambda (finding) (list (first finding) (second finding)))
                   (contract-published
                    :paths (contract-get (contract-response
                                          (format nil "{a/b: {schema: {}, examples: ~A}}" examples)))))))
    (let ((at "/paths/~1p/get/responses/200/content/a~1b/examples"))
      (is equal `((:invalid-example ,(format nil "~A/x" at)))
          (found "{x: {externalValue: \"https://example.org/x\"}}"))
      (is equal `((:invalid-example ,(format nil "~A/y" at)))
          (found "{x: {value: 1}, y: {$ref: \"#/components/examples/Gone\"}}")))))

;;; A header of a type that may be a string

(define-test a-header-that-may-be-a-string-is-read-as-one
  (is equal '()
      (contract-brief
       (response-findings
        (contract-source :paths "{/p: {get: {operationId: a.p, security: [], responses: {\"200\": {description: d, headers: {X-N: {schema: {type: [string, integer]}}}}}}}}")
        "a.p" 200 nil '(("x-n" . "abc")) nil))))

;;; REQUEST-FINDINGS

(defun contract-asks ()
  (contract-source
   :paths "{\"/api/v1/a/{thing_id}\": {
  parameters: [{name: thing_id, in: path, required: true, schema: {type: string}}],
  put: {operationId: a.put,
    parameters: [{$ref: \"#/components/parameters/Limit\"},
                 {name: place, in: query, required: true, schema: {type: number, maximum: 90}},
                 {name: word, in: query, schema: {type: string, maxLength: 3}},
                 {name: If-Match, in: header, required: true, schema: {type: string, maxLength: 4}},
                 {name: If-None-Match, in: header, schema: {type: string}}],
    requestBody: {required: true, content: {application/json: {schema: {$ref: \"#/components/schemas/Input\"}}}},
    responses: {\"200\": {description: d}}},
  get: {operationId: a.get, responses: {\"200\": {description: d}}},
  post: {operationId: a.post,
    requestBody: {content: {application/json: {schema: {type: object}}}},
    responses: {\"200\": {description: d}}}}}"
   :components "{parameters: {Limit: {name: limit, in: query, schema: {type: integer, minimum: 1}}},
 schemas: {Input: {type: object, properties: {title: {type: string, maxLength: 3}},
                   required: [title], additionalProperties: false}}}"))

(defun contract-asked (&key (id "a.put") (query '(("place" . "90")))
                            (headers '(("if-match" . "\"a\"")))
                            (content-type "application/json") (body "{\"title\":\"abc\"}"))
  "(REASON DETAIL) of each finding of a request."
  (mapcar (lambda (finding) (list (finding-reason finding) (finding-detail finding)))
          (request-findings (contract-asks) id query headers content-type
                            (and body (contract-octets body)))))

(define-test a-request-that-holds-has-no-finding
  (is equal '() (contract-asked))
  (is equal '() (contract-asked :query '(("place" . "-1.5") ("limit" . "2") ("word" . "abc"))))
  ;; a header the operation does not declare is nobody's, but for the conditional ones
  (is equal '() (contract-asked :headers '(("if-match" . "\"a\"") ("host" . "h"))))
  (is equal '() (contract-asked :id "a.get" :query '() :headers '() :content-type nil :body nil))
  (is equal '() (contract-asked :id "a.post" :query '() :headers '() :content-type nil :body nil)))

(define-test a-request-against-the-documents-parameters-is-found
  (is equal '((:undeclared-parameter "colour"))
      (contract-asked :query '(("place" . "1") ("colour" . "red"))))
  (is equal '((:invalid-parameter "place")) (contract-asked :query '(("place" . "91"))))
  (is equal '((:invalid-parameter "place")) (contract-asked :query '(("place" . "north"))))
  (is equal '((:invalid-parameter "limit"))
      (contract-asked :query '(("place" . "1") ("limit" . "0"))))
  (is equal '((:invalid-parameter "word"))
      (contract-asked :query '(("place" . "1") ("word" . "abcd"))))
  (is equal '((:repeated-parameter "place"))
      (contract-asked :query '(("place" . "1") ("place" . "2"))))
  (is equal '((:missing-parameter "place")) (contract-asked :query '()))
  (is equal '((:missing-parameter "If-Match")) (contract-asked :headers '()))
  (is equal '((:invalid-parameter "If-Match"))
      (contract-asked :headers '(("if-match" . "\"abc\""))))
  (is equal '((:undeclared-parameter "if-none-match"))
      (contract-asked :id "a.get" :query '() :headers '(("if-none-match" . "\"a\""))
                      :content-type nil :body nil)))

(define-test a-request-against-the-documents-body-is-found
  (is equal '(:invalid-body) (mapcar #'first (contract-asked :body "{\"title\":\"abcd\"}")))
  (is equal '(:invalid-body) (mapcar #'first (contract-asked :body "{\"title\":\"a\",\"x\":1}")))
  (is equal '(:invalid-body) (mapcar #'first (contract-asked :body "{}")))
  (is equal '(:invalid-body) (mapcar #'first (contract-asked :body "{")))
  (is equal '((:missing-body nil)) (contract-asked :content-type nil :body nil))
  (is equal '((:undocumented-media-type nil)) (contract-asked :content-type "text/plain"))
  (is equal '((:undocumented-media-type nil)) (contract-asked :content-type nil))
  (is equal '((:undocumented-body nil))
      (contract-asked :id "a.get" :query '() :headers '())))

(define-test a-request-of-no-operation-of-the-document-is-found
  (is equal '((:unknown-operation "a.gone")) (contract-asked :id "a.gone")))
