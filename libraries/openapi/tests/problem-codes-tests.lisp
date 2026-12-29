(in-package #:konbini.lib.openapi.tests)

;;;; The problem codes a service declares (ADR 0003, "Error catalog
;;;; ownership"; Phase 3, WP8). Helpers of this file are prefixed CODES-.

(defun codes-catalog ()
  "A shared catalog: the codes the library requires, and conflict."
  (konbini.lib.http:read-problem-catalog
   (mapcar (lambda (row)
             (destructuring-bind (code . status) row
               (list :type (codes-type code) :code code :status status :title "T" :detail "D")))
           '(("malformed_request" . 400) ("unauthorized" . 401) ("not_found" . 404)
             ("method_not_allowed" . 405) ("not_acceptable" . 406)
             ("idempotency_key_reused" . 409) ("conflict" . 409) ("precondition_failed" . 412)
             ("payload_too_large" . 413) ("unsupported_media_type" . 415)
             ("validation_error" . 422) ("invalid_cursor" . 422)
             ("precondition_required" . 428) ("internal_error" . 500)))))

(defun codes-type (code)
  (concatenate 'string "urn:kcs:konbini:problem:" (substitute #\- #\_ code)))

(defun codes-problem (code &key (status 409) (title "Taken") (detail "It is taken.")
                             (type (codes-type code)))
  "The flow source of a Problem."
  (format nil "{type: ~S, title: ~S, status: ~A, detail: ~S, instance: \"urn:x\", code: ~A, request_id: r}"
          type title status detail code))

(defun codes-declaring (&rest members)
  "The flow source of components with the examples MEMBERS, a name and the source
of a value in turn."
  (format nil "{examples: {~{~A: {value: ~A}~^, ~}}}" members))

(defun codes-paths (media &optional (id "archives.a"))
  "Paths of one operation whose 409 has the members MEDIA in its Problem content."
  (format nil "{/b: {get: ~A}}"
          (compose-op id :responses (format nil "{\"200\": {description: ok}, \"409\": {description: no, content: {application/problem+json: {~A}}}}" media))))

(defun codes-fragment (capability &key (paths "{}") components)
  (check-fragment (read-source (compose-source capability :paths paths :components components))))

(defun codes-whole (capability &rest rows)
  "The fragment of CAPABILITY that declares each of ROWS, (NAME CODE STATUS), and
shows it in a response of its status."
  (codes-fragment
   capability
   :paths (format nil "{/b: {get: ~A}}"
                  (compose-op (concatenate 'string capability ".a")
                              :responses
                              (format nil "{\"200\": {description: ok}~:{, \"~D\": {description: no, content: {application/problem+json: {examples: {x: {$ref: \"#/components/examples/~A\"}}}}}~}}"
                                      (mapcar (lambda (row) (list (third row) (first row)))
                                              rows))))
   :components (apply #'codes-declaring
                      (mapcan (lambda (row)
                                (list (first row)
                                      (codes-problem (second row) :status (third row))))
                              rows))))

(defun codes-owned (&rest fragments)
  "(CODE OWNER STATUS) of each entry that has an owner in the catalog composed of
FRAGMENTS, each a FRAGMENT of a service named as its capability or a cons (SERVICE .
FRAGMENT); or (REASON CAPABILITY POINTER DETAIL) of the refusal."
  (handler-case
      (mapcan (lambda (entry)
                (if (konbini.lib.http:entry-owner entry)
                    (list (list (konbini.lib.http:entry-code entry)
                                (konbini.lib.http:entry-owner entry)
                                (konbini.lib.http:entry-status entry)))
                    '()))
              (konbini.lib.http:catalog-entries
               (compose-problems (codes-catalog)
                                 (mapcar (lambda (fragment)
                                           (if (consp fragment)
                                               fragment
                                               (cons (fragment-capability fragment) fragment)))
                                         fragments))))
    (composition-failed (condition)
      (list (composition-failed-reason condition) (composition-failed-capability condition)
            (composition-failed-pointer condition) (composition-failed-detail condition)))))

(define-test a-fragments-code-is-in-the-catalog-with-its-owner
  ;; The starting test of the catalog's part of Phase 3, WP8.
  (let ((archives (codes-whole "archives" '("archives.Taken" "item_taken" 409)))
        (reader (codes-whole "reader" '("reader.B" "feed_gone" 404) '("reader.A" "feed_bad" 502))))
    (is equal '(("item_taken" "archives" 409) ("feed_gone" "reader" 404) ("feed_bad" "reader" 502))
        (codes-owned reader archives))
    (is equal (codes-owned reader archives) (codes-owned archives reader))
    (is equal '() (codes-owned))
    (is equal '() (codes-owned (codes-fragment "archives")))))

(define-test a-code-that-is-shared-fails-composition
  (is equal '(:shared-problem-code "archives" "/components/examples/archives.Taken" "conflict")
      (codes-owned (codes-fragment "archives" :components
                                   (codes-declaring "archives.Taken" (codes-problem "conflict"))))))

(define-test a-code-of-two-services-fails-composition
  (flet ((declaring (capability &rest members)
           (codes-fragment capability :components (apply #'codes-declaring members))))
    (let ((archives (declaring "archives" "archives.Taken" (codes-problem "taken")))
          (reader (declaring "reader" "reader.Taken" (codes-problem "taken" :status 404)))
          (expected '(:duplicate-problem-code "reader" "/components/examples/reader.Taken"
                      "taken, by the services archives and reader")))
      (is equal expected (codes-owned archives reader))
      (is equal expected (codes-owned reader archives)))
    ;; and twice in one
    (is equal '(:duplicate-problem-code "archives" "/components/examples/archives.B"
                "taken, twice by the service archives")
        (codes-owned (declaring "archives" "archives.A" (codes-problem "taken")
                                "archives.B" (codes-problem "taken"))))))

(define-test a-declaration-that-is-no-problem-fails-composition
  (flet ((outcome (value)
           (codes-owned (codes-fragment "archives" :components
                                        (codes-declaring "archives.Taken" value))))
         (refused (detail)
           (list :bad-problem "archives" "/components/examples/archives.Taken" detail)))
    (is equal (refused "type-code-mismatch")
        (outcome (codes-problem "taken" :type (codes-type "other"))))
    (is equal (refused "bad-status") (outcome (codes-problem "taken" :status 200)))
    (is equal (refused "bad-title") (outcome (codes-problem "taken" :title "")))
    (is equal (refused "bad-code") (outcome (codes-problem "Taken" :type (codes-type "x"))))
    (is equal (refused "bad-code") (outcome (format nil "{type: ~S}" (codes-type "x"))))
    ;; another example is no declaration
    (is equal '() (outcome "{title: a}"))
    (is equal '() (outcome "[1]"))
    (is equal '() (outcome "{type: \"text\"}"))))

(define-test a-problem-a-fragment-shows-has-a-code-that-is-shared-or-its-own
  (flet ((outcome (media &optional components)
           (codes-owned (codes-fragment "archives" :paths (codes-paths media)
                                                   :components components)))
         (at (&rest rest)
           (format nil "/paths/~~1b/get/responses/409/content/application~~1problem+json/~{~A~^/~}"
                   rest)))
    (is equal '() (outcome (format nil "example: ~A" (codes-problem "conflict"))))
    (is equal (list :undeclared-problem-code "archives" (at "example") "taken")
        (outcome (format nil "example: ~A" (codes-problem "taken"))))
    (is equal (list :undeclared-problem-code "archives" (at "examples" "x") "taken")
        (outcome (format nil "examples: {x: {value: ~A}}" (codes-problem "taken"))))
    (is equal '(("taken" "archives" 409))
        (outcome "examples: {x: {$ref: \"#/components/examples/archives.Taken\"}}"
                 (codes-declaring "archives.Taken" (codes-problem "taken")))))
  ;; in a response component too, and another capability's code is not its own
  (is equal '(:undeclared-problem-code "reader"
              "/components/responses/reader.R/content/application~1problem+json/example" "taken")
      (codes-owned
       (codes-whole "archives" '("archives.Taken" "taken" 409))
       (codes-fragment "reader" :components
                       (format nil "{responses: {reader.R: {description: d, content: {application/problem+json: {example: ~A}}}}}"
                               (codes-problem "taken"))))))

(define-test compose-problems-checks-its-arguments
  (fail (compose-problems 1 '()) 'type-error)
  (fail (compose-problems (codes-catalog) '(1)) 'type-error)
  (fail (compose-problems (codes-catalog) (list (codes-fragment "archives"))) 'type-error)
  (fail (compose-problems (codes-catalog) (list (cons "" (codes-fragment "archives"))))
        'type-error))

(defun codes-shown (media components &rest others)
  "CODES-OWNED of the fragment of reader whose 409 has the members MEDIA, with
COMPONENTS, and of OTHERS."
  (apply #'codes-owned
         (codes-fragment "reader" :paths (codes-paths media "reader.a") :components components)
         others))

(define-test a-reference-to-anothers-problem-fails-composition
  ;; The blocking finding of the WP8 review: the document said it, and the
  ;; answer was a 500.
  (let ((archives (codes-whole "archives" '("archives.Taken" "taken" 409)))
        (foreign "#/components/examples/archives.Taken")
        (at "/paths/~1b/get/responses/409/content/application~1problem+json/examples/x"))
    (is equal (list :foreign-reference "reader" at foreign)
        (codes-shown (format nil "examples: {x: {$ref: ~S}}" foreign) nil archives))
    ;; one that names nothing, or something of the base
    (is equal (list :foreign-reference "reader" at "#/components/examples/reader.None")
        (codes-shown "examples: {x: {$ref: \"#/components/examples/reader.None\"}}" nil))
    ;; an example of its own that leads to another's
    (is equal (list :foreign-reference "reader" "/components/examples/reader.X" foreign)
        (codes-shown "examples: {x: {$ref: \"#/components/examples/reader.X\"}}"
                     (format nil "{examples: {reader.X: {$ref: ~S}}}" foreign) archives))))

(define-test a-reference-to-anothers-response-fails-composition
  (flet ((outcome (paths &optional components)
           (codes-owned (codes-fragment "reader" :paths paths :components components))))
    (let ((foreign "#/components/responses/archives.No"))
      (flet ((paths (reference)
               (format nil "{/b: {get: ~A}}"
                       (compose-op "reader.a" :responses
                                   (format nil "{\"200\": {description: ok}, \"409\": {$ref: ~S}}"
                                           reference)))))
        (is equal (list :foreign-reference "reader" "/paths/~1b/get/responses/409" foreign)
            (outcome (paths foreign)))
        (is equal (list :foreign-reference "reader" "/components/responses/reader.No" foreign)
            (outcome (paths "#/components/responses/reader.No")
                     (format nil "{responses: {reader.No: {$ref: ~S}}}" foreign)))
        ;; the base's are for every fragment
        (is equal '() (outcome (paths "#/components/responses/ProblemResponse")))))))

(define-test a-problem-shown-at-another-status-than-its-own-fails-composition
  (let ((own (codes-declaring "reader.Taken" (codes-problem "taken" :status 404)))
        (at "/paths/~1b/get/responses/409/content/application~1problem+json/"))
    (flet ((at-other (member code)
             (list :problem-status-mismatch "reader" (concatenate 'string at member) code)))
      ;; declared at 404 and shown in the 409, by reference and inline
      (is equal (at-other "examples/x" "taken")
          (codes-shown "examples: {x: {$ref: \"#/components/examples/reader.Taken\"}}" own))
      (is equal (at-other "example" "taken")
          (codes-shown (format nil "example: ~A" (codes-problem "taken" :status 409)) own))
      ;; a shared code
      (is equal (at-other "example" "not_found")
          (codes-shown (format nil "example: ~A" (codes-problem "not_found" :status 409)) nil))
      (is equal (at-other "example" "not_found")
          (codes-shown (format nil "example: ~A" (codes-problem "not_found" :status 404)) nil))
      (is equal (at-other "example" "conflict")
          (codes-shown (format nil "example: ~A" (codes-problem "conflict" :status 404)) nil))))
  ;; through a response component of its own
  (flet ((outcome (key)
           (codes-owned
            (codes-fragment
             "reader"
             :paths (format nil "{/b: {get: ~A}}"
                            (compose-op "reader.a" :responses
                                        (format nil "{\"200\": {description: ok}, \"~A\": {$ref: \"#/components/responses/reader.No\"}}" key)))
             :components (format nil "{responses: {reader.No: {description: d, content: {application/problem+json: {examples: {x: {$ref: \"#/components/examples/reader.Taken\"}}}}}}, examples: {reader.Taken: {value: ~A}}}"
                                 (codes-problem "taken"))))))
    (is equal '(("taken" "reader" 409)) (outcome "409"))
    (is eq :problem-status-mismatch (first (outcome "412")))))

(define-test a-declared-code-that-no-operation-shows-fails-composition
  (flet ((unused (components)
           (codes-owned (codes-fragment "archives" :components components)))
         (expected (code)
           (list :unused-problem-code "archives" "/components/examples/archives.Taken" code)))
    (is equal (expected "taken")
        (unused (codes-declaring "archives.Taken" (codes-problem "taken"))))
    ;; a 422 is the composer's, so no operation can show one
    (is equal (expected "wrong")
        (unused (codes-declaring "archives.Taken" (codes-problem "wrong" :status 422))))
    ;; a response no operation has does not show it
    (is equal (expected "taken")
        (unused (format nil "{responses: {archives.No: {description: d, content: {application/problem+json: {examples: {x: {$ref: \"#/components/examples/archives.Taken\"}}}}}}, examples: {archives.Taken: {value: ~A}}}"
                        (codes-problem "taken"))))))

(define-test an-example-of-the-shape-of-a-problem-has-the-type-of-one
  (flet ((outcome (value)
           (codes-owned (codes-fragment "archives" :components
                                        (codes-declaring "archives.Taken" value))))
         (refused ()
           (list :bad-problem "archives" "/components/examples/archives.Taken" "bad-type")))
    (dolist (type '("urn:kcs:konbini:problems:taken" "urn:kcs:konbni:problem:taken"
                    "URN:kcs:konbini:problem:taken" "about:blank" ""))
      (is equal (refused) (outcome (codes-problem "taken" :type type)) type))
    (is equal (refused) (outcome "{type: 7, title: t, status: 409}"))
    ;; close to the scheme, whatever else it has
    (dolist (type '("urn:kcs:konbini:problem" "Urn:kcs:Konbini:problem:x"))
      (is equal (refused) (outcome (format nil "{type: ~S}" type)) type))
    ;; two of the three are any object's
    (is equal '() (outcome "{type: \"feed\", title: t}"))
    (is equal '() (outcome "{type: \"feed\", status: 3}"))))

;;; The ledger sees them

(defun codes-ledger-document ()
  (contract-source
   :paths "{/b: {get: {operationId: b.get, responses: {
    \"200\": {description: d},
    \"409\": {$ref: \"#/components/responses/b.No\"}}}},
  /c: {get: {operationId: c.get, responses: {\"200\": {description: d}, \"409\": {$ref: \"#/components/responses/c.No\"}}}}}"
   :components (format nil "{responses: {
    b.No: {description: d, content: {application/problem+json: {examples: {
      shared: {value: ~A}, x: {$ref: \"#/components/examples/b.X\"},
      y: {$ref: \"#/components/examples/b.Y\"}}}}},
    c.No: {description: d, content: {application/problem+json: {example: ~A}}}},
  examples: {b.X: {value: ~A}, b.Y: {value: ~A}, b.Other: {value: {a: 1}}}}"
                       (codes-problem "conflict") (codes-problem "conflict")
                       (codes-problem "x_taken") (codes-problem "y_taken"))))

(defun codes-ledger (observed &rest arguments)
  (contract-brief
   (apply #'ledger-findings (codes-ledger-document)
          (append '(("b.get" 200 nil) ("c.get" 200 nil)
                    ("c.get" 409 "application/problem+json" "conflict"))
                  observed)
          arguments)))

(define-test the-ledger-fails-both-ways-for-a-capabilitys-codes
  (flet ((b (status code) (list "b.get" status "application/problem+json" code)))
    (is equal '() (codes-ledger (list (b 409 "x_taken") (b 409 "y_taken"))))
    ;; one answer of the status is not enough
    (is equal '((:unobserved-problem-code "/paths/~1b/get" "409 y_taken"))
        (codes-ledger (list (b 409 "x_taken") (b 409 "conflict"))))
    (is equal '((:unobserved-problem-code "/paths/~1b/get" "409 x_taken")
                (:unobserved-problem-code "/paths/~1b/get" "409 y_taken"))
        (codes-ledger (list (b 409 nil))))
    ;; an operation that does not say it answers the code
    (is equal '((:undocumented-problem-code "/paths/~1c/get" "409 x_taken"))
        (codes-ledger (list (b 409 "x_taken") (b 409 "y_taken")
                            '("c.get" 409 "application/problem+json" "x_taken"))))
    ;; an exempted pair is exempt with its codes
    (is equal '()
        (codes-ledger '() :exemptions '(("b.get" 409 "application/problem+json" "why"))))))

(define-test the-ledger-judges-a-code-with-its-status
  ;; documented at 409, observed at another: at a status of the composer's too
  (dolist (status '(404 422))
    (is equal (list (list :undocumented-pair "/paths/~1b/get"
                          (format nil "~D application/problem+json" status))
                    (list :undocumented-problem-code "/paths/~1b/get"
                          (format nil "~D x_taken" status)))
        (codes-ledger (list '("b.get" 409 "application/problem+json" "x_taken")
                            '("b.get" 409 "application/problem+json" "y_taken")
                            (list "b.get" status "application/problem+json" "x_taken"))))))

(define-test the-ledger-takes-a-code-that-is-a-string
  (fail (codes-ledger '(("b.get" 409 nil 7))) 'type-error)
  (fail (codes-ledger '(("b.get" 409 nil "x_taken" 1))) 'type-error))

;;; A service of two fragments: what the administration capability hands over (WP10)

(defun codes-of-service (service capability &rest arguments)
  "The contribution of SERVICE that is CODES-FRAGMENT of CAPABILITY and ARGUMENTS."
  (cons service (apply #'codes-fragment capability arguments)))

(defun codes-ordinary (&optional (service "koseki"))
  "The ordinary fragment of SERVICE: it declares and shows last_admin, with a member
whose schema is its own."
  (codes-of-service
   service "accounts"
   :paths (codes-paths (codes-last-admin) "accounts.a")
   :components (format nil "{examples: {accounts.LastAdmin: {value: ~A}}, schemas: {accounts.Members: {type: object, properties: {artifact_id: {type: string}}}}}"
                       (codes-extended "last_admin" "artifact_id: x"))))

(defun codes-last-admin ()
  "The media type that shows accounts.LastAdmin by its pointer in the composed document."
  "schema: {allOf: [{$ref: \"#/components/schemas/Problem\"}, {$ref: \"#/components/schemas/accounts.Members\"}]}, examples: {x: {$ref: \"#/components/examples/accounts.LastAdmin\"}}")

(defun codes-group (service media &optional components)
  "The group of operations that SERVICE contributes to admin; its 409 has MEDIA."
  (codes-of-service service "admin" :paths (codes-paths media "admin.a")
                                    :components components))

(define-test a-service-shows-its-one-declaration-in-both-its-fragments
  (let ((ordinary (codes-ordinary)) (group (codes-group "koseki" (codes-last-admin))))
    (is equal '(("last_admin" "koseki" 409)) (codes-owned ordinary group))
    (is equal '(("last_admin" "koseki" 409)) (codes-owned group ordinary))
    ;; beside another service's group of the same capability
    (is equal '(("last_admin" "koseki" 409) ("feed_gone" "shimbun" 404))
        (codes-owned (cons "shimbun" (codes-whole "admin" '("admin.Gone" "feed_gone" 404)))
                     ordinary group)
        "in order of capability")))

(define-test a-code-that-only-the-services-other-fragment-shows-is-used
  (let ((declaring (codes-of-service
                    "koseki" "accounts" :components
                    (codes-declaring "accounts.LastAdmin" (codes-problem "last_admin")))))
    (is equal '(("last_admin" "koseki" 409))
        (codes-owned declaring
                     (codes-group "koseki" "examples: {x: {$ref: \"#/components/examples/accounts.LastAdmin\"}}")))
    (is equal '(:unused-problem-code "accounts" "/components/examples/accounts.LastAdmin"
                "last_admin")
        (codes-owned declaring))))

(define-test another-services-group-does-not-show-the-code
  (let ((at "/paths/~1b/get/responses/409/content/application~1problem+json/"))
    ;; by reference, as part one of the review had it, and inline
    (is equal (list :foreign-reference "admin" (concatenate 'string at "examples/x")
                    "#/components/examples/accounts.LastAdmin")
        (codes-owned (codes-ordinary) (codes-group "shimbun" (codes-last-admin))))
    (is equal (list :undeclared-problem-code "admin" (concatenate 'string at "example")
                    "last_admin")
        (codes-owned (codes-ordinary)
                     (codes-group "shimbun" (format nil "example: ~A" (codes-problem "last_admin")))))))

(define-test two-services-that-declare-one-code-are-both-named
  (flet ((declaring (service capability)
           (cons service (codes-whole capability (list (concatenate 'string capability ".T")
                                                       "last_admin" 409)))))
    (flet ((refused (capability detail)
             (list :duplicate-problem-code capability
                   (format nil "/components/examples/~A.T" capability) detail)))
      (is equal (refused "admin" "last_admin, by the services koseki and shimbun")
          (codes-owned (declaring "koseki" "accounts") (declaring "shimbun" "admin"))
          "in order of capability")
      ;; two groups of one capability: in order of service
      (dolist (order (list #'list (lambda (a b) (list b a))))
        (is equal (refused "admin" "last_admin, by the services koseki and shimbun")
            (apply #'codes-owned (funcall order (declaring "koseki" "admin")
                                          (declaring "shimbun" "admin")))))
      ;; one service, one declaration for each code
      (is equal (refused "admin" "last_admin, twice by the service koseki")
          (codes-owned (declaring "koseki" "accounts") (declaring "koseki" "admin"))))))

;;; Extension members (ADR 0014, credential_secret_not_replayable)

(defun codes-extended (code &rest members)
  "The flow source of the Problem CODE with MEMBERS, source text, besides."
  (format nil "~A~{, ~A~}}" (string-right-trim "}" (codes-problem code)) members))

(defparameter *codes-all-of*
  "{allOf: [{$ref: \"#/components/schemas/Problem\"}, {$ref: \"#/components/schemas/reader.Made\"}]}"
  "A base Problem and the fragment's own schema.")

(defun codes-made (&key (schema *codes-all-of*) (shown "$ref: \"#/components/examples/reader.Made\"")
                     (declared (codes-extended "made" "artifact_id: x"))
                     (made "{type: object, properties: {artifact_id: {type: string}}, required: [artifact_id]}"))
  "The outcome of the fragment of reader that declares the code made as DECLARED, and
shows SHOWN in a 409 of SCHEMA, or of none when it is NIL."
  (codes-shown (format nil "~@[schema: ~A, ~]examples: {x: {~A}}" schema shown)
               (format nil "{examples: {reader.Made: {value: ~A}}, schemas: {reader.Made: ~A}}"
                       declared made)))

(define-test a-declared-problem-shows-its-extension-members
  (let ((catalog (compose-problems
                  (codes-catalog)
                  (list (codes-of-service
                         "tidings" "reader"
                         :paths (codes-paths (format nil "schema: ~A, examples: {x: {$ref: \"#/components/examples/reader.Made\"}}" *codes-all-of*) "reader.a")
                         :components (format nil "{examples: {reader.Made: {value: ~A}}, schemas: {reader.Made: {type: object, properties: {artifact_id: {type: string}, b: {type: string}}}}}"
                                             (codes-extended "made" "artifact_id: x" "errors: []" "b: y")))))))
    (is equal '("artifact_id" "b")
        (konbini.lib.http:entry-members (konbini.lib.http:find-catalog-entry catalog "made"))))
  (is equal '(("made" "reader" 409)) (codes-made))
  (is equal '(:bad-problem "reader" "/components/examples/reader.Made" "bad-members")
      (codes-made :declared (codes-extended "made" "artifactId: x"))))

(define-test an-extension-member-has-a-schema-that-judges-it
  (let ((at "/paths/~1b/get/responses/409/content/application~1problem+json/examples/x"))
    (flet ((undescribed (detail &rest arguments)
             (is equal (list :undescribed-problem-member "reader" at detail)
                 (apply #'codes-made arguments) "~S" arguments)))
      (undescribed "Problem" :schema nil)
      (undescribed "artifact_id" :schema "{$ref: \"#/components/schemas/Problem\"}")
      (undescribed "artifact_id" :made "{type: object, properties: {other: {type: string}}}")
      ;; the member without the base Problem
      (undescribed "Problem" :schema "{$ref: \"#/components/schemas/reader.Made\"}")
      ;; an open Problem would satisfy these whatever the member's value
      (undescribed "Problem" :schema "{anyOf: [{$ref: \"#/components/schemas/Problem\"}, {$ref: \"#/components/schemas/reader.Made\"}]}"))
    ;; inline, and through one more reference
    (is equal '(("made" "reader" 409))
        (codes-made :schema "{allOf: [{$ref: \"#/components/schemas/Problem\"}, {properties: {artifact_id: {type: string}}}]}"))
    (is equal '(("made" "reader" 409))
        (codes-made :schema "{$ref: \"#/components/schemas/reader.Made\"}"
                    :made "{allOf: [{$ref: \"#/components/schemas/Problem\"}], properties: {artifact_id: {type: string}}}"))))

(define-test an-example-shows-the-members-its-code-declares
  (let ((at "/paths/~1b/get/responses/409/content/application~1problem+json/examples/x"))
    (flet ((shown (problem)
             (codes-shown (format nil "schema: ~A, examples: {x: {value: ~A}, y: {$ref: \"#/components/examples/reader.Made\"}}" *codes-all-of* problem)
                          (format nil "{examples: {reader.Made: {value: ~A}}, schemas: {reader.Made: {properties: {artifact_id: {type: string}}}}}"
                                  (codes-extended "made" "artifact_id: x")))))
      (is equal (list :problem-member-mismatch "reader" at "artifact_id")
          (shown (codes-problem "made")))
      (is equal (list :problem-member-mismatch "reader" at "more")
          (shown (codes-extended "made" "artifact_id: x" "more: y")))
      ;; a shared code has none
      (is equal (list :problem-member-mismatch "reader" at "artifact_id")
          (shown (codes-extended "conflict" "artifact_id: x")))
      (is equal '(("made" "reader" 409)) (shown (codes-extended "made" "artifact_id: z")))
      (is equal '(("made" "reader" 409)) (shown (codes-problem "conflict"))))))

(defun codes-answer (code &rest members)
  "The findings of an answer 409 whose Problem is CODE with MEMBERS, of an operation
that can answer made, with artifact_id, bare, with none, and conflict."
  (contract-brief
   (response-findings
    (contract-source
     :paths (format nil "{/b: {get: {operationId: b.get, responses: {\"409\": {description: d, content: {application/problem+json: {schema: ~A}}}}}}}" *codes-all-of*)
     :components (format nil "{examples: {reader.Made: {value: ~A}, reader.Bare: {value: ~A}}, schemas: {Problem: {type: object, required: [type]}, reader.Made: {properties: {artifact_id: {type: string}}}}}"
                         (codes-extended "made" "artifact_id: x") (codes-problem "bare")))
    "b.get" 409 "application/problem+json" '()
    (contract-octets
     (format nil "{\"type\":~S,\"status\":409,\"code\":~S~{,~A~}}" (codes-type code) code members)))))

(define-test an-answers-extension-members-are-those-declared
  (flet ((invalid (detail)
           (list (list :invalid-body "/paths/~1b/get/responses/409/content/application~1problem+json"
                       detail))))
    (is equal '() (codes-answer "made" "\"artifact_id\":\"x\""))
    (is equal '() (codes-answer "made" "\"artifact_id\":\"x\"" "\"errors\":[]"))
    (is equal '() (codes-answer "bare"))
    (is equal '() (codes-answer "conflict"))
    (is equal (invalid "artifact_id") (codes-answer "made"))
    (is equal (invalid "more") (codes-answer "made" "\"artifact_id\":\"x\"" "\"more\":1"))
    (is equal (invalid "artifact_id") (codes-answer "bare" "\"artifact_id\":\"x\""))
    (is equal (invalid "artifact_id") (codes-answer "conflict" "\"artifact_id\":\"x\""))
    ;; the value is the schema's to judge
    (is equal (invalid "/components/schemas/reader.Made/properties/artifact_id/type")
        (codes-answer "made" "\"artifact_id\":7"))))
