(in-package #:konbini.lib.openapi.tests)

;;;; The comparison of the routes with the documented operations.

;;; Helpers

(defun compare-rows (triples)
  "TRIPLES as lists of method, template and identifier."
  (mapcar (lambda (triple)
            (list (triple-method triple) (triple-template triple)
                  (triple-operation-id triple)))
          triples))

(defun compare-triples (rows)
  (mapcar (lambda (row) (apply #'make-route-triple row)) rows))

(defun compare-outcome (routes operations)
  "T, or (REASON . ROW) of the COMPARISON-FAILED that COMPARE-ROUTES signals
for the rows ROUTES and OPERATIONS."
  (handler-case (compare-routes (compare-triples routes) (compare-triples operations))
    (comparison-failed (condition)
      (cons (comparison-failed-reason condition)
            (first (compare-rows (list (comparison-failed-triple condition))))))))

(defun compare-table (bindings operations)
  "The route table of OPERATIONS, an alist from a capability to a list of
\(METHOD TEMPLATE OPERATION-ID), mounted by BINDINGS."
  (konbini.lib.http:compose-route-table
   (konbini.lib.http:validate-mounts bindings)
   (mapcar (lambda (entry)
             (cons (car entry)
                   (konbini.lib.http:read-route-manifest
                    (list :operations
                          (mapcar (lambda (operation)
                                    (destructuring-bind (method template id) operation
                                      (list :method method :template template
                                            :operation-id id :kind :normal
                                            :policy '(:authentication) :contract "c"
                                            :handler-factory (constantly nil))))
                                  (cdr entry))))))
           operations)))

(defun compare-document (&rest lines)
  (read-source (format nil "~{~A~%~}" lines)))

;;; PLACE-KEY

(define-test a-place-key-erases-the-names-of-whole-segment-parameters-only
  (dolist (row '(("/api/v1/archives/bookmarks/{bookmark_id}" "/api/v1/archives/bookmarks/{}")
     ("/openapi.json" "/openapi.json")
     ("/health" "/health")
     ("/health/ready" "/health/ready")
     ("/a/{x}/b/{y_z}" "/a/{}/b/{}")
     ("/a{b}" "/a{b}")
     ("/{a}b" "/{a}b")
     ("/{a/b}" "/{a/b}")
     ("/" "/")
     ("/a/" "/a/")))
    (destructuring-bind (path key) row
      (is string= key (konbini.lib.openapi::place-key path))))
  (false (string= (konbini.lib.openapi::place-key "/a/x")
                  (konbini.lib.openapi::place-key "/a/{x}")))
  (fail (konbini.lib.openapi::place-key :a) type-error))

;;; The method names

(define-test each-route-method-is-paired-with-its-own-name-in-lower-case
  (is equal (mapcar (lambda (method) (cons method (string-downcase (symbol-name method))))
                    konbini.lib.http:+route-methods+)
      konbini.lib.openapi::*method-names*))

;;; MAKE-ROUTE-TRIPLE

(define-test a-route-triple-holds-the-method-in-lower-case-and-the-path-as-given
  (dolist (method '(:get :head :post :put :patch :delete))
    (let ((name (string-downcase method)))
      (dolist (given (list method name (string-upcase name) (string-capitalize name)))
        (is equal (list (list name "/openapi.json" "Op.A"))
            (compare-rows (list (make-route-triple given "/openapi.json" "Op.A")))))))
  (dolist (path '("/api/v1/archives/bookmarks/{bookmark_id}" "/health/ready" "/" "/A//{}x/"))
    (is string= path (triple-template (make-route-triple :get path "a"))))
  (true (route-triple? (make-route-triple :get "/a" "a")))
  (false (route-triple? "a")))

(define-test a-route-triple-is-a-copy-of-its-strings
  (let* ((path (copy-seq "/a"))
         (id (copy-seq "id"))
         (triple (make-route-triple :get path id)))
    (setf (char path 1) #\z (char id 0) #\z)
    (is string= "/a" (triple-template triple))
    (is string= "id" (triple-operation-id triple))))

(define-test a-route-triple-refuses-what-is-not-a-method-path-or-identifier
  (fail (make-route-triple :options "/a" "a") type-error)
  (fail (make-route-triple "trace" "/a" "a") type-error)
  (fail (make-route-triple 'get "/a" "a") type-error)
  (fail (make-route-triple "" "/a" "a") type-error)
  (fail (make-route-triple 1 "/a" "a") type-error)
  (fail (make-route-triple :get "a" "a") type-error)
  (fail (make-route-triple :get "" "a") type-error)
  (fail (make-route-triple :get :a "a") type-error)
  (fail (make-route-triple :get "/a" "") type-error)
  (fail (make-route-triple :get "/a" nil) type-error)
  (fail (make-route-triple :get "/a" :a) type-error))

;;; TABLE-TRIPLES

(define-test a-table-gives-a-triple-for-each-declared-operation-in-its-order
  (let ((table (compare-table
                '((:reader . "/api/v1/reader") (:archives . "/api/v1/archives"))
                '((:reader (:get "/articles" "reader.list")
                           (:head "/articles" "reader.head"))
                  (:archives (:post "/bookmarks" "archives.make")
                             (:get "/bookmarks" "archives.list")
                             (:get "/bookmarks/{bookmark_id}" "archives.get"))))))
    (is equal
        '(("get" "/api/v1/archives/bookmarks" "archives.list")
          ("post" "/api/v1/archives/bookmarks" "archives.make")
          ("get" "/api/v1/archives/bookmarks/{bookmark_id}" "archives.get")
          ("get" "/api/v1/reader/articles" "reader.list")
          ("head" "/api/v1/reader/articles" "reader.head"))
        (compare-rows (table-triples table))))
  (is equal '() (table-triples (compare-table '() '())))
  (fail (table-triples '()) type-error))

;;; DOCUMENT-TRIPLES

(define-test a-document-gives-a-triple-for-each-operation-under-paths-in-its-order
  (is equal
      '(("delete" "/openapi.json" "d") ("get" "/openapi.json" "g")
        ("head" "/api/v1/a/{x}" "h") ("post" "/api/v1/a/{x}" "p")
        ("put" "/api/v1/a/{x}" "u") ("patch" "/api/v1/a/{x}" "c")
        ("get" "/health" "z"))
      (compare-rows
       (document-triples
        (compare-document
         "components:"
         "  pathItems:"
         "    A: {get: {operationId: component}}"
         "  callbacks:"
         "    B: {'{$url}': {get: {operationId: callback}}}"
         "paths:"
         "  /openapi.json:"
         "    delete: {operationId: d}"
         "    get: {operationId: g}"
         "  '/api/v1/a/{x}':"
         "    parameters: [{name: x, in: path}]"
         "    summary: s"
         "    description: d"
         "    servers: [{url: /}]"
         "    x-note: {operationId: no}"
         "    options: {operationId: no-options}"
         "    trace: {operationId: no-trace}"
         "    GET: {operationId: no-case}"
         "    head: {operationId: h}"
         "    post:"
         "      operationId: p"
         "      callbacks: {c: {'{$url}': {get: {operationId: inner}}}}"
         "    put: {operationId: u}"
         "    patch: {operationId: c}"
         "  /health:"
         "    get: {operationId: z}")))))

(define-test a-document-with-no-paths-has-no-triples
  (is equal '() (document-triples (compare-document "openapi: 3.1.2")))
  (is equal '() (document-triples (compare-document "paths: {}"))))

(define-test a-documented-operation-with-no-identifier-is-a-missing-route
  (dolist (operation '("{}" "{operationId: 1}" "{operationId: null}" "{operationId: ''}"))
    (let ((condition
            (handler-case
                (progn (document-triples
                        (compare-document
                         (format nil "paths: {/a: {get: ~A}}" operation)))
                       nil)
              (comparison-failed (condition) condition))))
      (true condition)
      (when condition
        (is eq :documented-route-missing (comparison-failed-reason condition))
        (is eq nil (comparison-failed-triple condition))))))

(define-test a-document-of-another-shape-is-a-type-error
  (fail (document-triples (compare-document "paths: {a: {get: {operationId: x}}}"))
        type-error)
  (fail (document-triples (compare-document "paths: {a: {}}")) type-error)
  (fail (document-triples (compare-document "paths: {'': {}}")) type-error)
  (fail (document-triples (compare-document "paths: []")) type-error)
  (fail (document-triples (compare-document "paths: {/a: 1}")) type-error)
  (fail (document-triples (compare-document "paths: {/a: {get: 1}}")) type-error)
  (fail (document-triples '()) type-error))

;;; COMPARE-ROUTES

(defparameter *compare-base*
  '(("get" "/api/v1/archives/bookmarks/{bookmark_id}" "a.get")
    ("post" "/api/v1/archives/bookmarks" "a.make")
    ("get" "/openapi.json" "operational.openapi")
    ("get" "/health" "operational.health")))

(define-test equal-sets-compare-in-any-order
  (is eq t (compare-outcome '() '()))
  (is eq t (compare-outcome *compare-base* *compare-base*))
  (is eq t (compare-outcome *compare-base* (reverse *compare-base*))))

;; ADR 0008 AC 7, the three cases.
(define-test a-route-without-an-operation-is-an-undocumented-route
  (is equal (cons :undocumented-route (first *compare-base*))
      (compare-outcome *compare-base* (rest *compare-base*)))
  (is equal '(:undocumented-route "get" "/a" "a")
      (compare-outcome '(("get" "/a" "a")) '())))

(define-test an-operation-without-a-route-is-a-documented-route-missing
  (is equal (cons :documented-route-missing (first *compare-base*))
      (compare-outcome (rest *compare-base*) *compare-base*))
  (is equal '(:documented-route-missing "get" "/a" "a")
      (compare-outcome '() '(("get" "/a" "a")))))

(define-test only-the-operation-identifier-changed-is-a-contract-mismatch
  (is equal '(:operation-contract-mismatch "get" "/openapi.json" "one")
      (compare-outcome '(("get" "/openapi.json" "one"))
                       '(("get" "/openapi.json" "two"))))
  (is equal '(:operation-contract-mismatch "get" "/a" "a.Get")
      (compare-outcome '(("get" "/a" "a.Get")) '(("get" "/a" "a.get")))))

(define-test one-place-with-other-parameter-names-is-a-contract-mismatch
  (is equal '(:operation-contract-mismatch "get" "/api/v1/a/{x}" "i")
      (compare-outcome '(("get" "/api/v1/a/{x}" "i")) '(("get" "/api/v1/a/{y}" "i")))))

(define-test a-literal-and-a-parameter-are-two-places
  (is equal '(:undocumented-route "get" "/a/x" "i")
      (compare-outcome '(("get" "/a/x" "i")) '(("get" "/a/{x}" "i")))))

(define-test only-the-method-differs-gives-the-undocumented-route-first
  (is equal '(:undocumented-route "put" "/a" "i")
      (compare-outcome '(("put" "/a" "i")) '(("patch" "/a" "i")))))

(define-test the-reasons-come-in-their-order-and-then-the-lists-order
  (is equal '(:operation-contract-mismatch "get" "/m" "m1")
      (compare-outcome '(("get" "/u" "u") ("get" "/m" "m1") ("get" "/n" "n1"))
                       '(("get" "/d" "d") ("get" "/n" "n2") ("get" "/m" "m2"))))
  (is equal '(:undocumented-route "get" "/u" "u")
      (compare-outcome '(("get" "/s" "s") ("get" "/u" "u") ("get" "/v" "v"))
                       '(("get" "/d" "d") ("get" "/s" "s"))))
  (is equal '(:documented-route-missing "get" "/d" "d")
      (compare-outcome '(("get" "/s" "s"))
                       '(("get" "/d" "d") ("get" "/e" "e") ("get" "/s" "s")))))

(define-test a-place-twice-in-one-list-is-a-contract-mismatch
  (is equal '(:operation-contract-mismatch "get" "/a" "i")
      (compare-outcome '(("get" "/a" "i") ("get" "/a" "i")) '(("get" "/a" "i"))))
  (is equal '(:operation-contract-mismatch "get" "/a/{x}" "i")
      (compare-outcome '(("get" "/a/{x}" "i") ("get" "/a/{y}" "j")) '()))
  (is equal '(:operation-contract-mismatch "get" "/a" "route")
      (compare-outcome '(("get" "/a" "route")) '(("get" "/a" "route") ("get" "/a" "route")))
      "the triple is the route's")
  (is equal '(:operation-contract-mismatch "get" "/a" "route")
      (compare-outcome '(("get" "/a" "route")) '(("get" "/a" "route") ("get" "/a" "other")))
      "a later operation of the place is not passed over")
  (is equal '(:operation-contract-mismatch "get" "/a" "route")
      (compare-outcome '(("get" "/a" "route")) '(("get" "/a" "other") ("get" "/a" "route")))
      "nor an earlier one, and the triple is still the route's")
  (is equal '(:operation-contract-mismatch "get" "/d" "d")
      (compare-outcome '(("get" "/u" "u")) '(("get" "/d" "d") ("get" "/d" "d")))
      "with no route of the place, before the other reasons"))

(define-test one-path-with-two-methods-is-two-places
  (is eq t (compare-outcome '(("get" "/a" "g") ("put" "/a" "p"))
                            '(("put" "/a" "p") ("get" "/a" "g")))))

(define-test compare-routes-takes-two-proper-lists-of-triples-only
  (let ((triple (make-route-triple :get "/a" "a"))
        (circle (list (make-route-triple :get "/a" "a")))
        (longer (compare-triples '(("get" "/a" "a") ("get" "/b" "b") ("get" "/c" "c")))))
    (setf (cdr circle) circle)
    (setf (cdr (last longer)) (rest longer))
    (dolist (bad (list :x (vector triple) (cons triple triple) (list* triple triple triple)
                       (list "a") (list triple "a") (list triple triple "a")
                       circle longer))
      ;; The datum is the whole argument: it is refused before it is walked.
      ;; TRUE, not IS: a failure must not print a circular list.
      (true (eq bad (handler-case (compare-routes bad '())
                      (type-error (condition) (type-error-datum condition)))))
      (true (eq bad (handler-case (compare-routes '() bad)
                      (type-error (condition) (type-error-datum condition))))))))

(define-test the-report-of-a-failed-comparison-names-the-reason-and-the-triple
  (flet ((report (routes operations)
           (handler-case (compare-routes (compare-triples routes)
                                         (compare-triples operations))
             (comparison-failed (condition) (princ-to-string condition)))))
    (is string= "The routes and the document disagree (undocumented-route): GET /api/v1/A a.B."
        (report '(("get" "/api/v1/A" "a.B")) '()))
    (is string= "The routes and the document disagree (documented-route-missing): PUT /openapi.json o."
        (report '() '(("put" "/openapi.json" "o"))))
    (is string= "The routes and the document disagree (operation-contract-mismatch): GET /a r."
        (report '(("get" "/a" "r")) '(("get" "/a" "o"))))))

(defun compare-gen-case (random)
  "A list of rows of distinct places, and the same rows in a drawn order."
  (let* ((rows (compare-gen-rows random (draw-below random 9)))
         (keyed (mapcar (lambda (row) (cons (draw-below random 1000000) row)) rows)))
    (list rows (mapcar #'cdr (sort keyed #'< :key #'car)))))

(defun compare-gen-rows (random count)
  (if (zerop count)
      '()
      (cons (list (draw-choice random #("get" "post" "delete"))
                  (format nil "/p~D~A" count (draw-choice random #("" "/{id}" "/x")))
                  (format nil "op~D" (draw-below random 3)))
            (compare-gen-rows random (1- count)))))

(define-test the-order-of-the-two-lists-does-not-matter
  (true (check-property
         "two orders of one set compare equal"
         #'compare-gen-case
         (lambda (lists)
           (eq t (compare-outcome (first lists) (second lists))))
         :cases 300)))

;; Unequal sets, every fault of one reason: the reason answered is that one,
;; whatever the order of either list.

(defun compare-gen-unequal (random)
  "(REASON ROUTES OPERATIONS): distinct places in two drawn orders, one or more
of which differ in the way of REASON."
  (let* ((rows (compare-gen-rows random (+ 2 (draw-below random 7))))
         (reason (draw-choice random #(:undocumented-route :documented-route-missing
                                       :operation-contract-mismatch)))
         (changed (1+ (draw-below random (1- (length rows)))))
         (short (nthcdr changed rows))
         (other (append (mapcar (lambda (row) (list (first row) (second row) "other"))
                                (subseq rows 0 changed))
                        short)))
    (flet ((drawn (list)
             (mapcar #'cdr (sort (mapcar (lambda (row) (cons (draw-below random 1000000) row)) list)
                                 #'< :key #'car))))
      (ecase reason
        (:undocumented-route (list reason (drawn rows) (drawn short)))
        (:documented-route-missing (list reason (drawn short) (drawn rows)))
        (:operation-contract-mismatch (list reason (drawn rows) (drawn other)))))))

(define-test unequal-sets-give-their-reason-in-any-order
  (true (check-property
         "two orders of unequal sets give one reason"
         #'compare-gen-unequal
         (lambda (case)
           (destructuring-bind (reason routes operations) case
             (let ((outcome (compare-outcome routes operations)))
               (and (consp outcome) (eq reason (car outcome))))))
         :cases 300)))

;;; The four together

(define-test a-table-and-its-document-compare-equal
  (let ((table (compare-table '((:archives . "/api/v1/archives"))
                              '((:archives (:get "/bookmarks/{bookmark_id}" "archives.get")))))
        (document (compare-document
                   "paths:"
                   "  '/api/v1/archives/bookmarks/{bookmark_id}':"
                   "    get: {operationId: archives.get}"
                   "  /openapi.json:"
                   "    get: {operationId: operational.openapi}")))
    (is eq t (compare-routes
              (append (table-triples table)
                      (list (make-route-triple :get "/openapi.json" "operational.openapi")))
              (document-triples document)))))
