(in-package #:konbini.app.tests)

;;;; Helpers of this file are prefixed COL-.
;;;;
;;;; Pagination, conditional requests and creation (Phase 2, WP15; ADR 0003,
;;;; "Cursor pagination", "Validators" and "Successful statuses"), through
;;;; the application: a keyset collection of a fixture, with the fixture
;;;; authenticator, and the helpers of konbini.lib.http used as a provider
;;;; uses them.

(defvar *col-items* '()
  "The collection: (CREATED . ID), CREATED an integer and ID a string. Set,
not bound: the handlers run on any thread.")

(defvar *col-clock* 1800000000000
  "What the application's wall clock answers, in milliseconds.")

(alexandria:define-constant +col-subject-a+ "00000000-0000-7000-8000-00000000000a"
  :test #'string=)
(alexandria:define-constant +col-subject-b+ "00000000-0000-7000-8000-00000000000b"
  :test #'string=)

(defvar *col-context-key* nil
  "The cursor key the factory of /items was given. Set, not bound.")

(defun col-item< (left right)
  "The stable sort: by creation, and by identifier among equals."
  (or (< (first left) (first right))
      (and (= (first left) (first right))
           (string< (rest left) (rest right)))))

(defun col-after (items position)
  "ITEMS in order, after the item at POSITION, a (CREATED ID) list, or all."
  (let ((sorted (sort (copy-list items) #'col-item<)))
    (if position
        (destructuring-bind (created id) position
          (remove-if-not (lambda (item) (col-item< (cons created id) item)) sorted))
        sorted)))

(defun col-wire (item)
  (konbini.lib.json:json-object "created" (first item) "id" (rest item)))

(defun col-list-stages (context)
  "GET /items: its manifest declares limit, cursor and prefix, a filter."
  (setf *col-context-key* (getf context :cursor-key))
  (let ((key (getf context :cursor-key))
        (clock (getf context :wall-clock)))
    (flet ((scope (subject prefix)
             (konbini.lib.http:make-cursor-scope
              :subject subject :capability "col" :operation "col.list"
              :filters (and prefix (list (cons "prefix" prefix)))
              :sort "created,id")))
      (konbini.lib.http:make-operation-stages
       :validate
       (lambda (request-context request body)
         (declare (ignore body))
         (let* ((query (getf request :query))
                (prefix (cdr (assoc "prefix" query :test #'string=)))
                (scope (scope (context-subject-id request-context) prefix)))
           (multiple-value-bind (kind page)
               (konbini.lib.http:read-page-request
                query key scope :now (funcall clock))
             (if (eq kind :refuse)
                 (values :refuse page)
                 (values :pass (list scope prefix page))))))
       :handler
       (lambda (request-context request input)
         (declare (ignore request-context request))
         (destructuring-bind (scope prefix page) input
           (let* ((limit (konbini.lib.http:page-request-limit page))
                  (matching (remove-if-not (lambda (item)
                                             (alexandria:starts-with-subseq (or prefix "")
                                                                            (rest item)))
                                           *col-items*))
                  (rest (col-after matching (konbini.lib.http:page-request-after page)))
                  (shown (subseq rest 0 (min limit (length rest))))
                  (more? (> (length rest) limit))
                  (last (car (last shown))))
             (list 200 '()
                   (konbini.lib.http:collection-envelope
                    (mapcar #'col-wire shown) limit
                    (and more?
                         (konbini.lib.http:encode-cursor
                          key scope (list (first last) (rest last))
                          :now (funcall clock))))))))))))

(defun col-tag (item)
  (konbini.lib.http:make-entity-tag "col" (rest item) (first item)))

(defun col-find (request)
  (let ((id (cdr (assoc "id" (getf request :path-parameters) :test #'string=))))
    (find id *col-items* :key #'rest :test #'string=)))

(defun col-handler-stages (handler)
  (konbini.lib.http:make-operation-stages
   :handler (lambda (context request input)
              (declare (ignore context input))
              (funcall handler request))))

(defun col-operation (id method template factory &key (kind :normal) query)
  (list :method method :template template
        :operation-id (concatenate 'string "col." id)
        :kind kind :policy '(:authentication) :contract "col.contract"
        :request (list :authentication :required :query query)
        :handler-factory (lambda (service context)
                           (declare (ignore service))
                           (funcall factory context))))

(defun col-operations ()
  (list
   (col-operation "list" :get "/items" #'col-list-stages
                  :query '("limit" "cursor" "prefix"))
   (col-operation
    "create" :post "/items"
    (lambda (context)
      (let ((url-builder (getf context :url-builder)))
        (col-handler-stages
         (lambda (request)
           (declare (ignore request))
           (let ((item (cons 1 "new-item")))
             (konbini.lib.http:created-response
              url-builder (format nil "/items/~A" (rest item)) (col-wire item)
              :entity-tag (col-tag item))))))))
   (col-operation
    "get" :get "/items/{id}"
    (lambda (context)
      (declare (ignore context))
      (col-handler-stages
       (lambda (request)
         (let ((item (col-find request)))
           (konbini.lib.http:retrieval-response
            (getf request :headers) (col-tag item)
            (list :cache-control "private, no-store") (col-wire item)))))))
   (col-operation
    "delete" :delete "/items/{id}"
    (lambda (context)
      (declare (ignore context))
      (col-handler-stages
       (lambda (request)
         (setf *col-items* (remove (col-find request) *col-items*))
         (konbini.lib.http:no-content-response)))))))

(defun col-profile ()
  (make-profile
   :id :col
   :services (list (make-service-spec
                    :id :col :required? t :default-enabled? t
                    :constructor (lambda (&rest arguments &key &allow-other-keys)
                                   (apply #'dp-make-service arguments))
                    :capabilities (list (make-test-capability
                                         :id :col :default-mount "/api/v1/col"
                                         :manifest (lambda ()
                                                     (list :operations (col-operations)))))))))

(defmacro col-with ((application) &body body)
  "Run BODY with APPLICATION of COL started over a listener that binds nothing,
the collection holding five items, two of them of one creation time."
  `(let* ((profile (col-profile))
          (,application (make-application
                         profile (st-assemble-profile-configuration
                                  profile
                                  :reader (lambda ()
                                            (mapcar (lambda (pair)
                                                      (cons (konbini.lib.config:environment-name
                                                             (car pair))
                                                            (cdr pair)))
                                                    (st-allowing-insecure '()))))
                         :listen-function (dp-null-listen-function)
                         :wall-clock (lambda () *col-clock*)
                         :authenticator #'st-authenticate)))
     (setf *col-items* (list (cons 30 "e") (cons 10 "a") (cons 20 "c") (cons 20 "b")
                             (cons 40 "f"))
           *col-clock* 1800000000000)
     (unwind-protect
          (progn (is eq :running (start-application! ,application))
                 ,@body)
       (stop-application! ,application))))

(defun col-request (application method target &key (subject +col-subject-a+) headers)
  (handle-request! application method target
                   :headers (cons (cons "authorization" (st-bearer subject)) headers)
                   :peer-address "127.0.0.1"))

(defun col-page (application target &rest keys)
  "Two values: the identifiers of the page of TARGET, and its next_cursor, a
string or :NULL."
  (let* ((response (apply #'col-request application :get target keys))
         (body (konbini.lib.json:parse-json
                (sb-ext:string-to-octets (third response) :external-format :utf-8))))
    (is = 200 (first response) "~A" (third response))
    (values (map 'list (lambda (item) (values (konbini.lib.json:json-object-get item "id")))
                 (konbini.lib.json:json-object-get body "items"))
            (values (konbini.lib.json:json-object-get
                     (konbini.lib.json:json-object-get body "page") "next_cursor")))))

(defun col-next (application cursor &key (extra ""))
  (col-page application (format nil "/api/v1/col/items?limit=2&cursor=~A~A" cursor extra)))

(defun col-refusal (response)
  "(STATUS CODE) of the Problem RESPONSE."
  (list (first response) (bd-member (third response) "code")))

(define-test collection-a-cursor-of-another-subject-is-422-invalid-cursor
  ;; The starting test of WP15.
  (col-with (application)
    (multiple-value-bind (ids cursor) (col-page application "/api/v1/col/items?limit=2")
      (is equal '("a" "b") ids)
      (let ((response (col-request application :get
                                   (format nil "/api/v1/col/items?limit=2&cursor=~A" cursor)
                                   :subject +col-subject-b+)))
        (is equal '(422 "invalid_cursor") (col-refusal response))
        ;; nothing decoded: no position, no subject, no cursor, no errors
        (let ((body (konbini.lib.json:parse-json
                     (sb-ext:string-to-octets (third response) :external-format :utf-8))))
          (is equal '("code" "detail" "instance" "request_id" "status" "title" "type")
              (sort (mapcar #'car (konbini.lib.json:json-object-members body)) #'string<))
          (is equal "The cursor is not valid."
              (konbini.lib.json:json-object-get body "detail")))
        (false (search +col-subject-a+ (third response)))
        (false (search cursor (third response)))))))

(define-test collection-pages-walk-the-keyset-to-its-end
  (col-with (application)
    (multiple-value-bind (ids cursor) (col-page application "/api/v1/col/items?limit=2")
      (is equal '("a" "b") ids)
      ;; the tie-breaker: b and c were created together
      (multiple-value-bind (ids cursor) (col-next application cursor)
        (is equal '("c" "e") ids)
        (multiple-value-bind (ids cursor) (col-next application cursor)
          (is equal '("f") ids)
          (is eq :null cursor))))))

(define-test collection-a-full-last-page-ends-and-an-empty-collection-is-an-empty-array
  (col-with (application)
    (multiple-value-bind (ids cursor) (col-page application "/api/v1/col/items?limit=5")
      (is = 5 (length ids))
      (is eq :null cursor))
    (let ((response (col-request application :get "/api/v1/col/items?prefix=zz")))
      (is equal "{\"items\":[],\"page\":{\"limit\":50,\"next_cursor\":null}}" (third response)))))

(define-test collection-an-insert-before-the-position-duplicates-nothing
  (col-with (application)
    (multiple-value-bind (ids cursor) (col-page application "/api/v1/col/items?limit=2")
      (is equal '("a" "b") ids)
      (push (cons 5 "before") *col-items*)
      (is equal '("c" "e") (col-next application cursor)))))

(define-test collection-a-delete-before-the-position-skips-nothing
  (col-with (application)
    (multiple-value-bind (ids cursor) (col-page application "/api/v1/col/items?limit=2")
      (is equal '("a" "b") ids)
      (setf *col-items* (remove "a" *col-items* :key #'rest :test #'string=))
      (is equal '("c" "e") (col-next application cursor)))))

(define-test collection-inserts-at-and-after-the-position-are-seen-in-order
  (col-with (application)
    (multiple-value-bind (ids cursor) (col-page application "/api/v1/col/items?limit=2")
      (is equal '("a" "b") ids)
      ;; tied with the position, after it, and the item at it gone
      (setf *col-items* (list* (cons 20 "bb") (cons 35 "later")
                               (remove "b" *col-items* :key #'rest :test #'string=)))
      (multiple-value-bind (ids cursor) (col-next application cursor)
        (is equal '("bb" "c") ids)
        (multiple-value-bind (ids cursor) (col-next application cursor)
          (is equal '("e" "later") ids)
          (is equal '("f") (col-next application cursor)))))))

(define-test collection-a-cursor-holds-for-its-filters-and-expires-after-a-day
  (col-with (application)
    (multiple-value-bind (ids cursor) (col-page application "/api/v1/col/items?limit=2")
      (declare (ignore ids))
      (flet ((ask (extra)
               (col-refusal (col-request application :get
                                         (format nil "/api/v1/col/items?cursor=~A~A" cursor extra)))))
        (is equal '(422 "invalid_cursor") (ask "&prefix=a"))
        ;; limit is not part of what a cursor is scoped to
        (is = 200 (first (ask "&limit=3")))
        (incf *col-clock* (1- 86400000))
        (is = 200 (first (ask "")))
        (incf *col-clock*)
        (is equal '(422 "invalid_cursor") (ask ""))))))

(define-test collection-a-bad-limit-is-422-validation-error
  (col-with (application)
    (dolist (query '("limit=0" "limit=101" "limit=-1" "limit=abc" "limit=1&limit=2"))
      (is equal '(422 "validation_error")
          (col-refusal (col-request application :get
                                    (concatenate 'string "/api/v1/col/items?" query)))))
    (is equal '(422 "invalid_cursor")
        (col-refusal (col-request application :get "/api/v1/col/items?cursor=")))))

(define-test collection-each-start-makes-its-own-cursor-key
  (let ((cursor nil))
    (col-with (application)
      (setf cursor (nth-value 1 (col-page application "/api/v1/col/items?limit=2"))))
    (col-with (application)
      (is equal '(422 "invalid_cursor")
          (col-refusal (col-request application :get
                                    (format nil "/api/v1/col/items?cursor=~A" cursor)))))))

(define-test collection-a-conditional-get-is-304-with-the-tag-and-no-body
  (col-with (application)
    (let* ((response (col-request application :get "/api/v1/col/items/a"))
           (tag (dp-header response :etag)))
      (is = 200 (first response))
      (true (and tag (char= #\" (char tag 0))))
      (let ((matched (col-request application :get "/api/v1/col/items/a"
                                  :headers (list (cons "if-none-match" tag)))))
        (is = 304 (first matched))
        (is equal tag (dp-header matched :etag))
        (is equal "private, no-store" (dp-header matched :cache-control))
        (is eq nil (dp-header matched :content-type))
        (true (member (third matched) '(nil "") :test #'equal)))
      (is = 200 (first (col-request application :get "/api/v1/col/items/a"
                                    :headers '(("if-none-match" . "\"other\""))))))))

(define-test collection-creation-is-201-with-a-location-that-ignores-the-host
  (col-with (application)
    (let ((response (col-request application :post "/api/v1/col/items"
                                 :headers '(("host" . "evil.example")
                                            ("x-forwarded-host" . "evil.example")))))
      (is = 201 (first response))
      (is equal "/api/v1/col/items/new-item" (dp-header response :location))
      (true (dp-header response :etag))
      (is equal "{\"created\":1,\"id\":\"new-item\"}" (third response)))))

(define-test collection-a-deletion-is-an-empty-204
  (col-with (application)
    (let ((response (col-request application :delete "/api/v1/col/items/a")))
      (is = 204 (first response))
      (is eq nil (dp-header response :content-type))
      (true (member (third response) '(nil "") :test #'equal)))))

(define-test collection-an-unknown-parameter-is-422-validation-error
  (col-with (application)
    (let ((response (col-request application :get "/api/v1/col/items?limt=2")))
      (is equal '(422 "validation_error") (col-refusal response))
      (true (search "\"parameter\":\"limt\"" (third response))))
    (is equal '(422 "validation_error")
        (col-refusal (col-request application :get "/api/v1/col/items?=1")))))

;;; The cursor key of a start

(defun col-draws (second-draw)
  "A random source: its first draw is all ones, its second what SECOND-DRAW, a
function of the count, answers, and any later one of COUNT octets has the number
of the draw."
  (let ((draws 0))
    (lambda (count)
      (incf draws)
      (case draws
        (2 (funcall second-draw count))
        (t (make-array count :element-type '(unsigned-byte 8) :initial-element draws))))))

(defun col-application (random-octets)
  (let ((profile (col-profile)))
    (make-application
     profile (st-assemble-profile-configuration
              profile
              :reader (lambda ()
                        (mapcar (lambda (pair)
                                  (cons (konbini.lib.config:environment-name (car pair))
                                        (cdr pair)))
                                (st-allowing-insecure '()))))
     :listen-function (dp-null-listen-function)
     :random-octets random-octets
     :authenticator #'st-authenticate)))

(define-test collection-the-cursor-key-is-the-second-draw
  (let* ((expected (make-array 32 :element-type '(unsigned-byte 8)))
         (application (col-application
                       (col-draws (lambda (count)
                                    (dotimes (index count)
                                      (setf (aref expected index) (+ 100 index)))
                                    (copy-seq expected))))))
    (setf *col-context-key* nil)
    (unwind-protect
         (progn
           (is eq :running (start-application! application))
           (let ((scope (konbini.lib.http:make-cursor-scope
                         :subject "s" :capability "c" :operation "o" :filters '() :sort "s")))
             (is equal '(1)
                 (konbini.lib.http:decode-cursor
                  (konbini.lib.http:make-cursor-key expected) scope
                  (konbini.lib.http:encode-cursor *col-context-key* scope '(1) :now 1)
                  :now 1 :max-age 1))))
      (stop-application! application))))

(define-test collection-a-start-without-a-good-key-fails
  (dolist (second-draw
           (list (lambda (count) (declare (ignore count)) (error 'fk-error))
                 (lambda (count)
                   (make-array (1- count) :element-type '(unsigned-byte 8) :initial-element 0))
                 (lambda (count) (declare (ignore count)) nil)))
    (let ((application (col-application (col-draws second-draw))))
      (is eq :stopped (start-application! application))
      (is equal '(("application" . "random_source_unavailable"))
          (final-report-failures (application-final-report application)))
      (stop-application! application))))

;;; The cursor key as a secret reference (WP4, decision 10)

(alexandria:define-constant +col-key-one+
  "000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f"
  :test #'string=)
;; It differs from the first in the last digit only.
(alexandria:define-constant +col-key-two+
  "000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1e"
  :test #'string=)

(defun col-keyed-configuration (profile secret)
  "The configuration of PROFILE with the cursor key read from the variable
COL_CURSOR_KEY, holding SECRET."
  (let ((entries (list (format nil "COL_CURSOR_KEY=~A" secret)
                       "KONBINI_APPLICATION_CURSOR_KEY_REF=env:COL_CURSOR_KEY"
                       "KONBINI_APPLICATION_PUBLIC_ORIGIN=https://konbini.example"
                       "KONBINI_APPLICATION_TRANSPORT_ALLOW_INSECURE=true")))
    (assemble-profile-configuration
     profile
     :reader (make-environment-reader (lambda () entries))
     :resolver (make-secret-resolver (lambda () entries)))))

(defun col-call-with-keyed (secret function)
  "Call FUNCTION with a fresh start of COL whose cursor key is SECRET."
  (let* ((profile (col-profile))
         (application (make-application
                       profile (col-keyed-configuration profile secret)
                       :listen-function (dp-null-listen-function)
                       :wall-clock (lambda () *col-clock*)
                       :authenticator #'st-authenticate)))
    (setf *col-items* (list (cons 10 "a") (cons 20 "b") (cons 30 "c"))
          *col-clock* 1800000000000)
    (unwind-protect (progn (is eq :running (start-application! application))
                           (funcall function application))
      (stop-application! application))))

(defun col-first-cursor (secret)
  (col-call-with-keyed secret (lambda (application)
                                (nth-value 1 (col-page application
                                                       "/api/v1/col/items?limit=2")))))

(defun col-answer-to (secret cursor)
  "What a fresh start under SECRET answers to CURSOR: (STATUS BODY)."
  (col-call-with-keyed secret
                       (lambda (application)
                         (col-request application :get
                                      (format nil "/api/v1/col/items?limit=2&cursor=~A" cursor)))))

(define-test collection-a-cursor-outlives-a-start-that-has-the-same-key
  (let* ((cursor (col-first-cursor +col-key-one+))
         (response (col-answer-to +col-key-one+ cursor)))
    (is = 200 (first response) "~A" (third response))
    (true (search "\"c\"" (third response)))))

(define-test collection-a-start-with-another-key-refuses-the-cursor
  (let* ((cursor (col-first-cursor +col-key-one+))
         (response (col-answer-to +col-key-two+ cursor)))
    (is equal '(422 "invalid_cursor") (col-refusal response))))
