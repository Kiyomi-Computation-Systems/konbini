(in-package #:konbini.service.fake-akaibu.tests)

;;;; The operations of archives, run through the library's stages; every
;;;; handled answer is held to the composed document.

(defmacro with-client ((client &rest options) &body body)
  (let ((directory (gensym "DIRECTORY"))
        (service (gensym "SERVICE")))
    `(with-temporary-directory (,directory)
       (with-started-service (,service (migrated-database ,directory))
         (let ((,client (make-test-client ,service ,@options)))
           ,@body)))))

(defun create! (client title &optional note)
  "Create an item and answer (values STATUS HEADERS VALUE)."
  (request! client :post "/items"
            :body (write-json (konbini.lib.json:json-object-from-alist
                               (append (list (cons "title" title))
                                       (and note (list (cons "note" note))))))))

(defun created-id (client title)
  (json-object-get (nth-value 2 (create! client title)) "id"))

(defun titles (page)
  (map 'list (lambda (item) (json-object-get item "title")) (json-object-get page "items")))

(defun cursor-of (page)
  (json-object-get (json-object-get page "page") "next_cursor"))

(define-test the-manifest-declares-its-operations
  (let* ((data (konbini.service.fake-akaibu.http:fake-akaibu-manifest))
         (operations (getf data :operations)))
    (is equal '((:get "/items" "archives.listItems")
                (:post "/items" "archives.createItem")
                (:get "/items/{item_id}" "archives.getItem")
                (:put "/items/{item_id}" "archives.replaceItem")
                (:get "/caller" "archives.getCaller")
                (:post "/saved-items" "archives.saveItem"))
        (mapcar (lambda (operation)
                  (list (getf operation :method) (getf operation :template)
                        (getf operation :operation-id)))
                operations))
    (dolist (operation operations)
      (is eq :normal (getf operation :kind)))
    (is equal '((:none :public) (:none :public) (:none :public) (:none :public)
                (:required (:authentication)) (:required (:authentication)))
        (mapcar (lambda (operation)
                  (list (getf (getf operation :request) :authentication)
                        (getf operation :policy)))
                operations))
    (konbini.lib.http:read-route-manifest data)
    (false (eq data (konbini.service.fake-akaibu.http:fake-akaibu-manifest)))))

(define-test the-caller-is-the-subject-of-the-context
  (with-client (client)
    (multiple-value-bind (status headers body) (request! client :get "/caller")
      (declare (ignore headers))
      (is = 200 status)
      (is equal +fixture-subject-id+ (json-object-get body "subject_id"))
      (is equal "api_token" (json-object-get body "principal_kind")))))

(define-test an-empty-list-is-an-empty-array
  (with-client (client)
    (multiple-value-bind (status headers page) (request! client :get "/items")
      (declare (ignore headers))
      (is = 200 status)
      (is equal "{\"items\":[],\"page\":{\"limit\":50,\"next_cursor\":null}}"
          (write-json page)))))

(define-test a-creation-answers-201-with-location-and-etag
  (with-client (client)
    (multiple-value-bind (status headers item) (create! client "a" "a note")
      (is = 201 status)
      (let ((id (json-object-get item "id")))
        (true (konbini.lib.uuidv7:uuidv7? id))
        (is equal (concatenate 'string "/api/v1/archives/items/" id) (getf headers :location))
        (is equal "a" (json-object-get item "title"))
        (is equal "a note" (json-object-get item "note"))
        (is equal "2026-09-13T14:25:31.482Z" (json-object-get item "created_at"))
        (multiple-value-bind (get-status get-headers) (request! client :get
                                                                 (format nil "/items/~A" id))
          (is = 200 get-status)
          (is equal (getf headers :etag) (getf get-headers :etag)))))))

(define-test an-item-without-a-note-has-no-note-member
  (with-client (client)
    (let ((item (nth-value 2 (create! client "a"))))
      (false (nth-value 1 (json-object-get item "note"))))))

(define-test a-taken-title-is-a-conflict
  (with-client (client)
    (create! client "a")
    (is equal '(:refused "conflict")
        (subseq (multiple-value-list (create! client "a")) 0 2))))

(defun body-issues (client body &key (method :post) (path "/items"))
  "The (CODE POINTER) of the issues with which BODY is refused."
  (multiple-value-bind (outcome code issues)
      (request! client method path :body body :headers '(("if-match" . "\"x\"")))
    (is eq :refused outcome)
    (is equal "validation_error" code)
    (mapcar (lambda (issue)
              (list (konbini.lib.http:issue-code issue) (konbini.lib.http:issue-pointer issue)))
            issues)))

(define-test a-body-the-schema-refuses-is-a-validation-error
  (with-client (client)
    (is equal '(("not_an_object" "")) (body-issues client "[1]"))
    (is equal '(("required" "/title")) (body-issues client "{}"))
    (is equal '(("invalid_type" "/title")) (body-issues client "{\"title\":1}"))
    (is equal '(("out_of_range" "/title")) (body-issues client "{\"title\":\"\"}"))
    (is equal '(("out_of_range" "/title"))
        (body-issues client (format nil "{\"title\":\"~A\"}" (make-string 201 :initial-element #\a))))
    (is equal '(("invalid_type" "/note")) (body-issues client "{\"title\":\"a\",\"note\":null}"))
    (is equal '(("out_of_range" "/note"))
        (body-issues client (format nil "{\"title\":\"a\",\"note\":\"~A\"}"
                                    (make-string 2001 :initial-element #\a))))
    (is equal '(("unknown_member" "/x") ("unknown_member" "/y"))
        (body-issues client "{\"title\":\"a\",\"x\":1,\"y\":2}"))
    (is equal '() (titles (nth-value 2 (request! client :get "/items"))))))

(define-test text-the-database-cannot-hold-is-refused-by-the-parser
  (with-client (client)
    (dolist (body '("{\"title\":\"a\\u0000b\"}" "{\"title\":\"a\\ud800b\"}"))
      (is equal '(:refused "malformed_request")
          (subseq (multiple-value-list (request! client :post "/items" :body body)) 0 2)))))

(define-test the-longest-title-and-note-are-taken
  (with-client (client)
    (is = 201 (create! client (make-string 200 :initial-element #\a)
                       (make-string 2000 :initial-element #\b)))))

(define-test a-list-pages-by-cursor-without-a-repeat
  (let ((now 1789309531482))
    (with-client (client :wall-clock (lambda () (incf now)))
      (dolist (title '("a" "b" "c" "d" "e"))
        (create! client title))
      (let* ((first (nth-value 2 (request! client :get "/items" :query '(("limit" . "2")))))
             (second (nth-value 2 (request! client :get "/items"
                                            :query `(("limit" . "2")
                                                     ("cursor" . ,(cursor-of first))))))
             (third (nth-value 2 (request! client :get "/items"
                                           :query `(("limit" . "2")
                                                    ("cursor" . ,(cursor-of second)))))))
        (is equal '("a" "b") (titles first))
        (is equal '("c" "d") (titles second))
        (is equal '("e") (titles third))
        (is eq :null (cursor-of third))))))

(define-test a-full-last-page-has-no-next-cursor
  (with-client (client)
    (create! client "a")
    (create! client "b")
    (is eq :null (cursor-of (nth-value 2 (request! client :get "/items"
                                                   :query '(("limit" . "2"))))))))

(defun list-refusal (client query)
  (subseq (multiple-value-list (request! client :get "/items" :query query)) 0 2))

(define-test a-cursor-that-is-not-this-lists-is-refused
  (with-client (client)
    (is equal '(:refused "invalid_cursor") (list-refusal client '(("cursor" . "nonsense"))))
    (let ((key (konbini.lib.http:make-cursor-key
                (make-array 32 :element-type '(unsigned-byte 8) :initial-element 7))))
      (flet ((cursor (&key (operation "archives.listItems") (capability "archives")
                           (subject "anonymous"))
               (konbini.lib.http:encode-cursor
                key (konbini.lib.http:make-cursor-scope
                     :subject subject :capability capability :operation operation
                     :filters '() :sort "id")
                (list "x") :now 1789309531482)))
        (is = 200 (request! client :get "/items" :query `(("cursor" . ,(cursor)))))
        (is equal '(:refused "invalid_cursor")
            (list-refusal client `(("cursor" . ,(cursor :operation "archives.other")))))
        (is equal '(:refused "invalid_cursor")
            (list-refusal client `(("cursor" . ,(cursor :capability "other")))))
        (is equal '(:refused "invalid_cursor")
            (list-refusal client `(("cursor" . ,(cursor :subject "someone")))))))))

(define-test a-limit-out-of-range-and-an-unknown-name-are-refused
  (with-client (client)
    (is equal '(:refused "validation_error") (list-refusal client '(("limit" . "101"))))
    (is equal '(:refused "validation_error") (list-refusal client '(("limit" . "0"))))
    (is equal '(:refused "validation_error") (list-refusal client '(("colour" . "red"))))))

(define-test a-read-answers-304-when-the-tag-matches
  (with-client (client)
    (let* ((id (created-id client "a"))
           (path (format nil "/items/~A" id))
           (tag (getf (nth-value 1 (request! client :get path)) :etag)))
      (multiple-value-bind (status headers body)
          (request! client :get path :headers `(("if-none-match" . ,tag)))
        (is = 304 status)
        (is equal tag (getf headers :etag))
        (false body))
      (is = 200 (request! client :get path :headers '(("if-none-match" . "\"other\"")))))))

(define-test a-missing-item-is-not-found
  (with-client (client)
    (is equal '(:refused "not_found")
        (subseq (multiple-value-list
                 (request! client :get "/items/0190f5a1-7c3e-7b21-9d44-000000000009"))
                0 2))))

(define-test a-json-operation-refuses-an-accept-without-json
  (with-client (client)
    (is equal '(:refused "not_acceptable")
        (subseq (multiple-value-list
                 (request! client :get "/items" :headers '(("accept" . "text/html"))))
                0 2))))

(defun tag-of (client id)
  (getf (nth-value 1 (request! client :get (format nil "/items/~A" id))) :etag))

(defun put! (client id title &key if-match note)
  (request! client :put (format nil "/items/~A" id)
            :headers (and if-match `(("if-match" . ,if-match)))
            :body (write-json (konbini.lib.json:json-object-from-alist
                               (append (list (cons "title" title))
                                       (and note (list (cons "note" note))))))))

(defun refusal-of (&rest values)
  (subseq values 0 2))

(define-test a-replacement-needs-if-match
  (with-client (client)
    (let ((id (created-id client "a")))
      (is equal '(:refused "precondition_required")
          (multiple-value-call #'refusal-of (put! client id "b"))))))

(define-test a-stale-tag-is-a-failed-precondition
  (with-client (client)
    (let* ((id (created-id client "a"))
           (old (getf (nth-value 1 (request! client :get (format nil "/items/~A" id))) :etag)))
      (put! client id "b" :if-match old)
      (is equal '(:refused "precondition_failed")
          (multiple-value-call #'refusal-of (put! client id "c" :if-match old)))
      (is equal '(:refused "precondition_failed")
          (multiple-value-call #'refusal-of (put! client id "c" :if-match "\"other\"")))
      (is equal "b" (json-object-get
                     (nth-value 2 (request! client :get (format nil "/items/~A" id)))
                     "title")))))

(define-test a-weak-tag-never-matches-if-match
  (with-client (client)
    (let* ((id (created-id client "a"))
           (tag (getf (nth-value 1 (request! client :get (format nil "/items/~A" id))) :etag)))
      (is equal '(:refused "precondition_failed")
          (multiple-value-call #'refusal-of
            (put! client id "b" :if-match (concatenate 'string "W/" tag)))))))

(define-test a-current-tag-replaces-and-gives-a-new-tag
  (with-client (client)
    (let* ((id (created-id client "a"))
           (old (getf (nth-value 1 (request! client :get (format nil "/items/~A" id))) :etag)))
      (multiple-value-bind (status headers item)
          (put! client id "b" :if-match (format nil "\"zzz\", ~A" old) :note "n")
        (is = 200 status)
        (false (equal old (getf headers :etag)))
        (is equal '("b" "n") (list (json-object-get item "title") (json-object-get item "note")))
        (is equal (getf headers :etag)
            (getf (nth-value 1 (request! client :get (format nil "/items/~A" id))) :etag)))
      )))

(define-test a-replacement-of-a-missing-item-is-not-found
  (with-client (client)
    (is equal '(:refused "not_found")
        (multiple-value-call #'refusal-of
          (put! client "0190f5a1-7c3e-7b21-9d44-000000000009" "a" :if-match "\"x\"")))))

(define-test a-replacement-to-another-items-title-is-a-conflict
  (with-client (client)
    (create! client "a")
    (let ((id (created-id client "b")))
      (is equal '(:refused "conflict")
          (multiple-value-call #'refusal-of
            (put! client id "a" :if-match (tag-of client id)))))))

(define-test an-unknown-members-pointer-is-escaped-and-the-issues-are-bounded
  (with-client (client)
    (is equal '(("unknown_member" "/a~1b~0c"))
        (body-issues client "{\"title\":\"a\",\"a/b~c\":1}"))
    (is = 16 (length (body-issues client
                                  (format nil "{\"title\":\"a\"~{,\"m~D\":1~}}"
                                          '(1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18)))))))

;;; If-Match

(define-test only-a-tag-this-item-was-given-matches-if-match
  (with-client (client)
    (let* ((id (created-id client "a"))
           (tag (tag-of client id)))
      (dolist (value (list "\"a,*,b\"" "\"x\", *" "*" " * " (format nil "~A, *" tag)
                           (format nil "*, ~A" tag)
                           ;; malformed lists
                           (format nil "~A x" tag) (format nil "x, ~A" tag)
                           (format nil "~A, \"open" tag) (subseq tag 1)
                           (format nil "~A~A" tag tag) (format nil "\"a b\", ~A" tag)
                           ;; a tag holding the current one and a comma is one tag
                           (format nil "\"q,~A" (subseq tag 1))))
        (is equal '(:refused "precondition_failed")
            (multiple-value-call #'refusal-of (put! client id "b" :if-match value))
            "If-Match ~S" value))
      (is = 1 (length (titles (nth-value 2 (request! client :get "/items")))))
      (is equal tag (tag-of client id)))))

(define-test a-list-that-holds-the-current-tag-matches
  (with-client (client)
    (let ((id (created-id client "a")))
      (is = 200 (put! client id "b"
                      :if-match (format nil "\"other\", W/\"w\",, \"c,d\" , ~A"
                                        (tag-of client id)))))))

(define-test one-items-tag-does-not-match-another-item
  (with-client (client)
    (let ((first (created-id client "a"))
          (second (created-id client "b")))
      (false (equal (tag-of client first) (tag-of client second)))
      (is equal '(:refused "precondition_failed")
          (multiple-value-call #'refusal-of
            (put! client second "c" :if-match (tag-of client first)))))))

(define-test a-replacement-without-a-note-clears-the-stored-note
  (with-client (client)
    (let ((id (json-object-get (nth-value 2 (create! client "a" "n")) "id")))
      (is = 200 (put! client id "a" :if-match (tag-of client id)))
      (false (nth-value 1 (json-object-get
                           (nth-value 2 (request! client :get (format nil "/items/~A" id)))
                           "note"))))))

(define-test a-stale-tag-is-judged-before-a-taken-title
  (with-client (client)
    (create! client "a")
    (let ((id (created-id client "b")))
      (is equal '(:refused "precondition_failed")
          (multiple-value-call #'refusal-of (put! client id "a" :if-match "\"stale\""))))))

(define-test a-page-echoes-the-limit-asked
  (with-client (client)
    (flet ((limit-of (limit)
             (json-object-get
              (json-object-get (nth-value 2 (request! client :get "/items"
                                                      :query `(("limit" . ,limit))))
                               "page")
              "limit")))
      (is = 7 (limit-of "7"))
      (create! client "a")
      (create! client "b")
      (is = 1 (limit-of "1"))
      (is = 100 (limit-of "100")))))

;;; The requests against the documented request

(define-test the-bodies-the-operations-take-are-those-the-document-describes
  (flet ((text (length) (make-string length :initial-element #\a)))
    (with-client (client)
      (let ((id (created-id client "seed"))
            (number 0))
        (loop-bodies
         (list (list t (format nil "{\"title\":\"~A\"}" (text 200)))
               (list t (format nil "{\"title\":\"t\",\"note\":\"~A\"}" (text 2000)))
               (list t "{\"title\":\"u\"}")
               (list nil (format nil "{\"title\":\"~A\"}" (text 201)))
               (list nil (format nil "{\"title\":\"v\",\"note\":\"~A\"}" (text 2001)))
               (list nil "{\"title\":\"\"}")
               (list nil "{\"title\":\"w\",\"colour\":1}")
               (list nil "{\"note\":\"n\"}")
               (list nil "{\"title\":\"x\",\"note\":null}")
               (list nil "{\"title\":1}")
               (list nil "[]"))
         (lambda (accepted? body)
           (incf number)
           (is eq accepted? (body-holds? :post "/items" body) "POST document: case ~D" number)
           (is eq accepted? (body-holds? :put "/items/{item_id}" body)
               "PUT document: case ~D" number)
           (is eq (not accepted?)
               (eq :refused (request! client :put (format nil "/items/~A" id) :body body
                                      :headers `(("if-match" . ,(tag-of client id)))))
               "PUT: case ~D" number)
           ;; free the title, so that the creation is not a conflict
           (request! client :put (format nil "/items/~A" id) :body "{\"title\":\"seed\"}"
                     :headers `(("if-match" . ,(tag-of client id))))
           (is eq (not accepted?)
               (eq :refused (request! client :post "/items" :body body))
               "POST: case ~D" number)))))))

(defun loop-bodies (cases function)
  (dolist (case cases)
    (funcall function (first case) (second case))))

(define-test the-query-parameters-are-those-the-document-describes
  (is equal '(("limit" "query" nil) ("cursor" "query" nil))
      (mapcar (lambda (parameter) (subseq parameter 0 3)) (declared-parameters :get "/items")))
  (with-client (client)
    (dolist (case '((t 1) (t 100) (nil 0) (nil 101)))
      (destructuring-bind (accepted? limit) case
        (is eq accepted? (parameter-holds? :get "/items" "limit" limit))
        (is eq (not accepted?)
            (eq :refused (request! client :get "/items"
                                   :query `(("limit" . ,(princ-to-string limit))))))))))

(define-test the-header-parameters-are-those-the-document-describes
  (flet ((headers (method template)
           (mapcar (lambda (parameter) (subseq parameter 0 3))
                   (remove "header" (declared-parameters method template)
                           :key #'second :test-not #'string=))))
    (is equal '() (headers :get "/items"))
    (is equal '() (headers :post "/items"))
    (is equal '(("If-None-Match" "header" nil)) (headers :get "/items/{item_id}"))
    (is equal '(("If-Match" "header" t)) (headers :put "/items/{item_id}"))))

(define-test the-administrative-count-is-of-the-items
  (with-client (client)
    (flet ((counted ()
             (let ((*mount* *group-mount*))
               (json-object-get (nth-value 2 (request! client :get "/item-count"))
                                "item_count"))))
      (is = 0 (counted))
      (create! client "a")
      (create! client "b")
      (is = 2 (counted)))))
