(in-package #:konbini.service.fake-akaibu.http)

;;;; The operations of the capability archives. A fake has no subject, so the
;;;; list's cursor scope is fixed.

(defconstant +title-maximum+ 200)
(defconstant +note-maximum+ 2000)

;;; The body (pure)

(defun %text-code (value maximum &key (minimum 0))
  "The issue code of VALUE, which must be a string of MINIMUM to MAXIMUM
characters, or NIL. The parser refuses the characters the database cannot
hold."
  (cond ((not (stringp value)) "invalid_type")
        ((not (<= minimum (length value) maximum)) "out_of_range")))

(defun %body-issue (code pointer)
  (make-validation-issue
   :body code
   (cond ((string= code "required") "The member is required.")
         ((string= code "invalid_type") "Must be a string.")
         ((string= code "out_of_range") "The length is outside the range allowed.")
         ((string= code "unknown_member") "The item takes only title and note.")
         (t "Must be a JSON object."))
   :pointer pointer))

(defconstant +unknown-member-issue-limit+ 16
  "The most issues for unknown members, so that a body of many is not answered
with a Problem of its size.")

(defun %pointer-to (name)
  "The JSON Pointer of the member NAME of the body (RFC 6901)."
  (with-output-to-string (out)
    (write-char #\/ out)
    (map nil (lambda (char)
               (case char
                 (#\~ (write-string "~0" out))
                 (#\/ (write-string "~1" out))
                 (t (write-char char out))))
         name)))

(defun %unknown-member-issues (members)
  "An issue for each of MEMBERS that the item does not take, the first
+UNKNOWN-MEMBER-ISSUE-LIMIT+ of them."
  (let ((unknown (remove-if (lambda (member)
                              (member (car member) '("title" "note") :test #'string=))
                            members)))
    (mapcar (lambda (member) (%body-issue "unknown_member" (%pointer-to (car member))))
            (subseq unknown 0 (min +unknown-member-issue-limit+ (length unknown))))))

(defun %body-issues (body)
  "The issues of BODY, a transport value, against the schema archives.ItemInput."
  (if (not (json-object? body))
      (list (%body-issue "not_an_object" ""))
      (let ((members (json-object-members body)))
        (flet ((given (name) (assoc name members :test #'string=)))
          (let ((title (given "title"))
                (note (given "note")))
            (append
             (%unknown-member-issues members)
             (let ((code (if title
                             (%text-code (cdr title) +title-maximum+ :minimum 1)
                             "required")))
               (if code (list (%body-issue code "/title")) '()))
             (let ((code (and note (%text-code (cdr note) +note-maximum+))))
               (if code (list (%body-issue code "/note")) '()))))))))

(defun %read-input (context request body)
  "Stage 5: the input (TITLE NOTE) of a creation or a replacement."
  (declare (ignore context request))
  (let ((issues (%body-issues body)))
    (if issues
        (values :refuse (make-refusal "validation_error" :issues issues))
        (let ((members (json-object-members body)))
          (values :pass (list (cdr (assoc "title" members :test #'string=))
                              (cdr (assoc "note" members :test #'string=))))))))

;;; Representations (pure)

(defun %representation (item)
  (json-object-from-alist
   (append (list (cons "id" (item-id item))
                 (cons "title" (item-title item)))
           (and (item-note item) (list (cons "note" (item-note item))))
           (list (cons "created_at" (item-created-at item))))))

(defun %entity-tag (item)
  (make-entity-tag "archives.item" (item-id item) (item-revision item)))

(defun %tag-character? (char)
  "True when CHAR may stand between the quotes of an entity tag (RFC 9110, the
etagc of 8.8.3). A comma is one."
  (let ((code (char-code char)))
    (or (= code #x21) (<= #x23 code #x7E) (>= code #x80))))

(defun %strong-tags (value)
  "The strong entity tags, with their quotes, that VALUE, a list of entity
tags, holds; weak ones are left out. NIL when VALUE is no such list, * among
it: a comma inside quotes is part of its tag, and empty elements are allowed."
  (let ((end (length value)))
    (labels ((past-space (index)
               (or (position-if-not (lambda (char) (member char '(#\Space #\Tab)))
                                    value :start index)
                   end))
             (element (index tags)
               (let* ((start (past-space index)))
                 (cond ((= start end) tags)
                       ((char= #\, (char value start)) (element (1+ start) tags))
                       (t (tag start tags)))))
             (tag (start tags)
               (let* ((weak? (and (< (1+ start) end) (string= "W/" value :start2 start
                                                                        :end2 (+ start 2))))
                      (open (if weak? (+ start 2) start))
                      (close (and (< open end)
                                  (char= #\" (char value open))
                                  (position #\" value :start (1+ open)))))
                 (and close
                      (every #'%tag-character? (subseq value (1+ open) close))
                      (let ((after (past-space (1+ close)))
                            (tags (if weak? tags (cons (subseq value open (1+ close)) tags))))
                        (cond ((= after end) tags)
                              ((char= #\, (char value after)) (element (1+ after) tags))))))))
      (element 0 '()))))

(defun %if-match? (value tag)
  "True when VALUE, an If-Match header, lists TAG, a strong entity tag. Only a
tag the service gave for the item matches: * does not (the owner's decision),
a weak tag does not, and a value that is no list of tags matches nothing."
  (and (stringp value)
       (member tag (%strong-tags value) :test #'string=)
       t))

;;; The handlers

(defun %item-id-of (request)
  (cdr (assoc "item_id" (getf request :path-parameters) :test #'string=)))

(defun %header (request name)
  (cdr (assoc name (getf request :headers) :test #'string=)))

(defun %list-scope ()
  (make-cursor-scope :subject "anonymous" :capability "archives"
                     :operation "archives.listItems" :filters '() :sort "id"))

(defun %list-stages (service context)
  (let ((key (getf context :cursor-key))
        (clock (getf context :wall-clock)))
    (make-operation-stages
     :validate (lambda (context request body)
                 (declare (ignore context body))
                 (read-page-request (getf request :query) key (%list-scope)
                                    :now (funcall clock)))
     :handler
     (lambda (context request page)
       (declare (ignore context request))
       (let* ((limit (page-request-limit page))
              (after (first (page-request-after page)))
              (found (list-items service after (1+ limit)))
              (more? (> (length found) limit))
              (shown (if more? (butlast found) found)))
         (list 200 '()
               (collection-envelope
                (mapcar #'%representation shown)
                limit
                (and more?
                     (encode-cursor key (%list-scope) (list (item-id (car (last shown))))
                                    :now (funcall clock))))))))))

(defun %create-stages (service context)
  (let ((url-builder (getf context :url-builder))
        (clock (getf context :wall-clock)))
    (make-operation-stages
     :validate #'%read-input
     :handler
     (lambda (context request input)
       (declare (ignore context request))
       (destructuring-bind (title note) input
         (let* ((now (funcall clock))
                (id (konbini.lib.uuidv7:make-uuidv7
                     now (konbini.lib.random:random-octets
                          konbini.lib.uuidv7:+uuidv7-random-octet-count+))))
           (multiple-value-bind (outcome item)
               (create-item! service id title note (format-wire-timestamp now))
             (ecase outcome
               (:title-taken (make-refusal "conflict"))
               (:created (created-response url-builder (concatenate 'string "/items/" id)
                                           (%representation item)
                                           :entity-tag (%entity-tag item)))))))))))

(defun %get-stages (service context)
  (declare (ignore context))
  (make-operation-stages
   :handler
   (lambda (context request input)
     (declare (ignore context input))
     (let ((item (find-item service (%item-id-of request))))
       (if item
           (retrieval-response (getf request :headers) (%entity-tag item) '()
                               (%representation item))
           (make-refusal "not_found"))))))

(defun %replace-stages (service context)
  (declare (ignore context))
  (make-operation-stages
   :validate #'%read-input
   :handler
   (lambda (context request input)
     (declare (ignore context))
     (destructuring-bind (title note) input
       (let ((if-match (%header request "if-match")))
         (multiple-value-bind (outcome item)
             (replace-item! service (%item-id-of request)
                            (lambda (stored) (%if-match? if-match (%entity-tag stored)))
                            title note)
           (ecase outcome
             (:not-found (make-refusal "not_found"))
             (:stale (make-refusal "precondition_failed"))
             (:title-taken (make-refusal "conflict"))
             (:replaced (list 200 (list :etag (%entity-tag item))
                              (%representation item))))))))))

;;; The manifest

(defun %operation (method template id factory &rest request)
  (list :method method
        :template template
        :operation-id (concatenate 'string "archives." id)
        :kind :normal
        :policy :fake-open
        :contract (concatenate 'string "archives/" id)
        :request (list* :authentication :none request)
        :handler-factory factory))

(defun fake-akaibu-manifest ()
  "The route manifest of the capability archives, as plain data for the
application to read (a fresh list on each call): four public JSON operations.

- GET /items (\"archives.listItems\"): a cursor-paginated list.
- POST /items (\"archives.createItem\"): 201, or 409 when the title is taken.
- GET /items/{item_id} (\"archives.getItem\"): 200, 304 or 404.
- PUT /items/{item_id} (\"archives.replaceItem\"): needs If-Match; 200, 404,
  409 or 412.

The handler factory of each is called with the service and the context of the
application, and answers the operation's stages."
  (list :operations
        (list (%operation :get "/items" "listItems" #'%list-stages
                          :query (list "limit" "cursor"))
              (%operation :post "/items" "createItem" #'%create-stages :body :json)
              (%operation :get "/items/{item_id}" "getItem" #'%get-stages)
              (%operation :put "/items/{item_id}" "replaceItem" #'%replace-stages
                          :body :json :validator :required))))
