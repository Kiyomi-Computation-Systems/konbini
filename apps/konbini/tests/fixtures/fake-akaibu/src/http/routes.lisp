(in-package #:konbini.service.fake-akaibu.http)

;;;; The operations of the capability archives. The items have no owner, so the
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
         (t "The length is outside the range allowed."))
   :pointer pointer))

(defun %body-issues (body)
  "The issues of the members title and note of BODY, a JSON object, against the
schema archives.ItemInput."
  (flet ((issue-of (pointer code)
           (if code (list (%body-issue code pointer)) '())))
    (multiple-value-bind (title title?) (json-object-get body "title")
      (multiple-value-bind (note note?) (json-object-get body "note")
        (append
         (issue-of "/title" (if title?
                                (%text-code title +title-maximum+ :minimum 1)
                                "required"))
         (issue-of "/note" (and note? (%text-code note +note-maximum+))))))))

(defun %read-input (context request body)
  "The input (TITLE NOTE) of a creation or a replacement."
  (declare (ignore context request))
  (let ((issues (%body-issues body)))
    (if issues
        (values :refuse (make-refusal "validation_error" :issues issues))
        (values :pass (list (values (json-object-get body "title"))
                            (values (json-object-get body "note")))))))

(defun %input-validator ()
  "Stage 5 of a creation or a replacement."
  (make-body-validator '("title" "note") #'%read-input
                       :detail "The item takes only title and note."))

;;; Representations (pure)

(defun %representation (item)
  (json-object-from-alist
   (append (list (cons "id" (item-id item))
                 (cons "title" (item-title item)))
           (and (item-note item) (list (cons "note" (item-note item))))
           (list (cons "created_at" (item-created-at item))))))

(defun %entity-tag (item)
  (make-entity-tag "archives.item" (item-id item) (item-revision item)))

;;; The handlers

(defun %item-id-of (request)
  (cdr (assoc "item_id" (getf request :path-parameters) :test #'string=)))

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
     :validate (%input-validator)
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
   :validate (%input-validator)
   :handler
   (lambda (context request input)
     (declare (ignore context))
     (destructuring-bind (title note) input
       (multiple-value-bind (outcome item)
           (replace-item! service (%item-id-of request)
                          (lambda (stored)
                            (if-match? (getf request :headers) (%entity-tag stored)))
                          title note)
         (ecase outcome
           (:not-found (make-refusal "not_found"))
           (:stale (outcome-refusal :revision-precondition-failed))
           (:title-taken (make-refusal "conflict"))
           (:replaced (list 200 (list :etag (%entity-tag item))
                            (%representation item)))))))))

(defun %caller-stages (service context)
  "The caller, as the request context says: what another service's authenticator
made (Phase 3 plan, WP9)."
  (declare (ignore service context))
  (make-operation-stages
   :handler
   (lambda (context request input)
     (declare (ignore request input))
     (list 200 '()
           (json-object-from-alist
            (list (cons "subject_id" (context-subject-id context))
                  (cons "principal_kind" (ecase (context-principal-kind context)
                                           (:session "session")
                                           (:api-token "api_token")))))))))

(defun %item-count-stages (service context)
  "The number of items, for an administrator."
  (declare (ignore context))
  (make-operation-stages
   :handler
   (lambda (context request input)
     (declare (ignore context request input))
     (list 200 '() (json-object-from-alist (list (cons "item_count" (item-count service))))))))

;;; The manifest

(defun %operation (method template id factory &rest request)
  (list :method method
        :template template
        :operation-id (concatenate 'string "archives." id)
        :kind :normal
        :policy (if (eq :required (getf request :authentication)) '(:authentication) :public)
        :contract (concatenate 'string "archives/" id)
        :request (if (getf request :authentication)
                     request
                     (list* :authentication :none request))
        :handler-factory factory))

(defun fake-akaibu-manifest ()
  "The route manifest of the capability archives, as plain data for the
application to read (a fresh list on each call): four public JSON operations and
an authenticated one.

- GET /items (\"archives.listItems\"): a cursor-paginated list.
- POST /items (\"archives.createItem\"): 201, or 409 when the title is taken.
- GET /items/{item_id} (\"archives.getItem\"): 200, 304 or 404.
- PUT /items/{item_id} (\"archives.replaceItem\"): needs If-Match; 200, 404,
  409 or 412.
- GET /caller (\"archives.getCaller\"), authenticated: the subject and the kind of
  principal of the caller.

The handler factory of each is called with the service and the context of the
application, and answers the operation's stages."
  (list :operations
        (list (%operation :get "/items" "listItems" #'%list-stages
                          :query (list "limit" "cursor"))
              (%operation :post "/items" "createItem" #'%create-stages :body :json)
              (%operation :get "/items/{item_id}" "getItem" #'%get-stages)
              (%operation :put "/items/{item_id}" "replaceItem" #'%replace-stages
                          :body :json :validator :required)
              (%operation :get "/caller" "getCaller" #'%caller-stages
                          :authentication :required))))

(defun fake-akaibu-administration-manifest ()
  "The administrative manifest of archives, as FAKE-AKAIBU-MANIFEST answers its
own. Its template is relative to the group, /api/v1/admin/archives.

- GET /item-count (\"archives.countItems\"): the number of items."
  (list :operations
        (list (list :method :get
                    :template "/item-count"
                    :operation-id "archives.countItems"
                    :kind :administration
                    :policy '(:permission :admin)
                    :contract "archives/countItems"
                    :request '(:authentication :required)
                    :handler-factory #'%item-count-stages))))
