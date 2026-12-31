(in-package #:konbini.service.fake-akaibu.http)

;;;; The operations of the capability archives. An item belongs to the subject of the
;;;; request that made it; another subject is answered as if it did not exist.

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

;;; The deletion fence (ADR 0012; ADR 0018, stages 2 and 7)

(defun %fence-entry (service)
  "Stage 2 of every operation for a subject. The store asks again in each transaction."
  (lambda (context request)
    (declare (ignore request))
    (if (subject-purged? service (context-subject-id context))
        (values :refuse (outcome-refusal :subject-deleted))
        (values :pass nil))))

;;; The handlers

(defun %item-id-of (request)
  (cdr (assoc "item_id" (getf request :path-parameters) :test #'string=)))

(defun %list-scope (context)
  (make-cursor-scope :subject (context-subject-id context) :capability "archives"
                     :operation "archives.listItems" :filters '() :sort "id"))

(defun %list-stages (service context)
  (let ((key (getf context :cursor-key))
        (clock (getf context :wall-clock)))
    (make-operation-stages
     :fence-entry (%fence-entry service)
     :validate (lambda (context request body)
                 (declare (ignore body))
                 (read-page-request (getf request :query) key (%list-scope context)
                                    :now (funcall clock)))
     :handler
     (lambda (context request page)
       (declare (ignore request))
       (let* ((limit (page-request-limit page))
              (after (first (page-request-after page)))
              (found (list-items service (context-subject-id context) after (1+ limit))))
         (if (eq :subject-deleted found)
             (outcome-refusal :subject-deleted)
             (let* ((more? (> (length found) limit))
                    (shown (if more? (butlast found) found)))
               (list 200 '()
                     (collection-envelope
                      (mapcar #'%representation shown)
                      limit
                      (and more?
                           (encode-cursor key (%list-scope context)
                                          (list (item-id (car (last shown))))
                                          :now (funcall clock))))))))))))

(defun %new-item-id (now)
  (konbini.lib.uuidv7:make-uuidv7
   now (konbini.lib.random:random-octets konbini.lib.uuidv7:+uuidv7-random-octet-count+)))

(defun %created-answer (url-builder item)
  "The answer of the creation of ITEM."
  (created-response url-builder (concatenate 'string "/items/" (item-id item))
                    (%representation item) :entity-tag (%entity-tag item)))

(defun %create-stages (service context)
  (let ((url-builder (getf context :url-builder))
        (clock (getf context :wall-clock)))
    (make-operation-stages
     :fence-entry (%fence-entry service)
     :validate (%input-validator)
     :handler
     (lambda (context request input)
       (declare (ignore request))
       (destructuring-bind (title note) input
         (let ((now (funcall clock)))
           (multiple-value-bind (outcome item)
               (create-item! service (context-subject-id context) (%new-item-id now)
                             title note (format-wire-timestamp now))
             (ecase outcome
               (:subject-deleted (outcome-refusal :subject-deleted))
               (:title-taken (make-refusal "conflict"))
               (:created (%created-answer url-builder item))))))))))

;;; The creation that takes an idempotency key (Phase 3 plan, WP14)

(defun %stored-answer (answer)
  "The STORED-RESPONSE of ANSWER, a handler's answer with a JSON body."
  (destructuring-bind (status headers body) answer
    (make-stored-response status headers :media-type "application/json"
                          :body (coerce (sb-ext:string-to-octets (write-json body)
                                                                 :external-format :utf-8)
                                        '(simple-array (unsigned-byte 8) (*))))))

(defun %replayed-answer (stored)
  "The answer that %STORED-ANSWER stored."
  (list (stored-response-status stored)
        (stored-response-headers stored)
        (parse-json (stored-response-body stored))))

(defun %save-gate (service clock)
  "Stage 6 of archives.saveItem: name the request's record and look for it."
  (lambda (context request input octets key)
    (declare (ignore input))
    (let ((keyed (make-keyed-request
                  (make-record-name :subject (context-subject-id context)
                                    :method (getf request :method)
                                    :path (getf request :path)
                                    :operation "archives.saveItem"
                                    :key key)
                  :body octets :query (getf request :query-string))))
      (multiple-value-bind (found stored)
          (look-up-save service (context-subject-id context) keyed (funcall clock))
        (ecase found
          (:subject-deleted (values :refuse (outcome-refusal :subject-deleted)))
          (:first-use (values :pass keyed))
          (:replay (values :replay (%replayed-answer stored)))
          (:idempotency-key-reused
           (values :refuse (outcome-refusal :idempotency-key-reused))))))))

(defun save-stage-functions (service context)
  "The stage functions of archives.saveItem, as the property list that
MAKE-OPERATION-STAGES takes: what the factory of the operation passes to it. They are a
value of their own because an OPERATION-STAGES cannot be read: the run of the library's
conformance suite needs the gate, to come between it and the handler (ADR 0018,
\"Adapter contracts\")."
  (let ((url-builder (getf context :url-builder))
        (clock (getf context :wall-clock)))
    (list
     :fence-entry (%fence-entry service)
     :validate (%input-validator)
     :idempotency-gate (%save-gate service clock)
     :handler
     ;; KEYED is what the gate passed, or NIL for a request with no key
     (lambda (context request input keyed)
       (declare (ignore request))
       (destructuring-bind (title note) input
         (let ((now (funcall clock)))
           (multiple-value-bind (outcome found)
               (save-item! service (context-subject-id context) keyed now
                           (lambda (item) (%stored-answer (%created-answer url-builder item)))
                           (%new-item-id now) title note (format-wire-timestamp now))
             (ecase outcome
               (:subject-deleted (outcome-refusal :subject-deleted))
               (:title-taken (make-refusal "conflict"))
               (:idempotency-key-reused (outcome-refusal :idempotency-key-reused))
               (:replay (%replayed-answer found))
               (:created (%created-answer url-builder found))))))))))

(defun %save-stages (service context)
  (apply #'make-operation-stages (save-stage-functions service context)))

(defun %get-stages (service context)
  (declare (ignore context))
  (make-operation-stages
   :fence-entry (%fence-entry service)
   :handler
   (lambda (context request input)
     (declare (ignore input))
     (let ((found (find-item service (context-subject-id context) (%item-id-of request))))
       (cond ((null found) (make-refusal "not_found"))
             ((eq :subject-deleted found) (outcome-refusal :subject-deleted))
             (t (retrieval-response (getf request :headers) (%entity-tag found) '()
                                    (%representation found))))))))

(defun %replace-stages (service context)
  (declare (ignore context))
  (make-operation-stages
   :fence-entry (%fence-entry service)
   :validate (%input-validator)
   :handler
   (lambda (context request input)
     (destructuring-bind (title note) input
       (multiple-value-bind (outcome item)
           (replace-item! service (context-subject-id context) (%item-id-of request)
                          (lambda (stored)
                            (if-match? (getf request :headers) (%entity-tag stored)))
                          title note)
         (ecase outcome
           (:subject-deleted (outcome-refusal :subject-deleted))
           (:not-found (make-refusal "not_found"))
           (:stale (outcome-refusal :revision-precondition-failed))
           (:title-taken (make-refusal "conflict"))
           (:replaced (list 200 (list :etag (%entity-tag item))
                            (%representation item)))))))))

(defun %caller-stages (service context)
  "The caller, as the request context says: what another service's authenticator
made (Phase 3 plan, WP9)."
  (declare (ignore context))
  (make-operation-stages
   :fence-entry (%fence-entry service)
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
        :policy '(:authentication)
        :contract (concatenate 'string "archives/" id)
        :request (list* :authentication :required request)
        :handler-factory factory))

(defun fake-akaibu-manifest ()
  "The route manifest of the capability archives, as plain data for the
application to read (a fresh list on each call): six JSON operations, each
authenticated. An item is its subject's: another subject's is a 404, and its title is
free. A subject whose data was purged is refused with 401 by every one (ADR 0012).

- GET /items (\"archives.listItems\"): a cursor-paginated list.
- POST /items (\"archives.createItem\"): 201, or 409 when the title is taken.
- GET /items/{item_id} (\"archives.getItem\"): 200, 304 or 404.
- PUT /items/{item_id} (\"archives.replaceItem\"): needs If-Match; 200, 404,
  409 or 412.
- GET /caller (\"archives.getCaller\"): the subject and the kind of
  principal of the caller.
- POST /saved-items (\"archives.saveItem\"): creates an item as
  POST /items does, and takes an idempotency key: 201, or 409 when the title is
  taken or the key was used for another request.

The handler factory of each is called with the service and the context of the
application, and answers the operation's stages."
  (list :operations
        (list (%operation :get "/items" "listItems" #'%list-stages
                          :query (list "limit" "cursor"))
              (%operation :post "/items" "createItem" #'%create-stages :body :json)
              (%operation :get "/items/{item_id}" "getItem" #'%get-stages)
              (%operation :put "/items/{item_id}" "replaceItem" #'%replace-stages
                          :body :json :validator :required)
              (%operation :get "/caller" "getCaller" #'%caller-stages)
              (%operation :post "/saved-items" "saveItem" #'%save-stages
                          :body :json :idempotency-key :accepted))))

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
