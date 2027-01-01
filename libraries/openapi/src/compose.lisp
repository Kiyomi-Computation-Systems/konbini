(in-package #:konbini.lib.openapi)

;;;; Composition (ADR 0008, "Composition and boot contract", steps 1 to 5):
;;;; the base document, one fragment for each enabled capability and the
;;;; administrative fragment of each that contributes one become the one public
;;;; document. Pure: it reads no source and keeps no state.

(alexandria:define-constant +added-responses+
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
  :test #'equal
  :documentation "The responses the request path can answer before a handler
runs, which COMPOSE adds to an operation and a fragment may not write (the
owner's decision 20, 2026-12-27, amended by decision 13 of Phase 3 and, for the 431, by
the owner on 2027-01-01): lists (STATUS COMPONENT WHEN). COMPONENT is
the key of a response component of the base. WHEN is the fact of the
operation's manifest that calls for it:

  :ALWAYS         every operation of a fragment.
  :AUTHENTICATED-OR-BUDGETED  OPERATION-AUTHENTICATION is :REQUIRED, or
                  OPERATION-BUDGET is not :NONE: a sign-in answers both.
  :JSON-KIND      OPERATION-KIND is :NORMAL or :ADMINISTRATION.
  :BODY           OPERATION-BODY is not :NONE.
  :VALIDATOR      OPERATION-VALIDATOR is :REQUIRED.

A status in this list belongs to the composer for every operation of a
fragment, called for or not: an anonymous operation may not write a 401 of
its own, with a budget or without. The base's 403 and 422 components describe every code of that
status, since a service answers them too (insecure_transport and forbidden;
validation_error and invalid_cursor).")

;;; CHECK-BASE (checks.lisp, loaded before this file) asks for this list by a
;;; function: a forward reference to the constant is a compiler warning.
(defun %added-components ()
  "The keys of the response components of +ADDED-RESPONSES+, in its order."
  (mapcar #'second +added-responses+))

;;; Arguments and faults

(defun %fragment-list? (value)
  "True when VALUE is a proper list of FRAGMENTs."
  (%proper-list-of? value #'fragment?))

(defun %build-version? (value)
  "True when VALUE is a transport string that is not empty."
  (and (stringp value) (plusp (length value)) (json-value? value)))

(defun %compose-fault (reason capability pointer &optional detail)
  (error 'composition-failed
         :reason reason :capability capability :pointer pointer :detail detail))

;;; What the documents hold

(defun %entries-of (object &rest names)
  "The members of the object at NAMES, one inside the other, in OBJECT; the
empty list when there is no object there."
  (cond ((not (json-object? object)) '())
        ((endp names) (json-object-members object))
        (t (apply #'%entries-of (values (%get object (first names))) (rest names)))))

(defun %tags-of (document)
  "The array of tags of DOCUMENT, empty when it has none."
  (multiple-value-bind (tags present?) (json-object-get document "tags")
    (if present? tags #())))

(defun %item-operations (item)
  "The members (METHOD . OPERATION) of the path item ITEM, in its order."
  (remove-if-not (lambda (member) (member (car member) *methods* :test #'string=))
                 (%entries-of item)))

(defun %mount-for (mounts capability)
  "The mount of the capability string CAPABILITY in MOUNTS, or NIL."
  (cdr (find capability (mount-map-entries mounts)
             :key (lambda (entry) (string-downcase (symbol-name (car entry))))
             :test #'string=)))

(defstruct (%placed (:include fragment)
                    (:constructor %placed (capability document mount))
                    (:copier nil))
  "A FRAGMENT with the MOUNT its paths stand below: its capability's, or for an
administrative fragment its group's; NIL when there is none."
  (mount nil :type (or null string) :read-only t))

(defun %in-order (fragments groups mounts)
  "FRAGMENTS and the administrative GROUPS as %PLACED under MOUNTS, in ascending
order of capability, the ordinary fragment of a capability before its group. The
administration capability is :ADMIN, GROUP-MOUNT-OF's default: the public contract has
one name for it (ADR 0003), and no caller composes a document under another."
  (flet ((placed (list mount-function)
           (mapcar (lambda (fragment)
                     (let ((capability (%fragment-capability fragment)))
                       (%placed capability (%fragment-document fragment)
                                (funcall mount-function mounts capability))))
                   list)))
    (stable-sort (append (placed fragments #'%mount-for) (placed groups #'group-mount-of))
                 #'string< :key #'%fragment-capability)))

(defun %documents-of (capability fragments)
  "The documents of the one or two of FRAGMENTS that are of CAPABILITY: each may
refer to the other's components."
  (mapcar #'%fragment-document
          (remove capability fragments :key #'%fragment-capability :test-not #'string=)))

(defun %map-operations (function fragments)
  "Calls FUNCTION with the fragment, the path, the method and the operation
of each operation under the paths of FRAGMENTS, in order."
  (dolist (fragment fragments)
    (dolist (path (%entries-of (%fragment-document fragment) "paths"))
      (dolist (member (%item-operations (cdr path)))
        (funcall function fragment (car path) (car member) (cdr member))))))

;;; The rules before the comparison

(defun %check-compose-capabilities (fragments groups ordered)
  "One fragment of a capability in FRAGMENTS and one in GROUPS at most, and a mount
for each of ORDERED, both of them placed."
  (dolist (list (list fragments groups))
    (mapl (lambda (tail)
            (let ((capability (first tail)))
              (when (and (rest tail) (string= capability (second tail)))
                (%compose-fault :duplicate-capability capability "/capability" capability))))
          (sort (mapcar #'%fragment-capability list) #'string<)))
  (dolist (fragment ordered)
    (unless (%placed-mount fragment)
      (%compose-fault :unmounted-capability (%fragment-capability fragment) "/capability"))))

(defun %holds-segments? (path mount)
  "True when the segments of MOUNT stand in a row among those of PATH; both
begin with a slash."
  (and (search (concatenate 'string mount "/") (concatenate 'string path "/")) t))

(defun %check-mounts-in-paths (fragments mounts)
  (let ((all (mapcar #'cdr (mount-map-entries mounts))))
    (dolist (fragment fragments)
      (dolist (path (%entries-of (%fragment-document fragment) "paths"))
        (when (some (lambda (mount) (%holds-segments? (car path) mount)) all)
          (%compose-fault :mount-in-path (%fragment-capability fragment)
                          (%pointer "/paths" (car path))))))))

(defun %check-compose-tags (base-document fragments)
  (let ((taken (make-hash-table :test 'equal)))
    (map nil (lambda (tag) (setf (gethash (%get tag "name") taken) t))
         (%tags-of base-document))
    (dolist (fragment fragments)
      (let ((tags (%tags-of (%fragment-document fragment))))
        (dotimes (index (length tags))
          (let ((name (values (%get (svref tags index) "name"))))
            (when (gethash name taken)
              (%compose-fault :duplicate-tag (%fragment-capability fragment)
                              (%pointer "/tags" index) name))
            (setf (gethash name taken) t)))))))

(defun %check-component-keys (base-document fragments)
  (let ((taken (make-hash-table :test 'equal)))
    (dolist (section (%entries-of base-document "components"))
      (dolist (entry (%entries-of (cdr section)))
        (setf (gethash (cons (car section) (car entry)) taken) t)))
    (dolist (fragment fragments)
      (dolist (section (%entries-of (%fragment-document fragment) "components"))
        (dolist (entry (%entries-of (cdr section)))
          (let ((key (cons (car section) (car entry))))
            (when (gethash key taken)
              (%compose-fault :duplicate-component (%fragment-capability fragment)
                              (%pointer "/components" (car section) (car entry))
                              (car entry)))
            (setf (gethash key taken) t)))))))

(defun %item-collect (function item pointer)
  "A fresh list: what FUNCTION answers, a list, for each operation of the path
item ITEM at POINTER and of their callbacks, in order, called with the
operation and its pointer."
  (alexandria:mappend
   (lambda (member)
     (let ((operation (cdr member))
           (here (%pointer pointer (car member))))
       (append
        (funcall function operation here)
        (alexandria:mappend
         (lambda (callback)
           (%callback-collect function (cdr callback)
                              (%pointer here "callbacks" (car callback))))
         (%entries-of operation "callbacks")))))
   (%item-operations item)))

(defun %callback-collect (function callback pointer)
  (alexandria:mappend (lambda (member)
                        (%item-collect function (cdr member) (%pointer pointer (car member))))
                      (%entries-of callback)))

(defun %document-collect (function document)
  "%ITEM-COLLECT over every operation of DOCUMENT: of its paths and of the path
items and callbacks of its components, in its order."
  (alexandria:mappend
   (lambda (member)
     (cond ((string= (car member) "paths")
            (alexandria:mappend (lambda (path)
                                  (%item-collect function (cdr path)
                                                 (%pointer "/paths" (car path))))
                                (%entries-of (cdr member))))
           ((string= (car member) "components")
            (alexandria:mappend
             (lambda (section)
               (let ((walk (cond ((string= (car section) "pathItems") #'%item-collect)
                                 ((string= (car section) "callbacks") #'%callback-collect))))
                 (if walk
                     (alexandria:mappend
                      (lambda (entry)
                        (funcall walk function (cdr entry)
                                 (%pointer "/components" (car section) (car entry))))
                      (%entries-of (cdr section)))
                     '())))
             (%entries-of (cdr member))))
           (t '())))
   (json-object-members document)))

(defun %document-identifiers (document)
  "The conses (IDENTIFIER . POINTER) of every operation of DOCUMENT, in its
order."
  (%document-collect (lambda (operation pointer)
                       (let ((id (and (json-object? operation)
                                      (values (%get operation "operationId")))))
                         (if (stringp id)
                             (list (cons id (%pointer pointer "operationId")))
                             '())))
                     document))

(defun %check-response-keys (base-document fragments)
  "A response key of an operation that is not three decimal digits names no
status, so no answer can be held to it."
  (flet ((check (capability document)
           (%document-collect
            (lambda (operation pointer)
              (dolist (response (%entries-of operation "responses"))
                (unless (%status-key? (car response))
                  (%compose-fault :bad-response-key capability
                                  (%pointer pointer "responses" (car response))
                                  (car response))))
              '())
            document)))
    (check nil base-document)
    (dolist (fragment fragments)
      (check (%fragment-capability fragment) (%fragment-document fragment)))))

(defun %check-identifiers (base-document fragments)
  (let ((taken (make-hash-table :test 'equal)))
    (flet ((take (capability document)
             (dolist (found (%document-identifiers document))
               (destructuring-bind (id . pointer) found
                 (when (gethash id taken)
                   (%compose-fault :duplicate-operation-id capability pointer id))
                 (setf (gethash id taken) t)))))
      (take nil base-document)
      (dolist (fragment fragments)
        (take (%fragment-capability fragment) (%fragment-document fragment))))))

(defun %check-places (fragments)
  (let ((taken (make-hash-table :test 'equal)))
    (dolist (fragment fragments)
      (let ((mount (%placed-mount fragment)))
        (dolist (path (%entries-of (%fragment-document fragment) "paths"))
          (let* ((composed (concatenate 'string mount (car path)))
                 (key (place-key composed)))
            (when (gethash key taken)
              (%compose-fault :duplicate-path (%fragment-capability fragment)
                              (%pointer "/paths" (car path)) composed))
            (setf (gethash key taken) t)))))))

(defun %check-path-items (fragments)
  "A path item under paths has operations of its own and no $ref: what a $ref
brought would be published and never compared."
  (dolist (fragment fragments)
    (dolist (path (%entries-of (%fragment-document fragment) "paths"))
      (let ((capability (%fragment-capability fragment))
            (pointer (%pointer "/paths" (car path))))
        (when (%member? (cdr path) "$ref")
          (%compose-fault :path-without-operations capability (%pointer pointer "$ref")))
        (unless (%item-operations (cdr path))
          (%compose-fault :path-without-operations capability pointer))))))

;;; The units the composed document is made of

(defstruct (%unit (:constructor %unit (capability pointer name value role &optional kind))
                  (:copier nil))
  "One piece of the composed document: a root member, a tag, a path or a
component, of the base (CAPABILITY is NIL) or of a fragment. POINTER is its
place in the composed document, NAME its member name or NIL for an element,
VALUE its value, ROLE what VALUE is to %SCAN and KIND the component section a $ref
of VALUE itself must name, or NIL. A unit of role :NAME is the name of a
component section of the base and has no value of its own."
  (capability nil :read-only t)
  (pointer "" :read-only t)
  (name nil :read-only t)
  (value nil :read-only t)
  (role :object :read-only t)
  (kind nil :read-only t))

(defun %tag-units (capability tags start)
  "The units of the array TAGS, the first of which stands at index START."
  (nlet next ((index (1- (length tags))) (units '()))
    (if (minusp index)
        units
        (next (1- index)
              (cons (%unit capability (%pointer "/tags" (+ start index)) nil (svref tags index)
                           :object)
                    units)))))

(defun %all-tag-units (base-document fragments)
  (let ((base-tags (%tags-of base-document)))
    (nlet next ((rest fragments)
                (start (length base-tags))
                (found (list (%tag-units nil base-tags 0))))
      (if (endp rest)
          (alexandria:mappend #'identity (nreverse found))
          (let ((tags (%tags-of (%fragment-document (first rest)))))
            (next (cdr rest)
                  (+ start (length tags))
                  (cons (%tag-units (%fragment-capability (first rest)) tags start) found)))))))

(defun %path-unit (capability path item)
  (%unit capability (%pointer "/paths" path) path item :object "pathItems"))

(defun %base-path-units (base-document)
  (mapcar (lambda (member) (%path-unit nil (car member) (cdr member)))
          (%entries-of base-document "paths")))

(defun %fragment-path-units (fragments)
  "The units of the paths of FRAGMENTS at their composed paths."
  (alexandria:mappend
   (lambda (fragment)
     (let ((mount (%placed-mount fragment)))
       (mapcar (lambda (member)
                 (%path-unit (%fragment-capability fragment)
                             (concatenate 'string mount (car member))
                             (cdr member)))
               (%entries-of (%fragment-document fragment) "paths"))))
   fragments))

(defun %section-role (section)
  (cond ((string= section "schemas") :schema)
        ((string= section "examples") :example)
        ((string= section "callbacks") :callback)
        ((string= section "links") :link)
        (t :object)))

(defun %component-units (capability section entries)
  (mapcar (lambda (entry)
            (%unit capability (%pointer "/components" section (car entry)) (car entry) (cdr entry)
                   (%section-role section) section))
          entries))

(defun %section-names (base-document fragments)
  "The sections of the composed components: the base's in its order, then
those only FRAGMENTS have in the order of *COMPONENT-SECTIONS*."
  (let ((of-base (mapcar #'car (%entries-of base-document "components"))))
    (append of-base
            (remove-if-not
             (lambda (section)
               (and (not (member section of-base :test #'string=))
                    (some (lambda (fragment)
                            (nth-value 1 (json-object-get
                                          (or (%get (%fragment-document fragment) "components")
                                              (konbini.lib.json:json-object))
                                          section)))
                          fragments)))
             *component-sections*))))

(defun %section-units (base-document fragments section)
  "The units of the component section SECTION: its name, when the base has
it, the base's entries and then each fragment's."
  (multiple-value-bind (value present?)
      (json-object-get (values (%get base-document "components")) section)
    (append
     (if present?
         (list (%unit nil (%pointer "/components" section) section nil :name))
         '())
     (%component-units nil section (%entries-of value))
     (alexandria:mappend
      (lambda (fragment)
        (%component-units (%fragment-capability fragment) section
                          (%entries-of (%fragment-document fragment) "components" section)))
      fragments))))

;;; The responses the composer adds

(defun %called-for? (fact operation)
  "True when OPERATION, of a route manifest, has the FACT of +ADDED-RESPONSES+."
  (ecase fact
    (:always t)
    (:authenticated-or-budgeted
     (or (eq :required (operation-authentication operation))
         (not (eq :none (operation-budget operation)))))
    (:json-kind (and (member (operation-kind operation) '(:normal :administration)) t))
    (:body (not (eq :none (operation-body operation))))
    (:validator (eq :required (operation-validator operation)))))

(defun %added-members (operation)
  "The members (STATUS . REFERENCE) the responses of an operation of a route
manifest are given."
  (mapcan (lambda (row)
            (destructuring-bind (status component fact) row
              (if (%called-for? fact operation)
                  (list (cons status
                              (konbini.lib.json:json-object
                               "$ref" (concatenate 'string "#/components/responses/" component))))
                  '())))
          +added-responses+))

(defun %with-responses (operation added)
  "The operation object OPERATION with ADDED after its responses. Responses
that are no object are left as they are, for the structure to refuse."
  (let ((members (json-object-members operation)))
    (multiple-value-bind (responses present?) (json-object-get operation "responses")
      (konbini.lib.json:json-object-from-alist
       (cond ((not present?)
              (append members
                      (list (cons "responses" (konbini.lib.json:json-object-from-alist added)))))
             ((json-object? responses)
              (mapcar (lambda (member)
                        (if (string= (car member) "responses")
                            (cons (car member)
                                  (konbini.lib.json:json-object-from-alist
                                   (append (json-object-members responses) added)))
                            member))
                      members))
             (t members))))))

(defun %completed-unit (unit routes)
  "The path unit UNIT of a fragment with the responses added to its
operations. ROUTES maps (METHOD . PATH) to the route's operation."
  (let ((path (%unit-name unit)))
    (%path-unit
     (%unit-capability unit)
     path
     (konbini.lib.json:json-object-from-alist
      (mapcar (lambda (member)
                (if (member (car member) *methods* :test #'string=)
                    (cons (car member)
                          (%with-responses (cdr member)
                                           (%added-members
                                            (gethash (cons (car member) path) routes))))
                    member))
              (json-object-members (%unit-value unit)))))))

(defun %route-operations (table)
  "A table from (METHOD . PATH), strings, to the operation of each route."
  (let ((operations (make-hash-table :test 'equal)))
    (dolist (route (route-table-routes table) operations)
      (setf (gethash (cons (string-downcase (symbol-name (route-method route)))
                           (route-path-template route))
                     operations)
            (route-operation route)))))

;;; The rules after the comparison that look at the fragments

(defun %check-owned-statuses (fragments)
  (%map-operations
   (lambda (fragment path method operation)
     (dolist (response (%entries-of operation "responses"))
       (when (assoc (car response) +added-responses+ :test #'string=)
         (%compose-fault :composer-owned-status (%fragment-capability fragment)
                         (%pointer "/paths" path method "responses" (car response))
                         (car response)))))
   fragments))

(defun %secured? (security schemes)
  "True when SECURITY is one or more alternatives, each of one scheme that
SCHEMES names, with no scopes, and no scheme twice."
  (and (json-array? security)
       (plusp (length security))
       (let ((named (make-hash-table :test 'equal)))
         (every (lambda (requirement)
                  (and (json-object? requirement)
                       (trivia:ematch (json-object-members requirement)
                         ((list (cons name scopes))
                          (and (%member? schemes name)
                               (json-array? scopes)
                               (zerop (length scopes))
                               (not (gethash name named))
                               (setf (gethash name named) t)))
                         (_ nil))))
                security))))

(defun %alternatives-of (security)
  "The names of the schemes of SECURITY, one that is %SECURED?, in its order."
  (map 'list (lambda (requirement) (car (first (json-object-members requirement)))) security))

(defun %security-fits? (security schemes principal)
  "True when SECURITY offers what an operation for PRINCIPAL takes, and no more:
for :SESSION, the session scheme of SCHEMES alone; for :ANY, every scheme, each
an alternative of its own."
  (and (%secured? security schemes)
       (let ((offered (%alternatives-of security)))
         (ecase principal
           (:session (and (endp (rest offered))
                          (equal (first offered) (%session-scheme-name (json-object-members schemes)))))
           (:any (= (length offered) (length (json-object-members schemes))))))))

(defun %check-security (fragments routes schemes)
  (%map-operations
   (lambda (fragment path method operation)
     (let ((capability (%fragment-capability fragment))
           (pointer (%pointer "/paths" path method))
           (route (gethash (cons method (concatenate 'string (%placed-mount fragment) path))
                           routes)))
       (multiple-value-bind (security present?) (json-object-get operation "security")
         (unless present?
           (%compose-fault :security-mismatch capability pointer))
         (unless (ecase (operation-authentication route)
                   (:required (%security-fits? security schemes (operation-principal route)))
                   (:none (and (json-array? security) (zerop (length security)))))
           (%compose-fault :security-mismatch capability (%pointer pointer "security"))))))
   fragments))

;;; The manifest's facts against the documented request

(defstruct (%request (:constructor %request
                         (capability pointer path operation route parameters documents shared-key))
                     (:copier nil))
  "A fragment's operation and what it is compared with: POINTER its place in
the fragment, PATH its composed path, ROUTE the operation of its route,
PARAMETERS its parameters and DOCUMENTS the documents whose components a
reference of it may name, those of its capability's fragments and then the base.
SHARED-KEY is the base's parameter of an idempotency key, or NIL when it has none."
  (capability "" :read-only t)
  (pointer "" :read-only t)
  (path "" :read-only t)
  (operation nil :read-only t)
  (route nil :read-only t)
  (parameters '() :read-only t)
  (documents '() :read-only t)
  (shared-key nil :read-only t))

(defun %referred (value section documents)
  "VALUE, or, when it is a reference, what it names among the components of
SECTION of DOCUMENTS, following a component that is a reference itself; NIL
when that ends nowhere."
  (let ((seen (make-hash-table :test 'equal))
        (prefix (format nil "#/components/~A/" section)))
    (nlet follow ((value value))
      (if (not (and (json-object? value) (%member? value "$ref")))
          value
          (let ((reference (values (%get value "$ref"))))
            (if (or (not (%component-reference? reference section))
                    (gethash reference seen))
                nil
                (let ((key (subseq reference (length prefix))))
                  (setf (gethash reference seen) t)
                  (follow (some (lambda (document)
                                  (cdr (assoc key
                                              (%entries-of document "components" section)
                                              :test #'string=)))
                                documents)))))))))

(defun %parameter-list (value)
  (if (json-array? value) (coerce value 'list) '()))

(defun %parameters-of (item operation documents)
  "The parameters of OPERATION, of the path item ITEM, as lists (IN NAME
PARAMETER): the item's and the operation's own, which override them by name
and IN. A header name is held in lower case. One that does not resolve is
left to the reference rule."
  (let ((parameters (make-hash-table :test 'equal)))
    (dolist (given (append (%parameter-list (values (%get item "parameters")))
                           (%parameter-list (values (%get operation "parameters")))))
      (let ((parameter (%referred given "parameters" documents)))
        (when (json-object? parameter)
          (let ((name (values (%get parameter "name")))
                (in (values (%get parameter "in"))))
            (when (and (stringp name) (stringp in))
              (let ((key (if (string= in "header") (string-downcase name) name)))
                (setf (gethash (cons in key) parameters) (list in key parameter))))))))
    (alexandria:hash-table-values parameters)))

(defun %requests (fragments routes base-document)
  "A %REQUEST for each operation under the paths of FRAGMENTS, in order."
  (alexandria:mappend
   (lambda (fragment)
     (let* ((capability (%fragment-capability fragment))
            (mount (%placed-mount fragment))
            (documents (append (%documents-of capability fragments) (list base-document)))
            (shared-key (cdr (assoc "IdempotencyKey"
                                    (%entries-of base-document "components" "parameters")
                                    :test #'string=))))
       (alexandria:mappend
        (lambda (path)
          (let ((composed (concatenate 'string mount (car path))))
            (mapcar (lambda (member)
                      (%request capability
                                (%pointer "/paths" (car path) (car member))
                                composed
                                (cdr member)
                                (gethash (cons (car member) composed) routes)
                                (%parameters-of (cdr path) (cdr member) documents)
                                documents
                                shared-key))
                    (%item-operations (cdr path)))))
        (%entries-of (%fragment-document fragment) "paths"))))
   fragments))

(defun %names-in (request in)
  "The names of the parameters of REQUEST that are IN."
  (mapcan (lambda (parameter)
            (if (string= in (first parameter)) (list (second parameter)) '()))
          (%request-parameters request)))

(defun %first-difference (left right)
  "The first string, in STRING< order, that is in one of LEFT and RIGHT and
not in the other, or NIL. Neither list holds a string twice."
  (nlet next ((left (sort (copy-list left) #'string<))
              (right (sort (copy-list right) #'string<)))
    (cond ((endp left) (first right))
          ((endp right) (first left))
          ((string= (first left) (first right)) (next (rest left) (rest right)))
          ((string< (first left) (first right)) (first left))
          (t (first right)))))

(defun %query-difference (request)
  (%first-difference (%names-in request "query")
                     (konbini.lib.http:operation-query (%request-route request))))

(defun %path-difference (request)
  (%first-difference
   (%names-in request "path")
   (mapcar (lambda (segment) (subseq segment 1 (1- (length segment))))
           (remove-if-not #'%parameter-segment?
                          (uiop:split-string (%request-path request) :separator "/")))))

(defun %body-difference (request)
  "What the manifest declares of the body, when the requestBody is not it."
  (let ((operation (%request-operation request)))
    (flet ((takes? (media-type)
             (let ((body (%referred (values (%get operation "requestBody"))
                                    "requestBodies"
                                    (%request-documents request))))
               (and (json-object? body)
                    (let ((content (values (%get body "content"))))
                      (and (json-object? content) (%member? content media-type)))))))
      (ecase (operation-body (%request-route request))
        (:none (and (%member? operation "requestBody") "none"))
        (:json (and (not (takes? "application/json")) "json"))
        (:merge-patch (and (not (takes? "application/merge-patch+json")) "merge-patch"))))))

(defun %validator-difference (request)
  "\"if-match\" when the If-Match header parameter is not what the manifest
declares: required and there, or not there at all."
  (let ((found (find-if (lambda (parameter)
                          (and (string= "header" (first parameter))
                               (string= "if-match" (second parameter))))
                        (%request-parameters request))))
    (ecase (operation-validator (%request-route request))
      (:required (and (not (and found (eq :true (values (%get (third found) "required")))))
                      "if-match"))
      (:none (and found "if-match")))))

(defun %key-parameter (request)
  "The Idempotency-Key header parameter of REQUEST, with its references followed, or NIL."
  (third (find-if (lambda (parameter)
                    (and (string= "header" (first parameter))
                         (string= "idempotency-key" (second parameter))))
                  (%request-parameters request))))

(defun %takes-key? (request)
  (eq :accepted (operation-idempotency-key (%request-route request))))

(defun %idempotency-key-difference (request)
  "\"idempotency-key\" when the document has the Idempotency-Key header parameter and the
manifest declares none, or the other way round."
  (and (not (eq (%takes-key? request) (and (%key-parameter request) t)))
       "idempotency-key"))

(defun %unshared-key (request)
  "\"idempotency-key\" when the key parameter of an operation that takes a key is not
the base's own, the very object that a reference to it ends at, or when that one is
required: a client may send no key (ADR 0003)."
  (let ((found (%key-parameter request)))
    (and (%takes-key? request)
         (or (not (eq found (%request-shared-key request)))
             (eq :true (values (%get found "required"))))
         "idempotency-key")))

(defun %undocumented-conflict (request)
  "\"409\" when an operation that takes a key documents no 409, which is what a key used
for another request is answered with. The composer adds none: the operation says what
its own conflicts are."
  (and (%takes-key? request)
       (not (assoc "409" (%entries-of (%request-operation request) "responses")
                   :test #'string=))
       "409"))

(defun %check-facts (requests)
  "Each rule looks at every operation before the next does."
  (dolist (rule (list (cons :query-mismatch #'%query-difference)
                      (cons :path-parameter-mismatch #'%path-difference)
                      (cons :body-mismatch #'%body-difference)
                      (cons :validator-mismatch #'%validator-difference)
                      (cons :idempotency-key-mismatch #'%idempotency-key-difference)
                      (cons :idempotency-key-not-shared #'%unshared-key)
                      (cons :idempotency-key-without-conflict #'%undocumented-conflict)))
    (destructuring-bind (reason . difference) rule
      (dolist (request requests)
        (let ((detail (funcall difference request)))
          (when detail
            (%compose-fault reason (%request-capability request) (%request-pointer request)
                            detail)))))))

(defun %check-added-supplied (base-document)
  (dolist (row +added-responses+)
    (let ((component (second row)))
      (unless (%member? (%get (%get base-document "components") "responses") component)
        (%compose-fault :missing-component nil
                        (%pointer "/components/responses" component) component)))))

;;; The composed document

(defun %versioned (info version)
  "The info object INFO with VERSION as its version."
  (let ((members (json-object-members info)))
    (konbini.lib.json:json-object-from-alist
     (if (%member? info "version")
         (mapcar (lambda (member)
                   (if (string= (car member) "version") (cons "version" version) member))
                 members)
         (append members (list (cons "version" version)))))))

(defun %unit-members (units)
  (mapcar (lambda (unit) (cons (%unit-name unit) (%unit-value unit))) units))

(defun %composed-components (base-document sections)
  "The Components Object of SECTIONS, conses (NAME . UNITS). A section of the
base that is no object is kept, for the structure to refuse."
  (konbini.lib.json:json-object-from-alist
   (mapcar (lambda (section)
             (destructuring-bind (name . units) section
               (multiple-value-bind (value present?)
                   (json-object-get (values (%get base-document "components")) name)
                 (cons name
                       (if (and present? (not (json-object? value)))
                           value
                           (konbini.lib.json:json-object-from-alist
                            (%unit-members
                             (remove :name units :key #'%unit-role))))))))
           sections)))

(defun %composed-document (base-document version tags paths sections)
  "The root: the base's members in its order, then tags when only the
fragments have them."
  (let ((members
          (mapcar (lambda (member)
                    (destructuring-bind (name . value) member
                      (cons name
                            (cond ((string= name "info") (%versioned value version))
                                  ((string= name "tags")
                                   (konbini.lib.json:json-array-from-list (mapcar #'%unit-value tags)))
                                  ((string= name "paths")
                                   (konbini.lib.json:json-object-from-alist (%unit-members paths)))
                                  ((string= name "components")
                                   (%composed-components base-document sections))
                                  (t value)))))
                  (json-object-members base-document))))
    (konbini.lib.json:json-object-from-alist
     (if (or (%member? base-document "tags") (endp tags))
         members
         (append members
                 (list (cons "tags" (konbini.lib.json:json-array-from-list
                                     (mapcar #'%unit-value tags)))))))))

(defun %units-in-order (document tags paths sections)
  "Every unit of DOCUMENT in the order of the rules: the base's and then each
capability's, each in the order of the document."
  (let ((root (mapcan (lambda (member)
                        (destructuring-bind (name . value) member
                          (if (member name '("tags" "paths" "components") :test #'string=)
                              '()
                              (list (%unit nil (%pointer "" name) name value :object)))))
                      (json-object-members document))))
    (stable-sort (append root
                         (copy-list tags)
                         (copy-list paths)
                         (alexandria:mappend (lambda (section) (copy-list (cdr section))) sections))
                 #'string<
                 :key (lambda (unit) (or (%unit-capability unit) "")))))

(defun %owner (units pointer)
  "Two values: the capability of the unit of UNITS that holds POINTER, and the
unit's position, which orders the places. A place no unit holds is the base's
and comes first."
  (nlet next ((rest units) (position 0))
    (if (endp rest)
        (values nil -1)
        (let* ((unit (first rest))
               (at (%unit-pointer unit)))
          (if (and (not (eq :name (%unit-role unit)))
                   (uiop:string-prefix-p at pointer)
                   (or (= (length at) (length pointer))
                       (char= #\/ (char pointer (length at)))))
              (values (%unit-capability unit) position)
              (next (rest rest) (1+ position)))))))

;;; References and Schema Objects
;;;
;;; %SCAN walks a value by the roles of %CHECK-WHEREVER (checks.lisp) and
;;; conses on FOUND, last first, an event for each reference and each Schema
;;; Object:
;;;
;;;   (:REF HOLDER REFERENCE EDGE? KIND)  HOLDER the pointer of the object that
;;;       holds it, EDGE? true for a $ref, and KIND the component section its
;;;       position calls for, NIL where it calls for none and :SCHEMA for what
;;;       CHECK-SCHEMA judges (a $ref inside a Schema Object, a mapping).
;;;   (:OPERATION-REF HOLDER REFERENCE)   the operationRef of a Link Object.
;;;   (:OPERATION-ID HOLDER IDENTIFIER)   the operationId of a Link Object.
;;;   (:SCHEMA POINTER)                   a Schema Object.
;;;
;;; KIND, as an argument, is that of the $ref of the object walked, or of the
;;; objects of the map or array walked. Beyond %CHECK-WHEREVER's data, a
;;; security requirement, the scopes of a flow and the parameters and request
;;; body of a Link Object are data here: their member names are no keywords.
;;; Inside a Schema Object no other is looked for: CHECK-SCHEMA judges what is
;;; in it.

(defun %scan (value pointer role kind in-schema? found)
  (cond ((json-object? value)
         (reduce (lambda (found member)
                   (%scan-member (car member) (cdr member) pointer role kind in-schema? found))
                 (json-object-members value)
                 :initial-value found))
        ((json-array? value)
         (nlet next ((index 0) (found found))
           (if (= index (length value))
               found
               (next (1+ index)
                     (%scan (svref value index) (%pointer pointer index) role kind in-schema?
                            found)))))
        (t found)))

(defun %scan-mapping (mapping pointer found)
  (reduce (lambda (found member) (cons (list :ref pointer (cdr member) nil :schema) found))
          (%entries-of mapping)
          :initial-value found))

(defun %member-kind (name)
  "The section a $ref must name at the value of the keyword NAME, or at what
the map or array under it holds; NIL when the position calls for none."
  (cond ((member name '("responses" "parameters" "headers" "examples" "links" "callbacks")
                 :test #'string=)
         name)
        ((string= name "requestBody") "requestBodies")))

(defun %scan-member (name item pointer role kind in-schema? found)
  "What %SCAN finds in the member NAME of value ITEM of the object at POINTER."
  (let ((here (%pointer pointer name)))
    (flet ((walk (role kind) (%scan item here role kind in-schema? found))
           (reference (kind)
             (cons (list :ref pointer item t (if in-schema? :schema kind)) found))
           (reference? () (and (string= name "$ref") (stringp item)))
           (link? (keyword) (and (eq role :link) (string= name keyword) (stringp item))))
      (ecase role
        ((:object :link :example :discriminator)
         (cond ((and (eq role :example) (string= name "value")) found)
               ((and (eq role :discriminator) (string= name "mapping"))
                (%scan-mapping item here found))
               ((and (eq role :link) (member name '("parameters" "requestBody") :test #'string=))
                found)
               ((member name '("security" "scopes") :test #'string=) found)
               ((reference?) (reference kind))
               ((link? "operationRef") (cons (list :operation-ref pointer item) found))
               ((link? "operationId") (cons (list :operation-id pointer item) found))
               ((and (string= name "schema") (not in-schema?))
                (%scan item here :object nil t (cons (list :schema here) found)))
               (t (let ((inner (%member-role name item)))
                    (cond ((null inner) found)
                          ((string= name "links") (walk :links (%member-kind name)))
                          (t (walk inner (%member-kind name))))))))
        ;; a map of names: a $ref of the map itself has no section
        ((:names :callbacks :examples :links)
         (if (reference?)
             (reference nil)
             (walk (ecase role
                     (:names :object)
                     (:callbacks :callback)
                     (:examples :example)
                     (:links :link))
                   kind)))
        (:callback
         (if (reference?)
             (reference kind)
             (walk :object "pathItems")))))))

(defun %events (units)
  "The events of UNITS, in their order."
  (nreverse
   (reduce (lambda (found unit)
             (let ((value (%unit-value unit))
                   (pointer (%unit-pointer unit)))
               (case (%unit-role unit)
                 (:name found)
                 (:schema (%scan value pointer :object nil t
                                 (cons (list :schema pointer) found)))
                 (t (%scan value pointer (%unit-role unit) (%unit-kind unit) nil found)))))
           units
           :initial-value '())))

(defun %check-resolved (document units events)
  "Every reference names something in DOCUMENT, and every operationId of a
link an operation of it."
  (let ((identifiers (make-hash-table :test 'equal)))
    (dolist (found (%document-identifiers document))
      (setf (gethash (car found) identifiers) t))
    (flet ((require! (there? holder detail)
             (unless there?
               (%compose-fault :unresolved-reference (values (%owner units holder)) holder
                               detail))))
      (dolist (event events)
        (trivia:ematch event
          ((list :ref holder reference _ _)
           (require! (nth-value 1 (%resolve document (subseq reference 1))) holder reference))
          ((list :operation-id holder id)
           (require! (gethash id identifiers) holder id))
          ((list :operation-ref _ _))
          ((list :schema _)))))))

(defun %component-reference? (reference section)
  "True when REFERENCE is #/components/SECTION/ and one key."
  (let ((prefix (format nil "#/components/~A/" section)))
    (and (uiop:string-prefix-p prefix reference)
         (> (length reference) (length prefix))
         (not (find #\/ reference :start (length prefix))))))

(defun %check-reference-kinds (units events)
  "A $ref outside a Schema Object names a component of the section its
position calls for, and a fragment's link has no operationRef: one that held
would have to hold the mount."
  (dolist (event events)
    (flet ((refuse (holder reference)
             (%compose-fault :wrong-reference-kind (values (%owner units holder)) holder
                             reference)))
      (trivia:ematch event
        ((list :ref holder reference _ kind)
         (unless (or (eq kind :schema)
                     (and kind (%component-reference? reference kind)))
           (refuse holder reference)))
        ((list :operation-ref holder reference)
         (when (%owner units holder)
           (refuse holder reference)))
        ((list :operation-id _ _))
        ((list :schema _))))))

(defun %ringed (edges)
  "A table of the nodes of EDGES, from a pointer to the pointer it refers to,
that stand on a ring. A node with no edge ends a chain. Each node is walked
once."
  (let ((states (make-hash-table :test 'equal))
        (ringed (make-hash-table :test 'equal)))
    (dolist (start (alexandria:hash-table-keys edges) ringed)
      (nlet follow ((at start) (walked '()))
        (multiple-value-bind (target edge?) (gethash at edges)
          (cond ((and edge? (not (gethash at states)))
                 (setf (gethash at states) :open)
                 (follow target (cons at walked)))
                (t
                 (when (eq :open (gethash at states))
                   ;; the ring is what was walked since AT
                   (dolist (node (ldiff walked (rest (member at walked :test #'string=))))
                     (setf (gethash node ringed) t)))
                 (dolist (node walked)
                   (setf (gethash node states) :done)))))))))

(defun %schema-faults (document events)
  "The conses (REASON . POINTER) of the Schema Objects of EVENTS that
CHECK-SCHEMA refuses, in their order."
  (mapcan (lambda (event)
            (trivia:ematch event
              ((list :schema pointer)
               (handler-case (progn (check-schema document pointer :fragment) '())
                 (schema-invalid (condition)
                   (list (cons (schema-invalid-reason condition)
                               (schema-invalid-pointer condition))))))
              (_ '())))
          events))

(defun %fault-first (reason units candidates)
  "Signals REASON for the first of CANDIDATES, lists (POINTER DETAIL), by the
place of its pointer; of those of one place, the first given. None is no
fault."
  (unless (endp candidates)
    (destructuring-bind (pointer detail)
        (reduce (lambda (first other)
                  (if (< (nth-value 1 (%owner units (first other)))
                         (nth-value 1 (%owner units (first first))))
                      other
                      first))
                candidates)
      (%compose-fault reason (values (%owner units pointer)) pointer detail))))

(defun %check-rings (units events faults)
  "A ring of $ref alone, or one CHECK-SCHEMA found (FAULTS)."
  (let ((edges (make-hash-table :test 'equal)))
    (dolist (event events)
      (trivia:ematch event
        ((list :ref holder reference t _)
         (setf (gethash holder edges) (subseq reference 1)))
        (_ '())))
    (let ((ringed (%ringed edges)))
      (%fault-first
       :reference-cycle units
       (append (mapcan (lambda (event)
                         (trivia:ematch event
                           ((list :ref holder reference t _)
                            (if (gethash holder ringed) (list (list holder reference)) '()))
                           (_ '())))
                       events)
               (mapcan (lambda (fault)
                         (if (eq :reference-loop (car fault)) (list (list (cdr fault) nil)) '()))
                       faults))))))

(defun %check-profile (units faults)
  (%fault-first
   :schema-outside-profile units
   (mapcan (lambda (fault)
             (if (eq :reference-loop (car fault))
                 '()
                 (list (list (cdr fault) (string-downcase (symbol-name (car fault)))))))
           faults)))

;;; Service names, deployment details and structure

(defun %first-fault (text-fault member-fault value pointer)
  "The first fault of VALUE, at POINTER, or NIL. TEXT-FAULT is called with each
member name and string value and MEMBER-FAULT with the name, the value and the
pointer of each member; what either answers that is not NIL is the fault.
TEXT-FAULT's answer is given as (POINTER . ANSWER), MEMBER-FAULT's as it is."
  (flet ((at (text place)
           (let ((found (funcall text-fault text)))
             (and found (cons place found)))))
    (cond ((stringp value) (at value pointer))
          ((json-object? value)
           (some (lambda (member)
                   (destructuring-bind (name . item) member
                     (let ((here (%pointer pointer name)))
                       (or (at name here)
                           (funcall member-fault name item here)
                           (%first-fault text-fault member-fault item here)))))
                 (json-object-members value)))
          ((json-array? value)
           (nlet next ((index 0))
             (if (= index (length value))
                 nil
                 (or (%first-fault text-fault member-fault (svref value index)
                                   (%pointer pointer index))
                     (next (1+ index)))))))))

(defun %first-unit-fault (units text-fault member-fault)
  "Two values: the first fault, as %FIRST-FAULT, of UNITS, their names
included, and the capability of its unit; or NIL."
  (nlet next ((rest units))
    (if (endp rest)
        nil
        (let* ((unit (first rest))
               (name (%unit-name unit))
               (found (and name (funcall text-fault name)))
               (fault (if found
                          (cons (%unit-pointer unit) found)
                          (%first-fault text-fault member-fault
                                        (%unit-value unit) (%unit-pointer unit)))))
          (if fault
              (values fault (%unit-capability unit))
              (next (cdr rest)))))))

(defun %check-service-names (units)
  (multiple-value-bind (fault capability)
      (%first-unit-fault units #'%service-name-in? (constantly nil))
    (when fault
      (%compose-fault :service-name capability (car fault)))))

(defparameter *deployment-marks* '("KONBINI_" "env:" "file:/")
  "What no name or string of the published document holds: an environment name,
and the two forms of a secret reference, the second a path too (ADR 0008).
Never modified.")

(defun %deployment-mark (text)
  "The mark of *DEPLOYMENT-MARKS* that TEXT holds, or NIL."
  (find-if (lambda (mark) (search mark text)) *deployment-marks*))

(defun %external-url-fault (name value pointer)
  "The fault of the member NAME of VALUE at POINTER when it is an externalDocs
object with a url that does not begin https://."
  (when (and (string= name "externalDocs") (json-object? value))
    (multiple-value-bind (url present?) (json-object-get value "url")
      (when (and present?
                 (not (and (stringp url) (uiop:string-prefix-p "https://" url))))
        (cons (%pointer pointer "url") "externalDocs")))))

(defun %check-deployment-details (units)
  "\"The canonical document does not contain environment names, absolute
listener URLs, database paths, ... secret references\"."
  (multiple-value-bind (fault capability)
      (%first-unit-fault units #'%deployment-mark #'%external-url-fault)
    (when fault
      (%compose-fault :deployment-detail capability (car fault) (cdr fault)))))

(defun %check-composed-structure (document units)
  (handler-case (check-structure document)
    (structure-invalid (condition)
      (let ((pointer (document-invalid-pointer condition)))
        (%compose-fault :structure (values (%owner units pointer)) pointer
                        (document-invalid-detail condition))))))

(defun %fresh (value)
  "A copy of VALUE that shares no object, array or string with it."
  (cond ((json-object? value)
         (konbini.lib.json:json-object-from-alist
          (mapcar (lambda (member) (cons (car member) (%fresh (cdr member))))
                  (json-object-members value))))
        ((json-array? value) (map 'simple-vector #'%fresh value))
        ((stringp value) (copy-seq value))
        (t value)))

(defun compose (base fragments mounts table &key version groups)
  "The composed public document, a fresh transport value, of BASE (a BASE of
CHECK-BASE), FRAGMENTS (a proper list of FRAGMENTs of CHECK-FRAGMENT, one for
each enabled capability, in any order), MOUNTS (a KONBINI.LIB.HTTP:MOUNT-MAP)
and TABLE (the ROUTE-TABLE composed from those mounts and the enabled
providers' manifests). VERSION is the application's build version, a string
that is not empty, and becomes /info/version. GROUPS, a list like FRAGMENTS, holds
the administrative fragment of each capability that contributes a group: its
paths stand below KONBINI.LIB.HTTP:GROUP-MOUNT-OF of its capability, and nothing
in it says that it is one. Below, a fragment is one of either list. Anything else is a TYPE-ERROR
by CHECK-TYPE. No argument is changed, and the answer shares no object or
array with them that a caller could change through it.

The answer does not depend on the order of FRAGMENTS or of GROUPS. The order of
capabilities is ascending (STRING<), and the two fragments of one capability are in
the order ordinary, administrative. It is built so:

  1. The root is the base's members in the base's order, with info/version
     replaced. A fragment's marker and its capability member are left out.
  2. tags: the base's, then each fragment's in ascending order of capability
     (STRING<), each in its own order.
  3. paths: the base's three, then each fragment's in that order of
     capabilities and its own order, each path being the capability's mount, or
     its group's, followed by the fragment's relative path.
  4. components: for each section in the base's order, then any section only
     fragments have in the order of *COMPONENT-SECTIONS*, the base's entries
     and then each fragment's in that order of capabilities.
  5. To each operation under a fragment's paths the responses of
     +ADDED-RESPONSES+ that its route's operation calls for are added, each
     as {\"$ref\": \"#/components/responses/<COMPONENT>\"}, after the
     operation's own responses, in the order of +ADDED-RESPONSES+. The base's
     own three paths are given none.

It signals COMPARISON-FAILED, as COMPARE-ROUTES does, when the triples of
TABLE-TRIPLES and those of the fragments' operations at their composed
paths are not the same set: this is checked before any fault of step 5 or
later, since step 5 needs each operation's route.

Otherwise it signals COMPOSITION-FAILED with the first fault, in this order
of rules. Within a rule, the rules up to the comparison, and those it is
followed by up to :MISSING-COMPONENT, go through the fragments in the order of
capabilities, each in its own order, the base first where it is looked at. The rules from :UNRESOLVED-REFERENCE on
go through the composed document: the base's root members, its tags, its paths
and its components, and then each capability's tags, paths and components.
CAPABILITY is the fragment's where one is to blame.

The caller owns step 1 of ADR 0008: one fragment for each enabled provider,
its capability the provider's (the plan's WP19), and one more for a provider's group. The operations of callbacks
are requests the application sends: they have no route, are given no added
responses, may write those statuses, and their security, parameters and bodies
are not compared.
:MOUNT-IN-PATH and :MISSING-COMPONENT cannot be reached
through CHECK-FRAGMENT and CHECK-BASE as they stand and are kept as guards.

  :DUPLICATE-CAPABILITY     two fragments of one capability in FRAGMENTS, or in
                            GROUPS. Detail: it.
  :UNMOUNTED-CAPABILITY     a fragment whose capability MOUNTS does not bind, or
                            one of GROUPS when it does not bind :ADMIN.
                            (Capabilities are keywords in MOUNTS and strings
                            in fragments: \"archives\" is :ARCHIVES.)
  :MOUNT-IN-PATH            a fragment's relative path that holds, as whole
                            segments in a row, the path of any mount of
                            MOUNTS. Pointer: the path's, in the fragment.
  :DUPLICATE-TAG            a tag name the base or an earlier fragment has,
                            whether or not the two tags are equal: tags are
                            never merged. Detail: the name.
  :DUPLICATE-COMPONENT      a component key its section already has: the two
                            fragments of one capability share the prefix.
                            Detail: the key.
  :DUPLICATE-OPERATION-ID   an operationId an earlier operation has,
                            anywhere: paths, the base's included, and the
                            path items and callbacks of components. Detail:
                            the identifier.
  :DUPLICATE-PATH           two composed paths of one structural key
                            (PLACE-KEY, in compare.lisp). Detail: the later
                            path.
  :PATH-WITHOUT-OPERATIONS  a fragment's path item under paths that has a $ref
                            member, or no member that is a method. Pointer:
                            the path, in the fragment, with /$ref when that is
                            the cause.
  (the comparison stands here)
  :BAD-RESPONSE-KEY         a response key of an operation, the base's and
                            callbacks' included, that is not three decimal
                            digits: 4XX, 5XX and default name no status.
                            Detail: the key. Pointer: of the response, in its
                            own document.
  :COMPOSER-OWNED-STATUS    a fragment's operation writes a response whose
                            status is in +ADDED-RESPONSES+. Detail: the
                            status. Pointer: in the fragment.
  :SECURITY-MISMATCH        a fragment's operation whose security does not
                            say what its route's operation declares. With
                            authentication :REQUIRED: a security member that
                            is a non-empty array of objects, each with exactly
                            one member, whose name is a key of the base's
                            securitySchemes and whose value is the empty
                            array, no scheme named twice. Which schemes, the
                            operation's principal says (ADR 0008, \"Route
                            manifest and coverage gate\"): with :ANY every
                            scheme of the base; with :SESSION the session's
                            alone, the base's one scheme whose type is apiKey
                            and whose in is cookie. With :NONE: a
                            security member that is the empty array. A missing
                            security member is this fault either way.

The next four compare a fragment's operation with its route's. Its parameters
are those of its path item and its own, which override them by name and in; a
parameter that is a reference is followed through the parameter components of
the fragments of its capability and of the base, and one that ends nowhere there is not counted
(:UNRESOLVED-REFERENCE's, when it names nothing at all). Each has the
operation's pointer in the fragment.

  :QUERY-MISMATCH           the names of the `in: query` parameters are not
                            those of OPERATION-QUERY. Detail: the first name,
                            in STRING< order, that is in one and not the
                            other.
  :PATH-PARAMETER-MISMATCH  the names of the `in: path` parameters are not
                            those of the parameters of the composed path.
                            Detail: likewise.
  :BODY-MISMATCH            OPERATION-BODY :NONE with a requestBody member;
                            :JSON without a requestBody, its own or the
                            component of its capability's fragments or the base it
                            refers to, whose content has application/json; :MERGE-PATCH
                            without one that has application/merge-patch+json.
                            Detail: \"none\", \"json\" or \"merge-patch\".
  :VALIDATOR-MISMATCH       OPERATION-VALIDATOR :REQUIRED without an
                            `in: header` parameter If-Match (in any case) that
                            is required: true; or :NONE with such a parameter,
                            required or not. Detail: \"if-match\".
  :IDEMPOTENCY-KEY-MISMATCH OPERATION-IDEMPOTENCY-KEY :ACCEPTED, which is the
                            operation's idempotency stage, without an
                            `in: header` parameter Idempotency-Key (in any
                            case), or :NONE with one.
                            Detail: \"idempotency-key\".
  :IDEMPOTENCY-KEY-NOT-SHARED  the key parameter of an operation that takes a
                            key is not the base's component IdempotencyKey,
                            referred to through any number of components, but
                            one written out; or the base's is required: true,
                            and a client may send no key.
                            Detail: \"idempotency-key\".
  :IDEMPOTENCY-KEY-WITHOUT-CONFLICT  an operation that takes a key documents
                            no 409, the answer to a key used for another
                            request. Detail: \"409\".
  :MISSING-COMPONENT        the base lacks a response component of
                            +ADDED-RESPONSES+. Detail: its key. (CHECK-BASE
                            requires them; this holds for a BASE made
                            before that.)
  :UNRESOLVED-REFERENCE     a $ref, or a discriminator mapping's value,
                            anywhere outside data, whose pointer names
                            nothing in the composed document; or the
                            operationId of a Link Object that is no operation's
                            of it. Detail: the reference or the identifier.
                            Pointer: of the object holding it, in the composed
                            document, as for all that follow.
  :WRONG-REFERENCE-KIND     a $ref outside a Schema Object that is not
                            #/components/<section>/<key>, <section> the one
                            its position calls for: responses, parameters,
                            requestBodies, headers, examples, links, callbacks
                            or pathItems; or stands where none is called for.
                            And a fragment's operationRef: a right one would
                            have to hold the mount. Detail: the reference.
  :REFERENCE-CYCLE          a ring of references that can never end: one
                            that leads from a component back to itself
                            through $ref alone, of any section; or a ring of
                            in-place schema keywords, which CHECK-SCHEMA
                            calls :REFERENCE-LOOP. A schema that reaches
                            itself through properties or items is no cycle
                            (the owner's reading, 2026-12-27).
  :SCHEMA-OUTSIDE-PROFILE   a Schema Object that CHECK-SCHEMA refuses under
                            :FRAGMENT for any other reason. Detail: the
                            reason's name in lower case. Every Schema Object
                            is judged, used or not: each entry of
                            components/schemas, and each `schema` of a
                            parameter, a header and a media type, wherever
                            those stand (paths, components, callbacks).
  :SERVICE-NAME             a member name or a string value anywhere in the
                            composed document, data included, that holds a
                            name of *SERVICE-NAMES* in any case. Pointer: of
                            the member or the value.
  :DEPLOYMENT-DETAIL        a member name or a string value anywhere in the
                            composed document, data included, that holds
                            KONBINI_, env: or file:/; or a member externalDocs
                            that is an object whose url does not begin https://.
                            Detail: \"KONBINI_\", \"env:\", \"file:/\" or
                            \"externalDocs\". Pointer: of the member or the
                            string.
  :STRUCTURE                CHECK-STRUCTURE refuses the composed document.
                            Pointer: the place; detail: the schema pointer."
  (check-type base base)
  (check-type fragments (satisfies %fragment-list?))
  (check-type groups (satisfies %fragment-list?))
  (check-type mounts mount-map)
  (check-type table route-table)
  (check-type version (satisfies %build-version?))
  (let ((root (%base-document base))
        (ordered (%in-order fragments groups mounts)))
    (%check-compose-capabilities fragments groups ordered)
    (%check-mounts-in-paths ordered mounts)
    (%check-compose-tags root ordered)
    (%check-component-keys root ordered)
    (%check-identifiers root ordered)
    (%check-places ordered)
    (%check-path-items ordered)
    (let ((paths (%fragment-path-units ordered))
          (routes (%route-operations table)))
      (compare-routes (table-triples table)
                      (document-triples
                       (konbini.lib.json:json-object
                        "paths" (konbini.lib.json:json-object-from-alist (%unit-members paths)))))
      (%check-response-keys root ordered)
      (%check-owned-statuses ordered)
      (%check-security ordered routes
                       (values (%get (%get root "components") "securitySchemes")))
      (%check-facts (%requests ordered routes root))
      (%check-added-supplied root)
      (let* ((tags (%all-tag-units root ordered))
             (all-paths (append (%base-path-units root)
                                (mapcar (lambda (unit) (%completed-unit unit routes)) paths)))
             (sections (mapcar (lambda (section)
                                 (cons section (%section-units root ordered section)))
                               (%section-names root ordered)))
             (document (%composed-document root version tags all-paths sections))
             (units (%units-in-order document tags all-paths sections))
             (events (%events units)))
        (%check-resolved document units events)
        (%check-reference-kinds units events)
        (let ((faults (%schema-faults document events)))
          (%check-rings units events faults)
          (%check-profile units faults))
        (%check-service-names units)
        (%check-deployment-details units)
        (%check-composed-structure document units)
        (%fresh document)))))
