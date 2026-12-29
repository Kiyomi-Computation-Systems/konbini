(in-package #:konbini.lib.openapi)

;;;; The checks of one capability fragment and of the base document (ADR 0008,
;;;; "Source layout and fragment profile", and "Naming, components, and
;;;; references"; AC 1 and 2). A check gives the document back in a checked
;;;; form or signals the first fault it finds, with its JSON Pointer. What
;;;; needs both documents, or every fragment, or the OpenAPI schema, is
;;;; composition's and is not looked at here.

(defstruct (fragment (:constructor %make-fragment (capability document))
                     (:copier nil)
                     (:predicate fragment?)
                     (:conc-name %fragment-))
  "A fragment that CHECK-FRAGMENT accepted. Immutable."
  (capability "" :type string :read-only t)
  (document nil :read-only t))

(defstruct (base (:constructor %make-base (document))
                 (:copier nil)
                 (:predicate base?)
                 (:conc-name %base-))
  "A base document that CHECK-BASE accepted. Immutable."
  (document nil :read-only t))

(defun fragment-capability (fragment)
  "The capability identifier FRAGMENT declares, a fresh string."
  (check-type fragment fragment)
  (copy-seq (%fragment-capability fragment)))

(defun fragment-document (fragment)
  "The konbini.lib.json value of FRAGMENT."
  (check-type fragment fragment)
  (%fragment-document fragment))

(defun base-document (base)
  "The konbini.lib.json value of BASE."
  (check-type base base)
  (%base-document base))

(defparameter *fragment-members* '("x-konbini-fragment" "capability" "tags" "paths" "components")
  "The top-level members of a fragment (\"Its top-level shape is\"). Never
modified.")

(defparameter *base-members* '("openapi" "info" "tags" "paths" "components")
  "The top-level members of the base document: openapi, info, the security
schemes and common components, its paths and the generic tags. It omits
servers. Never modified.")

(defparameter *component-sections*
  '("schemas" "responses" "parameters" "examples" "requestBodies" "headers" "callbacks" "links"
    "pathItems")
  "The Components Object maps of a fragment (\"The rule applies in every
Components Object map\"). securitySchemes is the base's: \"The application
base owns ... security schemes\". Never modified.")

(defparameter *service-names* '("koseki" "akaibu" "shimbun" "tenki")
  "The names of the services, which no public identifier holds (\"It is not
koseki, akaibu, shimbun, tenki\"; operationId \"may not contain a service or
provider name\"). Never modified.")

(defparameter *methods* '("get" "head" "post" "put" "patch" "delete")
  "The operation members of a path item: ADR 0003's methods but OPTIONS.
Never modified.")

(defparameter *base-operations*
  '(("/health" . "operational.health")
    ("/health/ready" . "operational.ready")
    ("/openapi.json" . "operational.openapi"))
  "The application-owned paths, each with the operationId of its GET (the
owner's decision 21). Never modified.")

(defparameter *base-paths* (mapcar #'car *base-operations*)
  "The application-owned paths. Never modified.")

(defparameter *base-schemas*
  '("Problem" "Uuid" "RequestId" "HealthLive" "HealthReady" "HealthNotReady")
  "The schemas the base supplies (\"The application base owns the shared
public vocabulary\"). Never modified.")

(defparameter *routing-responses* '("NotFoundResponse" "MethodNotAllowedResponse")
  "The response components with which the base describes routing's 404 and 405,
once; they are added to no operation (the owner's decision 20). Never
modified.")

(defparameter *base-responses* '("ProblemResponse" "ServiceUnavailableResponse")
  "The response components the base supplies that CHECK-BASE looks for first.
It looks for the other components of +ADDED-RESPONSES+ (compose.lisp) after
the 503's shape. Never modified.")

;;; Lists

(defun %proper-list-of? (value member?)
  "True when VALUE is a proper list of which MEMBER? holds for every element.
Ends for a circular list: the fast end goes two conses for the slow end's
one."
  (nlet walk ((slow value) (fast value))
    (cond ((null fast) t)
          ((not (and (consp fast) (funcall member? (car fast)))) nil)
          (t (let ((second (cdr fast)))
               (cond ((null second) t)
                     ((not (and (consp second) (funcall member? (car second)))) nil)
                     (t (let ((behind (cdr slow))
                              (ahead (cdr second)))
                          (if (and ahead (eq behind ahead))
                              nil
                              (walk behind ahead))))))))))

;;; Faults and pointers

(defun %token (name)
  "NAME as a JSON Pointer reference token (RFC 6901, section 3)."
  (with-output-to-string (out)
    (dotimes (index (length name))
      (case (char name index)
        (#\~ (write-string "~0" out))
        (#\/ (write-string "~1" out))
        (t (write-char (char name index) out))))))

(defun %pointer (pointer &rest names)
  "POINTER with a token for each of NAMES, strings or indexes, added."
  (format nil "~A~{/~A~}" pointer
          (mapcar (lambda (name)
                    (if (stringp name) (%token name) name))
                  names)))

(defun %fault (condition reason pointer &optional detail)
  "Signals CONDITION, FRAGMENT-INVALID or BASE-INVALID."
  (error condition :reason reason :pointer pointer :detail detail))

(defun %get (object name)
  (json-object-get object name))

(defun %member? (object name)
  (nth-value 1 (json-object-get object name)))

(defun %check-object (condition value pointer)
  (unless (json-object? value)
    (%fault condition :bad-type pointer)))

(defun %check-only (condition object pointer allowed)
  "Refuses the first member of OBJECT whose name is not among ALLOWED."
  (dolist (member (json-object-members object))
    (unless (member (car member) allowed :test #'string=)
      (%fault condition :forbidden-member (%pointer pointer (car member))))))

(defun %check-required (condition object pointer names)
  (dolist (name names)
    (unless (%member? object name)
      (%fault condition :missing-member pointer))))

(defun %service-name-in? (text)
  "True when TEXT holds a service's name, in any case."
  (some (lambda (name) (search name text :test #'char-equal)) *service-names*))

;;; References, servers and nullable, wherever they stand

(defparameter *reference-members* '("$ref" "$dynamicRef" "operationRef")
  "The members that hold a reference. Never modified.")

(defparameter *data-members* '("example" "default" "const" "enum")
  "The members whose value is data, in which no member is a keyword. Never
modified.")

(defparameter *name-maps*
  '("properties" "patternProperties" "$defs" "dependentSchemas" "dependentRequired" "headers"
    "content" "responses" "links" "variables" "encoding")
  "The members that hold a map from names, so that no member name of the map
is a keyword. callbacks, examples, mapping and the component maps are such
maps too and have rules of their own. Never modified.")

(defparameter *schema-reference-prefix* "#/components/schemas/"
  "What a discriminator mapping value begins with. Never modified.")

(defun %local-pointer? (value)
  "True when VALUE is a string that is a local JSON Pointer reference: #/ and
a pointer whose ~ is followed by 0 or 1, with no percent escape."
  (and (stringp value)
       (> (length value) 1)
       (string= "#/" value :end2 2)
       (not (find #\% value))
       (nlet next ((start 0))
         (let ((tilde (position #\~ value :start start)))
           (cond ((null tilde) t)
                 ((and (< (1+ tilde) (length value))
                       (find (char value (1+ tilde)) "01"))
                  (next (+ tilde 2)))
                 (t nil))))))

(defun %component-name-characters? (name)
  "True when NAME is a name of the OpenAPI component-key grammar."
  (and (plusp (length name))
       (every (lambda (character)
                (or (char<= #\a character #\z) (char<= #\A character #\Z)
                    (char<= #\0 character #\9) (find character ".-_")))
              name)))

(defun %schema-reference? (value)
  "True when VALUE is a local reference to a component schema."
  (and (stringp value)
       (uiop:string-prefix-p *schema-reference-prefix* value)
       (%component-name-characters? (subseq value (length *schema-reference-prefix*)))))

(defun %check-mapping (condition mapping pointer)
  "Refuses MAPPING, the mapping of a discriminator, unless each of its values
is a local reference to a component schema (\"other external references are
rejected\")."
  (unless (json-object? mapping)
    (%fault condition :bad-reference pointer))
  (dolist (member (json-object-members mapping))
    (unless (%schema-reference? (cdr member))
      (%fault condition :bad-reference (%pointer pointer (car member))))))

(defun %check-keyword (condition name item pointer)
  "Refuses the member NAME of value ITEM at POINTER, where NAME is a keyword."
  (cond ((member name *reference-members* :test #'string=)
         (unless (%local-pointer? item)
           (%fault condition :bad-reference pointer)))
        ((string= name "externalValue")
         (%fault condition :bad-reference pointer))
        ((and (string= name "servers") (json-array? item))
         (%fault condition :server-url pointer))
        ((and (string= name "server") (json-object? item) (%member? item "url"))
         (%fault condition :server-url pointer))
        ((and (string= name "nullable") (member item '(:true :false)))
         (%fault condition :nullable pointer))))

(defun %member-role (name item)
  "The role of ITEM, the value of the keyword NAME, or NIL when it is data."
  (cond ((member name *data-members* :test #'string=) nil)
        ;; a map of Example Objects, or JSON Schema's array of data
        ((string= name "examples") (and (json-object? item) :examples))
        ((string= name "callbacks") :callbacks)
        ((string= name "discriminator") :discriminator)
        ((member name *name-maps* :test #'string=) :names)
        (t :object)))

(defun %extension? (name)
  "True when NAME is that of a specification extension."
  (uiop:string-prefix-p "x-" name))

(defun %check-wherever (condition value pointer &optional (role :object) extensions?)
  "Refuses, in VALUE and everything in it: a reference that is not local
(\"Fragments use only local JSON Pointer references\"; \"File, HTTP(S),
data-URI, package-resource, and other external references are rejected\"), a
server URL (\"omits servers\", AC 1) and nullable (\"nullable= is
forbidden\"). With EXTENSIONS? it refuses too, as :EXTENSION, a member whose name
begins x- where that is no name of a map and no data (the owner's decision 21);
the root's x-konbini-fragment is no fault. Which member names are keywords is
told by ROLE, what VALUE is:

  :OBJECT         an object whose member names are keywords.
  :NAMES          a map from names, each of an :OBJECT.
  :RESPONSES      a map from statuses, as :NAMES, but no status begins x-: such
                  a member is an extension.
  :LINKS          a map from names, each of a :LINK.
  :LINK           a Link Object: as :OBJECT, its parameters and requestBody
                  holding no extension, their member names being data.
  :COMPONENTS     the Components Object, a map from sections.
  :CALLBACKS      a map from names, each of a :CALLBACK.
  :CALLBACK       a Callback Object, a map from expressions to path items; a
                  member that holds no object is a keyword, as $ref is.
  :EXAMPLES       a map from names, each of an :EXAMPLE.
  :EXAMPLE        an Example Object: as :OBJECT, its value being data.
  :DISCRIMINATOR  a Discriminator Object, whose mapping holds references.

The values of example, default, const and enum, JSON Schema's array of
examples and the value of an Example Object are data and are not looked at.
For extensions alone, a Link Object's parameters and requestBody, a security
requirement and the scopes of a flow are data too.
In a map from names, a reference member that holds no object is a reference: no
map has a named thing that is a string. The recursion is as deep as the value,
which KONBINI.LIB.JSON bounds."
  (cond ((json-object? value)
         (dolist (member (json-object-members value))
           (destructuring-bind (name . item) member
             (let ((here (%pointer pointer name)))
               (flet ((walk (role &optional (judged? extensions?))
                        (%check-wherever condition item here role judged?))
                      (extension! ()
                        (when (and extensions? (%extension? name)
                                   (not (and (string= pointer "")
                                             (string= name "x-konbini-fragment"))))
                          (%fault condition :extension here)))
                      (keyword! ()
                        (%check-keyword condition name item here)))
                 (ecase role
                   ((:object :example :discriminator :link)
                    (extension!)
                    (cond ((and (eq role :example) (string= name "value")))
                          ((and (eq role :discriminator) (string= name "mapping"))
                           (%check-mapping condition item here))
                          (t
                           (keyword!)
                           (let ((inner (cond ((and (string= name "components")
                                                    (string= pointer ""))
                                               :components)
                                              ((and (string= name "responses")
                                                    (not (json-array? item)))
                                               :responses)
                                              ((string= name "links") :links)
                                              (t (%member-role name item)))))
                             (when inner
                               (walk inner
                                     (and extensions?
                                          (not (member name '("security" "scopes")
                                                       :test #'string=))
                                          (not (and (eq role :link)
                                                    (member name '("parameters" "requestBody")
                                                            :test #'string=))))))))))
                   ((:names :responses :callbacks :examples :links)
                    (when (eq role :responses)
                      (extension!))
                    (when (and (member name *reference-members* :test #'string=)
                               (not (json-object? item)))
                      (keyword!))
                    (walk (ecase role
                            ((:names :responses) :object)
                            (:callbacks :callback)
                            (:examples :example)
                            (:links :link))))
                   (:callback
                    (extension!)
                    (unless (json-object? item)
                      (keyword!))
                    (walk :object))
                   (:components
                    (extension!)
                    (walk (cond ((string= name "examples") :examples)
                                ((string= name "callbacks") :callbacks)
                                ((string= name "links") :links)
                                (t :names))))))))))
        ((json-array? value)
         (dotimes (index (length value))
           (%check-wherever condition (svref value index) (%pointer pointer index) :object
                            extensions?)))))

;;; Tags

(defun %tag-names (condition tags pointer &key extra)
  "The names of TAGS, an array of Tag Objects with distinct names. EXTRA are
the members beside name that a tag may have."
  (unless (json-array? tags)
    (%fault condition :bad-type pointer))
  (nlet next ((index 0) (names '()))
    (if (= index (length tags))
        (nreverse names)
        (let ((tag (svref tags index))
              (here (%pointer pointer index)))
          (%check-object condition tag here)
          (%check-only condition tag here (cons "name" extra))
          (let ((name (%get tag "name")))
            (unless (and (stringp name) (plusp (length name)))
              (%fault condition :bad-tag here))
            (when (member name names :test #'string=)
              (%fault condition :duplicate-tag here))
            (next (1+ index) (cons name names)))))))

;;; Fragments

(defun %capability? (value)
  "True when VALUE is a capability identifier: lowercase ASCII letters,
digits and hyphens (\"The capability prefix uses only\")."
  (and (stringp value)
       (plusp (length value))
       (every (lambda (character)
                (or (char<= #\a character #\z) (char<= #\0 character #\9) (char= character #\-)))
              value)))

(defun %component-key? (capability name)
  "True when NAME is CAPABILITY, a dot and a name of the OpenAPI
component-key grammar (\"Every fragment-owned component key has the exact
prefix <capability>.\")."
  (let ((length (1+ (length capability))))
    (and (> (length name) length)
         (string= capability name :end2 (length capability))
         (char= #\. (char name (length capability)))
         (%component-name-characters? (subseq name length)))))

(defun %lower-camel? (name)
  "True when NAME is a lower-camel operation name: a to z, then ASCII letters
and digits."
  (and (plusp (length name))
       (char<= #\a (char name 0) #\z)
       (every (lambda (character)
                (or (char<= #\a character #\z) (char<= #\A character #\Z)
                    (char<= #\0 character #\9)))
              name)))

(defun %check-operation-id (id capability pointer)
  "Refuses ID unless it is CAPABILITY, a dot and a lower-camel name with no
service's name (\"Every operationId is globally unique and begins
<capability>., followed by a lower-camel operation name\")."
  (let ((dot (and (stringp id) (position #\. id))))
    (unless (and dot
                 (%capability? (subseq id 0 dot))
                 (%lower-camel? (subseq id (1+ dot))))
      (%fault 'fragment-invalid :bad-operation-id pointer))
    (unless (string= capability (subseq id 0 dot))
      (%fault 'fragment-invalid :foreign-operation-id pointer))
    (when (%service-name-in? id)
      (%fault 'fragment-invalid :service-name pointer))))

(defun %check-operation-tags (operation declared pointer)
  "\"An operation has one or more public tags supplied by its capability
fragment.\""
  (let ((tags (%get operation "tags"))
        (here (%pointer pointer "tags")))
    (unless (or (not (%member? operation "tags")) (json-array? tags))
      (%fault 'fragment-invalid :bad-type here))
    (unless (and (json-array? tags) (plusp (length tags)))
      (%fault 'fragment-invalid :missing-tags pointer))
    (dotimes (index (length tags))
      (unless (member (svref tags index) declared :test #'equal)
        (%fault 'fragment-invalid :undeclared-tag (%pointer here index))))))

(defun %check-operation (operation pointer capability declared ids)
  "Checks one operation and those of its callbacks; IDS is the table of the
identifiers read in the fragment, which this adds to."
  (%check-object 'fragment-invalid operation pointer)
  (multiple-value-bind (id present?) (json-object-get operation "operationId")
    (unless present?
      (%fault 'fragment-invalid :missing-operation-id pointer))
    (let ((here (%pointer pointer "operationId")))
      (%check-operation-id id capability here)
      (when (gethash id ids)
        (%fault 'fragment-invalid :duplicate-operation-id here))
      (setf (gethash id ids) t)))
  (%check-operation-tags operation declared pointer)
  (multiple-value-bind (callbacks present?) (json-object-get operation "callbacks")
    (when present?
      (let ((here (%pointer pointer "callbacks")))
        (%check-object 'fragment-invalid callbacks here)
        (dolist (member (json-object-members callbacks))
          (%check-callback (cdr member) (%pointer here (car member)) capability declared ids))))))

(defun %check-callback (callback pointer capability declared ids)
  "Checks a Callback Object: each of its members is a path item, checked as
one in paths, unless it is a reference."
  (%check-object 'fragment-invalid callback pointer)
  (if (%member? callback "$ref")
      (%check-only 'fragment-invalid callback pointer '("$ref" "summary" "description"))
      (dolist (member (json-object-members callback))
        (%check-path-item (cdr member) (%pointer pointer (car member))
                          capability declared ids))))

(defun %check-path-item (item pointer capability declared ids)
  (%check-object 'fragment-invalid item pointer)
  (%check-only 'fragment-invalid item pointer
               (append '("$ref" "summary" "description" "parameters") *methods*))
  (dolist (member (json-object-members item))
    (when (member (car member) *methods* :test #'string=)
      (%check-operation (cdr member) (%pointer pointer (car member)) capability declared ids))))

(defun %application-path? (path)
  "True when PATH is an application-owned path or stands under one."
  (some (lambda (owned)
          (or (string= path owned)
              (uiop:string-prefix-p (concatenate 'string owned "/") path)))
        *base-paths*))

(defun %check-path (path pointer)
  "Refuses PATH unless it is a mount-relative template (\"Fragment paths are
canonical relative paths\"; AC 2), by the ADR 0003 path rules, which
KONBINI.LIB.HTTP applies to route templates. A path is never changed to make
it one. An /api/v1 anywhere in it is refused too (\"contain neither /api/v1, a
configured mount\": every mount is under it). Before that, an
application-owned path and what stands under one are refused (\"A fragment
must not declare ... an application-owned path\")."
  (when (%application-path? path)
    (%fault 'fragment-invalid :application-path pointer))
  (handler-case (parse-route-template path)
    (template-invalid (condition)
      (%fault 'fragment-invalid :bad-path pointer (template-invalid-reason condition))))
  (when (search "/api/v1/" (concatenate 'string path "/"))
    (%fault 'fragment-invalid :bad-path pointer :includes-api-root)))

(defun %check-paths (paths capability declared ids)
  (%check-object 'fragment-invalid paths "/paths")
  (dolist (member (json-object-members paths))
    (let ((pointer (%pointer "/paths" (car member))))
      (%check-path (car member) pointer)
      (%check-path-item (cdr member) pointer capability declared ids))))

(defun %check-components (components capability declared ids)
  (%check-object 'fragment-invalid components "/components")
  (%check-only 'fragment-invalid components "/components" *component-sections*)
  (dolist (section (json-object-members components))
    (destructuring-bind (name . entries) section
      (let ((pointer (%pointer "/components" name)))
        (%check-object 'fragment-invalid entries pointer)
        (dolist (entry (json-object-members entries))
          (let ((here (%pointer pointer (car entry))))
            (unless (%component-key? capability (car entry))
              (%fault 'fragment-invalid :bad-component-name here))
            (cond ((string= name "pathItems")
                   (%check-path-item (cdr entry) here capability declared ids))
                  ((string= name "callbacks")
                   (%check-callback (cdr entry) here capability declared ids)))))))))

(defun check-fragment (value)
  "VALUE, the konbini.lib.json object of one capability fragment, checked
against ADR 0008, as a FRAGMENT. VALUE is not changed; anything but a
JSON-OBJECT is a TYPE-ERROR.

Signals FRAGMENT-INVALID with the first fault found and its JSON Pointer.
In order: a root member outside x-konbini-fragment, capability, tags, paths
and components (:FORBIDDEN-MEMBER); the marker, which is the integer 1
\(:MISSING-MARKER, :BAD-MARKER); the capability, a lowercase identifier that is
no service's name (:MISSING-MEMBER, :BAD-CAPABILITY, :SERVICE-NAME); then,
anywhere in the document outside data, :BAD-REFERENCE, :SERVER-URL,
:NULLABLE and :EXTENSION (a member whose name begins x- and is no name of a
map, the marker apart); tags and
paths present (:MISSING-MEMBER); tags as tag objects with distinct names
\(:BAD-TYPE, :BAD-TAG, :DUPLICATE-TAG); paths as mount-relative templates
\(:APPLICATION-PATH, or :BAD-PATH with the detail); path items and operations,
those of callbacks and component maps included, with one set of identifiers
\(:FORBIDDEN-MEMBER,
:BAD-TYPE, :MISSING-OPERATION-ID, :BAD-OPERATION-ID, :FOREIGN-OPERATION-ID,
:SERVICE-NAME, :DUPLICATE-OPERATION-ID, :MISSING-TAGS, :UNDECLARED-TAG); and
component keys (:BAD-COMPONENT-NAME)."
  (check-type value (satisfies json-object?))
  (%check-only 'fragment-invalid value "" *fragment-members*)
  (multiple-value-bind (marker present?) (json-object-get value "x-konbini-fragment")
    (unless present?
      (%fault 'fragment-invalid :missing-marker ""))
    (unless (eql marker 1)
      (%fault 'fragment-invalid :bad-marker "/x-konbini-fragment")))
  (%check-required 'fragment-invalid value "" '("capability"))
  (let ((capability (%get value "capability")))
    (unless (%capability? capability)
      (%fault 'fragment-invalid :bad-capability "/capability"))
    (when (member capability *service-names* :test #'string=)
      (%fault 'fragment-invalid :service-name "/capability"))
    (%check-wherever 'fragment-invalid value "" :object t)
    (%check-required 'fragment-invalid value "" '("tags" "paths"))
    (let ((declared (%tag-names 'fragment-invalid (%get value "tags") "/tags"
                                :extra '("description" "externalDocs")))
          (ids (make-hash-table :test 'equal)))
      (%check-paths (%get value "paths") capability declared ids)
      (when (%member? value "components")
        (%check-components (%get value "components") capability declared ids)))
    (%make-fragment (copy-seq capability) value)))

;;; The base document

(defun %check-anonymous (operation pointer)
  "\"Health and OpenAPI discovery explicitly declare anonymous access\": an
empty security array."
  (%check-object 'base-invalid operation pointer)
  (multiple-value-bind (security present?) (json-object-get operation "security")
    (unless present?
      (%fault 'base-invalid :not-anonymous pointer))
    (unless (and (json-array? security) (zerop (length security)))
      (%fault 'base-invalid :not-anonymous (%pointer pointer "security")))))

(defun %check-base-paths (paths)
  (%check-object 'base-invalid paths "/paths")
  (dolist (member (json-object-members paths))
    (unless (member (car member) *base-paths* :test #'string=)
      (%fault 'base-invalid :forbidden-path (%pointer "/paths" (car member)))))
  (dolist (path *base-paths*)
    (unless (%member? paths path)
      (%fault 'base-invalid :missing-path "/paths"))
    (let ((item (%get paths path))
          (pointer (%pointer "/paths" path)))
      (%check-object 'base-invalid item pointer)
      (%check-only 'base-invalid item pointer '("summary" "description" "get" "head"))
      (unless (%member? item "get")
        (%fault 'base-invalid :missing-operation pointer))
      (dolist (member (json-object-members item))
        (when (member (car member) '("get" "head") :test #'string=)
          (%check-anonymous (cdr member) (%pointer pointer (car member)))))
      (let ((id (values (%get (%get item "get") "operationId"))))
        (unless (and (stringp id) (plusp (length id)))
          (%fault 'base-invalid :missing-operation-id (%pointer pointer "get")))
        (unless (string= id (cdr (assoc path *base-operations* :test #'string=)))
          (%fault 'base-invalid :bad-operation-id (%pointer pointer "get")))))))

(defun %check-supplied (components section names)
  "Refuses COMPONENTS unless its SECTION holds each of NAMES."
  (let ((entries (%get components section)))
    (dolist (name names)
      (unless (and (json-object? entries) (%member? entries name))
        (%fault 'base-invalid :missing-component (%pointer "/components" section name))))))

(defun %session-scheme-names (schemes)
  "The names of the session schemes of SCHEMES, an alist from a name to a
Security Scheme Object, in its order: those whose type is apiKey and whose in is cookie, since
a session is the one credential a browser keeps in a cookie (ADR 0004)."
  (mapcar #'car
          (remove-if-not (lambda (member)
                           (let ((scheme (cdr member)))
                             (and (json-object? scheme)
                                  (equal "apiKey" (values (%get scheme "type")))
                                  (equal "cookie" (values (%get scheme "in"))))))
                         schemes)))

(defun %session-scheme-name (schemes)
  "The name of the one session scheme of SCHEMES, or NIL when it has none or
more than one, of which neither is known to be the session's."
  (let ((names (%session-scheme-names schemes)))
    (and (endp (rest names)) (first names))))

(defun %check-no-capability-prefix (components)
  "Refuses a component whose key has a capability's prefix: those are the
fragments' (\"Every fragment-owned component key has the exact prefix\")."
  (dolist (section (json-object-members components))
    (when (json-object? (cdr section))
      (dolist (entry (json-object-members (cdr section)))
        (let ((dot (position #\. (car entry))))
          (when (and dot (%capability? (subseq (car entry) 0 dot)))
            (%fault 'base-invalid :capability-prefix
                    (%pointer "/components" (car section) (car entry)))))))))

(defun %check-retry-after (components name)
  "Refuses COMPONENTS unless its response NAME has a Retry-After header."
  (let* ((response (%get (%get components "responses") name))
         (headers (and (json-object? response) (%get response "headers"))))
    (unless (and (json-object? headers) (%member? headers "Retry-After"))
      (%fault 'base-invalid :missing-component
              (%pointer "/components/responses" name "headers" "Retry-After")))))

(defun %check-base-components (components)
  (%check-object 'base-invalid components "/components")
  (%check-supplied components "schemas" *base-schemas*)
  (%check-supplied components "responses" *base-responses*)
  ;; "the ADR 0003 503 service_unavailable Problem with a Retry-After header"
  (%check-retry-after components "ServiceUnavailableResponse")
  (let ((content (%get (%get (%get components "responses") "ServiceUnavailableResponse")
                       "content")))
    (unless (and (json-object? content) (%member? content "application/problem+json"))
      (%fault 'base-invalid :missing-component
              (%pointer "/components/responses/ServiceUnavailableResponse/content"
                        "application/problem+json"))))
  (%check-supplied components "responses" (append (%added-components) *routing-responses*))
  ;; ADR 0003, "Client and server errors": Retry-After accompanies a 429
  (%check-retry-after components "RateLimitedResponse")
  (let ((schemes (%get components "securitySchemes")))
    (unless (and (json-object? schemes) (json-object-members schemes))
      (%fault 'base-invalid :missing-component "/components/securitySchemes"))
    (let ((second (second (%session-scheme-names (json-object-members schemes)))))
      (when second
        (%fault 'base-invalid :second-session-scheme
                (%pointer "/components/securitySchemes" second)))))
  (%check-no-capability-prefix components))

(defun check-base (value)
  "VALUE, the konbini.lib.json object of the application's base document,
checked against ADR 0008, as a BASE. VALUE is not changed; anything but a
JSON-OBJECT is a TYPE-ERROR.

Signals BASE-INVALID with the first fault found and its JSON Pointer. It has
only openapi, info, tags, paths and components, so no servers
\(:FORBIDDEN-MEMBER); openapi is the string 3.1.2 and info an object
\(:MISSING-MEMBER, :OPENAPI-VERSION, :BAD-TYPE); no reference is external and
no server URL or nullable stands anywhere; its paths are /health,
/health/ready and /openapi.json and no other, each with an anonymous GET that
has an operationId \(:FORBIDDEN-PATH, :MISSING-PATH, :MISSING-OPERATION,
:NOT-ANONYMOUS, :MISSING-OPERATION-ID), the identifiers being
operational.health, operational.ready and operational.openapi in that order of
paths (:BAD-OPERATION-ID); it has
tags as CHECK-FRAGMENT has them; and it supplies the shared schemas, the
response components ProblemResponse and ServiceUnavailableResponse, the 503's
Retry-After header and Problem content, every response component of
+ADDED-RESPONSES+, the 429's Retry-After header, NotFoundResponse and
MethodNotAllowedResponse, and at least
one security scheme (:MISSING-COMPONENT), of which one at most is a session's,
an apiKey in a cookie (:SECOND-SESSION-SCHEME); and
no component of it has a capability's prefix (:CAPABILITY-PREFIX)."
  (check-type value (satisfies json-object?))
  (%check-only 'base-invalid value "" *base-members*)
  (%check-wherever 'base-invalid value "")
  (%check-required 'base-invalid value "" '("openapi" "info" "paths" "components"))
  (unless (equal (%get value "openapi") "3.1.2")
    (%fault 'base-invalid :openapi-version "/openapi"))
  (%check-object 'base-invalid (%get value "info") "/info")
  (when (%member? value "tags")
    (%tag-names 'base-invalid (%get value "tags") "/tags" :extra '("description" "externalDocs")))
  (%check-base-paths (%get value "paths"))
  (%check-base-components (%get value "components"))
  (%make-base value))
