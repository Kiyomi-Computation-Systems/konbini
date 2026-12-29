(in-package #:konbini.lib.openapi)

;;;; What a composed document must hold before it is published, and what a
;;;; response must be to hold to it (ADR 0008, "Route manifest and coverage
;;;; gate", the contract tests and the ledger; ADR 0003, "Contract coverage";
;;;; Phase 2 plan, decisions 25 to 29). Pure: every function takes the
;;;; composed document as a transport value and answers a list of findings.
;;;; COMPOSE does not call these: `make check-openapi` and the HTTP contract
;;;; suite do.

(defstruct (finding (:constructor %make-finding (reason pointer detail))
                    (:predicate finding?)
                    (:copier nil))
  "One fault of a document or of a response against it. REASON is a keyword,
POINTER the JSON Pointer of the place in the composed document (the empty
string when there is none) and DETAIL a short string or NIL.

A DETAIL holds no text of a body and no value of a header, but for the ledger's
:UNDOCUMENTED-PAIR, :UNOBSERVED-PAIR and :UNUSED-EXEMPTION, whose detail is a
status and a content type as observed or written down, and its two for problem
codes, whose detail is a status and a code the document declares. Otherwise it is one of:
nothing; a JSON Pointer into the document's schemas; a name the document or the
rule gives (a header, a security scheme, a member of a Problem); a status; an
operation identifier; or a word for a body that cannot be read."
  (reason nil :type keyword :read-only t)
  (pointer "" :type string :read-only t)
  (detail nil :type (or null string) :read-only t))

;;; Shared

(defparameter *decimal-digits* "0123456789"
  "The ASCII digits. Never modified.")

(defun %status-key? (name)
  "True when NAME is a status in decimal: three ASCII digits."
  (and (= 3 (length name))
       (every (lambda (character) (find character *decimal-digits*)) name)))

(defun %deref (document value pointer section)
  "Two values: VALUE, at POINTER in DOCUMENT, or, when it is a reference, what
it names among the components of SECTION, followed while that is a reference
too, and its pointer. NIL and NIL when the chain ends nowhere."
  (nlet follow ((value value) (pointer pointer) (seen '()))
    (if (not (and (json-object? value) (%member? value "$ref")))
        (values value pointer)
        (let ((reference (values (%get value "$ref"))))
          (if (or (not (stringp reference))
                  (not (%component-reference? reference section))
                  (member reference seen :test #'string=))
              (values nil nil)
              (let ((target (subseq reference 1)))
                (multiple-value-bind (inner found?) (%resolve document target)
                  (if found?
                      (follow inner target (cons reference seen))
                      (values nil nil)))))))))

(defun %map-document-operations (function document)
  "A fresh list: what FUNCTION answers, a list, for each operation under the
paths of DOCUMENT, called with the path, the method, the operation and its
pointer, in the document's order."
  (alexandria:mappend
   (lambda (path)
     (mapcan (lambda (member)
               (copy-list (funcall function (car path) (car member) (cdr member)
                                   (%pointer "/paths" (car path) (car member)))))
             (%item-operations (cdr path))))
   (%entries-of document "paths")))

(defun %operation-id-of (operation)
  (values (%get operation "operationId")))

;;; The rules of a published document

(defun %snake-case? (name)
  "True when NAME is lowercase ASCII letters and digits in groups joined by
single underscores, beginning with a letter."
  (and (plusp (length name))
       (char<= #\a (char name 0) #\z)
       (every (lambda (character)
                (or (char<= #\a character #\z) (char<= #\0 character #\9)
                    (char= character #\_)))
              name)
       (not (search "__" name))
       (char/= #\_ (char name (1- (length name))))))

(defun %value-findings (schema pointer)
  "The :ENUM-NOT-SNAKE-CASE findings of the string values of the enum and const
of the Schema Object SCHEMA at POINTER, and of the keys of its discriminator's
mapping, which are values of the discriminating member. A value that is no
string is data."
  (flet ((judged (value at)
           (if (and (stringp value) (not (%snake-case? value)))
               (list (%make-finding :enum-not-snake-case at nil))
               '())))
    (append
     (let ((values (values (%get schema "enum"))))
       (if (json-array? values)
           (let ((at (%pointer pointer "enum")))
             (mapcan (lambda (value index)
                       (judged value (%pointer at (princ-to-string index))))
                     (coerce values 'list)
                     (alexandria:iota (length values))))
           '()))
     (multiple-value-bind (value present?) (json-object-get schema "const")
       (if present?
           (judged value (%pointer pointer "const"))
           '()))
     (mapcan (lambda (member)
               (judged (car member)
                       (%pointer pointer "discriminator" "mapping" (car member))))
             (%entries-of schema "discriminator" "mapping")))))

(defun %parent-pointer (pointer)
  (subseq pointer 0 (position #\/ pointer :from-end t)))

(defun %entry-of-map? (pointer name)
  "True when what POINTER names is an entry of a member called NAME."
  (let* ((map (%parent-pointer pointer))
         (slash (position #\/ map :from-end t)))
    (and slash (string= name map :start2 (1+ slash)))))

(defun %header-holder? (document pointer)
  "True when the object at POINTER is a Header Object, which is always an entry
of a headers map, or a Parameter Object whose in is header."
  (or (%entry-of-map? pointer "headers")
      (equal "header" (values (%get (values (%resolve document pointer)) "in")))))

(defun %header-schema? (document pointer)
  "True when the Schema Object at POINTER, one that no other schema holds, is
that of a header: the schema of a header holder, or of a media type under the
content of one."
  (let ((holder (%parent-pointer pointer)))
    (or (%header-holder? document holder)
        (and (%entry-of-map? holder "content")
             (%header-holder? document (%parent-pointer (%parent-pointer holder)))))))

(defun %property-findings (schema pointer &key values-judged?)
  "The :NOT-SNAKE-CASE and :ENUM-NOT-SNAKE-CASE findings of the Schema Object
SCHEMA at POINTER and of every schema under its keywords; those of enum, const
and a discriminator's mapping only when VALUES-JUDGED?. A reference is not followed: what it names is a
Schema Object of its own."
  (if (json-object? schema)
      (append
       (mapcan (lambda (member)
                 (if (%snake-case? (car member))
                     '()
                     (list (%make-finding :not-snake-case
                                          (%pointer pointer "properties" (car member))
                                          nil))))
               (%entries-of schema "properties"))
       (if values-judged? (%value-findings schema pointer) '())
       (alexandria:mappend
        (lambda (entry)
          (destructuring-bind (keyword at inner here?) entry
            (declare (ignore keyword here?))
            (%property-findings inner at :values-judged? values-judged?)))
        (%subschemas schema pointer)))
      '()))

(defun %parameter-or-header? (pointer)
  "True when POINTER, one that %SCAN visits, names a Parameter or a Header
Object."
  (or (%entry-of-map? pointer "headers") (%entry-of-map? pointer "parameters")))

(defun %holder-example-findings (document schema-pointer)
  "The :INVALID-EXAMPLE findings of the examples beside the Schema Object at
SCHEMA-POINTER when a Parameter or Header Object holds it, itself or by a media
type of its content; none for the schema of anything else, whose examples
%MEDIA-FINDINGS judges."
  (let ((holder (%parent-pointer schema-pointer)))
    (if (or (%parameter-or-header? holder)
            (and (%entry-of-map? holder "content")
                 (%parameter-or-header? (%parent-pointer (%parent-pointer holder)))))
        (multiple-value-bind (examples unreadable)
            (%examples-of document (values (%resolve document holder)) holder)
          (append
           (mapcar (lambda (at) (%make-finding :invalid-example at nil)) unreadable)
           (alexandria:mappend
            (lambda (example)
              (%example-findings document schema-pointer (cdr example) (car example)))
            examples)))
        '())))

(defun %event-findings (document events)
  "The findings of the Schema Objects among EVENTS, as %SCAN conses them, last
first: their names, and the examples of the parameters and headers that hold
them."
  (alexandria:mappend
   (lambda (event)
     (trivia:ematch event
       ((list :schema pointer)
        (append
         (%property-findings (values (%resolve document pointer)) pointer
                             :values-judged? (not (%header-schema? document pointer)))
         (%holder-example-findings document pointer)))
       (_ '())))
   (reverse events)))

(defun %example-findings (document schema-pointer example pointer)
  "The :INVALID-EXAMPLE finding of EXAMPLE, at POINTER, against the schema at
SCHEMA-POINTER, or none."
  (let ((violations (validate document schema-pointer example :fragment)))
    (if violations
        (list (%make-finding :invalid-example pointer
                             (violation-schema-pointer (first violations))))
        '())))

(defun %examples-of (document media pointer)
  "Two values: the examples of the media type object MEDIA at POINTER, as conses
\(POINTER . VALUE), the example member and the value of each Example Object of
examples; and the pointers of the entries of examples whose value cannot be
looked at, a reference that names nothing or one with an externalValue."
  (let ((unreadable '()))
    (values
     (append
      (multiple-value-bind (example present?) (json-object-get media "example")
        (if present?
            (list (cons (%pointer pointer "example") example))
            '()))
      (mapcan (lambda (member)
                (let ((object (values (%deref document (cdr member) "" "examples")))
                      (at (%pointer pointer "examples" (car member))))
                  (cond ((or (not (json-object? object)) (%member? object "externalValue"))
                         (push at unreadable)
                         '())
                        (t (multiple-value-bind (value present?) (json-object-get object "value")
                             (if present?
                                 (list (cons at value))
                                 '()))))))
              (%entries-of media "examples")))
     (nreverse unreadable))))

(defun %snake-case-members? (value)
  "True when every member name of every object in VALUE is snake_case."
  (cond ((json-object? value)
         (every (lambda (member)
                  (and (%snake-case? (car member)) (%snake-case-members? (cdr member))))
                (json-object-members value)))
        ((json-array? value) (every #'%snake-case-members? value))
        (t t)))

(defun %media-findings (document media pointer)
  (multiple-value-bind (examples unreadable) (%examples-of document media pointer)
    (append
     (mapcar (lambda (at) (%make-finding :invalid-example at nil)) unreadable)
     (mapcan (lambda (example)
               (if (%snake-case-members? (cdr example))
                   '()
                   (list (%make-finding :not-snake-case (car example) nil))))
             examples)
     (cond ((and (endp examples) (endp unreadable))
            (list (%make-finding :missing-example pointer nil)))
           ((endp examples) '())
           ((not (%member? media "schema")) (list (%make-finding :missing-schema pointer nil)))
           (t (let ((schema (%pointer pointer "schema")))
                (alexandria:mappend
                 (lambda (example)
                   (%example-findings document schema (cdr example) (car example)))
                 examples)))))))

;;; A Problem of its response (RFC 9457; ADR 0003, "Client and server errors")

(defun %problem-fault (problem status)
  "The name of the first member of PROBLEM, a JSON object, that does not agree
with STATUS: \"status\" when it is not STATUS, \"type\" when it is not the
problem URN of the code member (KONBINI.LIB.HTTP:+PROBLEM-TYPE-PREFIX+ and the
code, each underscore written as a hyphen); else NIL."
  (let ((code (values (%get problem "code"))))
    (cond ((not (eql status (values (%get problem "status")))) "status")
          ((not (and (stringp code)
                     (equal (values (%get problem "type"))
                            (concatenate 'string +problem-type-prefix+
                                         (substitute #\- #\_ code)))))
           "type")
          (t nil))))

(defun %problem-example-findings (document operation)
  "The :INVALID-EXAMPLE findings of the Problem examples of OPERATION's
responses whose key is a status, a reference to a response component followed."
  (alexandria:mappend
   (lambda (member)
     (multiple-value-bind (response at)
         (%deref document (cdr member) "" "responses")
       (let ((media (and (%status-key? (car member))
                         (json-object? response)
                         (assoc +problem-media-type+ (%entries-of response "content")
                                :test #'string=))))
         (if media
             (mapcan (lambda (example)
                       (let ((fault (and (json-object? (cdr example))
                                         (%problem-fault (cdr example)
                                                         (parse-integer (car member))))))
                         (if fault
                             (list (%make-finding :invalid-example (car example) fault))
                             '())))
                     (values (%examples-of document (cdr media)
                                           (%pointer at "content" (car media)))))
             '()))))
   (%entries-of operation "responses")))

(defun %content-findings (document holder pointer)
  "The findings of the examples of the request body or response HOLDER at
POINTER. A reference has no content: its component is judged where it stands."
  (alexandria:mappend
   (lambda (member)
     (%media-findings document (cdr member) (%pointer pointer "content" (car member))))
   (%entries-of holder "content")))

(defun %body-findings (document operation pointer)
  "The findings of the bodies of OPERATION at POINTER, its callbacks included."
  (append
   (multiple-value-bind (body present?) (json-object-get operation "requestBody")
     (if present?
         (%content-findings document body (%pointer pointer "requestBody"))
         '()))
   (alexandria:mappend
    (lambda (member)
      (%content-findings document (cdr member) (%pointer pointer "responses" (car member))))
    (%entries-of operation "responses"))
   (alexandria:mappend
    (lambda (member)
      (%callback-body-findings document (cdr member)
                               (%pointer pointer "callbacks" (car member))))
    (%entries-of operation "callbacks"))))

(defun %item-body-findings (document item pointer)
  (alexandria:mappend
   (lambda (member)
     (%body-findings document (cdr member) (%pointer pointer (car member))))
   (%item-operations item)))

(defun %callback-body-findings (document callback pointer)
  (if (%member? callback "$ref")
      '()
      (alexandria:mappend
       (lambda (member)
         (%item-body-findings document (cdr member) (%pointer pointer (car member))))
       (%entries-of callback))))

(defun %session-alone? (document security)
  "True when SECURITY, that of an operation of DOCUMENT, is the session
alternative and no other."
  (and (json-array? security)
       (= 1 (length security))
       (let ((members (%entries-of (aref security 0))))
         (and members
              (endp (rest members))
              (equal (car (first members))
                     (%session-scheme-name
                      (%entries-of document "components" "securitySchemes")))))))

(defun %missing-scheme (document operation schemes)
  "The first of SCHEMES, sorted names, that no requirement of OPERATION's
security names; NIL when there is none, or the security is the empty array or
the session alternative alone."
  (multiple-value-bind (security present?) (json-object-get operation "security")
    (if (and present?
             (or (%session-alone? document security)
                 (and (json-array? security) (zerop (length security)))))
        nil
        (let ((named (make-hash-table :test 'equal)))
          (when (json-array? security)
            (map nil (lambda (requirement)
                       (dolist (member (%entries-of requirement))
                         (setf (gethash (car member) named) t)))
                 security))
          (find-if-not (lambda (scheme) (gethash scheme named)) schemes)))))

(defun %own-response? (operation)
  (some (lambda (member)
          (not (assoc (car member) +added-responses+ :test #'string=)))
        (%entries-of operation "responses")))

(defun %operation-findings (document operation pointer schemes exempt)
  "The findings of the operation itself. EXEMPT is a table from each exempted
identifier to whether an operation has been seen with it."
  (let ((id (%operation-id-of operation))
        (lacking (%missing-scheme document operation schemes)))
    (let ((exempt? (nth-value 1 (gethash id exempt))))
      (when exempt?
        (setf (gethash id exempt) t))
      (append
       (if lacking
           (list (%make-finding :missing-alternative
                                (if (%member? operation "security")
                                    (%pointer pointer "security")
                                    pointer)
                                lacking))
           '())
       (cond ((%own-response? operation)
              (if exempt?
                  (list (%make-finding :unused-exemption (%pointer pointer "responses") id))
                  '()))
             (exempt? '())
             (t (list (%make-finding :no-own-response (%pointer pointer "responses") nil))))
       (%body-findings document operation pointer)
       (%problem-example-findings document operation)))))

(defun %path-findings (document path item schemes exempt)
  "The findings of the path item ITEM of PATH, member by member."
  (let ((pointer (%pointer "/paths" path)))
    (alexandria:mappend
     (lambda (member)
       (append
        (if (member (car member) *methods* :test #'string=)
            (%operation-findings document (cdr member) (%pointer pointer (car member))
                                 schemes exempt)
            '())
        (%event-findings
         document (%scan-member (car member) (cdr member) pointer :object nil nil '()))))
     (%entries-of item))))

(defun %component-findings (document section name value)
  (let ((pointer (%pointer "/components" section name)))
    (if (string= section "schemas")
        (%property-findings value pointer :values-judged? t)
        (append
         (cond ((or (string= section "requestBodies") (string= section "responses"))
                (%content-findings document value pointer))
               ((string= section "pathItems") (%item-body-findings document value pointer))
               ((string= section "callbacks") (%callback-body-findings document value pointer))
               (t '()))
         (%event-findings
          document (%scan value pointer (%section-role section) section nil '()))))))

(defun %distinct-findings (findings)
  "FINDINGS without a later repeat: a component's fault is met once from each
operation that refers to it."
  (let ((seen (make-hash-table :test 'equal)))
    (remove-if (lambda (finding)
                 (let ((key (list (finding-reason finding) (finding-pointer finding)
                                  (finding-detail finding))))
                   (prog1 (gethash key seen)
                     (setf (gethash key seen) t))))
               findings)))

(defun %string-list? (value)
  (%proper-list-of? value #'stringp))

(defun publication-findings (document &key own-response-exempt)
  "The faults of DOCUMENT, a composed document as COMPOSE answers it, against
the rules a published document holds besides COMPOSE's, in the order of the
document's paths, then its components; NIL when there is none. DOCUMENT is not
changed. OWN-RESPONSE-EXEMPT is a list of operation identifiers. Anything else
is a TYPE-ERROR.

- :MISSING-EXAMPLE (decision 25): a media type object under the content of a
  request body or of a response, of an operation or of a component, has
  neither an example member nor an examples member with an entry that has a
  value or that :INVALID-EXAMPLE judges. Pointer: the media type object.
- :INVALID-EXAMPLE: such an example (the value of example, or the value member
  of an Example Object, a reference to components/examples being followed)
  does not hold to the media type's schema, by VALIDATE under the :FRAGMENT
  profile. Pointer: the example; detail: the first violation's schema
  pointer. A media type with an example and no schema is :MISSING-SCHEMA.
  Also :INVALID-EXAMPLE, with no detail: an entry of examples that has an
  externalValue or is a reference that names nothing (pointer: the entry). And
  with the member's name as detail: an example of an application/problem+json
  media type under a response of an operation keyed by a status whose status
  member is not that status, or whose type is not the problem URN of its code
  (pointer: the example, in the component when the response is one). An
  example of a Parameter Object or a Header Object, or of a media type under
  the content of one, is held to its schema beside it in the same way, wherever
  the object stands; none is required, and without a schema it is not judged.
- :MISSING-ALTERNATIVE (decision 26): an operation whose security is not the
  empty array does not name, over its requirements, every security scheme of
  components/securitySchemes. Pointer: the operation's security; detail: the
  first scheme, in STRING< order, that it lacks. The session's alone, the
  one scheme whose type is apiKey and whose in is cookie, is not this fault: a
  document does not say which operations refuse an API token, and COMPOSE
  holds each to its manifest (:SECURITY-MISMATCH).
- :NO-OWN-RESPONSE (decision 28): an operation has no response whose status
  is not one of +ADDED-RESPONSES+, and its identifier is not in
  OWN-RESPONSE-EXEMPT. Pointer: the operation's responses. An identifier of
  OWN-RESPONSE-EXEMPT that names no operation, or one that has such a
  response, is :UNUSED-EXEMPTION with the identifier as detail.
- :NOT-SNAKE-CASE (decision 29): a name under the properties of a Schema
  Object, anywhere a Schema Object stands, is not lowercase letters and
  digits in groups joined by single underscores, beginning with a letter.
  Pointer: the property. Also an example of a request body or a response with
  such a member name in any object of it (pointer: the example).
- :ENUM-NOT-SNAKE-CASE (ADR 0003, Member and enum naming): a string value of
  the enum or const of such a Schema Object does not follow the same rule. A
  value that is no string is not judged. Pointer: the value. The keys of a
  discriminator's mapping are such values too (pointer: the key).
  Not judged: the values anywhere inside the schema of a Header Object or of a
  parameter whose in is header. The ADR's rule stands under JSON representation
  conventions, and a header's value is an HTTP token that other standards fix
  (no-store, Bearer). A $ref from such a schema into components/schemas is
  judged where the component is defined, so a component that a header and a
  body share fails on a header token; that is intended."
  (check-type document (satisfies json-object?))
  (check-type own-response-exempt (satisfies %string-list?))
  (let ((schemes (sort (mapcar #'car (%entries-of document "components" "securitySchemes"))
                       #'string<))
        (exempt (make-hash-table :test 'equal)))
    (dolist (id own-response-exempt)
      (setf (gethash id exempt) nil))
    (let ((found (append
                  (alexandria:mappend
                   (lambda (path)
                     (%path-findings document (car path) (cdr path) schemes exempt))
                   (%entries-of document "paths"))
                  (alexandria:mappend
                   (lambda (section)
                     (alexandria:mappend
                      (lambda (entry)
                        (%component-findings document (car section) (car entry) (cdr entry)))
                      (%entries-of (cdr section))))
                   (%entries-of document "components")))))
      (append (%distinct-findings found)
              (mapcar (lambda (id) (%make-finding :unused-exemption "" id))
                      (sort (remove-if (lambda (id) (gethash id exempt))
                                       (alexandria:hash-table-keys exempt))
                            #'string<))))))

;;; The operation of a request

(defun %template-matches? (template segments)
  "True when SEGMENTS, those of a path, are matched by those of TEMPLATE."
  (nlet next ((template template) (segments segments))
    (cond ((endp template) (endp segments))
          ((endp segments) nil)
          ((if (%parameter-segment? (first template))
               (plusp (length (first segments)))
               (string= (first template) (first segments)))
           (next (rest template) (rest segments)))
          (t nil))))

(defun %preferred? (left right)
  "True when the template segments LEFT, which match the path RIGHT matches,
have a literal at the first position where one has a literal and the other a
parameter."
  (nlet next ((left left) (right right))
    (cond ((endp left) nil)
          ((eq (%parameter-segment? (first left)) (%parameter-segment? (first right)))
           (next (rest left) (rest right)))
          (t (not (%parameter-segment? (first left)))))))

(defun %matching-path (document path)
  "The member (TEMPLATE . ITEM) of the paths of DOCUMENT that PATH is for, or
NIL."
  (let ((segments (uiop:split-string path :separator "/")))
    (cdr (reduce (lambda (best member)
                   (let ((template (uiop:split-string (car member) :separator "/")))
                     (if (and (%template-matches? template segments)
                              (or (null best) (%preferred? template (car best))))
                         (cons template member)
                         best)))
                 (%entries-of document "paths")
                 :initial-value nil))))

(defun %request-method? (value)
  (and (keywordp value) (%route-method-designator? value)))

(defun find-operation (document method path)
  "The operation of DOCUMENT that a request of METHOD, a keyword of
KONBINI.LIB.HTTP:+ROUTE-METHODS+, to PATH answers: three values, its
operationId, its composed path template and the JSON Pointer of the operation
object; or NIL when no path of the document matches PATH or the path has no
such method. PATH is the decoded path of the request, without a query,
beginning with a slash. A segment of a template that is a whole {name}
matches any one segment that is not empty; a template with a literal where
another has a parameter is preferred (ADR 0003, \"Canonical path grammar\"). A
path with a segment \".\" or \"..\" matches nothing, as the router answers it
404.
:HEAD answers the path's head operation when it declares one, else its get
\(the application derives a HEAD from every GET: decision 19). Anything else is
a TYPE-ERROR."
  (check-type document (satisfies json-object?))
  (check-type method (satisfies %request-method?))
  (check-type path (satisfies %public-path?))
  (let ((found (and (notany (lambda (segment) (member segment '("." "..") :test #'string=))
                            (uiop:split-string path :separator "/"))
                    (%matching-path document path)))
        (name (%method-name method)))
    (when found
      (destructuring-bind (template . item) found
        (let ((name (if (and (string= name "head") (not (%member? item "head")))
                        "get"
                        name)))
          (multiple-value-bind (operation present?) (json-object-get item name)
            (when present?
              (values (%operation-id-of operation)
                      template
                      (%pointer "/paths" template name)))))))))

;;; A response against the document

(defun %header-alist? (value)
  (%proper-list-of? value (lambda (pair)
                            (and (consp pair) (stringp (car pair)) (stringp (cdr pair))))))

(defun %operation-named (document id)
  "Two values: the operation of DOCUMENT under its paths whose operationId is
ID, and its pointer; or NIL."
  (let ((found (%map-document-operations
                (lambda (path method operation pointer)
                  (declare (ignore path method))
                  (if (equal id (%operation-id-of operation))
                      (list (cons operation pointer))
                      '()))
                document)))
    (if found
        (values (car (first found)) (cdr (first found)))
        (values nil nil))))

(defun %refusal-component (status)
  "The key of the base's response component for a STATUS that names no
operation, or NIL."
  (case status
    (404 "NotFoundResponse")
    (405 "MethodNotAllowedResponse")
    (t (second (assoc (format nil "~D" status) +added-responses+ :test #'string=)))))

(defun %response-object (document operation-id status)
  "The response object of STATUS, as RESPONSE-FINDINGS finds it: four values,
the object, its pointer, and, when the object is NIL, the reason and the detail
of the finding that says so."
  (let ((key (format nil "~D" status)))
    (multiple-value-bind (responses pointer)
        (if operation-id
            (multiple-value-bind (operation at) (%operation-named document operation-id)
              (if operation
                  (values (values (%get operation "responses")) (%pointer at "responses"))
                  (values nil nil)))
            (values nil "/components/responses"))
      (if (null pointer)
          (values nil "" :unknown-operation operation-id)
          (let ((name (if operation-id key (%refusal-component status))))
            (multiple-value-bind (value present?)
                (cond (operation-id
                       (if (json-object? responses)
                           (json-object-get responses key)
                           (values nil nil)))
                      (name (%resolve document (%pointer pointer name)))
                      (t (values nil nil)))
              (multiple-value-bind (object at)
                  (if present?
                      (%deref document value (%pointer pointer name) "responses")
                      (values nil nil))
                (if (json-object? object)
                    (values object at nil nil)
                    ;; the base has no component to point at
                    (values nil
                            (if (or operation-id name) pointer "")
                            :undocumented-status
                            key)))))))))

(defun %utf-8-string (octets)
  "The string of OCTETS, or NIL when they are not UTF-8."
  (handler-case (sb-ext:octets-to-string octets :external-format :utf-8)
    (sb-int:character-decoding-error () nil)))

(defun %read-json (octets)
  "Two values: the value of the JSON text in OCTETS and true; or, when
PARSE-JSON refuses it, the reason and false."
  (handler-case (values (parse-json octets) t)
    (konbini.lib.json:json-malformed (condition)
      (values (konbini.lib.json:json-malformed-reason condition) nil))))

(defun %invalid-body-detail (document schema-pointer media-type body)
  "What is wrong with BODY, of MEDIA-TYPE, against the schema at
SCHEMA-POINTER, or NIL. A media type that is neither JSON nor text is not
judged."
  (flet ((judge (instance)
           (let ((violations (validate document schema-pointer instance :fragment)))
             (and violations (violation-schema-pointer (first violations))))))
    (cond ((or (string= media-type "application/json")
               (uiop:string-suffix-p media-type "+json"))
           (multiple-value-bind (value read?) (%read-json body)
             (if read?
                 (judge value)
                 (string-downcase (symbol-name value)))))
          ((uiop:string-prefix-p "text/" media-type)
           (let ((text (%utf-8-string body)))
             (if (and text (json-value? text))
                 (judge text)
                 "not-text")))
          (t nil))))

(defun %extension-fault (document problem)
  "The name of the first extension member of PROBLEM, a JSON object, that the
declaration of its code in DOCUMENT does not show, or else of the first it shows that
PROBLEM lacks; or NIL. A code that no service declares has none."
  (let* ((declaration (gethash (values (%get problem "code")) (%declared-codes document)))
         (declared (and declaration (%extension-names declaration)))
         (names (%extension-names problem)))
    (flet ((first-not-in (names others)
             (find-if-not (lambda (name) (member name others :test #'string=)) names)))
      (or (first-not-in names declared) (first-not-in declared names)))))

(defun %problem-answer-detail (document body status headers)
  "The name of the first member of the Problem in BODY, octets, that does not
agree with the answer of STATUS and HEADERS or with DOCUMENT, or NIL. A body that is no JSON
object is the schema's to judge."
  (multiple-value-bind (value read?) (%read-json body)
    (when (and read? (json-object? value))
      (let ((request-id (cdr (assoc "x-request-id" headers :test #'string-equal)))
            (instance (values (%get value "instance"))))
        (or (%problem-fault value status)
            (cond ((null request-id) nil)
                  ((not (equal request-id (values (%get value "request_id")))) "request_id")
                  ((not (and (stringp instance) (uiop:string-suffix-p instance request-id)))
                   "instance")
                  (t nil))
            (%extension-fault document value))))))

(defun %body-answer-findings (document response pointer content-type body head?
                              status headers)
  "The findings of the media type and the body of an answer for RESPONSE."
  (let ((content (%entries-of response "content"))
        (body? (and body (plusp (length body)))))
    (flet ((found (reason at detail)
             (list (%make-finding reason at detail))))
      (cond ((endp content)
             (if (or body? content-type)
                 (found :undocumented-media-type pointer nil)
                 '()))
            (t
             (let ((media (and content-type
                               (assoc content-type content :test #'string=))))
               (append
                (if (or (and content-type (not media))
                        (and body? (not content-type)))
                    (found :undocumented-media-type pointer nil)
                    '())
                (if (and (not head?) (not body?))
                    (found :missing-body pointer nil)
                    '())
                (if (and media body?)
                    (let* ((at (%pointer pointer "content" content-type))
                           (detail (or (and (%member? (cdr media) "schema")
                                            (%invalid-body-detail document (%pointer at "schema")
                                                                  content-type body))
                                       (and (string= content-type +problem-media-type+)
                                            (%problem-answer-detail document body status headers)))))
                      (if detail
                          (found :invalid-body at detail)
                          '()))
                    '()))))))))

(defparameter *declared-headers*
  '("cache-control" "etag" "location" "retry-after" "www-authenticate" "allow")
  "The headers an answer may send only where its response declares them (ADR
0008 AC 10). Never modified.")

(defun %default-cache-control (document operation-id status)
  "ADR 0003's Cache-Control for an answer of STATUS of OPERATION-ID, or of no
operation when NIL, that declares none."
  (let ((operation (and operation-id (%operation-named document operation-id))))
    (if (and operation
             (< status 400)
             (multiple-value-bind (security present?) (json-object-get operation "security")
               (not (and present? (json-array? security) (zerop (length security))))))
        "private, no-store"
        "no-store")))

(defun %undeclared-findings (document operation-id status response pointer headers)
  "The :UNDOCUMENTED-HEADER findings of the alist HEADERS against RESPONSE at
POINTER."
  (let ((declared (mapcar #'car (%entries-of response "headers"))))
    (mapcan (lambda (name)
              (let ((values (mapcan (lambda (pair)
                                      (if (string-equal name (car pair))
                                          (list (cdr pair))
                                          '()))
                                    headers)))
                (if (or (null values)
                        (member name declared :test #'string-equal)
                        (and (string= name "cache-control")
                             (let ((default (%default-cache-control document operation-id
                                                                    status)))
                               (every (lambda (value) (string= value default)) values))))
                    '()
                    (list (%make-finding :undocumented-header pointer name)))))
            *declared-headers*)))

(defun %numeric-schema? (document schema pointer)
  "True when the type of SCHEMA, at POINTER, a reference being followed, is
integer or number and not string."
  (multiple-value-bind (target) (%deref document schema pointer "schemas")
    (and (json-object? target)
         (let* ((type (values (%get target "type")))
                (types (if (json-array? type) (coerce type 'list) (list type))))
           (and (not (member "string" types :test #'equal))
                (or (member "integer" types :test #'equal)
                    (member "number" types :test #'equal))
                t)))))

(defun %header-holds? (document schema-pointer numeric? value)
  (and (json-value? value)
       (multiple-value-bind (instance read?)
           (if numeric?
               (%read-json (sb-ext:string-to-octets value :external-format :utf-8))
               (values value t))
         (and read?
              (or (not numeric?) (realp instance))
              (null (validate document schema-pointer instance :fragment))))))

(defun %header-findings (document response pointer headers)
  "The findings of the headers RESPONSE, at POINTER, declares, against the
alist HEADERS."
  (let ((sent (make-hash-table :test 'equalp)))
    (dolist (pair (reverse headers))
      (push (cdr pair) (gethash (car pair) sent)))
    (alexandria:mappend
     (lambda (member)
       (destructuring-bind (name . declared) member
         (multiple-value-bind (header at)
             (%deref document declared (%pointer pointer "headers" name) "headers")
           (multiple-value-bind (values present?) (gethash name sent)
             (cond ((not (json-object? header)) '())
                   ((not present?)
                    (if (eq :true (values (%get header "required")))
                        (list (%make-finding :missing-header at name))
                        '()))
                   ((not (%member? header "schema")) '())
                   (t (let* ((schema-pointer (%pointer at "schema"))
                             (numeric? (%numeric-schema? document
                                                         (values (%get header "schema"))
                                                         schema-pointer)))
                        (if (every (lambda (value)
                                     (%header-holds? document schema-pointer numeric? value))
                                   values)
                            '()
                            (list (%make-finding :invalid-header at name))))))))))
     (%entries-of response "headers"))))

(defun response-findings (document operation-id status content-type headers body
                          &key head?)
  "The faults of one response against DOCUMENT; NIL when it holds.
OPERATION-ID is the operationId FIND-OPERATION gave for the request, or NIL
when it gave none. STATUS is the integer status. CONTENT-TYPE is the value of
the Content-Type header exactly as sent, or NIL when there was none. HEADERS
is an alist of (lowercase-name . value) strings. BODY is the octets of the
body, or NIL. HEAD? is true for the answer to a HEAD request. Nothing is
changed; anything else is a TYPE-ERROR.

The response object is, for an OPERATION-ID, the one of that operation whose
key is the status in decimal, a reference to components/responses being
followed; no range key and no default is looked at. For NIL it is the base's
component for the status: NotFoundResponse for 404, MethodNotAllowedResponse
for 405, and for the statuses of +ADDED-RESPONSES+ their component (a refusal
made before a route is found names no operation).

- :UNKNOWN-OPERATION: OPERATION-ID is no operationId of DOCUMENT.
- :UNDOCUMENTED-STATUS: there is no such response object. Detail: the status.
- :UNDOCUMENTED-MEDIA-TYPE: CONTENT-TYPE is not exactly a key of the response's
  content (so \"application/json; charset=utf-8\" is none), or there is a
  body and no CONTENT-TYPE, or the response has no content and there is a
  body or a CONTENT-TYPE. No detail.
- :MISSING-BODY: the response has content, HEAD? is false and BODY is NIL or
  empty.
- :INVALID-BODY: the media type has a schema and the body does not hold to
  it. For a media type that is application/json or ends in +json the body is
  read with KONBINI.LIB.JSON:PARSE-JSON (a body it refuses is this fault);
  for one that begins text/ the instance is the body as a UTF-8 string.
  Detail: the first violation's schema pointer, or the reason a body cannot be
  read. Also, for a body of application/problem+json that the schema does not
  refuse and that is an object, when its status member is not STATUS, its type
  is not the problem URN of its code, or, where HEADERS have an x-request-id,
  its request_id is not that value or its instance does not end with it, or
  when it has an extension member that the declaration of its code does not show
  (problem-codes.lisp), or lacks one that it shows; a shared code has none.
  Detail: the member's name.
- :BODY-ON-HEAD: HEAD? is true and BODY is not NIL and not empty.
- :MISSING-HEADER: a header the response object declares with required true
  is not in HEADERS (names compare without case). Detail: the name.
- :INVALID-HEADER: a declared header that is present has a schema its value
  does not hold to. The value is a string: for a schema of type integer or
  number it is first read as a JSON number, and a value that is none is this
  fault. Detail: the name.
- :UNDOCUMENTED-HEADER: a header of HEADERS named cache-control, etag,
  location, retry-after, www-authenticate or allow (without case) that the
  response object does not declare. An undeclared Cache-Control passes when
  every value of it is ADR 0003's default: \"private, no-store\" for a status
  below 400 of an operation whose security is not the empty array; \"no-store\"
  for a status of 400 or above, for an operation whose security is the empty
  array, and for no operation. No other header is looked at. Pointer: the
  response object; detail: the name in lower case."
  (check-type document (satisfies json-object?))
  (check-type operation-id (or null string))
  (check-type status (integer 100 599))
  (check-type content-type (or null string))
  (check-type headers (satisfies %header-alist?))
  (check-type body (or null (vector (unsigned-byte 8))))
  (append
   (if (and head? body (plusp (length body)))
       (list (%make-finding :body-on-head "" nil))
       '())
   (multiple-value-bind (response pointer reason detail)
       (%response-object document operation-id status)
     (if response
         (append (%body-answer-findings document response pointer content-type body head?
                                        status headers)
                 (%header-findings document response pointer headers)
                 (%undeclared-findings document operation-id status response pointer headers))
         (list (%make-finding reason pointer detail))))))

;;; A request against the document

(defparameter *conditional-headers* '("if-match" "if-none-match")
  "The request headers an operation must declare to be sent one (they change
what is answered). Never modified.")

(defun %parameters (document pointer)
  "The parameters of the operation at POINTER and of its path, each as (OBJECT .
POINTER), references followed; the operation's own replaces the path's of the
same name and place."
  (let ((path-pointer (subseq pointer 0 (position #\/ pointer :from-end t))))
    (flet ((of (at)
             (multiple-value-bind (holder found?) (%resolve document at)
               (let ((parameters (and found? (values (%get holder "parameters")))))
                 (if (json-array? parameters)
                     (%parameters-in-array document parameters (%pointer at "parameters"))
                     '())))))
      (let ((own (of pointer)))
        (append own
                (remove-if (lambda (entry)
                             (find-if (lambda (other)
                                        (and (equal (%get (car other) "name")
                                                    (%get (car entry) "name"))
                                             (equal (%get (car other) "in")
                                                    (%get (car entry) "in"))))
                                      own))
                           (of path-pointer)))))))

(defun %parameters-in-array (document parameters pointer)
  "The parameter objects of the array PARAMETERS at POINTER, as %PARAMETERS
answers them."
  (nlet next ((index 0) (found '()))
    (if (= index (length parameters))
        (nreverse found)
        (multiple-value-bind (object at)
            (%deref document (aref parameters index)
                    (%pointer pointer (format nil "~D" index)) "parameters")
          (next (1+ index)
                (if (json-object? object) (cons (cons object at) found) found))))))

(defun %parameter-holds? (document parameter pointer value)
  "True when VALUE, the text of a parameter, holds to the schema of PARAMETER, at
POINTER, or it has none."
  (or (not (%member? parameter "schema"))
      (let ((schema-pointer (%pointer pointer "schema")))
        (%header-holds? document schema-pointer
                        (%numeric-schema? document (values (%get parameter "schema"))
                                          schema-pointer)
                        value))))

(defun %sent-findings (document declared name values)
  "The findings of the VALUES sent for the parameter NAME, of which DECLARED is
the (OBJECT . POINTER) or NIL."
  (flet ((found (reason)
           (list (%make-finding reason (if declared (cdr declared) "")
                                (if declared
                                    (values (%get (car declared) "name"))
                                    name)))))
    (cond ((null declared) (found :undeclared-parameter))
          ((rest values) (found :repeated-parameter))
          ((not (%parameter-holds? document (car declared) (cdr declared) (first values)))
           (found :invalid-parameter))
          (t '()))))

(defun %parameter-findings (document parameters place sent same?)
  "The findings of the parameters of PLACE, \"query\" or \"header\": SENT is an
alist of (name . value), and SAME? compares two names."
  (let* ((declared (remove-if-not (lambda (entry) (equal place (values (%get (car entry) "in"))))
                                  parameters))
         (names (remove-duplicates (mapcar #'car sent) :test same? :from-end t)))
    (flet ((entry (name)
             (find name declared
                   :key (lambda (entry) (values (%get (car entry) "name")))
                   :test same?))
           (values-of (name)
             (mapcar #'cdr (remove name sent :key #'car :test-not same?))))
      (append
       (alexandria:mappend
        (lambda (name)
          (let ((found (entry name)))
            ;; an undeclared header is the server's to ignore, but for the
            ;; conditional ones
            (if (or found
                    (string= place "query")
                    (member name *conditional-headers* :test #'string-equal))
                (%sent-findings document found name (values-of name))
                '())))
        names)
       (alexandria:mappend
        (lambda (entry)
          (let ((name (values (%get (car entry) "name"))))
            (if (and (eq :true (values (%get (car entry) "required")))
                     (null (values-of name)))
                (list (%make-finding :missing-parameter (cdr entry) name))
                '())))
        declared)))))

(defun %request-body-findings (document operation pointer content-type body)
  "The findings of the body of a request for OPERATION at POINTER."
  (multiple-value-bind (declared present?) (json-object-get operation "requestBody")
    (multiple-value-bind (request at)
        (if present?
            (%deref document declared (%pointer pointer "requestBody") "requestBodies")
            (values nil nil))
      (let ((body? (and body (plusp (length body)))))
        (flet ((found (reason where detail) (list (%make-finding reason where detail))))
          (cond ((not (json-object? request))
                 (if body? (found :undocumented-body pointer nil) '()))
                ((not body?)
                 (if (eq :true (values (%get request "required")))
                     (found :missing-body at nil)
                     '()))
                (t
                 (let* ((type (and content-type
                                   (string-right-trim
                                    " " (subseq content-type 0 (position #\; content-type)))))
                        (media (and type (assoc type (%entries-of request "content")
                                                :test #'string=))))
                   (if (null media)
                       (found :undocumented-media-type at nil)
                       (let* ((media-pointer (%pointer at "content" type))
                              (detail (and (%member? (cdr media) "schema")
                                           (%invalid-body-detail
                                            document (%pointer media-pointer "schema")
                                            type body))))
                         (if detail
                             (found :invalid-body media-pointer detail)
                             '())))))))))))

(defun request-findings (document operation-id query headers content-type body)
  "The faults of one request against what DOCUMENT says of the operation
OPERATION-ID; NIL when it holds. QUERY is an alist of (name . value), the
parameters of the query, decoded, in the order sent. HEADERS is an alist of
(name . value) strings, names compared without case. CONTENT-TYPE is the value
of the Content-Type header or NIL; BODY the octets of the body or NIL. Nothing
is changed; anything else is a TYPE-ERROR. Path parameters are not looked at.

The parameters are those of the path and of the operation.

- :UNKNOWN-OPERATION: OPERATION-ID is no operationId of DOCUMENT. Detail: it.
- :UNDECLARED-PARAMETER: a query parameter, or an If-Match or If-None-Match
  header, that is not declared. Any other undeclared header passes. Detail: the
  name.
- :REPEATED-PARAMETER: a declared parameter sent twice. Detail: the name.
- :INVALID-PARAMETER: a value its schema refuses, read as RESPONSE-FINDINGS
  reads a header's. Detail: the name.
- :MISSING-PARAMETER: a query or header parameter declared with required true
  and not sent. Detail: the name.
- :UNDOCUMENTED-BODY: a body for an operation with no requestBody.
- :MISSING-BODY: no body for a requestBody with required true.
- :UNDOCUMENTED-MEDIA-TYPE: the media type, parameters aside, is not a key of
  the requestBody's content, or there is none.
- :INVALID-BODY: the body does not hold to the media type's schema, read as
  RESPONSE-FINDINGS reads one. Detail: likewise."
  (check-type document (satisfies json-object?))
  (check-type operation-id string)
  (check-type query (satisfies %header-alist?))
  (check-type headers (satisfies %header-alist?))
  (check-type content-type (or null string))
  (check-type body (or null (vector (unsigned-byte 8))))
  (multiple-value-bind (operation pointer) (%operation-named document operation-id)
    (if (null operation)
        (list (%make-finding :unknown-operation "" operation-id))
        (let ((parameters (%parameters document pointer)))
          (append (%parameter-findings document parameters "query" query #'string=)
                  (%parameter-findings document parameters "header" headers #'string-equal)
                  (%request-body-findings document operation pointer content-type body))))))

;;; The ledger

(defun %declared-problem? (value)
  "True when VALUE, the value of an Example Object of components, declares a
problem of a service (problem-codes.lisp): an object whose type is a problem
URN."
  (let ((type (and (json-object? value) (values (%get value "type")))))
    (and (stringp type) (alexandria:starts-with-subseq +problem-type-prefix+ type))))

(defun %declared-codes (document)
  "A table with the Problem, as declared, of each problem code the capabilities of
DOCUMENT declare."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (entry (%entries-of document "components" "examples") table)
      (let ((value (and (json-object? (cdr entry)) (values (%get (cdr entry) "value")))))
        (when (%declared-problem? value)
          (setf (gethash (%get value "code") table) value))))))

(defun %documented-codes (document operation declared)
  "The (STATUS CODE) of each Problem example of OPERATION's responses, in its
order, whose code is in the table DECLARED."
  (alexandria:mappend
   (lambda (member)
     (let* ((response (and (%status-key? (car member))
                           (values (%deref document (cdr member) "" "responses"))))
            (media (cdr (assoc +problem-media-type+ (%entries-of response "content")
                               :test #'string=))))
       (mapcan (lambda (example)
                 (let ((code (and (json-object? (cdr example))
                                  (values (%get (cdr example) "code")))))
                   (if (and code (gethash code declared))
                       (list (list (parse-integer (car member)) code))
                       '())))
               (and media (values (%examples-of document media ""))))))
   (%entries-of operation "responses")))

(defun %ledger-code-findings (document operation pointer declared observed exempted)
  "The findings of one operation for the codes in the table DECLARED. OBSERVED is
its table of (STATUS CODE) and EXEMPTED that of its exempted pairs, or NIL."
  (let ((documented (%documented-codes document operation declared)))
    (flet ((found (reason pair)
             (%make-finding reason pointer (format nil "~D ~A" (first pair) (second pair))))
           (in? (pair table)
             (and table (gethash pair table))))
      (append
       (mapcan (lambda (pair)
                 (if (or (not (gethash (second pair) declared))
                         (member pair documented :test #'equal))
                     '()
                     (list (found :undocumented-problem-code pair))))
               (sort (and observed (alexandria:hash-table-keys observed)) #'%pair<))
       (mapcan (lambda (pair)
                 (if (or (in? pair observed)
                         (in? (list (first pair) +problem-media-type+) exempted))
                     '()
                     (list (found :unobserved-problem-code pair))))
               documented)))))

(defun %observation? (value)
  (and (%proper-list-of? value (constantly t))
       (<= 3 (length value) 4)
       (destructuring-bind (id status content-type &optional code) value
         (and (stringp id)
              (typep status '(integer 100 599))
              (typep content-type '(or null string))
              (typep code '(or null string))))))

(defun %exemption? (value)
  (and (%proper-list-of? value (constantly t))
       (= 4 (length value))
       (%observation? (butlast value))
       (let ((reason (fourth value)))
         (and (stringp reason) (plusp (length reason))))))

(defun %observation-list? (value)
  (%proper-list-of? value #'%observation?))

(defun %exemption-list? (value)
  (%proper-list-of? value #'%exemption?))

(defun %documented-pairs (document operation)
  "The documented pairs (STATUS CONTENT-TYPE) of OPERATION, in its order."
  (alexandria:mappend
   (lambda (member)
     (let ((response (and (%status-key? (car member))
                          (values (%deref document (cdr member) "" "responses")))))
       (if (json-object? response)
           (let ((status (parse-integer (car member)))
                 (content (%entries-of response "content")))
             (if content
                 (mapcar (lambda (media) (list status (car media))) content)
                 (list (list status nil))))
           '())))
   (%entries-of operation "responses")))

(defun %pair< (left right)
  "Order of pairs (STATUS CONTENT-TYPE): by status, then no content type
first, then STRING<."
  (trivia:ematch (list left right)
    ((list (list status type) (list other-status other-type))
     (cond ((/= status other-status) (< status other-status))
           ((null type) (and other-type t))
           ((null other-type) nil)
           (t (and (string< type other-type) t))))))

(defun %pairs-by-operation (entries &optional (second-of #'third))
  "A table from each operationId of ENTRIES, observations or exemptions, to a
table of its pairs (STATUS X), X being what SECOND-OF answers for an entry: its
content type, unless given."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (entry entries table)
      (let ((pairs (or (gethash (first entry) table)
                       (setf (gethash (first entry) table) (make-hash-table :test 'equal)))))
        (setf (gethash (list (second entry) (funcall second-of entry)) pairs) t)))))

(defun %ledger-operation-findings (document operation pointer observed exempted)
  "The findings of one operation. OBSERVED and EXEMPTED are its tables of
pairs, or NIL."
  (let ((documented (%documented-pairs document operation))
        (known (make-hash-table :test 'equal))
        (none (make-hash-table :test 'equal)))
    (dolist (pair documented)
      (setf (gethash pair known) t))
    (flet ((found (reason pair)
             (%make-finding reason pointer (format nil "~{~D~@[ ~A~]~}" pair)))
           (sorted (table)
             (sort (alexandria:hash-table-keys (or table none)) #'%pair<))
           (in? (pair table)
             (and table (gethash pair table))))
      (append
       (mapcan (lambda (pair)
                 (if (gethash pair known) '() (list (found :undocumented-pair pair))))
               (sorted observed))
       (mapcan (lambda (pair)
                 (if (or (in? pair observed) (in? pair exempted))
                     '()
                     (list (found :unobserved-pair pair))))
               documented)
       (mapcan (lambda (pair)
                 (if (or (in? pair observed) (not (gethash pair known)))
                     (list (found :unused-exemption pair))
                     '()))
               (sorted exempted))))))

(defun ledger-findings (document observations &key exemptions)
  "The faults of a ledger against DOCUMENT (ADR 0008: \"the test ledger
records every observed response status/media-type pair per operationId\";
decision 27: it fails both ways); NIL when there is none. OBSERVATIONS is a
list of (OPERATION-ID STATUS CONTENT-TYPE [CODE]), one for each response a test
received from an operation, in any order and with repeats; CONTENT-TYPE is
NIL for a response with no body, and CODE is the code of a Problem, or NIL. EXEMPTIONS is a list of (OPERATION-ID STATUS
CONTENT-TYPE REASON), REASON a string that is not empty: documented pairs that
no test can honestly produce. Anything else is a TYPE-ERROR.

The documented pairs of an operation are, for each response whose key is a
status in decimal (references followed), the status with each key of its
content, or the status with NIL when it has no content.

- :UNKNOWN-OPERATION: an observation or an exemption names no operationId of
  DOCUMENT. Detail: the identifier.
- :UNDOCUMENTED-PAIR: an observed pair is not a documented pair of its
  operation. Pointer: the operation; detail: the status and content type.
- :UNOBSERVED-PAIR: a documented pair was neither observed nor exempted.
  Pointer and detail likewise.
- :UNUSED-EXEMPTION: an exempted pair was observed, or is not documented.
- :UNDOCUMENTED-PROBLEM-CODE: an observed CODE is one that a service declares
  (problem-codes.lisp) and no example of the operation's response of that status
  shows. Pointer: the operation; detail: the status and the code.
- :UNOBSERVED-PROBLEM-CODE: a declared code that a response shows was not
  observed with its status, and the status with the Problem media type is not
  exempted. Pointer and detail likewise. A shared code is not asked for.

The findings are in the order of the document's paths and operations, the
unknown operations first."
  (check-type document (satisfies json-object?))
  (check-type observations (satisfies %observation-list?))
  (check-type exemptions (satisfies %exemption-list?))
  (let ((observed (%pairs-by-operation observations))
        (codes (%pairs-by-operation (remove nil observations :key #'fourth) #'fourth))
        (declared (%declared-codes document))
        (exempted (%pairs-by-operation exemptions))
        (unknown (make-hash-table :test 'equal)))
    (dolist (entry (append observations exemptions))
      (setf (gethash (first entry) unknown) t))
    (let ((found (%map-document-operations
                  (lambda (path method operation pointer)
                    (declare (ignore path method))
                    (let ((id (%operation-id-of operation)))
                      (remhash id unknown)
                      (append
                       (%ledger-operation-findings document operation pointer
                                                   (gethash id observed)
                                                   (gethash id exempted))
                       (%ledger-code-findings document operation pointer declared
                                              (gethash id codes)
                                              (gethash id exempted)))))
                  document)))
      (append (mapcar (lambda (id) (%make-finding :unknown-operation "" id))
                      (sort (alexandria:hash-table-keys unknown) #'string<))
              found))))
