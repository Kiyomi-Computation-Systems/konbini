(in-package #:konbini.lib.openapi)

;;;; The comparison of the routes with the documented operations (ADR 0008,
;;;; "Route manifest and coverage gate"). Plain triples, as the record states
;;;; them; every function is pure.

(defparameter *method-names* (mapcar #'cons konbini.lib.http:+route-methods+ *methods*)
  "Each keyword of +ROUTE-METHODS+ with the name a path item gives it. Never
modified. The names are written out, not made by downcasing the keyword: in a
built executable a keyword's name may be a string of another type than the
compiler took it to be, and SBCL then refuses its own result (FL-OAS-04).")

(defun %method-name (method)
  "The name a path item gives METHOD, a keyword of +ROUTE-METHODS+ or its
name in either case, or NIL when METHOD is neither."
  (typecase method
    (keyword (cdr (assoc method *method-names*)))
    (string (find method *methods* :test #'string-equal))))

(defun %route-method-designator? (value)
  (and (%method-name value) t))

(defun %public-path? (value)
  "True when VALUE is a string that begins with a slash."
  (and (stringp value)
       (plusp (length value))
       (char= #\/ (char value 0))))

(defun %non-empty-string? (value)
  (and (stringp value) (plusp (length value))))

(defun make-route-triple (method template operation-id)
  "The ROUTE-TRIPLE of METHOD, TEMPLATE and OPERATION-ID. METHOD is a keyword
of KONBINI.LIB.HTTP:+ROUTE-METHODS+ or its name as a string in either case,
and is held in lower case (\"get\"), as a path item names it. TEMPLATE is a
composed public path as the route table and the document hold it, such as
/api/v1/archives/bookmarks/{bookmark_id} or /openapi.json: a string that
begins with a slash. It is held as given and not parsed: the route table
and the checks of the fragments and the mounts have judged its parts, and
KONBINI.LIB.HTTP:PARSE-ROUTE-TEMPLATE reads mount-relative templates only.
OPERATION-ID is a string that is not empty. Anything else is a TYPE-ERROR
\(by CHECK-TYPE)."
  (check-type method (satisfies %route-method-designator?))
  (check-type template (satisfies %public-path?))
  (check-type operation-id (satisfies %non-empty-string?))
  (%make-route-triple (%method-name method) (copy-seq template) (copy-seq operation-id)))

(defun %parameter-segment? (segment)
  "True when SEGMENT, a string, begins with { and ends with }."
  (let ((end (length segment)))
    (and (> end 1)
         (char= #\{ (char segment 0))
         (char= #\} (char segment (1- end))))))

(defun place-key (template)
  "The text of TEMPLATE, a composed public path, with every parameter's name
erased: \"/api/v1/archives/bookmarks/{}\" for
\"/api/v1/archives/bookmarks/{bookmark_id}\". A parameter is a whole segment
that begins with { and ends with }; any other segment is kept as it is. Two
composed paths are structurally ambiguous exactly when their keys are
STRING=, as KONBINI.LIB.HTTP:TEMPLATE-STRUCTURAL-KEY says of mount-relative
templates. Not exported: COMPOSE uses it for its :DUPLICATE-PATH rule."
  (check-type template string)
  (format nil "~{~A~^/~}"
          (mapcar (lambda (segment)
                    (if (%parameter-segment? segment) "{}" segment))
                  (uiop:split-string template :separator "/"))))

(defun table-triples (table)
  "The triples of TABLE, a KONBINI.LIB.HTTP:ROUTE-TABLE: one for each route of
ROUTE-TABLE-ROUTES, of its method, its composed path template and its
operation's identifier, in that list's order. A HEAD that is only derived
from a GET has no route and so no triple (the owner's decision 19: it is its
GET's operation); a HEAD a manifest declares has both."
  (check-type table route-table)
  (mapcar (lambda (route)
            (make-route-triple (route-method route)
                               (route-path-template route)
                               (operation-id (route-operation route))))
          (route-table-routes table)))

(defun %documented-triple (method path operation)
  "The triple of OPERATION, the member METHOD of the path item of PATH."
  (let ((id (json-object-get operation "operationId")))
    (unless (%non-empty-string? id)
      (error 'comparison-failed :reason :documented-route-missing))
    (make-route-triple method path id)))

(defun %path-item-triples (path item)
  "The triples of the operations of ITEM, the path item of PATH, in its order.
The other members of a path item are no operations; OPTIONS and TRACE are not
among +ROUTE-METHODS+, so no route could answer them and they give no triple."
  (check-type path (satisfies %public-path?))
  (mapcan (lambda (member)
            (destructuring-bind (name . value) member
              ;; The member names of OpenAPI are in lower case only.
              (if (find name konbini.lib.http:+route-methods+
                        :test (lambda (name method)
                                (string= name (string-downcase method))))
                  (list (%documented-triple name path value))
                  '())))
          (json-object-members item)))

(defun document-triples (document)
  "The triples of DOCUMENT, a transport value with the shape of an OpenAPI
document: one for each operation under /paths, of the member name of the
operation (get, head, post, put, patch, delete), the path and the
operationId, in the order of the document. Operations under components
\(path items, callbacks) are not routes and give none. A member of paths whose
name does not begin with a slash, an x- member included, is a TYPE-ERROR, as
MAKE-ROUTE-TRIPLE's. A path item that is a $ref gives no triple (COMPOSE
refuses one). An operation with no
operationId string signals COMPARISON-FAILED with reason
:DOCUMENTED-ROUTE-MISSING and no triple. A DOCUMENT with no paths has none."
  (check-type document (satisfies json-object?))
  (multiple-value-bind (paths present?) (json-object-get document "paths")
    (if present?
        (mapcan (lambda (member)
                  (%path-item-triples (car member) (cdr member)))
                (json-object-members paths))
        '())))

(defun %triple-list? (value)
  "True when VALUE is a proper list of ROUTE-TRIPLEs."
  (%proper-list-of? value #'route-triple?))

(defun %place (triple)
  (cons (triple-method triple) (place-key (triple-template triple))))

(defun %places (triples)
  "A table from each place of TRIPLES to the list of the triples of it."
  (let ((places (make-hash-table :test 'equal)))
    (dolist (triple triples places)
      (push triple (gethash (%place triple) places)))))

(defun %same-triple? (one other)
  "True when ONE and OTHER, triples of one place, are the same triple."
  (and (string= (triple-template one) (triple-template other))
       (string= (triple-operation-id one) (triple-operation-id other))))

(defun %mismatched-triple (routes operations route-places operation-places)
  "The triple of the first contract mismatch, or NIL."
  (or (find-if (lambda (route)
                 (let* ((place (%place route))
                        (documented (gethash place operation-places)))
                   (or (rest (gethash place route-places))
                       (rest documented)
                       (and documented
                            (not (%same-triple? route (first documented)))))))
               routes)
      (find-if (lambda (operation)
                 (rest (gethash (%place operation) operation-places)))
               operations)))

(defun %unmatched-triple (triples places)
  "The first of TRIPLES whose place PLACES does not hold, or NIL."
  (find-if-not (lambda (triple) (gethash (%place triple) places))
               triples))

(defun %refuse-comparison! (reason triple)
  "Signal COMPARISON-FAILED for REASON when there is a TRIPLE at fault."
  (when triple
    (error 'comparison-failed :reason reason :triple triple)))

(defun compare-routes (routes operations)
  "T when ROUTES and OPERATIONS, proper lists of ROUTE-TRIPLEs, are the same
set, whatever their order; otherwise signal COMPARISON-FAILED. Anything but
two proper lists of ROUTE-TRIPLEs is a TYPE-ERROR.

Two triples are of one place when their methods are equal and their
templates have one PLACE-KEY: /a/{x} and /a/{y} are one place, and they are
the same triple only when the parameter names and the identifiers are equal
too.

The first of these that holds, looking at ROUTES in their order and then at
OPERATIONS in theirs:

  :OPERATION-CONTRACT-MISMATCH  a route and an operation of one place whose
        operationId, or whose template's text, differs. The triple is the
        route's.
  :UNDOCUMENTED-ROUTE           a route with no operation of its place.
  :DOCUMENTED-ROUTE-MISSING     an operation with no route of its place.

Two members of one list of one place are a fault of the caller's list and
signal the mismatch too: a set has no place twice."
  (check-type routes (satisfies %triple-list?))
  (check-type operations (satisfies %triple-list?))
  (let ((route-places (%places routes))
        (operation-places (%places operations)))
    (%refuse-comparison!
     :operation-contract-mismatch
     (%mismatched-triple routes operations route-places operation-places))
    (%refuse-comparison! :undocumented-route
                         (%unmatched-triple routes operation-places))
    (%refuse-comparison! :documented-route-missing
                         (%unmatched-triple operations route-places))
    t))
