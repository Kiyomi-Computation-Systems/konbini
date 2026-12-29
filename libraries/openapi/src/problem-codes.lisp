(in-package #:konbini.lib.openapi)

;;;; The problem codes a service owns (ADR 0003, "Error catalog ownership"; the
;;;; owner's decision in Phase 3, WP8). A service declares a code once, in one of the
;;;; fragments it contributes, and each operation it provides may show and answer the
;;;; code, whichever capability the operation is mounted under: ADR 0008 gives a
;;;; component the prefix of the fragment it stands in, and lets any fragment refer to
;;;; it by its pointer in the composed document. So Koseki's group in admin shows
;;;; #/components/examples/accounts.LastAdmin. Another service may do neither.
;;;;
;;;; A fragment has no member of its own for them (ADR 0008 fixes its
;;;; root, and it may hold no extension), so a code is declared by an Example
;;;; Object under the fragment's components/examples whose value is a Problem:
;;;;
;;;;   accounts.LastAdmin: {value: {type: "urn:kcs:konbini:problem:last-admin",
;;;;                                code: "last_admin", status: 409, ...}}
;;;;
;;;; Its type, code, status, title and detail are the catalog's entry. Each
;;;; operation that can answer the code shows it in its response of that status, by
;;;; a reference to that example, which is what the ledger holds the answers to
;;;; (LEDGER-FINDINGS).
;;;;
;;;; A member the example has beside those of ADR 0003 is an extension member, which
;;;; every Problem of the code then has (ADR 0014 gives an owned 409 "the safe metadata
;;;; of the artifact that was created"). An example cannot say that one may be left
;;;; out: its value may be null. Its schema is the fragment's own, beside the base
;;;; Problem in the schema of the response, which ADR 0008 allows ("a fragment can use
;;;; a capability-prefixed component and a base Problem Details reference in the same
;;;; response"):
;;;;
;;;;   schema: {allOf: [{$ref: "#/components/schemas/Problem"},
;;;;                    {$ref: "#/components/schemas/accounts.LastAdminMembers"}]}
;;;;
;;;; So a Problem under components/examples is always a declaration: a fragment
;;;; cannot keep a reusable example of a shared Problem there, as not_found. It
;;;; writes one inline, or refers to a response of the base. And since the
;;;; composer owns the statuses of +ADDED-RESPONSES+, which no operation may write,
;;;; a service cannot have a code of its own at one, 422 among them. Pure.

(alexandria:define-constant +problem-type-stem+ "urn:kcs:konbini:problem"
  :test #'string=
  :documentation "A type that begins so, in any case, means to be a problem's.")

(defun %problem-shaped? (value)
  "True when VALUE, the value of an Example Object, is meant as a Problem: an object
with the members type, title and status, or whose type begins, in any case, with
+PROBLEM-TYPE-STEM+."
  (and (json-object? value)
       (or (every (lambda (name) (%member? value name)) '("type" "title" "status"))
           (let ((type (values (%get value "type"))))
             (and (stringp type)
                  (alexandria:starts-with-subseq +problem-type-stem+ type :test #'char-equal))))))

(defun %fragment-declarations (fragment)
  "The conses (POINTER . PROBLEM) of the problems FRAGMENT declares, in its order.
A value that is meant as a Problem and has not the type of one is :BAD-PROBLEM."
  (mapcan (lambda (entry)
            (let ((value (and (json-object? (cdr entry)) (values (%get (cdr entry) "value"))))
                  (at (%pointer "/components" "examples" (car entry))))
              (cond ((%declared-problem? value) (list (cons at value)))
                    ((%problem-shaped? value)
                     (%compose-fault :bad-problem (%fragment-capability fragment) at "bad-type"))
                    (t '()))))
          (%entries-of (%fragment-document fragment) "components" "examples")))

;;; What a fragment shows. A reference is followed inside the fragments of its service
;;; alone, so one that leads out of them is refused, and never passed over: the
;;; composed document would show a problem that was not looked at here.

(defstruct (part (:constructor %make-part (service fragment own))
                 (:copier nil)
                 (:predicate nil)
                 (:conc-name %part-))
  "A FRAGMENT with the name of the SERVICE that contributes it, and OWN, a JSON
object with the components of all fragments of that service."
  (service "" :type string :read-only t)
  (fragment nil :read-only t)
  (own nil :read-only t))

(defun %part-capability (part)
  (%fragment-capability (%part-fragment part)))

(defun %part-document (part)
  (%fragment-document (%part-fragment part)))

(defun %own-components (fragments)
  "A JSON object with components alone: those of FRAGMENTS, the fragments of one
service, a section with the keys of each in turn. Of two equal keys the first stands;
COMPOSE refuses them."
  (json-object-from-alist
   (list (cons "components"
               (json-object-from-alist
                (mapcar (lambda (section)
                          (cons section
                                (json-object-from-alist
                                 (remove-duplicates
                                  (alexandria:mappend
                                   (lambda (fragment)
                                     (%entries-of (%fragment-document fragment)
                                                  "components" section))
                                   fragments)
                                  :key #'car :test #'string= :from-end t))))
                        *component-sections*))))))

(defun %parts (contributions)
  "The PARTs of CONTRIBUTIONS, conses (SERVICE . FRAGMENT), in ascending order of
capability and then of service."
  (let ((fragments (make-hash-table :test 'equal))
        (own (make-hash-table :test 'equal))
        (sorted (stable-sort (sort (copy-list contributions) #'string< :key #'car)
                             #'string< :key (lambda (entry) (%fragment-capability (cdr entry))))))
    (dolist (entry (reverse sorted))
      (push (cdr entry) (gethash (car entry) fragments)))
    (maphash (lambda (service list) (setf (gethash service own) (%own-components list)))
             fragments)
    (mapcar (lambda (entry) (%make-part (car entry) (cdr entry) (gethash (car entry) own)))
            sorted)))

(defun %own-reference? (part holder section)
  "True when HOLDER, a JSON value, is no reference, or one to a component of SECTION
that a fragment of PART's service has."
  (or (not (and (json-object? holder) (%member? holder "$ref")))
      (let ((reference (values (%get holder "$ref"))))
        (and (stringp reference)
             (%component-reference? reference section)
             (nth-value 1 (%resolve (%part-own part) (subseq reference 1)))))))

(defun %base-response? (holder)
  "True when HOLDER, a reference that is not the service's own, names a response of
the base: a fragment's component keys are <capability>.<Name>, and a base's have
no dot."
  (let ((reference (values (%get holder "$ref"))))
    (and (stringp reference)
         (%component-reference? reference "responses")
         (not (find #\. reference)))))

(defun %require-own! (part holder pointer section)
  (unless (%own-reference? part holder section)
    (%compose-fault :foreign-reference (%part-capability part) pointer
                    (values (%get holder "$ref")))))

(defun %media-problems (part holder pointer status)
  "The lists (POINTER STATUS PROBLEM SCHEMA) of the Problem examples of the response
HOLDER, at POINTER of the fragment of PART, answered with STATUS, or NIL when that is not known
here; SCHEMA is that of the media type, or NIL. A
HOLDER that is a reference inside the service's fragments is followed and its examples stand
at the place it names; one to the base has none."
  (let ((document (%part-own part)))
    (unless (or (%own-reference? part holder "responses") (%base-response? holder))
      (%require-own! part holder pointer "responses"))
    (multiple-value-bind (response at) (%deref document holder pointer "responses")
      (let ((media (cdr (assoc +problem-media-type+ (%entries-of response "content")
                               :test #'string=))))
        (if (null media)
            '()
            (let ((at (%pointer at "content" +problem-media-type+)))
              (dolist (entry (%entries-of media "examples"))
                (%require-own! part (cdr entry) (%pointer at "examples" (car entry))
                               "examples"))
              (mapcan (lambda (example)
                        (if (json-object? (cdr example))
                            (list (list (car example) status (cdr example)
                                        (values (%get media "schema"))))
                            '()))
                      (values (%examples-of document media at)))))))))

(defun %operation-problems (part)
  "%MEDIA-PROBLEMS of every response of the operations under the paths of PART. A
callback's answers are another server's."
  (alexandria:mappend
   (lambda (path)
     (alexandria:mappend
      (lambda (member)
        (alexandria:mappend
         (lambda (response)
           (%media-problems part (cdr response)
                            (%pointer "/paths" (car path) (car member) "responses"
                                      (car response))
                            (and (%status-key? (car response)) (parse-integer (car response)))))
         (%entries-of (cdr member) "responses")))
      (%item-operations (cdr path))))
   (%entries-of (%part-document part) "paths")))

(defun %component-problems (part)
  "%MEDIA-PROBLEMS of the response components of the fragment of PART."
  (alexandria:mappend
   (lambda (response)
     (%media-problems part (cdr response) (%pointer "/components" "responses" (car response))
                      nil))
   (%entries-of (%part-document part) "components" "responses")))

(defun %extension-names (problem)
  "The names of the extension members of PROBLEM, a JSON object, in its order."
  (remove-if (lambda (name) (member name +problem-members+ :test #'string=))
             (mapcar #'car (json-object-members problem))))

(defun %problem-entry (problem)
  "The catalog entry, plain data, that PROBLEM, a JSON object, declares."
  (flet ((member-of (name) (values (%get problem name))))
    (list :type (member-of "type") :code (member-of "code") :status (member-of "status")
          :title (member-of "title") :detail (member-of "detail")
          :members (%extension-names problem))))

(defun %duplicate-detail (code owner service)
  "What :DUPLICATE-PROBLEM-CODE says of CODE, which OWNER has and SERVICE declares."
  (if (string= owner service)
      (format nil "~A, twice by the service ~A" code service)
      (format nil "~A, by the services ~A and ~A" code owner service)))

(defun %with-declared (catalog part pointer problem)
  "CATALOG with PROBLEM, declared at POINTER of the fragment of PART and owned by its
service, else COMPOSITION-FAILED."
  (let* ((capability (%part-capability part))
         (service (%part-service part))
         (code (values (%get problem "code")))
         (taken (and (stringp code) (find-catalog-entry catalog code))))
    (when taken
      (if (entry-owner taken)
          (%compose-fault :duplicate-problem-code capability pointer
                          (%duplicate-detail code (entry-owner taken) service))
          (%compose-fault :shared-problem-code capability pointer code)))
    (handler-case (extend-problem-catalog catalog service (list (%problem-entry problem)))
      (catalog-invalid (condition)
        (%compose-fault :bad-problem capability pointer
                        (string-downcase (symbol-name (catalog-invalid-reason condition))))))))

(defun %applied-schemas (document schema)
  "The schema objects that hold for every instance of SCHEMA, a JSON value: itself, and
through $ref and allOf alone those it leads to in DOCUMENT, a service's. One that
refers to a schema of the base is among them and is not followed."
  (let ((seen (make-hash-table :test 'eq)))
    (labels ((walk (schema)
               (if (or (not (json-object? schema)) (gethash schema seen))
                   '()
                   (let ((reference (values (%get schema "$ref")))
                         (parts (values (%get schema "allOf"))))
                     (setf (gethash schema seen) t)
                     (cons schema
                           (append (and (stringp reference)
                                        (alexandria:starts-with #\# reference)
                                        (walk (values (%resolve document (subseq reference 1)))))
                                   (and (json-array? parts)
                                        (alexandria:mappend #'walk (coerce parts 'list)))))))))
      (walk schema))))

(defun %undescribed-member (document schema names)
  "The first of \"Problem\" and NAMES, extension members, that SCHEMA does not judge in
every instance: it does not hold the base Problem, or no property of the name. NIL
when it judges each. An anyOf or a oneOf does not count: the base Problem is open, so
a wrong member would pass as one."
  (let ((applied (%applied-schemas document schema)))
    (if (notany (lambda (schema)
                  (equal "#/components/schemas/Problem" (values (%get schema "$ref"))))
                applied)
        "Problem"
        (find-if-not (lambda (name)
                       (some (lambda (schema)
                               (assoc name (%entries-of schema "properties") :test #'string=))
                             applied))
                     names))))

(defun %check-shown-members (document capability pointer entry problem schema)
  "Refuse PROBLEM, of ENTRY and shown at POINTER, unless its extension members are those
of ENTRY and SCHEMA, of its media type in DOCUMENT, judges each."
  (let* ((shown (%extension-names problem))
         (declared (entry-members entry))
         (other (or (first (set-difference shown declared :test #'string=))
                    (first (set-difference declared shown :test #'string=)))))
    (when other
      (%compose-fault :problem-member-mismatch capability pointer other))
    (let ((undescribed (and declared (%undescribed-member document schema declared))))
      (when undescribed
        (%compose-fault :undescribed-problem-member capability pointer undescribed)))))

(defun %check-shown-problem (catalog part pointer status problem schema)
  "Refuse PROBLEM, shown at POINTER of the fragment of PART with STATUS or NIL, unless
its code is shared or its service's own and its status, the response's and the code's
are one, and then by %CHECK-SHOWN-MEMBERS with SCHEMA."
  (let* ((capability (%part-capability part))
         (code (values (%get problem "code")))
         (entry (and (stringp code) (find-catalog-entry catalog code))))
    (unless (and entry (member (entry-owner entry) (list nil (%part-service part))
                                 :test #'equal))
      (%compose-fault :undeclared-problem-code capability pointer (and (stringp code) code)))
    (let ((own (entry-status entry)))
      (unless (and (eql own (values (%get problem "status")))
                   (or (null status) (= own status)))
        (%compose-fault :problem-status-mismatch capability pointer code)))
    (%check-shown-members (%part-own part) capability pointer entry problem schema)))

(defun %check-shown-problems (catalog part seen)
  "Refuse a fault in what the fragment of PART shows, and mark in the table SEEN each
code that one of its operations shows."
  (dolist (entry (%entries-of (%part-document part) "components" "examples"))
    (%require-own! part (cdr entry) (%pointer "/components" "examples" (car entry))
                   "examples"))
  (flet ((check (shown)
           (destructuring-bind (pointer status problem schema) shown
             (%check-shown-problem catalog part pointer status problem schema))))
    (dolist (shown (%operation-problems part))
      (check shown)
      (setf (gethash (%get (third shown) "code") seen) t))
    (mapc #'check (%component-problems part))))

(defun %check-used (part seen)
  "Refuse the first code that the fragment of PART declares and the table SEEN lacks."
  (dolist (declaration (%fragment-declarations (%part-fragment part)))
    (let ((code (values (%get (cdr declaration) "code"))))
      (unless (gethash code seen)
        (%compose-fault :unused-problem-code (%part-capability part) (car declaration)
                        code)))))

(defun %contributions? (value)
  "True when VALUE is a proper list of conses (SERVICE . FRAGMENT)."
  (and (alexandria:proper-list-p value)
       (every (lambda (entry)
                (and (consp entry) (stringp (car entry)) (plusp (length (car entry)))
                     (fragment? (cdr entry))))
              value)))

(defun compose-problems (catalog contributions)
  "The PROBLEM-CATALOG of an application whose shared problems are CATALOG and
whose enabled services contribute CONTRIBUTIONS, conses (SERVICE . FRAGMENT) of a
service's name and a FRAGMENT, in any order: the shared entries, then those each
fragment declares (see the head of this file), the fragments in ascending order of
capability and then of service, each entry with its service as ENTRY-OWNER. A service
may contribute several fragments, and several services one each of the same
capability, as they do for the administration. No argument is changed.

Signals COMPOSITION-FAILED, its CAPABILITY and POINTER in that fragment, with the
first fault, the declarations of every fragment before what any shows; for the
declarations:

  :SHARED-PROBLEM-CODE      a declared code that CATALOG has. Detail: the code.
  :DUPLICATE-PROBLEM-CODE   a declared code that another service declares, or the
                            same twice, in one fragment or two. Detail: the code
                            and the names of both services, or of the one.
  :BAD-PROBLEM              a declared Problem that is no catalog entry. Detail:
                            the reason of READ-PROBLEM-CATALOG, in lowercase.
                            Also an example component whose value has the members
                            type, title and status, or a type that begins with
                            +PROBLEM-TYPE-STEM+ in any case, and whose type has
                            not +PROBLEM-TYPE-PREFIX+: \"bad-type\"; and an
                            extension member whose name is not snake_case:
                            \"bad-members\".

then, for each fragment in that order:

  :FOREIGN-REFERENCE        an example component, an example of a Problem, or a
                            response of an operation or a component, that is a
                            reference and names nothing a fragment of the same
                            service has, another service's component among it; but
                            a response may be the base's. Detail: the reference.
  :UNDECLARED-PROBLEM-CODE  a Problem example of a response of the fragment whose
                            code is neither shared nor declared by the service:
                            another service's code is not its own. Detail: the
                            code, or NIL when it has none.
  :PROBLEM-STATUS-MISMATCH  such a Problem, shared or its own, whose status, or
                            the response it stands in, is not the status its code
                            has in the catalog. Detail: the code.
  :PROBLEM-MEMBER-MISMATCH  such a Problem whose extension members are not those of
                            the declaration of its code; a shared code has none.
                            Detail: the first name that one has and not the other.
  :UNDESCRIBED-PROBLEM-MEMBER  such a Problem with extension members, where the
                            schema of the response does not hold, through $ref and
                            allOf alone, the base Problem and a property for each
                            of them. Detail: Problem, or the member's name.

and last, for each fragment again:

  :UNUSED-PROBLEM-CODE      a declared code that no operation of the service
                            shows, a code at a status of +ADDED-RESPONSES+ always
                            among them. Detail: the code."
  (check-type catalog problem-catalog)
  (check-type contributions (satisfies %contributions?))
  (let* ((parts (%parts contributions))
         (seen (make-hash-table :test 'equal))
         (extended (reduce (lambda (catalog part)
                             (reduce (lambda (catalog declaration)
                                       (%with-declared catalog part (car declaration)
                                                       (cdr declaration)))
                                     (%fragment-declarations (%part-fragment part))
                                     :initial-value catalog))
                           parts
                           :initial-value catalog)))
    (dolist (part parts)
      (%check-shown-problems extended part seen))
    (dolist (part parts extended)
      (%check-used part seen))))
