(in-package #:konbini.lib.openapi)

;;;; The schema evaluator (ADR 0008, "Validation, artifacts, and
;;;; publication"; the plan's decision 18). It is not a JSON Schema
;;;; implementation: it evaluates the keywords of two profiles and refuses,
;;;; with a typed condition, a schema that uses any other. Every function is
;;;; pure and keeps no state between calls.
;;;;
;;;; A schema is a konbini.lib.json value, :TRUE, :FALSE or an object, that
;;;; stands in a DOCUMENT at a JSON Pointer. References are resolved in that
;;;; same document and nowhere else.

(alexandria:define-constant +schema-profiles+ '(:official :fragment) :test #'equal
  :documentation "The profiles a schema is read under. :OFFICIAL is that of
the pinned official OpenAPI schema; :FRAGMENT is that of a Schema Object in a
capability fragment, the base document or the composed document.")

(defconstant +violation-limit+ 16
  "The most violations VALIDATE answers. It stops looking when it has them.")

(defconstant +%run-limit+ 32
  "The most in-place keywords CHECK-SCHEMA accepts one inside the other at one
value.")

(defconstant +evaluation-depth-limit+ (* (1+ +%run-limit+) (1+ konbini.lib.json:+json-max-depth+))
  "The most evaluations of schema objects VALIDATE nests one inside the other.
A schema CHECK-SCHEMA accepts nests at most +%RUN-LIMIT+ plus one at one value,
and an instance has at most +JSON-MAX-DEPTH+ plus one values one inside the
other, so it never reaches this: 33 times 65, 2145. Measured on SBCL 2.6.11,
x86-64, with the default control stack and the development policy, the policy
that uses the most: the heaviest links, allOf, anyOf and oneOf, exhaust it
between 4700 and 4800 nested evaluations, $ref alone at about 6400. So the
limit leaves a factor of 2.1 for the caller's own frames; a test runs half
as much again as the limit.")

(defparameter *official-keywords*
  '("$comment" "$defs" "$dynamicAnchor" "$dynamicRef" "$id" "$ref" "$schema"
    "additionalProperties" "allOf" "anyOf" "const" "default" "dependentSchemas"
    "description" "else" "enum" "format" "if" "items" "maxProperties" "minItems"
    "minProperties" "not" "oneOf" "pattern" "patternProperties" "properties"
    "propertyNames" "required" "then" "type" "unevaluatedProperties")
  "The keywords of the :OFFICIAL profile: exactly those the pinned schema uses.")

(defparameter *fragment-keywords*
  '("$comment" "$ref"
    "type" "enum" "const"
    "properties" "required" "additionalProperties" "minProperties" "maxProperties"
    "items" "minItems" "maxItems" "uniqueItems"
    "minLength" "maxLength" "pattern" "format"
    "minimum" "maximum" "exclusiveMinimum" "exclusiveMaximum"
    "allOf" "anyOf" "oneOf" "not"
    "title" "description" "default" "example" "examples" "deprecated" "readOnly"
    "writeOnly" "discriminator" "externalDocs")
  "The keywords of the :FRAGMENT profile. A member whose name begins with x-
is allowed too and is a note. $id, $schema, $anchor, $dynamicRef,
$dynamicAnchor, $recursiveRef, $defs, nullable and every other name are
refused.")

(defstruct (violation (:constructor %make-violation (instance-pointer schema-pointer keyword))
                      (:predicate violation?)
                      (:copier nil))
  "One way an instance does not hold to a schema. It carries places and the
keyword, and nothing of the instance or of the schema's values."
  (instance-pointer "" :type string :read-only t)
  (schema-pointer "" :type string :read-only t)
  (keyword "" :type string :read-only t))

(setf (documentation 'violation-instance-pointer 'function)
      "The JSON Pointer of the value, in the instance, that does not hold; the
empty string is the instance itself."
      (documentation 'violation-schema-pointer 'function)
      "The JSON Pointer, in the document, of the keyword that refused it: the
schema's own pointer followed by the keyword's name and, for required, the
index of the missing name."
      (documentation 'violation-keyword 'function)
      "The name of the keyword that refused it, such as \"required\".")

;;; Pointers

(defun %json-pointer? (value)
  "True when VALUE is a string holding a JSON Pointer (RFC 6901)."
  (and (stringp value)
       (or (string= value "") (char= (char value 0) #\/))
       (nlet next ((start 0))
         (let ((tilde (position #\~ value :start start)))
           (cond ((null tilde) t)
                 ((and (< (1+ tilde) (length value))
                       (find (char value (1+ tilde)) "01"))
                  (next (+ tilde 2)))
                 (t nil))))))

(defun %unescape (token)
  "The name TOKEN, a reference token of a JSON Pointer, stands for."
  (with-output-to-string (out)
    (nlet next ((start 0))
      (let ((tilde (position #\~ token :start start)))
        (write-string token out :start start :end tilde)
        (when tilde
          (write-char (if (char= (char token (1+ tilde)) #\1) #\/ #\~) out)
          (next (+ tilde 2)))))))

(defun %element (pointer index)
  "The pointer of the element INDEX of the array at POINTER."
  (format nil "~A/~D" pointer index))

(defun %index (token array)
  "The index TOKEN names in ARRAY, or NIL: digits with no leading zero, below
the length."
  (and (plusp (length token))
       (every (lambda (character) (char<= #\0 character #\9)) token)
       (or (string= token "0") (char/= (char token 0) #\0))
       (let ((index (parse-integer token)))
         (and (< index (length array)) index))))

(defun %resolve (document pointer)
  "Two values: the value at POINTER, a JSON Pointer, in DOCUMENT, and true;
or NIL and NIL when there is none."
  (if (string= pointer "")
      (values document t)
      (nlet next ((value document) (start 1))
        (let* ((end (position #\/ pointer :start start))
               (token (%unescape (subseq pointer start end))))
          (multiple-value-bind (inner found?)
              (cond ((json-object? value) (json-object-get value token))
                    ((json-array? value)
                     (let ((index (%index token value)))
                       (if index (values (svref value index) t) (values nil nil))))
                    (t (values nil nil)))
            (cond ((not found?) (values nil nil))
                  (end (next inner (1+ end)))
                  (t (values inner t))))))))

;;; What one call knows

(defstruct (%context (:constructor %new-context (document profile anchors depth-limit)))
  "What one call of CHECK-SCHEMA or VALIDATE holds, and no longer: the tables
are its own. ANCHORS maps each $dynamicAnchor name of DOCUMENT to the pointers
of the schemas that hold it; PATTERNS each pattern to its matcher or NIL;
JUDGED each schema pointer whose keywords have been judged; ANSWERS what a
reference answered, or :ACTIVE while it is being evaluated. DEPTH-LIMIT is
+EVALUATION-DEPTH-LIMIT+ but in the test that measures the stack."
  (document :null :read-only t)
  (profile :fragment :read-only t)
  (anchors nil :type hash-table :read-only t)
  (depth-limit +evaluation-depth-limit+ :type fixnum :read-only t)
  (patterns (make-hash-table :test 'equal) :read-only t)
  (judged (make-hash-table :test 'equal) :read-only t)
  (answers (make-hash-table :test 'equal) :read-only t))

(defun %schema-fault (reason pointer &optional keyword)
  (error 'schema-invalid :reason reason :pointer pointer :keyword keyword))

(defun %subschemas (schema pointer)
  "The schemas that stand directly under the keywords of the object SCHEMA at
POINTER, in the order of its members: lists (KEYWORD POINTER SCHEMA IN-PLACE?),
IN-PLACE? true when evaluating it looks at the value SCHEMA looks at. A
keyword value of the wrong shape has none."
  (let ((conditional? (nth-value 1 (json-object-get schema "if"))))
    (flet ((one (name value in-place?)
             (list (list name (%pointer pointer name) value in-place?)))
           (by-name (name value in-place?)
             (if (json-object? value)
                 (mapcar (lambda (member)
                           (list name (%pointer (%pointer pointer name) (car member))
                                 (cdr member) in-place?))
                         (json-object-members value))
                 '()))
           (by-index (name value)
             (if (json-array? value)
                 (let ((base (%pointer pointer name)))
                   (nlet next ((index (1- (length value))) (found '()))
                     (if (minusp index)
                         found
                         (next (1- index)
                               (cons (list name (%element base index) (svref value index) t)
                                     found)))))
                 '())))
      (alexandria:mappend
       (lambda (member)
         (destructuring-bind (name . value) member
           (cond ((member name '("properties" "patternProperties" "$defs") :test #'string=)
                  (by-name name value nil))
                 ((string= name "dependentSchemas") (by-name name value t))
                 ((member name '("allOf" "anyOf" "oneOf") :test #'string=) (by-index name value))
                 ((member name '("items" "additionalProperties" "propertyNames"
                                 "unevaluatedProperties")
                          :test #'string=)
                  (one name value nil))
                 ((member name '("not" "if") :test #'string=) (one name value t))
                 ((member name '("then" "else") :test #'string=)
                  (one name value conditional?))
                 (t '()))))
       (json-object-members schema)))))

(defun %anchors (document pointer)
  "The table of the $dynamicAnchor names of the schemas of DOCUMENT: those
that stand under keywords from its root, and from POINTER."
  (let ((anchors (make-hash-table :test 'equal))
        (seen (make-hash-table :test 'equal)))
    (nlet next ((pending (multiple-value-bind (schema found?) (%resolve document pointer)
                           (list* (cons "" document)
                                  (if found? (list (cons pointer schema)) '())))))
      (if (endp pending)
          anchors
          (destructuring-bind (at . schema) (first pending)
            (if (or (not (json-object? schema)) (gethash at seen))
                (next (rest pending))
                (multiple-value-bind (name named?) (json-object-get schema "$dynamicAnchor")
                  (setf (gethash at seen) t)
                  (when (and named? (stringp name))
                    (push at (gethash name anchors)))
                  (next (revappend (reverse (mapcar (lambda (entry)
                                                      (cons (second entry) (third entry)))
                                                    (%subschemas schema at)))
                                   (rest pending))))))))))

(defun %make-context (document profile pointer
                      &optional (depth-limit +evaluation-depth-limit+))
  (%new-context document profile
                (if (eq profile :official)
                    (%anchors document pointer)
                    (make-hash-table :test 'equal))
                depth-limit))

(defun %pattern (context text)
  "The matcher of the pattern TEXT, or NIL; compiled once in a call."
  (let ((patterns (%context-patterns context)))
    (multiple-value-bind (matcher known?) (gethash text patterns)
      (if known?
          matcher
          (setf (gethash text patterns) (compile-pattern text))))))

;;; References

(defun %ref-target (context value pointer)
  "The pointer the $ref VALUE of the schema at POINTER names."
  (unless (and (stringp value)
               (plusp (length value))
               (char= (char value 0) #\#)
               (not (find #\% value))
               (%json-pointer? (subseq value 1))
               (or (eq (%context-profile context) :official)
                   (alexandria:starts-with-subseq "#/components/schemas/" value)))
    (%schema-fault :bad-reference pointer "$ref"))
  (subseq value 1))

(defun %dynamic-target (context value pointer)
  "The pointer of the schema the $dynamicRef VALUE of the schema at POINTER
names."
  (let ((found (and (stringp value)
                    (plusp (length value))
                    (char= (char value 0) #\#)
                    (gethash (subseq value 1) (%context-anchors context)))))
    (unless found
      (%schema-fault :bad-reference pointer "$dynamicRef"))
    (first found)))

;;; The keywords of one schema object

(defun %type-name? (value)
  (and (member value '("null" "boolean" "object" "array" "string" "number" "integer")
               :test #'equal)
       t))

(defun %distinct-strings? (value)
  "True when VALUE is an array of strings, no two the same."
  (and (json-array? value)
       (every #'stringp value)
       (let ((sorted (sort (copy-seq value) #'string<)))
         (nlet next ((index 1))
           (cond ((>= index (length sorted)) t)
                 ((string= (svref sorted (1- index)) (svref sorted index)) nil)
                 (t (next (1+ index))))))))

(defun %keyword? (name profile)
  (ecase profile
    (:official (and (member name *official-keywords* :test #'string=) t))
    (:fragment (or (and (member name *fragment-keywords* :test #'string=) t)
                   (alexandria:starts-with-subseq "x-" name)))))

(defun %judge-keyword (context name value pointer)
  "Signals SCHEMA-INVALID when the member NAME with VALUE of the schema object
at POINTER is outside the profile."
  (flet ((shape (right?)
           (unless right?
             (%schema-fault :bad-keyword-value pointer name))))
    (unless (%keyword? name (%context-profile context))
      (%schema-fault :unknown-keyword pointer name))
    (cond ((string= name "type")
           (shape (or (%type-name? value)
                      (and (%distinct-strings? value)
                           (plusp (length value))
                           (every #'%type-name? value)))))
          ((member name '("enum" "allOf" "anyOf" "oneOf") :test #'string=)
           (shape (and (json-array? value) (plusp (length value)))))
          ((string= name "required") (shape (%distinct-strings? value)))
          ((member name '("minLength" "maxLength" "minItems" "maxItems"
                          "minProperties" "maxProperties")
                   :test #'string=)
           (shape (typep value '(integer 0))))
          ((member name '("minimum" "maximum" "exclusiveMinimum" "exclusiveMaximum")
                   :test #'string=)
           (shape (realp value)))
          ((member name '("properties" "dependentSchemas" "$defs") :test #'string=)
           (shape (json-object? value)))
          ((string= name "patternProperties")
           (shape (json-object? value))
           (unless (every (lambda (member) (%pattern context (car member)))
                          (json-object-members value))
             (%schema-fault :bad-pattern pointer name)))
          ((string= name "pattern")
           (shape (stringp value))
           (unless (%pattern context value)
             (%schema-fault :bad-pattern pointer name)))
          ((string= name "format")
           (shape (stringp value))
           (unless (format-allowed? value (%context-profile context))
             (%schema-fault :unknown-format pointer name)))
          ((string= name "uniqueItems") (shape (member value '(:true :false))))
          ((member name '("$id" "$schema") :test #'string=)
           (shape (string= pointer "")))
          ((string= name "$dynamicAnchor")
           (shape (not (and (stringp value)
                            (rest (gethash value (%context-anchors context)))))))
          ((string= name "$ref") (%ref-target context value pointer))
          ((string= name "$dynamicRef") (%dynamic-target context value pointer)))))

(defun %judge! (context schema pointer)
  "Judges the keywords of the object SCHEMA at POINTER, once in a call."
  (unless (gethash pointer (%context-judged context))
    (mapc (lambda (member)
            (%judge-keyword context (car member) (cdr member) pointer))
          (json-object-members schema))
    (setf (gethash pointer (%context-judged context)) t)))

;;; CHECK-SCHEMA

(defun %successors (context schema pointer)
  "The schemas CHECK-SCHEMA goes to from the object SCHEMA at POINTER, as
%SUBSCHEMAS answers them, with the targets of its references."
  (flet ((reference (keyword target)
           (multiple-value-bind (inner found?) (%resolve (%context-document context) target)
             (unless found?
               (%schema-fault :missing-reference pointer keyword))
             (list (list keyword target inner t)))))
    (append (multiple-value-bind (value there?) (json-object-get schema "$ref")
              (if there?
                  (reference "$ref" (%ref-target context value pointer))
                  '()))
            (multiple-value-bind (value there?) (json-object-get schema "$dynamicRef")
              (if there?
                  (reference "$dynamicRef" (%dynamic-target context value pointer))
                  '()))
            (%subschemas schema pointer))))

(defun %check-runs! (pointers edges)
  "Signals :REFERENCE-LOOP when the graph EDGES, from each pointer to the
lists (KEYWORD . POINTER) of what it looks at the same value with, has a ring,
and :TOO-DEEP when a path of it has more than +%RUN-LIMIT+ edges. POINTERS are
all its nodes. The walk keeps its own stack."
  (let ((colours (make-hash-table :test 'equal))
        ;; the edges of the longest path from each node that is done
        (heights (make-hash-table :test 'equal)))
    (flet ((enter! (pointer)
             (setf (gethash pointer colours) :open)
             (cons pointer (gethash pointer edges))))
      (dolist (root pointers)
        (unless (gethash root colours)
          (nlet next ((stack (list (enter! root))))
            (unless (endp stack)
              (destructuring-bind (at . remaining) (first stack)
                (if (endp remaining)
                    (progn (setf (gethash at colours) :done
                                 (gethash at heights)
                                 (reduce (lambda (highest edge)
                                           (max highest (1+ (gethash (cdr edge) heights))))
                                         (gethash at edges)
                                         :initial-value 0))
                           (next (rest stack)))
                    (destructuring-bind (keyword . target) (first remaining)
                      (let ((below (cons (cons at (rest remaining)) (rest stack))))
                        (case (gethash target colours)
                          (:open (%schema-fault :reference-loop at keyword))
                          (:done (next below))
                          (t (next (cons (enter! target) below))))))))))))
    (let ((longest (reduce (lambda (highest pointer) (max highest (gethash pointer heights)))
                           pointers :initial-value 0)))
      (when (> longest +%run-limit+)
        (%schema-fault :too-deep (find longest pointers
                                       :key (lambda (pointer) (gethash pointer heights)))))))))

(defun %check-reached! (context pointer)
  "Judges the schema at POINTER and every schema it reaches, each once, and
then the rings and the long runs among them."
  (let ((edges (make-hash-table :test 'equal))
        (seen (make-hash-table :test 'equal)))
    (multiple-value-bind (schema found?) (%resolve (%context-document context) pointer)
      (unless found?
        (%schema-fault :missing-reference pointer))
      (nlet next ((pending (list (cons pointer schema))) (reached '()))
        (if (endp pending)
            (%check-runs! (nreverse reached) edges)
            (destructuring-bind (at . schema) (first pending)
              (cond ((gethash at seen) (next (rest pending) reached))
                    (t
                     (setf (gethash at seen) t)
                     (unless (or (member schema '(:true :false)) (json-object? schema))
                       (%schema-fault :not-a-schema at))
                     (if (json-object? schema)
                         (let ((successors (progn (%judge! context schema at)
                                                  (%successors context schema at))))
                           (setf (gethash at edges)
                                 (mapcan (lambda (successor)
                                           (destructuring-bind (keyword target inner here?)
                                               successor
                                             (declare (ignore inner))
                                             (if here? (list (cons keyword target)) '())))
                                         successors))
                           (next (revappend (reverse (mapcar (lambda (entry)
                                                               (cons (second entry) (third entry)))
                                                             successors))
                                            (rest pending))
                                 (cons at reached)))
                         (next (rest pending) (cons at reached)))))))))))

;;; Evaluation
;;;
;;; %EVALUATE answers two values: the violations, at most +VIOLATION-LIMIT+,
;;; and the members of the instance that were evaluated, an integer whose bit I
;;; stands for the member I. The second counts only when the first is empty.
;;; Each schema object counts one to the depth, which %EVALUATE bounds by
;;; +EVALUATION-DEPTH-LIMIT+, whatever the schema and the instance are; elements
;;; and members are walked with %GATHER, which is a loop.

(defstruct (%place (:constructor %new-place
                       (schema pointer instance instance-pointer name? members depth)))
  "A schema object at POINTER and the value it looks at. NAME? is true when the
value is a member name; MEMBERS is a vector of the members of an object; DEPTH
is the number of evaluations this one is nested in, itself included."
  (schema nil :read-only t)
  (pointer "" :type string :read-only t)
  (instance :null :read-only t)
  (instance-pointer "" :type string :read-only t)
  (name? nil :read-only t)
  (members #() :type simple-vector :read-only t)
  (depth 1 :type fixnum :read-only t))

(defun %gather (count step)
  "STEP, a function of an index below COUNT answering violations and a mask,
called for each index in turn until there are +VIOLATION-LIMIT+ violations:
the violations in order, and the masks together."
  (nlet next ((index 0) (found '()) (size 0) (mask 0))
    (if (or (= index count) (= size +violation-limit+))
        (values (nreverse found) mask)
        (multiple-value-bind (more more-mask) (funcall step index)
          (let ((taken (subseq more 0 (min (length more) (- +violation-limit+ size)))))
            (next (1+ index)
                  (revappend taken found)
                  (+ size (length taken))
                  (logior mask more-mask)))))))

(defun %refusal (place keyword)
  "The answer of the one violation of KEYWORD at PLACE."
  (values (list (%make-violation (%place-instance-pointer place)
                                 (%pointer (%place-pointer place) keyword)
                                 keyword))
          0))

(defun %judgement (place keyword holds?)
  (if holds?
      (values '() 0)
      (%refusal place keyword)))

(defun %held (violations mask)
  "What an in-place keyword answers for a schema it applied: its annotations
count only when it held."
  (values violations (if (endp violations) mask 0)))

(defun %here (context place schema pointer)
  "Evaluates SCHEMA at POINTER against the value of PLACE."
  (%evaluate context schema pointer (%place-instance place) (%place-instance-pointer place)
             (%place-name? place) (1+ (%place-depth place))))

(defun %within (context place schema pointer position)
  "The violations of the member at POSITION of the object of PLACE against
SCHEMA at POINTER."
  (destructuring-bind (name . value) (svref (%place-members place) position)
    (values (%evaluate context schema pointer value
                       (%pointer (%place-instance-pointer place) name) nil
                       (1+ (%place-depth place))))))

(defun %follow (context place target keyword)
  "Evaluates the schema at TARGET, which KEYWORD of PLACE refers to, against
the value of PLACE. What it answers is kept for that value, so that no
reference is evaluated twice against one value, and a reference met while it is
being evaluated is a ring."
  (multiple-value-bind (schema found?) (%resolve (%context-document context) target)
    (unless found?
      (%schema-fault :missing-reference (%place-pointer place) keyword))
    (let* ((answers (%context-answers context))
           (key (list target (%place-instance-pointer place) (%place-name? place)))
           (known (gethash key answers)))
      (cond ((eq known :active)
             (%schema-fault :reference-loop (%place-pointer place) keyword))
            (known (%held (car known) (cdr known)))
            (t
             (setf (gethash key answers) :active)
             (multiple-value-bind (violations mask) (%here context place schema target)
               (setf (gethash key answers) (cons violations mask))
               (%held violations mask)))))))

(defun %json-compare (left right)
  "Below zero, zero or above zero: a total order on transport values in which
two are equal exactly when they are JSON-EQUAL?. It takes no hash of a value."
  (flet ((rank (value)
           (cond ((eq value :null) 0)
                 ((eq value :false) 1)
                 ((eq value :true) 2)
                 ((realp value) 3)
                 ((stringp value) 4)
                 ((json-array? value) 5)
                 (t 6)))
         (order (a b)
           (cond ((< a b) -1) ((> a b) 1) (t 0))))
    (let ((kind (rank left)))
      (cond ((/= kind (rank right)) (order kind (rank right)))
            ((= kind 3) (order left right))
            ((= kind 4) (cond ((string< left right) -1) ((string> left right) 1) (t 0)))
            ((= kind 5)
             (if (/= (length left) (length right))
                 (order (length left) (length right))
                 (nlet next ((index 0))
                   (if (= index (length left))
                       0
                       (let ((found (%json-compare (svref left index) (svref right index))))
                         (if (zerop found)
                             (next (1+ index))
                             found))))))
            ((= kind 6)
             (flet ((sorted (object)
                      (sort (json-object-members object) #'string< :key #'car)))
               (let ((a (sorted left))
                     (b (sorted right)))
                 (if (/= (length a) (length b))
                     (order (length a) (length b))
                     (nlet next ((a a) (b b))
                       (if (endp a)
                           0
                           (let* ((names (%json-compare (car (first a)) (car (first b))))
                                  (found (if (zerop names)
                                             (%json-compare (cdr (first a)) (cdr (first b)))
                                             names)))
                             (if (zerop found)
                                 (next (rest a) (rest b))
                                 found))))))))
            (t 0)))))

(defun %unique? (array)
  (let ((sorted (sort (copy-seq array) (lambda (a b) (minusp (%json-compare a b))))))
    (nlet next ((index 1))
      (cond ((>= index (length sorted)) t)
            ((zerop (%json-compare (svref sorted (1- index)) (svref sorted index))) nil)
            (t (next (1+ index)))))))

(defun %of-type? (instance name)
  (alexandria:eswitch (name :test #'string=)
    ("null" (eq instance :null))
    ("boolean" (and (member instance '(:true :false)) t))
    ("object" (json-object? instance))
    ("array" (json-array? instance))
    ("string" (stringp instance))
    ("number" (realp instance))
    ("integer" (integerp instance))))

(defun %matching-patterns (context schema name)
  "The members (PATTERN . SCHEMA) of patternProperties of SCHEMA whose pattern
matches NAME, in their order."
  (multiple-value-bind (patterns there?) (json-object-get schema "patternProperties")
    (if there?
        (remove-if-not (lambda (member) (funcall (%pattern context (car member)) name))
                       (json-object-members patterns))
        '())))

(defun %named? (schema keyword name)
  "True when the object under KEYWORD of SCHEMA has a member NAME."
  (multiple-value-bind (object there?) (json-object-get schema keyword)
    (and there? (nth-value 1 (json-object-get object name)))))

(defun %member-keyword (context place keyword value)
  "Evaluates a keyword that looks at the members of an object. An instance that
is no object has none, and holds."
  (let* ((schema (%place-schema place))
         (members (%place-members place))
         (pointer (%pointer (%place-pointer place) keyword))
         (count (length members)))
    (flet ((name (position) (car (svref members position)))
           (bit-of (position) (ash 1 position)))
      (cond
        ((string= keyword "properties")
         (%gather count
                  (lambda (position)
                    (multiple-value-bind (inner there?) (json-object-get value (name position))
                      (if there?
                          (values (%within context place inner (%pointer pointer (name position))
                                           position)
                                  (bit-of position))
                          (values '() 0))))))
        ((string= keyword "patternProperties")
         (%gather count
                  (lambda (position)
                    (let ((matching (%matching-patterns context schema (name position))))
                      (values (%gather (length matching)
                                       (let ((matching (coerce matching 'simple-vector)))
                                         (lambda (index)
                                           (destructuring-bind (pattern . inner)
                                               (svref matching index)
                                             (values (%within context place inner
                                                              (%pointer pointer pattern) position)
                                                     0)))))
                              (if matching (bit-of position) 0))))))
        ((string= keyword "additionalProperties")
         (%gather count
                  (lambda (position)
                    (if (or (%named? schema "properties" (name position))
                            (%matching-patterns context schema (name position)))
                        (values '() 0)
                        (values (%within context place value pointer position)
                                (bit-of position))))))
        ((string= keyword "propertyNames")
         (%gather count
                  (lambda (position)
                    (values (values (%evaluate context value pointer (name position)
                                               (%pointer (%place-instance-pointer place)
                                                       (name position))
                                               t (1+ (%place-depth place))))
                            0))))
        ((string= keyword "dependentSchemas")
         (%gather count
                  (lambda (position)
                    (multiple-value-bind (inner there?) (json-object-get value (name position))
                      (if there?
                          (multiple-value-bind (violations mask)
                              (%here context place inner (%pointer pointer (name position)))
                            (%held violations mask))
                          (values '() 0))))))))))

(defun %branches (context place keyword value)
  "Evaluates every branch of an anyOf or oneOf: the number that held, and what
they evaluated."
  (let ((pointer (%pointer (%place-pointer place) keyword)))
    (nlet next ((index 0) (held 0) (mask 0))
      (if (= index (length value))
          (values held mask)
          (multiple-value-bind (violations more)
              (%here context place (svref value index) (%element pointer index))
            (if (endp violations)
                (next (1+ index) (1+ held) (logior mask more))
                (next (1+ index) held mask)))))))

(defun %conditional (context place value)
  "if, with then and else."
  (let ((schema (%place-schema place))
        (pointer (%place-pointer place)))
    (multiple-value-bind (violations mask)
        (%here context place value (%pointer pointer "if"))
      (let ((taken (if (endp violations) "then" "else"))
            (own (if (endp violations) mask 0)))
        (multiple-value-bind (branch there?) (json-object-get schema taken)
          (if there?
              (multiple-value-bind (found more)
                  (%here context place branch (%pointer pointer taken))
                (values found (logior own (if (endp found) more 0))))
              (values '() own)))))))

(defun %keyword (context place keyword value)
  "Evaluates one keyword of the schema object of PLACE: violations and mask."
  (let ((instance (%place-instance place))
        (pointer (%pointer (%place-pointer place) keyword)))
    (flet ((judge (holds?) (%judgement place keyword holds?))
           (bound (test)
             (%judgement place keyword (or (not (realp instance)) (funcall test instance value))))
           (size (of? size test)
             (%judgement place keyword (or (not (funcall of? instance))
                                           (funcall test (funcall size instance) value)))))
      (alexandria:eswitch (keyword :test #'string=)
        ("type" (judge (if (stringp value)
                           (%of-type? instance value)
                           (some (lambda (name) (%of-type? instance name)) value))))
        ("enum" (judge (find instance value :test #'json-equal?)))
        ("const" (judge (json-equal? instance value)))
        ("minimum" (bound #'>=))
        ("maximum" (bound #'<=))
        ("exclusiveMinimum" (bound #'>))
        ("exclusiveMaximum" (bound #'<))
        ("minLength" (size #'stringp #'length #'>=))
        ("maxLength" (size #'stringp #'length #'<=))
        ("pattern" (judge (or (not (stringp instance))
                              (funcall (%pattern context value) instance))))
        ("format" (judge (or (not (stringp instance)) (format-holds? value instance))))
        ("items" (if (json-array? instance)
                     (%gather (length instance)
                              (lambda (index)
                                (values (values (%evaluate context value pointer
                                                           (svref instance index)
                                                           (%element (%place-instance-pointer place)
                                                                     index)
                                                           nil (1+ (%place-depth place))))
                                        0)))
                     (values '() 0)))
        ("minItems" (size #'json-array? #'length #'>=))
        ("maxItems" (size #'json-array? #'length #'<=))
        ("uniqueItems" (judge (or (not (eq value :true))
                                  (not (json-array? instance))
                                  (%unique? instance))))
        ("properties" (%member-keyword context place keyword value))
        ("patternProperties" (%member-keyword context place keyword value))
        ("additionalProperties" (%member-keyword context place keyword value))
        ("propertyNames" (%member-keyword context place keyword value))
        ("dependentSchemas" (%member-keyword context place keyword value))
        ("required" (if (json-object? instance)
                        (%gather (length value)
                                 (lambda (index)
                                   (if (nth-value 1 (json-object-get instance (svref value index)))
                                       (values '() 0)
                                       (values (list (%make-violation
                                                      (%place-instance-pointer place)
                                                      (%element pointer index)
                                                      keyword))
                                               0))))
                        (values '() 0)))
        ("minProperties" (size #'json-object? #'konbini.lib.json:json-object-count #'>=))
        ("maxProperties" (size #'json-object? #'konbini.lib.json:json-object-count #'<=))
        ("$ref" (%follow context place
                         (%ref-target context value (%place-pointer place)) keyword))
        ("$dynamicRef" (%follow context place
                                (%dynamic-target context value (%place-pointer place)) keyword))
        ("allOf" (%gather (length value)
                          (lambda (index)
                            (multiple-value-bind (violations mask)
                                (%here context place (svref value index) (%element pointer index))
                              (%held violations mask)))))
        ("anyOf" (multiple-value-bind (held mask) (%branches context place keyword value)
                   (if (plusp held)
                       (values '() mask)
                       (%refusal place keyword))))
        ("oneOf" (multiple-value-bind (held mask) (%branches context place keyword value)
                   (if (= held 1)
                       (values '() mask)
                       (%refusal place keyword))))
        ("not" (judge (not (endp (values (%here context place value pointer))))))
        ("if" (%conditional context place value))))))

(defparameter *evaluation-order*
  '("type" "enum" "const" "minimum" "maximum" "exclusiveMinimum" "exclusiveMaximum"
    "minLength" "maxLength" "pattern" "format"
    "items" "minItems" "maxItems" "uniqueItems"
    "properties" "patternProperties" "additionalProperties" "propertyNames" "required"
    "minProperties" "maxProperties" "dependentSchemas"
    "$ref" "$dynamicRef" "allOf" "anyOf" "oneOf" "not" "if")
  "The keywords that are evaluated, in VALIDATE's order. unevaluatedProperties
comes after them all.")

(defun %unevaluated (context place mask)
  "unevaluatedProperties, for the members MASK does not mark."
  (multiple-value-bind (value there?) (json-object-get (%place-schema place)
                                                       "unevaluatedProperties")
    (let ((pointer (%pointer (%place-pointer place) "unevaluatedProperties")))
      (if there?
          (%gather (length (%place-members place))
                   (lambda (position)
                     (if (logbitp position mask)
                         (values '() 0)
                         (values (%within context place value pointer position)
                                 (ash 1 position)))))
          (values '() 0)))))

(defun %evaluate (context schema pointer instance instance-pointer name? depth)
  "The violations of INSTANCE, at INSTANCE-POINTER, against SCHEMA, at POINTER,
and the members evaluated. DEPTH counts this evaluation and those around it."
  (cond
    ((eq schema :true) (values '() 0))
    ((eq schema :false)
     (values (list (%make-violation instance-pointer pointer "")) 0))
    ((not (json-object? schema)) (%schema-fault :not-a-schema pointer))
    (t
     (when (> depth (%context-depth-limit context))
       (%schema-fault :too-deep pointer))
     (%judge! context schema pointer)
     (let* ((place (%new-place schema pointer instance instance-pointer name?
                               (if (json-object? instance)
                                   (coerce (json-object-members instance) 'simple-vector)
                                   #())
                               depth))
            (present (coerce (remove-if-not (lambda (keyword)
                                              (nth-value 1 (json-object-get schema keyword)))
                                            *evaluation-order*)
                             'simple-vector)))
       (multiple-value-bind (found mask)
           (%gather (length present)
                    (lambda (index)
                      (let ((keyword (svref present index)))
                        (%keyword context place keyword
                                  (values (json-object-get schema keyword))))))
         (if (< (length found) +violation-limit+)
             (multiple-value-bind (more more-mask) (%unevaluated context place mask)
               (values (append found
                               (subseq more 0 (min (length more)
                                                   (- +violation-limit+ (length found)))))
                       (logior mask more-mask)))
             (values found mask)))))))

(defun check-schema (document pointer profile)
  "Judge the schema at POINTER in DOCUMENT, with every schema it reaches,
against PROFILE, and answer T; signal SCHEMA-INVALID at the first fault.
DOCUMENT is a transport value (KONBINI.LIB.JSON), POINTER a string holding a
JSON Pointer, PROFILE one of +SCHEMA-PROFILES+; anything else is a
TYPE-ERROR by CHECK-TYPE.

It reaches every subschema of the schema (in properties, items, allOf and
the like) and the target of every reference, each once: a document whose
references form a ring is walked in finite time.

The faults, by SCHEMA-INVALID-REASON, with the pointer of the schema at
fault and the keyword where one is to blame:

  :MISSING-REFERENCE  POINTER, or the target of a reference, is not in
                      DOCUMENT.
  :NOT-A-SCHEMA       a schema is neither :TRUE, :FALSE nor an object.
  :UNKNOWN-KEYWORD    a member whose name is not a keyword of PROFILE
                      (*OFFICIAL-KEYWORDS*, *FRAGMENT-KEYWORDS*).
  :BAD-KEYWORD-VALUE  a keyword's value has the wrong shape, as told under
                      VALIDATE: a type that is no type name, a required that
                      is no array of distinct strings, a negative or
                      fractional count, an empty allOf, enum or type array,
                      a bound that is no number, a properties that is no
                      object, and so on. Under :OFFICIAL also $id or $schema
                      anywhere but at the root of DOCUMENT, and a second
                      $dynamicAnchor of one name.
  :BAD-REFERENCE      a $ref that is no string, or is not `#` followed by a
                      JSON Pointer (so nothing outside DOCUMENT, no anchor
                      name, no percent-encoding); under :FRAGMENT one that
                      does not begin #/components/schemas/. A $dynamicRef
                      that is not `#` followed by the name of a
                      $dynamicAnchor in DOCUMENT.
  :REFERENCE-LOOP     a schema that reaches itself through keywords that
                      look at the same value ($ref, $dynamicRef, allOf,
                      anyOf, oneOf, not, if, then, else, dependentSchemas)
                      and nothing else: evaluating it would never end.
  :TOO-DEEP           a run of more than 32 in-place keywords one inside the
                      other at one value; the pointer is that of the schema
                      where the longest run starts, and there is no keyword.
                      Recursion through properties or items is not a ring,
                      and each step to a child value starts a new run.
  :BAD-PATTERN        a pattern, or a name in patternProperties, that
                      COMPILE-PATTERN refuses.
  :UNKNOWN-FORMAT     a format that FORMAT-ALLOWED? refuses under PROFILE."
  (check-type document (satisfies json-value?))
  (check-type pointer (satisfies %json-pointer?))
  (check-type profile (member :official :fragment))
  (%check-reached! (%make-context document profile pointer) pointer)
  t)

(defun validate (document pointer instance profile)
  "The violations of INSTANCE against the schema at POINTER in DOCUMENT, read
under PROFILE: a list of VIOLATIONs, empty when INSTANCE holds, of at most
+VIOLATION-LIMIT+, in the order they are met walking the schema's keywords
in the order given below and the instance from its start. INSTANCE and
DOCUMENT are transport values, POINTER a string, PROFILE one of
+SCHEMA-PROFILES+; anything else is a TYPE-ERROR by CHECK-TYPE.

A schema it has to evaluate that CHECK-SCHEMA would refuse signals the same
SCHEMA-INVALID; a schema it never reaches for this instance is not judged.
It ends for every schema and instance, and never with a hang or an exhausted
stack. A reference ring that CHECK-SCHEMA calls :REFERENCE-LOOP is that
condition here too. Evaluations of schema objects nested more than
+EVALUATION-DEPTH-LIMIT+ deep are SCHEMA-INVALID with reason :TOO-DEEP,
whatever nests them: a ring too long to close within that depth is this one.
A schema CHECK-SCHEMA accepts, which has no run of more than 32 in-place
keywords one inside the other at one value, never reaches it.

:TRUE holds for everything; :FALSE for nothing (its violation's keyword is
the empty string and its schema pointer the schema's own). In an object
schema every keyword that is present must hold. A keyword that does not
apply to the kind of value at hand holds (minLength on a number).

Kinds and numbers
  type       a type name or a non-empty array of distinct type names: null,
             boolean, object, array, string, number, integer. `integer`
             holds for a number that was written as an integer and for no
             other: 1, -3 and 0 hold; 1.0, 1e2 and -0 do not, since the
             parser reads them as doubles (owner's decision, 2026-12-27;
             ADR 0003, \"Numbers and booleans\"). `number` holds for both.
  enum       a non-empty array; holds when INSTANCE is JSON-EQUAL? to an
             element. const: holds when JSON-EQUAL? to its value. (So the
             number 1.0 is equal to the const 1; `type` is what tells them
             apart.)
  minimum, maximum, exclusiveMinimum, exclusiveMaximum
             numbers; compared exactly, a double by its rational value.

Strings
  minLength, maxLength   integers of zero or more, counted in characters
             (code points).
  pattern    COMPILE-PATTERN's matcher finds a match.
  format     FORMAT-HOLDS?; a value that is no string holds. date-time is the
             form the wire WRITES; ADR 0003 lets a request carry a numeric
             offset, which this refuses, so a caller must not judge request
             timestamps by it.

Arrays
  items      a schema every element holds to.
  minItems, maxItems     integers of zero or more.
  uniqueItems            :TRUE or :FALSE; under :TRUE no two elements are
             JSON-EQUAL?.

Objects
  properties             an object of schemas, by member name.
  patternProperties      an object of schemas, by pattern: each member whose
             name the pattern matches holds to the schema.
  additionalProperties   a schema for each member that neither properties
             nor patternProperties of the same schema object names.
  propertyNames          a schema every member NAME holds to, as a string.
  required               an array of distinct strings, each a member name
             that must be present. One violation for each that is missing,
             whose schema pointer is that of the name in the array.
  minProperties, maxProperties   integers of zero or more.
  dependentSchemas       an object of schemas, by member name: when the
             member is present the whole object holds to the schema.
  unevaluatedProperties  a schema for each member that no keyword evaluated:
             not properties, patternProperties or additionalProperties of
             this schema object, and none of those, nor
             unevaluatedProperties, in a schema that an in-place keyword of
             this object applied AND that held. The in-place keywords are
             $ref, $dynamicRef, allOf, anyOf (every branch that holds),
             oneOf (the branch that holds), if (when it holds), then and
             else (the one taken) and dependentSchemas (those applied);
             `not` evaluates nothing. This is JSON Schema 2020-12's rule and
             it is evaluated last.

In place
  $ref       the schema at the pointer after `#`, in DOCUMENT.
  $dynamicRef   `#` and a name: the schema in DOCUMENT that holds
             $dynamicAnchor with that name. DOCUMENT is one schema resource,
             so this is all the dynamic scope there is.
  allOf      a non-empty array of schemas, all of which hold.
  anyOf      a non-empty array of schemas, one or more of which hold.
  oneOf      a non-empty array of schemas, exactly one of which holds.
  not        a schema that does not hold.
  if, then, else   when the `if` schema holds, `then` must (if present);
             when it does not, `else` must (if present). Without `if` the
             other two are notes.
  For anyOf, oneOf and not the violation is one, at that keyword: what the
  branches said is not reported. For allOf, $ref, $dynamicRef, then, else
  and dependentSchemas the violations are those of the schema applied.

Notes, which hold for everything
  $comment, $defs, $id, $schema, $dynamicAnchor, default, description,
  title, example, examples, deprecated, readOnly, writeOnly, discriminator,
  externalDocs and, under :FRAGMENT, any member named x-...; their values
  are not looked into, except that the schemas under $defs are judged by
  CHECK-SCHEMA.

A $dynamicAnchor that is no string names nothing. A minLength above a
maxLength, and the like, are not faults of the schema: no string holds to both."
  (check-type document (satisfies json-value?))
  (check-type pointer (satisfies %json-pointer?))
  (check-type instance (satisfies json-value?))
  (check-type profile (member :official :fragment))
  (multiple-value-bind (schema found?) (%resolve document pointer)
    (unless found?
      (%schema-fault :missing-reference pointer))
    (values (%evaluate (%make-context document profile pointer)
                       schema pointer instance "" nil 1))))
