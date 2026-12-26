(in-package #:konbini.lib.json)

;;;; JSON Merge Patch (RFC 7396; ADR 0003, "Merge Patch") and the equality of
;;;; two transport values. Both recurse over the containers, which
;;;; +JSON-MAX-DEPTH+ bounds: every argument is checked first. The depth bounds
;;;; the stack, not the cost on values that share parts, which can have far
;;;; more paths than parts; a parsed JSON text never shares parts.
;;;;
;;;; What a resource allows, unknown or immutable members and whether a null
;;;; may clear a field, is the operation's validation, not this.

(defun %merged (target patch)
  "RFC 7396's MergePatch of PATCH onto TARGET, both checked."
  (if (not (json-object? patch))
      patch
      (let* ((object (if (json-object? target) target (%object-from-members '())))
             (kept (mapcan (lambda (member)
                             (multiple-value-bind (change changed?)
                                 (json-object-get patch (car member))
                               (cond ((not changed?) (list (cons (car member) (cdr member))))
                                     ((eq change :null) '())
                                     (t (list (cons (car member) (%merged (cdr member) change)))))))
                           (%json-object-members object)))
             (added (mapcan (lambda (member)
                              (if (or (eq (cdr member) :null)
                                      (nth-value 1 (json-object-get object (car member))))
                                  '()
                                  (list (cons (car member) (%merged :null (cdr member))))))
                            (%json-object-members patch))))
        (%object-from-members (nconc kept added)))))

(defun merge-patch (target patch)
  "A transport value that is TARGET with the merge patch PATCH applied (RFC
7396): a member of PATCH that is :NULL removes the member; an object is
merged into the member of its name, or into the empty object when that member
is missing or no object, its nulls then removing nothing; any other value, an
array included, replaces the member whole. A member of TARGET keeps its
place; a new one follows, in PATCH's order. A TARGET that is no object is
taken as the empty one. Neither argument is changed; the answer may share
parts with them.

PATCH is a JSON-OBJECT: ADR 0003 allows no other patch. TARGET is any
transport value. Both are within +JSON-MAX-DEPTH+, so the answer is too.
Anything else is a TYPE-ERROR, whose report prints it: never show or log
it."
  (check-type patch (and json-object (satisfies json-value?)))
  (check-type target (satisfies json-value?))
  (%merged target patch))

(defun %equal (left right)
  (or (eq left right)
      (%same left right)))

(defun %same (left right)
  (typecase left
    (json-object
     (and (json-object? right)
          (= (%json-object-count left) (%json-object-count right))
          (every (lambda (member)
                   (multiple-value-bind (other there?) (json-object-get right (car member))
                     (and there? (%equal (cdr member) other))))
                 (%json-object-members left))))
    (simple-vector
     (and (simple-vector-p right)
          (= (length left) (length right))
          (every #'%equal left right)))
    (string (and (stringp right) (string= left right)))
    (number (and (numberp right) (= left right)))
    (t nil)))

(defun json-equal? (left right)
  "True when the transport values LEFT and RIGHT are the same JSON value:
objects with the same names and equal values in any order, arrays equal
element by element, strings of the same characters, numbers that are
numerically equal (1 and 1.0 are), and the same one of :TRUE, :FALSE and
:NULL. Anything that is no transport value is a TYPE-ERROR, whose report
prints it: never show or log it."
  (check-type left (satisfies json-value?))
  (check-type right (satisfies json-value?))
  (%equal left right))

(defun merge-patch-changes? (target patch)
  "True when MERGE-PATCH of TARGET and PATCH is not JSON-EQUAL? to TARGET. The
arguments are as MERGE-PATCH takes them."
  (not (%equal target (merge-patch target patch))))
