(in-package #:konbini.lib.http)

;;;; The refusal of unknown members of a request body (ADR 0003, "Null and
;;;; omission": "Request schemas reject unknown members"). Pure.
;;;;
;;;; This library knows no schema (konbini.lib.openapi depends on it), so the
;;;; service describes the members its operation takes. A description is a list
;;;; whose entries are each
;;;;
;;;;   NAME             a string: a member whose value is not looked into;
;;;;   (NAME . ENTRIES) a member described further by ENTRIES, a description:
;;;;                    its value when that is an object, or each object that
;;;;                    is an element of it when it is an array.

(defconstant +unknown-member-issue-limit+ 16
  "The most issues for unknown members that one body is given, so that a body of
many is not answered with a Problem of its size. No record sets the number; it
is that of unknown query names.")

(defconstant +unknown-member-name-limit+ 128
  "The most characters of an unknown member's name that an issue's pointer holds. A
limit on the count of issues is none on their size when a name has no limit.")

(defun %member-description? (value)
  "True when VALUE is a description of members (see the head of this file)."
  (and (%proper-list? value)
       (every (lambda (entry)
                (or (stringp entry)
                    (and (consp entry)
                         (stringp (car entry))
                         (%member-description? (cdr entry)))))
              value)))

(defun %pointer-to (pointer name)
  "POINTER with a reference token for NAME, a string or an index (RFC 6901)."
  (with-output-to-string (out)
    (write-string pointer out)
    (write-char #\/ out)
    (map nil (lambda (char)
               (case char
                 (#\~ (write-string "~0" out))
                 (#\/ (write-string "~1" out))
                 (t (write-char char out))))
         (if (integerp name) (format nil "~D" name) name))))

(defun %unknown-pointers (value entries pointer)
  "The JSON Pointers of the members of VALUE, at POINTER, that ENTRIES do not
describe, in the order of VALUE, depth first; for one whose name is over the
limit, POINTER. The recursion is as deep as ENTRIES."
  (cond ((json-object? value)
         (alexandria:mappend
          (lambda (member)
            (destructuring-bind (name . item) member
              (let* ((entry (find name entries
                                  :key (lambda (entry) (if (consp entry) (car entry) entry))
                                  :test #'string=))
                     (here (if (and (null entry)
                                    (> (length name) +unknown-member-name-limit+))
                               pointer
                               (%pointer-to pointer name))))
                (cond ((null entry) (list here))
                      ((stringp entry) '())
                      ((json-array? item)
                       (alexandria:mappend
                        (lambda (index)
                          (let ((element (svref item index)))
                            (if (json-object? element)
                                (%unknown-pointers element (cdr entry) (%pointer-to here index))
                                '())))
                        (alexandria:iota (length item))))
                      (t (%unknown-pointers item (cdr entry) here))))))
          (json-object-members value)))
        (t '())))

(defun unknown-member-issues (body allowed
                              &key (detail "The operation takes no member of this name."))
  "The validation issues of the members of BODY, a transport value, that
ALLOWED, a description of members, does not name: a :BODY issue
\"unknown_member\" for each, with its JSON Pointer and DETAIL, in the order of
the body, depth first; the first 16 of them. Names are compared as they are. An
unknown member is one issue, whatever it holds. One whose name is over 128
characters is an issue too, whose pointer is that of the object that holds it: no
part of the name is in it, so that no body makes a Problem of its own size.

ALLOWED is a list whose entries are each a member's name, a string, or a list of
a name and the entries of the members inside it, for a member that is an object
or an array of objects: (\"name\" (\"place\" \"city\" (\"at\" \"lat\" \"lon\"))).

A BODY that is no object has none, and a known member of another type than its
description's has none, null among them: a wrong type is the validator's to
refuse. The objects directly inside a described array are looked at, and those of
an array inside that array are not.
MAKE-BODY-VALIDATOR is the usual way to call this. Signals a TYPE-ERROR for an
ALLOWED that is no description. DETAIL holds no text of the request."
  (check-type allowed (satisfies %member-description?))
  (let ((pointers (%unknown-pointers body allowed "")))
    (mapcar (lambda (pointer)
              (make-validation-issue :body "unknown_member" detail :pointer pointer))
            (subseq pointers 0 (min +unknown-member-issue-limit+ (length pointers))))))

(defun make-body-validator (allowed validate
                            &key (detail "The operation takes no member of this name."))
  "A VALIDATE function for MAKE-OPERATION-STAGES, for an operation whose body is
an object with the members ALLOWED describes and no other. Every operation with a
body makes its VALIDATE with this, so that none forgets to refuse a member it
does not know. ALLOWED and DETAIL are as UNKNOWN-MEMBER-ISSUES takes them.

VALIDATE, a function of the request context, the request and the parsed body,
answers by the stage protocol and looks only at the members it knows; it is
called with an object and never with another body. It is given the whole body, the
unknown members too, and is called whether there are any or not: when there are,
its :PASS is overridden. What a described member holds is its to refuse, null where
an object is described among it. The function made answers

- a refusal validation_error with the issue not_an_object for a body that is no
  object;
- what VALIDATE answers, when no member is unknown;
- else a refusal validation_error with the issues of UNKNOWN-MEMBER-ISSUES, then
  those of VALIDATE's own validation_error, so that one answer tells a client
  all that is wrong. A refusal of another code is VALIDATE's and stands alone.

Signals a TYPE-ERROR when ALLOWED is no description, VALIDATE no function or DETAIL
no string, and PROBLEM-INVALID for a DETAIL an issue cannot have, all when the
validator is made and not at the first body it refuses."
  (check-type allowed (satisfies %member-description?))
  (check-type validate function)
  ;; made only for its checks of DETAIL
  (make-validation-issue :body "unknown_member" detail :pointer "")
  (lambda (context request body)
    (if (not (json-object? body))
        (values :refuse
                (make-refusal "validation_error"
                              :issues (list (make-validation-issue
                                             :body "not_an_object" "Must be a JSON object."
                                             :pointer ""))))
        (let ((unknown (unknown-member-issues body allowed :detail detail)))
          (multiple-value-bind (kind value) (funcall validate context request body)
            (flet ((refuse (issues)
                     (values :refuse
                             (make-refusal "validation_error" :issues (append unknown issues)))))
              (cond ((endp unknown) (values kind value))
                    ((eq kind :pass) (refuse '()))
                    ((and (eq kind :refuse)
                          (refusal? value)
                          (string= "validation_error" (refusal-code value)))
                     (refuse (refusal-issues value)))
                    ;; a refusal of another code, or an answer outside the protocol
                    (t (values kind value)))))))))
