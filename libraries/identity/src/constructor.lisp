(in-package #:konbini.lib.identity.constructor)

(defun %permissions? (value)
  "True when VALUE is a proper, finite list of permissions of the vocabulary.
It never signals."
  (labels ((walk (slow fast)
             (cond ((null fast) t)
                   ((atom fast) nil)
                   ((not (konbini.lib.identity:permission? (car fast))) nil)
                   ((null (cdr fast)) t)
                   ((atom (cdr fast)) nil)
                   ((not (konbini.lib.identity:permission? (cadr fast))) nil)
                   (t (let ((next (cddr fast))
                            (slow (cdr slow)))
                        (and (not (and (consp next) (eq next slow)))
                             (walk slow next)))))))
    (walk value value)))

(defun make-request-context (&key subject-id principal-kind permissions request-id)
  "A request context of its four parts. There is no default subject, kind
or request identifier: leaving one out is a TYPE-ERROR.

  SUBJECT-ID      a canonical UUIDv7 string (KONBINI.LIB.UUIDV7:UUIDV7?).
  PRINCIPAL-KIND  :SESSION or :API-TOKEN.
  PERMISSIONS     a proper list of permissions of the vocabulary
                  KONBINI.LIB.IDENTITY:+PERMISSIONS+, in any order;
                  duplicates are dropped. NIL, the default, is no
                  permission.
  REQUEST-ID      a canonical UUIDv7 string.

An argument that is not as described is a TYPE-ERROR (by CHECK-TYPE),
including a PERMISSIONS that is not a proper list or that holds a value
outside the vocabulary. The context keeps copies: changing a string or the
list given here afterwards does not change it."
  (check-type subject-id (satisfies konbini.lib.uuidv7:uuidv7?))
  (check-type principal-kind (satisfies konbini.lib.identity:principal-kind?))
  (check-type permissions (satisfies %permissions?))
  (check-type request-id (satisfies konbini.lib.uuidv7:uuidv7?))
  (konbini.lib.identity::%make-request-context subject-id principal-kind permissions request-id))
