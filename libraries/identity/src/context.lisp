(in-package #:konbini.lib.identity)

;;;; The request context value.

(define-constant +principal-kinds+ '(:session :api-token)
  :test #'equal
  :documentation "The principal kinds (ADR 0004, \"Decision\"): a browser
session and an API token.")

(define-constant +permissions+ '(:admin)
  :test #'equal
  :documentation "The permission vocabulary (ADR 0004, \"Decision\": \"The
initial permission vocabulary contains admin\"). A new permission needs a
decision record.")

(defun principal-kind? (value)
  "True when VALUE is one of +PRINCIPAL-KINDS+. It never signals."
  (and (member value +principal-kinds+ :test #'eq) t))

(defun permission? (value)
  "True when VALUE is one of +PERMISSIONS+. It never signals."
  (and (member value +permissions+ :test #'eq) t))

(defstruct (request-context
            (:constructor %allocate-request-context (%subject-id %principal-kind
                                                     %permissions %request-id))
            (:copier nil)
            (:predicate nil)
            (:conc-name %context-))
  "Who a request acts for. The slots are read-only and never handed out:
the exported readers return copies."
  (%subject-id nil :type simple-string :read-only t)
  (%principal-kind nil :type symbol :read-only t)
  (%permissions nil :type list :read-only t)
  (%request-id nil :type simple-string :read-only t))

(defun %fresh-string (text)
  "A fresh simple string with the characters of TEXT."
  (replace (make-string (length text)) text))

(defun %make-request-context (subject-id principal-kind permissions request-id)
  "A request context of arguments already validated by the caller: strings
canonical UUIDv7, PRINCIPAL-KIND in +PRINCIPAL-KINDS+, PERMISSIONS a proper
list of +PERMISSIONS+. The context keeps copies of the strings and a list
of its own, with the permissions in the order of +PERMISSIONS+ and without
duplicates."
  (%allocate-request-context
   (%fresh-string subject-id)
   principal-kind
   (mapcan (lambda (permission)
             (when (member permission permissions :test #'eq) (list permission)))
           +permissions+)
   (%fresh-string request-id)))

(defmethod print-object ((context request-context) stream)
  "Print the principal kind and the permissions, never an identifier."
  (print-unreadable-object (context stream)
    (format stream "REQUEST-CONTEXT ~S ~S" (%context-%principal-kind context)
            (%context-%permissions context))))

(defun request-context? (value)
  "True when VALUE is a request context: a value of exactly that type, so a
structure that only includes it is none. It never signals."
  (eq (type-of value) 'request-context))

(defun context-subject-id (context)
  "The subject identifier of CONTEXT, a canonical UUIDv7 string. CONTEXT
that is no request context is a TYPE-ERROR (by CHECK-TYPE), here and in
every reader below. The string is fresh on each call, so changing it does
not change CONTEXT."
  (check-type context (satisfies request-context?))
  (%fresh-string (%context-%subject-id context)))

(defun context-principal-kind (context)
  "The principal kind of CONTEXT: :SESSION or :API-TOKEN."
  (check-type context (satisfies request-context?))
  (%context-%principal-kind context))

(defun context-permissions (context)
  "The permissions of CONTEXT as a fresh list with no duplicate, in the
order of +PERMISSIONS+; NIL when it has none. Changing the list does not
change CONTEXT."
  (check-type context (satisfies request-context?))
  (copy-list (%context-%permissions context)))

(defun context-request-id (context)
  "The request identifier of CONTEXT, a canonical UUIDv7 string, fresh on
each call."
  (check-type context (satisfies request-context?))
  (%fresh-string (%context-%request-id context)))

(defun context-has-permission? (context permission)
  "True when CONTEXT holds PERMISSION. CONTEXT that is no request context,
or PERMISSION that is not one of +PERMISSIONS+, is a TYPE-ERROR (by
CHECK-TYPE): asking for a permission outside the vocabulary is a mistake
in the caller, not a refusal."
  (check-type context (satisfies request-context?))
  (check-type permission (satisfies permission?))
  (and (member permission (%context-%permissions context) :test #'eq) t))
