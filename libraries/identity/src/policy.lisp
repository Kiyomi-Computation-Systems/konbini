(in-package #:konbini.lib.identity)

;;;; Policies: values that ALLOWS? judges against a request context. A
;;;; policy holds no context. The functions inside one are called by
;;;; ALLOWS? only, after it has checked the context.

(defstruct (policy
            (:constructor %make-policy (%form %test))
            (:copier nil)
            (:predicate nil)
            (:conc-name %policy-))
  "A policy: the form that describes it and the function that judges a
context. Neither is handed out as it is."
  (%form nil :type list :read-only t)
  (%test nil :type function :read-only t))

(defun %copy-form (form)
  "A fresh copy of FORM: lists are rebuilt and strings copied; keywords stay."
  (etypecase form
    (list (mapcar #'%copy-form form))
    (string (replace (make-string (length form)) form))
    (symbol form)))

(defun %print-form (form stream)
  "Write FORM to STREAM, hiding the identifier of a :SUBJECT form."
  (cond ((atom form) (prin1 form stream))
        ((eq (first form) :subject) (write-string "(:SUBJECT ...)" stream))
        (t (write-char #\( stream)
           (mapl (lambda (tail)
                   (%print-form (first tail) stream)
                   (when (rest tail) (write-char #\Space stream)))
                 form)
           (write-char #\) stream))))

(defmethod print-object ((policy policy) stream)
  "Print the form of POLICY, without any subject identifier."
  (print-unreadable-object (policy stream)
    (write-string "POLICY " stream)
    (%print-form (%policy-%form policy) stream)))

(defun %combination (head policies)
  "A policy of HEAD, :ALL-OF or :ANY-OF, over POLICIES, each already checked."
  (%make-policy
   (cons head (mapcar #'%policy-%form policies))
   (let ((tests (mapcar #'%policy-%test policies)))
     (if (eq head :all-of)
         (lambda (context) (every (lambda (test) (funcall test context)) tests))
         (lambda (context) (some (lambda (test) (funcall test context)) tests))))))

(defun policy? (value)
  "True when VALUE is a policy made by one of the functions below. It never
signals."
  (typep value 'policy))

(defun policy-form (policy)
  "What POLICY requires, as fresh data a caller may print or compare with
EQUAL:

  (requires-authentication)        (:authentication)
  (requires-permission :admin)     (:permission :admin)
  (requires-session-principal)     (:session-principal)
  (requires-subject ID)            (:subject ID)
  (all-of A B)                     (:all-of FORM-OF-A FORM-OF-B)
  (any-of A B)                     (:any-of FORM-OF-A FORM-OF-B)

The forms of ALL-OF and ANY-OF keep the order of their arguments and are
not flattened. POLICY that is no policy is a TYPE-ERROR (by CHECK-TYPE)."
  (check-type policy policy)
  (%copy-form (%policy-%form policy)))

(defconstant +form-depth-limit+ 8
  "The deepest nesting of forms that FORM-POLICY reads: it bounds the work on a
form that holds itself.")

(defun %read-form (form depth)
  "The policy of FORM, whose forms nest at most DEPTH deep, or NIL."
  (if (or (zerop depth) (null form) (not (proper-list-p form)))
      nil
      (let ((arguments (rest form)))
        (flet ((of-one (valid? maker)
                 (and arguments
                      (endp (rest arguments))
                      (funcall valid? (first arguments))
                      (funcall maker (first arguments))))
               (of-parts (head)
                 (let ((parts (mapcar (lambda (part) (%read-form part (1- depth))) arguments)))
                   (and parts (every #'identity parts) (%combination head parts)))))
          (case (first form)
            (:authentication (and (endp arguments) (requires-authentication)))
            (:session-principal (and (endp arguments) (requires-session-principal)))
            (:permission (of-one #'permission? #'requires-permission))
            (:subject (of-one #'uuidv7? #'requires-subject))
            ((:all-of :any-of) (of-parts (first form)))
            (t nil))))))

(defun form-policy (form)
  "The policy that FORM describes, the inverse of POLICY-FORM, or NIL when FORM
is no such form: so a policy can be written as plain data, with no symbol of
this package. NIL is also the answer for forms that nest more than
+FORM-DEPTH-LIMIT+ deep. FORM may be any value, a circular list included; it is
copied, and no condition is signalled."
  (%read-form form +form-depth-limit+))

(defun allows? (policy context)
  "T when POLICY allows CONTEXT, otherwise NIL; never any other value.
POLICY that is no policy, or CONTEXT that is no request context, is a
TYPE-ERROR (by CHECK-TYPE): so NIL in the place of a context is an error
and is never read as \"allowed\" or as \"anonymous\"."
  (check-type policy policy)
  (check-type context (satisfies request-context?))
  (and (funcall (%policy-%test policy) context) t))

(defun requires-authentication ()
  "A policy that allows every request context. It is the policy of an
operation any authenticated subject may call; the operation itself must
then confine what it does to the state the subject owns."
  (%make-policy (list :authentication) (lambda (context) (declare (ignore context)) t)))

(defun requires-permission (permission)
  "A policy that allows a context exactly when it holds PERMISSION. A
context with no permissions is refused. PERMISSION that is not one of
+PERMISSIONS+ is a TYPE-ERROR (by CHECK-TYPE)."
  (check-type permission (satisfies permission?))
  (%make-policy (list :permission permission)
                (lambda (context)
                  (and (member permission (%context-%permissions context) :test #'eq) t))))

(defun requires-session-principal ()
  "A policy that allows a context exactly when its principal kind is
:SESSION, whatever its permissions (ADR 0004, \"Decision\": \"Some
operations require a session principal and refuse an API-token principal
whatever its permissions\")."
  (%make-policy (list :session-principal)
                (lambda (context) (eq (%context-%principal-kind context) :session))))

(defun requires-subject (subject-id)
  "A policy that allows a context exactly when its subject identifier is
STRING= to SUBJECT-ID, a canonical UUIDv7 string: the owner of some state
and nobody else. SUBJECT-ID that is no canonical UUIDv7 string is a
TYPE-ERROR (by CHECK-TYPE), and its report prints the whole string: a
caller that takes SUBJECT-ID from a request, a path segment for one, checks
it with KONBINI.LIB.UUIDV7:UUIDV7? first and answers the client itself.
SUBJECT-ID is copied: changing the caller's string afterwards does not
change the policy."
  (check-type subject-id (satisfies uuidv7?))
  (let ((owner (replace (make-string (length subject-id)) subject-id)))
    (%make-policy (list :subject owner)
                  (lambda (context)
                    (string= owner (%context-%subject-id context))))))

(defun all-of (policy &rest more-policies)
  "A policy that allows a context exactly when POLICY and every one of
MORE-POLICIES allow it. At least one policy is required by the lambda
list, so there is no ALL-OF of nothing that would allow everyone. An
argument that is no policy is a TYPE-ERROR (by CHECK-TYPE)."
  (check-type policy policy)
  (dolist (more more-policies)
    (check-type more policy))
  (%combination :all-of (cons policy more-policies)))

(defun any-of (policy &rest more-policies)
  "A policy that allows a context exactly when POLICY or at least one of
MORE-POLICIES allows it. \"Its owner, or an administrator\" is
\(any-of (requires-subject owner) (requires-permission :admin)). An
argument that is no policy is a TYPE-ERROR (by CHECK-TYPE)."
  (check-type policy policy)
  (dolist (more more-policies)
    (check-type more policy))
  (%combination :any-of (cons policy more-policies)))
