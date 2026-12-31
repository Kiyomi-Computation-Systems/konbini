(in-package #:konbini.service.koseki.http)

;;;; The merge patch of an account (ADR 0003, "Merge Patch"; ADR 0014). Pure.

(defconstant +permission-issue-limit+ 16
  "The most issues that the elements of one array of permissions are given, as the library limits
those for unknown members, so that no body is answered with a Problem of its size.")

;;; A reader takes the value a client sent for a member and answers two values: what the member
;;; stands for, and the list of its issues, empty when it is taken.

(defun %body-issue (code detail &rest tokens)
  "The issue CODE at the pointer that TOKENS, names and indexes, make."
  (make-validation-issue :body code detail :pointer (format nil "~{/~A~}" tokens)))

(defun %read-name (member value normalize code detail)
  "The reading of VALUE as the name MEMBER. NORMALIZE answers NIL for a text that is none, which is
the issue CODE."
  (if (stringp value)
      (let ((name (values (funcall normalize value))))
        (values name (and (null name) (list (%body-issue code detail member)))))
      (values nil (list (%body-issue "not_a_string" "Must be a string." member)))))

(defun %permission-issue (values index)
  "The issue of the element INDEX of VALUES, a vector, or NIL."
  (let ((value (svref values index)))
    (cond ((not (and (stringp value) (rassoc value +stored-permissions+ :test #'string=)))
           (%body-issue "unknown_permission" "Must be the name of a permission."
                        "permissions" index))
          ;; the search is short: the walk ends at the limit, and what it passed is known or an issue
          ((/= index (position value values :test #'equal))
           (%body-issue "repeated_permission" "A permission may be named once."
                        "permissions" index)))))

(defun %read-permissions (value)
  "The reading of VALUE as the permissions of an account."
  (if (json-array? value)
      (let ((issues (serapeum:nlet next ((index 0) (count 0) (issues '()))
                      (if (or (= index (length value)) (= count +permission-issue-limit+))
                          (nreverse issues)
                          (let ((issue (%permission-issue value index)))
                            (if issue
                                (next (1+ index) (1+ count) (cons issue issues))
                                (next (1+ index) count issues)))))))
        (values (and (endp issues)
                     (mapcar #'car (remove-if-not (lambda (word) (find word value :test #'equal))
                                                  +stored-permissions+ :key #'cdr)))
                issues))
      (values nil (list (%body-issue "not_an_array" "Must be an array of permissions."
                                     "permissions")))))

(defun %read-login-name (value)
  (%read-name "login_name" value #'normalized-login-name "invalid_login_name"
              "Must be a login name."))

(defun %read-display-name (value)
  (%read-name "display_name" value #'normalized-display-name "invalid_display_name"
              "Must be a display name."))

(alexandria:define-constant +account-members+
    '(("login_name" :login-name %read-login-name)
      ("display_name" :display-name %read-display-name)
      ("permissions" :permissions %read-permissions))
  :test #'equal
  :documentation "Each member of a patch, the change it makes and its reader.")

(defun %account-members? (value)
  "True when VALUE is a list of names of +ACCOUNT-MEMBERS+."
  (and (listp value) (subsetp value (mapcar #'first +account-members+) :test #'equal)))

(defun account-changes-validator (allowed)
  "The :VALIDATE of a PATCH of an account that may name the members ALLOWED, some of \"login_name\",
\"display_name\" and \"permissions\": a function of the context, the request and the parsed body, by
the stage protocol, made with MAKE-BODY-VALIDATOR, so that a member outside ALLOWED is
unknown_member and a body that is no object not_an_object.

:PASS has the CHANGES that REPLACE-ACCOUNT! takes, a property list of the members that were sent:
the names normalized (NORMALIZED-LOGIN-NAME, NORMALIZED-DISPLAY-NAME), the permissions as keywords,
in the order of +STORED-PERMISSIONS+. {} is '() and passes.

Else validation_error with an issue for each fault, at the member's pointer and with no value in it:

  login_name    null or no string: not_a_string; a text that is no login name: invalid_login_name
  display_name  null or no string: not_a_string (a display name is never null and cannot be
                removed); a text that is no display name: invalid_display_name
  permissions   null or no array: not_an_array; an element that is not exactly the text of a known
                permission: unknown_permission, at \"/permissions/INDEX\"; one named twice:
                repeated_permission there. So \"admin\" and [[\"admin\"]] are refused"
  (%require-unprinted allowed '(satisfies %account-members?))
  (let ((members (remove-if-not (lambda (name) (member name allowed :test #'string=))
                                +account-members+ :key #'first)))
    (make-body-validator
     allowed
     (lambda (context request body)
       (declare (ignore context request))
       (let* ((readings (alexandria:mappend
                         (lambda (member)
                           (destructuring-bind (name change reader) member
                             (multiple-value-bind (sent present?) (json-object-get body name)
                               (when present?
                                 (multiple-value-bind (value issues) (funcall reader sent)
                                   (list (list change value issues)))))))
                         members))
              (issues (alexandria:mappend #'third readings)))
         (if issues
             (values :refuse (make-refusal "validation_error" :issues issues))
             (values :pass (alexandria:mappend (lambda (reading) (subseq reading 0 2))
                                               readings))))))))
