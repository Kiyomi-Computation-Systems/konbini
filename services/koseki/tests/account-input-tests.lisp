(in-package #:konbini.service.koseki.tests)

;;;; The merge patch of an account. The helpers are prefixed INPUT-.

(defun input-judged (allowed text)
  "What ACCOUNT-CHANGES-VALIDATOR of ALLOWED makes of the body TEXT: the changes, or (:REFUSE CODE
(ISSUE-CODE POINTER)...)."
  (multiple-value-bind (outcome value)
      (funcall (account-changes-validator allowed) nil nil (parse-json (utf-8 text)))
    (if (eq :pass outcome)
        value
        (list* outcome (konbini.lib.http:refusal-code value)
               (mapcar (lambda (issue)
                         (list (konbini.lib.http:issue-code issue)
                               (konbini.lib.http:issue-pointer issue)))
                       (konbini.lib.http:refusal-issues value))))))

(define-test an-owner-changes-the-display-name-and-nothing-else
  ;; ADR 0014, "PATCH /me"; KAC-03, "an owner may change only display_name".
  ;; WATCH IT FAIL: the members of the administration's patch allowed here; null taken for a removal
  (flet ((judged (text) (input-judged '("display_name") text)))
    (is equal '(:display-name "Hana S.") (judged "{\"display_name\":\"Hana S.\"}"))
    (is equal '() (judged "{}"))
    (is equal '(:refuse "validation_error" ("not_a_string" "/display_name"))
        (judged "{\"display_name\":null}"))
    (dolist (name '("login_name" "permissions" "state" "id"))
      (is equal (list :refuse "validation_error"
                      (list "unknown_member" (concatenate 'string "/" name)))
          (judged (format nil "{\"~A\":\"x\"}" name))))))

(defparameter *input-members* '("login_name" "display_name" "permissions")
  "What an administrator may change.")

(defun input-refused (&rest issues)
  "What INPUT-JUDGED answers for ISSUES, each (CODE POINTER)."
  (list* :refuse "validation_error" issues))

(define-test an-administrator-changes-the-names-and-the-permissions-normalized
  ;; WATCHED: the names passed as they were sent; a member that was not sent put into the changes
  (flet ((judged (text) (input-judged *input-members* text)))
    (is equal '() (judged "{}"))
    (is equal '(:login-name "hana") (judged "{\"login_name\":\"HANA\"}"))
    ;; e and a combining acute accent are one code point after NFC
    (is equal (list :display-name (string (code-char #xE9)))
        (judged (format nil "{\"display_name\":\"e~C\"}" (code-char #x301))))
    (is equal '(:permissions ()) (judged "{\"permissions\":[]}"))
    (is equal '(:permissions (:admin)) (judged "{\"permissions\":[\"admin\"]}"))
    (let ((changes (judged "{\"permissions\":[],\"display_name\":\"H\",\"login_name\":\"h\"}")))
      (is = 6 (length changes))
      (is equal '("h" "H" ()) (list (getf changes :login-name) (getf changes :display-name)
                                    (getf changes :permissions :absent))))))

(define-test each-fault-of-a-name-has-its-issue-at-the-member
  ;; ADR 0014: a display name is never null; the owner: 1 to 64 after NFC.
  ;; WATCHED: each code exchanged for the other; the first fault alone reported
  (flet ((judged (text &rest arguments)
           (input-judged *input-members* (apply #'format nil text arguments))))
    (dolist (value '("null" "7" "true" "[\"a\"]" "{\"a\":1}"))
      (is equal (input-refused '("not_a_string" "/login_name"))
          (judged "{\"login_name\":~A}" value))
      (is equal (input-refused '("not_a_string" "/display_name"))
          (judged "{\"display_name\":~A}" value)))
    (dolist (value (list "" "ha na" (make-string 65 :initial-element #\a)))
      (is equal (input-refused '("invalid_login_name" "/login_name"))
          (judged "{\"login_name\":\"~A\"}" value)))
    (dolist (value (list "" " " "a\\u0007" (make-string 65 :initial-element #\a)))
      (is equal (input-refused '("invalid_display_name" "/display_name"))
          (judged "{\"display_name\":\"~A\"}" value)))
    (let ((longest (make-string 64 :initial-element #\a)))
      (is equal (list :login-name longest) (judged "{\"login_name\":\"~A\"}" longest))
      (is equal (list :display-name longest) (judged "{\"display_name\":\"~A\"}" longest)))
    ;; all that is wrong in one answer
    (is equal '(("invalid_display_name" "/display_name") ("not_a_string" "/login_name")
                ("not_an_array" "/permissions") ("unknown_member" "/state"))
        (sort (cddr (judged "{\"login_name\":1,\"display_name\":\"\",\"permissions\":null,\"state\":\"x\"}"))
              #'string< :key #'second))))

(define-test permissions-are-an-array-of-exact-names-each-once
  ;; the look-alikes of the plan ("From WP7"), which pass the rules for a token.
  ;; WATCHED: the names compared without their case; a string taken for its characters; a repetition
  ;; passed over
  (flet ((judged (value) (input-judged *input-members* (format nil "{\"permissions\":~A}" value))))
    (dolist (value '("null" "\"admin\"" "\"\"" "{\"admin\":true}" "7" "false"))
      (is equal (input-refused '("not_an_array" "/permissions")) (judged value) "~A" value))
    (dolist (value '("[[\"admin\"]]" "[\"Admin\"]" "[\"admin \"]" "[\"\"]" "[null]" "[7]"
                     "[{\"admin\":1}]" "[\"reader\"]"))
      (is equal (input-refused '("unknown_permission" "/permissions/0")) (judged value) "~A" value))
    (is equal (input-refused '("repeated_permission" "/permissions/1"))
        (judged "[\"admin\",\"admin\"]"))
    (is equal (input-refused '("unknown_permission" "/permissions/0")
                             '("repeated_permission" "/permissions/2")
                             '("unknown_permission" "/permissions/3"))
        (judged "[1,\"admin\",\"admin\",\"x\"]"))
    ;; no body makes a Problem of its own size
    (is = 16 (length (cddr (judged (format nil "[~{~A~^,~}]"
                                           (make-list 500 :initial-element 7))))))))

(define-test a-member-by-another-spelling-is-unknown-and-a-body-is-an-object
  (is equal (input-refused '("unknown_member" "/Permissions"))
      (input-judged *input-members* "{\"Permissions\":[\"admin\"]}"))
  (dolist (body '("[]" "null" "\"admin\"" "7"))
    (is equal (input-refused '("not_an_object" "")) (input-judged *input-members* body))))

(define-test no-issue-of-a-patch-holds-a-value-that-was-sent
  ;; WATCHED: the value put into the detail
  (dolist (text '("{\"login_name\":\"canary canary\"}" "{\"login_name\":[\"canary\"]}"
                  "{\"display_name\":\"canary\\u0007\"}" "{\"permissions\":[\"canary\"]}"
                  "{\"permissions\":\"canary\"}"))
    (multiple-value-bind (outcome refusal)
        (funcall (account-changes-validator *input-members*) nil nil (parse-json (utf-8 text)))
      (is eq :refuse outcome)
      (let ((issues (konbini.lib.http:refusal-issues refusal)))
        (is = 1 (length issues))
        (dolist (issue issues)
          (false (search "canary" (konbini.lib.http:issue-detail issue)))
          (false (search "canary" (konbini.lib.http:issue-pointer issue))))))))

(define-test a-validator-of-an-unknown-member-is-not-made
  (fail (account-changes-validator '("state")) 'type-error))
