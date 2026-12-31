(in-package #:konbini.service.koseki.tests)

;;;; What an administrator sends to create an account and to change its state (pure).

(defun subject-judged (validator text)
  "What VALIDATOR says to the body TEXT for a good subject_id: the value of a :PASS, or the (CODE .
POINTER) of each issue."
  (multiple-value-bind (outcome value)
      (funcall validator nil
               (list :path-parameters (list (cons "subject_id" +store-subject+)))
               (parse-json (utf-8 text)))
    (if (eq :pass outcome)
        value
        (mapcar (lambda (issue)
                  (cons (konbini.lib.http:issue-code issue)
                        (konbini.lib.http:issue-pointer issue)))
                (konbini.lib.http:refusal-issues value)))))

(define-test a-new-account-is-named-in-full-and-a-state-is-one-of-two-words
  ;; KAC-01, KAC-05. FAILS on the stub: KOSEKI-NOT-BUILT. WATCHED: a missing member taken as it is
  ;; by the PATCH, where each is optional
  (flet ((creation (text) (subject-judged (subject-creation-validator) text))
         (state (text) (subject-judged (subject-state-validator) text)))
    (let ((made (creation "{\"login_name\":\"Hana\",\"display_name\":\"Hana\",\"permissions\":[]}")))
      (is equal '("hana" "Hana" ())
          (mapcar (lambda (name) (getf made name :absent))
                  '(:login-name :display-name :permissions))))
    (is equal '(("required" . "/display_name") ("required" . "/permissions"))
        (sort (creation "{\"login_name\":\"hana\"}") #'string< :key #'cdr))
    (is eq :disabled (state "{\"state\":\"disabled\"}"))
    (is eq :active (state "{\"state\":\"active\"}"))
    (is equal '(("required" . "/state")) (state "{}"))
    (is equal '(("not_a_string" . "/state")) (state "{\"state\":null}"))
    (is equal '(("unknown_state" . "/state")) (state "{\"state\":\"deletion_pending\"}"))))

;;; Every fault, one by one

(define-test the-names-of-a-new-account-are-normalized-and-its-permissions-are-keywords
  ;; WATCHED: the names taken as they were sent
  (let ((made (subject-judged (subject-creation-validator)
                              "{\"permissions\":[\"admin\"],\"display_name\":\"Zoe\\u0308 S.\",\"login_name\":\"ZOE\\u0308\"}")))
    (is equal (format nil "zo~C" (code-char #xEB)) (getf made :login-name))
    (is equal (format nil "Zo~C S." (code-char #xEB)) (getf made :display-name))
    (is equal '(:admin) (getf made :permissions))
    (is = 6 (length made))))

(define-test every-fault-of-a-new-account-is-told-at-once
  ;; WATCHED: a missing member hidden by the fault of another
  (flet ((faults (text)
           (sort (subject-judged (subject-creation-validator) text) #'string< :key #'cdr)))
    (is equal '(("required" . "/display_name") ("required" . "/login_name")
                ("required" . "/permissions"))
        (faults "{}"))
    (is equal '(("not_a_string" . "/display_name") ("required" . "/login_name")
                ("unknown_permission" . "/permissions/0") ("unknown_member" . "/state"))
        (faults "{\"display_name\":null,\"permissions\":[\"root\"],\"state\":\"active\"}"))
    ;; null is there, and is no name
    (is equal '(("not_a_string" . "/login_name"))
        (faults "{\"login_name\":null,\"display_name\":\"Hana\",\"permissions\":[]}"))
    (is equal '(("invalid_display_name" . "/display_name") ("invalid_login_name" . "/login_name")
                ("not_an_array" . "/permissions"))
        (faults "{\"login_name\":\"a b\",\"display_name\":\" \",\"permissions\":\"admin\"}"))
    (is equal '(("repeated_permission" . "/permissions/1"))
        (faults "{\"login_name\":\"a\",\"display_name\":\"a\",\"permissions\":[\"admin\",\"admin\"]}"))
    ;; a body that is no object has that one fault
    (dolist (text '("[]" "null" "\"login_name\"" "7"))
      (is equal '(("not_an_object" . "")) (faults text) "~A" text))))

(define-test a-state-is-one-of-two-words-exactly
  ;; WATCHED: a word compared without regard to case
  (flet ((faults (text) (subject-judged (subject-state-validator) text)))
    (dolist (word '("Active" "DISABLED" "deletion-pending" "deleted" "" " active"))
      (is equal '(("unknown_state" . "/state")) (faults (format nil "{\"state\":\"~A\"}" word))
          "~S" word))
    (dolist (value '("true" "7" "[\"active\"]" "{\"state\":\"active\"}"))
      (is equal '(("not_a_string" . "/state")) (faults (format nil "{\"state\":~A}" value))
          "~A" value))
    (is equal '(("unknown_member" . "/reason"))
        (faults "{\"state\":\"active\",\"reason\":\"x\"}"))
    (is equal '(("not_an_object" . "")) (faults "[]"))))

(define-test an-identifier-that-is-none-is-told-beside-the-fault-of-the-state
  ;; WATCHED: the fault of the path hides that of the body
  (flet ((faults (subject text)
           (multiple-value-bind (outcome value)
               (funcall (subject-state-validator) nil
                        (list :path-parameters (list (cons "subject_id" subject)))
                        (parse-json (utf-8 text)))
             (if (eq :pass outcome)
                 value
                 (mapcar (lambda (issue)
                           (list (konbini.lib.http:issue-location issue)
                                 (konbini.lib.http:issue-code issue)))
                         (konbini.lib.http:refusal-issues value))))))
    (dolist (subject (list "x" (string-upcase +store-subject+)))
      (is equal '((:path "invalid_identifier")) (faults subject "{\"state\":\"active\"}"))
      (is equal '((:path "invalid_identifier") (:body "required")) (faults subject "{}"))
      (is equal '((:path "invalid_identifier") (:body "not_an_object")) (faults subject "[]")))
    (is eq :active (faults +store-subject+ "{\"state\":\"active\"}"))))

(define-test no-fault-shows-what-was-sent
  ;; WATCHED: the word put into the detail
  (dolist (row (list (list (subject-creation-validator)
                           "{\"login_name\":\"canary canary\",\"display_name\":[\"canary\"],\"permissions\":[\"canary\"]}")
                     (list (subject-state-validator) "{\"state\":\"canary\"}")))
    (let ((refusal (nth-value 1 (funcall (first row) nil
                                         (list :path-parameters
                                               (list (cons "subject_id" "canary")))
                                         (parse-json (utf-8 (second row)))))))
      (dolist (issue (konbini.lib.http:refusal-issues refusal))
        (false (search "canary" (konbini.lib.http:issue-detail issue)))
        (false (search "canary" (or (konbini.lib.http:issue-pointer issue) "")))))))
