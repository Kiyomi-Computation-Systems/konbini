(in-package #:konbini.lib.http.tests)

;;;; Helpers of this file are prefixed PAGE-.
;;;;
;;;; limit and cursor (ADR 0003, "Common parameters"; EV 27), and the
;;;; collection envelope (ADR 0003, "Collections"; EV 31).

(defun page-read (query &rest keys)
  "Two values, as READ-PAGE-REQUEST answers for QUERY."
  (apply #'read-page-request query (cursor-key) (cursor-scope) :now +cursor-now+ keys))

(defun page-outcome (query &rest keys)
  "(:PASS LIMIT AFTER), or (CODE (PARAMETER ISSUE-CODE)...)."
  (multiple-value-bind (kind value) (apply #'page-read query keys)
    (ecase kind
      (:pass (list :pass (page-request-limit value) (page-request-after value)))
      (:refuse (list* (refusal-code value)
                      (mapcar (lambda (issue)
                                (list (issue-parameter issue) (issue-code issue)))
                              (refusal-issues value)))))))

(define-test page-the-limit-defaults-to-50-and-is-never-clamped
  (is equal '(:pass 50 nil) (page-outcome '()))
  (is equal '(:pass 1 nil) (page-outcome '(("limit" . "1"))))
  (is equal '(:pass 99 nil) (page-outcome '(("limit" . "99"))))
  (is equal '(:pass 100 nil) (page-outcome '(("limit" . "100"))))
  (dolist (text '("0" "101" "1000" "99999999999999999999999999"))
    (is equal '("validation_error" ("limit" "out_of_range")) (page-outcome `(("limit" . ,text)))))
  (dolist (text (list "" "-1" "+1" "1.0" "1e1" " 1" "1 " "abc" "0x10" "010" "00" "١"))
    (is equal '("validation_error" ("limit" "invalid_integer"))
        (page-outcome `(("limit" . ,text)))))
  (is equal '("validation_error" ("limit" "repeated_parameter"))
      (page-outcome '(("limit" . "10") ("limit" . "10")))))

(define-test page-an-operation-may-declare-a-lower-maximum
  (is equal '(:pass 20 nil) (page-outcome '() :maximum 20))
  (is equal '(:pass 20 nil) (page-outcome '(("limit" . "20")) :maximum 20))
  (is equal '("validation_error" ("limit" "out_of_range"))
      (page-outcome '(("limit" . "21")) :maximum 20))
  (fail (page-read '() :maximum 101) type-error)
  (fail (page-read '() :maximum 0) type-error))

(define-test page-a-good-cursor-gives-its-position
  (is equal '(:pass 50 (5 "x"))
      (page-outcome `(("cursor" . ,(cursor-token :position '(5 "x")))))))

(define-test page-a-cursor-that-cannot-be-used-is-invalid-cursor
  (dolist (text (list "" "junk" (cursor-token :key (cursor-key 9))
                      (cursor-token :now (- +cursor-now+ +cursor-day+))))
    (is equal '("invalid_cursor") (page-outcome `(("cursor" . ,text)))))
  (is equal '("validation_error" ("cursor" "repeated_parameter"))
      (page-outcome '(("cursor" . "a") ("cursor" . "a")))))

(define-test page-a-bad-limit-is-reported-before-a-bad-cursor
  (is equal '("validation_error" ("limit" "out_of_range"))
      (page-outcome '(("limit" . "0") ("cursor" . "junk")))))

(define-test page-invalid-cursor-is-a-required-problem
  (true (member '("invalid_cursor" . 422) +required-problems+ :test #'equal)))

(define-test page-the-envelope
  (is equal "{\"items\":[],\"page\":{\"limit\":50,\"next_cursor\":null}}"
      (konbini.lib.json:write-json (collection-envelope '() 50 nil)))
  (is equal "{\"items\":[1,2],\"page\":{\"limit\":2,\"next_cursor\":\"abc\"}}"
      (konbini.lib.json:write-json (collection-envelope '(1 2) 2 "abc")))
  (fail (collection-envelope (vector) 2 nil) type-error)
  (fail (collection-envelope '() 0 nil) type-error))

(define-test page-two-faults-are-both-reported-in-order
  (multiple-value-bind (kind refusal)
      (page-read '(("cursor" . "a") ("cursor" . "b") ("limit" . "0")))
    (is eq :refuse kind)
    (is equal '((:query "limit" "out_of_range") (:query "cursor" "repeated_parameter"))
        (mapcar (lambda (issue)
                  (list (issue-location issue) (issue-parameter issue) (issue-code issue)))
                (refusal-issues refusal)))))

(define-test page-parameter-names-are-case-sensitive
  (is equal '(:pass 50 nil) (page-outcome '(("Limit" . "0") ("CURSOR" . "junk")))))

(define-test page-a-page-request-prints-no-position
  (multiple-value-bind (kind page)
      (page-read `(("cursor" . ,(cursor-token :position '("private-title")))))
    (is eq :pass kind)
    (false (search "private-title" (prin1-to-string page)))))

(defun page-unknown (query)
  (mapcar (lambda (issue)
            (list (issue-location issue) (issue-parameter issue) (issue-code issue)))
          (unknown-parameter-issues query '("limit" "cursor" "prefix"))))

(define-test page-unknown-parameters-are-issues
  (is equal '() (page-unknown '(("limit" . "1") ("cursor" . "x") ("prefix" . "a"))))
  (is equal '((:query "limt" "unknown_parameter") (:query "Prefix" "unknown_parameter"))
      (page-unknown '(("limt" . "2") ("limit" . "1") ("Prefix" . "a") ("limt" . "3"))))
  ;; a parameter with no name is still reported
  (is equal '((:query "(empty)" "unknown_parameter")) (page-unknown '(("" . "1")))))

(define-test page-a-callers-issues-come-first-and-stop-the-request
  (let ((unknown (unknown-parameter-issues '(("limt" . "2")) '("limit"))))
    (is equal '("validation_error" ("limt" "unknown_parameter"))
        (page-outcome '() :issues unknown))
    (is equal '("validation_error" ("limt" "unknown_parameter") ("limit" "out_of_range"))
        (page-outcome '(("limit" . "0")) :issues unknown))
    ;; a cursor is not judged while the query is wrong
    (is equal '("validation_error" ("limt" "unknown_parameter"))
        (page-outcome '(("cursor" . "junk")) :issues unknown))))
