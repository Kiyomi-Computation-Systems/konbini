(in-package #:konbini.lib.http.tests)

;;;; Helpers of this file are prefixed MEMBERS-.
;;;;
;;;; The refusal of unknown members of a request body (ADR 0003, "Null and
;;;; omission": "Request schemas reject unknown members"; "Validation issues").

(defun members-json (text)
  (konbini.lib.json:parse-json (sb-ext:string-to-octets text :external-format :utf-8)))

(defun members-brief (issues)
  "The (LOCATION CODE POINTER) of ISSUES."
  (mapcar (lambda (issue) (list (issue-location issue) (issue-code issue) (issue-pointer issue)))
          issues))

(defun members-pointers (text allowed)
  "The pointers of the unknown members of the JSON TEXT, each issue checked to
be of the one kind."
  (let ((issues (unknown-member-issues (members-json text) allowed)))
    (dolist (issue (members-brief issues))
      (is equal '(:body "unknown_member") (subseq issue 0 2)))
    (mapcar #'issue-pointer issues)))

(define-test members-one-unknown-member-is-one-issue
  (is equal '((:body "unknown_member" "/x"))
      (members-brief (unknown-member-issues (members-json "{\"a\":1,\"x\":2}") '("a"))))
  (is equal '() (members-pointers "{\"a\":1}" '("a" "b")))
  (is equal '() (members-pointers "{}" '("a")))
  (is equal '("/a") (members-pointers "{\"a\":1}" '()))
  ;; compared as they are
  (is equal '("/A" "/a ") (members-pointers "{\"A\":1,\"a \":2}" '("a"))))

(define-test members-several-are-one-issue-each-in-the-order-of-the-body
  (is equal '("/z" "/b" "/y") (members-pointers "{\"z\":1,\"a\":1,\"b\":1,\"y\":1}" '("a"))))

(define-test members-a-nested-unknown-member-has-its-own-pointer
  (let ((allowed '("name" ("place" "city" ("at" "lat" "lon")) ("tags" "id"))))
    (is equal '("/place/x" "/place/at/y" "/z")
        (members-pointers
         "{\"name\":\"n\",\"place\":{\"x\":1,\"city\":2,\"at\":{\"lat\":1,\"y\":2}},\"z\":1}"
         allowed))
    ;; each object of an array
    (is equal '("/tags/0/x" "/tags/2/y")
        (members-pointers "{\"tags\":[{\"id\":1,\"x\":1},7,{\"y\":1},[{\"q\":1}]]}" allowed))
    ;; a value whose members are not described is not looked into
    (is equal '() (members-pointers "{\"name\":{\"x\":1}}" allowed))
    ;; an unknown member is one issue, whatever is in it
    (is equal '("/x") (members-pointers "{\"x\":{\"y\":1}}" allowed))
    ;; described as an object without members
    (is equal '("/e/x") (members-pointers "{\"e\":{\"x\":1}}" '(("e"))))))

(define-test members-a-wrong-type-is-not-looked-at
  (is equal '() (members-pointers "{\"place\":7,\"name\":null}" '("name" ("place" "city"))))
  (dolist (body '("[1]" "7" "\"x\"" "null" "[{\"x\":1}]"))
    (is equal '() (members-pointers body '("a")))))

(define-test members-a-name-is-escaped-in-the-pointer
  (is equal '("/a~1b~0c" "/~01" "/")
      (members-pointers "{\"a/b~c\":1,\"~1\":1,\"\":1}" '("a")))
  (is equal '("/p~1q/x") (members-pointers "{\"p/q\":{\"x\":1}}" '(("p/q" "a")))))

(define-test members-the-first-sixteen-are-reported
  (flet ((body (count)
           (format nil "{\"o\":{\"n\":1}~{,\"m~D\":1~}}"
                   (alexandria:iota count))))
    (is = 16 (length (members-pointers (body 15) '(("o")))))
    (let ((pointers (members-pointers (body 40) '(("o")))))
      (is = 16 (length pointers))
      (is equal '("/o/n" "/m0") (subseq pointers 0 2))
      (is equal "/m14" (first (last pointers))))))

(define-test members-a-long-name-is-in-no-pointer
  ;; or one member would make a Problem of its size
  (flet ((name (length) (make-string length :initial-element #\q)))
    (is equal (list (format nil "/~A" (name 128)))
        (members-pointers (format nil "{\"~A\":1}" (name 128)) '("a")))
    (is equal '((:body "unknown_member" ""))
        (members-brief (unknown-member-issues
                        (members-json (format nil "{\"~A\":1}" (name 129))) '("a"))))
    (is equal '("/place" "/z" "/tags/0")
        (members-pointers (format nil "{\"place\":{\"~A\":1},\"z\":1,\"tags\":[{\"~A\":1}]}"
                                  (name 60000) (name 129))
                          '(("place" "city") ("tags" "id"))))))

(define-test members-the-detail-is-the-services-own-or-the-librarys
  (flet ((detail (&rest arguments)
           (issue-detail (first (apply #'unknown-member-issues (members-json "{\"secret\":1}")
                                       '("a") arguments)))))
    (is equal "Only a is taken." (detail :detail "Only a is taken."))
    (false (search "secret" (detail)))))

(define-test members-a-description-that-is-none-is-refused
  (dolist (allowed '(7 "a" (7) (("a" 7)) ((("a"))) ("a" . "b") (nil)))
    (fail (unknown-member-issues (members-json "{}") allowed) type-error)
    (fail (make-body-validator allowed #'list) type-error))
  (fail (make-body-validator '("a") 7) type-error))

(define-test members-a-detail-is-checked-when-the-validator-is-made
  (fail (make-body-validator '("a") #'members-accept :detail 7) type-error)
  (dolist (detail (list "" (string (code-char 0))))
    (fail (make-body-validator '("a") #'members-accept :detail detail) problem-invalid)))

;;; The validator

(defun members-run (text validate &rest arguments)
  "What a validator for the member a alone, with ARGUMENTS, makes of the JSON
TEXT: (:pass VALUE), or (:refuse CODE ISSUES), the issues as MEMBERS-BRIEF."
  (multiple-value-bind (kind value)
      (funcall (apply #'make-body-validator '("a") validate arguments)
               :context :request (members-json text))
    (if (refusal? value)
        (list kind (refusal-code value) (members-brief (refusal-issues value)))
        (list kind value))))

(defun members-accept (context request body)
  (values :pass (list context request (members-a body))))

(defun members-a (body)
  (values (konbini.lib.json:json-object-get body "a")))

(defun members-refuse (code &rest issues)
  (lambda (context request body)
    (declare (ignore context request body))
    (values :refuse (make-refusal code :issues issues))))

(define-test members-a-validator-passes-what-the-service-passes
  (is equal '(:pass (:context :request 1)) (members-run "{\"a\":1}" #'members-accept)))

(define-test members-a-validator-refuses-what-the-service-does-not-look-at
  (is equal '(:refuse "validation_error" ((:body "unknown_member" "/x")
                                          (:body "unknown_member" "/y")))
      (members-run "{\"x\":1,\"a\":1,\"y\":1}" #'members-accept)))

(define-test members-a-validator-joins-its-issues-to-the-services
  (is equal '(:refuse "validation_error" ((:body "unknown_member" "/x")
                                          (:body "required" "/a")))
      (members-run "{\"x\":1}"
                   (members-refuse "validation_error"
                                   (make-validation-issue :body "required" "Needed."
                                                          :pointer "/a"))))
  (is equal '(:refuse "validation_error" ((:body "required" "/a")))
      (members-run "{}"
                   (members-refuse "validation_error"
                                   (make-validation-issue :body "required" "Needed."
                                                          :pointer "/a"))))
  ;; another refusal is the service's own and stands alone
  (is equal '(:refuse "conflict" ()) (members-run "{\"x\":1}" (members-refuse "conflict"))))

(define-test members-a-validator-never-hands-on-a-body-that-is-no-object
  (dolist (text '("[1]" "7" "null" "\"a\""))
    (is equal '(:refuse "validation_error" ((:body "not_an_object" "")))
        (members-run text (lambda (context request body)
                            (declare (ignore context request body))
                            (values :pass :called))))))

(define-test members-a-validator-gives-its-detail-to-the-issues
  (let ((refusal (nth-value 1 (funcall (make-body-validator '("a") #'members-accept
                                                            :detail "Only a is taken.")
                                       nil nil (members-json "{\"x\":1}")))))
    (is equal "Only a is taken." (issue-detail (first (refusal-issues refusal))))))

(define-test members-a-validator-hides-no-breach-of-the-protocol
  (is equal '(:refuse :nonsense)
      (members-run "{\"x\":1}" (lambda (context request body)
                                 (declare (ignore context request body))
                                 (values :refuse :nonsense)))))
