(in-package #:konbini.lib.http.tests)

;;;; Helpers of this file are prefixed PROBLEMS-.
;;;;
;;;; Problem Details (ADR 0003, "Error representation"; AC 10; EV 22 to 25)
;;;; and the shared outcomes (ADR 0018).

(defun problems-entry (code status title detail)
  "A catalog entry as plain data, with the type its CODE gives."
  (list :type (concatenate 'string "urn:kcs:konbini:problem:"
                           (substitute #\- #\_ code))
        :code code :status status :title title :detail detail))

(defun problems-entries ()
  "A whole catalog as plain data: ADR 0003's shared mappings and the three
codes decision 11 adds. Fresh on every call."
  (list (problems-entry "malformed_request" 400 "Malformed request"
                        "The request could not be read.")
        (problems-entry "unauthorized" 401 "Authentication required"
                        "The request has no valid credential.")
        (problems-entry "forbidden" 403 "Forbidden"
                        "The request is not permitted.")
        (problems-entry "insecure_transport" 403 "Insecure transport"
                        "The request did not arrive over HTTPS.")
        (problems-entry "not_found" 404 "Not found"
                        "No such resource.")
        (problems-entry "method_not_allowed" 405 "Method not allowed"
                        "The resource does not support this method.")
        (problems-entry "not_acceptable" 406 "Not acceptable"
                        "No supported representation is acceptable.")
        (problems-entry "conflict" 409 "Conflict"
                        "The request conflicts with the current state.")
        (problems-entry "idempotency_key_reused" 409 "Idempotency key reused"
                        "The idempotency key was used with a different request.")
        (problems-entry "precondition_failed" 412 "Precondition failed"
                        "The resource has changed.")
        (problems-entry "payload_too_large" 413 "Payload too large"
                        "The request body is too large.")
        (problems-entry "unsupported_media_type" 415 "Unsupported media type"
                        "The request media type is not supported.")
        (problems-entry "validation_error" 422 "Request validation failed"
                        "One or more request values are invalid.")
        (problems-entry "invalid_cursor" 422 "Invalid cursor"
                        "The cursor cannot be used with this request.")
        (problems-entry "precondition_required" 428 "Precondition required"
                        "The request needs an If-Match validator.")
        (problems-entry "rate_limited" 429 "Rate limited"
                        "Too many requests.")
        (problems-entry "internal_error" 500 "Internal error"
                        "The server could not complete the request.")
        (problems-entry "upstream_failure" 502 "Upstream failure"
                        "A remote provider gave an invalid response.")
        (problems-entry "service_unavailable" 503 "Service unavailable"
                        "The service is temporarily unavailable.")))

(defun problems-catalog-fault (entries)
  "What READ-PROBLEM-CATALOG signals for ENTRIES, as (reason position code),
or :ACCEPTED."
  (handler-case (progn (read-problem-catalog entries) :accepted)
    (catalog-invalid (condition)
      (list (catalog-invalid-reason condition)
            (catalog-invalid-position condition)
            (catalog-invalid-code condition)))))

(defun problems-with-entry (position entry)
  "The entries of PROBLEMS-ENTRIES with the one at POSITION replaced by ENTRY."
  (let ((entries (problems-entries)))
    (append (subseq entries 0 position) (list entry) (subseq entries (1+ position)))))

(define-test problems-the-whole-catalog-is-accepted
  (is eq :accepted (problems-catalog-fault (problems-entries))))

;;; WP7 starts here: a type paired with a misspelled code is refused.
(define-test problems-a-type-paired-with-a-misspelled-code-is-refused
  ;; entry 12 is validation_error; its type stays, its code loses a letter
  (is equal '(:type-code-mismatch 12 "validaton_error")
      (problems-catalog-fault
       (problems-with-entry 12 (list :type "urn:kcs:konbini:problem:validation-error"
                                     :code "validaton_error"
                                     :status 422
                                     :title "Request validation failed"
                                     :detail "One or more request values are invalid."))))
  ;; and the other way round: the code stays, the type is misspelled
  (is equal '(:type-code-mismatch 12 "validation_error")
      (problems-catalog-fault
       (problems-with-entry 12 (list :type "urn:kcs:konbini:problem:validaton-error"
                                     :code "validation_error"
                                     :status 422
                                     :title "Request validation failed"
                                     :detail "One or more request values are invalid.")))))

;;; More helpers

(defparameter *problems-id* "01993d50-c5e7-7fd0-8eb1-5cf5ce52e6c7")

(defun problems-catalog ()
  "A fresh catalog of the whole fixture."
  (read-problem-catalog (problems-entries)))

(defun problems-without-code (code)
  "The entries of PROBLEMS-ENTRIES without the entry of CODE."
  (remove code (problems-entries) :key (lambda (entry) (getf entry :code)) :test #'string=))

(defun problems-with-status (entries code status)
  "ENTRIES with the entry of CODE given STATUS."
  (mapcar (lambda (entry)
            (if (string= (getf entry :code) code)
                (list :type (getf entry :type) :code code :status status
                      :title (getf entry :title) :detail (getf entry :detail))
                entry))
          entries))

(defun problems-signal (thunk)
  "What calling THUNK does: (:value V), :TYPE-ERROR, or (:PROBLEM-INVALID reason)."
  (handler-case (list :value (funcall thunk))
    (type-error () :type-error)
    (problem-invalid (condition) (list :problem-invalid (problem-invalid-reason condition)))))

(defun problems-issue-fault (location code detail &rest keys)
  "What MAKE-VALIDATION-ISSUE does with the arguments, as PROBLEMS-SIGNAL
answers, but the value is reduced to :ISSUE."
  (let ((outcome (problems-signal (lambda () (apply #'make-validation-issue location code detail keys)))))
    (if (and (consp outcome) (eq (first outcome) :value)) :issue outcome)))

(defun problems-problem-fault (&rest arguments)
  "What MAKE-PROBLEM does with ARGUMENTS, as PROBLEMS-ISSUE-FAULT answers."
  (let ((outcome (problems-signal (lambda () (apply #'make-problem arguments)))))
    (if (and (consp outcome) (eq (first outcome) :value)) :problem outcome)))

(defun problems-copy-entry (entry)
  "ENTRY, plain data, with fresh strings."
  (mapcar (lambda (item) (if (stringp item) (copy-seq item) item)) entry))

(defun problems-snapshot (catalog)
  "Everything CATALOG holds, as plain data."
  (mapcar (lambda (entry)
            (list (entry-type entry) (entry-code entry) (entry-status entry)
                  (entry-title entry) (entry-detail entry)))
          (catalog-entries catalog)))

(defun problems-body (problem)
  "The text WRITE-JSON gives PROBLEM-JSON of PROBLEM."
  (konbini.lib.json:write-json (problem-json problem)))

(defun problems-issue-summary (issue)
  (list (issue-location issue) (issue-pointer issue) (issue-parameter issue)
        (issue-code issue) (issue-detail issue)))

(defun problems-issue (location key &optional (code "a_code") (detail "x"))
  "An issue; KEY is its pointer for :BODY and its parameter otherwise."
  (if (eq location :body)
      (make-validation-issue :body code detail :pointer key)
      (make-validation-issue location code detail :parameter key)))

(defun problems-sorted-summaries (issues)
  (mapcar #'problems-issue-summary
          (problem-issues (make-problem (problems-catalog) "conflict" *problems-id*
                                        :issues issues))))

(defun problems-dirty-texts ()
  "Texts WRITE-JSON refuses."
  (list (string (code-char 0)) (format nil "a~Ab" (code-char 0))
        (string (code-char #xD800)) (format nil "ok~A" (code-char #xDC00))
        (string (code-char #xDFFF))))

(defun problems-within-a-second (thunk)
  "What THUNK returns, or :TIMED-OUT when it has not returned in a second."
  (handler-case (sb-ext:with-timeout 1 (funcall thunk))
    (sb-ext:timeout () :timed-out)))

;;; The catalog

(define-test problems-a-list-that-is-not-proper-is-not-a-list
  (let ((circular (list 1 2 3)))
    (setf (cdr (last circular)) circular)
    (dolist (bad (list :x "text" 5 (cons (first (problems-entries)) 5) circular
                       (let ((entries (problems-entries)))
                         (setf (cdr (last entries)) (cdr entries))
                         entries)))
      ;; a reader that walks a circular list never returns: the deadline
      ;; turns that into a failed assertion, not a run that dies
      (is equal '(:not-a-list nil nil)
          (problems-within-a-second (lambda () (problems-catalog-fault bad)))))))

(define-test problems-a-malformed-entry-is-refused-with-its-position
  (let* ((good (first (problems-entries)))
         (circular (list :type "a" :code "b"))
         (bad-entries
           (list :atom 5 "text"
                 (cons :type "x")                                   ; dotted
                 (list :type (getf good :type) :code (getf good :code) :status 400
                       :title "t")                                  ; missing key
                 (append good (list :type (getf good :type)))        ; duplicate key
                 (append good (list :extra "x"))                     ; unknown key
                 (append good (list :extra))                         ; odd length
                 (list "type" (getf good :type) :code (getf good :code) :status 400
                       :title "t" :detail "d")                      ; key not a keyword
                 (list (getf good :type) :type :code (getf good :code) :status 400
                       :title "t" :detail "d")
                 circular)))
    (setf (cdr (last circular)) circular)
    (dolist (bad bad-entries)
      (is equal '(:entry-malformed 3 nil)
          (problems-catalog-fault (problems-with-entry 3 bad))))
    (is equal '(:entry-malformed 0 nil)
        (problems-catalog-fault (cons nil (rest (problems-entries)))))))

(define-test problems-every-reason-of-a-bad-entry-has-its-position-and-code
  (let ((base (problems-entry "conflict" 409 "Conflict" "c")))
    (flet ((with (&rest changes)
             (let ((entry (copy-list base)))
               (do ((rest changes (cddr rest)))
                   ((null rest))
                 (setf (getf entry (first rest)) (second rest)))
               (problems-catalog-fault (problems-with-entry 7 entry)))))
      ;; code is NIL until the type is checked
      (is equal '(:bad-code 7 nil) (with :code "Conflict"))
      (is equal '(:bad-code 7 nil) (with :code 5))
      (is equal '(:bad-code 7 nil) (with :code ""))
      (is equal '(:bad-code 7 nil) (with :code "a__b"))
      (is equal '(:bad-type 7 "conflict") (with :type 5))
      (is equal '(:bad-type 7 "conflict") (with :type nil))
      (is equal '(:type-code-mismatch 7 "conflict") (with :type "urn:kcs:konbini:problem:other"))
      (is equal '(:type-code-mismatch 7 "conflict") (with :type "URN:KCS:KONBINI:PROBLEM:CONFLICT"))
      (is equal '(:type-code-mismatch 7 "conflict") (with :type "urn:kcs:konbini:problem:Conflict"))
      (is equal '(:type-code-mismatch 7 "conflict") (with :type ""))
      (dolist (status (list 399 600 0 -1 "409" 409.0 nil :conflict))
        (is equal '(:bad-status 7 "conflict") (with :status status)))
      (is eq :accepted (with :status 400))
      (is eq :accepted (with :status 599))
      (dolist (text (append (list "" 5 nil :t) (problems-dirty-texts)))
        (is equal '(:bad-title 7 "conflict") (with :title text))
        (is equal '(:bad-detail 7 "conflict") (with :detail text))))))

(define-test problems-the-faults-of-one-entry-come-in-the-stated-order
  (let ((entry (list :type 5 :code "Bad" :status 1 :title "" :detail "")))
    (is equal '(:bad-code 4 nil) (problems-catalog-fault (problems-with-entry 4 entry))))
  (let ((entry (list :type 5 :code "conflict" :status 1 :title "" :detail "")))
    (is equal '(:bad-type 4 "conflict") (problems-catalog-fault (problems-with-entry 4 entry))))
  (let ((entry (list :type "x" :code "conflict" :status 1 :title "" :detail "")))
    (is equal '(:type-code-mismatch 4 "conflict")
        (problems-catalog-fault (problems-with-entry 4 entry))))
  (let ((entry (problems-entry "conflict" 1 "" "")))
    (is equal '(:bad-status 4 "conflict") (problems-catalog-fault (problems-with-entry 4 entry))))
  (let ((entry (problems-entry "conflict" 409 "" "")))
    (is equal '(:bad-title 4 "conflict") (problems-catalog-fault (problems-with-entry 4 entry)))))

(define-test problems-the-first-bad-entry-is-the-one-signalled
  (let* ((early (problems-with-entry 2 (problems-entry "forbidden" 99 "F" "f")))
         (both (append (subseq early 0 8)
                       (list (problems-entry "conflict" 409 "C" ""))
                       (subseq early 9))))
    (is equal '(:bad-detail 8 "conflict")
        (problems-catalog-fault (problems-with-entry 8 (problems-entry "conflict" 409 "C" ""))))
    (is equal '(:bad-status 2 "forbidden") (problems-catalog-fault both))))

(define-test problems-a-fault-in-an-entry-comes-before-a-fault-across-entries
  (let ((entries (append (problems-without-code "not_found")
                         (list (problems-entry "conflict" 409 "C" "c")
                               (problems-entry "forbidden" 403 "" "f")))))
    (is equal '(:bad-title 19 "forbidden") (problems-catalog-fault entries))))

(define-test problems-a-repeated-code-is-refused-at-the-later-entry
  (is equal '(:duplicate-code 19 "conflict")
      (problems-catalog-fault (append (problems-entries)
                                      (list (problems-entry "conflict" 409 "C" "c")))))
  ;; a different status does not hide it
  (is equal '(:duplicate-code 19 "unauthorized")
      (problems-catalog-fault (append (problems-entries)
                                      (list (problems-entry "unauthorized" 403 "C" "c")))))
  ;; the first later entry, in order
  (is equal '(:duplicate-code 19 "conflict")
      (problems-catalog-fault (append (problems-entries)
                                      (list (problems-entry "conflict" 409 "C" "c")
                                            (problems-entry "forbidden" 403 "C" "c")))))
  ;; before the faults of the required problems
  (is equal '(:duplicate-code 18 "conflict")
      (problems-catalog-fault (append (problems-without-code "not_found")
                                      (list (problems-entry "conflict" 409 "C" "c"))))))

(define-test problems-every-required-problem-must-be-there
  (dolist (required +required-problems+)
    (is equal (list :missing-required nil (car required))
        (problems-catalog-fault (problems-without-code (car required)))))
  ;; the first missing one, in the order of the constant
  (is equal '(:missing-required nil "malformed_request")
      (problems-catalog-fault (problems-without-code "malformed_request")))
  (is equal '(:missing-required nil "malformed_request")
      (problems-catalog-fault (remove "not_found" (problems-without-code "malformed_request")
                                      :key (lambda (entry) (getf entry :code))
                                      :test #'string=)))
  (is equal '(:missing-required nil "malformed_request")
      (problems-catalog-fault (reverse (remove "internal_error"
                                               (problems-without-code "malformed_request")
                                               :key (lambda (entry) (getf entry :code))
                                               :test #'string=))))
  (is equal '(:missing-required nil "malformed_request") (problems-catalog-fault '())))

(define-test problems-every-required-problem-must-have-its-status
  (dolist (required +required-problems+)
    (is equal (list :required-status-mismatch
                    (position (car required) (problems-entries)
                              :key (lambda (entry) (getf entry :code)) :test #'string=)
                    (car required))
        (problems-catalog-fault
         (problems-with-status (problems-entries) (car required)
                               (if (= (cdr required) 499) 498 499))))))

(define-test problems-the-first-required-status-mismatch-is-in-the-constant-order
  ;; reversed, so that entry order and constant order disagree: internal_error is
  ;; entry 1 and validation_error entry 6
  (let ((entries (reverse (problems-with-status
                           (problems-with-status (problems-entries) "internal_error" 499)
                           "validation_error" 499))))
    (is equal '(:required-status-mismatch 6 "validation_error")
        (problems-catalog-fault entries)))
  ;; a missing one comes before a mismatch
  (is equal '(:missing-required nil "not_found")
      (problems-catalog-fault (problems-with-status (problems-without-code "not_found")
                                                    "unauthorized" 499))))

(define-test problems-the-catalog-keeps-nothing-of-its-input
  (let* ((entries (mapcar #'problems-copy-entry (problems-entries)))
         (catalog (read-problem-catalog entries))
         (before (problems-snapshot catalog)))
    (is equal (mapcar (lambda (entry)
                        (list (getf entry :type) (getf entry :code) (getf entry :status)
                              (getf entry :title) (getf entry :detail)))
                      (problems-entries))
        before)
    ;; change every string and every entry of the input, then the list itself
    (dolist (entry entries)
      (fill (getf entry :type) #\X)
      (fill (getf entry :code) #\X)
      (fill (getf entry :title) #\X)
      (fill (getf entry :detail) #\X)
      (setf (getf entry :status) 999))
    (setf (car entries) nil)
    (setf (cdr entries) nil)
    (is equal before (problems-snapshot catalog))
    (true (find-catalog-entry catalog "conflict"))))

(define-test problems-strings-from-a-catalog-are-fresh
  (let* ((catalog (problems-catalog))
         (entry (find-catalog-entry catalog "conflict")))
    (fill (entry-type entry) #\X)
    (fill (entry-code entry) #\X)
    (fill (entry-title entry) #\X)
    (fill (entry-detail entry) #\X)
    (is equal '("urn:kcs:konbini:problem:conflict" "conflict" 409 "Conflict"
                "The request conflicts with the current state.")
        (list (entry-type entry) (entry-code entry) (entry-status entry)
              (entry-title entry) (entry-detail entry)))
    (setf (car (catalog-entries catalog)) nil)
    (is = 19 (length (catalog-entries catalog)))
    (true (catalog-entry? (first (catalog-entries catalog))))
    (true (find-catalog-entry catalog "conflict"))))

(define-test problems-the-catalog-lists-its-entries-in-order
  (is equal (mapcar (lambda (entry) (getf entry :code)) (problems-entries))
      (mapcar #'entry-code (catalog-entries (problems-catalog)))))

(define-test problems-find-catalog-entry
  (let ((catalog (problems-catalog)))
    (is equal "validation_error" (entry-code (find-catalog-entry catalog "validation_error")))
    (is equal 422 (entry-status (find-catalog-entry catalog "validation_error")))
    (is equal "internal_error" (entry-code (find-catalog-entry catalog "internal_error")))
    (false (find-catalog-entry catalog "Validation_error"))
    (false (find-catalog-entry catalog "validation-error"))
    (false (find-catalog-entry catalog ""))
    (is equal "conflict" (entry-code (find-catalog-entry catalog (copy-seq "conflict"))))
    (is eq :type-error (problems-signal (lambda () (find-catalog-entry catalog 5))))
    (is eq :type-error (problems-signal (lambda () (find-catalog-entry :catalog "conflict"))))))

;;; Validation issues

(define-test problems-an-issue-keeps-what-it-was-given-in-fresh-strings
  (let* ((code (copy-seq "invalid_url")) (detail (copy-seq "Bad."))
         (pointer (copy-seq "/url"))
         (issue (make-validation-issue :body code detail :pointer pointer)))
    (fill code #\X) (fill detail #\X) (fill pointer #\X)
    (is equal '(:body "/url" nil "invalid_url" "Bad.") (problems-issue-summary issue))
    (fill (issue-code issue) #\X) (fill (issue-detail issue) #\X) (fill (issue-pointer issue) #\X)
    (is equal '(:body "/url" nil "invalid_url" "Bad.") (problems-issue-summary issue)))
  (let* ((parameter (copy-seq "limit"))
         (issue (make-validation-issue :query "too_big" "Big." :parameter parameter)))
    (fill parameter #\X)
    (is equal '(:query nil "limit" "too_big" "Big.") (problems-issue-summary issue))
    (fill (issue-parameter issue) #\X)
    (is equal "limit" (issue-parameter issue))))

(define-test problems-each-location-of-an-issue
  (is equal '(:body nil nil "c" "d")
      (problems-issue-summary (make-validation-issue :body "c" "d")))
  (is equal '(:body "" nil "c" "d")
      (problems-issue-summary (make-validation-issue :body "c" "d" :pointer "")))
  (is equal '(:body "/a/b" nil "c" "d")
      (problems-issue-summary (make-validation-issue :body "c" "d" :pointer "/a/b")))
  (dolist (location '(:path :query :header))
    (is equal (list location nil "id" "c" "d")
        (problems-issue-summary (make-validation-issue location "c" "d" :parameter "id")))
    (true (validation-issue? (make-validation-issue location "c" "d" :parameter "id")))))

(define-test problems-an-issue-refuses-each-reason
  (is equal '(:problem-invalid :bad-issue-code) (problems-issue-fault :body "Bad" "d"))
  (is equal '(:problem-invalid :bad-issue-code) (problems-issue-fault :body "" "d"))
  (is equal '(:problem-invalid :bad-issue-code) (problems-issue-fault :body "a-b" "d"))
  (is equal '(:problem-invalid :bad-issue-detail) (problems-issue-fault :body "c" ""))
  (dolist (text (problems-dirty-texts))
    (is equal '(:problem-invalid :bad-issue-detail) (problems-issue-fault :body "c" text)))
  (dolist (location '(:path :query :header))
    (is equal '(:problem-invalid :pointer-outside-body)
        (problems-issue-fault location "c" "d" :pointer "/a" :parameter "p")))
  (is equal '(:problem-invalid :parameter-in-body)
      (problems-issue-fault :body "c" "d" :parameter "p"))
  (dolist (location '(:path :query :header))
    (is equal '(:problem-invalid :parameter-missing) (problems-issue-fault location "c" "d")))
  (is equal '(:problem-invalid :bad-pointer) (problems-issue-fault :body "c" "d" :pointer "a"))
  (dolist (text (problems-dirty-texts))
    (is equal '(:problem-invalid :bad-pointer)
        (problems-issue-fault :body "c" "d" :pointer (concatenate 'string "/" text))))
  (dolist (location '(:path :query :header))
    (is equal '(:problem-invalid :bad-parameter)
        (problems-issue-fault location "c" "d" :parameter ""))
    (dolist (text (problems-dirty-texts))
      (is equal '(:problem-invalid :bad-parameter)
          (problems-issue-fault location "c" "d" :parameter text)))))

(define-test problems-an-issue-refuses-in-the-stated-order
  (is equal '(:problem-invalid :bad-issue-code) (problems-issue-fault :path "Bad" "" :pointer "a"))
  (is equal '(:problem-invalid :bad-issue-detail) (problems-issue-fault :path "c" "" :pointer "a"))
  (is equal '(:problem-invalid :pointer-outside-body)
      (problems-issue-fault :path "c" "d" :pointer "a" :parameter ""))
  (is equal '(:problem-invalid :parameter-in-body)
      (problems-issue-fault :body "c" "d" :pointer "a" :parameter ""))
  (is equal '(:problem-invalid :parameter-missing) (problems-issue-fault :query "c" "d"))
  (is equal '(:problem-invalid :bad-pointer)
      (problems-issue-fault :body "c" "d" :pointer "a"))
  ;; a bad pointer is found before a bad parameter can be (they never meet in one issue)
  (is equal '(:problem-invalid :bad-parameter)
      (problems-issue-fault :header "c" "d" :parameter "")))

(define-test problems-the-json-pointer-rule
  (dolist (good '("" "/" "/a" "/a/b" "/a~0b~1c" "/~0" "/~1" "//" "/a~01" "/é"))
    (is eq :issue (problems-issue-fault :body "c" "d" :pointer good)))
  (dolist (bad '("a" "/a~" "/a~2" "~" "~0" "/~" "/a~~0" "/a~a" " /a" "x/a" "/~ 0"))
    (is equal '(:problem-invalid :bad-pointer) (problems-issue-fault :body "c" "d" :pointer bad))))

(define-test problems-an-issue-checks-the-types-of-its-arguments
  (is eq :type-error (problems-issue-fault :cookie "c" "d" :parameter "p"))
  (is eq :type-error (problems-issue-fault "body" "c" "d"))
  (is eq :type-error (problems-issue-fault :body 5 "d"))
  (is eq :type-error (problems-issue-fault :body "c" nil))
  (is eq :type-error (problems-issue-fault :body "c" "d" :pointer 5))
  (is eq :type-error (problems-issue-fault :query "c" "d" :parameter 5)))

;;; The Problem

(define-test problems-a-problem-is-made-from-its-catalog-entry
  (let ((problem (make-problem (problems-catalog) "validation_error" *problems-id*)))
    (true (problem? problem))
    (is equal "urn:kcs:konbini:problem:validation-error" (problem-type problem))
    (is equal "Request validation failed" (problem-title problem))
    (is = 422 (problem-status problem))
    (is equal "One or more request values are invalid." (problem-detail problem))
    (is equal "urn:kcs:konbini:request:01993d50-c5e7-7fd0-8eb1-5cf5ce52e6c7"
        (problem-instance problem))
    (is equal "validation_error" (problem-code problem))
    (is equal *problems-id* (problem-request-id problem))
    (is equal '() (problem-issues problem))))

(define-test problems-a-given-detail-replaces-the-default
  (is equal "Mine."
      (problem-detail (make-problem (problems-catalog) "conflict" *problems-id* :detail "Mine.")))
  (is equal "The request conflicts with the current state."
      (problem-detail (make-problem (problems-catalog) "conflict" *problems-id* :detail nil))))

(define-test problems-a-problem-keeps-nothing-of-its-arguments
  (let* ((id (copy-seq *problems-id*)) (detail (copy-seq "Mine."))
         (issue (make-validation-issue :body "c" "d" :pointer "/a"))
         (issues (list issue))
         (problem (make-problem (problems-catalog) "conflict" id :detail detail :issues issues)))
    (fill id #\X) (fill detail #\X) (setf (car issues) nil)
    (is equal *problems-id* (problem-request-id problem))
    (is equal "Mine." (problem-detail problem))
    (is = 1 (length (problem-issues problem)))
    (fill (problem-request-id problem) #\X) (fill (problem-detail problem) #\X)
    (fill (problem-type problem) #\X) (fill (problem-title problem) #\X)
    (fill (problem-code problem) #\X) (fill (problem-instance problem) #\X)
    (setf (car (problem-issues problem)) nil)
    (is equal (list *problems-id* "Mine." "urn:kcs:konbini:problem:conflict" "Conflict"
                    "conflict" "urn:kcs:konbini:request:01993d50-c5e7-7fd0-8eb1-5cf5ce52e6c7")
        (list (problem-request-id problem) (problem-detail problem) (problem-type problem)
              (problem-title problem) (problem-code problem) (problem-instance problem)))
    (true (first (problem-issues problem)))))

(define-test problems-a-problem-refuses-each-reason
  (let ((catalog (problems-catalog)))
    (is equal '(:problem-invalid :unknown-code)
        (problems-problem-fault catalog "nope" *problems-id*))
    (is equal '(:problem-invalid :unknown-code)
        (problems-problem-fault catalog "Conflict" *problems-id*))
    (dolist (bad (list "" "01993d50-c5e7-7fd0-8eb1-5cf5ce52e6c" "01993D50-C5E7-7FD0-8EB1-5CF5CE52E6C7"
                       "01993d50-c5e7-4fd0-8eb1-5cf5ce52e6c7" "01993d50-c5e7-7fd0-0eb1-5cf5ce52e6c7"
                       "not an id"))
      (is equal '(:problem-invalid :bad-request-id)
          (problems-problem-fault catalog "conflict" bad)))
    (dolist (bad (cons "" (problems-dirty-texts)))
      (is equal '(:problem-invalid :bad-detail)
          (problems-problem-fault catalog "conflict" *problems-id* :detail bad)))
    ;; the stated order
    (is equal '(:problem-invalid :unknown-code)
        (problems-problem-fault catalog "nope" "bad" :detail ""))
    (is equal '(:problem-invalid :bad-request-id)
        (problems-problem-fault catalog "conflict" "bad" :detail ""))))

(define-test problems-a-problem-checks-the-types-of-its-arguments
  (let ((catalog (problems-catalog))
        (circular (list (make-validation-issue :body "c" "d"))))
    (setf (cdr circular) circular)
    (is eq :type-error (problems-problem-fault :catalog "conflict" *problems-id*))
    (is eq :type-error (problems-problem-fault catalog :conflict *problems-id*))
    (is eq :type-error (problems-problem-fault catalog "conflict" 5))
    (is eq :type-error (problems-problem-fault catalog "conflict" *problems-id* :detail 5))
    (is eq :type-error (problems-problem-fault catalog "conflict" *problems-id* :issues :x))
    (is eq :type-error (problems-problem-fault catalog "conflict" *problems-id* :issues '(5)))
    (is eq :type-error (problems-problem-fault catalog "conflict" *problems-id*
                                               :issues (cons (make-validation-issue :body "c" "d") 5)))
    (is eq :type-error
        (problems-within-a-second
         (lambda ()
           (problems-problem-fault catalog "conflict" *problems-id* :issues circular))))))

(define-test problems-issues-are-sorted-by-location-first
  (is equal '(:body :path :query :header)
      (mapcar #'first
              (problems-sorted-summaries
               (list (problems-issue :header "a") (problems-issue :query "a")
                     (problems-issue :path "a") (problems-issue :body "/a")))))
  ;; location outranks a smaller key
  (is equal '(:body :header)
      (mapcar #'first (problems-sorted-summaries
                       (list (problems-issue :header "a") (problems-issue :body "/z"))))))

(define-test problems-an-issue-with-no-pointer-comes-first
  (let ((whole (make-validation-issue :body "z_code" "z"))
        (root (make-validation-issue :body "a_code" "a" :pointer "")))
    (is equal '(nil "" "/a")
        (mapcar #'second
                (problems-sorted-summaries (list root (problems-issue :body "/a") whole))))
    (is equal '(nil "")
        (mapcar #'second (problems-sorted-summaries (list root whole))))))

(define-test problems-issues-are-sorted-by-pointer-in-code-point-order
  (is equal '("" "/B" "/a" "/a/b" "/a~0" "/b")
      (mapcar #'second
              (problems-sorted-summaries
               (mapcar (lambda (p) (problems-issue :body p))
                       '("/b" "/a/b" "" "/a" "/B" "/a~0")))))
  (is equal '("A" "a" "ab" "b")
      (mapcar #'third
              (problems-sorted-summaries
               (mapcar (lambda (p) (problems-issue :query p)) '("b" "ab" "a" "A"))))))

(define-test problems-pointer-outranks-code-and-code-outranks-detail
  (is equal '(("/a" "z_code") ("/b" "a_code"))
      (mapcar (lambda (s) (list (second s) (fourth s)))
              (problems-sorted-summaries
               (list (problems-issue :body "/b" "a_code") (problems-issue :body "/a" "z_code")))))
  (is equal '("a_code" "b_code")
      (mapcar #'fourth
              (problems-sorted-summaries
               (list (problems-issue :body "/a" "b_code" "a") (problems-issue :body "/a" "a_code" "b")))))
  (is equal '("a" "b" "c")
      (mapcar #'fifth
              (problems-sorted-summaries
               (list (problems-issue :body "/a" "a_code" "c") (problems-issue :body "/a" "a_code" "a")
                     (problems-issue :body "/a" "a_code" "b")))))
  ;; the same key in different locations is not a tie
  (is equal '(:path :query)
      (mapcar #'first
              (problems-sorted-summaries
               (list (problems-issue :query "a" "a_code") (problems-issue :path "a" "z_code"))))))

(defun problems-issue-key (issue)
  "An oracle for the order: location rank, absent first, key, code, detail."
  (let ((key (or (issue-pointer issue) (issue-parameter issue))))
    (list (position (issue-location issue) +issue-locations+) (if key 1 0) (or key "")
          (issue-code issue) (issue-detail issue))))

(defun problems-key<= (left right)
  "True when the key LEFT is not after the key RIGHT."
  (cond ((null left) t)
        ((and (numberp (first left)) (/= (first left) (first right))) (< (first left) (first right)))
        ((and (stringp (first left)) (string< (first left) (first right))) t)
        ((and (stringp (first left)) (string< (first right) (first left))) nil)
        (t (problems-key<= (rest left) (rest right)))))

(defun problems-generated-issue (number)
  "The issue NUMBER, 0 to 383, stands for: a location, a key, a code, a detail."
  (let ((location (nth (mod number 4) +issue-locations+))
        (k (mod (floor number 4) 8))
        (code (mod (floor number 32) 3))
        (detail (mod (floor number 96) 4)))
    (let ((pointers #("" "/a" "/a/b" "/B" "/b" "/a~0" "/é"))
          (parameters #("a" "b" "A" "ab" "é" "a b" "z")))
      (if (eq location :body)
          (make-validation-issue :body (aref #("a_code" "b_code" "a1") code)
                                 (aref #("x" "y" "xy" "X") detail)
                                 :pointer (and (< k 7) (aref pointers k)))
          (make-validation-issue location (aref #("a_code" "b_code" "a1") code)
                                 (aref #("x" "y" "xy" "X") detail)
                                 :parameter (aref parameters (mod k 7)))))))

(define-test problems-issues-come-out-in-the-stated-order-whatever-the-order-given
  (true (check-property
         "issue order"
         (gen-list (gen-integer 0 383) 12)
         (lambda (numbers)
           (let* ((issues (mapcar #'problems-generated-issue numbers))
                  (forward (problems-sorted-summaries issues))
                  (backward (problems-sorted-summaries (reverse issues)))
                  (rotated (problems-sorted-summaries (and issues (append (cdr issues) (list (car issues))))))
                  (sorted (problem-issues (make-problem (problems-catalog) "conflict" *problems-id*
                                                        :issues issues))))
             (and (equal forward backward)
                  (or (null issues) (equal forward rotated))
                  (= (length forward) (length issues))
                  (every #'problems-key<=
                         (mapcar #'problems-issue-key sorted)
                         (mapcar #'problems-issue-key (rest sorted)))))))))

;;; The JSON of a Problem

(defun problems-member-names (object)
  (mapcar #'car (konbini.lib.json:json-object-members object)))

(defun problems-worked-example ()
  "ADR 0003's representative validation response."
  (make-problem (problems-catalog) "validation_error" *problems-id*
                :issues (list (make-validation-issue
                               :body "invalid_url" "Must be an absolute HTTP or HTTPS URL."
                               :pointer "/url"))))

(define-test problems-the-worked-example-is-the-text-of-the-adr
  (is string=
      "{\"type\":\"urn:kcs:konbini:problem:validation-error\",\"title\":\"Request validation failed\",\"status\":422,\"detail\":\"One or more request values are invalid.\",\"instance\":\"urn:kcs:konbini:request:01993d50-c5e7-7fd0-8eb1-5cf5ce52e6c7\",\"code\":\"validation_error\",\"request_id\":\"01993d50-c5e7-7fd0-8eb1-5cf5ce52e6c7\",\"errors\":[{\"location\":\"body\",\"pointer\":\"/url\",\"code\":\"invalid_url\",\"detail\":\"Must be an absolute HTTP or HTTPS URL.\"}]}"
      (problems-body (problems-worked-example))))

(define-test problems-the-json-of-a-problem-has-its-members-in-order
  (let ((json (problem-json (make-problem (problems-catalog) "conflict" *problems-id*))))
    (true (konbini.lib.json:json-object? json))
    (is equal '("type" "title" "status" "detail" "instance" "code" "request_id")
        (problems-member-names json))
    (is eql 409 (konbini.lib.json:json-object-get json "status"))
    (is equal "urn:kcs:konbini:request:01993d50-c5e7-7fd0-8eb1-5cf5ce52e6c7"
        (konbini.lib.json:json-object-get json "instance"))
    (is equal *problems-id* (konbini.lib.json:json-object-get json "request_id"))
    (is equal "conflict" (konbini.lib.json:json-object-get json "code"))
    (is equal "The request conflicts with the current state."
        (konbini.lib.json:json-object-get json "detail"))))

(define-test problems-errors-appear-only-when-there-are-issues
  (let* ((with (problem-json (problems-worked-example)))
         (errors (konbini.lib.json:json-object-get with "errors")))
    (is equal '("type" "title" "status" "detail" "instance" "code" "request_id" "errors")
        (problems-member-names with))
    (true (konbini.lib.json:json-array? errors))
    (is = 1 (length errors)))
  (false (nth-value 1 (konbini.lib.json:json-object-get
                       (problem-json (make-problem (problems-catalog) "validation_error"
                                                   *problems-id* :issues '()))
                       "errors"))))

(define-test problems-an-issue-has-its-members-in-order
  (let* ((issues (list (make-validation-issue :body "a_code" "d")
                       (make-validation-issue :body "b_code" "d" :pointer "")
                       (make-validation-issue :body "c_code" "d" :pointer "/p")
                       (make-validation-issue :path "d_code" "d" :parameter "id")
                       (make-validation-issue :query "e_code" "d" :parameter "q")
                       (make-validation-issue :header "f_code" "d" :parameter "If-Match")))
         (errors (konbini.lib.json:json-object-get
                  (problem-json (make-problem (problems-catalog) "validation_error" *problems-id*
                                              :issues (reverse issues)))
                  "errors")))
    (is equal '(("location" "code" "detail")
                ("location" "pointer" "code" "detail")
                ("location" "pointer" "code" "detail")
                ("location" "parameter" "code" "detail")
                ("location" "parameter" "code" "detail")
                ("location" "parameter" "code" "detail"))
        (map 'list #'problems-member-names errors))
    (is equal '("body" "body" "body" "path" "query" "header")
        (map 'list (lambda (issue) (konbini.lib.json:json-object-get issue "location")) errors))
    (is equal '("a_code" "b_code" "c_code" "d_code" "e_code" "f_code")
        (map 'list (lambda (issue) (konbini.lib.json:json-object-get issue "code")) errors))))

(define-test problems-the-json-of-a-problem-is-new-each-time
  (let ((problem (problems-worked-example)))
    (false (eq (problem-json problem) (problem-json problem)))
    (is string= (problems-body problem) (problems-body problem))))

;;; The invariant: a Problem that exists can be written

(defun problems-splice (text dirty)
  "TEXT with DIRTY put in the middle."
  (let ((middle (floor (length text) 2)))
    (concatenate 'string (subseq text 0 middle) dirty (subseq text middle))))

(defun problems-pointer-of (text)
  "The JSON Pointer to a member named TEXT of the document."
  (with-output-to-string (out)
    (write-char #\/ out)
    (map nil (lambda (char)
               (case char
                 (#\~ (write-string "~0" out))
                 (#\/ (write-string "~1" out))
                 (t (write-char char out))))
         text)))

(define-test problems-a-problem-that-exists-can-be-written
  (true (check-property
         "a Problem can be written"
         (gen-list (gen-text 12) 8)
         (lambda (texts)
           (let* ((issues (mapcar (lambda (text)
                                    (make-validation-issue :body "c" (if (zerop (length text)) "x" text)
                                                           :pointer (problems-pointer-of text)))
                                  texts))
                  (problem (make-problem (problems-catalog) "validation_error" *problems-id*
                                         :detail (and texts (not (zerop (length (first texts))))
                                                      (first texts))
                                         :issues issues))
                  (body (problems-body problem)))
             (and (stringp body)
                  (let ((parsed (konbini.lib.json:parse-json
                                 (sb-ext:string-to-octets body :external-format :utf-8))))
                    (konbini.lib.json:json-value? parsed)))))))
  (true (check-property
         "a text WRITE-JSON refuses is never a Problem"
         (gen-tuple (gen-text 10) (gen-integer 0 (1- (length (problems-dirty-texts)))))
         (lambda (spec)
           (let* ((text (first spec))
                  (dirty (problems-splice text (nth (second spec) (problems-dirty-texts)))))
             (and (equal '(:problem-invalid :bad-detail)
                         (problems-problem-fault (problems-catalog) "conflict" *problems-id*
                                                 :detail dirty))
                  (equal '(:problem-invalid :bad-issue-detail)
                         (problems-issue-fault :body "c" dirty))
                  (equal '(:problem-invalid :bad-pointer)
                         (problems-issue-fault :body "c" "d" :pointer (concatenate 'string "/" dirty)))
                  (equal '(:problem-invalid :bad-parameter)
                         (problems-issue-fault :query "c" "d" :parameter dirty))))))))

;;; The generic 500

(define-condition problems-hush-condition (error)
  ((secret :initarg :secret :reader problems-hush-secret))
  (:report (lambda (condition stream)
             (format stream "hush-secret ~A" (problems-hush-secret condition)))))

(define-test problems-the-generic-500-carries-nothing-of-the-condition
  (let* ((catalog (problems-catalog))
         (hush (make-condition 'problems-hush-condition :secret "hush-secret-slot"))
         (problem (unexpected-condition-problem catalog hush *problems-id*))
         (body (problems-body problem)))
    (is = 500 (problem-status problem))
    (is equal "internal_error" (problem-code problem))
    (is equal "The server could not complete the request." (problem-detail problem))
    (false (search "hush" body :test #'char-equal))
    (false (search "secret" body :test #'char-equal))
    (false (search (symbol-name 'problems-hush-condition) body :test #'char-equal))
    (false (search (princ-to-string hush) body))
    (false (search "konbini.lib" body :test #'char-equal))
    ;; the same text for any condition at all
    (is string= body
        (problems-body (unexpected-condition-problem catalog (make-condition 'simple-error
                                                                             :format-control "other")
                                                     *problems-id*)))
    (is string= body (problems-body (make-problem catalog "internal_error" *problems-id*)))
    (is equal '() (problem-issues problem))))

(define-test problems-the-generic-500-checks-its-arguments
  (let ((catalog (problems-catalog)) (condition (make-condition 'simple-error)))
    (is eq :type-error
        (problems-signal (lambda () (unexpected-condition-problem catalog "text" *problems-id*))))
    (is eq :type-error
        (problems-signal (lambda () (unexpected-condition-problem catalog nil *problems-id*))))
    (is equal '(:problem-invalid :bad-request-id)
        (problems-signal (lambda () (unexpected-condition-problem catalog condition "bad"))))
    (is eq :type-error
        (problems-signal (lambda () (unexpected-condition-problem nil condition *problems-id*))))))

;;; The shared outcomes

(define-test problems-each-shared-outcome-has-its-problem-code
  (is equal '(:subject-deleted :validation-failed :revision-precondition-failed
              :idempotency-key-reused :unchanged)
      +shared-outcomes+)
  (is equal "unauthorized" (outcome-problem-code :subject-deleted))
  (is equal "validation_error" (outcome-problem-code :validation-failed))
  (is equal "precondition_failed" (outcome-problem-code :revision-precondition-failed))
  (is equal "idempotency_key_reused" (outcome-problem-code :idempotency-key-reused))
  (false (outcome-problem-code :unchanged))
  (dolist (other '(:found :nope nil "unchanged" 5))
    (is eq :type-error (problems-signal (lambda () (outcome-problem-code other))))))

(define-test problems-the-outcome-codes-are-fresh-strings
  (fill (outcome-problem-code :subject-deleted) #\X)
  (fill (outcome-problem-code :validation-failed) #\X)
  (fill (outcome-problem-code :revision-precondition-failed) #\X)
  (fill (outcome-problem-code :idempotency-key-reused) #\X)
  (fill (route-answer-problem-code :not-found) #\X)
  (fill (route-answer-problem-code :method-not-allowed) #\X)
  (is equal '("unauthorized" "validation_error" "precondition_failed" "idempotency_key_reused"
              "not_found" "method_not_allowed")
      (list (outcome-problem-code :subject-deleted) (outcome-problem-code :validation-failed)
            (outcome-problem-code :revision-precondition-failed)
            (outcome-problem-code :idempotency-key-reused)
            (route-answer-problem-code :not-found)
            (route-answer-problem-code :method-not-allowed))))

(define-test problems-each-shared-outcome-comes-out-through-the-catalog
  (let ((catalog (problems-catalog)))
    (dolist (case '((:subject-deleted 401 "unauthorized")
                    (:validation-failed 422 "validation_error")
                    (:revision-precondition-failed 412 "precondition_failed")
                    (:idempotency-key-reused 409 "idempotency_key_reused")))
      (let ((problem (outcome-problem catalog (first case) *problems-id*)))
        (is = (second case) (problem-status problem))
        (is equal (third case) (problem-code problem))
        (is equal (problem-type problem)
            (problem-type (make-problem catalog (third case) *problems-id*)))))
    (let ((problem (outcome-problem catalog :validation-failed *problems-id*
                                    :detail "Mine."
                                    :issues (list (make-validation-issue :query "c" "d"
                                                                         :parameter "q")))))
      (is equal "Mine." (problem-detail problem))
      (is = 1 (length (problem-issues problem))))))

(define-test problems-the-unchanged-outcome-has-no-problem
  (is equal '(:problem-invalid :outcome-without-problem)
      (problems-signal (lambda () (outcome-problem (problems-catalog) :unchanged *problems-id*))))
  ;; before anything else is checked
  (is equal '(:problem-invalid :outcome-without-problem)
      (problems-signal (lambda () (outcome-problem nil :unchanged "bad" :detail 5 :issues :x))))
  (is eq :type-error
      (problems-signal (lambda () (outcome-problem (problems-catalog) :found *problems-id*))))
  (is equal '(:problem-invalid :bad-request-id)
      (problems-signal (lambda () (outcome-problem (problems-catalog) :subject-deleted "bad")))))

(define-test problems-a-refusal-of-find-route-has-its-problem-code
  (is equal "not_found" (route-answer-problem-code :not-found))
  (is equal "method_not_allowed" (route-answer-problem-code :method-not-allowed))
  (dolist (other '(:found nil "not_found" 5))
    (is eq :type-error (problems-signal (lambda () (route-answer-problem-code other))))))

(define-test problems-the-constants-of-problems
  (is equal "urn:kcs:konbini:problem:" +problem-type-prefix+)
  (is equal "urn:kcs:konbini:request:" +request-instance-prefix+)
  (is equal "application/problem+json" +problem-media-type+)
  (is equal '(:body :path :query :header) +issue-locations+)
  (is equal '(400 401 404 405 406 409 412 413 415 422 422 428 500)
      (mapcar #'cdr +required-problems+))
  (is equal '(("malformed_request" . 400) ("unauthorized" . 401) ("not_found" . 404)
              ("method_not_allowed" . 405) ("not_acceptable" . 406)
              ("idempotency_key_reused" . 409) ("precondition_failed" . 412)
              ("payload_too_large" . 413) ("unsupported_media_type" . 415)
              ("validation_error" . 422) ("invalid_cursor" . 422) ("precondition_required" . 428)
              ("internal_error" . 500))
      +required-problems+)
  (is equal '(:subject-deleted :validation-failed :revision-precondition-failed
              :idempotency-key-reused :unchanged)
      +shared-outcomes+))

;;; Added after the read-only review: each pins a defect the review planted
;;; and no test caught.

(define-test problems-a-type-with-another-prefix-is-refused
  ;; the code is right and so is the end of the type: only the prefix is wrong
  (dolist (type '("conflict" "urn:kcs:konbini:problems:conflict"
                  "urn:kcs:konbini:problem:x-conflict" "urn:kcs:konbini:problemconflict"
                  "URN:KCS:KONBINI:PROBLEM:conflict" " urn:kcs:konbini:problem:conflict"))
    (is equal '(:type-code-mismatch 7 "conflict")
        (problems-catalog-fault
         (problems-with-entry 7 (list :type type :code "conflict" :status 409
                                      :title "Conflict" :detail "A conflict."))))))

(define-test problems-an-entry-that-repeats-a-key-or-ends-on-one-is-malformed
  ;; nothing else is wrong with these two: only the shape decides
  (is equal '(:entry-malformed 7 nil)
      (problems-catalog-fault
       (problems-with-entry 7 (list :type "urn:kcs:konbini:problem:conflict" :code "conflict"
                                    :status 409 :title "Conflict" :title "Conflict"))))
  (is equal '(:entry-malformed 7 nil)
      (problems-catalog-fault
       (problems-with-entry 7 (list :type "urn:kcs:konbini:problem:conflict" :code "conflict"
                                    :status 409 :title "Conflict" :detail)))))

(define-test problems-a-pointer-fault-after-an-escape-is-seen
  (dolist (bad '("/~0~2" "/~1~" "/~0~" "/a~1~x" "/~1~~"))
    (is equal '(:problem-invalid :bad-pointer) (problems-issue-fault :body "c" "d" :pointer bad)))
  (dolist (good '("/~0~1" "/~1~0x" "/~0~0~0"))
    (is eq :issue (problems-issue-fault :body "c" "d" :pointer good))))

(define-test problems-a-pointer-outside-the-body-is-said-before-a-missing-parameter
  (dolist (location '(:path :query :header))
    (is equal '(:problem-invalid :pointer-outside-body)
        (problems-issue-fault location "c" "d" :pointer "/a"))))

(define-test problems-a-shared-outcome-s-body-is-the-body-of-its-code
  ;; ADR 0003: subject-deleted is the same 401 as any other; nothing in the
  ;; body tells them apart
  (let ((catalog (problems-catalog)))
    (dolist (pair '((:subject-deleted . "unauthorized")
                    (:validation-failed . "validation_error")
                    (:revision-precondition-failed . "precondition_failed")
                    (:idempotency-key-reused . "idempotency_key_reused")))
      (is equal (problems-body (make-problem catalog (cdr pair) *problems-id*))
          (problems-body (outcome-problem catalog (car pair) *problems-id*)))
      (false (search "deleted" (problems-body (outcome-problem catalog (car pair) *problems-id*)))))))

(define-condition problems-quiet-notice (condition) ())

(define-test problems-the-generic-500-takes-any-condition
  (let* ((catalog (problems-catalog))
         (expected (problems-body (make-problem catalog "internal_error" *problems-id*))))
    (dolist (condition (list (make-condition 'problems-quiet-notice)
                             (make-condition 'simple-warning :format-control "w")
                             (make-condition 'storage-condition)
                             (make-condition 'simple-error :format-control "e")))
      (is equal expected
          (problems-body (unexpected-condition-problem catalog condition *problems-id*))))))

(define-test problems-every-code-the-library-answers-with-is-required
  (let ((required (mapcar #'car +required-problems+)))
    (dolist (outcome (remove :unchanged +shared-outcomes+))
      (true (member (outcome-problem-code outcome) required :test #'string=)))
    (dolist (answer '(:not-found :method-not-allowed))
      (true (member (route-answer-problem-code answer) required :test #'string=)))
    (true (member (problem-code (unexpected-condition-problem
                                 (problems-catalog) (make-condition 'simple-error) *problems-id*))
                  required :test #'string=))
    ;; the five codes RUN-REQUEST-STAGES answers with itself (WP8)
    (dolist (code '("malformed_request" "not_acceptable" "payload_too_large"
                    "unsupported_media_type" "precondition_required"))
      (true (member code required :test #'string=)))
    ;; and nothing is required that the library does not answer with: the
    ;; four outcomes, the two routing answers, the generic 500, the five and the
    ;; invalid_cursor of READ-PAGE-REQUEST (WP15)
    (is = 13 (length required))
    (is = 13 (length (remove-duplicates
                      (append (mapcar #'outcome-problem-code
                                      (remove :unchanged +shared-outcomes+))
                              (mapcar #'route-answer-problem-code
                                      '(:not-found :method-not-allowed))
                              (list "internal_error" "invalid_cursor" "malformed_request"
                                    "not_acceptable" "payload_too_large" "unsupported_media_type"
                                    "precondition_required"))
                      :test #'string=)))
    (is equal (sort (copy-list required) #'string<)
        (sort (remove-duplicates
               (append (mapcar #'outcome-problem-code (remove :unchanged +shared-outcomes+))
                       (mapcar #'route-answer-problem-code '(:not-found :method-not-allowed))
                       (list "internal_error" "invalid_cursor" "malformed_request"
                             "not_acceptable" "payload_too_large" "unsupported_media_type"
                             "precondition_required"))
               :test #'string=)
              #'string<))))

(define-test problems-printed-values-show-no-text-of-a-request
  ;; a TYPE-ERROR's report prints its argument, and a log may print a value:
  ;; neither shows an issue's texts or a request identifier
  (let* ((issue (make-validation-issue :query "hush_code" "hush detail" :parameter "hush_name"))
         (problem (make-problem (problems-catalog) "validation_error" *problems-id*
                                :detail "hush problem detail" :issues (list issue)))
         (texts (list (prin1-to-string issue) (princ-to-string issue)
                      (prin1-to-string problem) (princ-to-string problem)
                      (prin1-to-string (list issue issue))
                      (handler-case (progn (make-problem (problems-catalog) "conflict"
                                                         *problems-id* :issues (list issue 5))
                                           "no error")
                        (type-error (condition) (princ-to-string condition))))))
    (dolist (text texts)
      (false (search "hush" text))
      (false (search *problems-id* text)))
    (is string= "#<VALIDATION-ISSUE QUERY>" (prin1-to-string issue))
    (is string= "#<PROBLEM validation_error>" (prin1-to-string problem))
    (is string= "#<CATALOG-ENTRY conflict>"
        (prin1-to-string (find-catalog-entry (problems-catalog) "conflict")))
    (is string= "#<PROBLEM-CATALOG of 19>" (prin1-to-string (problems-catalog)))))

;;; A capability's own problems (Phase 3, WP8; ADR 0003, "Error catalog
;;; ownership")

(defun problems-extended (owner &rest entries)
  (extend-problem-catalog (problems-catalog) owner entries))

(define-test problems-an-owned-problem-is-in-the-extended-catalog-with-its-owner
  (let* ((shared (problems-catalog))
         (own (problems-entry "last_admin" 409 "Last administrator" "One must remain."))
         (catalog (extend-problem-catalog shared "accounts" (list own)))
         (entry (find-catalog-entry catalog "last_admin")))
    (true entry)
    (when entry
      (is equal "accounts" (entry-owner entry))
      (is equal '("urn:kcs:konbini:problem:last-admin" "last_admin" 409 "Last administrator"
                  "One must remain.")
          (list (entry-type entry) (entry-code entry) (entry-status entry) (entry-title entry)
                (entry-detail entry)))
      (is = 409 (problem-status (make-problem catalog "last_admin"
                                              "01890a5d-ac96-774b-bcce-b302099a8057"))))
    ;; what was shared stays so, and the catalog given is as it was
    (is eq nil (entry-owner (find-catalog-entry catalog "conflict")))
    (is equal (append (mapcar #'entry-code (catalog-entries shared)) '("last_admin"))
        (mapcar #'entry-code (catalog-entries catalog)))
    (is eq nil (find-catalog-entry shared "last_admin"))))

(define-test problems-an-owned-problem-takes-no-code-that-is-taken
  (flet ((fault (thunk)
           (handler-case (progn (funcall thunk) :accepted)
             (catalog-invalid (condition)
               (list (catalog-invalid-reason condition) (catalog-invalid-position condition)
                     (catalog-invalid-code condition))))))
    (let ((own (problems-entry "last_admin" 409 "T" "D")))
      (is equal '(:duplicate-code 1 "conflict")
          (fault (lambda ()
                   (problems-extended "accounts" own (problems-entry "conflict" 409 "T" "D")))))
      (is equal '(:duplicate-code 1 "last_admin")
          (fault (lambda () (problems-extended "accounts" own own))))
      (is equal '(:duplicate-code 0 "last_admin")
          (fault (lambda ()
                   (extend-problem-catalog (problems-extended "accounts" own) "archives"
                                           (list own)))))
      (is equal '(:bad-status 0 "last_admin")
          (fault (lambda ()
                   (problems-extended "accounts" (problems-entry "last_admin" 200 "T" "D")))))
      (is equal '(:not-a-list nil nil)
          (fault (lambda () (extend-problem-catalog (problems-catalog) "accounts" 7))))))
  (fail (extend-problem-catalog (problems-catalog) nil '()) type-error)
  (fail (extend-problem-catalog (problems-catalog) "" '()) type-error)
  (fail (extend-problem-catalog 1 "accounts" '()) type-error))

;;; Extension members of an owned problem (Phase 3, WP8; RFC 9457, section 3.2)

(defun problems-owned (members)
  "A catalog whose code artifact_made, of accounts, declares MEMBERS."
  (problems-extended "accounts" (list* :members members
                                       (problems-entry "artifact_made" 409 "Made" "It is made."))))

(define-test problems-an-owned-problem-declares-its-extension-members
  (let ((catalog (problems-owned (list "artifact_id" "created_at"))))
    (is equal '("artifact_id" "created_at")
        (entry-members (find-catalog-entry catalog "artifact_made")))
    (is equal '() (entry-members (find-catalog-entry catalog "conflict"))))
  (is equal '() (entry-members (find-catalog-entry
                                (problems-extended "accounts" (problems-entry "a" 409 "T" "D"))
                                "a")))
  (flet ((fault (thunk)
           (handler-case (progn (funcall thunk) :accepted)
             (catalog-invalid (condition)
               (list (catalog-invalid-reason condition) (catalog-invalid-code condition))))))
    (dolist (members (list "a" '("a" . "b") '("a" "a") '("Bad") '("a-b") '(:a) '("errors")
                           '("a" "status")))
      (is equal '(:bad-members "artifact_made") (fault (lambda () (problems-owned members)))
          "~S" members))
    ;; a shared problem declares none
    (is equal '(:entry-malformed nil)
        (fault (lambda ()
                 (read-problem-catalog
                  (cons (append (first (problems-entries)) (list :members '("a")))
                        (rest (problems-entries)))))))))

(defun problems-members-fault (code members)
  "The reason MAKE-PROBLEM refuses MEMBERS for CODE, or the written members of the Problem."
  (handler-case (json-object-names
                 (problem-json (make-problem (problems-owned '("artifact_id" "created_at")) code
                                             *problems-id* :members members)))
    (problem-invalid (condition) (problem-invalid-reason condition))))

(defun json-object-names (object)
  (mapcar #'car (konbini.lib.json:json-object-members object)))

(define-test problems-a-problem-carries-the-members-its-code-declares-and-no-other
  (is equal '("type" "title" "status" "detail" "instance" "code" "request_id"
              "created_at" "artifact_id")
      (problems-members-fault "artifact_made" '(("created_at" . :null) ("artifact_id" . "x"))))
  (is eq :missing-member (problems-members-fault "artifact_made" '(("artifact_id" . "x"))))
  (is eq :missing-member (problems-members-fault "artifact_made" '()))
  (is eq :undeclared-member
      (problems-members-fault "artifact_made"
                              '(("artifact_id" . "x") ("created_at" . 1) ("more" . 2))))
  (is eq :undeclared-member (problems-members-fault "conflict" '(("artifact_id" . "x"))))
  (is eq :standard-member (problems-members-fault "artifact_made" '(("status" . 200)))))
