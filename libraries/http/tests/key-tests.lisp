(in-package #:konbini.lib.http.tests)

;;;; Helpers of this file are prefixed KEY-. It uses STAGES-RUN of stages-tests.
;;;;
;;;; An operation that takes an idempotency key (ADR 0003, "Idempotency and
;;;; retries"): which stages fit it, the form of the key in stage 5, and what the
;;;; gate and the handler are given.

(defparameter *key-issue* '(:header "invalid_idempotency_key" "Idempotency-Key" nil)
  "The issue of a malformed key, as STAGES-ISSUES shows it.")

(defparameter *key-marker* "zq secret-marker zq"
  "A malformed key that no text of the library's own holds.")

(defun key-text (count &optional (character #\k))
  (make-string count :initial-element character))

(defun key-run (key &rest arguments)
  "STAGES-RUN of a request with the Idempotency-Key KEY, or none for NIL, on an operation
that takes one and a JSON body, unless ARGUMENTS say otherwise."
  (apply #'stages-run
         (append arguments
                 (list :request '(:body :json :idempotency-key :accepted)
                       :head (stages-head :idempotency-key key)))))

(defun key-malformed? (result)
  "True when RESULT is the refusal of a malformed key alone, before the gate."
  (and (equal "validation_error" (stages-code result))
       (eq :body (stages-refusal-stage result))
       (equal (list *key-issue*) (stages-issues result))
       (not (stages-called? result :idempotency))
       (not (stages-called? result :handler))))

(defun key-refusing-validate (code)
  "An override of VALIDATE that refuses with CODE and one issue of the body."
  (list (cons :validate
              (lambda (&rest arguments)
                (declare (ignore arguments))
                (values :refuse
                        (make-refusal code :issues (list (make-validation-issue
                                                          :body "too_long" "Too long."
                                                          :pointer "/title"))))))))

;;; The stages fit the declaration

(define-test key-the-stages-fit-what-the-manifest-declares
  (let* ((function (lambda (&rest arguments) (declare (ignore arguments)) (values :pass t)))
         (gated (make-operation-stages :handler function :idempotency-gate function))
         (bare (make-operation-stages :handler function)))
    (dolist (row (list (list :accepted gated nil) (list :accepted bare :key-without-gate)
                       (list :none bare nil) (list :none gated :gate-without-key)))
      (destructuring-bind (key stages fault) row
        (let* ((request (list :body :json :idempotency-key key))
               (operation (route-operation (stages-route :request request))))
          (is eq fault (operation-stages-fault operation stages))
          (is eq (null fault) (operation-stages-fit? operation stages))
          (when fault
            (let ((result (stages-run :request request :raw (list :operation-stages stages))))
              (is eq :type-error (stages-result-outcome result))
              (is = 0 (length (stages-result-calls result))))))))
    ;; the budget is looked at first
    (is eq :budget-mismatch
        (operation-stages-fault
         (route-operation (stages-route :request '(:body :json :idempotency-key :accepted
                                                   :budget :after-parse)))
         bare))
    (fail (operation-stages-fault nil bare) 'type-error)
    (fail (operation-stages-fault (route-operation (stages-route)) nil) 'type-error)))

;;; The form of the key

(define-test key-a-malformed-key-is-a-validation-error-and-nothing-runs
  (dolist (key (list "" " " (key-text 129) "a b" " a" "a " (string #\Tab)
                     (string (code-char #x20)) (string (code-char #x7F)) (string (code-char 0))
                     (format nil "a~C" (code-char #x1F)) (format nil "a~C" (code-char #xE9))
                     (string (code-char #x100)) "one, two" *key-marker*))
    (let ((result (key-run key)))
      (true (key-malformed? result) "~D characters" (length key))
      ;; the service's validation has run: its issues would be in the answer
      (true (stages-called? result :validate)))))

(define-test key-a-well-formed-key-reaches-the-gate-as-it-is
  (dolist (key (list "!" "~" (key-text 1) (key-text 128) "one,two" "\"quoted\"" "a,"
                     (map (quote string) #'code-char (alexandria:iota 94 :start 33))))
    (let ((result (key-run key)))
      (is eq :handled (stages-result-outcome result))
      (is equal key (fifth (stages-args result :idempotency)))
      (is equal (list :context *stages-request* :input :keyed) (stages-args result :handler)))))

(define-test key-the-issue-comes-after-the-others-in-one-answer
  ;; the service's
  (let ((result (key-run "" :overrides (key-refusing-validate "validation_error"))))
    (is equal "validation_error" (stages-code result))
    (is eq :body (stages-refusal-stage result))
    (is equal (list '(:body "too_long" nil "/title") *key-issue*) (stages-issues result))
    (false (stages-called? result :idempotency)))
  ;; the library's
  (let ((result (key-run "" :request-value (list :query (list (cons "zz" "1"))))))
    (is equal (list '(:query "unknown_parameter" "zz" nil) *key-issue*) (stages-issues result)))
  (let ((result (stages-run :method :patch :chunks (list (stages-octets "1"))
                            :request '(:body :merge-patch :idempotency-key :accepted)
                            :head (stages-head :content-type "application/merge-patch+json"
                                               :idempotency-key "a b"))))
    (is equal (list '(:body "not_an_object" nil nil) *key-issue*) (stages-issues result)))
  ;; with a good key the service's refusal is its own
  (let ((result (key-run "good" :overrides (key-refusing-validate "validation_error"))))
    (is equal '((:body "too_long" nil "/title")) (stages-issues result)))
  ;; a refusal of another code has no place for the issue
  (let ((result (key-run "" :overrides (key-refusing-validate "invalid_cursor"))))
    (is equal "invalid_cursor" (stages-code result))
    (is equal '((:body "too_long" nil "/title")) (stages-issues result))
    (false (stages-called? result :idempotency))))

(define-test key-the-issue-stands-beside-any-number-of-others
  ;; the library shows 16 unknown query names at most; the service has no such limit
  (dolist (count '(15 16 17 40))
    (let ((issues (stages-issues
                   (key-run "" :request-value
                            (list :query (mapcar (lambda (name) (cons name "1"))
                                                 (stages-names-of count)))))))
      (is = (1+ (min 16 count)) (length issues))
      (is equal *key-issue* (first (last issues)) "~D" count))
    (let ((issues (stages-issues
                   (key-run "" :overrides
                            (list (cons :validate
                                        (lambda (&rest arguments)
                                          (declare (ignore arguments))
                                          (values :refuse
                                                  (make-refusal
                                                   "validation_error"
                                                   :issues (mapcar (lambda (name)
                                                                     (make-validation-issue
                                                                      :body "c" "d"
                                                                      :pointer (concatenate
                                                                                'string "/" name)))
                                                                   (stages-names-of count)))))))))))
      (is = (1+ count) (length issues))
      (is equal *key-issue* (first (last issues)) "~D" count))))

(define-test key-an-operation-without-a-body-or-a-validation-judges-the-key-too
  (dolist (validate? '(t nil))
    (let ((request '(:body :none :idempotency-key :accepted)))
      (true (key-malformed? (key-run "a b" :request request :validate? validate?)))
      (is eq :handled (stages-result-outcome
                       (key-run "ab" :request request :validate? validate?))))))

(define-test key-the-body-that-cannot-be-parsed-comes-first
  (is equal "malformed_request" (stages-code (key-run "" :chunks (list (stages-octets "{"))))))

(define-test key-a-malformed-key-and-the-budget
  (flet ((run (place)
           (key-run "" :request (list :body :json :idempotency-key :accepted :budget place))))
    ;; charged at the parse, and given back
    (let ((result (run :after-parse)))
      (true (key-malformed? result))
      (true (stages-called? result :budget-admission))
      (is equal '(:ticket) (stages-args result :budget-release)))
    ;; not charged after a validation that failed
    (let ((result (run :after-validation)))
      (true (key-malformed? result))
      (false (stages-called? result :budget-admission)))))

;;; No key, and an operation that takes none

(define-test key-a-request-without-one-runs-with-no-gate
  (let ((result (key-run nil)))
    (is eq :handled (stages-result-outcome result))
    (false (stages-called? result :idempotency))
    ;; the handler can tell it from a first use, whose value is never NIL
    (is equal (list :context *stages-request* :input nil) (stages-args result :handler)))
  ;; the private value keeps its place
  (is equal (list :context *stages-request* :input nil :private)
      (stages-args (key-run nil :private-value? t
                                :overrides (list (cons :authentication
                                                       (lambda (&rest arguments)
                                                         (declare (ignore arguments))
                                                         (values :pass :context :private)))))
                   :handler)))

(define-test key-a-gate-that-passes-nil-violates-the-protocol
  (let ((result (key-run "key" :overrides (list (cons :idempotency
                                                      (lambda (&rest arguments)
                                                        (declare (ignore arguments))
                                                        (values :pass nil)))))))
    (is eq :violated (stages-result-outcome result))
    (is eq :idempotency (stages-result-value result))
    (false (stages-called? result :handler))))

(define-test key-an-operation-that-takes-none-ignores-the-header
  (dolist (key (list nil "" "good" "a b" (key-text 129) *key-marker*))
    (let ((result (key-run key :request '(:body :json))))
      (is eq :handled (stages-result-outcome result))
      (is equal '(:admission :transport :authentication :fence-entry :rate-limit :validate :handler)
          (stages-names result))
      (is equal (list :context *stages-request* :input) (stages-args result :handler)))))

;;; The text of the key is shown nowhere

(define-test key-the-text-is-in-no-answer-and-no-printed-value
  (flet ((clean? (text) (not (search "marker" text))))
    (let* ((result (key-run *key-marker*))
           (refusal (stages-result-value result)))
      (true (key-malformed? result))
      (true (clean? (format nil "~S ~A" refusal refusal)))
      (dolist (issue (refusal-issues refusal))
        (true (clean? (format nil "~S ~A ~A" issue (issue-detail issue) (issue-code issue))))))
    (let ((head (stages-head :idempotency-key *key-marker*)))
      (true (clean? (format nil "~S ~A" head head))))
    ;; the gate's own violation
    (is eq :clean
        (handler-case
            (run-request-stages
             (make-application-stages
              :admit (lambda () (values :pass nil)) :transport (lambda () (values :pass nil))
              :authenticate (lambda (&rest arguments)
                              (declare (ignore arguments)) (values :pass :context))
              :rate-limit (lambda (context) (declare (ignore context)) (values :pass nil)))
             (stages-head :idempotency-key "marker") :found
             :route (stages-route :request '(:idempotency-key :accepted)) :request nil
             :max-body-bytes 10
             :operation-stages (make-operation-stages
                                :handler #'list
                                :idempotency-gate (lambda (context request input octets key)
                                                    (declare (ignore context request input octets))
                                                    (values key key))))
          (stage-protocol-violated (condition)
            (if (clean? (princ-to-string condition)) :clean :shown))))))
