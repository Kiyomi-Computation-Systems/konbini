(in-package #:konbini.lib.http.tests)

;;;; Helpers of this file are prefixed RULES-.
;;;;
;;;; The rules of :TOKEN-REFUSED-WHEN in stage 1 (ADR 0018, "Request-only
;;;; authorization"; ADR 0014, "Operations that require a session" and "Where the
;;;; check runs"; Phase 3 plan, WP7), run by STAGES-RUN.

(defparameter *rules-own* "00000000-0000-7000-8000-0000000000ab"
  "The caller's subject.")

(defparameter *rules-other* "00000000-0000-7000-8000-0000000000cd")

(defparameter *rules-patch*
  '(((:member-contains "permissions" "admin"))
    ((:own-subject "thing_id") (:member-present "login_name"))
    ((:own-subject "thing_id") (:member-present "permissions")))
  "ADR 0014's row for the PATCH of a subject.")

(defparameter *rules-state*
  '(((:member-equals "state" "active")) ((:own-subject "thing_id")))
  "ADR 0014's row for the state of a subject.")

(defun rules-context (kind)
  (konbini.lib.identity.fixture:fixture-request-context
   :principal-kind kind :subject-id *rules-own*))

(defun rules-run (rules body &rest keys &key (kind :api-token) (subject *rules-other*)
                                          if-match (type "application/json")
                                          (request '(:validator :required :body :json))
                                          (octets (and body (stages-octets body)))
                                        &allow-other-keys)
  "STAGES-RUN of an operation of RULES for a principal of KIND, whose path names
SUBJECT and whose body is the text BODY. There is no If-Match unless IF-MATCH is
one, so that a request no rule refuses is precondition_required."
  (let ((rest (copy-list keys)))
    (dolist (key '(:kind :subject :if-match :type :request :octets))
      (remf rest key))
    (apply #'stages-run
           (append rest
                   (list :request (append request (list :token-refused-when rules))
                         :request-value (list :path-parameters (list (cons "thing_id" subject)))
                         :chunks (list octets)
                         :head (stages-head :if-match if-match :content-type type)
                         :overrides (list (cons :authentication
                                                (lambda (&rest arguments)
                                                  (declare (ignore arguments))
                                                  (values :pass (rules-context kind))))))))))

(defun rules-answer (&rest arguments)
  "The code, the stage and the reads of RULES-RUN."
  (let ((result (apply #'rules-run arguments)))
    (list (stages-code result) (stages-refusal-stage result) (stages-result-reads result))))

(defparameter *rules-refused* '("forbidden" :authentication 2)
  "RULES-ANSWER of a request that a clause of the body refused: the chunk was read,
and the end.")

(define-test rules-a-token-that-names-a-refused-member-without-if-match-is-403-and-not-428
  (let ((result (rules-run *rules-state* "{\"state\":\"active\"}")))
    (is equal "forbidden" (stages-code result))
    (is eq :authentication (stages-refusal-stage result))
    ;; before the fence and the limiter, which must not count it
    (is equal '(:admission :transport :authentication) (stages-names result))))

(define-test rules-each-row-of-adr-0014-by-table
  (dolist (row `((,*rules-patch* "{\"permissions\":[\"admin\"]}" t t)
                 (,*rules-patch* "{\"permissions\":[\"other\",\"admin\"]}" t t)
                 (,*rules-patch* "{\"permissions\":[]}" t nil)
                 (,*rules-patch* "{\"permissions\":null}" t nil)
                 (,*rules-patch* "{\"permissions\":\"admin\"}" t nil)
                 (,*rules-patch* "{\"permissions\":[[\"admin\"],1,null]}" t nil)
                 (,*rules-patch* "{\"permissions\":[\"Admin\"]}" t nil)
                 (,*rules-patch* "{\"login_name\":\"x\"}" t nil)
                 (,*rules-patch* "{\"login_name\":null}" t nil)
                 (,*rules-patch* "{\"display_name\":\"x\"}" nil nil)
                 (,*rules-patch* "{\"a\":{\"login_name\":\"x\",\"permissions\":[\"admin\"]}}" nil nil)
                 (,*rules-patch* "{}" nil nil)
                 (,*rules-patch* "[\"login_name\",\"permissions\"]" nil nil)
                 (,*rules-patch* "null" nil nil)
                 (,*rules-state* "{\"state\":\"active\"}" t t)
                 (,*rules-state* "{\"state\":\"disabled\"}" t nil)
                 (,*rules-state* "{\"state\":[\"active\"]}" t nil)
                 (,*rules-state* "{\"st\\u0061te\":\"activ\\u0065\"}" t t)))
    (destructuring-bind (rules body own? other?) row
      (flet ((check (refused? subject)
               (is equal (if refused? "forbidden" "precondition_required")
                   (first (rules-answer rules body :subject subject))
                   "~A for ~A" body subject)))
        (check own? *rules-own*)
        (check other? *rules-other*)))))

(define-test rules-a-session-is-not-subject-to-them-and-its-body-is-not-read-early
  (dolist (rules (list *rules-patch* *rules-state*))
    (is equal '("precondition_required" :validator 0)
        (rules-answer rules "{\"state\":\"active\",\"permissions\":[\"admin\"]}"
                      :kind :session :subject *rules-own*))
    (is equal '("precondition_required" :validator 0)
        (rules-answer rules "{" :kind :session))
    (is equal '(:handled nil 2)
        (rules-answer rules "{\"state\":\"active\"}" :kind :session :subject *rules-own*
                                                    :if-match "\"v1\""))))

(define-test rules-the-body-is-read-only-when-a-clause-needs-it
  ;; the path alone refuses: a body that is not JSON is not looked at
  (is equal '("forbidden" :authentication 0) (rules-answer *rules-state* "{" :subject *rules-own*))
  ;; the path alone lets it go
  (let ((rules '(((:own-subject "thing_id")))))
    (is equal '("precondition_required" :validator 0) (rules-answer rules "{"))
    (is equal '("forbidden" :authentication 0) (rules-answer rules "{" :subject *rules-own*)))
  (let ((rules '(((:member-present "a") (:own-subject "thing_id")))))
    (is equal '("precondition_required" :validator 0) (rules-answer rules "{"))
    (is equal *rules-refused* (rules-answer rules "{\"a\":1}" :subject *rules-own*)))
  ;; an operation with no body
  (let ((rules '(((:own-subject "thing_id")))) (request '(:validator :required)))
    (is equal '("forbidden" :authentication 0)
        (rules-answer rules nil :request request :subject *rules-own* :read-chunk? nil))
    (is equal '("precondition_required" :validator 0)
        (rules-answer rules nil :request request :read-chunk? nil))))

(define-test rules-every-clause-of-a-rule-must-hold
  (let ((rules '(((:member-equals "state" "active") (:member-present "force")))))
    (is equal *rules-refused* (rules-answer rules "{\"state\":\"active\",\"force\":1}"))
    (dolist (body '("{\"state\":\"active\"}" "{\"force\":1}" "{\"state\":\"x\",\"force\":1}"))
      (is equal '("precondition_required" :validator 2) (rules-answer rules body) "~A" body))))

(define-test rules-the-subject-is-the-callers-however-its-letters-are-cased
  (is equal '("forbidden" :authentication 0)
      (rules-answer *rules-state* "{}" :subject (string-upcase *rules-own*))))

(define-test rules-a-request-no-rule-refuses-goes-on-with-its-one-parse
  ;; the chunk and the end were read in stage 1, and nothing after it
  (let ((result (rules-run *rules-state* "{\"state\":\"disabled\"}" :if-match "\"v1\"")))
    (is eq :handled (stages-result-outcome result))
    (is = 2 (stages-result-reads result))
    (is equalp (konbini.lib.json:parse-json (stages-octets "{\"state\":\"disabled\"}"))
        (third (stages-args result :validate)))
    (is equal '(:admission :transport :authentication :fence-entry :rate-limit :validate :handler)
        (stages-names result)))
  ;; a body of null is kept as one, and not read again
  (let ((result (rules-run *rules-state* "null" :if-match "\"v1\"")))
    (is = 2 (stages-result-reads result))
    (is eq :null (third (stages-args result :validate))))
  ;; 428, and 422 for another defect of the body, come from their own stages
  (is equal '("precondition_required" :validator 2)
      (rules-answer *rules-state* "{\"state\":\"disabled\"}"))
  (is equal '("validation_error" :body 2)
      (rules-answer *rules-state* "[]" :if-match "\"v1\"" :method :patch
                                       :type "application/merge-patch+json"
                                       :request '(:validator :required :body :merge-patch))))

(define-test rules-a-body-that-cannot-be-taken-is-refused-in-stage-1-for-a-token
  (is equal '("malformed_request" :authentication 2) (rules-answer *rules-state* "{"))
  (is equal '("malformed_request" :authentication 2)
      (rules-answer *rules-state* "{\"state\":\"disabled\",\"state\":\"active\"}"))
  ;; longer than it declared
  (is equal '("payload_too_large" :authentication 1)
      (rules-answer *rules-state* "{\"state\":\"active\"}" :limit 5))
  ;; and the fence and the limiter are not reached
  (is equal '(:admission :transport :authentication)
      (stages-names (rules-run *rules-state* "{"))))

(define-test rules-framing-comes-before-every-clause
  (flet ((answer (head &rest keys)
           (let ((result (apply #'stages-run
                                :request (list :validator :required :body :json
                                               :token-refused-when *rules-state*)
                                :request-value (list :path-parameters
                                                     (list (cons "thing_id" *rules-own*)))
                                :chunks (list (stages-octets "{\"state\":\"active\"}"))
                                :head head keys)))
             (list (stages-code result) (stages-refusal-stage result)
                   (stages-result-reads result) (stages-names result)))))
    (is equal '("payload_too_large" :framing 0 (:admission :transport))
        (answer (stages-head :content-length 1001 :if-match nil)))
    (is equal '("unsupported_media_type" :framing 0 (:admission :transport))
        (answer (stages-head :content-type "text/plain" :if-match nil)))))

(define-test rules-a-refusal-of-the-authenticator-comes-first
  (let ((result (stages-run :request (list :body :json :token-refused-when *rules-state*)
                            :request-value (list :path-parameters
                                                 (list (cons "thing_id" *rules-own*)))
                            :refuse-at '(:authentication))))
    (is equal "refused_at_authentication" (stages-code result))
    (is = 0 (stages-result-reads result))))

(define-test rules-an-own-subject-clause-needs-its-parameter-in-the-request
  ;; without it the rule could not refuse, and would fail open
  (dolist (request (list nil :a '(:path-parameters ()) '(:path-parameters (("other" . "x")))
                         '(:path-parameters (("thing_id" . nil))) '(:path-parameters :x)
                         '(:path-parameters (:x))))
    (let ((result (stages-run :request (list :body :json :token-refused-when *rules-state*)
                              :request-value request)))
      (is eq :type-error (stages-result-outcome result) "~S" request)
      (is = 0 (length (stages-result-calls result)))))
  ;; in whichever rule the clause stands: here the first of two
  (let ((result (stages-run :request (list :body :json
                                           :token-refused-when
                                           '(((:own-subject "thing_id"))
                                             ((:member-present "a"))))
                            :request-value '(:path-parameters ()))))
    (is eq :type-error (stages-result-outcome result))
    (is = 0 (length (stages-result-calls result))))
  ;; and a context that says of what kind the principal is
  (is eq :type-error
      (stages-result-outcome
       (stages-run :request (list :body :json :token-refused-when *rules-state*)
                   :request-value (list :path-parameters
                                        (list (cons "thing_id" *rules-own*)))))))

(define-test rules-the-gate-is-given-the-octets-of-a-body-that-stage-1-read
  ;; the rule reads the body for a token and lets it go: the body is not read again
  (let* ((sent "{ \"state\":\"disabled\" }")
         (result (rules-run *rules-state* sent
                            :request '(:body :json :idempotency-key :accepted))))
    (is eq :handled (stages-result-outcome result))
    (is = 2 (stages-result-reads result))
    (is equalp (stages-octets sent) (fourth (stages-args result :idempotency)))))
