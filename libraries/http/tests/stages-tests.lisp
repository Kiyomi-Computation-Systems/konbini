(in-package #:konbini.lib.http.tests)

;;;; Helpers of this file are prefixed STAGES-.
;;;;
;;;; The request stages before the transaction (ADR 0018, "Request stages in
;;;; konbini.lib.http"; ADR 0003, "Request limits"; EV 17, 18, the first half
;;;; of 36 and the second half of 37).

;;; Helpers

(defun stages-octets (&rest items)
  "A fresh octet vector of ITEMS, each an octet or a string of ASCII."
  (let ((octets (mapcan (lambda (item)
                          (if (stringp item)
                              (map 'list #'char-code item)
                              (list item)))
                        items)))
    (make-array (length octets) :element-type '(unsigned-byte 8) :initial-contents octets)))

(defun stages-route (&key (method :put) (template "/things/{thing_id}") (kind :normal)
                       (request '(:validator :required :body :json)))
  "A ROUTE of one operation with REQUEST as its :REQUEST declaration. It is made
with the constructor of the table, not by COMPOSE-ROUTE-TABLE. The manifest
refuses an unauthenticated operation that accepts a key, so one that is wanted
is made with the internal constructor of the operation."
  (let* ((unauthenticated-key? (and (eq :none (getf request :authentication))
                                    (eq :accepted (getf request :idempotency-key))))
         (declared (let ((copy (copy-list request)))
                     (when unauthenticated-key?
                       (remf copy :idempotency-key))
                     copy))
         (read (first (manifest-operations
                       (read-route-manifest
                        (list :operations
                              (list (list :method method :template template
                                          :operation-id "archives.thing" :kind kind
                                          :policy (if (eq :none (getf request :authentication))
                                                      :public
                                                      '(:authentication))
                                          :contract "contracts/thing"
                                          :handler-factory (lambda () nil)
                                          :request declared)))))))
         (operation (if unauthenticated-key?
                        (konbini.lib.http::%make-operation
                         (operation-method read) (operation-template read)
                         (operation-id read) (operation-kind read) (operation-policy read)
                         (operation-contract read) (operation-handler-factory read)
                         (operation-authentication read) (operation-validator read)
                         (operation-body read) :accepted (operation-query read)
                         (operation-principal read) (operation-token-rules read)
                         (operation-budget read))
                        read)))
    (konbini.lib.http::%make-route method (concatenate 'string "/api/v1/archives" template)
                                   :archives operation "/api/v1/archives" nil)))

(defun stages-head (&key (content-length 2) (content-type "application/json") accept
                      (if-match "\"v1\"") (idempotency-key "key-1"))
  "A REQUEST-HEAD that passes every check of an operation with a JSON body, a
validator and an idempotency key."
  (make-request-head :content-length content-length :content-type content-type
                     :accept accept :if-match if-match :idempotency-key idempotency-key))

(defstruct (stages-result (:conc-name stages-result-))
  outcome value calls reads)

(defun stages-names (result)
  "The names of the functions RESULT called, in order, with repeats."
  (map 'list #'car (stages-result-calls result)))

(defun stages-called? (result name)
  (and (member name (stages-names result)) t))

(defun stages-args (result name)
  "The arguments of the first call of NAME in RESULT."
  (cdr (assoc name (coerce (stages-result-calls result) 'list))))

(defun stages-code (result)
  "The code of the refusal of RESULT, or its outcome when it is no refusal."
  (if (eq :refused (stages-result-outcome result))
      (refusal-code (stages-result-value result))
      (stages-result-outcome result)))

(defun stages-refusal-stage (result)
  (and (eq :refused (stages-result-outcome result))
       (refusal-stage (stages-result-value result))))

(defun stages-refused-code (stage)
  "The code the function of STAGE refuses with, in a test."
  (substitute #\_ #\- (format nil "refused_at_~(~A~)" stage)))

(defparameter *stages-request* (list :the-request)
  "The application's own value for a request in STAGES-RUN: one object, which the
library must pass on as it is.")

(defparameter *stages-full-request*
  '(:validator :required :body :json :idempotency-key :accepted)
  "A request declaration that gives the operation every stage.")

(defun stages-run (&key (request *stages-full-request*) (method :put)
                     (kind :normal) (answer :found) (allow '(:get :put)) refuse-at
                     (limit 1000) head chunks (read-chunk? t) (fence? t) (validate? t)
                     (gate? t) overrides (request-value *stages-request*)
                     read-chunk (application :default) raw private-value?)
  "Run RUN-REQUEST-STAGES on a request, with every stage function recording its
call. REFUSE-AT is a list of stages that are to refuse the request: the
functions of :ADMISSION, :TRANSPORT, :AUTHENTICATION, :FENCE-ENTRY,
:RATE-LIMIT and :IDEMPOTENCY answer a refusal; :ROUTING is a not-found answer;
:FRAMING a declared length over the limit; :VALIDATOR a missing If-Match;
:BODY a body that is not JSON, or for an operation with no body a VALIDATE
that refuses. OVERRIDES is an alist (NAME . FUNCTION): the recorded function
NAME (:ADMIT :TRANSPORT :AUTHENTICATE :RATE-LIMIT :FENCE-ENTRY :VALIDATE
:GATE :HANDLER, and :BUDGET-ADMISSION and :BUDGET-RELEASE, which are given for an
operation that declares a budget; the admission passes :TICKET) then answers what FUNCTION returns for its arguments. RAW is
a list of keyword arguments that go first to RUN-REQUEST-STAGES. PRIVATE-VALUE? is
MAKE-OPERATION-STAGES's. The gate is given for an operation that declares a key, unless
GATE? is NIL, and passes :KEYED. REQUEST-VALUE
is the object given as the request. Answers a
STAGES-RESULT: its outcome is :TYPE-ERROR or :VIOLATED (with the stage as
its value) when RUN-REQUEST-STAGES signals those."
  (let* ((calls (make-array 0 :adjustable t :fill-pointer t))
         (reads (list 0))
         (chunks (or chunks
                     (list (if (member :body refuse-at) (stages-octets "{") (stages-octets "{}")))))
         (head (or head
                   (stages-head :content-length (if (member :framing refuse-at) (1+ limit) 2)
                                :if-match (if (member :validator refuse-at) nil "\"v1\""))))
         (answer (if (and (member :routing refuse-at) (eq answer :found)) :not-found answer))
         (route (stages-route :method method :kind kind :request request))
         (body? (not (eq :none (operation-body (route-operation route)))))
         (budget? (not (eq :none (operation-budget (route-operation route)))))
         (keyed? (eq :accepted (operation-idempotency-key (route-operation route)))))
    (labels ((refuse? (stage) (and (member stage refuse-at) t))
             (stage-function (name pass-value refuse?)
               (lambda (&rest arguments)
                 (vector-push-extend (cons name arguments) calls)
                 (let ((override (cdr (assoc name overrides))))
                   (cond (override (apply override arguments))
                         (refuse? (values :refuse (make-refusal (stages-refused-code name))))
                         (t (values :pass pass-value)))))))
      (let ((application (if (eq application :default)
                             (make-application-stages
                              :admit (stage-function :admission nil (refuse? :admission))
                              :transport (stage-function :transport nil (refuse? :transport))
                              :authenticate (stage-function :authentication :context
                                                            (refuse? :authentication))
                              :rate-limit (stage-function :rate-limit nil (refuse? :rate-limit)))
                             application))
            (operation (make-operation-stages
                        :budget-admission (and budget?
                                               (stage-function :budget-admission :ticket nil))
                        :budget-release (and budget? (stage-function :budget-release nil nil))
                        :private-value? private-value?
                        :fence-entry (and fence?
                                          (stage-function :fence-entry nil (refuse? :fence-entry)))
                        :validate (and validate?
                                       (stage-function :validate :input
                                                       (and (not body?) (refuse? :body))))
                        :idempotency-gate (and gate? keyed?
                                               (stage-function :idempotency :keyed
                                                               (refuse? :idempotency)))
                        :handler (lambda (&rest arguments)
                                   (vector-push-extend (cons :handler arguments) calls)
                                   (let ((override (cdr (assoc :handler overrides))))
                                     (if override
                                         (apply override arguments)
                                         :result)))))
            (read-chunk (or read-chunk
                            (and read-chunk?
                                 (let ((rest chunks))
                                   (lambda ()
                                     (setf (first reads) (1+ (first reads)))
                                     (let ((chunk (first rest)))
                                       (setf rest (rest rest))
                                       chunk)))))))
        (flet ((result (outcome value)
                 (make-stages-result :outcome outcome :value value :calls calls
                                     :reads (first reads))))
          (handler-case
              (multiple-value-bind (outcome value)
                  (apply #'run-request-stages application head answer
                         (append raw
                                 (list :route (and (eq answer :found) route) :allow allow
                                       :request request-value :operation-stages operation
                                       :max-body-bytes limit :read-chunk read-chunk)))
                (result outcome value))
            (type-error () (result :type-error nil))
            (stage-protocol-violated (condition)
              (result :violated (stage-protocol-violated-stage condition)))))))))

;;; The given first test

(define-test stages-no-if-match-and-an-invalid-body-is-428-with-no-body-read
  (let* ((result (stages-run :request '(:validator :required :body :json)
                             :head (stages-head :content-length 1 :if-match nil)
                             :chunks (list (stages-octets "{"))))
         (refusal (stages-result-value result)))
    (is eq :refused (stages-result-outcome result))
    (is string= "precondition_required" (refusal-code refusal))
    (is eq :validator (refusal-stage refusal))
    (is = 0 (stages-result-reads result))
    (false (stages-called? result :validate))
    (false (stages-called? result :handler))))

(defun stages-signal (thunk)
  "What THUNK does: (:VALUE FIRST-VALUE), :TYPE-ERROR, (:PROBLEM-INVALID REASON),
or (:VIOLATED STAGE)."
  (handler-case (list :value (funcall thunk))
    (type-error () :type-error)
    (problem-invalid (condition) (list :problem-invalid (problem-invalid-reason condition)))
    (stage-protocol-violated (condition)
      (list :violated (stage-protocol-violated-stage condition)))))

(defun stages-chunker (chunks)
  "A read-chunk function that answers each of CHUNKS and then NIL forever, and
a cell whose first item counts the calls."
  (let ((count (list 0)) (rest chunks))
    (values (lambda ()
              (setf (first count) (1+ (first count)))
              (let ((chunk (first rest)))
                (setf rest (rest rest))
                chunk))
            count)))

;;; The request head

(define-test stages-a-request-head-holds-its-five-headers
  (let ((head (make-request-head :content-length 12 :content-type "application/json"
                                 :accept "*/*" :if-match "\"v1\"" :idempotency-key "k 1")))
    (true (request-head? head))
    (is string= "k 1" (head-idempotency-key head))
    (is = 12 (head-content-length head))
    (is string= "application/json" (head-content-type head))
    (is string= "*/*" (head-accept head))
    (is string= "\"v1\"" (head-if-match head)))
  (let ((head (make-request-head)))
    (is eq nil (head-content-length head))
    (is eq nil (head-content-type head))
    (is eq nil (head-accept head))
    (is eq nil (head-if-match head))
    (is eq nil (head-idempotency-key head)))
  ;; an empty key is there, and is no key
  (is equal "" (head-idempotency-key (make-request-head :idempotency-key "")))
  (is = 0 (head-content-length (make-request-head :content-length 0)))
  (is = (expt 10 30) (head-content-length (make-request-head :content-length (expt 10 30)))))

(define-test stages-a-request-head-copies-its-strings
  (let* ((type (copy-seq "application/json")) (accept (copy-seq "*/*"))
         (match (copy-seq "\"v1\""))
         (head (make-request-head :content-type type :accept accept :if-match match)))
    (fill type #\X) (fill accept #\X) (fill match #\X)
    (is string= "application/json" (head-content-type head))
    (is string= "*/*" (head-accept head))
    (is string= "\"v1\"" (head-if-match head))
    ;; a reader answers a fresh string every time
    (fill (head-content-type head) #\X)
    (fill (head-accept head) #\X)
    (fill (head-if-match head) #\X)
    (is string= "application/json" (head-content-type head))
    (is string= "*/*" (head-accept head))
    (is string= "\"v1\"" (head-if-match head)))
  (let* ((key (copy-seq "key")) (head (make-request-head :idempotency-key key)))
    (fill key #\X)
    (fill (head-idempotency-key head) #\X)
    (is string= "key" (head-idempotency-key head))))

(define-test stages-a-request-head-refuses-what-is-no-header
  (dolist (bad '(-1 1.5 "3" :three 2/3 1d0))
    (is eq :type-error (stages-signal (lambda () (make-request-head :content-length bad)))))
  (dolist (bad '(5 :json (1) #\a))
    (is eq :type-error (stages-signal (lambda () (make-request-head :content-type bad))))
    (is eq :type-error (stages-signal (lambda () (make-request-head :accept bad))))
    (is eq :type-error (stages-signal (lambda () (make-request-head :if-match bad))))
    (is eq :type-error (stages-signal (lambda () (make-request-head :idempotency-key bad)))))
  (dolist (reader (list #'head-content-length #'head-content-type #'head-accept
                        #'head-if-match #'head-idempotency-key))
    (dolist (bad (list nil 5 "x" (list :a)))
      (is eq :type-error (stages-signal (lambda () (funcall reader bad)))))))

;;; A refusal

(define-test stages-a-refusal-holds-its-parts
  (let* ((issue (make-validation-issue :body "too_long" "The value is too long."))
         (refusal (make-refusal "validation_error" :issues (list issue) :retry-after 30
                                                   :allow '(:get :put))))
    (true (refusal? refusal))
    (is string= "validation_error" (refusal-code refusal))
    (is equal (list issue) (refusal-issues refusal))
    (is = 30 (refusal-retry-after refusal))
    (is equal '(:get :put) (refusal-allow refusal))
    (is eq nil (refusal-stage refusal)))
  (let ((refusal (make-refusal "unauthorized")))
    (is eq nil (refusal-issues refusal))
    (is eq nil (refusal-retry-after refusal))
    (is eq nil (refusal-allow refusal))
    (is = 0 (refusal-retry-after (make-refusal "rate_limited" :retry-after 0)))))

(define-test stages-a-refusal-copies-what-it-is-given
  (let* ((code (copy-seq "unauthorized")) (issue (make-validation-issue :query "c" "d" :parameter "p"))
         (issues (list issue)) (allow (list :get))
         (refusal (make-refusal code :issues issues :allow allow)))
    (fill code #\X)
    (setf (first issues) nil (first allow) :post)
    (is string= "unauthorized" (refusal-code refusal))
    (is equal (list issue) (refusal-issues refusal))
    (is equal '(:get) (refusal-allow refusal))
    ;; and answers fresh values
    (fill (refusal-code refusal) #\X)
    (setf (first (refusal-issues refusal)) nil (first (refusal-allow refusal)) :post)
    (is string= "unauthorized" (refusal-code refusal))
    (is equal (list issue) (refusal-issues refusal))
    (is equal '(:get) (refusal-allow refusal))))

(define-test stages-a-refusal-refuses-what-is-no-refusal
  (let ((issue (make-validation-issue :query "c" "d" :parameter "p"))
        (circular (list :get)))
    (setf (cdr circular) circular)
    (dolist (code '(nil :unauthorized 5 (1)))
      (is eq :type-error (stages-signal (lambda () (make-refusal code)))))
    (dolist (issues (list :x '(1) (list issue 5) (cons issue :tail) circular))
      (is eq :type-error (stages-signal (lambda () (make-refusal "unauthorized" :issues issues)))))
    (dolist (retry '(-1 1.5 "1" :soon 1/2))
      (is eq :type-error
          (stages-signal (lambda () (make-refusal "rate_limited" :retry-after retry)))))
    (dolist (allow (list :get '(:options) '(:trace) '("GET") '(:get . :put) circular 5))
      (is eq :type-error
          (stages-signal (lambda () (make-refusal "method_not_allowed" :allow allow)))))))

(define-test stages-a-refusal-code-must-be-a-snake-case-name
  (dolist (code '("" "Bad" "a-b" "a__b" "_a" "a_" "2fa" "not found" "naïve_code"))
    (is equal '(:problem-invalid :bad-refusal-code)
        (stages-signal (lambda () (make-refusal code)))))
  (dolist (code '("a" "sha256" "page_2" "refused_at_admission"))
    (is string= code (refusal-code (make-refusal code)))))

(define-test stages-an-outcome-makes-a-refusal-of-its-code
  (dolist (outcome '(:subject-deleted :validation-failed :revision-precondition-failed
                     :idempotency-key-reused))
    (let ((refusal (outcome-refusal outcome)))
      (true (refusal? refusal))
      (is string= (outcome-problem-code outcome) (refusal-code refusal))
      (is eq nil (refusal-stage refusal))))
  (let* ((issue (make-validation-issue :body "c" "d"))
         (refusal (outcome-refusal :validation-failed :issues (list issue))))
    (is equal (list issue) (refusal-issues refusal))))

(define-test stages-an-outcome-that-is-no-refusal-is-refused
  (is equal '(:problem-invalid :outcome-without-problem)
      (stages-signal (lambda () (outcome-refusal :unchanged))))
  (dolist (bad '(:found nil "unauthorized" 5))
    (is eq :type-error (stages-signal (lambda () (outcome-refusal bad)))))
  (is eq :type-error
      (stages-signal (lambda () (outcome-refusal :validation-failed :issues '(1))))))

(define-test stages-a-refusal-becomes-a-problem-of-the-catalog
  (let ((catalog (problems-catalog)))
    (dolist (case '(("malformed_request" . 400) ("not_found" . 404)
                    ("method_not_allowed" . 405) ("not_acceptable" . 406)
                    ("payload_too_large" . 413) ("unsupported_media_type" . 415)
                    ("precondition_required" . 428)))
      (let ((problem (refusal-problem catalog (make-refusal (car case)) *problems-id*)))
        (true (problem? problem))
        (is string= (car case) (problem-code problem))
        (is = (cdr case) (problem-status problem))
        (is string= *problems-id* (problem-request-id problem))
        (is string= (entry-detail (find-catalog-entry catalog (car case)))
            (problem-detail problem))))
    ;; the issues are the Problem's, in its order
    (let* ((late (make-validation-issue :header "c" "d" :parameter "p"))
           (early (make-validation-issue :body "c" "d"))
           (problem (refusal-problem catalog
                                     (outcome-refusal :validation-failed
                                                      :issues (list late early))
                                     *problems-id*)))
      (is = 422 (problem-status problem))
      (is equal (list early late) (problem-issues problem)))))

(define-test stages-a-refusal-of-an-unknown-code-has-no-problem
  (is equal '(:problem-invalid :unknown-code)
      (stages-signal (lambda () (refusal-problem (problems-catalog)
                                                 (make-refusal "no_such_code") *problems-id*))))
  (is eq :type-error
      (stages-signal (lambda () (refusal-problem (problems-catalog) "not_found" *problems-id*))))
  (is eq :type-error
      (stages-signal (lambda () (refusal-problem nil (make-refusal "not_found") *problems-id*))))
  (is equal '(:problem-invalid :bad-request-id)
      (stages-signal (lambda () (refusal-problem (problems-catalog) (make-refusal "not_found")
                                                 "not-an-id")))))

;;; The functions of the application and of the service

(define-test stages-the-application-stages-need-four-functions
  (let ((pass (lambda (&rest arguments) (declare (ignore arguments)) (values :pass nil))))
    (true (application-stages? (make-application-stages :admit pass :transport pass
                                                        :authenticate pass :rate-limit pass)))
    (dolist (missing '(:admit :transport :authenticate :rate-limit))
      (dolist (bad '(nil :x "f" 5))
        (is eq :type-error
            (stages-signal
             (lambda ()
               (apply #'make-application-stages
                      (mapcan (lambda (key) (list key (if (eq key missing) bad pass)))
                              '(:admit :transport :authenticate :rate-limit))))))))
    (is eq :type-error (stages-signal (lambda () (make-application-stages))))
    (false (application-stages? nil))))

(define-test stages-the-operation-stages-need-only-a-handler
  (let ((function (lambda (&rest arguments) (declare (ignore arguments)) nil)))
    (true (operation-stages? (make-operation-stages :handler function)))
    (true (operation-stages? (make-operation-stages :fence-entry function :validate function
                                                    :idempotency-gate function
                                                    :handler function)))
    (dolist (bad '(nil :x "f" 5))
      (is eq :type-error (stages-signal (lambda () (make-operation-stages :handler bad)))))
    (is eq :type-error (stages-signal (lambda () (make-operation-stages))))
    (dolist (key '(:fence-entry :validate :idempotency-gate))
      (dolist (bad '(:x "f" 5))
        (is eq :type-error
            (stages-signal (lambda () (make-operation-stages key bad :handler function))))))
    ;; the two functions of a budget come together
    (true (operation-stages? (make-operation-stages :budget-admission function
                                                    :budget-release function
                                                    :handler function)))
    (dolist (bad (list nil :x "f" 5))
      (is eq :type-error
          (stages-signal (lambda ()
                           (make-operation-stages :budget-admission function :budget-release bad
                                                  :handler function))))
      (is eq :type-error
          (stages-signal (lambda ()
                           (make-operation-stages :budget-admission bad :budget-release function
                                                  :handler function)))))
    (false (operation-stages? nil))))

;;; The body

(define-test stages-a-body-within-the-limit-is-read-whole
  (multiple-value-bind (octets status)
      (read-body-within (stages-chunker (list (stages-octets "ab") (stages-octets "cde"))) 5)
    (is eq :complete status)
    (is equalp (stages-octets "abcde") octets)
    (true (typep octets '(simple-array (unsigned-byte 8) (*)))))
  (multiple-value-bind (octets status)
      (read-body-within (stages-chunker (list (stages-octets "abcde"))) 5)
    (is eq :complete status)
    (is equalp (stages-octets "abcde") octets)))

(define-test stages-a-body-one-octet-over-the-limit-is-too-large
  (multiple-value-bind (octets status)
      (read-body-within (stages-chunker (list (stages-octets "ab") (stages-octets "cdef"))) 5)
    (is eq :too-large status)
    (is eq nil octets))
  (multiple-value-bind (octets status)
      (read-body-within (stages-chunker (list (stages-octets "abcdef"))) 5)
    (is eq :too-large status)
    (is eq nil octets)))

(define-test stages-a-limit-of-zero-takes-only-an-empty-body
  (multiple-value-bind (octets status) (read-body-within (stages-chunker '()) 0)
    (is eq :complete status)
    (is equalp (stages-octets) octets)
    (is = 0 (length octets)))
  (multiple-value-bind (octets status)
      (read-body-within (stages-chunker (list (stages-octets) (stages-octets))) 0)
    (is eq :complete status)
    (is = 0 (length octets)))
  (multiple-value-bind (octets status)
      (read-body-within (stages-chunker (list (stages-octets 65))) 0)
    (is eq :too-large status)
    (is eq nil octets)))

(define-test stages-empty-chunks-are-no-end
  (multiple-value-bind (octets status)
      (read-body-within (stages-chunker (list (stages-octets) (stages-octets "a")
                                              (stages-octets) (stages-octets "b")))
                        10)
    (is eq :complete status)
    (is equalp (stages-octets "ab") octets)))

(define-test stages-no-chunk-is-read-after-the-limit-is-passed-or-the-body-ends
  (multiple-value-bind (function count)
      (stages-chunker (list (stages-octets "ab") (stages-octets "cd") (stages-octets "ef")))
    (is eq :too-large (nth-value 1 (read-body-within function 3)))
    (is = 2 (first count)))
  (multiple-value-bind (function count)
      (stages-chunker (list (stages-octets "abcdefgh") (stages-octets "x")))
    (is eq :too-large (nth-value 1 (read-body-within function 3)))
    (is = 1 (first count)))
  ;; reaching the limit exactly is not passing it: the next chunk is read
  (multiple-value-bind (function count)
      (stages-chunker (list (stages-octets "abc") nil (stages-octets "x")))
    (is eq :complete (nth-value 1 (read-body-within function 3)))
    (is = 2 (first count)))
  (multiple-value-bind (function count)
      (stages-chunker (list (stages-octets "a") nil (stages-octets "b")))
    (is eq :complete (nth-value 1 (read-body-within function 9)))
    (is = 2 (first count))))

(define-test stages-the-octets-read-are-fresh
  (let* ((chunk (stages-octets "abc"))
         (octets (read-body-within (stages-chunker (list chunk)) 9)))
    (false (eq chunk octets))
    (setf (aref octets 0) 0)
    (is equalp (stages-octets "abc") chunk))
  (let ((first (read-body-within (stages-chunker '()) 9))
        (second (read-body-within (stages-chunker '()) 9)))
    (false (eq first second))))

(define-test stages-a-chunk-that-is-no-octet-vector-violates-the-protocol
  (dolist (bad (list :x "abc" '(1 2) 5 (make-array 2 :element-type '(unsigned-byte 16))
                     (make-array 2 :element-type '(unsigned-byte 8) :adjustable t)
                     (make-array 2 :element-type 'bit) (make-array 2 :initial-element 1)
                     (stages-octets 0) t))
    (when (typep bad '(simple-array (unsigned-byte 8) (*)))
      ;; the control: an octet vector is accepted
      (is eq :complete (nth-value 1 (read-body-within (stages-chunker (list bad)) 9))))
    (unless (typep bad '(simple-array (unsigned-byte 8) (*)))
      (is equal '(:violated :body)
          (stages-signal (lambda () (read-body-within (stages-chunker (list bad)) 9))))))
  ;; also a later chunk, and one that comes past the limit's first chunk
  (is equal '(:violated :body)
      (stages-signal (lambda () (read-body-within (stages-chunker (list (stages-octets "a") :x)) 9)))))

(define-test stages-the-body-reader-refuses-bad-arguments
  (let ((reader (stages-chunker '())))
    (dolist (bad '(nil :x "f" 5))
      (is eq :type-error (stages-signal (lambda () (read-body-within bad 5)))))
    (dolist (bad '(-1 1.5 "1" nil :x 1/2))
      (is eq :type-error (stages-signal (lambda () (read-body-within reader bad)))))))

(define-test stages-many-small-chunks-are-read-without-the-stack-or-quadratic-time
  (let* ((count 100000)
         (remaining (list count))
         (reader (lambda ()
                   (if (zerop (first remaining))
                       nil
                       (let ((chunk (make-array 1 :element-type '(unsigned-byte 8)
                                                  :initial-element (mod (first remaining) 251))))
                         (setf (first remaining) (1- (first remaining)))
                         chunk))))
         (outcome (handler-case
                      (sb-ext:with-timeout 5
                        (multiple-value-list (read-body-within reader 1000000)))
                    (sb-ext:timeout () :hung))))
    (is eq :complete (second outcome))
    (is = count (length (first outcome)))
    (is = (mod count 251) (aref (first outcome) 0))
    (is = (mod 1 251) (aref (first outcome) (1- count)))))

(define-test stages-a-reader-that-reuses-its-vector-does-not-corrupt-the-body
  (let* ((shared (stages-octets "ab"))
         (step (list 0))
         (reader (lambda ()
                   (let ((n (first step)))
                     (setf (first step) (1+ n))
                     (case n
                       (0 (replace shared (stages-octets "ab")) shared)
                       (1 (replace shared (stages-octets "cd")) shared)
                       (t nil))))))
    (multiple-value-bind (octets status) (read-body-within reader 10)
      (is eq :complete status)
      (is equalp (stages-octets "abcd") octets))))

;;; The stages, in pairs

(defparameter *stages-pairs*
  '((:admission :transport) (:transport :routing) (:routing :framing)
    (:framing :authentication) (:authentication :fence-entry) (:fence-entry :rate-limit)
    (:rate-limit :validator) (:validator :body) (:body :idempotency)
    (:idempotency :handler))
  "Every adjacent pair of stages, in the order of +REQUEST-STAGES+ and then the
handler.")

(defun stages-stage-code (stage)
  "The code of the refusal of STAGE in a run of STAGES-RUN with STAGE in REFUSE-AT."
  (ecase stage
    ((:admission :transport :authentication :fence-entry :rate-limit :idempotency)
     (stages-refused-code stage))
    (:routing "not_found")
    (:framing "payload_too_large")
    (:validator "precondition_required")
    (:body "malformed_request")))

(defun stages-stage-function (stage)
  "The name of the recorded function of STAGE, or NIL for a stage that is made
by the library alone."
  (ecase stage
    ((:admission :transport :authentication :fence-entry :rate-limit :idempotency :handler) stage)
    ((:routing :framing :validator) nil)
    (:body :validate)))

(defun stages-check-pair (earlier later)
  "Check that a request both EARLIER and LATER refuse gets the refusal of
EARLIER and no call of LATER's function; and that each refuses alone."
  (let ((both (stages-run :refuse-at (if (eq later :handler) (list earlier) (list earlier later))))
        (alone (and (not (eq later :handler)) (stages-run :refuse-at (list later)))))
    (is eq :refused (stages-result-outcome both))
    (is eq earlier (stages-refusal-stage both))
    (is string= (stages-stage-code earlier) (stages-code both))
    (when (stages-stage-function later)
      (false (stages-called? both (stages-stage-function later))))
    (false (stages-called? both :handler))
    ;; a refusal at any stage before :body has read none of the body
    (when (member earlier (stages-stages-before-body))
      (is = 0 (stages-result-reads both)))
    (when (and alone (member later (stages-stages-before-body)))
      (is = 0 (stages-result-reads alone)))
    (when alone
      (is eq :refused (stages-result-outcome alone))
      (is eq later (stages-refusal-stage alone))
      (is string= (stages-stage-code later) (stages-code alone)))))

(define-test stages-a-request-two-adjacent-stages-refuse-gets-the-earlier-refusal
  (dolist (pair *stages-pairs*)
    (stages-check-pair (first pair) (second pair)))
  (is = 10 (length *stages-pairs*)))

(define-test stages-the-pairs-are-the-stages-in-order
  (is equal (append +request-stages+ '(:handler))
      (cons (first (first *stages-pairs*)) (mapcar #'second *stages-pairs*)))
  (is equal '(:admission :transport :routing :framing :authentication :fence-entry
              :rate-limit :validator :body :idempotency)
      +request-stages+))

(define-test stages-a-request-no-stage-refuses-is-handled
  (let ((result (stages-run)))
    (is eq :handled (stages-result-outcome result))
    (is eq :result (stages-result-value result))
    (is equal '(:admission :transport :authentication :fence-entry :rate-limit :validate
                :idempotency :handler)
        (stages-names result))
    ;; the chunk and then the end of the body
    (is = 2 (stages-result-reads result))))

(define-test stages-the-route-answers-come-before-framing
  ;; a request that has no route has no operation: its framing is not judged
  (let ((result (stages-run :answer :method-not-allowed :allow '(:get :put)
                            :head (stages-head :content-length 5000 :content-type "text/plain"
                                               :accept "text/html"))))
    (is eq :refused (stages-result-outcome result))
    (is string= "method_not_allowed" (stages-code result))
    (is eq :routing (stages-refusal-stage result))
    (is equal '(:get :put) (refusal-allow (stages-result-value result)))
    (is equal '(:admission :transport) (stages-names result)))
  (let ((result (stages-run :answer :not-found)))
    (is string= "not_found" (stages-code result))
    (is eq :routing (stages-refusal-stage result))
    (is equal '() (refusal-allow (stages-result-value result)))))

(define-test stages-inside-framing-413-comes-before-415-before-406
  (let ((bad-type "text/plain") (bad-accept "text/html"))
    (flet ((code (length type accept)
             (stages-code (stages-run :limit 100
                                      :head (stages-head :content-length length
                                                         :content-type type :accept accept)))))
      (is string= "payload_too_large" (code 101 bad-type bad-accept))
      (is string= "unsupported_media_type" (code 100 bad-type bad-accept))
      (is string= "unsupported_media_type" (code nil nil bad-accept))
      (is string= "not_acceptable" (code 100 "application/json" bad-accept))
      (is eq :handled (code 100 "application/json" nil))
      (is eq :handled (code nil "application/json" "*/*")))
    ;; each is a framing refusal, and none has read the body or called the later stages
    (dolist (head (list (stages-head :content-length 101)
                        (stages-head :content-type "text/plain")
                        (stages-head :accept "text/html")))
      (let ((result (stages-run :limit 100 :head head)))
        (is eq :framing (stages-refusal-stage result))
        (is = 0 (stages-result-reads result))
        (is equal '(:admission :transport) (stages-names result))))))

(define-test stages-inside-the-body-413-comes-before-malformed-before-validation
  ;; the declared length is small: only the reading finds the body too large
  (let ((result (stages-run :limit 4 :refuse-at '(:body)
                            :chunks (list (stages-octets "{") (stages-octets "abcd")))))
    (is string= "payload_too_large" (stages-code result))
    (is eq :body (stages-refusal-stage result))
    (is = 2 (stages-result-reads result))
    (false (stages-called? result :validate)))
  ;; at the limit the body is read whole, found malformed, and not validated
  (let ((result (stages-run :limit 4 :refuse-at '(:body) :chunks (list (stages-octets "{abc")))))
    (is string= "malformed_request" (stages-code result))
    (is eq :body (stages-refusal-stage result))
    (false (stages-called? result :validate)))
  ;; a good body reaches the service's validation, which may refuse
  (let ((result (stages-run :overrides (list (cons :validate
                                                   (lambda (&rest arguments)
                                                     (declare (ignore arguments))
                                                     (values :refuse
                                                             (outcome-refusal :validation-failed))))))))
    (is string= "validation_error" (stages-code result))
    (is eq :body (stages-refusal-stage result))
    (true (stages-called? result :validate))
    (false (stages-called? result :idempotency))))

(define-test stages-the-service-sees-the-parsed-body-and-the-request
  (let* ((request (list :query (list (cons "a" "1")) :if-match "\"v1\""))
         (result (stages-run :request (append *stages-full-request* '(:query ("a")))
                             :request-value request
                             :chunks (list (stages-octets "{\"a\":") (stages-octets "1}")))))
    (is eq :handled (stages-result-outcome result))
    (destructuring-bind (context given body) (stages-args result :validate)
      (is eq :context context)
      (is eq request given)
      (is equalp (konbini.lib.json:parse-json (stages-octets "{\"a\":1}")) body))
    ;; the input is what VALIDATE passed, and the gate and the handler get it, and
    ;; the same request, with the fence; the gate has the octets besides, as they
    ;; were sent, and the handler what the gate passed
    (destructuring-bind (context given input octets key) (stages-args result :idempotency)
      (is eq :context context) (is eq request given) (is eq :input input)
      (is equal "key-1" key)
      (is equalp (stages-octets "{\"a\":1}") octets))
    (destructuring-bind (context given input passed) (stages-args result :handler)
      (is eq :context context) (is eq request given) (is eq :input input)
      (is eq :keyed passed))
    (destructuring-bind (context given) (stages-args result :fence-entry)
      (is eq :context context) (is eq request given))))

(define-test stages-the-request-is-passed-on-whatever-it-is
  (dolist (request (list nil :a-keyword "text" 5 (list 1 2) (cons 1 2)
                         (list* :a 1 :tail) (make-hash-table)))
    (let ((result (stages-run :request-value request)))
      (is eq :handled (stages-result-outcome result))
      (is eq request (second (stages-args result :fence-entry)))
      (is eq request (second (stages-args result :validate)))
      (is eq request (second (stages-args result :idempotency)))
      (is eq request (second (stages-args result :handler))))))

;;; The octets of the body and the value of the gate (stage 6)

(defun stages-octet-vector? (value)
  "True when VALUE is a vector of octets, the empty one included."
  (typep value '(simple-array (unsigned-byte 8) (*))))

(define-test stages-the-gate-alone-is-given-the-octets-as-they-were-sent
  ;; the white space and the order of the members are the client's
  (let* ((sent "{ \"b\" : 1,\"a\":2 }")
         (result (stages-run :chunks (list (stages-octets "{ \"b\" ") (stages-octets)
                                           (stages-octets ": 1,\"a\":2 }")))))
    (is eq :handled (stages-result-outcome result))
    (let ((octets (fourth (stages-args result :idempotency))))
      (true (stages-octet-vector? octets))
      (is equalp (stages-octets sent) octets))
    (dolist (name (remove :idempotency (stages-names result)))
      (false (some #'stages-octet-vector? (stages-args result name)) "~A" name))))

(define-test stages-the-gate-of-an-operation-without-a-body-is-given-no-octets
  (let ((result (stages-run :request '(:idempotency-key :accepted :body :none)
                            :chunks (list (stages-octets "never read")))))
    (is eq :handled (stages-result-outcome result))
    (is = 0 (stages-result-reads result))
    (let ((octets (fourth (stages-args result :idempotency))))
      (true (stages-octet-vector? octets))
      (is = 0 (length octets)))))

(define-test stages-the-handler-is-given-what-the-gate-passed
  (dolist (passed (list t :keyed (list 1) (lambda () 1)))
    (flet ((run (&rest arguments)
             (apply #'stages-run
                    :overrides (list (cons :idempotency (lambda (&rest arguments)
                                                          (declare (ignore arguments))
                                                          (values :pass passed)))
                                     (cons :authentication
                                           (lambda (&rest arguments)
                                             (declare (ignore arguments))
                                             (values :pass :context :private))))
                    arguments)))
      (is equal (list :context *stages-request* :input passed)
          (stages-args (run) :handler))
      ;; after the ticket and before the private value
      (is equal (list :context *stages-request* :input :ticket passed :private)
          (stages-args (run :private-value? t
                            :request '(:body :json :idempotency-key :accepted
                                       :budget :after-validation))
                       :handler))
      ;; no key was sent: the argument is there and is NIL
      (is equal (list :context *stages-request* :input nil)
          (stages-args (run :head (stages-head :idempotency-key nil)) :handler))
      ;; the operation takes no key: there is no such argument
      (is equal (list :context *stages-request* :input)
          (stages-args (run :request '(:body :json)) :handler)))))

;;; What a stage skips

(define-test stages-an-operation-without-authentication-skips-three-stages
  (let ((result (stages-run :request '(:authentication :none :body :json)
                            :refuse-at '(:authentication :fence-entry :rate-limit))))
    (is eq :handled (stages-result-outcome result))
    (is equal '(:admission :transport :validate :handler) (stages-names result))
    (is equal (list nil *stages-request* :input) (stages-args result :handler))
    (is eq nil (first (stages-args result :validate)))
    (is eq *stages-request* (second (stages-args result :validate)))))

(define-test stages-an-operation-without-a-fence-skips-the-fence
  (let ((result (stages-run :fence? nil :refuse-at '(:fence-entry))))
    (is eq :handled (stages-result-outcome result))
    (false (stages-called? result :fence-entry))
    (true (stages-called? result :rate-limit))))

(define-test stages-an-operation-without-a-body-reads-none
  (let ((result (stages-run :request '(:validator :none) :read-chunk? nil
                            :head (stages-head :content-length nil))))
    (is eq :handled (stages-result-outcome result))
    (is = 0 (stages-result-reads result))
    ;; VALIDATE gets a body of NIL, and the input is what it answers
    (is equal (list :context *stages-request* nil) (stages-args result :validate))
    (is equal (list :context *stages-request* :input) (stages-args result :handler)))
  ;; with no VALIDATE the input is the body: NIL
  (let ((result (stages-run :request '(:validator :none) :read-chunk? nil :validate? nil
                            :head (stages-head :content-length 0))))
    (is eq :handled (stages-result-outcome result))
    (is equal (list :context *stages-request* nil) (stages-args result :handler)))
  ;; the limit is MAX-BODY-BYTES for every operation, and a body of an operation
  ;; with none is never read here, whatever its length
  (let ((result (stages-run :request '() :head (stages-head :content-length 1)
                            :read-chunk? nil)))
    (is eq :handled (stages-result-outcome result))
    (is = 0 (stages-result-reads result)))
  (let ((result (stages-run :request '() :head (stages-head :content-length 1000)
                            :read-chunk? nil)))
    (is eq :handled (stages-result-outcome result))
    (is = 0 (stages-result-reads result)))
  (let ((result (stages-run :request '() :head (stages-head :content-length 1001)
                            :read-chunk? nil)))
    (is string= "payload_too_large" (stages-code result))
    (is eq :framing (stages-refusal-stage result))
    (is = 0 (stages-result-reads result)))
  (dolist (length '(0 nil))
    (is eq :handled (stages-result-outcome
                     (stages-run :request '() :method :delete :read-chunk? nil
                                 :head (stages-head :content-length length
                                                    :content-type nil))))))

(define-test stages-an-operation-with-no-validator-ignores-if-match
  (dolist (if-match '(nil "" "  " "\"v1\""))
    (is eq :handled (stages-result-outcome
                     (stages-run :request '(:body :json)
                                 :head (stages-head :if-match if-match))))))

(define-test stages-a-validator-wants-an-if-match-that-has-a-character
  (dolist (if-match '(nil "" " " "   " "	" " 	 "))
    (let ((result (stages-run :head (stages-head :if-match if-match))))
      (is string= "precondition_required" (stages-code result))
      (is eq :validator (stages-refusal-stage result))))
  (dolist (if-match '("\"v1\"" "x" "*" " x " "W/\"v\"" "\"\""))
    (is eq :handled (stages-result-outcome (stages-run :head (stages-head :if-match if-match))))))

(define-test stages-the-gate-runs-only-for-an-operation-that-takes-a-key-and-a-request-with-one
  (let ((result (stages-run :request '(:body :json :idempotency-key :none))))
    (is eq :handled (stages-result-outcome result))
    (false (stages-called? result :idempotency)))
  (let ((result (stages-run :request '(:body :json))))
    (false (stages-called? result :idempotency)))
  (let ((result (stages-run :head (stages-head :idempotency-key nil)
                            :refuse-at '(:idempotency))))
    (is eq :handled (stages-result-outcome result))
    (false (stages-called? result :idempotency)))
  ;; a key and no function: the stages do not fit, and nothing is called
  (let ((result (stages-run :gate? nil)))
    (is eq :type-error (stages-result-outcome result))
    (is = 0 (length (stages-result-calls result))))
  (let ((result (stages-run)))
    (true (stages-called? result :idempotency))))

(define-test stages-an-operation-with-no-validate-function-passes-the-body-on
  (let ((result (stages-run :validate? nil)))
    (is equal '(:context) (list (first (stages-args result :handler))))
    (is equalp (konbini.lib.json:parse-json (stages-octets "{}"))
        (third (stages-args result :handler))))
  (let ((result (stages-run :validate? nil :request '(:validator :none))))
    (is eq nil (third (stages-args result :handler)))))

(define-test stages-a-non-json-operation-is-not-judged-for-acceptability
  (let ((head (stages-head :accept "text/html")))
    (is eq :handled (stages-result-outcome (stages-run :kind :non-json :head head)))
    (is string= "not_acceptable" (stages-code (stages-run :kind :normal :head head)))
    (is string= "not_acceptable" (stages-code (stages-run :kind :administration :head head))))
  ;; but its length and its media type are
  (is string= "payload_too_large"
      (stages-code (stages-run :kind :non-json :limit 1 :head (stages-head :content-length 2))))
  (is string= "unsupported_media_type"
      (stages-code (stages-run :kind :non-json :head (stages-head :content-type "text/plain")))))

;;; The media type and the Accept header

(defun stages-media-outcome (content-type &optional (body :json))
  "What the operation of BODY (:JSON or :MERGE-PATCH) does with a request of
CONTENT-TYPE: :OK, or the code of the refusal."
  (let ((result (if (eq body :json)
                    (stages-run :head (stages-head :content-type content-type))
                    (stages-run :method :patch
                                :request '(:validator :required :body :merge-patch)
                                :head (stages-head :content-type content-type)))))
    (if (eq :handled (stages-result-outcome result)) :ok (stages-code result))))

(defun stages-accept-outcome (accept)
  (let ((result (stages-run :head (stages-head :accept accept))))
    (if (eq :handled (stages-result-outcome result)) :ok (stages-code result))))

(define-test stages-the-media-type-rule-by-table
  (dolist (type '("application/json" "APPLICATION/JSON" "Application/Json"
                  " application/json" "application/json " "  application/json  "
                  "	application/json	"
                  "application/json; charset=utf-8" "application/json;charset=utf-8"
                  "application/json;  charset=utf-8  " "application/json ;charset=utf-8"
                  "application/json; charset=UTF-8" "application/json; CHARSET=utf-8"
                  "application/json; charset=\"utf-8\"" "application/json; charset=\"UTF-8\""
                  "application/json; Charset=Utf-8"))
    (is eq :ok (stages-media-outcome type)))
  (dolist (type '(nil "" " " "text/plain" "application/jsonx" "application/json-seq"
                  "application/merge-patch+json" "application/xml" "json" "application/"
                  "application/ json" "application /json" "application/json,application/json"
                  "application/json; charset=latin1" "application/json; charset=utf-16"
                  "application/json; charset=utf8" "application/json; charset=\"latin1\""
                  "application/json; charset=\"utf-8" "application/json; charset=utf-8\""
                  "application/json; charset=" "application/json; charset"
                  "application/json; charset='utf-8'"
                  "application/json; boundary=x" "application/json; q=1"
                  "application/json; version=2"
                  "application/json; charset=utf-8; boundary=x"
                  "application/json; boundary=x; charset=utf-8"
                  "application/json; charset=utf-8; charset=utf-8"
                  "application/json;;" "application/json;" "application/json; "
                  "application/json; charset=utf-8;"
                  ;; the parameter name is the whole name
                  "application/json; charsetx=utf-8" "application/json; xcharset=utf-8"
                  "application/json; charset2=utf-8" "application/json;charsets=utf-8"
                  ;; no white space around the equals sign
                  "application/json; charset = utf-8" "application/json; charset =utf-8"
                  "application/json; charset= utf-8" "application/json; charset=\" utf-8\""
                  "application/json; charset=\"utf-8 \"" "application/json; charset=\" utf-8 \""
                  "application/json; charset=	utf-8"
                  ;; a quoted value opens and closes with a double quote
                  "application/json; charset=\"utf-8'" "application/json; charset='utf-8\""
                  "application/json; charset=\"\"" "application/json; charset=\""
                  "application/json; charset=\"\"utf-8\"\""
                  "application/json; charset=utf-8x"))
    (is equal "unsupported_media_type" (stages-media-outcome type)))
  ;; the fold is of ASCII letters only: LONG S (U+017F) is no s, and KELVIN SIGN
  ;; (U+212A) is no k
  (let ((long-s (code-char #x17f)) (kelvin (code-char #x212a)))
    (dolist (type (list (format nil "application/j~Con" long-s)
                        (format nil "application/json; char~Cet=utf-8" long-s)
                        (format nil "application/json; charset=utf-8~C" kelvin)
                        (format nil "application/json; charset=\"utf-8~C\"" kelvin)
                        (format nil "application/json~C" kelvin)
                        (format nil "~Capplication/json" kelvin)))
      (is equal "unsupported_media_type" (stages-media-outcome type)))
    (is equal "unsupported_media_type"
        (stages-media-outcome (format nil "application/merge-patch+j~Con" long-s) :merge-patch))
    (is eq nil (konbini.lib.http::%ascii-equal? (format nil "j~Con" long-s) "json"))
    (is eq nil (konbini.lib.http::%ascii-equal? (format nil "~C" kelvin) "k"))
    (is eq nil (konbini.lib.http::%ascii-equal? "k" (format nil "~C" kelvin)))
    (true (konbini.lib.http::%ascii-equal? "JsOn" "jSoN"))))

(define-test stages-a-declared-length-of-zero-changes-no-media-type-judgement
  (dolist (length '(0 nil 2))
    (dolist (type '(nil "" "text/plain" "application/jsonx" "application/json; charsetx=utf-8"))
      (let ((result (stages-run :head (stages-head :content-length length :content-type type))))
        (is string= "unsupported_media_type" (stages-code result))
        (is eq :framing (stages-refusal-stage result))
        (is = 0 (stages-result-reads result))))
    (is eq :handled (stages-result-outcome
                     (stages-run :head (stages-head :content-length length))))))

(define-test stages-the-merge-patch-media-type-is-its-own
  (dolist (type '("application/merge-patch+json" "Application/Merge-Patch+JSON"
                  " application/merge-patch+json; charset=utf-8"
                  "application/merge-patch+json;charset=\"UTF-8\""))
    (is eq :ok (stages-media-outcome type :merge-patch)))
  (dolist (type '(nil "application/json" "application/merge-patch+json; charset=latin1"
                  "application/merge-patch+json; x=1" "application/merge-patch" "text/plain"
                  "application/merge-patch+json; charset=utf-8; charset=utf-8"))
    (is equal "unsupported_media_type" (stages-media-outcome type :merge-patch))))

(define-test stages-the-accept-rule-by-table
  (dolist (accept '(nil "" " " "	" "   	  "
                    "application/json" "APPLICATION/JSON" " application/json "
                    "application/*" "*/*" "application/json;q=1" "application/json; q=0.5"
                    "application/json;q=0.001" "application/json;q=0.1" "*/*;q=0.1"
                    "application/*;q=1.0" "application/json;Q=1" "application/json; q=1; level=1"
                    "application/json;level=1" "application/json;charset=utf-8"
                    "text/html, application/json" "text/html,*/*;q=0.8"
                    "text/html;q=0.9, application/*;q=0.1" "text/html, , application/json"
                    "application/json;q=0, application/json"
                    "text/html;q=0, application/json" "application/xml, application/json;q=0.2"
                    "text/html, application/json;q=00.5"
                    ;; an element that is empty or all white space is ignored
                    "," ", ," " , 	," ",,,"
                    ;; the most specific range decides
                    "*/*;q=0, application/json" "*/*;q=0, application/*" "application/*;q=0, application/json"
                    "text/html, */*;q=0.1" "application/*;q=0, application/json;q=0.1, */*;q=0"
                    ;; of several of the deciding range, any positive one admits
                    "application/json;q=0, application/json;q=0.2"
                    "application/json;q=0, application/json"
                    ;; the first q decides, and it need not be the first parameter
                    "application/json;q=1;q=0" "application/json;v=1;q=1"
                    "application/json; level=1; q=0.5" "application/json;Q=0.5"
                    "application/json;q=1.;x=0" "application/json;q=.5" "application/json;q=0.0001"
                    "application/json;q=000010"))
    (is eq :ok (stages-accept-outcome accept)))
  (dolist (accept '("text/html" "text/*" "application/xml" "application/jsonx" "image/*"
                    "application/json;q=0" "application/json;q=0.0" "application/json;q=0.000"
                    "application/json; q=0" "application/json;Q=0" "*/*;q=0" "application/*;q=0.0"
                    "application/json;q=0, */*;q=0" "text/html, application/json;q=0"
                    ;; the most specific range decides, whatever the others say
                    "application/json;q=0, */*" "application/json;q=0, application/*"
                    "application/*;q=0, */*" "application/json;q=0, application/*, */*"
                    "application/json;q=0;q=1" "application/json;v=1;q=0"
                    "application/json;v=1;q=0, */*" "application/json; level=1; q=0.0"
                    "application/json;Q=0.0" "application/json;q=0.0.1"
                    "application/json;q=0..1" "application/json;q=."
                    "application/json;q=0.0.0" "text/html, application/json;q=0, text/plain"
                    ;; a digit of another script is no digit: Arabic-Indic zero, fullwidth zero
                    "application/json;q=٠" "application/json;q=０" "application/json;q=0.٥"
                    "application/json;q=١" "application/json;q=１" "application/json;q=0.５"
                    "application/json;q=1e0" "application/json;q=+1" "application/json;q= "
                    "text/html, text/plain;q=0.5" "application/json;q=abc" "application/json;q="
                    "application/json;q=-1" "*" "application" "application/" "/*" "*/json"
                    "json" "text/html, ," "application/json q=1" "application/jsonp;q=1"
                    "text/html;format=application/json"))
    (is equal "not_acceptable" (stages-accept-outcome accept))))

;;; The stage protocol

(defparameter *stages-garbage*
  (list (lambda (&rest arguments) (declare (ignore arguments)) (values))
        (lambda (&rest arguments) (declare (ignore arguments)) nil)
        (lambda (&rest arguments) (declare (ignore arguments)) (values :maybe 1))
        (lambda (&rest arguments) (declare (ignore arguments)) (values "pass" 1))
        (lambda (&rest arguments) (declare (ignore arguments)) (values nil :context))
        (lambda (&rest arguments) (declare (ignore arguments)) (values :refuse 5))
        (lambda (&rest arguments) (declare (ignore arguments)) (values :refuse nil))
        (lambda (&rest arguments) (declare (ignore arguments)) (values :refuse "unauthorized"))
        (lambda (&rest arguments) (declare (ignore arguments)) (values :refuse :unauthorized))
        (lambda (&rest arguments) (declare (ignore arguments)) (values :replay "hush"))
        (lambda (&rest arguments) (declare (ignore arguments)) (values :handled "hush")))
  "Answers that are no answer of the stage protocol; the last two are the
protocol's words, but none a stage may give.")

(defparameter *stages-functions*
  '((:admission :admission) (:transport :transport) (:authentication :authentication)
    (:rate-limit :rate-limit) (:fence-entry :fence-entry) (:validate :body)
    (:idempotency :idempotency))
  "The name of each recorded stage function, and the stage it is of.")

(define-test stages-a-function-that-answers-garbage-violates-the-protocol
  (dolist (entry *stages-functions*)
    (let ((name (first entry)))
      (dolist (garbage *stages-garbage*)
        ;; the gate may answer :replay, so it is no garbage there
        (unless (and (eq name :idempotency)
                     (equal (multiple-value-list (funcall garbage)) '(:replay "hush")))
          (let ((result (stages-run :overrides (list (cons name garbage)))))
            (is eq :violated (stages-result-outcome result))
            (is eq (second entry) (stages-result-value result))
            (false (stages-called? result :handler))))))))

(define-test stages-a-violation-ends-the-run-at-its-stage
  (let ((result (stages-run :overrides (list (cons :transport (lambda () (values :maybe 1)))))))
    (is eq :violated (stages-result-outcome result))
    (is equal '(:admission :transport) (stages-names result)))
  (let ((result (stages-run :overrides (list (cons :rate-limit (lambda (context)
                                                                  (declare (ignore context))
                                                                  :passed))))))
    (is equal '(:admission :transport :authentication :fence-entry :rate-limit)
        (stages-names result))))

(define-test stages-authentication-must-pass-a-context
  (let ((result (stages-run :overrides (list (cons :authentication
                                                   (lambda (&rest arguments)
                                                     (declare (ignore arguments))
                                                     (values :pass nil)))))))
    (is eq :violated (stages-result-outcome result))
    (is eq :authentication (stages-result-value result))
    (false (stages-called? result :fence-entry)))
  (is eq :handled
      (stages-result-outcome
       (stages-run :overrides (list (cons :authentication
                                          (lambda (&rest arguments)
                                            (declare (ignore arguments))
                                            (values :pass 0)))))))
  ;; the others may pass NIL
  (is eq :handled
      (stages-result-outcome
       (stages-run :overrides (list (cons :admission (lambda () (values :pass nil)))
                                    (cons :transport (lambda () (values :pass nil)))
                                    (cons :rate-limit (lambda (context)
                                                        (declare (ignore context))
                                                        (values :pass nil))))))))

(define-test stages-authentication-is-called-with-the-route-and-the-head
  (let* ((head (stages-head))
         (result (stages-run
                  :head head
                  :overrides (list (cons :transport (lambda () (values :pass :transported)))))))
    (destructuring-bind (route given connection) (stages-args result :authentication)
      (is eq :transported connection)
      (true (route? route))
      (is string= "archives.thing" (operation-id (route-operation route)))
      (is eq head given))
    (is equal '(:context) (stages-args result :rate-limit))
    (is equal (list :context *stages-request*) (stages-args result :fence-entry))
    (is equal '() (stages-args result :admission))
    (is equal '() (stages-args result :transport))))

(define-test stages-the-gate-may-replay
  (let ((result (stages-run :overrides (list (cons :idempotency
                                                   (lambda (&rest arguments)
                                                     (declare (ignore arguments))
                                                     (values :replay "stored")))))))
    (is eq :replayed (stages-result-outcome result))
    (is string= "stored" (stages-result-value result))
    (false (stages-called? result :handler)))
  (let ((result (stages-run :overrides (list (cons :idempotency
                                                   (lambda (&rest arguments)
                                                     (declare (ignore arguments))
                                                     (values :replay nil)))))))
    (is eq :replayed (stages-result-outcome result))
    (false (stages-called? result :handler))))

(define-test stages-a-replay-from-another-stage-is-a-violation
  (dolist (entry *stages-functions*)
    (unless (eq (first entry) :idempotency)
      (let ((result (stages-run :overrides (list (cons (first entry)
                                                       (lambda (&rest arguments)
                                                         (declare (ignore arguments))
                                                         (values :replay "stored")))))))
        (is eq :violated (stages-result-outcome result))
        (is eq (second entry) (stages-result-value result))))))

(define-test stages-a-refusal-is-returned-fresh-with-its-stage
  (let* ((issue (make-validation-issue :body "c" "d"))
         (original (make-refusal "rate_limited" :issues (list issue) :retry-after 7
                                                :allow '(:get)))
         (function (lambda (&rest arguments) (declare (ignore arguments))
                     (values :refuse original))))
    (dolist (entry *stages-functions*)
      (let* ((result (stages-run :overrides (list (cons (first entry) function))))
             (refusal (stages-result-value result)))
        (is eq :refused (stages-result-outcome result))
        (false (eq original refusal))
        (is eq (second entry) (refusal-stage refusal))
        (is string= "rate_limited" (refusal-code refusal))
        (is equal (list issue) (refusal-issues refusal))
        (is = 7 (refusal-retry-after refusal))
        (is equal '(:get) (refusal-allow refusal))
        (is eq nil (refusal-stage original))
        (false (stages-called? result :handler))))))

(define-test stages-the-refusals-of-the-library-are-fresh-and-stamped
  (dolist (case '((:routing "not_found") (:framing "payload_too_large")
                  (:validator "precondition_required") (:body "malformed_request")))
    (let ((first (stages-run :refuse-at (list (first case))))
          (second (stages-run :refuse-at (list (first case)))))
      (false (eq (stages-result-value first) (stages-result-value second)))
      (is eq (first case) (stages-refusal-stage first))
      (is string= (second case) (stages-code first))
      (is equal '() (refusal-issues (stages-result-value first)))
      (is eq nil (refusal-retry-after (stages-result-value first))))))

(define-test stages-every-code-the-stages-make-is-a-required-problem
  (let ((required (mapcar #'car +required-problems+))
        (results (list (stages-run :refuse-at '(:routing))
                       (stages-run :answer :method-not-allowed)
                       (stages-run :refuse-at '(:framing))
                       (stages-run :head (stages-head :content-type "text/plain"))
                       (stages-run :head (stages-head :accept "text/html"))
                       (stages-run :refuse-at '(:validator))
                       (stages-run :refuse-at '(:body))
                       (stages-run :limit 1 :chunks (list (stages-octets "{}"))))))
    (is equal '("not_found" "method_not_allowed" "payload_too_large" "unsupported_media_type"
                "not_acceptable" "precondition_required" "malformed_request"
                "payload_too_large")
        (mapcar #'stages-code results))
    (dolist (result results)
      (true (member (stages-code result) required :test #'string=))
      (true (refusal-problem (problems-catalog) (stages-result-value result) *problems-id*)))))

(define-test stages-arguments-of-the-wrong-type-are-refused-before-any-function-is-called
  (flet ((bad (&rest arguments)
           (let ((result (apply #'stages-run arguments)))
             (is eq :type-error (stages-result-outcome result))
             (is = 0 (length (stages-result-calls result)))
             (is = 0 (stages-result-reads result)))))
    (bad :application nil)
    (bad :application :stages)
    (bad :head :not-a-head :raw '(:max-body-bytes 5))
    (dolist (max '(nil -1 1.5 "10" :big))
      (bad :raw (list :max-body-bytes max)))
    (dolist (route '(nil :route "route"))
      (bad :raw (list :route route)))
    (dolist (operation '(nil :operation))
      (bad :raw (list :operation-stages operation)))
    ;; the limit is required for an operation with no body too
    (dolist (max '(nil -1 "10"))
      (bad :request '(:validator :none) :read-chunk? nil :raw (list :max-body-bytes max)))
    (bad :request '() :method :delete :read-chunk? nil :raw '(:max-body-bytes nil))
    (dolist (read-chunk '(:x "f" 5))
      (bad :raw (list :read-chunk read-chunk)))
    ;; an operation that declares a body needs a reader
    (bad :raw '(:read-chunk nil))
    (bad :read-chunk? nil)
    (bad :answer :method-not-allowed :raw '(:allow :get))
    (bad :answer :method-not-allowed :raw '(:allow (:trace)))
    (bad :answer :method-not-allowed :raw '(:allow (:get . :put)))
    ;; the Allow of a 405 is a non-empty list of distinct methods
    (bad :answer :method-not-allowed :raw '(:allow nil))
    (bad :answer :method-not-allowed :raw '(:allow (:get :get)))
    (bad :answer :method-not-allowed :raw '(:allow (:get :put :get)))
    (bad :answer :bogus)
    (bad :answer nil)
    (bad :answer :found :raw '(:route nil)))
  ;; the arguments of an answer that is no route are not looked at
  (is eq :refused (stages-result-outcome
                   (stages-run :answer :not-found :raw '(:max-body-bytes nil :operation-stages nil))))
  (is eq :refused (stages-result-outcome
                   (stages-run :answer :method-not-allowed :raw '(:max-body-bytes nil)))))

;;; The order, as a property

(defun stages-stages-before-body ()
  "The stages that come before :BODY, in order."
  (subseq +request-stages+ 0 (position :body +request-stages+)))

(defun stages-expected-names (stop has?)
  "The functions a run calls when it ends at STOP, a stage, or :HANDLED, on an
operation that has the stages HAS? is true of: those of the stages before it,
in order, and its own when it is a function that refused; :HANDLER last when
nothing refused."
  (let* ((end (position stop +request-stages+))
         (before (remove-if-not has? (subseq +request-stages+ 0 end))))
    (remove nil (append (mapcar #'stages-stage-function before)
                        (cond ((eq stop :handled) (list :handler))
                              ((eq stop :body) '())
                              (t (list (stages-stage-function stop))))))))

(define-test stages-the-first-refusing-stage-the-operation-has-is-the-one-reported
  (let ((seen (make-hash-table)))
    (true (check-property
           "the first stage in order that refuses and that the operation has"
           (gen-tuple (gen-list (gen-integer 0 9) 12) (gen-integer 0 7))
           (lambda (input)
             (destructuring-bind (indexes flags) input
               (let* ((refuse-at (mapcar (lambda (index) (nth index +request-stages+)) indexes))
                      (authenticated? (logbitp 0 flags))
                      (validator? (logbitp 1 flags))
                      (key? (logbitp 2 flags))
                      (request (append (if authenticated? '() '(:authentication :none))
                                       (if validator? '(:validator :required) '())
                                       (if key? '(:idempotency-key :accepted) '())
                                       '(:body :json)))
                      (has? (lambda (stage)
                              (ecase stage
                                ((:admission :transport :routing :framing :body) t)
                                ((:authentication :fence-entry :rate-limit) authenticated?)
                                (:validator validator?)
                                (:idempotency key?))))
                      (result (stages-run :request request :refuse-at refuse-at))
                      (expected (find-if (lambda (stage)
                                           (and (member stage refuse-at) (funcall has? stage)))
                                         +request-stages+)))
                 (incf (gethash (or expected :none) seen 0))
                 (and (if expected
                          (and (eq :refused (stages-result-outcome result))
                               (eq expected (stages-refusal-stage result))
                               (string= (stages-stage-code expected) (stages-code result)))
                          (eq :handled (stages-result-outcome result)))
                      ;; no function of a later stage was called, and each earlier one once
                      (equal (stages-expected-names (or expected :handled) has?)
                             (stages-names result))
                      ;; a refusal before :body has read none of the body
                      (or (not (member expected (stages-stages-before-body)))
                          (zerop (stages-result-reads result)))))))
           :cases 600))
    ;; the generator reaches every stage, and the run in which none refuses
    (dolist (stage +request-stages+)
      (true (plusp (gethash stage seen 0))))
    (true (plusp (gethash :none seen 0)))))

;;; Examples that the order property also covers

(define-test stages-an-unauthenticated-operation-with-a-validator-still-wants-an-if-match
  (let ((result (stages-run :request '(:authentication :none :validator :required :body :json)
                            :head (stages-head :if-match nil))))
    (is eq :refused (stages-result-outcome result))
    (is string= "precondition_required" (stages-code result))
    (is eq :validator (stages-refusal-stage result))
    (is = 0 (stages-result-reads result))
    (is equal '(:admission :transport) (stages-names result)))
  (is eq :handled
      (stages-result-outcome
       (stages-run :request '(:authentication :none :validator :required :body :json)))))

(define-test stages-an-unauthenticated-operation-with-a-gate-still-has-its-gate-called
  ;; the manifest refuses this operation, so STAGES-ROUTE makes it with %MAKE-OPERATION
  (let* ((request '(:authentication :none :body :json :idempotency-key :accepted))
         (route (stages-route :request request))
         (result (stages-run :request request)))
    (is eq :accepted (operation-idempotency-key (route-operation route)))
    (is eq :none (operation-authentication (route-operation route)))
    (is eq :handled (stages-result-outcome result))
    (is equal '(:admission :transport :validate :idempotency :handler) (stages-names result))
    (is equalp (list nil *stages-request* :input (stages-octets "{}") "key-1")
        (stages-args result :idempotency))
    ;; and the gate may still refuse or replay
    (let ((refused (stages-run :request request :refuse-at '(:idempotency))))
      (is string= "refused_at_idempotency" (stages-code refused))
      (is eq :idempotency (stages-refusal-stage refused)))))

;;; Framing, pinned

(define-test stages-an-operation-with-no-body-is-judged-for-acceptability
  (dolist (method '(:get :delete))
    (let ((result (stages-run :method method :request '() :read-chunk? nil
                              :head (stages-head :content-length nil :content-type nil
                                                 :accept "text/html"))))
      (is eq :refused (stages-result-outcome result))
      (is string= "not_acceptable" (stages-code result))
      (is eq :framing (stages-refusal-stage result))
      (is = 0 (stages-result-reads result))
      (is equal '(:admission :transport) (stages-names result)))
    (is eq :handled
        (stages-result-outcome
         (stages-run :method method :request '() :read-chunk? nil
                     :head (stages-head :content-length nil :content-type nil
                                        :accept "application/json"))))))

(define-test stages-a-refusal-of-a-405-holds-its-own-copy-of-the-allow
  (let* ((allow (list :get :put))
         (result (stages-run :answer :method-not-allowed :allow allow))
         (refusal (stages-result-value result)))
    (is equal '(:get :put) (refusal-allow refusal))
    (setf (first allow) :delete (second allow) :post)
    (is equal '(:get :put) (refusal-allow refusal))))

(define-test stages-the-allow-of-a-405-is-a-non-empty-list-of-distinct-methods
  (dolist (allow '((:get) (:get :head :post :put :patch :delete) (:delete :get)))
    (is eq :refused (stages-result-outcome (stages-run :answer :method-not-allowed
                                                       :allow allow))))
  (dolist (allow '(nil (:get :get) (:post :put :post) (:options) (:get :trace)))
    (is eq :type-error (stages-result-outcome (stages-run :answer :method-not-allowed
                                                          :allow allow)))))

;;; A refusal's order and stamp

(define-test stages-make-refusal-checks-the-types-before-the-code
  (is eq :type-error
      (stages-signal (lambda () (make-refusal "Bad Code" :allow '(:trace)))))
  (is eq :type-error
      (stages-signal (lambda () (make-refusal "Bad Code" :issues '(1)))))
  (is eq :type-error
      (stages-signal (lambda () (make-refusal "Bad Code" :retry-after -1))))
  (is equal '(:problem-invalid :bad-refusal-code)
      (stages-signal (lambda () (make-refusal "Bad Code" :allow '(:get))))))

(define-test stages-a-refusal-that-already-has-a-stage-is-stamped-with-the-stage-returning-it-now
  (let* ((earlier (stages-result-value (stages-run :refuse-at '(:admission))))
         (function (lambda (&rest arguments) (declare (ignore arguments))
                     (values :refuse earlier))))
    (is eq :admission (refusal-stage earlier))
    (dolist (entry *stages-functions*)
      (let* ((result (stages-run :overrides (list (cons (first entry) function))))
             (refusal (stages-result-value result)))
        (is eq :refused (stages-result-outcome result))
        (is eq (second entry) (refusal-stage refusal))
        (is eq :admission (refusal-stage earlier))
        (is string= (refusal-code earlier) (refusal-code refusal))))))

;;; Printing

(define-test stages-printed-values-show-no-text-of-a-request
  (let* ((head (make-request-head :content-length 12 :content-type "hush/type"
                                  :accept "hush/accept" :if-match "hush-match"))
         (issue (make-validation-issue :query "hush_code" "hush detail" :parameter "hush_name"))
         (refusal (make-refusal "unauthorized" :issues (list issue)))
         (result (stages-run :overrides
                             (list (cons :transport
                                         (lambda () (values :refuse (make-refusal "unauthorized"
                                                                                   :issues (list issue))))))))
         (condition (handler-case (run-request-stages
                                   (make-application-stages
                                    :admit (lambda () (values :pass "hush"))
                                    :transport (lambda () (values :bogus "hush"))
                                    :authenticate #'identity :rate-limit #'identity)
                                   head :not-found)
                      (stage-protocol-violated (condition) condition)))
         (texts (list (prin1-to-string head) (princ-to-string head)
                      (prin1-to-string refusal) (princ-to-string refusal)
                      (prin1-to-string (stages-result-value result))
                      (prin1-to-string condition) (princ-to-string condition)
                      (prin1-to-string (list head refusal)))))
    (dolist (text texts)
      (false (search "hush" text)))
    (is string= "#<REQUEST-HEAD>" (prin1-to-string head))
    (is string= "#<REFUSAL unauthorized>" (prin1-to-string refusal))
    (is string= "#<REFUSAL unauthorized at transport>"
        (prin1-to-string (stages-result-value result)))
    (is string= "A function of stage transport answered outside the stage protocol."
        (princ-to-string condition))
    (is eq :transport (stage-protocol-violated-stage condition))))

;;; Stage 5: the declared query names and the patch object (WP15a)

(defun stages-query-run (names declared &rest keys &key (method :get) body &allow-other-keys)
  "A run of an operation of METHOD with BODY that declares the query names
DECLARED, for a request whose query has NAMES, in order."
  (apply #'stages-run
         :method method
         :request (append (list :query declared) (and body (list :body body)))
         :request-value (list :query (mapcar (lambda (name) (cons name "1")) names))
         :read-chunk? (and body t)
         (alexandria:remove-from-plist keys :method :body)))

(defun stages-issues (result)
  "(LOCATION CODE PARAMETER POINTER) of each issue of the refusal of RESULT."
  (mapcar (lambda (issue)
            (list (issue-location issue) (issue-code issue) (issue-parameter issue)
                  (issue-pointer issue)))
          (refusal-issues (stages-result-value result))))

(define-test stages-a-query-name-that-is-not-declared-is-refused-in-stage-body
  (let ((result (stages-query-run '("zz" "limit" "aa" "zz") '("limit" "tag"))))
    (is string= "validation_error" (stages-code result))
    (is eq :body (stages-refusal-stage result))
    (is equal '((:query "unknown_parameter" "zz" nil) (:query "unknown_parameter" "aa" nil))
        (stages-issues result))
    (false (stages-called? result :validate))
    (false (stages-called? result :idempotency))
    (false (stages-called? result :handler))))

(define-test stages-declared-query-names-pass-repeated-or-not
  (dolist (names '(() ("limit") ("tag" "tag" "limit")))
    (let ((result (stages-query-run names '("limit" "tag"))))
      (is eq :handled (stages-result-outcome result) "~S" names))))

(define-test stages-an-operation-that-declares-no-query-takes-none
  (dolist (keys '(() (:validate? nil)))
    (let ((result (apply #'stages-query-run '("limit") '() keys)))
      (is string= "validation_error" (stages-code result))
      (false (stages-called? result :handler))))
  (let ((result (stages-run :method :get :request '() :read-chunk? nil
                            :request-value (list :query (list (cons "a" "1"))))))
    (is string= "validation_error" (stages-code result))))

(define-test stages-the-query-is-checked-for-an-anonymous-operation
  (let ((result (stages-run :method :get :request '(:authentication :none) :read-chunk? nil
                            :request-value (list :query (list (cons "a" "1"))))))
    (is string= "validation_error" (stages-code result))))

(define-test stages-a-bad-body-is-400-before-an-unknown-query-name
  (let ((result (stages-query-run '("zz") '() :method :post :body :json
                                              :chunks (list (stages-octets "{")))))
    (is string= "malformed_request" (stages-code result)))
  (let ((result (stages-query-run '("zz") '() :method :post :body :json)))
    (is string= "validation_error" (stages-code result))))

(define-test stages-the-validator-is-required-before-the-query-is-looked-at
  (let ((result (stages-run :method :delete :request '(:validator :required) :read-chunk? nil
                            :head (stages-head :if-match nil)
                            :request-value (list :query (list (cons "a" "1"))))))
    (is string= "precondition_required" (stages-code result))))

(defun stages-patch-run (text &rest keys)
  (apply #'stages-run :method :patch :request '(:body :merge-patch)
         :head (stages-head :content-type "application/merge-patch+json")
         :chunks (list (stages-octets text))
         keys))

(define-test stages-a-patch-that-is-not-an-object-is-refused
  (dolist (text '("[]" "[{}]" "1" "null" "true" "false" "\"{}\""))
    (dolist (validate? '(t nil))
      (let ((result (stages-patch-run text :validate? validate?)))
        (is string= "validation_error" (stages-code result) "~A" text)
        (is eq :body (stages-refusal-stage result))
        (is equal '((:body "not_an_object" nil nil)) (stages-issues result))
        (false (stages-called? result :validate))
        (false (stages-called? result :handler))))))

(define-test stages-a-patch-object-passes-and-a-bad-one-is-malformed
  (dolist (text '("{}" "{\"a\":[1]}"))
    (is eq :handled (stages-result-outcome (stages-patch-run text))))
  (is string= "malformed_request" (stages-code (stages-patch-run "["))))

(define-test stages-a-json-body-need-not-be-an-object
  (dolist (text '("[]" "1" "null"))
    (let ((result (stages-run :method :post :request '(:body :json)
                              :chunks (list (stages-octets text)))))
      (is eq :handled (stages-result-outcome result) "~A" text))))

(define-test stages-the-patch-issue-comes-with-the-unknown-query-names
  (let ((result (stages-patch-run "1" :request-value (list :query (list (cons "zz" "1"))))))
    (is string= "validation_error" (stages-code result))
    (is equal '((:query "unknown_parameter" "zz" nil) (:body "not_an_object" nil nil))
        (stages-issues result))))

(defun stages-names-of (count)
  "COUNT distinct query names, in order."
  (mapcar (lambda (index) (format nil "n~D" index)) (alexandria:iota count)))

(define-test stages-at-most-sixteen-unknown-names-are-reported
  (dolist (row '((16 16) (17 16) (2500 16)))
    (destructuring-bind (given reported) row
      (let ((result (stages-query-run (stages-names-of given) '())))
        (is string= "validation_error" (stages-code result))
        (is equal (stages-names-of reported)
            (mapcar #'third (stages-issues result))
            "~D" given)))))

(define-test stages-the-patch-issue-is-reported-beyond-the-sixteen
  (let ((result (stages-patch-run
                 "1" :request-value (list :query (mapcar (lambda (name) (cons name "1"))
                                                         (stages-names-of 17))))))
    (is = 17 (length (stages-issues result)))
    (is equal '(:body "not_an_object" nil nil) (first (last (stages-issues result))))))

(define-test stages-query-names-are-compared-with-case
  (let ((result (stages-query-run '("LIMIT") '("limit"))))
    (is string= "validation_error" (stages-code result))))

(define-test stages-the-query-is-checked-whatever-else-the-operation-declares
  (let ((query (list :query (list (cons "a" "1")))))
    (dolist (keys (list (list :method :get :request '() :kind :administration :read-chunk? nil)
                        (list :method :post :request '(:body :json :idempotency-key :accepted))
                        (list :method :delete :request '(:validator :required) :read-chunk? nil)
                        (list :method :patch :request '(:body :merge-patch)
                              :head (stages-head :content-type "application/merge-patch+json"))))
      (let ((result (apply #'stages-run :request-value query keys)))
        (is string= "validation_error" (stages-code result) "~S" (getf keys :request))
        (false (stages-called? result :handler))))))

;;; The extension members of a refusal (Phase 3, WP8)

(define-test stages-a-refusal-holds-its-extension-members-as-data
  (let* ((name (copy-seq "artifact_id")) (members (list (cons name "x") (cons "tags" (vector 1 2))))
         (refusal (make-refusal "artifact_made" :members members)))
    (is equal '() (refusal-members (make-refusal "conflict")))
    (is equalp '(("artifact_id" . "x") ("tags" . #(1 2))) (refusal-members refusal))
    (fill name #\X)
    (setf (cdr (first members)) 5 (cdr (first (refusal-members refusal))) 6)
    (is equalp '(("artifact_id" . "x") ("tags" . #(1 2))) (refusal-members refusal))
    (false (search "artifact_id" (prin1-to-string refusal)))))

(define-test stages-an-extension-member-is-no-standard-member
  (flet ((reason (members)
           (stages-signal (lambda () (make-refusal "artifact_made" :members members) :made))))
    (dolist (name '("type" "title" "status" "detail" "instance" "code" "request_id" "errors"))
      (is equal '(:problem-invalid :standard-member) (reason (list (cons "a" 1) (cons name 1)))
          name))
    (dolist (members (list 5 '(1) '(("a" . 1) . 2) '((:a . 1)) '(("Aa" . 1)) '(("a-b" . 1))
                           '((nil . 1))))
      (is equal '(:problem-invalid :bad-members) (reason members) "~S" members))
    (is equal '(:problem-invalid :duplicate-member) (reason '(("a" . 1) ("a" . 2))))
    ;; what WRITE-JSON would refuse, one level inside the Problem too
    (dolist (value (list nil t :x '(1) 1/2 (string (code-char 0))
                         (reduce (lambda (inner index) (declare (ignore index)) (vector inner))
                                 (make-list konbini.lib.json:+json-max-depth+)
                                 :initial-value 1 :from-end nil)))
      (is equal '(:problem-invalid :bad-member-value) (reason (list (cons "a" value)))))
    (is equal '(:value :made) (reason '(("a" . :false) ("b_2" . 0))))))

(define-test stages-a-refusal-keeps-its-members-through-the-stages
  ;; RUN-REQUEST-STAGES stamps a copy
  (is equal '(("artifact_id" . "x"))
      (multiple-value-bind (outcome refusal)
          (run-request-stages
           (make-application-stages
            :admit (lambda ()
                     (values :refuse (make-refusal "artifact_made"
                                                   :members '(("artifact_id" . "x")))))
            :transport (lambda () (values :pass nil))
            :authenticate (lambda (&rest arguments) (declare (ignore arguments)) (values :pass nil))
            :rate-limit (lambda (&rest arguments) (declare (ignore arguments)) (values :pass nil)))
           (make-request-head) :not-found)
        (is eq :refused outcome)
        (is eq :admission (refusal-stage refusal))
        (refusal-members refusal))))

(define-test stages-a-refusal-of-other-members-than-declared-has-a-fault
  (let ((catalog (problems-owned '("a" "b"))))
    (flet ((fault (code &rest names)
             (refusal-member-fault
              (find-catalog-entry catalog code)
              (make-refusal code :members (mapcar (lambda (name) (cons name 1)) names)))))
      (is eq nil (fault "artifact_made" "b" "a"))
      (is eq nil (fault "conflict"))
      (is eq :undeclared-member (fault "conflict" "a"))
      (is eq :undeclared-member (fault "artifact_made" "a" "b" "c"))
      (is eq :undeclared-member (fault "artifact_made" "a" "c"))
      (is eq :missing-member (fault "artifact_made" "a"))))
  (let ((problem (refusal-problem (problems-owned '("a"))
                                  (make-refusal "artifact_made" :members '(("a" . "v")))
                                  *problems-id*)))
    (is equal "v" (konbini.lib.json:json-object-get (problem-json problem) "a"))))

;;; What the authenticator passes beside the context (Phase 3 plan, WP9)

(defun stages-private-overrides ()
  (list (cons :authentication (lambda (&rest arguments)
                                (declare (ignore arguments))
                                (values :pass :context :the-private-value)))))

(define-test stages-the-private-value-reaches-the-handler-that-asks-and-no-other-function
  ;; the NIL is what the gate passed
  (dolist (row '((:none (:input :keyed)) (:after-parse (:input :ticket :keyed))
                 (:after-validation (:input :ticket :keyed))))
    (destructuring-bind (budget rest) row
      (let ((request (list* :budget budget *stages-full-request*)))
        (dolist (asks? '(t nil))
          (let ((result (stages-run :request request :private-value? asks?
                                    :overrides (stages-private-overrides))))
            (is eq :handled (stages-result-outcome result))
            (is equal (append (list :context *stages-request*) rest
                              (and asks? '(:the-private-value)))
                (stages-args result :handler)
                "~A ~A" budget asks?)
            (dolist (name '(:rate-limit :fence-entry :validate :idempotency :budget-admission
                            :budget-release))
              (false (member :the-private-value (stages-args result name)) "~A" name))))))))

(define-test stages-say-whether-their-handler-asks-for-the-private-value
  (is eq t (konbini.lib.http:operation-stages-private-value?
            (make-operation-stages :handler #'list :private-value? 1)))
  (is eq nil (konbini.lib.http:operation-stages-private-value?
              (make-operation-stages :handler #'list)))
  (fail (konbini.lib.http:operation-stages-private-value? nil) type-error))

(define-test stages-the-private-value-is-nil-when-there-is-none
  (dolist (request (list '(:body :json) '(:authentication :none :body :json)))
    (is equal (list (if (= 2 (length request)) :context nil) *stages-request* :input nil)
        (stages-args (stages-run :request request :private-value? t) :handler))))
