(in-package #:konbini.lib.http.tests)

;;;; Helpers of this file are prefixed BUDGET-.
;;;;
;;;; The slot of a service's own budget (ADR 0018, "Unauthenticated mutating
;;;; operations"; ADR 0014, "Authentication budget"; Phase 3 plan, WP7), run by
;;;; STAGES-RUN.

(defun budget-request (place &rest more)
  "The declaration of an operation with a budget at PLACE: an anonymous one where
PLACE allows it."
  (list* :authentication (if (eq place :after-validation) :required :none)
         :body :json :budget place more))

(defun budget-overrides (admission &rest more)
  "The OVERRIDES of STAGES-RUN by which the transport passes an address and the
admission answers what the function ADMISSION does."
  (list* (cons :transport (lambda () (values :pass "192.0.2.4")))
         (cons :budget-admission admission)
         more))

(defun budget-spent (&rest arguments)
  "The admission of a budget that is used up."
  (declare (ignore arguments))
  (values :refuse (make-refusal "rate_limited" :retry-after 7)))

(defun budget-invalid (&rest arguments)
  "A VALIDATE that refuses."
  (declare (ignore arguments))
  (values :refuse (outcome-refusal :validation-failed)))

(defun budget-count (result name)
  (count name (stages-names result)))

(define-test budget-a-spent-budget-is-429-with-its-retry-after
  (dolist (place '(:after-parse :after-validation))
    (let* ((result (stages-run :request (budget-request place)
                               :overrides (budget-overrides #'budget-spent)))
           (refusal (stages-result-value result)))
      (is equal "rate_limited" (stages-code result) "~A" place)
      (is eq :body (refusal-stage refusal))
      (is = 7 (refusal-retry-after refusal))
      (false (stages-called? result :handler))
      ;; what was not admitted is not released
      (false (stages-called? result :budget-release)))))

(define-test budget-after-the-parse-it-comes-before-every-other-check-of-the-body
  ;; a query name the operation does not know, and a body VALIDATE refuses
  (flet ((names (admission query)
           (let ((result (stages-run :request (budget-request :after-parse)
                                     :request-value (list :query query)
                                     :overrides (budget-overrides
                                                 admission (cons :validate #'budget-invalid)))))
             (list (stages-code result) (stages-names result))))
         (passing (&rest arguments) (declare (ignore arguments)) (values :pass 1)))
    (is equal '("rate_limited" (:admission :transport :budget-admission))
        (names #'budget-spent '()))
    (is equal '("rate_limited" (:admission :transport :budget-admission))
        (names #'budget-spent '(("colour" . "red"))))
    (is equal '("validation_error" (:admission :transport :budget-admission :budget-release))
        (names #'passing '(("colour" . "red"))))
    (is equal '("validation_error"
                (:admission :transport :budget-admission :validate :budget-release))
        (names #'passing '()))))

(define-test budget-after-the-parse-it-comes-before-the-patch-check
  (let ((result (stages-run :method :patch
                            :request '(:authentication :none :body :merge-patch
                                       :budget :after-parse)
                            :head (stages-head :content-type "application/merge-patch+json")
                            :chunks (list (stages-octets "[]"))
                            :overrides (budget-overrides #'budget-spent))))
    (is equal "rate_limited" (stages-code result))))

(define-test budget-after-the-validation-it-comes-after-every-check-and-before-the-gate
  (let ((invalid (stages-run :request (budget-request :after-validation)
                             :overrides (budget-overrides
                                         #'budget-spent (cons :validate #'budget-invalid)))))
    (is equal "validation_error" (stages-code invalid))
    (false (stages-called? invalid :budget-admission)))
  (let ((unknown (stages-run :request (budget-request :after-validation)
                             :request-value '(:query (("colour" . "red")))
                             :overrides (budget-overrides #'budget-spent))))
    (is equal "validation_error" (stages-code unknown))
    (false (stages-called? unknown :budget-admission)))
  (let ((passed (stages-run :request '(:body :json :idempotency-key :accepted
                                       :budget :after-validation))))
    (is equal '(:admission :transport :authentication :fence-entry :rate-limit :validate
                :budget-admission :idempotency :handler)
        (stages-names passed))))

(define-test budget-a-body-that-cannot-be-parsed-is-400-and-is-not-counted
  (dolist (place '(:after-parse :after-validation))
    (let ((result (stages-run :request (budget-request place)
                              :chunks (list (stages-octets "{"))
                              :overrides (budget-overrides #'budget-spent))))
      (is equal "malformed_request" (stages-code result) "~A" place)
      (false (stages-called? result :budget-admission) "~A: the budget was charged" place)
      (false (stages-called? result :budget-release)))
    ;; nor one that is too large, declared or not, or of another media type
    (dolist (arguments (list (list :limit 1 :head (stages-head :content-length nil))
                             (list :limit 1)
                             (list :head (stages-head :content-type "text/plain"))))
      (let ((result (apply #'stages-run :request (budget-request place)
                           :overrides (budget-overrides #'budget-spent) arguments)))
        (true (member (stages-code result) '("payload_too_large" "unsupported_media_type")
                      :test #'string=))
        (false (stages-called? result :budget-admission))))))

(define-test budget-a-body-without-its-key-is-the-admissions-400
  (let ((result (stages-run :request (budget-request :after-parse)
                            :overrides (budget-overrides
                                        (lambda (&rest arguments)
                                          (declare (ignore arguments))
                                          (values :refuse (make-refusal "malformed_request")))))))
    (is equal "malformed_request" (stages-code result))
    (is eq :body (stages-refusal-stage result))
    (false (stages-called? result :budget-release))))

(define-test budget-the-admission-alone-is-given-the-address
  (dolist (place '(:after-parse :after-validation))
    (let* ((request (list :query '()))
           (result (stages-run :request (list :body :json :idempotency-key :accepted :budget place)
                               :request-value request
                               :chunks (list (stages-octets "{\"a\":1}"))
                               :overrides (budget-overrides (lambda (&rest arguments)
                                                              (declare (ignore arguments))
                                                              (values :pass :ticket))))))
      (is eq :handled (stages-result-outcome result))
      (destructuring-bind (context given body address) (stages-args result :budget-admission)
        (is eq :context context)
        (is eq request given)
        ;; the parsed body at either place, not the input
        (is equalp (konbini.lib.json:parse-json (stages-octets "{\"a\":1}")) body)
        (is equal "192.0.2.4" address))
      ;; and what the gate passed
      (is equal (list :context request :input :ticket :keyed) (stages-args result :handler))
      (is equalp (list :context request :input (stages-octets "{\"a\":1}") "key-1")
          (stages-args result :idempotency))
      (dolist (name '(:fence-entry :rate-limit :validate :idempotency :handler))
        (false (member "192.0.2.4" (stages-args result name) :test #'equal) "~A" name)))))

(define-test budget-the-ticket-is-handed-on-as-it-is
  (dolist (ticket (list nil :a (list 1) (lambda () 1)))
    (let ((result (stages-run :request (budget-request :after-parse)
                              :overrides (budget-overrides (lambda (&rest arguments)
                                                             (declare (ignore arguments))
                                                             (values :pass ticket))))))
      (is = 4 (length (stages-args result :handler)))
      (is eq ticket (fourth (stages-args result :handler)))
      (false (stages-called? result :budget-release))))
  ;; with no budget and no key the handler has its three arguments
  (is = 3 (length (stages-args (stages-run :request '(:body :json)) :handler))))

(define-test budget-an-admission-the-handler-never-sees-is-released-once
  (let ((ticket (list :ticket)))
    (flet ((run (place &rest overrides)
             (stages-run :request (list :body :json :idempotency-key :accepted :budget place)
                         :overrides (apply #'budget-overrides
                                           (lambda (&rest arguments)
                                             (declare (ignore arguments))
                                             (values :pass ticket))
                                           overrides)))
           (released (result)
             (is = 1 (budget-count result :budget-release))
             (is eq ticket (first (stages-args result :budget-release)))
             (false (stages-called? result :handler))))
      (released (run :after-parse (cons :validate #'budget-invalid)))
      (dolist (place '(:after-parse :after-validation))
        ;; the gate refuses, or replays
        (released (run place (cons :idempotency
                                   (lambda (&rest arguments)
                                     (declare (ignore arguments))
                                     (values :refuse (make-refusal "idempotency_key_reused"))))))
        (let ((replayed (run place (cons :idempotency (lambda (&rest arguments)
                                                        (declare (ignore arguments))
                                                        (values :replay :stored))))))
          (is eq :replayed (stages-result-outcome replayed))
          (released replayed))
        ;; a condition unwinds the run
        (released (run place (cons :idempotency (lambda (&rest arguments)
                                                  (declare (ignore arguments))
                                                  :garbage)))))
      (released (run :after-parse (cons :validate (constantly :garbage)))))))

(define-test budget-a-thread-that-leaves-as-its-admission-answers-loses-no-unit
  ;; WATCHED: the admission open to interrupts: what it reserved is then released by nobody
  (let ((this sb-thread:*current-thread*)
        (released '()))
    (is eq :left
        (catch 'budget-left
          (stages-run :request (budget-request :after-parse)
                      :overrides (budget-overrides
                                  (lambda (&rest arguments)
                                    (declare (ignore arguments))
                                    ;; as TERMINATE-THREAD arrives: after the unit is held
                                    (sb-thread:interrupt-thread
                                     this (lambda () (throw 'budget-left :left)))
                                    (values :pass :ticket))
                                  (cons :budget-release
                                        (lambda (ticket) (push ticket released)))))
          :returned))
    (is equal '(:ticket) released)))

(define-test budget-the-handler-settles-what-it-was-given
  ;; it answers a refusal, or signals: the ticket is not released for it
  (dolist (handler (list (lambda (&rest arguments)
                           (declare (ignore arguments))
                           (make-refusal "unauthorized"))
                         (lambda (&rest arguments)
                           (declare (ignore arguments))
                           (error 'type-error :datum nil :expected-type 'list))))
    (let ((result (stages-run :request (budget-request :after-parse)
                              :overrides (list (cons :handler handler)))))
      (is = 1 (budget-count result :handler))
      (is = 0 (budget-count result :budget-release)))))

(define-test budget-another-refusal-of-the-admission-violates-the-protocol
  (dolist (refusal (list (make-refusal "rate_limited") (make-refusal "validation_error")
                         (make-refusal "unauthorized" :retry-after 1)))
    (let ((result (stages-run :request (budget-request :after-parse)
                              :overrides (budget-overrides (lambda (&rest arguments)
                                                             (declare (ignore arguments))
                                                             (values :refuse refusal))))))
      (is eq :violated (stages-result-outcome result) "~A" refusal)
      (is eq :body (stages-result-value result))))
  (dolist (answer (list nil :pass-on :replay))
    (is eq :violated
        (stages-result-outcome
         (stages-run :request (budget-request :after-parse)
                     :overrides (budget-overrides (lambda (&rest arguments)
                                                    (declare (ignore arguments))
                                                    (values answer nil))))))))

(define-test budget-a-release-that-fails-is-not-hidden
  ;; the refusal is not answered: a unit that cannot be given back is a fault
  (is eq :type-error
      (stages-result-outcome
       (stages-run :request (budget-request :after-parse)
                   :overrides (budget-overrides
                               (constantly :pass)
                               (cons :validate #'budget-invalid)
                               (cons :budget-release
                                     (lambda (&rest arguments)
                                       (declare (ignore arguments))
                                       (error 'type-error :datum nil :expected-type 'list))))))))

(define-test budget-the-stages-fit-what-the-manifest-declares
  (let* ((function (lambda (&rest arguments) (declare (ignore arguments)) (values :pass nil)))
         (with (make-operation-stages :budget-admission function :budget-release function
                                      :handler function))
         (without (make-operation-stages :handler function)))
    (dolist (row (list (list :none without t) (list :none with nil)
                       (list :after-parse with t) (list :after-parse without nil)
                       (list :after-validation with t) (list :after-validation without nil)))
      (destructuring-bind (budget stages fit?) row
        (let ((request (budget-request budget)))
          (is eq fit? (operation-stages-fit? (route-operation (stages-route :request request))
                                             stages)
              "~A" budget)
          (unless fit?
            (let ((result (stages-run :request request :raw (list :operation-stages stages))))
              (is eq :type-error (stages-result-outcome result))
              (is = 0 (length (stages-result-calls result))))))))
    (fail (operation-stages-fit? nil with) 'type-error)
    (fail (operation-stages-fit? (route-operation (stages-route)) nil) 'type-error)))
