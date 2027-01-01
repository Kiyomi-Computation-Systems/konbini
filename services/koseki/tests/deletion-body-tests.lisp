(in-package #:konbini.service.koseki.tests)

;;;; A deletion operation on the wire (WP34): src/http/deletion-body.lisp.

(define-test an-operation-is-shown-by-eight-members-and-nothing-of-its-lease
  ;; ADR 0014, "Administration API"; the plan's question 1, its recommended option A.
  ;; WATCHED: the generation of the lease shown
  (is equal (format nil "{\"id\":\"~A\",\"subject_id\":\"~A\",\"state\":\"leased\",\"trigger\":\"owner\",\"reason\":null,\"participants\":[{\"id\":\"archives\",\"status\":\"not_in_build\"},{\"id\":\"reader\",\"status\":\"unacknowledged\"}],\"created_at\":\"2026-09-13T14:25:31.482Z\",\"completed_at\":null}"
                    +deletion-id+ +store-subject+)
      (write-json
       (deletion-operation-body
        (make-deletion-operation
         :id +deletion-id+ :subject +store-subject+ :trigger :owner :state :leased :attempts 3
         :lease-token +deletion-token+ :lease-expires-at 9 :lease-generation "generation-1"
         :created-at +store-now+
         :participants (list (make-deletion-participant :id "archives" :status :not-in-build
                                                        :failures 2 :settled-at 7)
                             (make-deletion-participant :id "reader")))))))

(define-test every-word-and-time-of-an-operation-is-shown-in-its-own-member
  ;; The state model's words, the owner's answer 6A, NOT-IN-BUILD with underscores.
  ;; WATCHED: the time of the last settlement shown for the completion; a reason left out when it
  ;; is NIL; the trigger shown as the state
  (flet ((shown (&rest slots)
           (deletion-operation-body
            (apply #'make-deletion-operation
                   (append slots (list :id +deletion-id+ :subject +store-subject+
                                       :created-at +store-now+))))))
    (let ((body (shown :state :completed :trigger :reconciliation :completed-at 0 :participants '())))
      (is equal "1970-01-01T00:00:00.000Z" (json-object-get body "completed_at"))
      (is equal "2026-09-13T14:25:31.482Z" (json-object-get body "created_at"))
      (is equal "reconciliation" (json-object-get body "trigger"))
      (is equal "[]" (write-json (json-object-get body "participants"))))
    (is eq :null (json-object-get (shown :state :pending) "reason"))
    (is equal "lease_expired" (json-object-get (shown :state :blocked :reason "lease_expired") "reason"))
    (dolist (entry '((:pending . "pending") (:leased . "leased") (:retry . "retry")
                     (:blocked . "blocked") (:completed . "completed")))
      (is equal (cdr entry) (json-object-get (shown :state (car entry)) "state")))
    (dolist (entry '((:administrator . "administrator") (:owner . "owner")))
      (is equal (cdr entry) (json-object-get (shown :trigger (car entry)) "trigger")))
    (is equal "[{\"id\":\"archives\",\"status\":\"acknowledged\"}]"
        (write-json (json-object-get
                     (shown :participants (list (make-deletion-participant
                                                 :id "archives" :status :acknowledged
                                                 :settled-at 7)))
                     "participants")))))

(define-test an-accepted-deletion-says-its-operation-and-nothing-more
  ;; the owner's answer 5A
  (is equal (format nil "{\"operation_id\":\"~A\"}" +deletion-id+)
      (write-json (deletion-accepted-body +deletion-id+)))
  (redaction-each (deletion-accepted-body m) (deletion-operation-body m)))

(define-test the-documented-words-of-an-operation-are-those-that-are-stored
  ;; a word added to a table of deletion-rules.lisp is added to administration.yaml too
  (flet ((words (property)
           (coerce (reduce #'json-object-get
                           (list "components" "schemas" "accounts.DeletionOperation" "properties"
                                 property "enum")
                           :initial-value
                           (parse-json (konbini.service.koseki.http:koseki-administration-fragment)))
                   'list)))
    (is equal (mapcar #'cdr +deletion-state-texts+) (words "state"))
    (is equal (mapcar #'cdr +deletion-trigger-texts+) (words "trigger"))))
