(in-package #:konbini.service.koseki.tests)

;;;; A deletion operation on the wire (WP34): src/http/deletion-body.lisp.

(define-test an-operation-is-shown-by-eight-members-and-nothing-of-its-lease
  ;; ADR 0014, "Administration API"; the plan's question 1, its recommended option A.
  ;; THE DEFECT TO PLANT: the generation of the lease shown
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
