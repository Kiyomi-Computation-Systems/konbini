(in-package #:konbini.service.koseki.tests)

;;;; Every history of the deletion-work machine to length 6, the model beside the pure rules, and a sample
;;;; beside the store (WP35 to WP37; the plan, section 6). Harness: H writes it.

(define-test the-model-of-a-deletion-begins-with-a-claim
  ;; THE DEFECT TO PLANT: once the histories are here, every expiry free in RECOVER-DELETIONS!
  (let ((state (konbini.service.koseki.deletion-model.tests:initial-work
                :participants '("archives") :build '("archives") :limit 2 :free-recovery-limit 1)))
    (is eq :leased (nth-value 1 (konbini.service.koseki.deletion-model.tests:run-work-command
                                 state '(:claim))))))
