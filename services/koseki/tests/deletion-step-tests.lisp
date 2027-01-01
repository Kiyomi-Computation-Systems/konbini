(in-package #:konbini.service.koseki.tests)

;;;; What the deletion worker does next (WP35, WP37): src/deletion-step.lisp.

(define-test a-stall-leaves-the-lease-and-a-drain-gives-it-back
  ;; ADR 0007 AC 18, 21, 22; the state model, DEL-09, "applies only in drain".
  ;; THE DEFECT TO PLANT: a cancellation of either reason taken for a drain
  (let ((held (make-deletion-operation
               :id +deletion-id+ :state :leased :lease-token +deletion-token+
               :participants (list (make-deletion-participant :id "archives")))))
    (flet ((next (cancellation gate-open? &optional (operation held) (token +deletion-token+))
             (next-deletion-step :cancellation cancellation :gate-open? gate-open?
                                 :operation operation :token token :build +deletion-build+)))
      (is equal '(:leave) (next :stall t))
      (is equal '(:release) (next :drain nil))
      (is equal '(:leave) (next :drain nil nil nil))
      (is equal '(:forget) (next nil t held "another-token"))
      (is equal '(:wait) (next nil nil))
      (is equal '(:claim) (next nil t nil nil))
      (is equal '(:call "archives") (next nil t)))))
