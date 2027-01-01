(in-package #:konbini.service.koseki.tests)

;;;; The pure decisions of a deletion (WP34 to WP37): src/deletion-rules.lisp.

(define-test a-bare-success-of-a-participant-is-no-confirmation
  ;; ADR 0012; the owner's answer 15A; AC 32 on a receipt of an earlier operation.
  ;; THE DEFECT TO PLANT: :PURGED without a receipt taken for a confirmation
  (flet ((judged (&rest answer) (judge-purge-answer answer +store-subject+)))
    (is equal '(:failed "receipt_invalid") (judged :purged))
    (is equal '(:failed "receipt_invalid")
        (judged :already-purged (cons +store-other-subject+ +deletion-id+)))
    (is equal '(:acknowledged) (judged :purged (cons +store-subject+ +deletion-id+)))
    (is equal '(:acknowledged) (judged :already-purged (cons +store-subject+ +store-event-id+)))
    (is equal '(:acknowledged) (judged :acknowledged-no-data))))

(define-test the-guard-of-a-finalization-compares-identifiers-and-never-counts
  ;; FL-KOS-DEL-01. Two that are settled and two of the build, and yet reader has not confirmed.
  ;; THE DEFECT TO PLANT: the number of the settled compared with the length of the build
  (flet ((settled (id) (make-deletion-participant :id id :status :acknowledged :settled-at 1)))
    (false (finalization-permitted? (list (settled "archives") (settled "gone")) +deletion-build+))
    (true (finalization-permitted? (list (settled "archives") (settled "reader")) +deletion-build+))))

;; This one passes: the structure is complete
(define-test an-operation-prints-its-identifier-and-not-the-token-of-its-lease
  ;; WATCHED: the default printer
  (let ((operation (make-deletion-operation :id +deletion-id+ :state :leased
                                            :lease-token +deletion-token+)))
    (dolist (text (list (format nil "~S" operation) (format nil "~A" operation)
                        (with-output-to-string (out) (describe operation out))))
      (true (search +deletion-id+ text))
      (false (search +deletion-token+ text)))))
