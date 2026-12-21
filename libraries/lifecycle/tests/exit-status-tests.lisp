(in-package #:konbini.lib.lifecycle.tests)

;;; The exit status of `serve` (ADR 0007, after the application table):
;;; zero only when the final report is complete and records no failure.

(defparameter *failure-rows*
  '("APP-05" "APP-06" "APP-10" "APP-12" "APP-15" "APP-17" "APP-18")
  "The rows that each make the exit status nonzero.")

(defparameter *all-application-rows*
  (mapcar (lambda (number) (format nil "APP-~2,'0D" number))
          (alexandria:iota 19 :start 1))
  "APP-01 to APP-19.")

(defparameter *clean-run*
  '("APP-01" "APP-02" "APP-03" "APP-04" "APP-09" "APP-11" "APP-14")
  "The rows of a clean run and a clean signal shutdown.")

(define-test each-failure-row-alone-exits-nonzero
  (is equal '()
      (remove-if (lambda (row) (eql 1 (exit-status (list row))))
                 *failure-rows*)))

(define-test an-abort-alone-exits-zero
  (is eql 0 (exit-status '("APP-08"))))

(define-test an-abort-with-a-release-error-exits-nonzero
  (is eql 1 (exit-status '("APP-08") :release-error-during-abort? t)))

(define-test a-clean-run-exits-zero
  (is eql 0 (exit-status *clean-run*)))

(define-test a-worker-condition-after-stopped-is-ignored
  (is eql 0 (exit-status (append *clean-run* '("APP-19")))))

(define-test every-other-row-alone-exits-zero
  (is equal '()
      (remove-if (lambda (row) (eql 0 (exit-status (list row))))
                 (set-difference *all-application-rows* *failure-rows*
                                 :test #'string=))))

(define-test exit-status-is-one-exactly-when-the-record-says
  (true (check-property
         "exit status"
         (gen-tuple
          (gen-list (gen-choice *all-application-rows*) 8)
          (gen-choice '(t nil)))
         (lambda (input)
           (destructuring-bind (rows flag) input
             (eql (exit-status rows :release-error-during-abort? flag)
                  (if (or flag (intersection rows *failure-rows* :test #'string=))
                      1
                      0)))))))

(define-test an-unknown-row-is-refused
  ;; Also after a row that already decides the status.
  (flet ((refused? (rows)
           (handler-case (progn (exit-status rows) nil)
             (unknown-lifecycle-row (condition)
               (unknown-lifecycle-row-id condition)))))
    (is equal "SVC-06" (refused? '("SVC-06")))
    (is equal "APP-20" (refused? '("APP-05" "APP-20")))))
