(in-package #:konbini.lib.deletion.tests)

;;;; A driver of purges, as a deletion worker or a reconciliation is one. Those are Koseki's
;;;; and the application's (ADR 0018), so this one is the tests' alone. It has a bound on its
;;;; steps: a purge that writes no receipt leaves its subject pending for ever, and a driver
;;;; without a bound then hangs and reports nothing (the deletion-fence spike).

(defun drive-purges! (connection wanted purge bound)
  "Call PURGE with the first of WANTED, a list of receipts to be, that has no receipt in the
database, until each has one or BOUND calls were made. Two values: :DONE or :BOUND-REACHED,
and the number of calls."
  (nlet next ((steps 0))
    (let* ((held (mapcar #'first (deletion-receipts connection)))
           (pending (find-if-not (lambda (receipt) (member (first receipt) held :test #'string=))
                                 wanted)))
      (cond ((null pending) (values :done steps))
            ((= steps bound) (values :bound-reached steps))
            (t (funcall purge (first pending) (rest pending))
               (next (1+ steps)))))))

(defparameter *driver-wanted* '(("s-1" . "op-1") ("s-2" . "op-2") ("s-3" . "op-3")))

(define-test a-driver-purges-every-subject-that-lacks-a-receipt-and-ends
  (with-connections (connection)
    (dolist (subject '("s-1" "s-2" "s-3" "s-4"))
      (write-note! connection subject "a"))
    (purge! connection "s-2" "op-0")
    (flet ((drive (bound)
             (multiple-value-list
              (drive-purges! connection *driver-wanted*
                             (lambda (subject operation) (purge! connection subject operation))
                             bound))))
      (is equal '(:bound-reached 1) (drive 1))
      ;; the last step allowed is enough
      (is equal '(:done 1) (drive 1))
      (is equal '(:done 0) (drive 0))
      (is equal '(("s-1" . "op-1") ("s-2" . "op-0") ("s-3" . "op-3"))
          (deletion-receipts connection))
      (is equal '("s-4") (data-subjects connection #'list-subjects)))))

(define-test a-driver-of-a-purge-that-writes-no-receipt-stops-at-its-bound
  (with-connections (connection)
    (let ((calls 0))
      (is equal '(:bound-reached 7)
          (multiple-value-list
           (drive-purges! connection *driver-wanted*
                          (lambda (subject operation)
                            (declare (ignore operation))
                            ;; so that a driver without a bound fails here and does not hang
                            (when (< 100 (incf calls)) (error 'fixture-failure))
                            (with-write-transaction (connection)
                              (delete-rows! connection subject)))
                          7)))
      (is = 7 calls))))

(define-test the-tests-leave-no-descriptor-open
  ;; `make test` runs every suite in one image, and a listener there dies when it is given
  ;; descriptor 1024. The first database of the image takes the lock of the one path.
  (flet ((run! ()
           (with-connections (one two)
             (purge! one "s-1" "op-1")
             (is equal '(("s-1" . "op-1")) (deletion-receipts two)))))
    (run!)
    (let ((before (open-descriptors)))
      (true (plusp before))
      (dotimes (count 5) (run!))
      (is = before (open-descriptors)))))
