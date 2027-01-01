(in-package #:konbini.service.koseki.tests)

;;;; The deletion worker in a started service (WP35, WP37): src/deletion-worker.lisp. Its clocks, its
;;;; gate and its port are arguments of the service, and a test waits for a state (AWAIT!), never for a
;;;; time. The helpers are prefixed CARRY-.

(defun carry-heartbeats (function)
  "Call FUNCTION with a function of no arguments: how many heartbeats the deletion worker has made
since."
  (let ((heartbeats 0))
    (worker-call-encapsulated
     'konbini.lib.lifecycle:worker-heartbeat! 'carry-counted
     (lambda (next context)
       (when (string= "deletion" (konbini.lib.lifecycle:worker-context-name context))
         (incf heartbeats))
       (funcall next context))
     (lambda () (funcall function (lambda () heartbeats))))))

(define-test each-participant-is-asked-once-and-in-order
  ;; ADR 0012, "Leases, retries, and blocking": one at a time, in the order of the identifiers, and in no
  ;; transaction of Koseki's: the port writes to the same database and would find it busy.
  ;; THE DEFECT TO PLANT: the call made inside the transaction of the claim
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection :state "deletion-pending")
      (deletion-add! connection))
    (let ((calls '()))
      (worker-call-encapsulated
       'konbini.service.koseki::%deletion-nap! 'carry-nap
       (lambda (next milliseconds) (declare (ignore next milliseconds)) (sleep 0.001))
       (lambda ()
         (carry-heartbeats
          (lambda (heartbeats)
            (with-started-service
                (service ledger
                         (service-of (slice-for path)
                                     :claims-open? (constantly t)
                                     :deletion-participants +deletion-build+
                                     :purge-participant
                                     (lambda (participant &key subject operation)
                                       (with-connection (other path)
                                         (execute! other "UPDATE accounts SET display_name = 'x'"))
                                       (push (list participant subject operation) calls)
                                       (values :purged (cons subject operation)))))
              ;; it stops at eight looks: one that asks nobody ends the wait too
              (await! "two calls or eight looks"
                      (lambda () (or (= 2 (length calls)) (<= 8 (funcall heartbeats))))))))))
      (is equal (list (list "archives" +store-subject+ +deletion-id+)
                      (list "reader" +store-subject+ +deletion-id+))
          (reverse calls)))))

;; The next two pass: the supervisor and the loop's waits are complete

(define-test the-supervisor-is-of-two-workers-and-neither-is-critical
  ;; ADR 0012 AC 48; ADR 0007 AC 47. WATCHED: the deletion worker critical; its threshold a number in the
  ;; place of the key
  (is equal '(300 "koseki.deletion.lease-seconds") (koseki-stall-thresholds-seconds "koseki"))
  (with-path (path)
    (is equal '(("maintenance" nil) ("deletion" nil))
        (mapcar (lambda (observation)
                  (list (konbini.lib.lifecycle:worker-observation-name observation)
                        (konbini.lib.lifecycle:worker-observation-critical? observation)))
                (konbini.lib.lifecycle:supervisor-observations
                 (make-koseki-supervisor (service-at path)))))))

(define-test a-deletion-worker-without-work-ends-at-a-drain-and-reports-nothing
  ;; WATCHED: the cancellation not looked at in a wait, by a nap of its own
  (with-database (path)
    (let ((drained? nil)
          (naps 0)
          (service nil)
          (failures '()))
      (setf service (service-of (slice-for path)
                                :report-worker-event (lambda (&rest event) (push event failures))))
      (worker-call-encapsulated
       'konbini.service.koseki::%deletion-nap! 'carry-drain
       (lambda (next milliseconds)
         (declare (ignore next))
         (is = 100 milliseconds)
         (when (and (= 5 (incf naps)) (not drained?))
           (setf drained? t)
           (drain-service! service))
         (sleep 0.001))
       (lambda ()
         (with-started-service (started ledger service)
           (await! "the drain" (lambda () drained?))
           (stop-in-time! started)
           (is = 5 naps))))
      (is equal '() failures))))
