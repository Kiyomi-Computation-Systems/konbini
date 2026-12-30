(in-package #:konbini.lib.leases.tests)

;;;; One item of each service through its events, with that service's limits, to
;;;; show that the interface carries it. A row is a property list, and an adapter
;;;; reads it as a lease and writes the lease back: the tables are the services'.

(defun walk-row (&rest slots)
  "A row that waits and has counted nothing, but for SLOTS."
  (append slots (list :state :waiting :attempt 0 :token nil :expires-at-ms nil :generation nil
                      :process-recoveries 0 :next-due-ms nil)))

(defun walk-lease (row failure-count)
  "ROW as a lease whose failure count is FAILURE-COUNT."
  (make-lease :state (getf row :state) :attempt (getf row :attempt) :token (getf row :token)
              :expires-at-ms (getf row :expires-at-ms) :generation (getf row :generation)
              :process-recoveries (getf row :process-recoveries)
              :failure-count failure-count :next-due-ms (getf row :next-due-ms)))

;;; Akaibu, the metadata refresh: the attempt is charged

(define-test an-akaibu-refresh-is-carried-from-claim-to-completion
  (let ((policy (make-lease-policy :lease-seconds 120 :charging-mode :attempt :limit 5
                                   :backoff-base-seconds 60 :backoff-cap-seconds 3600
                                   :free-recovery-limit 2))
        (outcomes '()) (lease (walk-lease (walk-row) nil)))
    (flet ((next (function &rest arguments)
             (multiple-value-bind (outcome after) (apply function lease arguments)
               (push outcome outcomes)
               (setf lease after))))
      (next #'claim policy *now* '() :token "t1" :generation "g1") ; MR-02
      (next #'fail policy "t1" (after 10)) ; MR-04
      (next #'claim policy (after 69) '() :token "t2" :generation "g1")
      (next #'claim policy (after 70) '() :token "t2" :generation "g1")
      (is eql (after 190) (lease-expires-at-ms lease))
      (next #'recover policy (after 189) :generation "g2")
      (next #'recover policy (after 190) :generation "g2") ; MR-12
      (is eql 1 (lease-attempt lease))
      (true (suspect? lease))
      (next #'complete "t2" (after 190))
      (next #'claim policy (after 190) '() :token "t3" :generation "g2")
      (next #'complete "t3" (after 200))) ; MR-03
    (is equal '(:claimed :retry :not-due :claimed :not-expired :free :stale-lease :claimed
                :completed)
        (reverse outcomes))
    (is equal '(:state :ended :attempt 2 :token nil :expires-at-ms nil :generation "g2"
                :process-recoveries 0 :failure-count nil :next-due-ms nil)
        (fields lease))))

;;; Shimbun, the fetch work: the failures of the source are charged, and a failed
;;; item is replaced by a new one

(defun fetch-lease (work source)
  "The adapter's read: WORK as a lease with the two counts of SOURCE."
  (walk-lease (list* :process-recoveries (getf source :process-recoveries) work)
              (getf source :failure-count)))

(defun fetch-lease-without-count (work source)
  "The read of an adapter that leaves the source's failure count out."
  (walk-lease (list* :process-recoveries (getf source :process-recoveries) work) nil))

(defun fetch-source (lease)
  "The counts of LEASE, as the adapter writes them back to the source."
  (list :failure-count (lease-failure-count lease)
        :process-recoveries (lease-process-recoveries lease)))

(defun fetch-policy ()
  "The policy of a source refreshed every hour: the base is twice the interval."
  (make-lease-policy :lease-seconds 360 :charging-mode :failures :limit 3 :backoff-base-seconds 7200
                     :backoff-cap-seconds 86400 :free-recovery-limit 2))

(define-test a-shimbun-fetch-charges-its-source-from-one-item-to-the-next
  (let ((policy (fetch-policy)) (source '(:failure-count 0 :process-recoveries 0)))
    (flet ((claimed (now token generation)
             (nth-value 1 (claim (fetch-lease (walk-row) source) policy now '()
                                 :token token :generation generation))))
      ;; a process death: the count of recoveries goes to the source, no failure
      (multiple-value-bind (outcome lease)
          (recover (claimed *now* "t1" "g1") policy (after 360) :generation "g2") ; FW-13
        (is eq :free outcome)
        (setf source (fetch-source lease)))
      (is equal '(:failure-count 0 :process-recoveries 1) source)
      ;; a failed fetch: the service ends the item, and the lease gives the source's time
      (multiple-value-bind (outcome lease)
          (fail (claimed (after 360) "t2" "g2") policy "t2" (after 400)) ; FW-03, SRC-03
        (is eq :retry outcome)
        (is eql (after 7600) (lease-next-due-ms lease))
        (setf source (fetch-source lease)))
      (is equal '(:failure-count 1 :process-recoveries 0) source)
      ;; a new item, whose lease expires in the running process
      (multiple-value-bind (outcome lease)
          (recover (claimed (after 7600) "t3" "g2") policy (after 7960) :generation "g2") ; FW-04
        (is eq :charged-retry outcome)
        (is eql (after (+ 7960 14400)) (lease-next-due-ms lease))
        (setf source (fetch-source lease)))
      (is equal '(:failure-count 2 :process-recoveries 0) source)
      (is eq :completed (complete (claimed (after 22360) "t4" "g2") "t4" (after 22361)))
      ;; and the failure that reaches the threshold
      (multiple-value-bind (outcome lease)
          (fail (claimed (after 22360) "t4" "g2") policy "t4" (after 22361)) ; SRC-04
        (is eq :terminal outcome)
        (is equal '(:failure-count 3 :process-recoveries 0) (fetch-source lease))))))

(define-test an-adapter-that-leaves-the-count-out-is-stopped-at-its-first-claim
  (parachute:fail (claim (fetch-lease-without-count (walk-row) '(:failure-count 2
                                                                 :process-recoveries 0))
                         (fetch-policy) *now* '() :token "t1" :generation "g1")
                  'lease-mode-mismatch))

;;; Shimbun, the retention work: the attempt is charged, and a checkpoint never renews

(define-test a-shimbun-retention-is-carried-over-its-checkpoints
  (let ((policy (make-lease-policy :lease-seconds 300 :charging-mode :attempt :limit 2
                                   :backoff-base-seconds 60 :backoff-cap-seconds 3600
                                   :free-recovery-limit 1))
        (outcomes '()) (lease (walk-lease (walk-row :process-recoveries 1) nil)))
    (flet ((next (function &rest arguments)
             (multiple-value-bind (outcome after) (apply function lease arguments)
               (push outcome outcomes)
               (setf lease after))))
      (next #'claim policy *now* '() :token "t1" :generation "g1") ; RT-02
      (next #'checkpoint policy "t1" (after 100)) ; RT-03
      (is eql (after 300) (lease-expires-at-ms lease))
      (false (suspect? lease))
      (next #'recover policy (after 300) :generation "g2") ; RT-16
      (next #'claim policy (after 300) '() :token "t2" :generation "g2")
      (next #'recover policy (after 600) :generation "g3") ; RT-08: the free limit is 1
      (next #'claim policy (after 660) '() :token "t3" :generation "g3")
      (next #'release policy "t3" (after 661)) ; RT-11
      (next #'claim policy (after 661) '() :token "t4" :generation "g3")
      (next #'fail policy "t4" (after 662))) ; RT-10
    (is equal '(:claimed :checkpointed :free :claimed :charged-retry :claimed :released :claimed
                :terminal)
        (reverse outcomes))
    (is eql 2 (lease-attempt lease))))

;;; Koseki, the deletion: the failures of one participant, or of the finalization,
;;; are charged

(defun deletion-target (operation)
  "What a charged event of OPERATION goes to: the first participant in ID order
that is not acknowledged, or :FINALIZATION when none is left (DEL-07)."
  (or (find-if-not (lambda (participant) (member participant (getf operation :acknowledged)))
                   '(:akaibu :shimbun))
      :finalization))

(defun deletion-lease (operation)
  "The adapter's read: OPERATION as a lease with the count of its target."
  (walk-lease operation (getf (getf operation :failures) (deletion-target operation) 0)))

(defun deletion-written (operation lease)
  "The adapter's write: OPERATION with LEASE, its count at the same target."
  (list* :state (lease-state lease) :attempt (lease-attempt lease) :token (lease-token lease)
         :expires-at-ms (lease-expires-at-ms lease) :generation (lease-generation lease)
         :process-recoveries (lease-process-recoveries lease) :next-due-ms (lease-next-due-ms lease)
         :failures (list* (deletion-target operation) (lease-failure-count lease)
                          (getf operation :failures))
         operation))

(define-test a-koseki-deletion-charges-the-participant-it-waits-for
  (let ((policy (make-lease-policy :lease-seconds 300 :charging-mode :failures :limit 2
                                   :backoff-base-seconds 60 :backoff-cap-seconds 3600
                                   :free-recovery-limit 2))
        (outcomes '()) (operation (walk-row)))
    (labels ((next (function &rest arguments)
               (multiple-value-bind (outcome after)
                   (apply function (deletion-lease operation) arguments)
                 (push outcome outcomes)
                 (setf operation (deletion-written operation after))))
             (acknowledge (participant)
               (setf operation (list* :acknowledged
                                      (cons participant (getf operation :acknowledged))
                                      operation)))
             (failures ()
               (mapcar (lambda (target) (getf (getf operation :failures) target 0))
                       '(:akaibu :shimbun :finalization))))
      (next #'claim policy *now* '() :token "t1" :generation "g1") ; DEL-02
      (next #'fail policy "t1" *now*) ; DEL-04
      (is equal '(1 0 0) (failures))
      (next #'claim policy (after 60) '() :token "t2" :generation "g1")
      (next #'checkpoint policy "t2" (after 100) :renew? t) ; DEL-03
      (acknowledge :akaibu)
      (is eql (after 400) (getf operation :expires-at-ms))
      (next #'recover policy (after 400) :generation "g1") ; DEL-07, charged
      (is equal '(1 1 0) (failures))
      (next #'claim policy (after 460) '() :token "t3" :generation "g1")
      (next #'recover policy (after 760) :generation "g2") ; DEL-07, free
      (is equal '(1 1 0) (failures))
      (next #'claim policy (after 760) '() :token "t4" :generation "g2")
      (next #'checkpoint policy "t4" (after 761) :renew? t)
      (acknowledge :shimbun)
      (next #'release policy "t4" (after 762)) ; DEL-09
      (next #'claim policy (after 762) '() :token "t5" :generation "g2")
      (next #'fail policy "t5" (after 763)) ; DEL-08 failed
      (is equal '(1 1 1) (failures))
      (next #'claim policy (after 823) '() :token "t6" :generation "g2")
      (next #'complete "t6" (after 824)) ; DEL-08
      (is equal '(:claimed :retry :claimed :checkpointed :charged-retry :claimed :free :claimed
                  :checkpointed :released :claimed :retry :claimed :completed)
          (reverse outcomes))
      ;; the total of the claims: nothing is given back
      (is eql 6 (getf operation :attempt)))))
