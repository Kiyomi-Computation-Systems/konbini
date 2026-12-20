;;;; The five properties of the spike plan, each run against every caller
;;;; through the simulated worker, and two probes that are expected to find
;;;; a counterexample.

(in-package #:lease-decisions)

(defparameter *cases* 300)

(defvar *coverage* (make-hash-table :test 'equal)
  "(kind . row id) -> times a simulation applied the row, over all runs.")

(defun keep-coverage! (world)
  (maphash (lambda (key count) (incf (gethash key *coverage* 0) count))
           (world-rows world)))

;;; Inputs.

(defun property-policy (attempts-above-one free-limit)
  "Inputs count up from the smallest valid value, so an input the shrinker
moved toward 0 is still inside the range its generator drew from."
  (make-policy :lease-seconds 100 :attempt-limit (1+ (max 0 attempts-above-one))
               :backoff-base 60 :backoff-cap 3600
               :free-recovery-limit (max 0 free-limit)))

(defun kinds-from (pool count offset)
  "COUNT kinds taken from POOL in turn, starting at OFFSET."
  (mapcar (lambda (index) (nth (mod (+ index offset) (length pool)) pool))
          (alexandria:iota (max 1 count))))

(defun gen-event (&key lowering? (endings? t) (waits? t))
  "A generator of simulator events."
  (let ((choices
          (append
           (list (cons 30 :pass) (cons 30 :work))
           (when waits? (list (cons 20 :advance)))
           (when endings? (list (cons 5 :crash) (cons 5 :shutdown) (cons 3 :stall)))
           (when lowering? (list (cons 3 :lower-attempts) (cons 3 :lower-free))))))
    (lambda (source)
      (ecase (draw-weighted source choices)
        (:pass (list :pass))
        (:work (list :work (draw-between source 0 2)
                     (draw-choice source #(:ok :retryable))))
        (:advance (list :advance (draw-choice source #(1 30 99 100 101 250 4000))))
        (:crash (list :crash))
        (:shutdown (list :shutdown))
        (:stall (list :stall))
        (:lower-attempts (list :lower-attempts (draw-between source 1 3)))
        (:lower-free (list :lower-free (draw-between source 0 2)))))))

(defun gen-natures ()
  (gen-list (gen-choice #(:plain :plain :good :flaky :killer :slow :outliver)) 4))

(defun gen-pattern ()
  "What a :plain thing's holder does at each of its steps in the run to the
end, cycled. :ok is in it so that a thing can pass a checkpoint and then
fail or end the process."
  (gen-list (gen-choice #(:retryable :kill :slow :ok)) 6))

(defun cycler (pattern)
  "A function that returns the items of PATTERN in turn, for ever;
:retryable when PATTERN is empty."
  (let ((remaining pattern))
    (lambda ()
      (if (endp pattern)
          :retryable
          (progn (when (endp remaining) (setf remaining pattern))
                 (pop remaining))))))

(defun reset-counts! (world)
  (map nil (lambda (entry)
             (setf (entry-claims entry) 0 (entry-releases entry) 0))
       (world-entries world)))

(defgeneric claim-bound (kind free limit)
  (:documentation "The computed bound on the claims of one thing of KIND in
a run with no clean shutdown, with free-recovery limit FREE and attempt
limit (or failure threshold) LIMIT. Every claim ends in a completion, a
charged event (a failure or a charged expiry) or a free recovery. A thing
takes at most CHARGES charged events before it ends. Free recoveries come in
runs of at most FREE; a run starts afresh only after a step of a live holder
(a failure, which is a charged event, or a checkpoint). So the bound is
(FREE + 1) * CHARGES + FREE * CHECKPOINTS, where CHECKPOINTS counts the
checkpoints a thing can pass in its whole life."))

(defun bound-of (free charges checkpoints)
  (+ (* (1+ free) charges) (* free checkpoints)))

(defmethod claim-bound ((kind (eql :akaibu-refresh)) free limit)
  ;; One count, no checkpoint.
  (bound-of free limit 0))

(defmethod claim-bound ((kind (eql :shimbun-fetch)) free limit)
  ;; One count, the source's, across the work items that replace each other.
  (bound-of free limit 0))

(defmethod claim-bound ((kind (eql :shimbun-retention)) free limit)
  ;; One count. RT-06 sets the checkpoint back to none, so each attempt can
  ;; pass both checkpoints again.
  (bound-of free limit (* 2 limit)))

(defmethod claim-bound ((kind (eql :koseki-deletion)) free limit)
  ;; Four counts (three participants and finalization), each good for
  ;; LIMIT - 1 failures before the one that blocks; three acknowledgements,
  ;; which are never undone.
  (bound-of free (1+ (* 4 (1- limit))) 3))

(defun within-bound? (world)
  (every (lambda (entry)
           (<= (entry-claims entry)
               (claim-bound (thing-kind (entry-thing entry))
                            (policy-free-recovery-limit (world-policy world))
                            (policy-attempt-limit (world-policy world)))))
         (world-entries world)))

;;; Property 1: no item is retried without bound.

(defun gen-bounded ()
  (gen-tuple (gen-integer 1 4) (gen-integer 1 3) (gen-integer 0 3) (gen-integer 0 3)
             (gen-integer 0 3) (gen-natures) (gen-list (gen-event :lowering? t) 40)
             (gen-pattern)))

(defun bounded? (pool input)
  "After any events, with every holder then doing the worst it can for ever,
every thing ends, and within the computed number of claims."
  (destructuring-bind (count slots attempts free offset natures events pattern) input
    (let ((world (build-world (kinds-from pool count offset) natures
                              :policy (property-policy attempts free)
                              :slots (max 1 slots))))
      (dolist (event events) (apply-event! world event))
      (reset-counts! world)
      (let ((ended? (run-out! world :plain-result (cycler pattern))))
        (keep-coverage! world)
        (and ended? (within-bound? world))))))

;;; Property 6 (not in the spike plan; ADR 0007, "Isolation of recovered
;;; work"): suspect work is worked on alone.

(defun suspects-alone? (pool input)
  "After any events and a run to the end, no pass left a suspect lease held
beside another lease, and no ordinary item was claimed while a suspect item
was due. The simulator judges both from the stored fields, not with the
library's predicates."
  (destructuring-bind (count slots attempts free offset natures events pattern) input
    (let ((world (build-world (kinds-from pool count offset) natures
                              :policy (property-policy attempts free)
                              :slots (max 1 slots))))
      (dolist (event events) (apply-event! world event))
      (run-out! world :plain-result (cycler pattern))
      (keep-coverage! world)
      (and (zerop (world-isolation-breaks world))
           (zerop (world-order-breaks world))))))

;;; Property 2: a lowered limit leaves no item stuck.

(defun gen-lowered ()
  (gen-tuple (gen-integer 1 4) (gen-integer 1 3) (gen-integer 1 5) (gen-integer 0 3)
             (gen-integer 0 3) (gen-natures) (gen-list (gen-event) 40)
             (gen-integer 1 3) (gen-integer 0 2) (gen-pattern)))

(defun lowered? (pool input)
  "Events under high limits, then both limits are lowered, then the worst
for ever: every thing still ends within the bound of the lowered policy."
  (destructuring-bind (count slots attempts free offset natures events
                       lower-attempts lower-free pattern)
      input
    (let ((world (build-world (kinds-from pool count offset) natures
                              :policy (property-policy attempts free)
                              :slots (max 1 slots))))
      (dolist (event events) (apply-event! world event))
      (apply-event! world (list :lower-attempts (max 1 lower-attempts)))
      (apply-event! world (list :lower-free (max 0 lower-free)))
      (reset-counts! world)
      (let ((ended? (run-out! world :plain-result (cycler pattern))))
        (keep-coverage! world)
        (and ended? (within-bound? world))))))

;;; Property 3: a clean shutdown never spends an attempt.

(defun gen-shutdowns ()
  (gen-tuple (gen-integer 1 4) (gen-integer 1 3) (gen-integer 0 3) (gen-integer 0 3)
             (gen-integer 0 3) (gen-list (gen-event) 40)
             (gen-list (gen-integer 0 99) 5)))

(defun cost-snapshot (world)
  (map 'list (lambda (entry)
               (let* ((thing (entry-thing entry))
                      (lease (thing-lease thing)))
                 (list (thing-charged thing)
                       (and lease (lease-process-recoveries lease))
                       (and lease (lease-state lease))
                       (thing-outcome thing))))
       (world-entries world)))

(defun settle! (world)
  "Let every lease expire and every backoff pass, then recover without
claiming, so that nothing is leased and a later recovery has nothing to
charge."
  (incf (world-now world) 10000)
  (setf (world-holdings world) '())
  (recover! world)
  (tend! world))

(defvar *released* 0
  "Drain releases that applied, over the cases of the property now running.")

(defun shutdown-costs-nothing? (pool input &key (wait-base 0) recover-first? (free-base 0))
  "After any events and a settling, cycles of claim, wait and clean shutdown
change no thing's charged count, process-recoveries, state or outcome, and
leave every thing that is not ended due at once. There is always at least
one cycle. WAIT-BASE is added to each wait: with the lease length it makes
every release late. With RECOVER-FIRST? a recovery runs between the closing
of the gate and the releases. FREE-BASE is added to the free-recovery
limit."
  (destructuring-bind (count slots attempts free offset events waits) input
    (let ((world (build-world (kinds-from pool count offset) '()
                              :policy (property-policy attempts (+ free-base (max 0 free)))
                              :slots (max 1 slots))))
      (dolist (event events) (apply-event! world event))
      (settle! world)
      (let ((before (cost-snapshot world))
            (released-before (world-released world)))
        (let ((due-at-once? t))
          (dolist (wait (cons 0 waits))
            (pass! world)
            (incf (world-now world) (+ wait-base (max 0 wait)))
            (let ((counts (map 'list #'entry-releases (world-entries world))))
              (shutdown! world :recover-first? recover-first?)
              ;; A thing this shutdown released is waiting and due at once.
              (map nil (lambda (entry count)
                         (when (> (entry-releases entry) count)
                           (let ((lease (thing-lease (entry-thing entry))))
                             (unless (and lease (row-due? lease (world-now world)))
                               (setf due-at-once? nil)))))
                   (world-entries world) counts)))
          (settle! world)
          (keep-coverage! world)
          (incf *released* (- (world-released world) released-before))
          (and due-at-once? (equal before (cost-snapshot world))))))))

;;; Property 4: an item that ends the process every time becomes terminal
;;; within a computed number of restarts.

(defun gen-killer ()
  (gen-tuple (gen-integer 0 4) (gen-integer 0 3) (gen-integer 1 3)))

(defun killer-ends? (kind input)
  "A fresh thing whose work ends the process every time ends :failed after
exactly free-limit + attempt-limit process deaths."
  (destructuring-bind (attempts free slots) input
    (let* ((policy (property-policy attempts free))
           (world (build-world (list kind) '(:killer) :policy policy :slots (max 1 slots)))
           (ended? (run-out! world)))
      (keep-coverage! world)
      (and ended?
           (eq (thing-outcome (first (world-things world))) :failed)
           (= (world-deaths world)
              (+ (policy-free-recovery-limit policy) (policy-attempt-limit policy)))))))

;;; Property 5: an innocent item leased beside it does not.

(defun gen-innocent (free-span)
  "FREE-SPAN is how far the free-recovery limit ranges above the base that
INNOCENTS-SUCCEED? is given."
  (gen-tuple (gen-integer 2 4) (gen-integer 2 3) (gen-integer 0 3)
             (gen-integer 0 free-span) (gen-integer 0 3)
             (gen-list (gen-event :endings? nil :waits? nil) 30)))

(defun innocents-succeed? (pool input &key (free-base 1) (killer :killer))
  "One killer and good things beside it, any interleaving of passes and
steps, then a run to the end: every good thing succeeds. The clock moves
only in the run to the end, where a good thing's holder always steps before
its lease expires; so a good thing is never charged for its own lateness."
  (destructuring-bind (count slots attempts free offset events) input
    (let* ((count (max 2 count))
           (world (build-world (kinds-from pool count offset)
                               (cons killer (make-list (1- count) :initial-element :good))
                               :policy (property-policy attempts (+ free-base (max 0 free)))
                               :slots (max 2 slots))))
      (dolist (event events) (apply-event! world event))
      (let ((ended? (run-out! world)))
        (keep-coverage! world)
        (and ended?
             (every (lambda (entry)
                      (or (not (eq (entry-nature entry) :good))
                          (eq (thing-outcome (entry-thing entry)) :succeeded)))
                    (world-entries world)))))))

;;; Properties of the functions alone, with no simulator.

(defun gen-lease-case ()
  "State, attempt, expiry, generation, process-recoveries, next-due; then the
presented token, now, the current generation, attempt limit above one and
free limit; last the failures: 0 for a lease that charges the attempt, k for
one that charges failures and has counted k - 1."
  (gen-tuple (gen-choice #(:waiting :leased :ended)) (gen-integer 0 6)
             (gen-integer 90 110) (gen-integer 1 2) (gen-integer 0 4)
             (gen-integer 90 110)
             (gen-choice #("current" "other" nil)) (gen-integer 90 110)
             (gen-integer 1 2) (gen-integer 0 4) (gen-integer 0 3)
             (gen-integer 0 7)))

(defun lease-of-case (input)
  (destructuring-bind (state attempt expires generation recoveries next-due &rest rest) input
    (declare (ignore rest))
    ;; A leased lease has been claimed, so its attempt is at least 1.
    (make-lease :charges (if (plusp (max 0 (nth 11 input))) :failures :attempt)
                :failures (and (plusp (max 0 (nth 11 input))) (1- (nth 11 input)))
                :state state :attempt (+ (max 0 attempt) (if (eq state :leased) 1 0))
                :token (and (eq state :leased) "current")
                :expires-at (and (eq state :leased) expires)
                :generation (and (eq state :leased) generation)
                :process-recoveries (max 0 recoveries)
                :next-due (and (eq state :waiting) next-due))))

(defun holder-and-recovery-exclusive? (input)
  "For every lease, token and time: a holder's step and a recovery never
both apply; a step with an invalid token returns the lease itself; and the
holder's steps agree with each other on which tokens are valid."
  (let ((lease (lease-of-case input)))
    (destructuring-bind (presented now generation attempts free failures) (nthcdr 6 input)
      (declare (ignorable failures))
      (let* ((policy (property-policy attempts free))
             (valid? (token-valid? lease presented now))
             (recovery (recover lease policy now generation))
             (steps (list (multiple-value-list (complete lease presented now))
                          (multiple-value-list (checkpoint lease policy presented now))
                          (multiple-value-list (fail lease policy presented now))
                          (multiple-value-list (release lease presented now)))))
        (and (not (and valid? (not (member recovery '(:not-leased :not-expired)))))
             (every (lambda (step)
                      (if valid?
                          (not (eq (first step) :stale-lease))
                          (and (eq (first step) :stale-lease) (eq (second step) lease))))
                    steps))))))

(defun recovery-total? (input)
  "Every expired lease has exactly one recovery, under any policy: free only
from an earlier generation below the free limit; otherwise charged, and
terminal exactly when the attempt is at or above the limit."
  (let ((lease (lease-of-case input)))
    (destructuring-bind (presented now generation attempts free failures) (nthcdr 6 input)
      (declare (ignorable failures))
      (declare (ignore presented))
      (let ((policy (property-policy attempts free)))
        (multiple-value-bind (outcome new) (recover lease policy now generation)
          (if (not (expired? lease now))
              (and (member outcome '(:not-leased :not-expired)) (eq new lease))
              (let ((free? (and (/= (lease-generation lease) generation)
                                (< (lease-process-recoveries lease)
                                   (policy-free-recovery-limit policy)))))
                (and (null (lease-token new))
                     ;; The count this oracle expects, not the library's.
                     (eql (lease-failures new)
                          (cond ((not (plusp failures)) nil)
                                (free? (1- failures))
                                (t failures)))
                     (eq outcome
                         (cond (free? :free)
                               ((>= (if (plusp failures) failures (lease-attempt lease))
                                    (policy-attempt-limit policy))
                                :charged-terminal)
                               (t :charged-retry)))))))))))

;;; The report.

(defun pools (kinds)
  "Each kind alone, and Shimbun's two work tables together, which one worker
claims from."
  (append (mapcar #'list kinds)
          (when (subsetp '(:shimbun-fetch :shimbun-retention) kinds)
            (list '(:shimbun-fetch :shimbun-retention)))))

(defun run-property (name generator predicate stream)
  "Run one property; print its row; return true when it passed."
  (let* ((failure nil)
         (noise (make-string-output-stream))
         (passed? (let ((*error-output* noise))
                    (multiple-value-bind (passed? found)
                        (check-property name generator predicate :cases *cases*)
                      (setf failure found)
                      passed?))))
    (if passed?
        (format stream "| ~A | pass | |~%" name)
        (let ((*print-pretty* nil))
          (format stream "| ~A | COUNTEREXAMPLE | seed ~D, case ~D, shrunk input =~S=~@[, error ~A~] |~%"
                  name
                  (konbini.lib.test-support:property-failure-seed failure)
                  (konbini.lib.test-support:property-failure-case-number failure)
                  (konbini.lib.test-support:property-failure-shrunk failure)
                  (konbini.lib.test-support:property-failure-detail failure))))
    passed?))

(defun pool-name (pool)
  (format nil "~{~(~A~)~^ + ~}" pool))

(defun report-coverage (kinds stream)
  (format stream "~%* Rows the simulations applied~%~%| Caller | Applied | Never applied by a simulation |~%|-~%")
  (dolist (kind kinds)
    (let* ((rows (lease-rows kind))
           (applied (remove-if-not (lambda (id) (gethash (cons kind id) *coverage*)) rows)))
      (format stream "| ~(~A~) | ~{~A~^, ~} | ~{~A~^, ~} |~%"
              kind applied (set-difference rows applied :test #'string=)))))

(defun report-properties (kinds stream)
  "Run every property for every pool of KINDS and print the tables. Returns
the number of properties that failed, the probes not counted."
  (let ((failed 0))
    (format stream "~%* Properties (~D cases each)~%~%| Property | Result | Counterexample |~%|-~%" *cases*)
    (let ((*cases* 5000))
      (unless (run-property "0a a holder's step and a recovery never both apply (5000 cases)"
                            (gen-lease-case) #'holder-and-recovery-exclusive? stream)
        (incf failed))
      (unless (run-property "0b every expired lease has exactly one recovery (5000 cases)"
                            (gen-lease-case) #'recovery-total? stream)
        (incf failed)))
    (dolist (pool (pools kinds))
      (flet ((run (label generator predicate)
               (unless (run-property (format nil "~A: ~A" label (pool-name pool))
                                     generator predicate stream)
                 (incf failed))))
        (run "1 bounded retries" (gen-bounded) (lambda (input) (bounded? pool input)))
        (run "2 lowered limits" (gen-lowered) (lambda (input) (lowered? pool input)))
        (setf *released* 0)
        (run "3 clean shutdown is free" (gen-shutdowns)
             (lambda (input) (shutdown-costs-nothing? pool input)))
        (format stream "| (property 3, ~A: ~D drain releases applied over the cases) | | |~%"
                (pool-name pool) *released*)
        (when (null (rest pool))
          (run "4 killer ends in free + limit deaths" (gen-killer)
               (lambda (input) (killer-ends? (first pool) input))))
        (run "5 innocents succeed, free limit 1 to 3" (gen-innocent 2)
             (lambda (input) (innocents-succeed? pool input)))
        (run "6 suspect work is leased alone and goes first" (gen-bounded)
             (lambda (input) (suspects-alone? pool input)))))
    (format stream "~%Property failures: ~D~%" failed)
    (format stream "~%* Probes (a counterexample is expected)~%~%| Probe | Result | Counterexample |~%|-~%")
    (dolist (pool (pools kinds))
      (run-property (format nil "5 with free limit 0: ~A" (pool-name pool))
                    (gen-innocent 0)
                    (lambda (input) (innocents-succeed? pool input :free-base 0))
                    stream)
      (run-property (format nil "5 with a killer that outlives its lease, free limit 1 to 3: ~A"
                            (pool-name pool))
                    (gen-innocent 2)
                    (lambda (input) (innocents-succeed? pool input :killer :outliver))
                    stream)
      (run-property (format nil "5 with a killer that outlives its lease, free limit 2 to 4: ~A"
                            (pool-name pool))
                    (gen-innocent 2)
                    (lambda (input) (innocents-succeed? pool input :killer :outliver
                                                                   :free-base 2))
                    stream)
      (run-property (format nil "3 with every release after the lease expired, recovered by the next process: ~A"
                            (pool-name pool))
                    (gen-shutdowns)
                    (lambda (input) (shutdown-costs-nothing? pool input :wait-base 100))
                    stream)
      (run-property (format nil "3 with the lease expired and recovered before the drain, free limit 1 to 4: ~A"
                            (pool-name pool))
                    (gen-shutdowns)
                    (lambda (input) (shutdown-costs-nothing? pool input :wait-base 100
                                                             :recover-first? t :free-base 1))
                    stream))
    (report-coverage kinds stream)
    failed))
