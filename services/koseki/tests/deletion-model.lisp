;;;; The reference model of the deletion-work machine (the verification plan, "Independent executable
;;;; reference model"; the state model, DEL-01 to DEL-10). Written from the state model's text and never
;;;; from src/deletion-*.lisp; each rule is quoted where it is applied.
;;;;
;;;; The machine is one deletion operation with the process that works on it: the generation, its claim
;;;; gate, the lease that its worker believes it holds, and its configuration. The state is a property
;;;; list, so a test reads it with GETF and compares it with EQUAL:
;;;;
;;;;   of the row: :STATE :ATTEMPTS :FINALIZATION-FAILURES :PROCESS-RECOVERIES :NEXT-DUE :REASON :TOKEN
;;;;     :EXPIRES-AT :LEASE-GENERATION :COMPLETED-AT, and :PARTICIPANTS, each (ID STATUS FAILURES
;;;;     SETTLED-AT), ascending;
;;;;   of the process: :GENERATION, a number; :GATE-OPEN?; :HELD, the token that its worker was given, or
;;;;     NIL; :BUILD, :LIMIT and :FREE-RECOVERY-LIMIT;
;;;;   :NOW in milliseconds, 0 at the admission; a caller that needs a real time moves :NOW and :NEXT-DUE.
;;;;
;;;; A token is the number of the claim that made it, a :REASON a word of this file. What a process knows
;;;; is forgotten when it ends: :HELD and :GATE-OPEN? are the process's, everything of the row stays.
;;;;
;;;; The build and the configuration are fixed while a process runs, so a command that changes one of them
;;;; is the end of the process and the start of another.

(in-package #:konbini.service.koseki.deletion-model.tests)

(defconstant +lease-ms+ 300000 "koseki.deletion.lease-seconds, its default.")
(defconstant +retry-base-ms+ 60000 "koseki.deletion.retry-base-seconds, its default.")
(defconstant +retry-cap-ms+ 3600000 "\"Doubles per failure, capped at 3600\".")

(defconstant +longest-wait-ms+ 3600000
  "The largest backoff and the largest lease: an instant further ahead is of a wrong clock (MD-LIF-128).")

(defconstant +set-back-ms+ 4000000 "How far back (:CLOCK :BACK) puts the clock: past the bound.")

(defun initial-work (&key participants build limit free-recovery-limit)
  "The state of the machine right after DEL-01, for a snapshot of PARTICIPANTS, the running BUILD, the LIMIT
of the failures and the FREE-RECOVERY-LIMIT: \"create pending work, due immediately, with subject ID,
participant snapshot, every participant unacknowledged, zero failure counts, zero process-recoveries, a zero
finalization failure count\"."
  (list :state :pending :attempts 0 :finalization-failures 0 :process-recoveries 0 :next-due 0
        :reason nil :token nil :expires-at nil :lease-generation nil :completed-at nil
        :participants (mapcar (lambda (id) (list id :unacknowledged 0 nil))
                              (sort (copy-list participants) #'string<))
        :generation 1 :gate-open? t :held nil :build build :limit limit
        :free-recovery-limit free-recovery-limit :now 0))

(defparameter *keys*
  '(:state :attempts :finalization-failures :process-recoveries :next-due :reason :token :expires-at
    :lease-generation :completed-at :participants :generation :gate-open? :held :build :limit
    :free-recovery-limit :now)
  "The keys of a state, in their order.")

(defun changed (state &rest changes)
  "STATE with CHANGES, a property list of some of its keys."
  (mapcan (lambda (key) (list key (getf changes key (getf state key)))) *keys*))

;;; What the rules ask

(defun leased? (state)
  (eq :leased (getf state :state)))

(defun token-valid? (state)
  "\"Lease token is current and unexpired\", of the token that the worker holds."
  (and (leased? state)
       (getf state :held)
       (eql (getf state :held) (getf state :token))
       (< (getf state :now) (getf state :expires-at))))

(defun passed? (state instant)
  "True when INSTANT is no longer waited for."
  (or (<= instant (getf state :now))
      (> (- instant (getf state :now)) +longest-wait-ms+)))

(defun in-build? (state participant)
  (member (first participant) (getf state :build) :test #'string=))

(defun unacknowledged? (participant)
  (eq :unacknowledged (second participant)))

(defun next-participant (state)
  "\"Under one lease the worker handles the unsettled participants one at a time, in ascending
participant-ID order\"."
  (find-if #'unacknowledged? (getf state :participants)))

(defun charged-participant (state)
  "DEL-07, \"The count charged\": \"the failure count of the first participant in ID order that is
unacknowledged by its stored status and that the running build contains\", or NIL: \"when there is none (this
includes an empty snapshot), only DEL-08 was left, and the failure is charged to the finalization failure
count\"."
  (find-if (lambda (participant) (and (unacknowledged? participant) (in-build? state participant)))
           (getf state :participants)))

(defun finalization-guard? (state)
  "DEL-08: \"every snapshotted participant is acknowledged or recorded not-in-build, and no participant that
the running build contains is unacknowledged ... one that the build contains but the snapshot lacked must
acknowledge first\"."
  (and (notany #'unacknowledged? (getf state :participants))
       (every (lambda (id)
                (let ((participant (assoc id (getf state :participants) :test #'string=)))
                  (and participant (eq :acknowledged (second participant)))))
              (getf state :build))))

(defun participants-with (state id status failures settled-at)
  "The participants of STATE with the values given for ID."
  (mapcar (lambda (participant)
            (if (string= id (first participant)) (list id status failures settled-at) participant))
          (getf state :participants)))

;;; The transitions

(defun claimed (state)
  "DEL-02: \"become leased, increment the total attempt count once, and set an unguessable lease token, expiry
now plus the lease duration, and the current process generation\"; \"add to the snapshot any required
participant of the running build that it lacks; a snapshot gains participants and never loses one. Set back to
unacknowledged every participant that is recorded not-in-build and that the running build contains. The claim
does not change process-recoveries\"."
  (let* ((known (mapcar (lambda (participant)
                          (destructuring-bind (id status failures settled-at) participant
                            (declare (ignore settled-at))
                            (if (and (eq :not-in-build status) (in-build? state participant))
                                (list id :unacknowledged failures nil)
                                participant)))
                        (getf state :participants)))
         (new (remove-if (lambda (id) (assoc id known :test #'string=)) (getf state :build)))
         (token (1+ (getf state :attempts))))
    (changed state :state :leased :attempts token :next-due nil :reason nil :token token
                   :expires-at (+ (getf state :now) +lease-ms+)
                   :lease-generation (getf state :generation) :held token
                   :participants (sort (append known
                                               (mapcar (lambda (id) (list id :unacknowledged 0 nil))
                                                       new))
                                       #'string< :key #'first))))

(defun acknowledged (state id)
  "DEL-03: \"record that participant once with safe completion metadata, renew the lease expiry to now plus the
lease duration, and set process-recoveries to zero ... it never advances another participant\"."
  (let ((now (getf state :now)))
    (changed state :expires-at (+ now +lease-ms+) :process-recoveries 0
                   :participants (participants-with
                                  state id :acknowledged
                                  (third (assoc id (getf state :participants) :test #'string=)) now))))

(defun recorded-not-in-build (state id)
  "DEL-05: \"record the participant as not-in-build once, with a safe time. Stay leased with the same token.
Count no failure and set process-recoveries to zero\"."
  (changed state :process-recoveries 0
                 :participants (participants-with
                                state id :not-in-build
                                (third (assoc id (getf state :participants) :test #'string=))
                                (getf state :now))))

(defun without-lease (state &rest changes)
  "STATE with CHANGES and \"invalidate the token\"."
  (apply #'changed state :token nil :expires-at nil :lease-generation nil changes))

(defun backoff-ms (count)
  "\"The retry delay after the n-th failure of a participant is retry-base-seconds * 2^(n-1), capped at 3600
seconds\"."
  (min +retry-cap-ms+ (* +retry-base-ms+ (expt 2 (1- count)))))

(defun charged (state reason process-recoveries)
  "The effects that DEL-04, DEL-10 and the charged cases of DEL-07 share. Two values, the next state and
whether it is blocked. \"DEL-04 when the count after the failure is below the limit, DEL-10 when it is at or
above it. That stays true when koseki.deletion.max-attempts is lowered between two runs\"; \"preserve every
acknowledgement and not-in-build record\"."
  (let* ((target (charged-participant state))
         (count (1+ (if target (third target) (getf state :finalization-failures))))
         (blocked? (>= count (getf state :limit)))
         (counted (if target
                      (changed state :participants (participants-with state (first target)
                                                                      :unacknowledged count nil))
                      (changed state :finalization-failures count))))
    (values (without-lease counted :state (if blocked? :blocked :retry)
                                   :next-due (if blocked? nil (+ (getf state :now) (backoff-ms count)))
                                   :reason reason :process-recoveries process-recoveries)
            blocked?)))

(defun failed (state reason)
  "DEL-04 or DEL-10: each has \"set process-recoveries to zero\"."
  (multiple-value-bind (next blocked?) (charged state reason 0)
    (values (changed next :held nil) (if blocked? :blocked :retry))))

(defun completed (state)
  "DEL-08: \"become completed ... Set process-recoveries to zero\"."
  (without-lease state :state :completed :completed-at (getf state :now) :reason nil
                       :process-recoveries 0 :held nil))

(defun recovered (state)
  "DEL-07. \"The first case that applies decides the rest\"."
  (cond ((not (and (leased? state) (passed? state (getf state :expires-at))))
         (values state :nothing))
        ;; "The lease was taken by an earlier process generation, and process-recoveries is below
        ;; application.worker.max-free-recoveries. Become retry, due at once. Count no failure, and add one
        ;; to process-recoveries"
        ((and (/= (getf state :generation) (getf state :lease-generation))
              (< (getf state :process-recoveries) (getf state :free-recovery-limit)))
         (values (without-lease state :state :retry :next-due (getf state :now) :reason nil
                                      :process-recoveries (1+ (getf state :process-recoveries)))
                 :free))
        ;; "Every other expiry ... process-recoveries is unchanged"
        (t (multiple-value-bind (next blocked?)
               (charged state :lease-expired (getf state :process-recoveries))
             (values next (if blocked? :charged-terminal :charged-retry))))))

(defun released (state)
  "DEL-09: \"become retry, due immediately, and invalidate the token. No failure is counted and
process-recoveries is unchanged. The total attempt count is not given back\"."
  (without-lease state :state :retry :next-due (getf state :now) :reason nil))

(defun started (state &rest changes)
  "The process is over, however it ended, and another runs with CHANGES of its build or its configuration. Its
gate is open: \"it opens at APP-04\"."
  (apply #'changed state :generation (1+ (getf state :generation)) :gate-open? t :held nil changes))

;;; The steps of the worker

(defun answered (state kind)
  "The worker has called the next unsettled participant and records what the port answered. The port \"either
reaches the participant or answers not-in-build\", whatever the participant would have said.

- KIND :PURGED, :ALREADY-PURGED or :NO-DATA: \"the returned success is one of two kinds. Either it is
  acknowledged(receipt) with a receipt for this subject, or it is acknowledged-no-data\".
- :RECEIPT-OF-ANOTHER: \"any other success without a receipt is refused and handled as a retryable failure\".
- :UNAVAILABLE: \"safe retry classification\".

A call may begin before the gate closes and end after it: \"When the call returns, the worker records its
result under the usual token check\"."
  (let ((participant (next-participant state)))
    (cond ((null (getf state :held)) (values state :no-lease-held))
          ;; "A step whose token is no longer current, or has expired, is stale-lease in every state"
          ((not (token-valid? state)) (values (changed state :held nil) :stale-lease))
          ((null participant) (values state :nobody-to-call))
          ((not (in-build? state participant))
           (values (recorded-not-in-build state (first participant)) :not-in-build))
          (t (ecase kind
               ((:purged :already-purged :no-data)
                (values (acknowledged state (first participant)) :acknowledged))
               (:receipt-of-another (failed state :receipt-invalid))
               (:unavailable (failed state :participant-unavailable)))))))

(defun finalized (state commits?)
  "DEL-08, or when its transaction cannot commit DEL-04 and DEL-10 \"with the finalization failure count in
place of a participant's count\". \"Once [the gate] has closed, the worker starts no DEL-08\". \"A finalization
step that the guard refuses fails closed: the deletion stays pending\"."
  (cond ((null (getf state :held)) (values state :no-lease-held))
        ((not (getf state :gate-open?)) (values state :gate-closed))
        ((not (token-valid? state)) (values (changed state :held nil) :stale-lease))
        ((not (finalization-guard? state)) (values state :not-permitted))
        (commits? (values (completed state) :completed))
        (t (failed state :finalization-failed))))

(defun next-step (state)
  "What the worker, which nobody has cancelled, does now: \"once it has closed the worker starts no further
participant call and no DEL-08 either\"; \"the worker goes on to the next unsettled participant, or to DEL-08
when none is left\"; \"the worker holds at most one lease at a time\". It forgets a lease that another runner
has recovered."
  (cond ((and (getf state :held)
              (not (and (leased? state) (eql (getf state :held) (getf state :token)))))
         '(:forget))
        ((not (getf state :gate-open?)) '(:wait))
        ((null (getf state :held)) '(:claim))
        ((next-participant state) (list :call (first (next-participant state))))
        (t '(:finalize))))

;;; The commands

(defun run-work-command (state command)
  "The next state and the outcome of COMMAND, a list:

  (:request)            :EXISTING-OPERATION, \"no second operation\"
  (:look)               the next step of the worker, a list; nothing changes
  (:claim)              :LEASED, or :NOTHING when the gate is closed or nothing is due
  (:answer KIND)        as ANSWERED
  (:finalize :commits)  :COMPLETED; (:finalize :fails) :RETRY or :BLOCKED; or a refusal
  (:recover RUNNER)     by either worker, with the gate open or closed: :FREE, :CHARGED-RETRY,
                        :CHARGED-TERMINAL or :NOTHING
  (:close-gate)         the gate closes, which comes before the drain of each service: :CLOSED
  (:drain)              the gate closes and the worker is cancelled: :RELEASED, :STALE-LEASE or :LEFT
  (:stall)              the worker is cancelled for a stall, and another generation of it runs in the same
                        process: :LEFT
  (:crash)              the process ends at this point, whatever it was doing, and another starts
  (:build IDS)          the same, with another build
  (:limit N)            the same, with another limit of the failures
  (:resume)             :RESUMED or :OPERATION-NOT-BLOCKED
  (:clock :due)         the time of the lease's expiry, or that at which the work is due, when it is ahead
  (:clock :almost)      one millisecond before
  (:clock :back)        more than an hour and a lease earlier: a clock that had run ahead is set right
  (:record)             KAC-12, of what INITIAL-WORK made for no participant: :COMPLETED. \"The last edge is
                        not a step of the worker\", and no command after it changes anything"
  (destructuring-bind (name &optional argument) command
    (ecase name
      (:request (values state :existing-operation))
      (:record (assert (null (getf state :participants)))
       (values (changed state :state :completed :next-due nil :completed-at (getf state :now))
               :completed))
      (:look (values state (next-step state)))
      (:claim
       ;; "the worker's claim gate is open ...; operation due (pending, or retry with next-eligible time
       ;; at or before now)"
       (if (and (getf state :gate-open?)
                (null (getf state :held))
                (member (getf state :state) '(:pending :retry))
                (passed? state (getf state :next-due)))
           (values (claimed state) :leased)
           (values state :nothing)))
      (:answer (answered state argument))
      (:finalize (finalized state (ecase argument (:commits t) (:fails nil))))
      (:recover (check-type argument (member :deletion-worker :maintenance-worker)) (recovered state))
      (:close-gate (values (changed state :gate-open? nil) :closed))
      (:drain
       (let ((closed (changed state :gate-open? nil :held nil)))
         (cond ((null (getf state :held)) (values closed :left))
               ((token-valid? state) (values (released closed) :released))
               (t (values closed :stale-lease)))))
      ;; "Stall cancel: the worker keeps its lease"; "a stall cancellation releases nothing"
      (:stall (values (changed state :held nil) :left))
      (:crash (values (started state) :started))
      (:build (values (started state :build argument) :started))
      (:limit (values (started state :limit argument) :started))
      (:resume
       ;; "become pending, due immediately; set every participant's failure count and the finalization
       ;; failure count to zero; erase no total attempt count, acknowledgement, or not-in-build record;
       ;; leave process-recoveries unchanged"
       (if (eq :blocked (getf state :state))
           (values (changed state :state :pending :next-due (getf state :now) :reason nil
                                  :finalization-failures 0
                                  :participants (mapcar (lambda (participant)
                                                          (destructuring-bind (id status failures at)
                                                              participant
                                                            (declare (ignore failures))
                                                            (list id status 0 at)))
                                                        (getf state :participants)))
                   :resumed)
           (values state :operation-not-blocked)))
      (:clock
       (if (eq :back argument)
           (values (changed state :now (- (getf state :now) +set-back-ms+)) :earlier)
           (let* ((next (or (getf state :expires-at) (getf state :next-due) 0))
                  (time (ecase argument (:due next) (:almost (1- next)))))
             (if (> time (getf state :now))
                 (values (changed state :now time) :later)
                 (values state :now))))))))
