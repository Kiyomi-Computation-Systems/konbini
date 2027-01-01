(in-package #:konbini.service.koseki.tests)

;;;; Every history of the deletion-work machine to length 6, the model beside the pure rules, and a sample
;;;; beside the store (WP35 to WP37; the plan, section 6). The helpers are prefixed ENUMERATION-.
;;;;
;;;; A state holds all that a later command looks at, so a history is judged by the states that it goes
;;;; through: each command is tried once in each state that some history reaches, and that is every history.

(defun enumeration-run (state command)
  (konbini.service.koseki.deletion-model.tests:run-work-command state command))

(defun enumeration-starts ()
  "Right after DEL-01: a snapshot with reader, which the running build lacks, and one of a build that has
archives alone. A limit of 2 and one free recovery, at the time +STORE-NOW+."
  (mapcar (lambda (participants)
            (enumeration-changed
             (konbini.service.koseki.deletion-model.tests:initial-work
              :participants participants :build '("archives") :limit 2 :free-recovery-limit 1)
             :now +store-now+ :next-due +store-now+))
          '(("archives" "reader") ("archives"))))

(defparameter *enumeration-commands*
  '((:claim) (:answer :purged) (:answer :already-purged) (:answer :no-data)
    (:answer :receipt-of-another) (:answer :unavailable)
    (:finalize :commits) (:finalize :fails) (:recover :deletion-worker) (:recover :maintenance-worker)
    (:close-gate) (:drain) (:stall) (:crash) (:resume) (:clock :due) (:clock :almost) (:limit 1)
    (:build ("archives")) (:build ("archives" "reader")) (:build ()) (:request) (:look))
  "Every command. A build gains reader, loses it again, and loses archives, also after it confirmed.")

(defun enumeration-key (state)
  "A text by which equal states are one: SXHASH looks at the first elements of a list alone."
  (with-standard-io-syntax (prin1-to-string state)))

(defun enumeration-edges (length)
  "Every (STATE COMMAND NEXT OUTCOME) of the histories of LENGTH commands at most, each once."
  (let ((seen (make-hash-table :test 'equal)))
    (flet ((new? (state)
             (let ((key (enumeration-key state)))
               (unless (gethash key seen) (setf (gethash key seen) t)))))
      (nlet next ((left length) (states (remove-if-not #'new? (enumeration-starts))) (edges '()))
        (if (or (zerop left) (endp states))
            edges
            (let* ((found (alexandria:map-product
                           (lambda (state command)
                             (list* state command
                                    (multiple-value-list (enumeration-run state command))))
                           states *enumeration-commands*))
                   (fresh (remove-if-not #'new? (mapcar #'third found))))
              (next (1- left) fresh (nconc found edges))))))))

;;; The pure rules as a system: konbini.lib.leases with the rules of deletion-rules.lisp

(defun enumeration-participants (state)
  (mapcar (lambda (participant)
            (destructuring-bind (id status failures settled-at) participant
              (make-deletion-participant :id id :status status :failures failures
                                         :settled-at settled-at)))
          (getf state :participants)))

(defun enumeration-participant-rows (participants)
  (mapcar (lambda (participant)
            (list (deletion-participant-id participant) (deletion-participant-status participant)
                  (deletion-participant-failures participant)
                  (deletion-participant-settled-at participant)))
          participants))

(defun enumeration-text (number)
  "The text of a token or a generation that the model numbers."
  (and number (format nil "number-~D" number)))

(defun enumeration-number (text)
  (and text (parse-integer text :start (length "number-"))))

(defun enumeration-policy (state)
  (deletion-policy 300 60 (getf state :limit) (getf state :free-recovery-limit)))

(defun enumeration-lease (state count)
  "The lease of STATE, whose next charged event goes to COUNT."
  (konbini.lib.leases:make-lease
   :state (ecase (getf state :state)
            ((:pending :retry) :waiting) (:leased :leased) ((:blocked :completed) :ended))
   :attempt (getf state :attempts) :token (enumeration-text (getf state :token))
   :expires-at-ms (getf state :expires-at)
   :generation (enumeration-text (getf state :lease-generation))
   :process-recoveries (getf state :process-recoveries) :failure-count count
   :next-due-ms (getf state :next-due)))

(defun enumeration-with (state lease name &rest changes)
  "STATE as the row is once LEASE is stored under the state NAME, with CHANGES."
  (let* ((leased? (eq :leased name))
         (row (list :state name :attempts (konbini.lib.leases:lease-attempt lease)
                    :process-recoveries (konbini.lib.leases:lease-process-recoveries lease)
                    :next-due (and (eq :retry name) (konbini.lib.leases:lease-next-due-ms lease))
                    :token (enumeration-number (konbini.lib.leases:lease-token lease))
                    :expires-at (konbini.lib.leases:lease-expires-at-ms lease)
                    :lease-generation (and leased?
                                           (enumeration-number
                                            (konbini.lib.leases:lease-generation lease))))))
    (alexandria:mappend (lambda (entry)
                          (destructuring-bind (key . value) entry
                            (list key (getf changes key (getf row key value)))))
                        (alexandria:plist-alist state))))

(defun enumeration-charge (state event reason)
  "The step of EVENT, a function of the lease and the policy, which may charge the failure REASON. Two
values, the state and the outcome of the library."
  (let* ((participants (enumeration-participants state))
         (target (charge-target participants (getf state :build)))
         (charged (find target participants :key #'deletion-participant-id :test #'equal))
         (count (if charged
                    (deletion-participant-failures charged)
                    (getf state :finalization-failures))))
    (multiple-value-bind (outcome lease)
        (funcall event (enumeration-lease state count) (enumeration-policy state))
      (values
       (case outcome
         ((:retry :terminal :charged-retry :charged-terminal :free)
          (let ((name (if (member outcome '(:terminal :charged-terminal)) :blocked :retry))
                (after (konbini.lib.leases:lease-failure-count lease)))
            (enumeration-with
             state lease name
             :reason (if (eq :free outcome) nil reason)
             :finalization-failures (if target (getf state :finalization-failures) after)
             :participants (mapcar (lambda (row)
                                     (destructuring-bind (id status failures settled-at) row
                                       (list id status (if (equal id target) after failures)
                                             settled-at)))
                                   (getf state :participants)))))
         (t state))
       outcome))))

(defparameter *enumeration-answers*
  '((:purged :purged ("the-subject" . "an-operation"))
    (:already-purged :already-purged ("the-subject" . "an-earlier-operation"))
    (:no-data :acknowledged-no-data)
    (:receipt-of-another :purged ("another-subject" . "an-operation"))
    (:unavailable :unavailable "database_unavailable"))
  "What the port answers for each KIND of the model.")

(defparameter *enumeration-reasons*
  '((:receipt-invalid . "receipt_invalid") (:participant-unavailable . "database_unavailable")
    (:finalization-failed . "finalization_failed") (:lease-expired . "lease_expired"))
  "The text of each reason of the model.")

(defun enumeration-reason (text)
  (car (rassoc text *enumeration-reasons* :test #'equal)))

(defun enumeration-judged-answer (state participant kind)
  "JUDGE-PURGE-ANSWER of what the port says of PARTICIPANT: it reaches it, or the build has it not."
  (judge-purge-answer (if (member participant (getf state :build) :test #'string=)
                          (rest (assoc kind *enumeration-answers*))
                          '(:not-in-build))
                      "the-subject"))

(defun enumeration-operation (state)
  "The row of STATE as the DELETION-OPERATION that the worker reads."
  (make-deletion-operation
   :id +deletion-id+ :subject +store-subject+ :state (getf state :state)
   :attempts (getf state :attempts) :lease-token (enumeration-text (getf state :token))
   :participants (enumeration-participants state)))

(defun enumeration-next-step (state)
  (next-deletion-step :cancellation nil :gate-open? (getf state :gate-open?)
                      :operation (and (getf state :held) (enumeration-operation state))
                      :token (enumeration-text (getf state :held))))

(defun enumeration-changed (state &rest changes)
  (alexandria:mappend (lambda (entry) (list (car entry) (getf changes (car entry) (cdr entry))))
                      (alexandria:plist-alist state)))

(defun enumeration-settled (state participant status renew?)
  "The checkpoint of the holder: PARTICIPANT is STATUS."
  (multiple-value-bind (outcome lease)
      (konbini.lib.leases:checkpoint (enumeration-lease state 0) (enumeration-policy state)
                                     (enumeration-text (getf state :held)) (getf state :now)
                                     :renew? renew?)
    (if (eq :checkpointed outcome)
        (values (enumeration-with
                 state lease :leased
                 :participants (mapcar (lambda (row)
                                         (if (string= participant (first row))
                                             (list participant status (third row) (getf state :now))
                                             row))
                                       (getf state :participants)))
                status)
        (values (enumeration-changed state :held nil) :stale-lease))))

(defun enumeration-failure (state reason)
  (multiple-value-bind (next outcome)
      (enumeration-charge state
                          (lambda (lease policy)
                            (konbini.lib.leases:fail lease policy
                                                     (enumeration-text (getf state :held))
                                                     (getf state :now)))
                          (enumeration-reason reason))
    (values (enumeration-changed next :held nil)
            (ecase outcome
              (:retry :retry) (:terminal :blocked) (:stale-lease :stale-lease)))))

(defun enumeration-answer (state kind)
  (let* ((participant (find :unacknowledged (getf state :participants) :key #'second))
         (judged (and participant (enumeration-judged-answer state (first participant) kind))))
    (cond ((null (getf state :held)) (values state :no-lease-held))
          ((null participant)
           (if (konbini.lib.leases:token-valid? (enumeration-lease state 0)
                                                (enumeration-text (getf state :held))
                                                (getf state :now))
               (values state :nobody-to-call)
               (values (enumeration-changed state :held nil) :stale-lease)))
          (t (ecase (first judged)
               (:acknowledged (enumeration-settled state (first participant) :acknowledged t))
               (:not-in-build (enumeration-settled state (first participant) :not-in-build nil))
               (:failed (enumeration-failure state (second judged))))))))

(defun enumeration-finalize (state commits?)
  (let ((token (enumeration-text (getf state :held))))
    (cond ((null token) (values state :no-lease-held))
          ((not (getf state :gate-open?)) (values state :gate-closed))
          (t (multiple-value-bind (outcome lease)
                 (konbini.lib.leases:complete (enumeration-lease state 0) token (getf state :now))
               (cond ((eq :stale-lease outcome)
                      (values (enumeration-changed state :held nil) :stale-lease))
                     ((not (finalization-permitted? (enumeration-participants state)
                                                    (getf state :build)))
                      (values state :not-permitted))
                     (commits?
                      (values (enumeration-with state lease :completed :held nil :reason nil
                                                :completed-at (getf state :now))
                              :completed))
                     (t (enumeration-failure state "finalization_failed"))))))))

(defun enumeration-claim (state)
  (if (and (getf state :gate-open?) (null (getf state :held)))
      (multiple-value-bind (outcome lease)
          (konbini.lib.leases:claim (enumeration-lease state 0) (enumeration-policy state)
                                    (getf state :now) '()
                                    :token (enumeration-text (1+ (getf state :attempts)))
                                    :generation (enumeration-text (getf state :generation)))
        (if (eq :claimed outcome)
            (values (enumeration-with
                     state lease :leased
                     :reason nil :held (1+ (getf state :attempts))
                     :participants (enumeration-participant-rows
                                    (snapshot-at-claim (enumeration-participants state)
                                                       (getf state :build))))
                    :leased)
            (values state :nothing)))
      (values state :nothing)))

(defun enumeration-recover (state)
  (multiple-value-bind (next outcome)
      (enumeration-charge state
                          (lambda (lease policy)
                            (konbini.lib.leases:recover
                             lease policy (getf state :now)
                             :generation (enumeration-text (getf state :generation))))
                          :lease-expired)
    (values next (if (member outcome '(:not-leased :not-expired)) :nothing outcome))))

(defun enumeration-drain (state)
  "As the worker is cancelled for a drain: NEXT-DELETION-STEP says whether there is a lease to release."
  (let* ((closed (enumeration-changed state :gate-open? nil :held nil))
         (step (next-deletion-step
                :cancellation :drain :gate-open? nil
                :operation (and (getf state :held) (enumeration-operation state))
                :token (enumeration-text (getf state :held)))))
    (multiple-value-bind (outcome lease)
        (if (equal '(:release) step)
            (konbini.lib.leases:release (enumeration-lease state 0) (enumeration-policy state)
                                        (enumeration-text (getf state :held)) (getf state :now))
            (if (getf state :held) :stale-lease :left))
      (values (if (eq :released outcome)
                  (enumeration-with closed lease :retry :reason nil)
                  closed)
              outcome))))

(defun enumeration-by-the-rules (state command)
  "The next state and the outcome of COMMAND by the product's pure rules. A command that is the world's and
not the product's, a clock or the end of a process, has no rule and is the model's."
  (destructuring-bind (name &optional argument) command
    (ecase name
      (:request (values state (judge-deletion-request :account nil :last-administrator? nil
                                                      :operation (enumeration-operation state))))
      (:look (values state (enumeration-next-step state)))
      (:claim (enumeration-claim state))
      (:answer (enumeration-answer state argument))
      (:finalize (enumeration-finalize state (eq :commits argument)))
      (:recover (enumeration-recover state))
      (:drain (enumeration-drain state))
      ((:stall :crash :build :limit :resume :clock :close-gate) (enumeration-run state command)))))

(defun enumeration-first-few (function edges)
  "Three at most of what FUNCTION says, other than NIL, of EDGES: a report that can be read."
  (let ((said (remove nil (mapcar function edges))))
    (subseq said 0 (min 3 (length said)))))

(define-test the-model-of-a-deletion-begins-with-a-claim
  (let ((state (konbini.service.koseki.deletion-model.tests:initial-work
                :participants '("archives") :build '("archives") :limit 2 :free-recovery-limit 1)))
    (is eq :leased (nth-value 1 (enumeration-run state '(:claim))))))

(define-test every-history-to-length-six-is-the-same-by-the-rules-and-by-the-model
  (let ((edges (enumeration-edges 6)))
    (is equal '()
        (enumeration-first-few
         (lambda (edge)
           (destructuring-bind (state command next outcome) edge
             (multiple-value-bind (by-rules word) (enumeration-by-the-rules state command)
               (unless (and (equal next by-rules) (equal outcome word))
                 (list command state :model outcome next :rules word by-rules)))))
         edges))
    ;; and each thing that can happen is among them, or nothing was compared
    (let ((tally (history-tally (mapcar (lambda (edge)
                                          (destructuring-bind (state command next outcome) edge
                                            (declare (ignore state next))
                                            (list (first command)
                                                  (if (consp outcome) (first outcome) outcome))))
                                        edges))))
      (dolist (case '((:request :existing-operation)
                      (:look :claim) (:look :call) (:look :finalize) (:look :wait) (:look :forget)
                      (:claim :leased) (:claim :nothing)
                      (:answer :acknowledged) (:answer :not-in-build) (:answer :retry)
                      (:answer :blocked) (:answer :stale-lease)
                      (:finalize :completed) (:finalize :retry) (:finalize :blocked)
                      (:finalize :not-permitted) (:finalize :stale-lease) (:finalize :gate-closed)
                      (:recover :free) (:recover :charged-retry) (:recover :charged-terminal)
                      (:recover :nothing) (:drain :released) (:drain :left) (:drain :stale-lease)
                      (:resume :resumed) (:resume :operation-not-blocked)))
        (true (plusp (funcall tally case)) "~S never came" case)))))

;;; What holds of the model itself, whatever the product does

(defun enumeration-sound? (edge)
  "What the state model says of every state and every step, told from the rows of EDGE alone."
  (destructuring-bind (state command next outcome) edge
    (declare (ignore outcome))
    (flet ((settled (state)
             (mapcar #'first (remove :acknowledged (getf state :participants)
                                     :key #'second :test-not #'eq)))
           (count-of (state)
             (reduce #'+ (getf state :participants) :key #'third
                                                    :initial-value (getf state :finalization-failures))))
      (and ;; "Completed is terminal"
           (or (not (eq :completed (getf state :state)))
               (equal (subseq state 0 22) (subseq next 0 22)))
           ;; "one that acknowledged ... stays acknowledged"; "a snapshot ... never loses one"
           (subsetp (settled state) (settled next) :test #'string=)
           (subsetp (mapcar #'first (getf state :participants))
                    (mapcar #'first (getf next :participants)) :test #'string=)
           ;; invariant 41: "No expired deletion lease is recovered without either spending a free recovery
           ;; or counting a failure"
           (or (not (eq :recover (first command)))
               (equal state next)
               (= 1 (- (+ (getf next :process-recoveries) (count-of next))
                       (+ (getf state :process-recoveries) (count-of state)))))
           ;; invariant 34
           (or (eq :blocked (getf state :state))
               (not (eq :blocked (getf next :state)))
               (<= (getf state :limit)
                   (reduce #'max (getf next :participants) :key #'third
                                                           :initial-value (getf next :finalization-failures))))
           ;; invariant 33: reader is charged only by a build that has it
           (every (lambda (participant)
                    (destructuring-bind (id status failures settled-at) participant
                      (declare (ignore status settled-at))
                      (or (member id (getf state :build) :test #'string=)
                          (<= failures (or (third (assoc id (getf state :participants)
                                                         :test #'string=))
                                           0)))))
                  (getf next :participants))))))

(define-test the-model-of-the-work-keeps-what-the-state-model-says-of-every-step
  (is equal '() (enumeration-first-few (lambda (edge) (unless (enumeration-sound? edge) edge))
                                       (enumeration-edges 6))))

(define-test every-deletion-that-is-worked-on-completes
  ;; from each state that five commands reach: a worker that runs, a port that answers, a clock that goes
  ;; on and an administrator who resumes what is blocked complete it in few steps
  (labels ((finish (state turns)
             (nlet next ((state state) (turns turns))
               (cond ((eq :completed (getf state :state)) :completed)
                     ((zerop turns) (list :not-completed state))
                     (t (flet ((after (command) (values (enumeration-run state command))))
                          (next (ecase (first (nth-value 1 (enumeration-run state '(:look))))
                                  (:claim (reduce (lambda (state command)
                                                    (values (enumeration-run state command)))
                                                  '((:clock :due) (:recover :deletion-worker) (:resume)
                                                    (:clock :due) (:claim))
                                                  :initial-value state))
                                  (:call (after '(:answer :purged)))
                                  (:finalize (after '(:finalize :commits)))
                                  (:forget (after '(:stall)))
                                  (:wait (after '(:crash))))
                                (1- turns))))))))
    (is equal '()
        (enumeration-first-few (lambda (edge)
                                 (let ((end (finish (third edge) 12)))
                                   (unless (eq :completed end) end)))
                               (enumeration-edges 5)))))

;;; The store

(defun enumeration-store-row (connection state)
  "STATE with what the row of the operation and its participants say in the place of its own."
  (let ((operation (find-deletion-operation connection +deletion-id+)))
    (enumeration-changed
     state
     :state (deletion-operation-state operation) :attempts (deletion-operation-attempts operation)
     :finalization-failures (deletion-operation-finalization-failures operation)
     :process-recoveries (deletion-operation-process-recoveries operation)
     :next-due (deletion-operation-next-due operation)
     :reason (and (deletion-operation-reason operation)
                  (or (enumeration-reason (deletion-operation-reason operation))
                      (deletion-operation-reason operation)))
     :token (enumeration-number (deletion-operation-lease-token operation))
     :expires-at (deletion-operation-lease-expires-at operation)
     :lease-generation (enumeration-number (deletion-operation-lease-generation operation))
     :completed-at (deletion-operation-completed-at operation)
     :participants (enumeration-participant-rows (deletion-operation-participants operation)))))

(defun enumeration-store-step! (connection state command event-number)
  "The outcome of COMMAND by the functions of the store, for the worker that STATE describes."
  (destructuring-bind (name &optional argument) command
    (let* ((now (getf state :now))
           (policy (enumeration-policy state))
           (build (getf state :build))
           (held (enumeration-text (getf state :held)))
           (event (invariant-uuid event-number))
           (generation (enumeration-text (getf state :generation)))
           (target (first (find :unacknowledged (getf state :participants) :key #'second))))
      (labels ((written (function)
                 (with-write-transaction (connection) (funcall function)))
               (failure! (reason)
                 (values (written (lambda ()
                                    (fail-deletion! connection policy
                                                    :operation +deletion-id+ :build build
                                                    :reason reason :token held :now now)))))
               (settle! (function word)
                 (let ((outcome (written (lambda ()
                                           (funcall function connection policy
                                                    :operation +deletion-id+ :participant target
                                                    :token held :now now)))))
                   (if (eq :checkpointed outcome) word outcome))))
        (ecase name
          (:claim
           (if (and (null held)
                    (written (lambda ()
                               (claim-deletion! connection policy
                                                :build build :now now :generation generation
                                                :token (enumeration-text (1+ (getf state :attempts)))
                                                :claims-open? (lambda () (getf state :gate-open?))))))
               :leased
               :nothing))
          (:answer
           (cond ((null held) :no-lease-held)
                 ((null target) nil)
                 (t (let ((judged (enumeration-judged-answer state target argument)))
                      (ecase (first judged)
                        (:acknowledged (settle! #'acknowledge-participant! :acknowledged))
                        (:not-in-build (settle! #'record-not-in-build! :not-in-build))
                        (:failed (failure! (second judged))))))))
          (:finalize
           (cond ((null held) :no-lease-held)
                 ((not (getf state :gate-open?)) :gate-closed)
                 ((eq :commits argument)
                  (written (lambda ()
                             (finalize-deletion! connection policy
                                                 :operation +deletion-id+ :build build :token held
                                                 :event-id event :now now))))
                 ;; one whose guard holds and whose transaction could not commit
                 ((finalization-permitted? (enumeration-participants state) build)
                  (failure! "finalization_failed"))
                 (t nil)))
          (:recover (or (second (first (recover-deletions! connection policy
                                                           :build build :generation generation
                                                           :now now)))
                        :nothing))
          (:drain (if held
                      (written (lambda ()
                                 (release-deletion! connection policy :operation +deletion-id+
                                                                      :token held :now now)))
                      :left))
          (:resume (ecase (written (lambda ()
                                     (resume-deletion! connection
                                                       :operation +deletion-id+ :now now
                                                       :actor +store-subject+ :event-id event)))
                     (:resumed :resumed)
                     (:not-blocked :operation-not-blocked)))
          ((:stall :crash :build :limit :clock :close-gate :request :look) nil))))))

(defun enumeration-store-history! (source length)
  "Run a history of LENGTH commands drawn from SOURCE through the model and the store. A list of the
commands and outcomes, and a list of what differed."
  (with-deletion-database (connection)
    (let ((state (draw-choice source (enumeration-starts))))
      (deletion-add! connection :participants (mapcar #'first (getf state :participants)))
      (nlet next ((left length) (state state) (trail '()) (found '()))
        (if (or (zerop left) found)
            (values trail found)
            (let* (;; mostly what the worker would do, or nothing much would happen
                   (command (if (zerop (draw-below source 3))
                                ;; a clock set back is here alone: the pure rules have no bound
                                (draw-choice source (cons '(:clock :back) *enumeration-commands*))
                                (case (first (nth-value 1 (enumeration-run state '(:look))))
                                  (:claim (draw-choice source '((:claim) (:claim) (:clock :due)
                                                                (:resume)
                                                                (:recover :maintenance-worker))))
                                  (:call (draw-choice source '((:answer :purged) (:answer :unavailable)
                                                               (:answer :unavailable) (:clock :due))))
                                  (:finalize (draw-choice source '((:finalize :commits)
                                                                   (:finalize :fails))))
                                  (t '(:crash)))))
                   (outcome (enumeration-store-step! connection state command
                                                     (+ 500 (- length left)))))
              (multiple-value-bind (after word) (enumeration-run state command)
                (let ((stored (enumeration-store-row connection after)))
                  (next (1- left) after
                        (cons (list (first command) (if (consp word) (first word) word)) trail)
                        (unless (and (equal after stored) (or (null outcome) (eq word outcome)))
                          (list command state :model word after :store outcome stored)))))))))))

(define-test a-sample-of-the-histories-of-a-deletion-is-the-same-in-the-store
  (let ((source (make-random-source 34))
        (trails '()))
    (dotimes (number 150)
      (multiple-value-bind (trail found) (enumeration-store-history! source 24)
        (is equal '() found)
        (push trail trails)))
    (let ((tally (history-tally (alexandria:mappend #'identity trails))))
      (dolist (case '((:claim :leased) (:answer :acknowledged) (:answer :not-in-build)
                      (:answer :retry) (:answer :blocked) (:finalize :completed) (:finalize :retry)
                      (:finalize :blocked) (:recover :free) (:recover :charged-retry)
                      (:recover :charged-terminal) (:drain :released) (:resume :resumed)))
        (true (<= 3 (funcall tally case)) "~S came ~D times" case (funcall tally case))))))
