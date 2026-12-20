;;;; A simulated worker: one unit that claims, over the things of one or more
;;;; consumers, with a fake clock, process generations, crashes, clean
;;;; shutdowns and stalls. It stands in for the service's shell: it runs the
;;;; queries (which things exist, in what order) and calls the callers'
;;;; event functions. It decides nothing about a lease itself.
;;;;
;;;; The world is one mutable struct, owned by the run that made it.

(in-package #:lease-decisions)

(defstruct (entry (:copier nil))
  thing
  ;; :outliver ends the process at its first step while it is not suspect.
  ;; Once suspect it does nothing while its lease is valid, and ends the
  ;; process in the pass after its lease was recovered: work that outlives
  ;; its lease.
  (nature :plain :type (member :plain :good :flaky :killer :slow :outliver))
  (claims 0)
  (releases 0)
  (peak-charged 0))

(defstruct (world (:copier nil))
  (now 1000)
  (generation 1)
  policy
  (slots 1)
  (entries (vector) :type simple-vector)
  (holdings '())                        ; (index . token), the worker's memory
  (gate-open? t)
  (tokens 0)
  (deaths 0)
  (isolation-breaks 0)   ; passes after which a suspect lease was held beside another
  (order-breaks 0)       ; claims of an ordinary item while a suspect item was due
  (released 0)           ; drain releases that applied
  (rows (make-hash-table :test 'equal))) ; (kind . id) -> times applied

(defun build-world (kinds natures &key policy (slots 1) (now 1000))
  "A world with one fresh thing per element of KINDS; NATURES is matched to
it by position and padded with :plain."
  (let ((index -1))
    (make-world
     :now now :policy policy :slots slots
     :entries (map 'simple-vector
                   (lambda (kind)
                     (incf index)
                     (make-entry :thing (new-thing kind index now)
                                 :nature (or (nth index natures) :plain)))
                   kinds))))

(defun world-things (world)
  (map 'list #'entry-thing (world-entries world)))

(defun others-of (world index)
  (let ((position -1))
    (remove-if (lambda (thing) (declare (ignore thing)) (= (incf position) index))
               (world-things world))))

(defun note-row! (world thing id)
  (when id
    (incf (gethash (cons (thing-kind thing) id) (world-rows world) 0))))

(defun store! (world index thing id)
  "Put THING at INDEX, record row ID, and track the peak of what it is charged."
  (let ((entry (svref (world-entries world) index)))
    (setf (entry-thing entry) thing
          (entry-peak-charged entry) (max (entry-peak-charged entry) (thing-charged thing)))
    (note-row! world thing id)))

(defun drop-holding! (world holding)
  (setf (world-holdings world) (remove holding (world-holdings world))))

;;; The simulator's own reading of ADR 0007, written on the lease's fields
;;; and not with the library's predicates, so that a defect in the library
;;; does not cancel out in the checks below.

(defun row-suspect? (lease)
  (> (lease-process-recoveries lease) 0))

(defun row-held? (lease now generation)
  (and (eq (lease-state lease) :leased)
       (> (lease-expires-at lease) now)
       (eql (lease-generation lease) generation)))

(defun row-due? (lease now)
  (and (eq (lease-state lease) :waiting)
       (or (null (lease-next-due lease)) (<= (lease-next-due lease) now))))

(defun recover! (world)
  "The recovery step, on every thing. It does not depend on the claim gate."
  (dotimes (index (length (world-entries world)))
    (multiple-value-bind (thing outcome id)
        (recover-thing (entry-thing (svref (world-entries world) index))
                       (world-policy world) (world-now world) (world-generation world))
      (unless (member outcome '(:not-leased :not-expired))
        (store! world index thing id)))))

(defun tend! (world)
  (dotimes (index (length (world-entries world)))
    (let ((entry (svref (world-entries world) index)))
      (setf (entry-thing entry)
            (tend-thing (entry-thing entry) (world-policy world) (world-now world))))))

(defun claim-order (world)
  "Indexes of the things with waiting, due work, in the order the claim
tries them: the ordinary ones first, by ID, then the suspect ones, due
longest first and ties by ID. Ordinary first is the unkind order: only the
library's claim keeps an ordinary item from being taken while a suspect one
is due (ADR 0007, the claim order, step 1)."
  (let* ((now (world-now world))
         (lease-of (lambda (index)
                     (thing-lease (entry-thing (svref (world-entries world) index)))))
         (due (remove-if-not
               (lambda (index)
                 (let ((lease (funcall lease-of index)))
                   (and lease (row-due? lease now))))
               (alexandria:iota (length (world-entries world)))))
         (suspects (remove-if-not (lambda (index) (row-suspect? (funcall lease-of index))) due))
         (ordinary (remove-if (lambda (index) (row-suspect? (funcall lease-of index))) due)))
    (append ordinary
            (stable-sort (copy-list suspects) #'<
                         :key (lambda (index)
                                (or (lease-next-due (funcall lease-of index)) 0))))))

(defun suspect-due? (world)
  (some (lambda (thing)
          (let ((lease (thing-lease thing)))
            (and lease (row-suspect? lease) (row-due? lease (world-now world)))))
        (world-things world)))

(defun claim! (world)
  "Claim due work while the gate is open and a slot is free."
  (when (world-gate-open? world)
    (dolist (index (claim-order world))
      (when (< (length (world-holdings world)) (world-slots world))
        (let ((token (format nil "token-~D" (incf (world-tokens world)))))
          (multiple-value-bind (thing outcome id)
              (claim-thing (entry-thing (svref (world-entries world) index))
                           (world-policy world) (world-now world)
                           :token token :generation (world-generation world)
                           :others (others-of world index))
            (when (eq outcome :claimed)
              (when (and (not (row-suspect? (thing-lease thing))) (suspect-due? world))
                (incf (world-order-breaks world)))
              (store! world index thing id)
              (incf (entry-claims (svref (world-entries world) index)))
              (push (cons index token) (world-holdings world)))))))))

(defun held-leases (world)
  "The leases that count as held: unexpired and of the current generation."
  (remove-if-not (lambda (lease)
                   (and lease (row-held? lease (world-now world) (world-generation world))))
                 (mapcar #'thing-lease (world-things world))))

(defun note-isolation! (world)
  "Count it when a suspect lease is held beside any other lease."
  (let ((held (held-leases world)))
    (when (and (rest held) (some #'row-suspect? held))
      (incf (world-isolation-breaks world)))))

(defun pass! (world)
  "One pass of the worker: recovery, the service's own scheduling, claims."
  (recover! world)
  (tend! world)
  (claim! world)
  (note-isolation! world))

(defun restart! (world)
  "A new process: a new generation, an empty memory, an open gate. Recovery
runs when the service starts."
  (setf (world-holdings world) '()
        (world-gate-open? world) t)
  (incf (world-generation world))
  (recover! world))

(defun crash! (world)
  (incf (world-deaths world))
  (restart! world))

(defun shutdown! (world &key recover-first?)
  "A clean shutdown: the gate closes, every holder releases, the process
ends, and the next one starts. With RECOVER-FIRST? a recovery runs after the
gate has closed and before the releases, as the second recovery runner does
while a service waits for its turn to drain."
  (setf (world-gate-open? world) nil)
  (when recover-first? (recover! world))
  (dolist (holding (world-holdings world))
    (destructuring-bind (index . token) holding
      (multiple-value-bind (thing outcome id)
          (release-thing (entry-thing (svref (world-entries world) index))
                         (world-policy world) token (world-now world))
        (when (eq outcome :released)
          (incf (world-released world))
          (incf (entry-releases (svref (world-entries world) index))))
        (store! world index thing id))))
  (restart! world))

(defun work! (world holding result)
  "The holder of HOLDING takes a step. A killer ends the process instead; a
slow item does nothing. A :plain thing does what RESULT says: a step result,
or :kill or :slow. Returns the outcome, or :died or :slow."
  (destructuring-bind (index . token) holding
    (let* ((entry (svref (world-entries world) index))
           (action (ecase (entry-nature entry)
                     (:killer :kill) (:slow :slow) (:good :ok) (:flaky :retryable)
                     (:outliver (let ((lease (thing-lease (entry-thing entry))))
                                  (if (and lease (row-suspect? lease)) :slow :kill)))
                     (:plain result))))
      (case action
        (:kill (crash! world) :died)
        (:slow :slow)
        (t (multiple-value-bind (thing outcome id)
               (step-thing (entry-thing entry) (world-policy world) token (world-now world)
                           action)
             (store! world index thing id)
             (unless (eq outcome :checkpointed)
               (drop-holding! world holding))
             outcome))))))

(defun apply-event! (world event)
  "Apply one generated event. Events:
(:pass) (:work n result) (:advance seconds) (:crash) (:shutdown) (:stall)
(:lower-attempts n) (:lower-free n)."
  (ecase (first event)
    (:pass (pass! world))
    (:work (let ((holdings (world-holdings world)))
             (when holdings
               (work! world (nth (mod (second event) (length holdings)) holdings)
                      (third event)))))
    (:advance (incf (world-now world) (second event)))
    (:crash (crash! world))
    (:shutdown (shutdown! world))
    (:stall (setf (world-holdings world) '()))
    (:lower-attempts
     (setf (world-policy world)
           (revise-policy (world-policy world)
                          :attempt-limit (max 1 (min (second event)
                                                     (policy-attempt-limit (world-policy world)))))))
    (:lower-free
     (setf (world-policy world)
           (revise-policy (world-policy world)
                          :free-recovery-limit (min (second event)
                                                    (policy-free-recovery-limit
                                                     (world-policy world))))))))

(defun live-entries (world)
  (remove-if (lambda (entry) (thing-outcome (entry-thing entry)))
             (coerce (world-entries world) 'list)))

(defun next-time (world)
  "The earliest time after now at which a live thing becomes due or its
lease expires; now + 1 when there is none."
  (let* ((now (world-now world))
         (times (mapcan (lambda (entry)
                          (let ((lease (thing-lease (entry-thing entry))))
                            (remove nil
                                    (list (and lease (lease-next-due lease))
                                          (and lease (lease-expires-at lease))
                                          (thing-next-due (entry-thing entry))))))
                        (live-entries world)))
         (later (remove-if (lambda (time) (<= time now)) times)))
    (if later (reduce #'min later) (1+ now))))

(defun outlived-holding? (world)
  "True when a holder of :outliver nature still runs although its lease is
no longer valid."
  (some (lambda (holding)
          (let ((entry (svref (world-entries world) (car holding))))
            (and (eq (entry-nature entry) :outliver)
                 (let ((lease (thing-lease (entry-thing entry))))
                   (not (and lease (token-valid? lease (cdr holding) (world-now world))))))))
        (world-holdings world)))

(defun forget-stale-holdings! (world)
  (setf (world-holdings world)
        (remove-if-not
         (lambda (holding)
           (let ((lease (thing-lease
                         (entry-thing (svref (world-entries world) (car holding))))))
             (and lease (token-valid? lease (cdr holding) (world-now world)))))
         (world-holdings world))))

(defun run-out! (world &key (budget 5000) (plain-result :ok))
  "Run the worker until every thing has an outcome: pass, let every holder
act by its thing's nature (a :plain thing gets PLAIN-RESULT, or what it
returns when it is a function of no arguments), and repeat. When no holder
took a step in a round, the clock moves to the next due time or expiry; a
holder that does nothing is taken to have stalled and been cancelled once
its lease has expired. A holder that outlived its lease ends the process
right after the pass that recovered the lease and claimed again, before any
other holder steps. Returns T when every thing has an outcome within BUDGET
rounds, NIL when the budget ran out: something is stuck."
  (nlet next ((round 0))
    (cond ((null (live-entries world)) t)
          ((>= round budget) nil)
          (t
           (pass! world)
           (if (outlived-holding? world)
               (crash! world)
               (let ((stepped?
                       ;; Oldest claim first: in a fresh world that is the
                       ;; lowest ID, where the properties put the killer.
                       (nlet act ((holdings (reverse (world-holdings world))) (stepped? nil))
                         (if (endp holdings)
                             stepped?
                             (let ((outcome (work! world (first holdings)
                                                   (if (functionp plain-result)
                                                       (funcall plain-result)
                                                       plain-result))))
                               (cond ((eq outcome :died) t)
                                     ((eq outcome :slow) (act (rest holdings) stepped?))
                                     (t (act (rest holdings) t))))))))
                 (forget-stale-holdings! world)
                 (unless stepped?
                   (setf (world-now world) (next-time world)))))
           (next (1+ round))))))
