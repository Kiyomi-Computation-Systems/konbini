(in-package #:konbini.lib.leases.tests)

;;;; Properties of one item over sequences of the six events, in both charging
;;;; modes. A history is a start and a list of events; an event is (NAME TOKEN
;;;; MOVE), where TOKEN says which token a holder's step presents and MOVE where
;;;; the clock goes first. What is judged is read from the slots, not from the
;;;; library's predicates.

(defparameter *event-names*
  #(:claim :claim :claim :complete :checkpoint :renew :fail :fail :recover :recover :recover
    :release :restart))

(defun gen-event (source)
  "An event drawn from SOURCE."
  (list (draw-choice source *event-names*)
        (draw-weighted source '((6 . :own) (1 . :other) (1 . :earlier)))
        (draw-weighted source '((4 . :stay) (2 . :a-second) (2 . :before-expiry) (4 . :to-expiry)
                                (1 . :past-expiry) (4 . :to-due)))))

(defun gen-events (source)
  "Up to 40 events drawn from SOURCE."
  (call-times (draw-between source 0 40) #'gen-event source))

(defun gen-history (mode)
  "A generator of the inputs of WALK-HISTORY for a policy that charges MODE: the
mode, the limit, the free limit, the count and the recoveries at the start, and
the events. The start is below the limit or, now and then, above it."
  (gen-tuple (constantly mode) (gen-integer 1 5) (gen-integer 1 3) (gen-integer 0 6)
             (gen-integer 0 4) #'gen-events))

(defstruct (moment (:copier nil))
  "One event of a history as it happened: what the item was BEFORE it and AFTER,
and the OUTCOME, at NOW in GENERATION. EVENT is its name, PRESENTED the token of a
holder's step, POLICY the policy."
  (event nil :read-only t)
  (presented nil :read-only t)
  (now nil :read-only t)
  (generation nil :read-only t)
  (policy nil :read-only t)
  (before nil :read-only t)
  (outcome nil :read-only t)
  (after nil :read-only t))

(defun moved (move lease now)
  "The instant MOVE makes of NOW, never an earlier one."
  (let ((expiry (or (lease-expires-at-ms lease) now)) (due (or (lease-next-due-ms lease) now)))
    (max now (ecase move
               (:stay now) (:a-second (after 1 now)) (:before-expiry (1- expiry))
               (:to-expiry expiry) (:past-expiry (1+ expiry)) (:to-due due)))))

(defun happen (event lease policy presented now generation token)
  "The two values of EVENT's function on LEASE; TOKEN is the token of a claim."
  (ecase event
    (:claim (claim lease policy now '() :token token :generation generation))
    (:complete (complete lease presented now))
    (:checkpoint (checkpoint lease policy presented now))
    (:renew (checkpoint lease policy presented now :renew? t))
    (:fail (fail lease policy presented now))
    (:recover (recover lease policy now :generation generation))
    (:release (release lease policy presented now))))

(defun walk-history (mode limit free count recoveries events)
  "The MOMENTs of EVENTS on one item, in order. A :RESTART gives no moment: it
begins a new process generation."
  (let ((policy (policy-of mode :limit limit :free-recovery-limit free)))
    (nlet next ((events events) (number 1) (generation 1) (now *now*) (earlier "t0")
                (lease (ecase mode
                         (:attempt (waiting-of mode :attempt count
                                                    :process-recoveries recoveries))
                         (:failures (waiting-of mode :failure-count count
                                                     :process-recoveries recoveries))))
                (moments '()))
      (if (endp events)
          (nreverse moments)
          (destructuring-bind (event whose move) (first events)
            (if (eq event :restart)
                (next (rest events) (1+ number) (1+ generation) now earlier lease moments)
                (let* ((now (moved move lease now))
                       (own (or (lease-token lease) earlier))
                       (presented (ecase whose (:own own) (:other "other") (:earlier earlier)))
                       (name (format nil "g~D" generation)))
                  (multiple-value-bind (outcome after)
                      (happen event lease policy presented now name (format nil "t~D" number))
                    (next (rest events) (1+ number) generation now
                          (if (eq :claimed outcome) (or (lease-token lease) earlier) own)
                          after
                          (cons (make-moment :event event :presented presented :now now
                                             :generation name :policy policy :before lease
                                             :outcome outcome :after after)
                                moments))))))))))

(defun held-to-histories? (name judge &key (cases 400))
  "True when JUDGE, a function of the moments of a history, holds for CASES
histories of each charging mode."
  (every (lambda (mode)
           (check-property (list name mode) (gen-history mode)
                           (lambda (input) (funcall judge (apply #'walk-history input)))
                           :cases cases))
         '(:attempt :failures)))

(defun spent (lease)
  "What LEASE has been charged: its failure count, or its attempts without the one
of a claim that has not ended yet."
  (cond ((lease-failure-count lease))
        ((eq :leased (lease-state lease)) (1- (lease-attempt lease)))
        (t (lease-attempt lease))))

(defun charged? (outcome)
  "True when OUTCOME is that of a charged event."
  (member outcome '(:retry :terminal :charged-retry :charged-terminal)))

(defun live-at? (lease now)
  "True when LEASE is leased and NOW is before its expiry, read from the slots."
  (and (eq :leased (lease-state lease)) (< now (lease-expires-at-ms lease))))

(defun history-marks (mode)
  "Everything the first 400 histories of MODE show, of what the properties need."
  (let ((seen '()))
    (flet ((mark (thing true?) (when true? (pushnew thing seen))))
      (check-property
       "coverage" (gen-history mode)
       (lambda (input)
         (destructuring-bind (limit start) (list (second input) (fourth input))
           (mark :start-above-the-limit (> start limit)))
         (dolist (moment (apply #'walk-history input) t)
           (let* ((before (moment-before moment)) (outcome (moment-outcome moment))
                  (live? (live-at? before (moment-now moment)))
                  (own? (equal (moment-presented moment) (lease-token before)))
                  (holder? (not (member (moment-event moment) '(:claim :recover)))))
             (mark outcome t)
             (mark :foreign-token-on-a-live-lease (and holder? live? (not own?)))
             (mark :own-token-on-an-expired-lease
                   (and holder? own? (eq :leased (lease-state before)) (not live?)))
             (mark :late-recovery (and (member outcome '(:free :charged-retry))
                                       (< (lease-expires-at-ms before) (moment-now moment)))))))
       :cases 400 :seed 1))
    seen))

(define-test the-histories-reach-every-outcome
  ;; Without this the properties below could hold by never being tried.
  (both-modes (mode)
    (is equal '()
        (set-difference '(:claimed :not-waiting :not-due :completed :stale-lease :checkpointed
                          :retry :terminal :free :charged-retry :charged-terminal :not-leased
                          :not-expired :released :start-above-the-limit
                          :foreign-token-on-a-live-lease :own-token-on-an-expired-lease
                          :late-recovery)
                        (history-marks mode)))))

(define-test each-charged-event-counts-one-and-nothing-else-counts
  (true (held-to-histories?
         "counts"
         (lambda (moments)
           (every (lambda (moment)
                    (let ((rise (- (spent (moment-after moment)) (spent (moment-before moment))))
                          (outcome (moment-outcome moment)))
                      (cond ((charged? outcome) (= 1 rise))
                            ;; a completion keeps the attempt of its claim
                            ((eq :completed outcome)
                             (= rise (if (lease-failure-count (moment-after moment)) 0 1)))
                            (t (zerop rise)))))
                  moments)))))

(define-test a-charged-event-is-terminal-exactly-from-the-limit-on
  (true (held-to-histories?
         "limit"
         (lambda (moments)
           (every (lambda (moment)
                    (or (not (charged? (moment-outcome moment)))
                        (let ((after (moment-after moment)))
                          (eq (if (>= (spent after) (lease-policy-limit (moment-policy moment)))
                                  :ended
                                  :waiting)
                              (lease-state after)))))
                  moments)))))

(define-test an-ended-item-accepts-nothing
  (true (held-to-histories?
         "ended"
         (lambda (moments)
           (every (lambda (moment)
                    (or (not (eq :ended (lease-state (moment-before moment))))
                        (and (eq (moment-before moment) (moment-after moment))
                             (member (moment-outcome moment)
                                     '(:not-waiting :stale-lease :not-leased)))))
                  moments)))))

(define-test an-expired-lease-is-recovered-and-a-live-one-is-not
  (true (held-to-histories?
         "recovery"
         (lambda (moments)
           (every (lambda (moment)
                    (or (not (eq :recover (moment-event moment)))
                        (let ((before (moment-before moment)))
                          (cond ((not (eq :leased (lease-state before)))
                                 (eq :not-leased (moment-outcome moment)))
                                ((live-at? before (moment-now moment))
                                 (eq :not-expired (moment-outcome moment)))
                                ((and (string/= (moment-generation moment)
                                                (lease-generation before))
                                      (< (lease-process-recoveries before)
                                         (lease-policy-free-recovery-limit
                                          (moment-policy moment))))
                                 (eq :free (moment-outcome moment)))
                                (t (member (moment-outcome moment)
                                           '(:charged-retry :charged-terminal)))))))
                  moments)))))

(define-test a-step-of-the-holder-needs-its-own-live-lease
  (true (held-to-histories?
         "holder"
         (lambda (moments)
           (every (lambda (moment)
                    (let ((before (moment-before moment)))
                      (or (member (moment-event moment) '(:claim :recover))
                          (if (and (live-at? before (moment-now moment))
                                   (string= (moment-presented moment) (lease-token before)))
                              (not (eq :stale-lease (moment-outcome moment)))
                              (and (eq :stale-lease (moment-outcome moment))
                                   (eq before (moment-after moment)))))))
                  moments)))))

(define-test the-recoveries-rise-by-a-free-one-and-end-at-a-live-step
  (true (held-to-histories?
         "recoveries"
         (lambda (moments)
           (every (lambda (moment)
                    (let ((before (lease-process-recoveries (moment-before moment))))
                      (= (lease-process-recoveries (moment-after moment))
                         (case (moment-outcome moment)
                           (:free (1+ before))
                           ((:completed :checkpointed :retry :terminal) 0)
                           (t before)))))
                  moments)))))

;; The backoff of the policies here, written out: 60 seconds, doubled, at most 200.
(defun wait-after (count)
  "The seconds an item waits after charged event number COUNT."
  (case count (1 60) (2 120) (t 200)))

(define-test the-next-due-time-counts-from-the-event-and-not-from-the-old-expiry
  (true (held-to-histories?
         "next due"
         (lambda (moments)
           (every (lambda (moment)
                    (let ((due (lease-next-due-ms (moment-after moment))))
                      (case (moment-outcome moment)
                        ((:retry :charged-retry)
                         (eql due (after (wait-after (spent (moment-after moment)))
                                         (moment-now moment))))
                        ((:free :released) (eql due (moment-now moment)))
                        (t t))))
                  moments)))))

(define-test no-item-is-claimed-without-bound
  ;; A claim ends in a charged event, a free recovery, a release or a completion.
  ;; Free recoveries come in runs of at most the free limit, and only a step of a
  ;; live holder, a failure or a checkpoint, begins a new run. The claims of the
  ;; item are therefore at most (free + 1) * charges + free * checkpoints.
  (true (held-to-histories?
         "bound"
         (lambda (moments)
           (or (null moments)
               (flet ((tally (&rest outcomes)
                        (count-if (lambda (moment) (member (moment-outcome moment) outcomes))
                                  moments)))
                 (let* ((policy (moment-policy (first moments)))
                        (free (lease-policy-free-recovery-limit policy))
                        (charges (max 1 (- (lease-policy-limit policy)
                                           (spent (moment-before (first moments)))))))
                   (<= (- (tally :claimed) (tally :released) (tally :completed))
                       (+ (* (1+ free) charges)
                          (* free (tally :checkpointed)))))))))))

;; What a random history seldom does: the same thing goes wrong every time.
(defun deaths-until-terminal (mode limit free)
  "How many processes an item ends that ends each one while it is leased, before it
is terminal; 100 when it is not terminal by then."
  (let ((policy (policy-of mode :limit limit :free-recovery-limit free)))
    (nlet next ((deaths 0) (lease (waiting-of mode)))
      (if (or (= deaths 100) (eq :ended (lease-state lease)))
          deaths
          (let ((leased (nth-value 1 (claim lease policy (or (lease-next-due-ms lease) *now*)
                                            '() :token (format nil "t~D" deaths)
                                            :generation (format nil "g~D" deaths)))))
            (next (1+ deaths)
                  (nth-value 1 (recover leased policy (lease-expires-at-ms leased)
                                        :generation (format nil "g~D" (1+ deaths))))))))))

(define-test work-that-ends-every-process-ends-after-the-free-limit-and-the-limit
  (both-modes (mode)
    (true (check-property (list "deaths" mode) (gen-tuple (gen-integer 1 10) (gen-integer 1 10))
                          (lambda (input)
                            (destructuring-bind (limit free) input
                              ;; a shrunk input may hold a 0, which no policy takes
                              (or (zerop limit) (zerop free)
                                  (= (+ free limit) (deaths-until-terminal mode limit free)))))))))

(define-test the-functions-change-no-argument-and-answer-the-same-twice
  (true (held-to-histories?
         "purity"
         (lambda (moments)
           (every (lambda (moment)
                    (let* ((before (moment-before moment)) (then (fields before))
                           (first (moment-after moment)))
                      (multiple-value-bind (outcome second)
                          (happen (moment-event moment) before (moment-policy moment)
                                  (moment-presented moment) (moment-now moment)
                                  (moment-generation moment)
                                  (or (lease-token first) "unused"))
                        (and (eq outcome (moment-outcome moment))
                             (equal (fields first) (fields second))
                             (equal then (fields before))))))
                  moments)))))

;;; Isolation

(defun gen-lease (mode)
  "A generator of leases, of any state, near *NOW* and under a policy that charges
MODE."
  (lambda (source)
    (let ((state (draw-choice source #(:waiting :waiting :leased :leased :ended))))
      (apply #'make-lease
             :state state :attempt 1 :process-recoveries (draw-choice source #(0 0 1 2))
             :failure-count (ecase mode (:attempt nil) (:failures (draw-below source 3)))
             (ecase state
               (:waiting (list :next-due-ms (draw-choice source (list nil (1- *now*) *now*
                                                                   (1+ *now*)))))
               (:leased (list :token "theirs" :generation (draw-choice source #("g1" "g2"))
                              :expires-at-ms (+ *now* (draw-between source -1 1))))
               (:ended '()))))))

(defun gen-claim ()
  "A generator of a claim: the recoveries of the item, and the other leases, whose
tables may charge the other mode."
  (gen-tuple (gen-choice '(0 1 2))
             (lambda (source)
               (call-times (draw-between source 0 4)
                           (lambda (source)
                             (funcall (gen-lease (if (draw-boolean source) :attempt :failures))
                                      source))
                           source))))

(defun held-here? (lease)
  "True when LEASE is live at *NOW* and of the generation \"g1\", read from the slots."
  (and (live-at? lease *now*) (string= "g1" (lease-generation lease))))

(defun waits-due? (lease)
  "True when LEASE waits and is due at *NOW*, read from the slots."
  (and (eq :waiting (lease-state lease))
       (or (null (lease-next-due-ms lease)) (<= (lease-next-due-ms lease) *now*))))

(define-test the-claims-reach-every-case-of-the-isolation-rule
  (let ((seen '()))
    (check-property
     "isolation coverage" (gen-claim)
     (lambda (input)
       (destructuring-bind (recoveries others) input
         (flet ((mark (thing true?) (when true? (pushnew thing seen)))
                (suspects (test)
                  (some (lambda (other)
                          (and (plusp (lease-process-recoveries other)) (funcall test other)))
                        others)))
           (mark :suspect-item (plusp recoveries))
           (mark :ordinary-item (zerop recoveries))
           (mark :nothing-else (null others))
           (mark :ordinary-held (some (lambda (other)
                                        (and (held-here? other)
                                             (zerop (lease-process-recoveries other))))
                                      others))
           (mark :suspect-held (suspects #'held-here?))
           (mark :suspect-due (suspects #'waits-due?))
           (mark :suspect-expired
                 (suspects (lambda (other) (and (eq :leased (lease-state other))
                                                (not (live-at? other *now*))))))
           (mark :suspect-of-another-generation
                 (suspects (lambda (other) (and (live-at? other *now*) (not (held-here? other))))))
           (mark :other-attempt-table (find nil others :key #'lease-failure-count))
           (mark :other-failures-table (find-if #'lease-failure-count others))))
       t)
     :cases 1000 :seed 1)
    (is equal '()
        (set-difference '(:suspect-item :ordinary-item :nothing-else :ordinary-held :suspect-held
                          :suspect-due :suspect-expired :suspect-of-another-generation
                          :other-attempt-table :other-failures-table)
                        seen))))

(define-test a-claim-keeps-suspect-work-alone
  (both-modes (mode)
    (true (check-property
           (list "isolation" mode) (gen-claim)
           (lambda (input)
             (destructuring-bind (recoveries others) input
               (let* ((held (remove-if-not #'held-here? others))
                      (suspect (remove 0 (append held (remove-if-not #'waits-due? others))
                                       :key #'lease-process-recoveries))
                      (free? (if (plusp recoveries) (null held) (null suspect))))
                 (eq (if free? :claimed :isolated)
                     (claim (waiting-of mode :process-recoveries recoveries) (policy-of mode)
                            *now* others :token "new" :generation "g1")))))
           :cases 1000))))

;;; The mode mismatch

(define-test every-function-with-a-policy-signals-a-mismatch-and-no-other-condition
  (both-modes (mode)
    (true (check-property
           (list "mismatch" mode)
           (gen-tuple (gen-lease (ecase mode (:attempt :failures) (:failures :attempt)))
                      (gen-choice '(:claim :checkpoint :renew :fail :recover :release)))
           (lambda (input)
             (destructuring-bind (lease event) input
               (typep (signalled #'happen event lease (policy-of mode) "theirs" *now* "g1" "new")
                      'lease-mode-mismatch)))
           :cases 300))))
