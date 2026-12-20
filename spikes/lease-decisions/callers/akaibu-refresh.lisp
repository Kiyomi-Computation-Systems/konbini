;;;; Akaibu's metadata refresh operation as a caller of the lease functions.
;;;; Source: .plans/characterization/akaibu-bookmark-state-model.org,
;;;; "Refresh transition table" and "Lease and retry policy". Both groups.
;;;;
;;;; The worked example for the other callers (see CALLERS.org).
;;;;
;;;; Left out: MR-01's guards, MR-10 (subject purge: the row is deleted and
;;;; the holder's later step is "discarded"), MR-11, deletion receipts, the
;;;; publication (BM rows), fetch validators and the outcome classes beyond
;;;; a string.

(in-package #:lease-decisions)

(defstruct (refresh (:copier nil))
  "A bookmark with its one active or last refresh operation. STATE is the
operation's state in the model. PROCESS-RECOVERIES is the bookmark's fact."
  (id 0 :read-only t)
  (state :pending :read-only t
   :type (member :pending :retry :leased :completed :terminal-failed :cancelled))
  (attempt 0 :read-only t)
  (token nil :read-only t)
  (expires-at nil :read-only t)
  (generation nil :read-only t)
  (next-at nil :read-only t)
  (process-recoveries 0 :read-only t)
  (outcome-class nil :read-only t))

(defmethod new-thing ((kind (eql :akaibu-refresh)) id now)
  ;; MR-01: pending at attempt 0 with next-at <= now.
  (make-refresh :id id :state :pending :next-at now))

(defmethod thing-kind ((thing refresh)) :akaibu-refresh)
(defmethod thing-id ((thing refresh)) (refresh-id thing))
(defmethod thing-charged ((thing refresh)) (refresh-attempt thing))

(defmethod lease-rows ((kind (eql :akaibu-refresh)))
  '("MR-02" "MR-03" "MR-04" "MR-05" "MR-06" "MR-07" "MR-08" "MR-09" "MR-12"))

(defmethod thing-lease ((thing refresh))
  (make-lease :charges :attempt
              :state (ecase (refresh-state thing)
                       ((:pending :retry) :waiting)
                       (:leased :leased)
                       ((:completed :terminal-failed :cancelled) :ended))
              :attempt (refresh-attempt thing)
              :token (refresh-token thing)
              :expires-at (refresh-expires-at thing)
              :generation (refresh-generation thing)
              :process-recoveries (refresh-process-recoveries thing)
              :next-due (refresh-next-at thing)))

(defmethod thing-outcome ((thing refresh))
  (ecase (refresh-state thing)
    ((:pending :retry :leased) nil)
    (:completed :succeeded)
    (:terminal-failed :failed)
    (:cancelled :dropped)))

(defun refresh-with (thing lease state &optional outcome-class)
  "THING with LEASE written back and the operation in STATE."
  (make-refresh :id (refresh-id thing) :state state
                :attempt (lease-attempt lease) :token (lease-token lease)
                :expires-at (lease-expires-at lease)
                :generation (lease-generation lease)
                :next-at (lease-next-due lease)
                :process-recoveries (lease-process-recoveries lease)
                :outcome-class (or outcome-class (refresh-outcome-class thing))))

(defmethod claim-thing ((thing refresh) policy now &key token generation others)
  (multiple-value-bind (outcome lease)
      (claim (thing-lease thing) policy now
             :token token :generation generation
             :others (remove nil (mapcar #'thing-lease others)))
    (if (eq outcome :claimed)
        (values (refresh-with thing lease :leased) :claimed "MR-02")
        (values thing outcome nil))))

(defmethod step-thing ((thing refresh) policy token now result)
  (let ((lease (thing-lease thing)))
    (if (eq (refresh-state thing) :cancelled)
        ;; MR-07 cleared the token: the holder's later completion is cancelled.
        (values thing :cancelled nil)
        (ecase result
          (:ok
           (multiple-value-bind (outcome new) (complete lease token now)
             (if (eq outcome :completed)
                 (values (refresh-with thing new :completed) :completed "MR-03")
                 (values thing outcome nil))))
          (:retryable
           (multiple-value-bind (outcome new) (fail lease policy token now)
             (ecase outcome
               (:retry (values (refresh-with thing new :retry) :retry "MR-04"))
               (:terminal (values (refresh-with thing new :terminal-failed "retries-exhausted")
                                  :terminal "MR-05"))
               (:stale-lease (values thing :stale-lease nil)))))
          (:terminal
           ;; A terminal outcome is a completion as far as the lease goes.
           (multiple-value-bind (outcome new) (complete lease token now)
             (if (eq outcome :completed)
                 (values (refresh-with thing new :terminal-failed "terminal-outcome")
                         :terminal "MR-05")
                 (values thing outcome nil))))))))

(defmethod recover-thing ((thing refresh) policy now generation)
  (multiple-value-bind (outcome new)
      (recover (thing-lease thing) policy now generation)
    (ecase outcome
      ((:not-leased :not-expired) (values thing outcome nil))
      (:free (values (refresh-with thing new :retry) :free "MR-12"))
      (:charged-retry (values (refresh-with thing new :retry) :charged-retry "MR-06"))
      (:charged-terminal (values (refresh-with thing new :terminal-failed "lease_expired")
                                 :charged-terminal "MR-08")))))

(defmethod release-thing ((thing refresh) policy token now)
  (declare (ignore policy))
  (if (eq (refresh-state thing) :cancelled)
      ;; As for a step: "stale-lease is given only when the operation row
      ;; exists and is not cancelled".
      (values thing :cancelled nil)
      (multiple-value-bind (outcome new) (release (thing-lease thing) token now)
        (if (eq outcome :released)
            (values (refresh-with thing new :retry) :released "MR-09")
            (values thing outcome nil)))))

(defun refresh-cancel (thing)
  "MR-07: the owner's transaction deletes the bookmark. Not a lease event:
no token is presented."
  (if (member (refresh-state thing) '(:pending :leased :retry))
      (values (make-refresh :id (refresh-id thing) :state :cancelled
                            :attempt (refresh-attempt thing)
                            :process-recoveries (refresh-process-recoveries thing))
              :cancelled "MR-07")
      (values thing :not-active nil)))

;;; Misfits.

(define-misfit :akaibu-refresh "MR-02" :adr-0018-text
  "ADR 0018 says 'Each function takes the lease, the policy and the current time'. No function can: the claim needs the new token and the current process generation; every holder's step needs the presented token; recovery needs the current generation. ADR 0018's own bullets name these inputs. The claim also needs the leases of every other item on the worker's tables, not only 'the leases the worker already holds': step 1 of ADR 0007's claim order ('While a suspect item is due, the worker claims no ordinary item') reads the waiting ones.")

(define-misfit :akaibu-refresh "MR-02" :decided-outside-library
  "Step 2 of ADR 0007's claim order ('the one that has been due longest, ties broken by ID') is not decided by the claim function: it admits any due suspect item when nothing is held, and the order in which items are tried is the caller's query. A lease value has no ID, so the tie-break cannot be in the library as ADR 0018 describes it.")

(define-misfit :akaibu-refresh "MR-07" :decided-outside-library
  "The owner's cancellation ends a lease without a token, so the caller clears the token itself. The holder's later step must answer 'cancelled', not 'stale-lease': the caller tests its own state before it asks the library, and ADR 0018's completion function knows only 'stale-lease'.")

;;; Row examples. Policy: the model's defaults.

(defparameter *refresh-policy*
  (make-policy :lease-seconds 120 :attempt-limit 5 :backoff-base 60
               :backoff-cap 3600 :free-recovery-limit 2))

(defun leased-refresh (&key (attempt 1) (recoveries 0) (generation 1) (now 1000))
  "A refresh claimed at NOW by GENERATION; ATTEMPT is the count after the claim."
  (claim-thing (make-refresh :id 1 :state :pending :attempt (1- attempt)
                             :next-at now :process-recoveries recoveries)
               *refresh-policy* now :token "t1" :generation generation))

(define-example :akaibu-refresh "MR-02" "claim increments the attempt and stores the lease"
  (multiple-value-bind (new outcome id)
      (claim-thing (new-thing :akaibu-refresh 1 1000) *refresh-policy* 1000
                   :token "t1" :generation 7)
    (expect (eq outcome :claimed))
    (expect (equal id "MR-02"))
    (expect (eq (refresh-state new) :leased))
    (expect (= (refresh-attempt new) 1))
    (expect (equal (refresh-token new) "t1"))
    (expect (= (refresh-expires-at new) 1120))
    (expect (eql (refresh-generation new) 7))))

(define-example :akaibu-refresh "MR-03" "success completes and resets process-recoveries"
  (multiple-value-bind (new outcome id)
      (step-thing (leased-refresh :recoveries 1) *refresh-policy* "t1" 1050 :ok)
    (expect (eq outcome :completed))
    (expect (equal id "MR-03"))
    (expect (eq (refresh-state new) :completed))
    (expect (= (refresh-process-recoveries new) 0))))

(define-example :akaibu-refresh "MR-04" "retryable failure below the limit backs off"
  (multiple-value-bind (new outcome id)
      (step-thing (leased-refresh :attempt 3 :recoveries 1) *refresh-policy* "t1" 1050 :retryable)
    (expect (eq outcome :retry))
    (expect (equal id "MR-04"))
    (expect (eq (refresh-state new) :retry))
    (expect (= (refresh-next-at new) (+ 1050 240)))
    (expect (null (refresh-token new)))
    (expect (= (refresh-attempt new) 3))
    (expect (= (refresh-process-recoveries new) 0))))

(define-example :akaibu-refresh "MR-03" "a completion with a stale or an expired token is stale-lease and writes nothing"
  (let ((leased (leased-refresh)))
    (expect (eq (nth-value 1 (step-thing leased *refresh-policy* "other" 1050 :ok)) :stale-lease))
    (expect (eq (step-thing leased *refresh-policy* "other" 1050 :ok) leased))
    (expect (eq (nth-value 1 (step-thing leased *refresh-policy* "t1" 1120 :ok)) :stale-lease))
    (expect (eq (nth-value 1 (step-thing leased *refresh-policy* "t1" 1119 :ok)) :completed))))

(define-example :akaibu-refresh "MR-04" "one attempt below the limit still retries"
  (expect (eq (nth-value 1 (step-thing (leased-refresh :attempt 4) *refresh-policy* "t1" 1050
                                       :retryable))
              :retry)))

(define-example :akaibu-refresh "MR-05" "retryable failure at the limit, and above it, is terminal and resets process-recoveries"
  (multiple-value-bind (new outcome id)
      (step-thing (leased-refresh :attempt 5 :recoveries 1) *refresh-policy* "t1" 1050 :retryable)
    (expect (eq outcome :terminal))
    (expect (equal id "MR-05"))
    (expect (eq (refresh-state new) :terminal-failed))
    (expect (= (refresh-process-recoveries new) 0))
    (expect (null (refresh-token new))))
  (expect (eq (nth-value 1 (step-thing (leased-refresh :attempt 7) *refresh-policy* "t1" 1050
                                       :retryable))
              :terminal)))

(define-example :akaibu-refresh "MR-05" "a terminal outcome is terminal at any attempt and resets process-recoveries"
  (multiple-value-bind (new outcome id)
      (step-thing (leased-refresh :attempt 1 :recoveries 1) *refresh-policy* "t1" 1050 :terminal)
    (expect (eq outcome :terminal))
    (expect (equal id "MR-05"))
    (expect (eq (refresh-state new) :terminal-failed))
    (expect (= (refresh-process-recoveries new) 0))
    (expect (null (refresh-token new)))))

(define-example :akaibu-refresh "MR-06" "charged expiry below the limit backs off, attempt and recoveries unchanged"
  (multiple-value-bind (new outcome id)
      (recover-thing (leased-refresh :attempt 2 :recoveries 2 :generation 1)
                     *refresh-policy* 1120 2)
    (expect (eq outcome :charged-retry))
    (expect (equal id "MR-06"))
    (expect (eq (refresh-state new) :retry))
    (expect (= (refresh-attempt new) 2))
    (expect (= (refresh-next-at new) (+ 1120 120)))
    (expect (= (refresh-process-recoveries new) 2))
    (expect (null (refresh-token new)))))

(define-example :akaibu-refresh "MR-07" "after the owner's cancellation the holder's step is cancelled"
  (multiple-value-bind (cancelled outcome id) (refresh-cancel (leased-refresh :recoveries 1))
    (expect (eq outcome :cancelled))
    (expect (equal id "MR-07"))
    (expect (null (refresh-token cancelled)))
    (expect (= (refresh-process-recoveries cancelled) 1))
    (expect (eq (nth-value 1 (step-thing cancelled *refresh-policy* "t1" 1050 :ok))
                :cancelled))
    (expect (eq (nth-value 1 (release-thing cancelled *refresh-policy* "t1" 1050))
                :cancelled))
    ;; Never due again: no claim and no recovery applies.
    (expect (eq (nth-value 1 (claim-thing cancelled *refresh-policy* 9999
                                          :token "t2" :generation 1))
                :not-waiting))
    (expect (eq (nth-value 1 (recover-thing cancelled *refresh-policy* 9999 1)) :not-leased)))
  (expect (eq (nth-value 1 (refresh-cancel (new-thing :akaibu-refresh 1 1000))) :cancelled)))

(define-example :akaibu-refresh "MR-08" "charged expiry at the limit is terminal with lease_expired"
  (multiple-value-bind (new outcome id)
      (recover-thing (leased-refresh :attempt 5 :recoveries 2 :generation 1)
                     *refresh-policy* 1120 1)
    (expect (eq outcome :charged-terminal))
    (expect (equal id "MR-08"))
    (expect (eq (refresh-state new) :terminal-failed))
    (expect (= (refresh-process-recoveries new) 2))
    (expect (null (refresh-token new)))
    (expect (equal (refresh-outcome-class new) "lease_expired"))))

(define-example :akaibu-refresh "MR-09" "drain release gives the attempt back and is due at once"
  (multiple-value-bind (new outcome id)
      (release-thing (leased-refresh :attempt 3 :recoveries 1) *refresh-policy* "t1" 1050)
    (expect (eq outcome :released))
    (expect (equal id "MR-09"))
    (expect (eq (refresh-state new) :retry))
    (expect (= (refresh-attempt new) 2))
    (expect (= (refresh-next-at new) 1050))
    (expect (= (refresh-process-recoveries new) 1))
    (expect (null (refresh-token new)))))

(define-example :akaibu-refresh "MR-12" "free recovery gives the attempt back and raises process-recoveries"
  (multiple-value-bind (new outcome id)
      (recover-thing (leased-refresh :attempt 5 :recoveries 1 :generation 1)
                     *refresh-policy* 1120 2)
    (expect (eq outcome :free))
    (expect (equal id "MR-12"))
    (expect (eq (refresh-state new) :retry))
    (expect (= (refresh-attempt new) 4))
    (expect (= (refresh-next-at new) 1120))
    (expect (null (refresh-token new)))
    (expect (= (refresh-process-recoveries new) 2))))
