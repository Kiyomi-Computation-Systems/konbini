(in-package #:konbini.lib.leases.conformance)

;;;; The groups LEASE-TOKEN-EXPIRY-DRAIN and LEASE-ATTEMPTS-BACKOFF (ADR 0018, the Groups
;;;; table; ADR 0007, "Process generation", "Leased work" and "Drain and leased work"). Each
;;;; case is a script of checked steps on a new database.

(defun %case (counts? script)
  "A case: for its adapter, the findings of SCRIPT, a function of a TRIAL."
  (lambda (adapter)
    (check-type adapter lease-adapter)
    (%try adapter counts? script)))

(defun %each-case (counts? list-of script)
  "A case: for its adapter, the findings of SCRIPT, a function of a TRIAL and an element, for a
new trial of each element of what LIST-OF answers for the adapter."
  (lambda (adapter)
    (check-type adapter lease-adapter)
    (mapcan (lambda (element)
              (%try adapter counts? (lambda (trial) (funcall script trial element))))
            (funcall list-of adapter))))

(defun %checkpoints (adapter)
  "The names of the checkpoints that the table of ADAPTER has."
  (remove-if (lambda (name) (%without? adapter name)) '(:checkpoint :renewing-checkpoint)))

;;; Something to test

(defun %elsewhere-script (trial item elsewhere)
  "ELSEWHERE is a trial on another database, with no item. What the service answers there is read
from there, and not remembered of ITEM of TRIAL."
  (let ((adapter (trial-adapter trial)))
    (flet ((remembered (what)
             (%stop! (%finding adapter :not-from-the-database
                               "on another database, which never held the item, ~?" what '())))
           (claim-there ()
             (%call-claim elsewhere adapter (adapter-%policy adapter)
                          (trial-connection elsewhere))))
      (setf (trial-now-ms elsewhere) (trial-now-ms trial)
            (trial-generation elsewhere) (trial-generation trial))
      (when (handler-case (funcall (adapter-%read-lease adapter) (trial-reader elsewhere)
                                   (cdr item))
              ;; to say that there is no such item is as good as NIL
              (error () nil))
        (remembered "its lease was read"))
      (when (claim-there)
        (remembered "a claim took an item"))
      (let ((other (%make! elsewhere)))
        (unless (equal (cdr other) (claim-there))
          (remembered "a claim did not take the one item that is there, as if another lease ~
                       were beside it"))))))

(defun %item-script (trial)
  (let* ((adapter (trial-adapter trial))
         (empty (%contents trial)))
    (when (and (%without? adapter :retry-in-place)
               (eq :attempt (lease-policy-charging-mode (adapter-%policy adapter))))
      ;; a new item would begin with no attempt, and the limit would never be reached
      (%stop! (%finding adapter :retry-not-waivable
                        "it is stated to be without a retry in place, and its policy charges ~
                         the attempt, which the item holds")))
    (let* ((item (%make! trial))
           (made (%contents trial)))
      (%claim! trial item)
      (when (or (string= empty made) (string= made (%contents trial)))
        (%stop! (%finding adapter :no-table
                          "the making and the claim of an item changed no table of the ~
                           service's migrations")))
      ;; suspect and leased, it isolates every other item of the worker
      (%to-expiry! trial item +late-ms+)
      (%restart! trial)
      (%recover! trial item)
      (%claim! trial item)
      (%call-with-trial adapter (trial-counts? trial) :elsewhere
                        (lambda (elsewhere) (%elsewhere-script trial item elsewhere))))))

;;; Claims

(defun %claim-script (trial)
  (let ((item (%make! trial)))
    (%claim! trial item)
    (%claim! trial nil)
    (%step! trial item :release)
    (%claim! trial item)
    (%step! trial item :release)
    ;; a charged expiry gives the item a time to wait for, unless it was at the limit
    (when (eq :charged-retry (%charge! trial item))
      (%to-due! trial item)
      (%claim! trial item)
      (%step! trial item :complete))
    (%advance! trial 86400000)
    (%claim! trial nil)))

(defun %race-script (trial)
  "A worker decides to claim the one item, and a second worker claims before the first writes."
  (let* ((adapter (trial-adapter trial))
         (item (%make! trial))
         (before (%leases trial))
         (second nil))
    (flet ((claimed (connection)
             (%call-claim trial adapter (%policy trial) connection)))
      (multiple-value-bind (answer left)
          (%race! trial 'claim
                  (lambda () (claimed (trial-connection trial)))
                  (lambda (rival left!)
                    (when (setf second (claimed rival)) (funcall left!))))
        (let ((first (if (eq :busy answer) nil answer)))
          (when (and first second)
            (%stop! (%finding adapter :two-holders
                              "two workers claimed one item, and each was told that it holds it")))
          (when left (%judge! trial "a claim that came too late" left '()))
          (%judge-claim! trial adapter (%policy trial) before (or first second))))
      ;; the one that has it goes on with its token
      (%step! trial item :complete))))

(defun %earlier-lease-script (trial)
  "A claim beside a lease that an earlier process took and that has not expired. It is no lease of
the worker, so it keeps nothing from being claimed but in a table that is :ONE-LEASE."
  (let ((adapter (trial-adapter trial)))
    (%claim! trial (%make! trial))
    (%half-lease! trial (first (trial-items trial)))
    (%restart! trial)
    (%make! trial)
    (let ((claimed (%claim-any! trial adapter)))
      (when claimed (%step! trial claimed :complete)))))

;;; Isolation

(defun %mates (adapter)
  "What the isolation is tried with: conses of an adapter, ADAPTER itself or one of those whose
tables the same worker claims from, and true for a lease of an earlier process beside the rest.
That lease fills a table with room for one, which is so tried without it too."
  (mapcan (lambda (mate)
            (append (list (cons mate t))
                    (when (and (not (eq mate adapter)) (%states? mate :one-lease))
                      (list (cons mate nil)))))
          (cons adapter (adapter-%beside adapter))))

(defun %one-at-a-time? (adapter)
  (or (%states? adapter :one-lease) (%states? adapter :one-held-lease)))

(defun %isolation-script (trial mate earlier?)
  "One suspect item of the adapter, beside ordinary items of MATE. Where MATE has one lease at a
time some of these claims must take nothing: each is judged by the leases that it found, and the
rest of the script goes by what it took."
  (let* ((home (trial-adapter trial))
         (same? (eq home mate))
         (suspect (%make! trial)))
    (flet ((take! (item)
             ;; ITEM is claimed, where it is not one of several and MATE has room
             (if (%one-at-a-time? mate)
                 (%claim-any! trial mate)
                 (%claim! trial item))))
      (%claim! trial suspect)
      (%half-lease! trial suspect)
      ;; an earlier process holds this one to the end: its lease is no lease of the worker
      (let ((earlier (when earlier?
                       (let ((item (%make! trial mate)))
                         (take! item)
                         item))))
        (%restart! trial)
        (%to-expiry! trial suspect 0)
        ;; an expired lease that is not yet recovered isolates nothing
        (let ((held (take! (%make! trial mate))))
          (%recover! trial suspect)
          ;; it is due, and waits for the worker to hold nothing
          (when held (%claim! trial nil))
          (let ((ordinary (%make! trial mate)))
            ;; the suspect item has the next turn, before the ordinary ones of any table
            (when (or held (not same?))
              (%claim! trial nil :adapter mate))
            (when held
              (%step! trial held :complete)
              (unless same? (%claim! trial nil :adapter mate)))
            (%claim! trial suspect)
            (%claim! trial nil :adapter mate)
            (%step! trial suspect :complete)
            (when (and earlier (eq :leased (lease-state (%lease trial earlier)))
                       (%states? mate :one-lease))
              ;; the lease of the earlier process has the room until it is recovered
              (%claim! trial nil :adapter mate)
              (%to-expiry! trial earlier 0)
              (%claim! trial nil :adapter mate)
              (%recover! trial earlier)
              (%claim! trial earlier)
              (%step! trial earlier :complete))
            (let ((last (take! ordinary)))
              (%step! trial last :complete))))))))

(defun %two-suspects! (trial)
  "Two suspect items of the adapter that wait. No more than one lease is live at a time, since a
worker may take no more."
  (flet ((expire! ()
           (let ((item (%claim-any! trial (trial-adapter trial))))
             (%to-expiry! trial item 0)
             (%restart! trial)
             item)))
    (cond ((%states? (trial-adapter trial) :one-lease)
           ;; a suspect item keeps every other from being claimed, but one that has ended does not
           (let ((ended (%make! trial)))
             (%suspect! trial ended)
             (%charge-to-the-limit! trial ended)
             (let ((other (%make! trial)))
               (%suspect! trial other)
               (list (%again! trial ended) other))))
          (t
           ;; both are due from one time on and are recovered at one time, so the identifier decides
           (%make! trial)
           (%make! trial)
           (let* ((one (expire!))
                  (other (expire!)))
             (%recover! trial one)
             (list one other))))))

(defun %order-script (trial)
  "Two suspect items that are due, in the one order and in the other."
  (let ((items (%two-suspects! trial)))
    (labels ((due! ()
               (dolist (item items) (%pass-to-due! trial item)))
             (first-item ()
               (car (%first-suspect (%leases trial)))))
      (due!)
      (let ((lower (first-item)))
        (%claim! trial lower)
        (%half-lease! trial lower)
        (%step! trial lower :release)
        (when (eq lower (first-item))
          ;; a release leaves it the time from which it had been due; a charge does not
          (when (eq :charged-terminal (%charge! trial lower))
            (setf items (substitute (%again! trial lower) lower items)))
          (due!))
        ;; now the other has been due longer
        (let ((higher (first-item)))
          (when (eq lower higher)
            (%stop! (%finding (trial-adapter trial) :not-arranged
                              "an item that was charged is due no later than before")))
          (%claim! trial higher)
          (%step! trial higher :complete))
        (let ((last (first (remove :ended items
                                   :key (lambda (item) (lease-state (%lease trial item)))))))
          (%claim! trial last)
          (%step! trial last :complete))))))

;;; The steps of the lease holder

(defun %stale-script (trial name)
  "The step NAME with a token that is not valid, four times; each answers STALE-LEASE and
changes nothing."
  (let ((item (%make! trial)))
    ;; a failure count above 0, where the limit has room for one
    (when (and (trial-counts? trial) (< 1 (lease-policy-limit (%policy trial))))
      (%charge! trial item)
      (%to-due! trial item))
    (%claim! trial item)
    (let ((earlier (lease-token (%lease trial item))))
      (%step! trial item :release)
      (%claim! trial item)
      (let ((current (lease-token (%lease trial item))))
        (flet ((present (token saying)
                 (%step! trial item name :token token :saying saying)))
          (present earlier " with the token of an earlier lease")
          (present (make-string 32 :initial-element #\0) " with a token of no lease")
          (%to-expiry! trial item 0)
          (present current " at the instant of the expiry")
          (%recover! trial item)
          (present current " with a token that recovery cleared"))))))

(defun %leased-suspect! (trial)
  "A suspect item that is leased."
  (let ((item (%make! trial)))
    (%suspect! trial item)
    (%claim! trial item)
    item))

(defun %completion-script (trial)
  (let ((item (%leased-suspect! trial)))
    ;; the last instant at which the token is valid
    (%to-expiry! trial item -1)
    (%step! trial item :complete)
    (%claim! trial nil)))

(defun %checkpoint-script (trial name)
  (let ((item (%leased-suspect! trial)))
    (%half-lease! trial item)
    (%step! trial item name)
    ;; the lease lives to its expiry, renewed or not
    (%to-expiry! trial item -1)
    (%step! trial item :complete)))

(defun %release-script (trial)
  (let ((item (%leased-suspect! trial)))
    (%half-lease! trial item)
    (%step! trial item :release)
    (%claim! trial item)
    (%step! trial item :complete)))

;;; Expiry and the process recoveries

(defun %own-expiry-script (trial)
  "An expiry in the process that took the lease."
  (let ((item (%make! trial)))
    (%claim! trial item)
    (%to-expiry! trial item -1)
    (%recover! trial item)
    (%to-expiry! trial item 0)
    (%recover! trial item)))

(defun %earlier-expiry-script (trial)
  "Expiries of leases that an earlier process took: free up to the limit, and then charged."
  (let ((item (%make! trial)))
    (dotimes (count (lease-policy-free-recovery-limit (%policy trial)))
      (%suspect! trial item))
    (%suspect! trial item)))

(defun %charge-to-the-limit! (trial item)
  "Charge ITEM, which is due, with expiries of this process until it has ended."
  (dotimes (count (lease-policy-limit (%policy trial))
                  (%stop! (%finding (car item) :limit-not-reached
                                    "as many charged expiries as the limit did not end an item")))
    (when (eq :charged-terminal (%charge! trial item))
      (return))
    (%to-due! trial item)))

(defun %replaced-script (trial)
  "An item ends at its limit with a process recovery, which a charged expiry leaves; the next item
for the same thing has it too."
  (let ((item (%make! trial)))
    (%suspect! trial item)
    (%charge-to-the-limit! trial item)
    (let ((next (%again! trial item)))
      (%to-due! trial next)
      (%claim! trial next)
      (%step! trial next :complete))))

;;; A recovery and another recovery, or a step of the holder, at once

(defun %recover-and-claim! (trial item rival left!)
  "Let RIVAL recover ITEM, whose lease has expired, and claim it once it is due, if it waits: what
comes later meets the lease of another."
  (%recover! trial item :connection rival)
  (funcall left!)
  (when (eq :waiting (lease-state (%lease trial item)))
    (%pass-to-due! trial item)
    (%claim! trial item :connection rival)
    (funcall left!)))

(defun %go-on! (trial item)
  "Let the holder of ITEM, if there is one, complete it."
  (when (eq :leased (lease-state (%lease trial item)))
    (%step! trial item :complete)))

(defun %recoveries-script (trial process)
  "Two runners recover one expired lease, which this PROCESS, :THIS, or an :EARLIER one took: one
of them has decided when the other recovers it."
  (let* ((item (%make! trial))
         (policy (%policy trial)))
    (%claim! trial item)
    (%to-expiry! trial item 0)
    (ecase process
      (:this)
      (:earlier (%restart! trial)))
    (let ((before (%leases trial)))
      (multiple-value-bind (outcome wanted) (%recovered trial item policy before)
        (multiple-value-bind (answer left)
            (%race! trial 'recover
                    (lambda ()
                      (%call-recover trial (car item) policy (trial-connection trial)))
                    (lambda (rival left!) (%recover-and-claim! trial item rival left!)))
          (declare (ignore answer))
          (if left
              (%judge! trial "a recovery that came too late" left '())
              (%judge! trial (%recovery-words outcome) before wanted)))))
    (%go-on! trial item)))

(defun %late-step-script (trial name)
  "The holder makes the step NAME at the last instant of its lease, and has decided when a recovery
comes, at the instant of the expiry."
  (let* ((item (%leased-suspect! trial))
         (policy (%policy trial))
         (token (lease-token (%lease trial item))))
    (%to-expiry! trial item -1)
    (let ((before (%leases trial))
          (event (%step-words name)))
      (multiple-value-bind (outcome after)
          (%decide name (%lease trial item) policy token (trial-now-ms trial))
        (multiple-value-bind (answer left)
            (%race! trial (ecase name
                            (:complete 'complete)
                            ((:checkpoint :renewing-checkpoint) 'checkpoint)
                            (:fail 'fail)
                            (:release 'release))
                    (lambda ()
                      (%call-step trial item name policy token (trial-connection trial)))
                    (lambda (rival left!)
                      (%advance! trial 1)
                      (%recover-and-claim! trial item rival left!)))
          (cond (left
                 (%judge! trial (concatenate 'string event " that came after the recovery") left
                          '())
                 (unless (eq :busy answer)
                   (%judge-outcome! item (concatenate 'string event " that came after the recovery")
                                    :stale-lease answer)))
                (t
                 (%judge-outcome! item event outcome answer)
                 (%judge! trial event before
                          (list (cons item (%wanted trial item outcome after)))
                          :uncounted? (%uncounted? name)))))))
    (%go-on! trial item)))

(defun %late-recovery-script (trial name)
  "A recovery at the instant of the expiry has decided when the holder makes the step NAME, for
which it read the time a millisecond before."
  (let* ((item (%leased-suspect! trial))
         (policy (%policy trial)))
    (%to-expiry! trial item 0)
    (let ((before (%leases trial)))
      (multiple-value-bind (outcome wanted) (%recovered trial item policy before)
        (multiple-value-bind (answer left)
            (%race! trial 'recover
                    (lambda ()
                      (%call-recover trial (car item) policy (trial-connection trial)))
                    (lambda (rival left!)
                      (%advance! trial -1)
                      (unwind-protect
                           (progn
                             (%step! trial item name :connection rival)
                             (funcall left!))
                        (%advance! trial 1))))
          (declare (ignore answer))
          (if left
              (%judge! trial (format nil "a recovery that came after ~A" (%step-words name)) left
                       '())
              (%judge! trial (%recovery-words outcome) before wanted)))))))

(defun %late-script (trial late)
  "LATE is a list (SCRIPT NAME)."
  (destructuring-bind (script name) late
    (funcall script trial name)))

;;; The charged count and the backoff

(defun %next-turn! (trial item &key (policy (adapter-%policy (car item))))
  "The item that waits after a retryable failure of ITEM, when it is due."
  (let ((next (if (%without? (car item) :retry-in-place)
                  (%again! trial item :counted? t)
                  item)))
    (%to-due! trial next :policy policy)
    next))

(defun %fail! (trial item policy)
  "Lease ITEM, which is due, and let it fail when half of the lease has passed. The outcome."
  (%claim! trial item :policy policy)
  (%half-lease! trial item)
  (%step! trial item :fail :policy policy))

(defun %failures-script (trial)
  "As many failures as the limit: each but the last is retried, and the last ends the item."
  (let ((item (%make! trial))
        (limit (lease-policy-limit (%policy trial))))
    (%suspect! trial item)
    (dotimes (count limit)
      (let ((last? (= (1+ count) limit))
            (outcome (%fail! trial item (%policy trial))))
        (unless (eq last? (eq :terminal outcome))
          (%stop! (%finding (car item) :limit-not-reached
                            "failure ~D of ~D in a row was ~(~A~)" (1+ count) limit outcome)))
        (unless last? (setf item (%next-turn! trial item)))))
    (%claim! trial nil)))

(defun %with-limit (policy limit)
  "A policy like POLICY but for its LIMIT."
  (make-lease-policy
   :limit limit
   :lease-seconds (lease-policy-lease-seconds policy)
   :charging-mode (lease-policy-charging-mode policy)
   :backoff-base-seconds (lease-policy-backoff-base-seconds policy)
   :backoff-cap-seconds (lease-policy-backoff-cap-seconds policy)
   :free-recovery-limit (lease-policy-free-recovery-limit policy)))

(defun %charges-to-the-cap (policy)
  "The number of the first charged event whose backoff is the cap of POLICY."
  (let ((times (ceiling (lease-policy-backoff-cap-seconds policy)
                        (lease-policy-backoff-base-seconds policy))))
    (1+ (integer-length (1- times)))))

(defun %lowered-script (trial event)
  "The limit is lowered below the count that an item has, and then comes EVENT, :FAILURE or
:EXPIRY. Under the higher limit the backoff reaches its cap."
  (let* ((policy (%policy trial))
         (limit (lease-policy-limit policy))
         (higher (+ 2 (max limit (%charges-to-the-cap policy))))
         (item (%make! trial)))
    (dotimes (count (1- higher))
      (%fail! trial item (%with-limit policy higher))
      (setf item (%next-turn! trial item :policy (%with-limit policy higher))))
    (%claim! trial item)
    (let ((lease (%lease trial item)))
      (unless (< limit (ecase (lease-policy-charging-mode policy)
                         (:attempt (lease-attempt lease))
                         (:failures (1+ (lease-failure-count lease)))))
        (%stop! (%finding (car item) :limit-not-reached
                          "~D failures in a row did not bring the count above the limit ~D"
                          (1- higher) limit))))
    (ecase event
      (:failure
       (%half-lease! trial item)
       (%step! trial item :fail))
      (:expiry
       (%to-expiry! trial item +late-ms+)
       (%recover! trial item)))))

(defun %expiries-script (trial)
  "As many charged expiries as the limit, with a release before each, and before the last a free
recovery, which looks at no limit."
  (let ((item (%make! trial))
        (limit (lease-policy-limit (%policy trial))))
    (dotimes (count limit)
      (let ((last? (= (1+ count) limit)))
        (%claim! trial item)
        (%step! trial item :release)
        (when last? (%suspect! trial item))
        (unless (eq last? (eq :charged-terminal (%charge! trial item)))
          (%stop! (%finding (car item) :limit-not-reached
                            "charged expiry ~D of ~D in a row did not come out as the count says"
                            (1+ count) limit)))
        (unless last? (%to-due! trial item))))))

;;; The groups

(defparameter *limits-documentation*
  "

Every event is judged by the decision that konbini.lib.leases gives for the leases read before
it. After it the lease of every item of the case is read again, on a connection of the suite's
own, and compared; an item that the event does not concern is as it was. The attempt is compared
under a policy that charges it, and not under one that charges failures. A case ends at its first
finding. An adapter that makes no item, one whose items change no table of the migrations, one
that answers for an item on another database that never held it, and a count that never comes to
the limit are findings, so no run passes that checked nothing.

An adapter leaves something out (:WITHOUT), or does something in another way (:STATING), only by
a statement. A service's suite must state beside its run which it makes, so that each is a line
someone reads:

  (is equal '(:checkpoint :renewing-checkpoint) (lease-waivers adapter))

The suite holds a table to each statement but two: it believes that a table has no checkpoint, or
no renewing one, for the record lets it have none and nothing stored shows it. A checkpoint that
is there and is stated not to be is not tried at all, whatever token it takes and whatever it
writes.

Where two act at once, one of them has decided and not yet written when the other acts, on a
connection of its own: two claims; two recoveries of one lease; a recovery and a step of the
holder at the instant of the expiry, each before the other. A renewal keeps the token, so a
recovery that decides before its transaction must look at the expiry too when it writes. One of
them wins, the lease is the winner's whole, and the winner goes on with it. For that the
service must call the function of the library by its name, which the suite wraps for the length of
one call.

The suite never sleeps and starts no thread. The time and the process generation are its own.

What the two groups cannot prove (ADR 0018, \"Adapter contracts\"):
- that every code path that touches the work table goes through the functions of the adapter, or
  that the worker calls them in the order that ADR 0007 asks for: recovery before claims, and no
  claim when the gate is closed;
- that the lease is read truthfully from a column that the suite does not know. An adapter that
  keeps the leases in memory, and apart for each database, is not told from one that stores them;
- that the library decides rightly: the storage is judged by the library's own decision, so a
  fault of it is not seen here. The library's own tests hold it;
- what else a transition writes, or which count a charged event goes to;
- that a table has no checkpoint when the adapter states so;
- that the worker claims from no table that is not among BESIDE. One that is left out hides that
  the isolation rule is not kept over it;
- that a token cannot be guessed: only that no two claims give one;
- that a service whose claim, step or recovery looks and writes in one transaction looks at the
  token too: the transaction keeps the rival out, so the condition of the write is not tried.
  Which guard refuses a token is not seen either: a service with a second check of its own beside
  the library's needs a test of its own for it;
- what happens when a rival comes after the first of several writes, or before the service reads,
  or when two steps of one holder come at once;
- that a late recovery or step that would write just what is there already is kept from writing;
- that ties between suspect items are broken by the identifier, and not by the order in which
  the items were made, where the two orders are one."
  "What both groups state about themselves and their limits (ADR 0018).")

(defun lease-token-expiry-drain ()
  "The conformance group LEASE-TOKEN-EXPIRY-DRAIN: a fresh group, to be run with an adapter made
by MAKE-LEASE-ADAPTER, once for each work table."
  (make-conformance-group
   "lease-token-expiry-drain"
   (concatenate 'string
                "On one work table of the service, in a new database for each case: a claim
leases one due item once, and never one that is leased, ended or not yet due; of two workers that
claim one item, one has it, and the other changes nothing; suspect work is worked on alone, over
every table of the worker; the suspect item that has been due longest goes first, and of two the
one with the lower identifier;
a completion, a checkpoint and a drain release need the current token of a live lease; a checkpoint
renews the lease only when it is the renewing one; an expired lease is recovered from the instant
of its expiry on, free or charged; the process recoveries are kept on the thing that the work is
about, and a completion and a checkpoint reset them; a drain release costs nothing; a lease is
recovered once, and not after its holder has completed or renewed it. The failure
count is not looked at: LEASE-ATTEMPTS-BACKOFF holds it."
                *limits-documentation*)
   (list (cons "a work item to test" (%case nil #'%item-script))
         (cons "a claim"
               (%each-case nil (constantly '(%claim-script %earlier-lease-script))
                           (lambda (trial script) (funcall script trial))))
         (cons "two claims of one item" (%case nil #'%race-script))
         (cons "suspect work is worked on alone"
               (%each-case nil #'%mates
                           (lambda (trial mate)
                             (%isolation-script trial (car mate) (cdr mate)))))
         (cons "the order of two due suspect items" (%case nil #'%order-script))
         (cons "a step without a valid token"
               (%each-case nil (lambda (adapter)
                                 (append '(:complete) (%checkpoints adapter) '(:release)))
                           #'%stale-script))
         (cons "a completion" (%case nil #'%completion-script))
         (cons "a checkpoint" (%each-case nil #'%checkpoints #'%checkpoint-script))
         (cons "a drain release" (%case nil #'%release-script))
         (cons "an expiry in the same process" (%case nil #'%own-expiry-script))
         (cons "an expiry after a restart" (%case nil #'%earlier-expiry-script))
         (cons "two recoveries of one lease"
               (%each-case nil (constantly '(:this :earlier)) #'%recoveries-script))
         (cons "a step and a recovery at once"
               (%each-case nil (lambda (adapter)
                                 (append
                                  (mapcar (lambda (name) (list '%late-recovery-script name))
                                          ;; the plain checkpoint leaves a lease that expires
                                          (cons :complete (remove :checkpoint
                                                                  (%checkpoints adapter))))
                                  (mapcar (lambda (name) (list '%late-step-script name))
                                          (append '(:complete) (%checkpoints adapter)
                                                  '(:release)))))
                           #'%late-script))
         (cons "the process recoveries outlive the item" (%case nil #'%replaced-script)))))

(defun lease-attempts-backoff ()
  "The conformance group LEASE-ATTEMPTS-BACKOFF: a fresh group, to be run with an adapter made by
MAKE-LEASE-ADAPTER, once for each work table."
  (make-conformance-group
   "lease-attempts-backoff"
   (concatenate 'string
                "On one work table of the service, in a new database for each case: a retryable
failure below the limit is retried after the backoff, which grows to its cap; at the limit it ends
the item, and so it does where the stored count is above a limit that was lowered; an expiry is
charged to the attempt or to the failure count, as the policy says, and follows the same rule; a
free recovery and a drain release charge nothing, whatever the count; a step with a token that is
not valid changes no count.

Under a policy that charges failures the count is compared after a failure, a recovery, a drain
release and a stale step, and not after a claim, a completion or a checkpoint, where it is the
service's; but the loser of two claims leaves it as the winner did. The probes of Shimbun and
the reset that a resumption makes in Koseki are outside."
                *limits-documentation*)
   (list (cons "a work item to test" (%case t #'%item-script))
         (cons "failures up to the limit" (%case t #'%failures-script))
         (cons "a count above a lowered limit"
               (%each-case t (constantly '(:failure :expiry)) #'%lowered-script))
         (cons "the charge of an expiry" (%case t #'%expiries-script))
         (cons "a stale step changes no count"
               (%each-case t (lambda (adapter)
                               (append '(:fail :complete) (%checkpoints adapter) '(:release)))
                           #'%stale-script))
         (cons "two claims of one item" (%case t #'%race-script))
         (cons "two recoveries of one lease"
               (%each-case t (constantly '(:this :earlier)) #'%recoveries-script))
         (cons "a step and a recovery at once"
               (%each-case t (constantly '((%late-step-script :fail)
                                           (%late-recovery-script :fail)))
                           #'%late-script)))))

(defun conformance-groups ()
  "The groups of this suite: a fresh list, which the conformance lint reads
with SUITE-GROUP-NAMES of konbini.lib.test-support. A group added to the
suite is added here."
  (list (lease-token-expiry-drain) (lease-attempts-backoff)))
