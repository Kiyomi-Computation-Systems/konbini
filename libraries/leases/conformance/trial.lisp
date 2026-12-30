(in-package #:konbini.lib.leases.conformance)

;;;; What the cases are made of: the findings, a trial on a new database, and one checked step
;;;; for each event. A step reads the lease of every item, lets the library decide what the
;;;; event makes of each, calls the service, reads again and compares.

;;; Findings

(define-symbol-macro +finding-kinds+
    '(;; the adapter: nothing, or not enough, would be tested
      :no-item :not-due :no-table :no-lease :unknown-item :signalled :not-arranged
      :limit-not-reached :retry-not-waivable :retry-in-place :decision-not-seen
      :not-from-the-database
      ;; the service: an assertion does not hold
      :not-claimed :claimed-not-waiting :claimed-early :not-isolated :wrong-order
      :second-lease :token-used-twice :two-holders
      :wrong-outcome :wrong-state :wrong-attempt :wrong-token :wrong-expiry :wrong-generation
      :wrong-recoveries :wrong-failure-count :wrong-due))

(deftype finding-kind ()
  `(member ,@+finding-kinds+))

(defun %finding (adapter kind control &rest arguments)
  "A list of one finding: the work of ADAPTER, KIND, one of +FINDING-KINDS+, and the text that
CONTROL and ARGUMENTS format. The protocol of KONBINI.LIB.TEST-SUPPORT takes strings, so the
kind is written into one. No argument is a token, an identifier or a report of a condition."
  (check-type kind finding-kind)
  (list (format nil "~A: ~(~A~): ~?" (adapter-%work adapter) kind control arguments)))

(defun %stop! (findings)
  "End the trial that is running with FINDINGS: what came after would test nothing."
  (throw 'trial-stopped findings))

;;; The databases

(defvar *directory-name* (format nil "konbini-leases-conformance-~36R-~36R" (get-universal-time)
                                 (random (expt 36 8) (make-random-state t)))
  "What the names of the directories begin with, below the temporary directory. The suite gives
each database's directory one of two names, in turn. The lock that a migration needs is never
given back: its file stays open for the life of the process, once for each name (ADR 0005). With
a name for each database a run would leave as many descriptors open as it made databases.")

(defun %call-with-database (registry place function)
  "Call FUNCTION with the path of a new database migrated by REGISTRY, and remove it
afterwards. PLACE, :HERE or :ELSEWHERE, names its directory: two calls at a time have not the
same."
  (let ((directory (ensure-directories-exist
                    (uiop:ensure-directory-pathname
                     (merge-pathnames (format nil "~A-~A/" *directory-name*
                                              (ecase place (:here "1") (:elsewhere "2")))
                                      (uiop:temporary-directory))))))
    (unwind-protect
         (let ((path (concatenate 'string (sb-ext:native-namestring (truename directory))
                                  "service.db")))
           (migrate-database! (acquire-database-lock! path) registry
                              (constantly "2026-01-01T00:00:00Z") "conformance")
           (funcall function path))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

;;; A trial

(defconstant +start-ms+ 1767225600000
  "The time a trial starts at, in Unix milliseconds: 2026-01-01.")

(defstruct (trial (:copier nil) (:predicate nil)
                  (:constructor %make-trial (adapter counts? path connection reader)))
  "One run of a script on a database of its own. The time and the process generation are the
suite's, and it alone moves them."
  (adapter nil :read-only t)
  ;; true in the group that compares the failure count
  (counts? nil :read-only t)
  (path "" :read-only t)
  ;; the worker's, another after each restart
  (connection nil)
  ;; the suite's own: it sees only what is committed
  (reader nil :read-only t)
  (now-ms +start-ms+)
  (generation 1)
  ;; each a cons (ADAPTER . IDENTIFIER), which stands for one item by its identity
  (items '())
  ;; for each item that a claim took, the next-due time before it, which had come: conses
  ;; (ITEM . MS), the newest first
  (dues '())
  ;; every token that a claim made
  (tokens '()))

(defun %call-with-trial (adapter counts? place function)
  "Call FUNCTION with a new TRIAL of ADAPTER on a new database at PLACE."
  (%call-with-database
   (adapter-%registry adapter) place
   (lambda (path)
     (let* ((reader (open-connection! path :verifier))
            (trial (%make-trial adapter counts? path nil reader)))
       (unwind-protect
            (progn
              (setf (trial-connection trial) (open-connection! path :worker))
              (funcall function trial))
         (when (trial-connection trial) (close-connection! (trial-connection trial)))
         (close-connection! reader))))))

(defun %try (adapter counts? function)
  "The findings that calling FUNCTION with a new TRIAL of ADAPTER stops with, or none."
  (handler-case
      (catch 'trial-stopped
        (%call-with-trial adapter counts? :here function)
        '())
    (error (condition)
      (%finding adapter :signalled "a function of the adapter signalled ~A"
                (class-name (class-of condition))))))

(defun %generation (trial)
  "The process generation of TRIAL, in the form of ADR 0015: 128 bits."
  (format nil "~(~32,'0X~)" (trial-generation trial)))

(defun %policy (trial)
  (adapter-%policy (trial-adapter trial)))

(defun %advance! (trial milliseconds)
  (incf (trial-now-ms trial) milliseconds))

(defun %contents (trial)
  "Everything that the database of TRIAL holds, as a text."
  (flet ((rows (sql) (query-rows (trial-reader trial) sql)))
    (with-standard-io-syntax
      (let ((*print-readably* nil))
        (prin1-to-string
         (mapcar (lambda (row)
                   (rows (format nil "SELECT * FROM \"~A\"" (first row))))
                 (rows "SELECT name FROM sqlite_schema WHERE type = 'table'
                        AND name NOT LIKE 'sqlite_%' ORDER BY name")))))))

;;; Reading and comparing leases

(defun %lease (trial item)
  "The lease of ITEM as the service reads it, on the suite's own connection."
  (destructuring-bind (adapter . identifier) item
    (let ((lease (funcall (adapter-%read-lease adapter) (trial-reader trial) identifier)))
      (unless (typep lease 'lease)
        (%stop! (%finding adapter :no-lease "the lease of an item was read as ~A"
                          (class-name (class-of lease)))))
      lease)))

(defun %leases (trial)
  "The lease of every item of TRIAL: a list of conses (ITEM . LEASE)."
  (mapcar (lambda (item) (cons item (%lease trial item))) (trial-items trial)))

(defun %others (item leases)
  "The leases of LEASES but that of ITEM."
  (mapcar #'cdr (remove item leases :key #'car :test #'eq)))

(defun %charges? (adapter mode)
  "True when the policy of ADAPTER charges MODE."
  (eq mode (lease-policy-charging-mode (adapter-%policy adapter))))

(defun %same-due? (expected actual at-once-from)
  "True when ACTUAL is the next-due time EXPECTED; or none, which MAKE-LEASE takes for at once,
where the item is due at AT-ONCE-FROM, a time, or NIL for a time that must be the very one."
  (or (eql expected actual)
      (and (null actual) at-once-from (<= expected at-once-from))))

(defun %differences (adapter event expected actual counts? &optional at-once-from)
  "A finding for each slot in which the lease ACTUAL is not EXPECTED after EVENT. The expiry and
the generation mean something only while an item is leased, and the next-due time only while it
waits (MAKE-LEASE). The attempt is compared where the policy charges it (ADR 0018)."
  (labels ((report (kind name reader)
             (%finding adapter kind "after ~A the ~A of an item is ~A, and by the library ~A"
                       event name (funcall reader actual) (funcall reader expected)))
           (differ (kind name reader)
             (if (equal (funcall reader expected) (funcall reader actual))
                 '()
                 (report kind name reader)))
           (both? (state)
             (and (eq state (lease-state expected)) (eq state (lease-state actual)))))
    (append
     (differ :wrong-state "state" #'lease-state)
     (when (%charges? adapter :attempt) (differ :wrong-attempt "attempt" #'lease-attempt))
     (differ :wrong-recoveries "count of process recoveries" #'lease-process-recoveries)
     (when counts? (differ :wrong-failure-count "failure count" #'lease-failure-count))
     (when (both? :leased)
       (append
        (unless (equal (lease-token expected) (lease-token actual))
          (%finding adapter :wrong-token "after ~A the token of an item is another" event))
        (differ :wrong-expiry "expiry" #'lease-expires-at-ms)
        (unless (equal (lease-generation expected) (lease-generation actual))
          (%finding adapter :wrong-generation
                    "after ~A the lease of an item names another process generation" event))))
     (when (and (both? :waiting)
                (not (%same-due? (lease-next-due-ms expected) (lease-next-due-ms actual)
                                 at-once-from)))
       (report :wrong-due "next-due time" #'lease-next-due-ms)))))

(defun %at-once-from (trial adapter)
  "The time by which an item is due at once, or NIL for a table that keeps its due times."
  (if (%states? adapter :keeps-due) nil (trial-now-ms trial)))

(defun %judge! (trial event before wanted &key uncounted?)
  "Stop unless every item of BEFORE, as %LEASES gave it, has now the lease that WANTED, a list of
the same form, gives it, and the lease it had where WANTED names it not. With UNCOUNTED? the
failure count of the items of WANTED is the service's."
  (let ((findings
          (mapcan (lambda (entry)
                    (destructuring-bind (item . lease) entry
                      (let ((changed (assoc item wanted :test #'eq)))
                        (%differences (car item) event (if changed (cdr changed) lease)
                                      (%lease trial item)
                                      (and (trial-counts? trial)
                                           (not (and changed uncounted?)))
                                      ;; what the event does not concern keeps its very time
                                      (and changed (%at-once-from trial (car item)))))))
                  before)))
    (when findings (%stop! findings))))

;;; Items

(defun %identifier? (value)
  (typep value '(or integer (and string (not (string 0))))))

(defun %make! (trial &optional (adapter (trial-adapter trial)))
  "Make a work item of ADAPTER, due now, and answer it."
  (let* ((before (%leases trial))
         (identifier (funcall (adapter-%create-item adapter) (trial-connection trial)
                              (trial-now-ms trial)))
         (item (cons adapter identifier)))
    (when (or (not (%identifier? identifier))
              (member item (trial-items trial) :test #'equal))
      (%stop! (%finding adapter :no-item
                        "the adapter made no new item, so the run checks nothing")))
    (%judge! trial "the making of another item" before '())
    (push item (trial-items trial))
    (unless (due? (%lease trial item) (trial-now-ms trial))
      (%stop! (%finding adapter :not-due "a new item is not due")))
    item))

(defun %again! (trial item &key counted?)
  "Make the work of ITEM, which has ended, due once more, and answer the item that now waits. Its
process recoveries are those of ITEM; so is, with COUNTED?, its failure count."
  (let* ((adapter (car item))
         (ended (%lease trial item))
         (identifier (funcall (adapter-%again adapter) (trial-connection trial)
                              (trial-now-ms trial) (cdr item)))
         (next (if (equal identifier (cdr item)) item (cons adapter identifier))))
    (unless (%identifier? identifier)
      (%stop! (%finding adapter :no-item "the adapter made no next item for the same thing")))
    ;; what the ended row reads of the durable thing is no longer its own
    (setf (trial-items trial) (cons next (remove item (trial-items trial) :test #'eq)))
    (let ((lease (%lease trial next)))
      (unless (eq :waiting (lease-state lease))
        (%stop! (%finding adapter :not-due "the next item for the same thing does not wait")))
      (unless (= (lease-process-recoveries ended) (lease-process-recoveries lease))
        (%stop! (%finding adapter :wrong-recoveries
                          "the next item for the same thing has ~D process recoveries, and the ~
                           one before it ended with ~D"
                          (lease-process-recoveries lease) (lease-process-recoveries ended))))
      (unless (or (not counted?)
                  (eql (lease-failure-count ended) (lease-failure-count lease)))
        (%stop! (%finding adapter :wrong-failure-count
                          "the next item for the same thing has the failure count ~A, and the ~
                           one before it ended with ~A"
                          (lease-failure-count lease) (lease-failure-count ended)))))
    next))

;;; A claim

(defun %precedes? (left right)
  "True when the suspect item of LEFT, a cons (ITEM . LEASE), is tried before that of RIGHT: it
has been due longer, or as long and has the lower identifier (ADR 0007)."
  (flet ((due (entry) (or (lease-next-due-ms (cdr entry)) 0))
         (identifier (entry) (cdr (car entry))))
    (cond ((/= (due left) (due right)) (< (due left) (due right)))
          ((and (integerp (identifier left)) (integerp (identifier right)))
           (< (identifier left) (identifier right)))
          (t (and (string< (princ-to-string (identifier left))
                           (princ-to-string (identifier right)))
                  t)))))

(defun %first-suspect (entries)
  "The one of ENTRIES, conses (ITEM . LEASE), that is tried first."
  (reduce (lambda (best entry) (if (%precedes? entry best) entry best)) entries))

(defun %full? (trial adapter before)
  "True when the table of ADAPTER is stated to have room for no further lease, by the leases
BEFORE: with :ONE-LEASE, while a row is leased, whoever took it and whether it has expired; with
:ONE-HELD-LEASE, while the worker holds one."
  (flet ((some-lease? (predicate)
           (some (lambda (entry) (and (eq adapter (caar entry)) (funcall predicate (cdr entry))))
                 before)))
    (cond ((%states? adapter :one-lease)
           (some-lease? (lambda (lease) (eq :leased (lease-state lease)))))
          ((%states? adapter :one-held-lease)
           (some-lease? (lambda (lease)
                          (held? lease (trial-now-ms trial) (%generation trial)))))
          (t nil))))

(defun %judge-claim! (trial adapter policy before identifier)
  "Stop unless the claim that answered IDENTIFIER, or NIL, did what the library decides for the
leases BEFORE it. Answers the item that is claimed, or NIL."
  (labels ((decide (entry token)
             (claim (cdr entry) policy (trial-now-ms trial) (%others (car entry) before)
                    :token token :generation (%generation trial)))
           (verdict (entry)
             (let ((outcome (values (decide entry "any"))))
               (if (and (eq :claimed outcome) (%full? trial adapter before))
                   :second-lease
                   outcome))))
    (let* ((entries (remove adapter before :key #'caar :test-not #'eq))
           (claimable (remove-if-not (lambda (entry) (eq :claimed (verdict entry))) entries))
           (entry (find identifier entries :key #'cdar :test #'equal)))
      (cond ((null identifier)
             (when claimable
               (%stop! (%finding adapter :not-claimed
                                 "a claim took no item, and by the library one may be claimed")))
             (%judge! trial "a claim that took nothing" before '())
             nil)
            ((null entry)
             (%stop! (%finding adapter :unknown-item
                               "a claim answered something that is no item of the suite")))
            (t
             (ecase (verdict entry)
               (:claimed)
               (:second-lease
                (%stop! (%finding adapter :second-lease
                                  "it is stated that the table has one lease at a time, and a ~
                                   claim took an item beside one that is leased")))
               (:not-waiting
                (%stop! (%finding adapter :claimed-not-waiting
                                  "a claim took an item that is ~(~A~)"
                                  (lease-state (cdr entry)))))
               (:not-due
                (%stop! (%finding adapter :claimed-early "a claim took an item before it was due")))
               (:isolated
                (%stop! (%finding adapter :not-isolated
                                  "a claim took ~:[an ordinary item, and a suspect one is due or ~
                                   leased~;a suspect item beside a lease that is held~]"
                                  (suspect? (cdr entry))))))
             (unless (or (not (suspect? (cdr entry)))
                         (eq entry (%first-suspect claimable)))
               (%stop! (%finding adapter :wrong-order
                                 "a claim took a suspect item before one that has been due ~
                                  longer, or as long and has a lower identifier")))
             (let ((token (lease-token (%lease trial (car entry)))))
               (when (member token (trial-tokens trial) :test #'equal)
                 (%stop! (%finding adapter :token-used-twice
                                   "a claim gave a token that is ~:[none~;an earlier claim's~]"
                                   token)))
               (%judge! trial "a claim" before
                        (list (cons (car entry)
                                    (nth-value 1 (decide entry (or token "none")))))
                        :uncounted? t)
               (push token (trial-tokens trial))
               (push (cons (car entry) (lease-next-due-ms (cdr entry))) (trial-dues trial)))
             (car entry))))))

(defun %call-claim (trial adapter policy connection)
  (funcall (adapter-%claim adapter) connection policy (trial-now-ms trial) (%generation trial)))

(defun %claim-any! (trial adapter &key (policy (adapter-%policy adapter))
                                    (connection (trial-connection trial)))
  "Claim an item of ADAPTER, check what the claim did, and answer the item, or NIL."
  (let ((before (%leases trial)))
    (%judge-claim! trial adapter policy before (%call-claim trial adapter policy connection))))

(defun %claim! (trial wanted &rest arguments
                &key (adapter (if wanted (car wanted) (trial-adapter trial))) policy connection)
  "Claim as %CLAIM-ANY!, and stop when it is not the item WANTED, or NIL for none: a script whose
items are not as it takes them to be would test something else."
  (declare (ignore policy connection))
  (let ((claimed (apply #'%claim-any! trial adapter :allow-other-keys t arguments)))
    (unless (eq wanted claimed)
      (%stop! (%finding adapter :not-arranged
                        "a claim took ~:[no item~;an item~], where the case needs ~:[none~;~
                         another~]"
                        claimed wanted)))
    claimed))

;;; A step of the lease holder

(defun %decide (name lease policy token now-ms)
  "What the library decides for the step NAME: the outcome and the lease after it."
  (ecase name
    (:complete (complete lease token now-ms))
    (:checkpoint (checkpoint lease policy token now-ms))
    (:renewing-checkpoint (checkpoint lease policy token now-ms :renew? t))
    (:fail (fail lease policy token now-ms))
    (:release (release lease policy token now-ms))))

(defun %step-words (name)
  (ecase name
    (:complete "a completion")
    (:checkpoint "a checkpoint")
    (:renewing-checkpoint "a renewing checkpoint")
    (:fail "a failure")
    (:release "a drain release")))

(defun %uncounted? (name)
  "True when the failure count is the service's after the step NAME (ADR 0018)."
  (and (member name '(:complete :checkpoint :renewing-checkpoint)) t))

(defun %wanted (trial item outcome after)
  "The lease that ITEM is to have where the library decided OUTCOME and AFTER, by what the adapter
states. A table that keeps its due times has, after a release or a free recovery, the one from
before the claim. In one without a :RETRY-IN-PLACE a failure ends the item: the counts are held,
and of the item only that it has ended."
  (let ((adapter (car item)))
    (cond ((and (member outcome '(:released :free)) (%states? adapter :keeps-due))
           (make-lease :state :waiting :attempt (lease-attempt after)
                       :process-recoveries (lease-process-recoveries after)
                       :failure-count (lease-failure-count after)
                       :next-due-ms (cdr (assoc item (trial-dues trial) :test #'eq))))
          ((and (eq :retry outcome) (%without? adapter :retry-in-place))
           (let ((actual (%lease trial item)))
             (unless (eq :ended (lease-state actual))
               (%stop! (%finding adapter :retry-in-place
                                 "it is stated that a failure ends the item, and a failed item ~
                                  is ~(~A~)"
                                 (lease-state actual))))
             (make-lease :state :ended :attempt (lease-attempt actual)
                         :process-recoveries (lease-process-recoveries after)
                         :failure-count (lease-failure-count after))))
          (t after))))

(defun %call-step (trial item name policy token connection)
  (funcall (getf (adapter-%steps (car item)) name) connection policy (trial-now-ms trial)
           (%generation trial) (cdr item) token))

(defun %judge-outcome! (item event outcome answer)
  "Stop unless ANSWER, a holder's, is OUTCOME."
  (unless (eq outcome answer)
    (%stop! (%finding (car item) :wrong-outcome
                      "~A answered ~:[a ~A~;~(~A~)~], and by the library it is ~(~A~)"
                      event (keywordp answer)
                      (if (keywordp answer) answer (class-name (class-of answer)))
                      outcome))))

(defun %step! (trial item name &key (policy (adapter-%policy (car item)))
                                 (connection (trial-connection trial))
                                 (token (lease-token (%lease trial item))) (saying ""))
  "Let the holder of TOKEN make the step NAME on ITEM, check what it did, and answer the outcome.
SAYING says in a finding which token it is."
  (let ((before (%leases trial))
        (event (concatenate 'string (%step-words name) saying)))
    (multiple-value-bind (outcome after)
        (%decide name (cdr (assoc item before :test #'eq)) policy token (trial-now-ms trial))
      (%judge-outcome! item event outcome (%call-step trial item name policy token connection))
      (%judge! trial event before
               (unless (eq :stale-lease outcome)
                 (list (cons item (%wanted trial item outcome after))))
               :uncounted? (%uncounted? name))
      outcome)))

;;; Recovery, time and restart

(defun %call-recover (trial adapter policy connection)
  (funcall (adapter-%recover adapter) connection policy (trial-now-ms trial)
           (%generation trial)))

(defun %recovered (trial item policy before)
  "What a recovery of the table of ITEM is to do with the leases BEFORE: the outcome of ITEM, and
the leases that change, conses (ITEM . LEASE)."
  (let ((outcome nil)
        (wanted '()))
    (dolist (entry (remove (car item) before :key #'caar :test-not #'eq))
      (multiple-value-bind (decided after)
          (recover (cdr entry) policy (trial-now-ms trial) :generation (%generation trial))
        (when (eq item (car entry)) (setf outcome decided))
        (unless (member decided '(:not-leased :not-expired))
          (push (cons (car entry) (%wanted trial (car entry) decided after)) wanted))))
    (values outcome wanted)))

(defun %recovery-words (outcome)
  (format nil "a recovery that is ~(~A~) for one item" outcome))

(defun %recover! (trial item &key (policy (adapter-%policy (car item)))
                               (connection (trial-connection trial)))
  "Recover the expired leases of the table of ITEM, check every item, and answer the outcome of
ITEM."
  (let ((before (%leases trial)))
    (multiple-value-bind (outcome wanted) (%recovered trial item policy before)
      (%call-recover trial (car item) policy connection)
      (%judge! trial (%recovery-words outcome) before wanted)
      outcome)))

(defun %restart! (trial)
  "Let the process of the service end and another begin: a new connection and a new process
generation. The next event shows whether something that the service kept in memory is lost."
  (close-connection! (shiftf (trial-connection trial) nil))
  (setf (trial-connection trial) (open-connection! (trial-path trial) :worker))
  (incf (trial-generation trial)))

(defun %to-expiry! (trial item milliseconds)
  "Make the time that many MILLISECONDS after the expiry of the lease of ITEM."
  (setf (trial-now-ms trial) (+ milliseconds (lease-expires-at-ms (%lease trial item)))))

(defun %half-lease! (trial item)
  "Let half of the time of a lease of ITEM pass."
  (%advance! trial (* 500 (lease-policy-lease-seconds (adapter-%policy (car item))))))

(defun %to-due! (trial item &key (policy (adapter-%policy (car item))))
  "Make the time the one at which ITEM, which waits, is due, and check that no claim takes it a
millisecond before."
  (let ((due (lease-next-due-ms (%lease trial item))))
    (when (and due (< (trial-now-ms trial) due))
      (setf (trial-now-ms trial) (1- due))
      (%claim! trial nil :adapter (car item) :policy policy)
      (setf (trial-now-ms trial) due))))

(defun %pass-to-due! (trial item)
  "Make the time the one at which ITEM, which waits, is due, if that is still to come."
  (setf (trial-now-ms trial)
        (max (trial-now-ms trial) (or (lease-next-due-ms (%lease trial item)) 0))))

(defconstant +late-ms+ 7000
  "How long after an expiry a recovery runs, so that the two times can be told apart.")

(defun %suspect! (trial item)
  "Let the process end while ITEM, which is due, is leased, and the next one recover it: ITEM is
due, and suspect."
  (%claim! trial item)
  (%to-expiry! trial item +late-ms+)
  (%restart! trial)
  (%recover! trial item))

(defun %charge! (trial item)
  "Let ITEM, which is due, be leased and expire in one process, and recover it. The outcome."
  (%claim! trial item)
  (%to-expiry! trial item +late-ms+)
  (%recover! trial item))

;;; Two at once

(defun %call-between (name between function)
  "Call FUNCTION, and answer what it does. When the function NAME of the library has first decided
inside it, and before that decision is given back, call BETWEEN once. It is how the suite comes
between two that act at once: no code of the library or of the service has a place for it."
  (unwind-protect
       (progn
         (sb-int:encapsulate
          name 'conformance
          (lambda (decide &rest arguments)
            (multiple-value-prog1 (apply decide arguments)
              ;; what the rival decides comes here too
              (when between (funcall (shiftf between nil))))))
         (funcall function))
    (sb-int:unencapsulate name 'conformance)))

(defun %unless-busy (function)
  "What FUNCTION answers; :BUSY when the transaction of the other kept it out."
  (handler-case (funcall function)
    (database-busy () :busy)))

(defun %race! (trial name act come-between)
  "Call ACT, which lets the service act on the connection of its worker. When the function NAME of
the library has decided there, call COME-BETWEEN with a second connection and a function LEFT!: it
acts to its end, or until it is told that the database is busy, and calls LEFT! after each thing
that it did. Then the first goes on. One thread. Answers what ACT did, or :BUSY, and the leases as
the rival left them, or NIL when it did nothing."
  ;; the one role whose wait for a lock can be made short
  (let ((rival (open-connection! (trial-path trial) :probe))
        (raced? nil)
        (left nil))
    (unwind-protect
         (progn
           (set-connection-busy-timeout! rival 1)
           (let ((answer (%call-between
                          name
                          (lambda ()
                            (setf raced? t)
                            (%unless-busy
                             (lambda ()
                               (funcall come-between rival
                                        (lambda () (setf left (%leases trial)))))))
                          (lambda () (%unless-busy act)))))
             (unless raced?
               (%stop! (%finding (trial-adapter trial) :decision-not-seen
                                 "the service did not call ~A of the library, so nothing could ~
                                  come between its decision and its write"
                                 name)))
             (values answer left)))
      (close-connection! rival))))
