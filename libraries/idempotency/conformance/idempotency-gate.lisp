(in-package #:konbini.lib.idempotency.conformance)

;;;; The group IDEMPOTENCY-GATE (ADR 0018, the Groups table; ADR 0003,
;;;; "Idempotency and retries"). Each case takes every keyed operation of the
;;;; service, on a new database for each.

;;; The adapter

(defun %operations-case (adapter)
  "The findings of a manifest that is none, of a service with no keyed operation, and of
each operation that is declared and not stated, or stated and not declared, or stated to
have no second request while its manifest declares what two can differ in."
  (check-type adapter idempotency-adapter)
  (let ((declared (%keyed-ids adapter))
        (stated (mapcar #'keyed-operation-%id (adapter-%operations adapter))))
    (append
     (cond ((notevery #'%manifest? (adapter-%manifests adapter))
            (%finding "service" :bad-manifest
                      "a manifest is not the plain list (:operations (...)) of a service"))
           ((null declared)
            (%finding "service" :no-keyed-operation
                      "no operation declares an idempotency key, so the run checks nothing"))
           (t '()))
     (mapcan (lambda (id)
               (%finding id :not-stated
                         "it declares an idempotency key, and the adapter does not state it"))
             (set-difference declared stated :test #'string=))
     (mapcan (lambda (id)
               (%finding id :not-keyed "it is stated, and no manifest declares a key for it"))
             (set-difference stated declared :test #'string=))
     (mapcan (lambda (id)
               (if (< 1 (count id stated :test #'string=))
                   (%finding id :stated-twice "the adapter states it more than once")
                   '()))
             (remove-duplicates stated :test #'string=))
     (mapcan (lambda (operation)
               (let ((id (keyed-operation-%id operation)))
                 (if (and (%without? operation :second)
                          (notevery #'%one-request?
                                    (remove id (%keyed-manifest-operations adapter)
                                            :key (lambda (declared)
                                                   (getf declared :operation-id))
                                            :test-not #'string=)))
                     (%finding id :second-not-waivable
                               "it is stated to have no second request, and its manifest ~
                                declares a body, a validator or a query name")
                     '())))
             (%tested-operations adapter)))))

(defun idempotency-waivers (adapter)
  "What the statements of ADAPTER leave out of its run: a list of (OPERATION-ID KIND ...), in
the order of the adapter's operations, KIND being :NO-OP or :SECOND, for each operation that
is without one. A service's own suite must hold this list to the one that is meant."
  (check-type adapter idempotency-adapter)
  (mapcar (lambda (operation)
            (cons (keyed-operation-%id operation) (copy-list (keyed-operation-%without operation))))
          (remove '() (%tested-operations adapter) :key #'keyed-operation-%without)))

(defun %fragment-case (adapter)
  "The findings of the service's registry against the fragment, and of a database that has
no table of records."
  (check-type adapter idempotency-adapter)
  (let ((registry (adapter-%registry adapter)))
    (append
     (mapcan (lambda (fault)
               (%finding "service" :fragment-fault "~(~A~)~@[ at ~A~]"
                         (fragment-finding-kind fault) (fragment-finding-migration fault)))
             (migration-fragment-findings registry (idempotency-fragment)))
     (if (%call-with-database registry #'%record-table?)
         '()
         (%finding "service" :no-table
                   "the service's migrations make no table idempotency_records")))))

;;; One request after another

(defun %repeat-findings (trial key request first)
  "The findings of REQUEST sent again with KEY, which got FIRST: the stated answer, no
effect, and no further record."
  (let* ((path (trial-path trial))
         (effects (%effects path))
         (records (length (%records path)))
         (again (%send trial key request)))
    (append
     (unless (%replay? trial again first)
       (%finding (%id trial) :wrong-replay
                 "a repeat came back ~A, which is not the answer that is stated"
                 (%describe again)))
     (unless (string= effects (%effects path))
       (%finding (%id trial) :repeated-effect "a repeat changed a table"))
     (unless (= records (length (%records path)))
       (%finding (%id trial) :record-count "a repeat changed the number of records")))))

(defun %repeat-trial (trial)
  (let* ((request (%build trial :first))
         (effects (%effects (trial-path trial))))
    (with-first-use (first trial "key-1" request)
      (append
       (when (string= effects (%effects (trial-path trial)))
         (%finding (%id trial) :no-effect
                   "the first request changed no table, so a repeated effect cannot be seen"))
       (%repeat-findings trial "key-1" request first)))))

(defun %no-op-trial (trial)
  (let* ((request (%build trial :no-op))
         (effects (%effects (trial-path trial))))
    (with-first-use (first trial "key-1" request)
      (append
       (unless (string= effects (%effects (trial-path trial)))
         (%finding (%id trial) :not-a-no-op
                   "the request that should change nothing changed a table"))
       (%repeat-findings trial "key-1" request first)))))

(defun %reuse-trial (trial)
  (with-first-use (first trial "key-1" (%build trial :first))
    (let* ((second (%build trial :second))
           (path (trial-path trial))
           (effects (%effects path))
           (answer (%send trial "key-1" second)))
      (append
       (unless (%same-answer? answer '(:refused "idempotency_key_reused"))
         (%finding (%id trial) :reused-key-accepted
                   "another request with a key that was used came back ~A" (%describe answer)))
       (unless (string= effects (%effects path))
         (%finding (%id trial) :repeated-effect
                   "another request with a key that was used changed a table"))))))

(defun %probing (probe)
  "A WRAP that calls PROBE with the values of the gate, as a list, after the gate has
answered and before its answer is given back. It is how the suite comes between the gate and
the operation: no code of the library or of the service has a place for it."
  (lambda (gate)
    (lambda (&rest arguments)
      (let ((values (multiple-value-list (apply gate arguments))))
        (funcall probe values)
        (values-list values)))))

(defun %gate-findings (trial kinds)
  "The findings of KINDS, the first value of each answer of the gate to one new request."
  (cond ((null kinds)
         (%finding (%id trial) :gate-not-wrapped
                   "the request did not pass the gate that the suite handed back"))
        ((not (equal '(:pass) kinds))
         (%finding (%id trial) :gate-did-not-pass "the gate did not pass a first use once"))
        (t '())))

(defun %refused-trial (trial)
  (let* ((kinds '())
         (answer (%send trial "key-1" (%build trial :refused)
                        :wrap (%probing (lambda (values) (push (first values) kinds))))))
    (cond ((not (eq :refused (first answer)))
           (%finding (%id trial) :not-refused
                     "the request that should be refused came back ~A" (%describe answer)))
          ((null kinds)
           (%finding (%id trial) :refused-before-gate
                     "the request that the operation should refuse was refused before it came ~
                      to the gate that the suite handed back"))
          ((%gate-findings trial kinds))
          ((%records (trial-path trial))
           (%finding (%id trial) :refusal-stored "a refused request stored a record"))
          (t '()))))

(defun %subjects-trial (trial)
  (destructuring-bind (one other) (trial-subjects trial)
    (with-first-use (first trial "key-1" (%build trial :first one))
      (let* ((answer (%send trial "key-1" (%build trial (%other-kind trial) other)
                            :subject other))
             (holders (mapcar #'first (%records (trial-path trial)))))
        (cond ((not (%success? answer))
               (%finding (%id trial) :key-crosses-subjects
                         "a request with a key that another subject used came back ~A"
                         (%describe answer)))
              ((or (/= 2 (length holders))
                   (set-exclusive-or holders (list one other) :test #'equal))
               (%finding (%id trial) :key-crosses-subjects
                         "two subjects used one key, and not each holds a record"))
              (t '()))))))

;;; The window

(defun %window-trial (trial)
  (let ((request (%build trial :first)))
    (with-first-use (first trial "key-1" request)
      (%set-time! trial (1- +idempotency-window-ms+))
      (let ((last (%send trial "key-1" request)))
        (if (not (%replay? trial last first))
            (%finding (%id trial) :live-record-ignored
                      "a repeat one millisecond before the end of the window came back ~A, ~
                       which is not the answer that is stated"
                      (%describe last))
            (progn
              ;; the second request, since the first may now be refused for what it made; but
              ;; the first itself where there is none, since its path is in the record's name
              (%set-time! trial +idempotency-window-ms+)
              (let* ((effects (%effects (trial-path trial)))
                     (answer (%send trial "key-1"
                                    (if (%without? (trial-operation trial) :second)
                                        request
                                        (%build trial :second))))
                     (times (mapcar #'third (remove "key-1" (%records (trial-path trial))
                                                    :key #'second :test-not #'equal))))
                (cond ((not (%success? answer))
                       (%finding (%id trial) :expired-record-used
                                 "a new request with the key of a record 24 hours old came ~
                                  back ~A"
                                 (%describe answer)))
                      ((string= effects (%effects (trial-path trial)))
                       (%finding (%id trial) :expired-record-used
                                 "a new request with the key of a record 24 hours old ~
                                  changed no table"))
                      ((not (equal (list (car (trial-clock trial))) times))
                       (%finding (%id trial) :record-count
                                 "a record 24 hours old was not replaced by the new one"))
                      (t '())))))))))

(defun %cleanup-trial (trial)
  (flet ((held? (key)
           (find key (%records (trial-path trial)) :key #'second :test #'equal)))
    (with-first-use (first trial "key-1" (%build trial :first))
      (%set-time! trial 1)
      (with-first-use (second trial "key-2" (%build trial (%other-kind trial)))
        (cond ((not (held? "key-1"))
               (%finding (%id trial) :live-record-removed
                         "a record one millisecond old was removed"))
              (t
               (%set-time! trial +idempotency-window-ms+)
               (funcall (adapter-%cleanup (trial-adapter trial)) (trial-service trial))
               (append
                (when (held? "key-1")
                  (%finding (%id trial) :expired-record-kept
                            "the cleanup left a record 24 hours old"))
                (unless (held? "key-2")
                  (%finding (%id trial) :live-record-removed
                            "the cleanup removed a record less than 24 hours old")))))))))

;;; Two at once

(defun %overtaken-trial (trial rival-kind judge)
  "The first request passes the gate; then another of RIVAL-KIND with the same key runs to
its end; then the first goes on, on the same thread. The findings are those of JUDGE for the
answer of the first and the rival's, and of an effect or a record beside the rival's."
  (let* ((request (%build trial :first))
         (rival (if (eq :first rival-kind) request (%build trial rival-kind)))
         (path (trial-path trial))
         (kinds '()) (winner nil) (findings '()) (effects ""))
    (let ((answer (%send trial "key-1" request
                         :wrap (%probing
                                (lambda (values)
                                  (push (first values) kinds)
                                  (when (equal '(:pass) kinds)
                                    (setf (values winner findings)
                                          (%first-use trial "key-1" rival)
                                          effects (%effects path))))))))
      (or (%gate-findings trial kinds)
          findings
          (append
           (funcall judge answer winner)
           (unless (string= effects (%effects path))
             (%finding (%id trial) :repeated-effect
                       "two first uses at once each changed a table"))
           (unless (= 1 (length (%records path)))
             (%finding (%id trial) :record-count "two first uses at once left ~D records"
                       (length (%records path)))))))))

(defun %race-trial (trial)
  (%overtaken-trial
   trial :first
   (lambda (answer winner)
     (unless (%as-stated? trial answer (keyed-operation-%concurrent (trial-operation trial))
                          winner)
       (%finding (%id trial) :race-not-replayed
                 "a first use that was overtaken after the gate came back ~A, which is not ~
                  the answer that is stated"
                 (%describe answer))))))

(defun %other-race-trial (trial)
  "The rival is another request, so its answer is none for the loser."
  (%overtaken-trial
   trial :second
   (lambda (answer winner)
     (let ((outcome (keyed-operation-%outcome (trial-operation trial))))
       (unless (or (%same-answer? answer '(:refused "idempotency_key_reused"))
                   (and outcome (%as-stated? trial answer outcome winner)))
         (%finding (%id trial) :race-reuse-accepted
                   "a first use that another request with its key overtook after the gate ~
                    came back ~A"
                   (%describe answer)))))))

;;; The transaction of the second look

(defun %call-watching (path function)
  "Call FUNCTION while RECHECK-REQUEST and STORE-RESPONSE! are watched, and answer what the
first store showed: :ONE-TRANSACTION, :STORED-WITHOUT-LOOK or :LOOKED-OUTSIDE-TRANSACTION; or
NIL when there was none.

After a look the watch writes a mark with the connection of the look. At the store, that
connection still sees the mark, and a connection of the suite does not, exactly when the
transaction of the look is the one that stores: a mark that was committed is seen by both,
one that went back by neither, and one of another connection's by both or by neither. The
mark is deleted before the store, in its transaction, and none is written after it. So a
request that stores leaves none behind; one that looks and does not store may leave it, in a
table of a database that serves this trial alone."
  (let ((looked? nil) (verdict nil))
    (flet ((judge (connection)
             (cond ((not looked?) :stored-without-look)
                   ((and (query-rows connection "SELECT 1 FROM conformance_mark")
                         (not (%rows path "SELECT 1 FROM conformance_mark")))
                    :one-transaction)
                   (t :looked-outside-transaction))))
      (%call-with-connection
       path :worker
       (lambda (connection) (execute! connection "CREATE TABLE conformance_mark (x INTEGER)")))
      (unwind-protect
           (progn
             (sb-int:encapsulate
              'recheck-request 'conformance
              (lambda (recheck connection &rest arguments)
                (multiple-value-prog1 (apply recheck connection arguments)
                  (unless verdict
                    (setf looked? t)
                    (execute! connection "DELETE FROM conformance_mark")
                    (execute! connection "INSERT INTO conformance_mark VALUES (1)")))))
             (sb-int:encapsulate
              'store-response! 'conformance
              (lambda (store connection &rest arguments)
                (unless verdict
                  (setf verdict (judge connection))
                  (execute! connection "DELETE FROM conformance_mark"))
                (apply store connection arguments)))
             (funcall function))
        (sb-int:unencapsulate 'recheck-request 'conformance)
        (sb-int:unencapsulate 'store-response! 'conformance)))
    verdict))

(defun %transaction-trial (trial)
  (let* ((request (%build trial :first))
         (findings '())
         (verdict (%call-watching
                   (trial-path trial)
                   (lambda ()
                     (setf findings (nth-value 1 (%first-use trial "key-1" request)))))))
    (or findings
        (ecase verdict
          (:one-transaction '())
          ((nil) (%finding (%id trial) :stored-without-look
                           "a first use stored a record by another way than STORE-RESPONSE!"))
          (:stored-without-look
           (%finding (%id trial) :stored-without-look
                     "a first use called STORE-RESPONSE! and not RECHECK-REQUEST before it"))
          (:looked-outside-transaction
           (%finding (%id trial) :looked-outside-transaction
                     "the write transaction of a first use that stored its record is not the ~
                      one that RECHECK-REQUEST looked in"))))))

;;; The group

(defparameter *idempotency-gate-documentation*
  "For each operation that the service's route manifests declare an idempotency key
for, on a new database made by the service's own migrations: a repeat gets the answer that
the adapter states for it, changes no table and stores no further record; so does the
repeat of a success that changed nothing; another request with a used key is refused with
idempotency_key_reused and changes nothing; a request that passes the gate and is refused by
the operation stores no record; a key is one subject's; a record is used one millisecond
before it is 24 hours old, and at 24 hours is ignored and replaced; the cleanup removes a
record 24 hours old and leaves a younger one; of two first uses at once one has its effect
and stores the one record, and the other gets the answer that is stated for it, or, when the
two requests differ, idempotency_key_reused or the outcome that is stated; and the
operation looks for the record inside the write transaction that stores it. The registry
holds the versions of the record fragment, all, in order, each in a migration of its own.

The adapter states what a retry gets, because it is not the first answer for every
operation. The suite trusts nothing that it can derive: it takes the keyed operations from
the manifests, the effects from every table of the schema, and the records from the
library's table. An operation that is not stated, a service with no keyed operation, a
database with no table of records, a success that stored no record, and a first request
that changed nothing are findings, so no run passes that checked nothing.

An adapter leaves an assertion out only by a statement (:WITHOUT): that an operation has no
success that changes nothing, or no second request on its path. A service's suite must state
beside its run which it leaves out, so that each is a line someone reads:

  (is equal '((\"archives.refresh\" :no-op :second)) (idempotency-waivers adapter))

The suite never sleeps, waits for no lock and starts no thread. The clock is its own. It
comes between the gate and the operation by wrapping the gate that the adapter hands over.

It knows the service's second look by two functions of the library, RECHECK-REQUEST and
STORE-RESPONSE!, which it wraps for the length of one request. After the look it writes a
mark with the service's own connection, and at the store a second connection must not see
it. A look at the record beside that one, before the write transaction, is allowed (ADR 0003;
ADR 0013). An operation that looks or stores by other means is reported.

What this group cannot prove (ADR 0018, \"Adapter contracts\"):
- that an operation which should take a key declares one;
- that the effect is in the transaction that stores the record, or that the stored response
  of an operation of several transactions is the right one to store;
- that an operation has no success without a change when the adapter states so;
- that the operation obeys what its second look found, but for the two races;
- that the gate the adapter hands over is the one the application calls, and that the
  answer is the one a client gets: the application's own tests hold those;
- that the name of a record holds the method, the path and the operation: two subjects are
  tried, and not two paths."
  "What the group states about itself and its limits (ADR 0018).")

(defun idempotency-gate ()
  "The conformance group IDEMPOTENCY-GATE: a fresh group, to be run with an adapter made by
MAKE-IDEMPOTENCY-ADAPTER."
  (make-conformance-group
   "idempotency-gate"
   *idempotency-gate-documentation*
   (list (cons "keyed operations" #'%operations-case)
         (cons "the record fragment" #'%fragment-case)
         (cons "a repeat is replayed" (%each-operation #'%repeat-trial))
         (cons "a success that changes nothing is replayed"
               (%each-operation #'%no-op-trial :no-op))
         (cons "a key used for another request is refused"
               (%each-operation #'%reuse-trial :second))
         (cons "a refused request stores nothing" (%each-operation #'%refused-trial))
         (cons "a key belongs to its subject" (%each-operation #'%subjects-trial))
         (cons "the window boundary" (%each-operation #'%window-trial))
         (cons "expired records are removed" (%each-operation #'%cleanup-trial))
         (cons "two first uses at once" (%each-operation #'%race-trial))
         (cons "a first use overtaken by another request"
               (%each-operation #'%other-race-trial :second))
         (cons "the second look is inside the write transaction"
               (%each-operation #'%transaction-trial)))))

(defun conformance-groups ()
  "The groups of this suite: a fresh list, which the conformance lint reads
with SUITE-GROUP-NAMES of konbini.lib.test-support. A group added to the
suite is added here."
  (list (idempotency-gate)))
