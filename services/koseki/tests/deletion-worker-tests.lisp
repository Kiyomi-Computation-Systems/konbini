(in-package #:konbini.service.koseki.tests)

;;;; The deletion worker in a started service (WP35, WP37): src/deletion-worker.lisp. Its clocks, its
;;;; gate and its port are arguments of the service, and a test waits for a state (AWAIT!), never for a
;;;; time. The helpers are prefixed CARRY-.

(defun carry-heartbeats (function)
  "Call FUNCTION with a function of no arguments: how many heartbeats the deletion worker has made
since."
  (let ((heartbeats 0))
    (worker-call-encapsulated
     'konbini.lib.lifecycle:worker-heartbeat! 'carry-counted
     (lambda (next context)
       (when (string= "deletion" (konbini.lib.lifecycle:worker-context-name context))
         (incf heartbeats))
       (funcall next context))
     (lambda () (funcall function (lambda () heartbeats))))))

(define-test each-participant-is-asked-once-and-in-order
  ;; ADR 0012, "Leases, retries, and blocking": one at a time, in the order of the identifiers, and in no
  ;; transaction of Koseki's: the port writes to the same database and would find it busy.
  ;; WATCHED: the call made inside a write transaction
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection :state "deletion-pending")
      (deletion-add! connection))
    (let ((calls '()))
      (worker-call-encapsulated
       'konbini.service.koseki::%deletion-nap! 'carry-nap
       (lambda (next milliseconds) (declare (ignore next milliseconds)) (sleep 0.001))
       (lambda ()
         (carry-heartbeats
          (lambda (heartbeats)
            (with-started-service
                (service ledger
                         (service-of (slice-for path)
                                     :claims-open? (constantly t)
                                     :deletion-participants +deletion-build+
                                     :purge-participant
                                     (lambda (participant &key subject operation)
                                       (with-connection (other path)
                                         (execute! other "UPDATE accounts SET display_name = 'x'"))
                                       (push (list participant subject operation) calls)
                                       (values :purged (cons subject operation)))))
              ;; it stops at eight looks: one that asks nobody ends the wait too
              (await! "two calls or eight looks"
                      (lambda () (or (= 2 (length calls)) (<= 8 (funcall heartbeats))))))))))
      (is equal (list (list "archives" +store-subject+ +deletion-id+)
                      (list "reader" +store-subject+ +deletion-id+))
          (reverse calls)))))

(define-test the-supervisor-is-of-two-workers-and-neither-is-critical
  ;; ADR 0012 AC 48; ADR 0007 AC 47. WATCHED: the deletion worker critical; its threshold a number in the
  ;; place of the key
  (is equal '(300 "koseki.deletion.lease-seconds") (koseki-stall-thresholds-seconds "koseki"))
  (with-path (path)
    (is equal '(("maintenance" nil) ("deletion" nil))
        (mapcar (lambda (observation)
                  (list (konbini.lib.lifecycle:worker-observation-name observation)
                        (konbini.lib.lifecycle:worker-observation-critical? observation)))
                (konbini.lib.lifecycle:supervisor-observations
                 (make-koseki-supervisor (service-at path)))))))

(define-test a-deletion-worker-without-work-ends-at-a-drain-and-reports-nothing
  ;; WATCHED: the cancellation not looked at in a wait, by a nap of its own
  (with-database (path)
    (let ((drained? nil)
          (naps 0)
          (service nil)
          (failures '()))
      (setf service (service-of (slice-for path)
                                :report-worker-event (lambda (&rest event) (push event failures))))
      (worker-call-encapsulated
       'konbini.service.koseki::%deletion-nap! 'carry-drain
       (lambda (next milliseconds)
         (declare (ignore next))
         (is = 100 milliseconds)
         (when (and (= 5 (incf naps)) (not drained?))
           (setf drained? t)
           (drain-service! service))
         (sleep 0.001))
       (lambda ()
         (with-started-service (started ledger service)
           (await! "the drain" (lambda () drained?))
           (stop-in-time! started)
           (is = 5 naps))))
      (is equal '() failures))))

;;; A worker whose time, gate and port are the test's

(defstruct (carry-world (:copier nil))
  "What a test of the worker holds: the SERVICE, which is not started, and the SUPERVISOR of its deletion
worker alone, so that what the maintenance worker recovers cannot be taken for this one's; a CONNECTION
of the test's own to the database at PATH; the RECORDER of the log; the monotonic clock NOW and the wall
clock TIME; the gate, as OPEN? and GATE, a function that is called in its place; PORT, the participants;
RANDOM-OCTETS, one source for every process of the test; the CALLS of the port, the latest first; and the NAPS, LOOKS, which are heartbeats at the top of the loop or
after a call, and FAILURES of the worker so far."
  service supervisor connection path recorder
  (now 0) (time +store-now+) (open? t) (gate nil)
  (port (lambda (participant &key subject operation)
          (declare (ignore participant))
          (values :purged (cons subject operation))))
  (random-octets (make-fake-entropy 1)) (calls '()) (naps 0) (looks 0) (failures 0) (on-nap (constantly nil)))

(defun carry-service (world &key (generation "generation-1") slice)
  "A service on the database of WORLD, whose clocks, gate, port and log are the world's."
  (service-of (slice-for (carry-world-path world) :settings slice)
              :process-generation generation
              :random-octets (carry-world-random-octets world)
              :log-event (recorder-function (carry-world-recorder world))
              :clock (lambda () (carry-world-now world))
              :wall-clock (lambda () (carry-world-time world))
              :claims-open? (lambda ()
                              (if (carry-world-gate world)
                                  (funcall (carry-world-gate world))
                                  (carry-world-open? world)))
              :deletion-participants +deletion-build+
              :purge-participant
              (lambda (participant &rest arguments)
                (push participant (carry-world-calls world))
                (apply (carry-world-port world) participant arguments))))

(defun carry-start! (world &rest options)
  "Start the deletion worker of a new service of WORLD, as another process would with another
:GENERATION among OPTIONS. Nothing ticks but the test."
  (let ((service (apply #'carry-service world options)))
    (setf (carry-world-service world) service
          (carry-world-supervisor world)
          (konbini.lib.lifecycle:make-supervisor
           (list (konbini.lib.lifecycle:make-worker-declaration
                  :name "deletion" :critical? nil :stall-threshold-ms 300000
                  :function (konbini.service.koseki::%deletion-body service)))
           :clock (lambda () (carry-world-now world))
           :restart-max 5 :restart-window-seconds 3600 :cancel-wait-ms 10000
           :jitter (constantly 0)
           :on-event (lambda (event name critical?)
                       (declare (ignore name critical?))
                       (when (eq :worker-failure event) (incf (carry-world-failures world))))
           :autonomous? nil))
    (konbini.lib.lifecycle:start-supervisor! (carry-world-supervisor world) (open-context))))

(defun carry-tick! (world)
  (konbini.lib.lifecycle:supervisor-tick! (carry-world-supervisor world)))

(defun carry-drain! (world)
  (konbini.lib.lifecycle:drain-supervisor! (carry-world-supervisor world)))

(defun carry-await-end! (world)
  "Wait for the end of the worker's thread, whoever asked for it."
  (declare (ignore world))
  (await! "the end of the deletion worker" (lambda () (null (worker-threads '("deletion"))))))

(defun carry-stop! (world)
  (carry-drain! world)
  (carry-await-end! world)
  (konbini.lib.lifecycle:stop-supervisor! (carry-world-supervisor world) (open-context)))

(defun carry-await-looks! (world)
  "Wait until the worker of WORLD has looked three times more: once at least from its first step to its
last, a call between them included."
  (let ((from (carry-world-looks world)))
    (await! "three more looks" (lambda () (<= (+ from 3) (carry-world-looks world))))))

(defun carry-read (world reader)
  "The value of READER, a function of a connection: the one of WORLD, or in the worker's own thread, where a
test's hook runs, a new one, since one connection is of one thread at a time."
  (if (search "worker deletion" (sb-thread:thread-name sb-thread:*current-thread*))
      (with-connection (connection (carry-world-path world)) (funcall reader connection))
      (funcall reader (carry-world-connection world))))

(defun carry-state (world)
  (first (carry-read world #'deletion-row)))

(defun carry-await-state! (world &rest states)
  (await! (format nil "the state ~{~A~^ or ~}" states)
          (lambda () (member (carry-state world) states :test #'string=))))

(defun carry-restart! (world)
  "Let the supervisor of WORLD find the end of a generation that failed, and start the next one."
  (carry-await-end! world)
  (carry-tick! world)
  (incf (carry-world-now world) 60000)
  (carry-tick! world))

(defun carry-events (world &optional code)
  "The events of WORLD with their fields, or those of CODE, in order: (CODE LEVEL . FIELDS)."
  (mapcar (lambda (event) (list* (event-code event) (event-level event) (event-fields event)))
          (if code
              (remove code (recorded-events (carry-world-recorder world))
                      :key #'event-code :test-not #'string=)
              (recorded-events (carry-world-recorder world)))))

(defun carry-tells-nothing (world tokens)
  "Assert that no event of WORLD holds the subject, a name or one of TOKENS, and each only identifiers of
operations."
  (dolist (event (recorded-events (carry-world-recorder world)))
    (let ((line (encode-event event)))
      (dolist (secret (list* +store-subject+ "hana" tokens))
        (false (search secret line) "~A is told" (event-code event))))))

(defun carry-call (function &key before (start? t) slice (deletion? t))
  "Call FUNCTION with the CARRY-WORLD of a new database, which holds Hana's account and, with DELETION?, her
deletion, pending, and whatever BEFORE, a function of a connection, adds. The worker is started before
unless START? is NIL. Afterwards it is ended, and nothing that it logged may tell a name."
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection :state "deletion-pending")
      (when deletion? (deletion-add! connection))
      (when before (funcall before connection))
      (let ((world (make-carry-world :connection connection :path path :recorder (make-log-recorder)))
            (tokens '()))
        (worker-call-encapsulated
         'claim-deletion! 'carry-tokens
         (lambda (next &rest arguments)
           (push (getf (cddr arguments) :token) tokens)
           (apply next arguments))
         (lambda ()
           (worker-call-encapsulated
            'konbini.service.koseki::%deletion-nap! 'carry-nap
            (lambda (next milliseconds)
              (declare (ignore next milliseconds))
              (incf (carry-world-naps world))
              (funcall (carry-world-on-nap world))
              (sleep 0.001))
            (lambda ()
              (worker-call-encapsulated
               'konbini.lib.lifecycle:worker-heartbeat! 'carry-look
               (lambda (next context)
                 (incf (carry-world-looks world))
                 (funcall next context))
               (lambda ()
                 (unwind-protect
                      (progn
                        (when start? (carry-start! world :slice slice))
                        (funcall function world))
                   (when (carry-world-supervisor world)
                     (carry-stop! world)))))))))
        (carry-tells-nothing world tokens)
        (is = (length tokens) (length (remove-duplicates tokens :test #'string=)))
        (true (every (lambda (token) (= 43 (length token))) tokens))))))

(defmacro with-carry-world ((world &rest options) &body body)
  `(carry-call (lambda (,world) ,@body) ,@options))

(defun carry-statuses (world)
  "(PARTICIPANT STATUS FAILURES) of each participant of the operation."
  (mapcar (lambda (row) (subseq row 0 3))
          (carry-read world #'deletion-participant-rows)))

(defun carry-counts (world)
  "(STATE ATTEMPTS FINALIZATION-FAILURES PROCESS-RECOVERIES) of the operation."
  (subseq (carry-read world #'deletion-row) 0 4))

(defparameter *carry-confirmed* '(("archives" "acknowledged" 0) ("reader" "acknowledged" 0)))

(define-test a-look-that-finds-nothing-due-makes-no-token-and-takes-no-write-lock
  ;; The worker looks once a second for as long as the process lives. The one operation is due an hour from
  ;; now. WATCHED: the token made at every look; the transaction begun at every look
  (let ((drawn 0) (begun 0))
    (worker-call-encapsulated
     'konbini.lib.sqlite:call-with-write-transaction 'carry-begun
     (lambda (next &rest arguments)
       (when (search "worker deletion" (sb-thread:thread-name sb-thread:*current-thread*))
         (incf begun))
       (apply next arguments))
     (lambda ()
       (with-carry-world (world :start? nil
                                :before (lambda (connection)
                                          (execute! connection "UPDATE deletion_operations SET next_due_ms = ?"
                                                    (+ 3600000 +store-now+))))
         (let ((random-octets (carry-world-random-octets world)))
           (setf (carry-world-random-octets world) (lambda (count)
                                                     (incf drawn)
                                                     (funcall random-octets count)))
           (carry-start! world)
           (carry-await-looks! world)
           (is equal '(0 0) (list drawn begun))
           (is equal "pending" (carry-state world))
           ;; the counters count: once it is due, it is claimed with a token in a transaction
           (setf (carry-world-time world) (+ 3600000 +store-now+))
           (carry-await-state! world "completed")
           (true (plusp drawn))
           (true (plusp begun))))))))

(define-test a-millisecond-before-the-due-time-a-look-claims-nothing-and-takes-no-write-lock
  ;; The worker's clock stands one millisecond before the due time, and then at it.
  ;; WATCHED: due a second early
  (let ((drawn 0) (begun 0))
    (worker-call-encapsulated
     'konbini.lib.sqlite:call-with-write-transaction 'carry-begun
     (lambda (next &rest arguments)
       (when (search "worker deletion" (sb-thread:thread-name sb-thread:*current-thread*))
         (incf begun))
       (apply next arguments))
     (lambda ()
       (with-carry-world (world :start? nil
                                :before (lambda (connection)
                                          (execute! connection "UPDATE deletion_operations SET next_due_ms = ?"
                                                    (1+ +store-now+))))
         (let ((random-octets (carry-world-random-octets world)))
           (setf (carry-world-random-octets world) (lambda (count)
                                                     (incf drawn)
                                                     (funcall random-octets count)))
           (carry-start! world)
           (carry-await-looks! world)
           (is equal '(0 0) (list drawn begun))
           (is equal "pending" (carry-state world))
           (is equal '() (carry-world-calls world))
           (setf (carry-world-time world) (1+ +store-now+))
           (carry-await-state! world "completed")))))))

(define-test a-deletion-admitted-while-the-clock-ran-a-year-ahead-is-carried-out-once-it-is-set-right
  ;; MD-LIF-128: its due time is a year away. WATCHED: the bound left out of the SQL; compared with >=
  (with-carry-world (world :start? nil :deletion? nil
                           :before (lambda (connection)
                                     (let ((ahead (+ +store-now+ (* 365 86400000))))
                                       (deletion-add! connection :created-at ahead :next-due ahead))))
    (carry-start! world)
    ;; a worker that takes it has completed it long before the twelfth heartbeat
    (await! "the completion or twelve heartbeats"
            (lambda () (or (equal "completed" (carry-state world)) (<= 12 (carry-world-looks world)))))
    (is equal "completed" (carry-state world))
    (is equal *carry-confirmed* (carry-statuses world))))

;;; What each answer of the port becomes

(define-test a-deletion-is-carried-out-to-its-end
  ;; DEL-02, DEL-03, DEL-08. WATCHED: the finalization not reached; no progress reported
  (let ((progress 0))
    (worker-call-encapsulated
     'konbini.lib.lifecycle:worker-progress! 'carry-progress
     (lambda (next context) (incf progress) (funcall next context))
     (lambda ()
       (with-carry-world (world)
         (carry-await-state! world "completed")
         (carry-await-looks! world)
         (is equal '("reader" "archives") (carry-world-calls world))
         (is equal '("completed" 1 0 0) (carry-counts world))
         (is equal *carry-confirmed* (carry-statuses world))
         (is equal '() (query-rows (carry-world-connection world) "SELECT subject FROM accounts"))
         (is equal (list (list +store-subject+ +deletion-id+))
             (query-rows (carry-world-connection world) "SELECT subject, operation FROM tombstones"))
         (is equal (list (list "deletion_completed" :info (cons "operation_id" +deletion-id+)))
             (carry-events world))
         ;; the claim, two participants and the end, with no wait between them
         (is = 4 progress)
         (is = 0 (carry-world-failures world)))))))

(define-test each-answer-of-the-port-settles-its-participant
  ;; ADR 0002; ADR 0012 AC 18, 32, 44. The first participant answers; the second confirms.
  ;; WATCHED: :NOT-IN-BUILD taken for a confirmation
  (dolist (row (list (list (list :purged (cons +store-subject+ +deletion-id+)) "acknowledged")
                     ;; the receipt of an earlier operation
                     (list (list :already-purged (cons +store-subject+ +store-event-id+))
                           "acknowledged")
                     (list (list :acknowledged-no-data) "acknowledged")))
    (destructuring-bind (answer status) row
      (with-carry-world (world :start? nil)
        (let ((confirm (carry-world-port world)))
          (setf (carry-world-port world)
                (lambda (participant &rest arguments)
                  (if (string= "archives" participant)
                      (values-list answer)
                      (apply confirm participant arguments)))))
        (carry-start! world)
        (carry-await-state! world "completed")
        (is equal (list "archives" status 0) (first (carry-statuses world)))
        (is = 2 (length (carry-world-calls world))))))
  ;; one of an earlier build, before and after those of this one, is recorded and holds nobody up
  (with-carry-world (world :start? nil :deletion? nil
                           :before (lambda (connection)
                                     (deletion-add! connection
                                                    :participants '("aaa" "archives" "reader" "zzz"))))
    (setf (carry-world-port world)
          (lambda (participant &key subject operation)
            (if (member participant +deletion-build+ :test #'string=)
                (values :purged (cons subject operation))
                :not-in-build)))
    (carry-start! world)
    (carry-await-state! world "completed")
    (is equal '(("aaa" "not_in_build" 0) ("archives" "acknowledged" 0) ("reader" "acknowledged" 0)
                ("zzz" "not_in_build" 0))
        (carry-statuses world))))

(define-test a-failure-is-charged-to-its-participant-and-holds-up-those-after-it
  ;; DEL-04, DEL-10; ADR 0012 AC 19. WATCHED: the failure written and not told
  (with-carry-world (world :start? nil :slice '(("deletion.max-attempts" . 2)))
    (let ((answer '(:unavailable "database_unavailable")))
      (setf (carry-world-port world) (lambda (&rest arguments)
                                       (declare (ignore arguments))
                                       (values-list answer)))
      (carry-start! world :slice '(("deletion.max-attempts" . 2)))
      (carry-await-state! world "retry")
      (carry-await-looks! world)
      (is equal '("archives") (carry-world-calls world))
      (is equal (list "retry" 1 0 0 (+ +store-now+ 60000) "database_unavailable" nil nil)
          (deletion-row (carry-world-connection world)))
      (is equal '(("archives" "unacknowledged" 1) ("reader" "unacknowledged" 0))
          (carry-statuses world))
      (flet ((told (code level reason)
               (list code level (cons "operation_id" +deletion-id+)
                     (cons "participant" "archives") (cons "reason" reason))))
        (is equal (list (told "deletion_retry_scheduled" :warn "database_unavailable"))
            (carry-events world))
        ;; a millisecond before the pause is over nothing is claimed
        (incf (carry-world-time world) 59999)
        (carry-await-looks! world)
        (is equal '("archives") (carry-world-calls world))
        ;; what is no success of this subject's is a failure too, and the second one is the limit
        (setf answer (list :purged (cons +store-other-subject+ +deletion-id+)))
        (incf (carry-world-time world) 1)
        (carry-await-state! world "blocked")
        (incf (carry-world-time world) 100000000)
        (carry-await-looks! world)
        (is equal '("archives" "archives") (carry-world-calls world))
        (is equal '("blocked" 2 0 0) (carry-counts world))
        (is equal (told "deletion_blocked" :error "receipt_invalid")
            (second (carry-events world)))
        (is = 2 (length (carry-events world)))))))

(define-test a-participant-that-is-not-running-is-asked-again-and-not-charged
  ;; ADR 0007, "Drain and leased work". WATCHED: a failure charged; no wait between two calls
  (with-carry-world (world :start? nil)
    (let ((confirm (carry-world-port world)) (naps '()))
      (setf (carry-world-port world)
            (lambda (participant &rest arguments)
              (push (carry-world-naps world) naps)
              (if (< (length naps) 4)
                  :not-running
                  (apply confirm participant arguments))))
      (carry-start! world)
      (carry-await-state! world "completed")
      (is equal '("completed" 1 0 0) (carry-counts world))
      (is equal *carry-confirmed* (carry-statuses world))
      ;; a second of ten slices after each of the three, and none before the other participant
      (is equal '(0 10 10 10 0) (mapcar #'- (reverse naps) (cons 0 (reverse naps))))
      (is = 1 (length (carry-events world))))))

;; of a mutant that lived: no heartbeat after a call
(define-test a-call-is-followed-by-a-heartbeat-before-anything-is-written
  ;; ADR 0007, "Workers and supervision": the call may have taken long, and the write may wait for the lock.
  ;; WATCHED: the heartbeat left out
  (let ((steps '()))
    (flet ((noted (name type step function)
             (worker-call-encapsulated name type
                                       (lambda (next &rest arguments)
                                         (push step steps)
                                         (apply next arguments))
                                       function)))
      (noted 'judge-purge-answer 'carry-judged :answered
             (lambda ()
               (noted 'acknowledge-participant! 'carry-written :written
                      (lambda ()
                        (noted 'konbini.lib.lifecycle:worker-heartbeat! 'carry-beat :beat
                               (lambda ()
                                 (with-carry-world (world)
                                   (carry-await-state! world "completed")))))))))
    (let ((steps (reverse steps)))
      (is = 2 (count :answered steps))
      (is equal '(:beat :written) (subseq steps (1+ (position :answered steps))
                                          (+ 3 (position :answered steps)))))))

;; of a mutant that lived: the handle kept after a stale answer, which the next look forgets
(define-test after-a-call-that-outlasted-its-lease-the-worker-holds-nothing
  ;; ADR 0012 AC 21; decision 31. Both writes that may follow a call: the confirmation and the failure.
  ;; WATCHED: the lease still held at the next look
  (dolist (answer (list (list :purged (cons +store-subject+ +deletion-id+))
                        (list :unavailable "database_unavailable")))
    (let ((holding '()))
      (with-carry-world (world :start? nil)
        (setf (carry-world-port world)
              (lambda (&rest arguments)
                (declare (ignore arguments))
                (incf (carry-world-time world) 300000)
                (values-list answer)))
        (worker-call-encapsulated
         'konbini.service.koseki::%deletion-look! 'carry-held
         (lambda (next service policy context connection held)
           ;; whether, and not what: a token is not printed
           (when (= 1 (length (carry-world-calls world)))
             (push (and held t) holding))
           (funcall next service policy context connection held))
         (lambda ()
           (carry-start! world)
           (await! "a look after the call" (lambda () holding))
           (carry-await-looks! world)))
        (is eq nil (first (last holding)) "~A" (first answer))))))

;;; The write-ahead log after a deletion (FL-APP-26)

(alexandria:define-constant +carry-gone+ '("rencanaryq" "Ren Canaryq" "phc-canaryq") :test #'equal
  :documentation "The login name, the display name and the password verifier of the person of these tests.")

(defun carry-person! (connection)
  "Make the account of the world the person of +CARRY-GONE+, with a password, a session and a token."
  (destructuring-bind (login display phc) +carry-gone+
    (execute! connection "UPDATE accounts SET login_name = ?, display_name = ?" login display)
    (execute! connection "INSERT INTO password_credentials (subject, phc, version) VALUES (?, ?, 1)"
              +store-subject+ phc)
    (store-session! connection (store-keys) (store-credential))))

(defun carry-verifier (connection)
  "The octets of the session's verifier."
  (query-value connection "SELECT verifier FROM sessions"))

(defun carry-log (world)
  "The octets of the -wal of the world's database, none when there is no such file."
  (let ((log (concatenate 'string (carry-world-path world) "-wal")))
    (if (probe-file log)
        (octets-of log)
        (make-array 0 :element-type '(unsigned-byte 8)))))

(defun carry-in-log (world verifier)
  "What of the person stands in the log: the texts of +CARRY-GONE+ and :VERIFIER."
  (let ((octets (carry-log world)))
    (append (remove-if-not (lambda (text) (search (utf-8 text) octets)) +carry-gone+)
            (and (search (if (stringp verifier) (utf-8 verifier) verifier) octets)
                 (list :verifier)))))

(define-test after-a-deletion-the-log-holds-nothing-of-the-person
  ;; WATCHED: no truncation after the finalization; PASSIVE in the place of TRUNCATE
  (with-carry-world (world :start? nil :before #'carry-person!)
    (let ((verifier (carry-verifier (carry-world-connection world))))
      ;; or the search would show nothing
      (is = 4 (length (carry-in-log world verifier)))
      (carry-start! world)
      (carry-await-state! world "completed")
      (carry-await-looks! world)
      (is equal '() (carry-in-log world verifier))
      (is = 0 (length (carry-log world))))))

(defun carry-maintain! (world)
  "Run the maintenance worker of the world's service to the end of its first run."
  (let ((supervisor
          (konbini.lib.lifecycle:make-supervisor
           (list (konbini.lib.lifecycle:make-worker-declaration
                  :name "maintenance" :critical? nil :stall-threshold-ms 300000
                  :function (konbini.service.koseki::%maintenance-body (carry-service world))))
           :clock (lambda () (carry-world-now world))
           :restart-max 5 :restart-window-seconds 3600 :cancel-wait-ms 10000
           :jitter (constantly 0) :on-event (constantly nil) :autonomous? nil)))
    (konbini.lib.lifecycle:start-supervisor! supervisor (open-context))
    (unwind-protect
         (await! "the end of a maintenance run"
                 (lambda () (carry-events world "maintenance_completed")))
      (konbini.lib.lifecycle:drain-supervisor! supervisor)
      (await! "the end of the maintenance worker"
              (lambda () (null (worker-threads '("maintenance")))))
      (konbini.lib.lifecycle:stop-supervisor! supervisor (open-context)))))

(define-test a-reader-holds-the-log-and-the-next-maintenance-run-empties-it
  ;; The deletion completes all the same. WATCHED: a busy log taken for an error of the worker; no
  ;; truncation at the end of a maintenance run
  (with-carry-world (world :start? nil :before #'carry-person!)
    (let ((verifier (carry-verifier (carry-world-connection world))))
      (with-connection (reader (carry-world-path world))
        (with-read-transaction (reader)
          (query-value reader "SELECT count(*) FROM accounts")
          (carry-start! world)
          (carry-await-state! world "completed")
          ;; a look after the one that finalized: the truncation has given up
          (carry-await-looks! world)))
      (is = 0 (carry-world-failures world))
      (is = 4 (length (carry-in-log world verifier)))
      (carry-maintain! world)
      (is equal '() (carry-in-log world verifier))
      (is = 0 (length (carry-log world))))))

;;; Crashes

(defun carry-participant-path (world participant)
  (concatenate 'string (directory-namestring (carry-world-path world)) participant ".db"))

(defun carry-participant-registry (participant)
  "The history of a participant's database: the receipts of the library and one table of its own."
  (let ((receipts (konbini.lib.sqlite:migration-fragment-statements
                   (konbini.lib.deletion:deletion-receipt-fragment) 1))
        (items '("CREATE TABLE items (subject TEXT NOT NULL) STRICT")))
    (make-registry participant
                   (list (make-migration "0001-receipts" receipts
                                         (compute-migration-digest "0001-receipts" receipts))
                         (make-migration "0002-items" items
                                         (compute-migration-digest "0002-items" items))))))

(defun carry-real-participants! (world)
  "Give WORLD two participants with database files of their own, as the library has them, with an item of
Hana's and one of another person's in each. A function of no arguments: how many times each has deleted
Hana's rows, archives first."
  (let ((deleted (list (cons "archives" 0) (cons "reader" 0))))
    (dolist (participant +deletion-build+)
      (let ((path (carry-participant-path world participant)))
        (migrate! path (carry-participant-registry participant))
        (with-connection (connection path)
          (dolist (subject (list +store-subject+ +store-other-subject+))
            (execute! connection "INSERT INTO items (subject) VALUES (?)" subject)))))
    (setf (carry-world-port world)
          (lambda (participant &key subject operation)
            (with-connection (connection (carry-participant-path world participant))
              (with-write-transaction (connection)
                (konbini.lib.deletion:purge-subject!
                 connection
                 (lambda (connection subject)
                   (incf (cdr (assoc participant deleted :test #'string=)))
                   (execute! connection "DELETE FROM items WHERE subject = ?" subject))
                 :subject subject :operation operation)))))
    (lambda () (mapcar #'cdr deleted))))

(defun carry-participant-rows (world)
  "The subjects of the items and the receipts of each participant of WORLD."
  (mapcar (lambda (participant)
            (with-connection (connection (carry-participant-path world participant))
              (list (query-rows connection "SELECT subject FROM items")
                    (konbini.lib.deletion:deletion-receipts connection))))
          +deletion-build+))

(define-condition carry-crash (error) ()
  (:documentation "The end of a process, as a test has it: what stands in the databases is all that is
left."))

(defun carry-call-crashing (name number when function)
  "Call FUNCTION while the call NUMBER of the function NAME ends the worker, :BEFORE it or :AFTER it."
  (let ((calls 0))
    (worker-call-encapsulated
     name 'carry-crash
     (lambda (next &rest arguments)
       (let ((crash? (= number (incf calls))))
         (when (and crash? (eq :before when)) (error 'carry-crash))
         (multiple-value-prog1 (apply next arguments)
           (when crash? (error 'carry-crash)))))
     function)))

(define-test a-crash-at-any-point-of-a-step-loses-nothing-and-purges-nobody-twice
  ;; ADR 0012 AC 20; the state model, "Deletion worker and policy". The process ends at one point, and
  ;; another, of a later generation, goes on once the lease has run out. Inside a writer nothing of it is
  ;; committed; at WORKER-PROGRESS! it is. WATCHED: a confirmation written before the participant is
  ;; called; an expired lease that is not recovered
  (dolist (row '(;; before the claim's commit, and after it
                 (claim-deletion! 1 :after 0 "pending")
                 (konbini.lib.lifecycle:worker-progress! 1 :before 1 "leased")
                 ;; in the purge
                 (konbini.lib.deletion:purge-subject! 1 :before 1 "leased")
                 (konbini.lib.deletion:purge-subject! 2 :before 1 "leased")
                 ;; the purge has committed, and Koseki has not written it down
                 (judge-purge-answer 1 :before 1 "leased")
                 (acknowledge-participant! 1 :after 1 "leased")
                 (judge-purge-answer 2 :before 1 "leased")
                 (acknowledge-participant! 2 :after 1 "leased")
                 ;; Koseki has written it down, and still has the lease
                 (konbini.lib.lifecycle:worker-progress! 2 :before 1 "leased")
                 (konbini.lib.lifecycle:worker-progress! 3 :before 1 "leased")
                 (finalize-deletion! 1 :after 1 "leased")
                 (konbini.lib.lifecycle:worker-progress! 4 :before nil "completed")))
    (destructuring-bind (name number when recoveries state) row
      (with-carry-world (world :start? nil)
        (let ((deletions (carry-real-participants! world))
              (most 0))
          (carry-call-crashing name number when
                               (lambda ()
                                 (carry-start! world)
                                 (carry-await-end! world)))
          (is string= state (carry-state world) "~A" row)
          ;; the next process, before the lease is over and after
          (carry-start! world :generation "generation-2")
          (carry-await-looks! world)
          (when (string= "leased" state)
            (is string= state (carry-state world) "~A" row))
          (worker-call-encapsulated
           'konbini.service.koseki::%claim-next! 'carry-recovered
           (lambda (next &rest arguments)
             (setf most (max most (fourth (carry-counts world))))
             (apply next arguments))
           (lambda ()
             ;; not under a claim that this process has just made: it would lose its own lease
             (when (string= "leased" state) (incf (carry-world-time world) 300000))
             (carry-await-state! world "completed")))
          (when recoveries (is = recoveries most "~A" row))
          (is equal '(1 1) (funcall deletions) "~A" row)
          (is equal *carry-confirmed* (carry-statuses world) "~A" row)
          (is equal (make-list 2 :initial-element
                               (list (list (list +store-other-subject+))
                                     (list (cons +store-subject+ +deletion-id+))))
              (carry-participant-rows world))
          (is = 1 (query-value (carry-world-connection world) "SELECT count(*) FROM tombstones"))
          (is equal '(("deletion_finalized"))
              (query-rows (carry-world-connection world) "SELECT kind FROM audit_events"))
          ;; it is free: no failure is charged, and it is told once
          (is equal (if (eql 1 recoveries)
                        (list (list "deletion_recovered" :warn (cons "operation_id" +deletion-id+)
                                    (cons "outcome" "free")))
                        '())
              (carry-events world "deletion_recovered")))))))

(define-test an-error-of-the-worker-ends-its-generation-and-leaves-the-lease
  ;; ADR 0007 AC 5; ADR 0012 AC 23, 48: in the same process the expiry is charged. WATCHED: every ERROR
  ;; handled in the loop
  (let ((opened '()))
    (worker-call-encapsulated
     'konbini.lib.sqlite:open-connection! 'carry-opened
     (lambda (next path role)
       (let ((connection (funcall next path role)))
         (when (search "deletion" (sb-thread:thread-name sb-thread:*current-thread*))
           (push connection opened))
         connection))
     (lambda ()
       (with-carry-world (world :start? nil)
         (carry-call-crashing 'acknowledge-participant! 1 :before
                              (lambda ()
                                (carry-start! world)
                                (carry-await-end! world)))
         (is = 1 (length opened))
         (false (konbini.lib.sqlite:connection-open? (first opened)))
         (is equal '("leased" 1 0 0) (carry-counts world))
         (carry-restart! world)
         (is = 1 (carry-world-failures world))
         (carry-await-looks! world)
         (is equal '("leased" 1 0 0) (carry-counts world))
         (incf (carry-world-time world) 300000)
         (carry-await-state! world "retry")
         (is equal '(("archives" "unacknowledged" 1) ("reader" "unacknowledged" 0))
             (carry-statuses world))
         (is equal (list (list "deletion_recovered" :warn (cons "operation_id" +deletion-id+)
                               (cons "outcome" "charged_retry")))
             (carry-events world))
         (incf (carry-world-time world) 60000)
         (carry-await-state! world "completed"))))))

;;; The fence

(define-test a-purge-that-outlasts-its-lease-writes-nothing-and-its-receipt-is-found
  ;; ADR 0012 AC 21, 47; decision 31. The lease ends while the participant is at work, at its last
  ;; millisecond and after it. WATCHED: the time read before the call
  (dolist (row '((299999 "acknowledged" 0) (300000 "unacknowledged" 1)))
    (destructuring-bind (late status failures) row
      (with-carry-world (world :start? nil)
        (let* ((deletions (carry-real-participants! world))
               (purge (carry-world-port world))
               (seen nil))
          (setf (carry-world-port world)
                (lambda (participant &rest arguments)
                  (multiple-value-prog1 (apply purge participant arguments)
                    (cond ((null seen)
                           (setf seen t)
                           (incf (carry-world-time world) late))
                          ((eq t seen)
                           (setf seen (carry-statuses world)))))))
          (carry-start! world)
          (if (zerop failures)
              (carry-await-state! world "completed")
              (progn
                (carry-await-state! world "retry")
                (is equal (list "archives" status failures) (first (carry-statuses world)))
                (is equal '("retry" 1 0 0) (carry-counts world))
                (is equal '((1 0)) (list (funcall deletions)))
                (incf (carry-world-time world) 60000)
                (carry-await-state! world "completed")))
          (is equal (list "archives" status failures) (first seen))
          (is equal '(1 1) (funcall deletions))
          (is = (+ 2 failures) (length (carry-world-calls world))))))))

(define-test the-failure-and-the-finalization-of-a-lease-that-ended-write-nothing
  ;; AC 21 for the other two writes of the holder. The time moves as each transaction begins.
  ;; WATCHED: the time read before the transaction of a finalization
  (dolist (name '(fail-deletion! finalize-deletion!))
    (with-carry-world (world :start? nil)
      (when (eq 'fail-deletion! name)
        (setf (carry-world-port world) (constantly :nonsense)))
      (let ((outcomes '()) (moved? nil))
        (worker-call-encapsulated
         'konbini.lib.sqlite:call-with-write-transaction 'carry-late
         (lambda (next connection function)
           ;; the lease is one acknowledgement old at most
           (when (and (not moved?)
                      (not (eq connection (carry-world-connection world)))
                      (string= "leased" (carry-state world))
                      (or (eq 'fail-deletion! name)
                          (equal *carry-confirmed* (carry-statuses world))))
             (setf moved? t)
             (incf (carry-world-time world) 300000))
           (funcall next connection function))
         (lambda ()
           (worker-call-encapsulated
            name 'carry-outcome
            (lambda (next &rest arguments)
              (let ((outcome (multiple-value-list (apply next arguments))))
                (push (first outcome) outcomes)
                (values-list outcome)))
            (lambda ()
              (carry-start! world)
              (carry-await-state! world "retry")
              (is equal '(:stale-lease) outcomes)
              ;; the one event is the recovery's
              (is equal '("deletion_recovered") (mapcar #'first (carry-events world)))
              (is = 1 (query-value (carry-world-connection world)
                                   "SELECT count(*) FROM accounts"))))))))))

;;; The gate

(define-test nothing-is-claimed-or-called-once-the-gate-has-closed-at-any-question
  ;; ADR 0007, "Drain and leased work", AC 17, 18, 42; APP-09. The gate closes at its first question, its
  ;; second, and so on through a whole deletion, and the drain follows. Whatever was held is given back
  ;; uncharged. WATCHED: the gate not asked again before a call; not asked inside the claim; a drain that
  ;; charges
  (let ((ends '()))
    (dotimes (closing 9)
      (with-carry-world (world :start? nil)
        (let ((asked 0) (late '()) (confirm (carry-world-port world)))
          (setf (carry-world-gate world) (lambda () (<= (incf asked) closing))
                (carry-world-port world)
                (lambda (participant &rest arguments)
                  (when (< closing asked) (push participant late))
                  (apply confirm participant arguments)))
          (carry-start! world)
          (await! "a question that is refused" (lambda () (< closing asked)))
          (carry-await-looks! world)
          (is equal '() late)
          (let ((before (carry-state world))
                (calls (length (carry-world-calls world))))
            (carry-stop! world)
            (push (list before (carry-state world) calls) ends)
            (is = calls (length (carry-world-calls world))))
          (is equal '() (remove 0 (mapcar #'third (carry-statuses world))))
          (destructuring-bind (state attempts finalization-failures process-recoveries next-due
                               reason token completed-at)
              (deletion-row (carry-world-connection world))
            (declare (ignore completed-at))
            (is = 0 (+ finalization-failures process-recoveries))
            (is eq nil token)
            (is eq nil reason)
            (is = (if (string= "pending" state) 0 1) attempts)
            (unless (string= "completed" state) (is = +store-now+ next-due)))
          (is equal '() (carry-events world "deletion_retry_scheduled")))))
    ;; two questions for each step: at a look, and at the claim, the call or the finalization
    (is equal '(("pending" "pending" 0) ("pending" "pending" 0)
                ("leased" "retry" 0) ("leased" "retry" 0)
                ("leased" "retry" 1) ("leased" "retry" 1)
                ("leased" "retry" 2) ("leased" "retry" 2)
                ("completed" "completed" 2))
        (reverse ends))))

(define-test a-gate-that-opens-again-lets-the-held-lease-go-on
  ;; a held lease waits; it is not claimed a second time. WATCHED: the lease forgotten in the wait
  (with-carry-world (world :start? nil)
    (let ((asked 0) (open? nil))
      (setf (carry-world-gate world) (lambda () (or open? (<= (incf asked) 2))))
      (carry-start! world)
      (await! "a refusal" (lambda () (< 2 asked)))
      (carry-await-looks! world)
      (is equal '("leased" 1 0 0) (carry-counts world))
      (setf open? t)
      (carry-await-state! world "completed")
      (is equal '("completed" 1 0 0) (carry-counts world)))))

;;; A drain and a stall

(defun carry-call-counting (name function)
  "Call FUNCTION with a function of no arguments: how many times the function NAME was called since."
  (let ((calls 0))
    (worker-call-encapsulated name 'carry-count
                              (lambda (next &rest arguments)
                                (incf calls)
                                (apply next arguments))
                              (lambda () (funcall function (lambda () calls))))))

(define-test a-drain-inside-a-purge-lets-it-be-written-down-and-gives-the-lease-back
  ;; DEL-09; ADR 0012 AC 24; ADR 0007 AC 18, 20. The next process goes on at once, without a wait for the
  ;; lease. WATCHED: the release left out; a failure charged in its place
  (with-carry-world (world :start? nil)
    (let ((confirm (carry-world-port world)))
      (setf (carry-world-port world)
            (lambda (participant &rest arguments)
              (carry-drain! world)
              (apply confirm participant arguments)))
      (carry-call-counting
       'release-deletion!
       (lambda (releases)
         (carry-start! world)
         (carry-await-end! world)
         (is = 1 (funcall releases))))
      (is equal (list "retry" 1 0 0 +store-now+ nil nil nil)
          (deletion-row (carry-world-connection world)))
      (is equal '(("archives" "acknowledged" 0) ("reader" "unacknowledged" 0))
          (carry-statuses world))
      (is equal '("archives") (carry-world-calls world))
      (is = 0 (carry-world-naps world))
      (setf (carry-world-port world) confirm)
      (carry-start! world :generation "generation-2")
      (carry-await-state! world "completed")
      (is equal '("completed" 2 0 0) (carry-counts world))
      (is equal '("reader" "archives") (carry-world-calls world)))))

(define-test a-release-that-finds-the-database-busy-is-not-tried-again
  ;; "RELEASE-DELETION!, once": the drain is bounded, and the next process recovers the lease.
  ;; WATCHED: another try
  (with-carry-world (world :start? nil)
    (let ((confirm (carry-world-port world)) (tries 0))
      (setf (carry-world-port world)
            (lambda (participant &rest arguments)
              (carry-drain! world)
              (apply confirm participant arguments)))
      (worker-call-encapsulated
       'release-deletion! 'carry-busy
       (lambda (next &rest arguments)
         (declare (ignore next arguments))
         ;; a second try is let through, so that a worker that makes one ends
         (if (= 1 (incf tries)) (error 'database-busy) :stale-lease))
       (lambda ()
         (carry-start! world)
         (carry-await-end! world)))
      (is = 1 tries)
      (is equal '("leased" 1 0 0) (carry-counts world))
      (is = 0 (carry-world-failures world)))))

(define-test a-stalled-worker-leaves-its-lease-and-so-does-a-drain-after-the-stall
  ;; ADR 0007 AC 21 to 23; ADR 0012 AC 25. The worker stands in a purge past its threshold; the supervisor
  ;; cancels it, and then the service drains. WATCHED: WORKER-CANCELLED? taken for a drain
  (dolist (drain? '(nil t))
    (with-carry-world (world :start? nil)
      (let ((confirm (carry-world-port world))
            (entered (sb-thread:make-semaphore))
            (go-on (sb-thread:make-semaphore)))
        (setf (carry-world-port world)
              (lambda (participant &rest arguments)
                (sb-thread:signal-semaphore entered)
                (sb-thread:wait-on-semaphore go-on)
                (apply confirm participant arguments)))
        (unwind-protect
             (progn
               (carry-start! world)
               (true (sb-thread:wait-on-semaphore entered :timeout 60))
               (setf (carry-world-now world) 300000)
               (carry-tick! world)
               (is = 0 (carry-world-failures world))
               (setf (carry-world-now world) 300001)
               (carry-tick! world)
               (is = 1 (carry-world-failures world))
               (when drain? (carry-drain! world)))
          (sb-thread:signal-semaphore go-on 1000))
        (carry-await-end! world)
        (is equal '("leased" 1 0 0) (carry-counts world))
        (is equal '("archives") (carry-world-calls world))
        ;; the replacement claims nothing while the lease stands, and then recovers it, charged
        (unless drain?
          (carry-tick! world)
          (incf (carry-world-now world) 60000)
          (carry-tick! world)
          (carry-await-looks! world)
          (is equal '("leased" 1 0 0) (carry-counts world))
          (incf (carry-world-time world) 300000)
          (carry-await-state! world "retry")
          (is equal '(("archives" "acknowledged" 0) ("reader" "unacknowledged" 1))
              (carry-statuses world)))))))

;;; A busy database, and a finalization that fails

(define-test a-busy-database-delays-a-step-and-charges-nothing-but-a-finalization
  ;; the owner's answer 14A. Each write of a deletion in turn finds the database busy: the claim, the two
  ;; confirmations, and the end, whose failure is counted. WATCHED: DATABASE-BUSY leaves the worker; a busy
  ;; finalization uncounted
  (dolist (row '((1 "claim" nil) (2 "first" nil) (3 "second" nil) (4 "end" t)))
    (destructuring-bind (number name charged?) row
      (with-carry-world (world :start? nil)
        (let ((deletions (carry-real-participants! world)) (writes 0))
          (worker-call-encapsulated
           'konbini.lib.sqlite:call-with-write-transaction 'carry-busy-write
           (lambda (next connection function)
             (when (and (string= (carry-world-path world)
                                 (konbini.lib.sqlite:connection-path connection))
                        (= number (incf writes)))
               (error 'database-busy))
             (funcall next connection function))
           (lambda ()
             (carry-start! world)
             (when charged?
               (carry-await-state! world "retry")
               (is equal (list "retry" 1 1 0 (+ +store-now+ 60000) "finalization_failed" nil nil)
                   (deletion-row (carry-world-connection world)))
               (is equal (list (list "deletion_retry_scheduled" :warn
                                     (cons "operation_id" +deletion-id+)
                                     (cons "participant" "finalization")
                                     (cons "reason" "finalization_failed")))
                   (carry-events world))
               (incf (carry-world-time world) 60000))
             (carry-await-state! world "completed")))
          (is = 0 (carry-world-failures world) name)
          (is equal '(1 1) (funcall deletions) name)
          (is equal *carry-confirmed* (carry-statuses world) name)
          (is equal (if charged? '("completed" 2 1 0) '("completed" 1 0 0)) (carry-counts world) name)
          ;; a second between two tries, but for the one that was charged
          (unless charged? (true (<= 10 (carry-world-naps world)) name)))))))

(define-test a-finalization-that-fails-is-charged-and-is-tried-again-when-not-even-that-is-written
  ;; DEL-08, DEL-10. A storage error, and a guard that does not hold. WATCHED: :NOT-PERMITTED taken for a
  ;; lease that ended; the error of the charge let through
  (dolist (kind '(:error :not-permitted))
    (with-carry-world (world :start? nil)
      (let ((tries 0) (charges 0))
        (worker-call-encapsulated
         'finalize-deletion! 'carry-failing-end
         (lambda (next &rest arguments)
           (incf tries)
           (cond ((= 4 tries) (apply next arguments))
                 ((eq :error kind) (error 'database-statement-failed))
                 (t :not-permitted)))
         (lambda ()
           (worker-call-encapsulated
            'fail-deletion! 'carry-failing-charge
            (lambda (next &rest arguments)
              (if (<= (incf charges) 2)
                  (error (if (= 1 charges) 'database-busy 'database-statement-failed))
                  (apply next arguments)))
            (lambda ()
              (carry-start! world)
              (carry-await-state! world "retry")
              (is = 3 tries)
              (is = 3 charges)
              (is equal '("retry" 1 1 0) (carry-counts world))
              (is equal *carry-confirmed* (carry-statuses world))
              (incf (carry-world-time world) 60000)
              (carry-await-state! world "completed")))))
        (is = 0 (carry-world-failures world))
        (is equal '("deletion_retry_scheduled" "deletion_completed")
            (mapcar #'first (carry-events world)))))))

;;; The recovery

(defun carry-add-expired! (connection generation &key (failures 0))
  "Hana's deletion, leased by GENERATION until now, with FAILURES of the archives."
  (deletion-add! connection :participants (list (list "archives" "unacknowledged" failures) "reader"))
  (deletion-lease! connection :generation generation :expires-at +store-now+))

(define-test an-expired-lease-is-recovered-with-the-gate-closed-and-is-told
  ;; DEL-07; ADR 0012 AC 22, 23, 26; ADR 0007 AC 32, 33. WATCHED: the recovery behind the gate; a blocked
  ;; operation that is told at :WARN alone
  (dolist (row '(("generation-0" 0 "retry" ("archives" "unacknowledged" 0) 1 "free")
                 ("generation-1" 0 "retry" ("archives" "unacknowledged" 1) 0 "charged_retry")
                 ("generation-1" 9 "blocked" ("archives" "unacknowledged" 10) 0 "charged_terminal")))
    (destructuring-bind (generation failures state participant recoveries outcome) row
      (with-carry-world (world :start? nil :deletion? nil
                               :before (lambda (connection)
                                         (carry-add-expired! connection generation
                                                             :failures failures)))
        (setf (carry-world-open? world) nil)
        (carry-start! world)
        (carry-await-state! world state)
        (carry-await-looks! world)
        (is equal (list state 1 0 recoveries) (carry-counts world))
        (is equal participant (first (carry-statuses world)))
        (is equal '() (carry-world-calls world))
        (let ((operation (cons "operation_id" +deletion-id+)))
          (is equal (append
                     (list (list "deletion_recovered" :warn operation (cons "outcome" outcome)))
                     (when (string= "blocked" state)
                       (list (list "deletion_blocked" :error operation
                                   (cons "participant" "archives")
                                   (cons "reason" "lease_expired")))))
              (carry-events world)))))))

(define-test a-recovery-is-told-though-the-next-one-finds-the-database-busy
  ;; Each recovery is committed by itself, so its event must not wait for the others. Two leases of earlier
  ;; processes have expired and the second recovery is refused once.
  ;; WATCHED: the events told after the last recovery, where that of the first is lost
  (let ((writes 0))
    (worker-call-encapsulated
     'konbini.service.koseki::%recover-deletion! 'carry-second-busy
     (lambda (next &rest arguments)
       (when (= 2 (incf writes)) (error 'database-busy))
       (apply next arguments))
     (lambda ()
       (with-carry-world (world :before (lambda (connection)
                                          (store-account! connection :subject +store-other-subject+
                                                                     :login-name "ren"
                                                                     :state "deletion-pending")
                                          (deletion-add! connection :id +store-event-id+
                                                                    :subject +store-other-subject+)
                                          (dolist (id (list +deletion-id+ +store-event-id+))
                                            (deletion-lease! connection :id id :generation "generation-0"
                                                                        :expires-at +store-now+))))
         (await! "both completed"
                 (lambda ()
                   (= 2 (carry-read world
                                    (lambda (connection)
                                      (query-value connection "SELECT count(*) FROM deletion_operations WHERE state = 'completed'"))))))
         (is = 0 (carry-world-failures world))
         (is equal (sort (list +deletion-id+ +store-event-id+) #'string<)
             (sort (mapcar (lambda (event) (cdr (assoc "operation_id" (cddr event) :test #'string=)))
                           (carry-events world "deletion_recovered"))
                   #'string<)))))))

(define-test a-busy-recovery-is-left-for-the-next-look
  ;; WATCHED: DATABASE-BUSY of the recovery leaves the worker
  (with-carry-world (world :start? nil)
    (let ((tries 0))
      (worker-call-encapsulated
       'recover-deletions! 'carry-busy-recovery
       (lambda (next &rest arguments)
         (if (<= (incf tries) 2) (error 'database-busy) (apply next arguments)))
       (lambda ()
         (carry-start! world)
         (carry-await-state! world "completed")))
      (is = 0 (carry-world-failures world)))))

;;; The worker in its service

(define-test the-deletion-worker-reports-only-once-its-connection-is-open
  ;; ADR 0007, the initial-report rule. WATCHED: the report made before the connection is opened
  (let ((entered (sb-thread:make-semaphore))
        (go-on (sb-thread:make-semaphore)))
    (flet ((state (world)
             (konbini.lib.lifecycle:worker-observation-state
              (first (konbini.lib.lifecycle:supervisor-observations
                      (carry-world-supervisor world))))))
      (with-carry-world (world :start? nil)
        (worker-call-encapsulated
         'konbini.lib.sqlite:open-connection! 'carry-unopened
         (lambda (next path role)
           (when (search "deletion" (sb-thread:thread-name sb-thread:*current-thread*))
             (sb-thread:signal-semaphore entered)
             (sb-thread:wait-on-semaphore go-on))
           (funcall next path role))
         (lambda ()
           (unwind-protect
                (progn
                  (carry-start! world)
                  (true (sb-thread:wait-on-semaphore entered :timeout 60))
                  (is eq :starting (state world)))
             (sb-thread:signal-semaphore go-on 1000))
           (await! "the report" (lambda () (eq :idle (state world))))
           (carry-await-state! world "completed")))))))

(define-test a-deletion-worker-stuck-in-a-purge-degrades-the-service-and-no-more
  ;; ADR 0012 AC 48; ADR 0007 AC 47. The threshold is the lease's life. WATCHED: the threshold of the other
  ;; worker in its place
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection :state "deletion-pending")
      (deletion-add! connection))
    (let ((now 0)
          (entered (sb-thread:make-semaphore))
          (go-on (sb-thread:make-semaphore)))
      (with-started-service
          (service ledger
                   (service-of (slice-for path :settings '(("deletion.lease-seconds" . 60)))
                               :claims-open? (constantly t)
                               :clock (lambda () now)
                               :deletion-participants +deletion-build+
                               :purge-participant (lambda (participant &key subject operation)
                                                    (declare (ignore participant))
                                                    (sb-thread:signal-semaphore entered)
                                                    (sb-thread:wait-on-semaphore go-on)
                                                    (values :purged (cons subject operation)))))
        (unwind-protect
             (flet ((health ()
                      (let ((health (service-health service)))
                        (list (health-ready? health) (health-degraded? health)))))
               (true (sb-thread:wait-on-semaphore entered :timeout 60))
               (setf now 60000)
               (is equal '(t nil) (health))
               (setf now 60001)
               (is equal '(t t) (health)))
          (sb-thread:signal-semaphore go-on 1000))))))

(define-test a-purge-that-outlasts-the-grace-of-a-shutdown-keeps-the-workers-handle
  ;; ADR 0007, SVC-16: nothing is closed beneath a live worker. Once the purge ends, it is written down and
  ;; the lease is given back. WATCHED: the release left out
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection :state "deletion-pending")
      (deletion-add! connection)
      (let* ((entered (sb-thread:make-semaphore))
             (go-on (sb-thread:make-semaphore))
             (ledger (make-handle-ledger))
             (service (service-of (slice-for path)
                                  :claims-open? (constantly t)
                                  :deletion-participants +deletion-build+
                                  :purge-participant (lambda (participant &key subject operation)
                                                       (declare (ignore participant))
                                                       (sb-thread:signal-semaphore entered)
                                                       (sb-thread:wait-on-semaphore go-on)
                                                       (values :purged (cons subject operation))))))
        (unwind-protect
             (progn
               (start! service (open-context) ledger)
               (true (sb-thread:wait-on-semaphore entered :timeout 60))
               (drain-service! service)
               (stop-service! service (open-context :deadline-ms 0))
               (release-handles! ledger)
               (is equal '(:worker) (ledger-held-kinds ledger))
               (is equal "leased" (first (deletion-row connection))))
          (sb-thread:signal-semaphore go-on 1000)
          (stop-and-release! service ledger))
        (is equal '() (ledger-held-kinds ledger))
        (is equal (list "retry" 1 0 0 +store-now+ nil nil nil) (deletion-row connection))
        (is equal '(("archives" "acknowledged" 0) ("reader" "unacknowledged" 0))
            (mapcar (lambda (row) (subseq row 0 3)) (deletion-participant-rows connection)))))))

(define-test a-stop-with-both-workers-busy-ends-at-its-deadline-and-neither-starts-anything-more
  ;; ADR 0007, SVC-15 and SVC-16: the maintenance worker is in a batch and the deletion worker in a purge that
  ;; does not return. What bounds the stop is the deadline of its context, and nothing else does. Both are
  ;; degraded meanwhile and neither takes the readiness away.
  ;; WATCHED: the cancellation not looked at between two batches; the release left out
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection :state "deletion-pending")
      (deletion-add! connection)
      (let* ((entered (sb-thread:make-semaphore))
             (go-on (sb-thread:make-semaphore))
             (batches 0)
             (now 0)
             (ledger (make-handle-ledger))
             (service (service-of (slice-for path)
                                  :claims-open? (constantly t)
                                  :clock (lambda () now)
                                  :deletion-participants +deletion-build+
                                  :purge-participant (lambda (participant &key subject operation)
                                                       (declare (ignore participant))
                                                       (sb-thread:signal-semaphore entered)
                                                       (sb-thread:wait-on-semaphore go-on)
                                                       (values :purged (cons subject operation))))))
        (worker-call-encapsulated
         'konbini.service.koseki::%maintenance-batch! 'worker-busy-batch
         (lambda (next &rest arguments)
           (incf batches)
           (sb-thread:signal-semaphore entered)
           ;; before the batch's transaction: inside it the write lock would keep the other from its claim
           (sb-thread:wait-on-semaphore go-on)
           (apply next arguments))
         (lambda ()
           (unwind-protect
                (progn
                  (start! service (open-context) ledger)
                  (true (sb-thread:wait-on-semaphore entered :n 2 :timeout 60))
                  (setf now 300001)
                  (let ((health (service-health service)))
                    (is equal '(t t) (list (health-ready? health) (health-degraded? health))))
                  (drain-service! service)
                  (stop-service! service (open-context :deadline-ms 0))
                  (release-handles! ledger)
                  (is equal '(:worker) (ledger-held-kinds ledger))
                  (is = 2 (length (worker-threads '("maintenance" "deletion")))))
             (sb-thread:signal-semaphore go-on 1000)
             (stop-and-release! service ledger))
           (is equal '() (ledger-held-kinds ledger))
           (is equal '() (worker-threads '("maintenance" "deletion")))
           (is = 1 batches)
           (is equal (list "retry" 1 0 0 +store-now+ nil nil nil) (deletion-row connection))))))))

;;; The second runner of the recovery of leases (WP37)

(define-test the-maintenance-worker-recovers-a-lease-that-the-deletion-worker-does-not
  ;; ADR 0007, "Leased work", AC 28; ADR 0012 AC 28; ADR 0014 AC 25: with the gate closed, while the other
  ;; worker does nothing at all. The database is busy at the first try. WATCHED: DATABASE-BUSY leaves
  ;; the worker; the recovery not told
  (let ((tries 0))
    (worker-call-encapsulated
     'konbini.service.koseki::%work-on-deletions! 'worker-no-deletions
     (lambda (next service context connection)
       (declare (ignore next service connection))
       (nlet wait ()
         (unless (konbini.lib.lifecycle:worker-cancelled? context)
           (sleep 0.001)
           (wait))))
     (lambda ()
       (worker-call-encapsulated
        'recover-deletions! 'worker-busy-recovery
        (lambda (next &rest arguments)
          (when (= 1 (incf tries)) (error 'database-busy))
          (apply next arguments))
        (lambda ()
          (worker-call-with-world
           (lambda (world)
             (let ((connection (worker-world-connection world)))
               (await! "the recovery"
                       (lambda () (string= "retry" (first (deletion-row connection)))))
               (worker-await-looks! world)
               (is equal (list "retry" 1 0 1 +store-now+ nil nil nil) (deletion-row connection))
               (true (<= 2 tries))
               (is = 0 (worker-world-failures world))
               (is equal (list (list "deletion_recovered" :warn
                                     (list (cons "operation_id" +deletion-id+)
                                           (cons "outcome" "free"))))
                   (mapcar (lambda (event)
                             (list (event-code event) (event-level event) (event-fields event)))
                           (remove "deletion_recovered"
                                   (recorded-events (worker-world-recorder world))
                                   :key #'event-code :test-not #'string=)))))
           :open? nil
           :before (lambda (connection)
                     (store-account! connection :state "deletion-pending")
                     (deletion-add! connection)
                     (deletion-lease! connection :generation "generation-0"
                                                 :expires-at +store-now+)))))))))
