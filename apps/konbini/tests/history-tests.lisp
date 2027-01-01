(in-package #:konbini.app.tests)

;;;; Generated histories of the startup coordinator (verification plan,
;;;; "Lifecycle tables", "Generated histories"): start, inject one failure,
;;;; signal or deadline at a random step, and check that every path reaches
;;;; :stopped, that every recorded handle is released once, and that the exit
;;;; status is zero only when the tables say so. The fakes are those of
;;;; coordinator-tests.lisp.

;;; The oracles, written from the tables and the record alone

(defparameter +hx-application-events+
  '(("APP-01" . :serve-starts) ("APP-02" . :construction-completes)
    ("APP-03" . :preflight-completes) ("APP-04" . :startup-completes)
    ("APP-05" . :failure) ("APP-06" . :startup-deadline-passes)
    ("APP-07" . :cleanup-begins) ("APP-08" . :signal-or-stop)
    ("APP-09" . :signal-or-stop) ("APP-10" . :worker-terminal-condition)
    ("APP-11" . :requests-drained)
    ("APP-12" . :failure) ("APP-13" . :signal-or-stop)
    ("APP-14" . :resources-released) ("APP-15" . :shutdown-deadline-passes)
    ("APP-16" . :signal-or-stop) ("APP-17" . :worker-terminal-condition)
    ("APP-18" . :worker-terminal-condition) ("APP-19" . :worker-terminal-condition))
  "The event of each application row the coordinator can apply.")

(defparameter +hx-service-events+
  '(("SVC-01" . :make-service) ("SVC-02" . :preflight-service)
    ("SVC-03" . :preflight-passes) ("SVC-04" . :start-service)
    ("SVC-05" . :start-completes) ("SVC-06" . :step-error)
    ("SVC-07" . :deadline-or-shutdown-request) ("SVC-08" . :readiness-check-failure)
    ("SVC-18" . :worker-failure) ("SVC-19" . :worker-failure)
    ("SVC-09" . :drain-service) ("SVC-10" . :drain-service)
    ("SVC-11" . :stop-service) ("SVC-12" . :stop-service)
    ("SVC-14" . :release-error) ("SVC-15" . :resources-released)
    ("SVC-16" . :stop-deadline-passes))
  "The event of each service row the coordinator can apply.")

(defun hx-replay-application (rows)
  "The state the application table reaches from :NEW through ROWS, or :MISMATCH
when the table answers another row somewhere."
  (serapeum:nlet next ((state :new) (rest rows))
    (if (endp rest)
        state
        (multiple-value-bind (target id)
            (application-transition state (cdr (assoc (first rest) +hx-application-events+
                                                      :test #'string=)))
          (if (string= id (first rest))
              (next target (rest rest))
              :mismatch)))))

(defun hx-replay-service (rows)
  "The state the service table reaches from :NEW through ROWS, or :MISMATCH."
  (serapeum:nlet next ((state :new) (passed? nil) (rest rows))
    (if (endp rest)
        state
        (multiple-value-bind (target id)
            (service-transition state (cdr (assoc (first rest) +hx-service-events+
                                                  :test #'string=))
                                :preflight-passed? passed?)
          (if (string= id (first rest))
              (next target (or passed? (string= id "SVC-03")) (rest rest))
              :mismatch)))))

;;; The generated case

(defparameter +hx-operations+ '(:lock :construct :preflight :start :health :reconcile))

(defun gen-history-case ()
  "A tuple of twenty-three draws: the service count, five ranking keys, the pair
mask of the dependencies, five handle counts, the startup injection (kind,
service, operation), the teardown injection (kind, service, handle), the
second stop, the worker injection (kind, reporting service, service it
reports for) and whether one service has a reconciliation port."
  (apply #'gen-tuple
         (gen-integer 0 4)
         (append (make-list 5 :initial-element (gen-integer 0 9))
                 (list (gen-integer 0 1023))
                 (make-list 5 :initial-element (gen-integer 0 3))
                 (list (gen-integer 0 9) (gen-integer 0 4) (gen-integer 0 5)
                       (gen-integer 0 4) (gen-integer 0 4) (gen-integer 0 2)
                       (gen-integer 0 1)
                       (gen-integer 0 7) (gen-integer 0 4) (gen-integer 0 4)
                       (gen-integer 0 1)))))

(defstruct (hx-case (:copier nil))
  "A decoded case."
  count
  names
  dependencies
  handle-counts
  startup-kind
  startup-service
  startup-operation
  startup-category
  teardown-kind
  teardown-service
  teardown-handle
  second-stop?
  worker-kind
  worker-service
  worker-target
  ;; the index of the service that has a reconciliation port, or NIL
  reconciler)

(defun hx-name (index)
  "The name of the generated service INDEX."
  (format nil "s~D" index))

(defun hx-lowest (count keys)
  "The index of the service of the lowest rank of COUNT, which depends on none."
  (first (sort (alexandria:iota count) #'<
               :key (lambda (index) (+ (* 8 (nth index keys)) index)))))

(defun hx-dependencies (count keys mask reconciler)
  "For each of COUNT services, the names it depends on: of each pair with its
bit set in MASK, the one of higher rank depends on the other, so no cycle. Each
but RECONCILER, an index of the lowest rank or NIL, depends on that one too."
  (let ((rank (lambda (index) (+ (* 8 (nth index keys)) index))))
    (mapcar (lambda (index)
              (mapcar #'hx-name
                      (remove-if-not
                       (lambda (other)
                         (and (/= other index)
                              (or (eql other reconciler)
                                  (logbitp (mod (+ (* 5 (min index other)) (max index other)) 10)
                                           mask))
                              (< (funcall rank other) (funcall rank index))))
                       (alexandria:iota count))))
            (alexandria:iota count))))

(defun hx-startup-category (kind operation)
  "The kind of injection that KIND makes at OPERATION."
  (cond ((< kind 3) :none)
        ((< kind 5) :error)
        ((< kind 7) (if (member operation '(:preflight :start)) :stop-checked :stop-silent))
        ((= kind 7) (if (member operation '(:preflight :start))
                        :deadline-checked
                        :deadline-silent))
        ((= kind 8) :deadline-silent)
        (t :lock-held)))

(defun hx-decode (items)
  "The HX-CASE of the draws ITEMS."
  (destructuring-bind (count-draw k0 k1 k2 k3 k4 mask h0 h1 h2 h3 h4 kind service operation
                       teardown-kind teardown-service teardown-handle second
                       worker-kind worker-service worker-target reconciles)
      items
    (let* ((count (1+ (mod count-draw 5)))
           (kind (mod kind 10))
           (operation (if (= kind 9)
                          :lock
                          (nth (mod operation 6) +hx-operations+)))
           (keys (list k0 k1 k2 k3 k4))
           (reconciler (and (or (= 1 (mod reconciles 2)) (eq :reconcile operation))
                            (hx-lowest count keys))))
      (make-hx-case :count count
                    :names (mapcar #'hx-name (alexandria:iota count))
                    :reconciler reconciler
                    :dependencies (hx-dependencies count keys mask reconciler)
                    :handle-counts (subseq (list h0 h1 h2 h3 h4) 0 count)
                    :startup-kind kind
                    ;; only the service that has the port can fail there
                    :startup-service (if (eq :reconcile operation) reconciler (mod service count))
                    :startup-operation operation
                    :startup-category (hx-startup-category kind operation)
                    :teardown-kind (mod teardown-kind 5)
                    :teardown-service (mod teardown-service count)
                    :teardown-handle teardown-handle
                    :second-stop? (= 1 (mod second 2))
                    :worker-kind (mod worker-kind 8)
                    :worker-service (mod worker-service count)
                    :worker-target (mod worker-target count)))))

(defun hx-worker-point (case)
  "Where CASE has a critical worker report a terminal condition, or NIL. It
is injected only into a run with no startup injection:

- :PREFLIGHT, in a service's preflight: no worker can exist, so the report
  is refused and changes nothing;
- :START and :HEALTH, in a service's start and in its health report: APP-17;
- :RUNNING, between :RUNNING and the stop: APP-10;
- :DRAIN and :STOP, in a service's drain and stop: APP-18 (no :STOP when
  the teardown injection is :DEADLINE-BITES: that stop may not be reached);
- :STOPPED, after the stop: APP-19."
  (and (eq :none (hx-case-startup-category case))
       (ecase (hx-case-worker-kind case)
         (0 nil)
         (1 :preflight)
         (2 :start)
         (3 :health)
         (4 :running)
         (5 :drain)
         ;; a stop is not reached once the shutdown deadline has passed
         (6 (and (not (eq :deadline-bites (hx-teardown-category case))) :stop))
         (7 :stopped))))

(defun hx-worker-target-name (case)
  "The name of the service whose worker reports in CASE."
  (hx-name (hx-case-worker-target case)))

(defun hx-startup-action (case)
  "The script action of the startup injection of CASE."
  (ecase (hx-case-startup-category case)
    (:none :ok)
    (:error (if (and (eq (hx-case-startup-operation case) :health)
                     (oddp (hx-case-startup-service case)))
                :not-ready
                :error))
    (:stop-checked :request-stop)
    (:stop-silent :request-stop-silent)
    (:deadline-checked :deadline)
    (:deadline-silent :overrun)
    (:lock-held :held)))

(defun hx-teardown-category (case)
  "The effective teardown injection of CASE: :NONE or one of :DRAIN-ERROR,
:STOP-ERROR, :RELEASE-ERROR, :DEADLINE-BITES. It applies only to a run that
reaches :RUNNING. A release injection needs a handle to act on, and the
advancing release bites only when something follows it: an older handle of
its service, or a service constructed before it, which the teardown reaches
after it."
  (if (not (eq :none (hx-case-startup-category case)))
      :none
      (let* ((service (hx-case-teardown-service case))
             (handles (nth service (hx-case-handle-counts case)))
             (handle (and (plusp handles) (mod (hx-case-teardown-handle case) handles))))
        (ecase (hx-case-teardown-kind case)
          (0 :none)
          (1 :drain-error)
          (2 :stop-error)
          (3 (if handle :release-error :none))
          (4 (if (and handle (or (plusp handle) (plusp (hx-registry-position case service))))
                 :deadline-bites
                 :none))))))

(defun hx-registry-position (case service)
  "The position of the service number SERVICE in the construction order of CASE."
  (position (hx-name service) (hx-start-order case) :test #'string=))

(defun hx-start-order (case)
  "The start order of CASE, by its names: repeatedly the first service in
profile order whose dependencies are all taken."
  (serapeum:nlet next ((remaining (hx-case-names case)) (taken '()))
    (if (endp remaining)
        (reverse taken)
        (let ((ready (find-if (lambda (name)
                                (subsetp (nth (position name (hx-case-names case)
                                                        :test #'string=)
                                              (hx-case-dependencies case))
                                         taken :test #'string=))
                              remaining)))
          (next (remove ready remaining :test #'string=) (cons ready taken))))))

(defun hx-with-worker (case index script)
  "SCRIPT, the script of the service INDEX of CASE, with the worker report
added to the operation that the worker injection names, before what the
operation already does."
  (let ((point (hx-worker-point case)))
    (if (and (member point '(:preflight :start :health :drain :stop))
             (= index (hx-case-worker-service case)))
        (list* point
               (list :all (list :report (hx-worker-target-name case) :worker-terminal t)
                     (getf script point :ok))
               script)
        script)))

(defun hx-service-script (case index)
  "The script of the service INDEX of CASE."
  (hx-with-worker case index (hx-base-service-script case index)))

(defun hx-base-service-script (case index)
  "The script of the service INDEX of CASE without the worker injection."
  (let* ((name (hx-name index))
         (handles (nth index (hx-case-handle-counts case)))
         (category (hx-teardown-category case))
         (target? (= index (hx-case-teardown-service case)))
         (handle (and (plusp handles) (mod (hx-case-teardown-handle case) handles)))
         (behaviors (mapcar (lambda (position)
                              (cond ((not (and target? (eql position handle))) :ok)
                                    ((eq category :release-error) :error)
                                    ((eq category :deadline-bites) :advance)
                                    (t :ok)))
                            (alexandria:iota handles))))
    (append (and (= index (hx-case-startup-service case))
                 (not (member (hx-case-startup-operation case) '(:lock)))
                 (not (eq :none (hx-case-startup-category case)))
                 (list (hx-case-startup-operation case) (hx-startup-action case)))
            (and target? (eq category :drain-error) (list :drain :error))
            (and target? (eq category :stop-error) (list :stop :error))
            (list :name name :handles behaviors))))

(defun hx-lock-script (case)
  "The lock script of CASE."
  (and (eq :lock (hx-case-startup-operation case))
       (not (eq :none (hx-case-startup-category case)))
       (list (cons (fk-path (hx-name (hx-case-startup-service case)))
                   (if (eq :error (hx-case-startup-category case))
                       :error
                       (hx-startup-action case))))))

(defun hx-call-reconciling (case world function)
  "Call FUNCTION while a pass of a start, in the place of REAL's, which wants a database, is the
script's :RECONCILE of the service that has the port: it logs that it ran, does what the script says,
asks the checkpoint and answers. An error of the script is a pass that failed."
  (sb-int:encapsulate
   'konbini.app::reconcile-at-start! 'hx-reconcile
   (lambda (real spec service &key checkpoint on-unknown &allow-other-keys)
     (declare (ignore real))
     (fk-log! world (service-spec-name spec) :reconcile)
     (let ((failed? (handler-case
                        (progn (fk-act! world (getf (fk-service-script service) :reconcile :ok) nil)
                               nil)
                      (fk-error () t))))
       (funcall checkpoint)
       (fk-log! world (service-spec-name spec) :pass-went-on)
       (cond (failed? (values :failed (and (oddp (hx-case-count case)) "reader") "database_busy"))
             (t (funcall on-unknown '(("archives" . 0)))
                :reconciled)))))
  (unwind-protect (funcall function)
    (sb-int:unencapsulate 'konbini.app::reconcile-at-start! 'hx-reconcile)))

(defun hx-reconciliation-port ()
  "A port whose operations are never called."
  (mappend (lambda (key) (list key (lambda (&rest arguments)
                                     (declare (ignore arguments))
                                     (error 'fk-error))))
           +reconciliation-operations+))

(defun hx-run (case)
  "Run CASE and return the world and the application, stopped."
  (let* ((world (make-fk-world :lock-script (hx-lock-script case)))
         (scripts (mapcar (lambda (name index) (cons name (hx-service-script case index)))
                          (hx-case-names case) (alexandria:iota (hx-case-count case))))
         (profile (make-profile
                   :id :history
                   :services (mapcar (lambda (name dependencies index)
                                       (fk-spec world name
                                                :depends dependencies :scripts scripts
                                                :reconciliation
                                                (and (eql index (hx-case-reconciler case))
                                                     (hx-reconciliation-port))))
                                     (hx-case-names case) (hx-case-dependencies case)
                                     (alexandria:iota (hx-case-count case)))))
         (application (fk-application world profile)))
    (when (eq :running (hx-call-reconciling case world
                                            (lambda () (start-application! application))))
      (when (eq :running (hx-worker-point case))
        (fk-report! world (hx-worker-target-name case) :worker-terminal "w" t))
      (stop-application! application))
    (when (eq :stopped (hx-worker-point case))
      (fk-report! world (hx-worker-target-name case) :worker-terminal "w" t))
    (when (hx-case-second-stop? case)
      (stop-application! application))
    (values world application)))

;;; The checks

(defun hx-expected-exit (case)
  "The exit status that the injection alone requires."
  (ecase (hx-case-startup-category case)
    ((:stop-checked :stop-silent) 0)
    ((:error :deadline-checked :deadline-silent :lock-held) 1)
    (:none (if (and (eq :none (hx-teardown-category case))
                    (not (member (hx-worker-point case) '(:start :health :running :drain :stop))))
               0
               1))))

(defun hx-worker-ok? (case world rows failures)
  "True when the worker injection of CASE did what the injection alone says
to the rows, the failures and the report errors."
  (let ((point (hx-worker-point case))
        (errors (fk-world-report-errors world))
        (own (cons (hx-worker-target-name case) "worker_restart_budget_exhausted"))
        (terminal '("APP-10" "APP-17" "APP-18" "APP-19")))
    (flet ((once? (row) (= 1 (count row rows :test #'string=)))
           (none? (row) (zerop (count row rows :test #'string=)))
           (followed-by? (row next)
             (let ((position (position row rows :test #'string=)))
               (and position (equal next (nth (1+ position) rows))))))
      (and
       (eq (and point t) (plusp (fk-world-report-calls world)))
       (if (eq point :preflight)
           (and (= 1 (length errors))
                (typep (first errors) 'invalid-lifecycle-transition))
           (null errors))
       (every #'none? (if point
                          (set-difference terminal
                                          (list (ecase point
                                                  ((:preflight) "APP-00")
                                                  ((:start :health) "APP-17")
                                                  (:running "APP-10")
                                                  ((:drain :stop) "APP-18")
                                                  (:stopped "APP-19")))
                                          :test #'string=)
                          terminal))
       (if (member point '(:start :health :running :drain :stop))
           (= 1 (count own failures :test #'equal))
           (null (member own failures :test #'equal)))
       (ecase point
         ((nil :preflight) t)
         ((:start :health) (and (once? "APP-17") (followed-by? "APP-17" "APP-07")
                                (none? "APP-04") (none? "APP-09") (none? "APP-08")))
         (:running (and (once? "APP-10") (none? "APP-09")
                        (followed-by? "APP-04" "APP-10") (followed-by? "APP-10" "APP-11")))
         ((:drain :stop) (and (once? "APP-18") (once? "APP-09") (once? "APP-11")
                              (< (position "APP-11" rows :test #'string=)
                                 (position "APP-18" rows :test #'string=))))
         (:stopped (once? "APP-19")))))))

(defun hx-handles-ok? (world report)
  "Every handle ran once, but those the report says are unreleased, which
ran never."
  (let ((unreleased (final-report-unreleased report)))
    (and (every (lambda (handle) (<= (fk-handle-releases handle) 1)) (fk-world-handles world))
         (every (lambda (name)
                  (let ((zero (sort (mapcar #'fk-handle-kind
                                            (remove-if-not
                                             (lambda (handle)
                                               (and (string= name (fk-handle-service handle))
                                                    (zerop (fk-handle-releases handle))))
                                             (fk-world-handles world)))
                                    #'string<))
                        (reported (sort (copy-list (cdr (assoc name unreleased :test #'string=)))
                                        #'string<)))
                    (equal zero reported)))
                (remove-duplicates (mapcar #'fk-handle-service (fk-world-handles world))
                                   :test #'string=)))))

(defun hx-reconciled-ok? (case events)
  "The pass of a start ran right after the service that has the port had started and before any
other started, once; and where the injection ended it, none did (ADR 0007, \"Deletion
reconciliation at startup\"; ADR 0012, \"Rules\"). Without a port there was none."
  (let ((starts (remove-if-not (lambda (event) (member (second event) '(:start :reconcile)))
                               events))
        (name (and (hx-case-reconciler case) (hx-name (hx-case-reconciler case)))))
    (if (null name)
        (null (find :reconcile starts :key #'second))
        (and (<= (count :reconcile starts :key #'second) 1)
             (or (null starts) (equal (list name :start) (first starts)))
             (or (null (rest starts)) (equal (list name :reconcile) (second starts)))
             (or (null (find :health events :key #'second)) (rest starts))
             (or (eq :none (hx-case-startup-category case))
                 (not (eq :reconcile (hx-case-startup-operation case)))
                 (and (= 2 (length starts))
                      ;; a stop and a deadline leave the pass by its checkpoint
                      (eq (eq :error (hx-case-startup-category case))
                          (and (find :pass-went-on events :key #'second) t))))
             t))))

(defun hx-order-ok? (case application events)
  "The ordering rules of the verification plan over the event log EVENTS."
  (let* ((registry (mapcar #'service-runtime-name (application-services application)))
         (count (hx-case-count case))
         (startup-end (or (position :drain events :key #'second) (length events)))
         (startup (subseq events 0 startup-end))
         (teardown (subseq events startup-end))
         (drains (mapcar #'first (remove-if-not (lambda (event) (eq :drain (second event)))
                                                teardown)))
         (stops (mapcar #'first (remove-if-not (lambda (event) (eq :stop (second event)))
                                               teardown))))
    (flet ((before-first (operation before-operation)
             ;; how many OPERATION events precede the first BEFORE-OPERATION, or NIL
             (let ((first (position before-operation startup :key #'second)))
               (and first (count operation (subseq startup 0 first) :key #'second)))))
      (and
       (member (before-first :lock :construct) (list nil count))
       (member (before-first :construct :preflight) (list nil count))
       (member (before-first :preflight :start) (list nil count))
       (member (before-first :start :health) (list nil count))
       ;; teardown walks the registry backwards, drain then stop for each;
       ;; a service whose turn came after the shutdown deadline is drained
       ;; and not stopped (MD-LIF-33)
       (<= (length stops) (length drains))
       (equal stops (subseq drains 0 (length stops)))
       (equal drains (subseq (reverse registry) 0 (length drains)))
       (equal teardown (mapcan (lambda (name)
                                 (remove-if-not (lambda (event) (string= name (first event)))
                                                teardown))
                               drains))
       ;; a service outside the registry took no call but its constructor's
       (every (lambda (name)
                (or (member name registry :test #'string=)
                    (every (lambda (event) (eq :construct (second event)))
                           (remove-if-not (lambda (event) (string= name (first event)))
                                          events))))
              (hx-case-names case))
       ;; the registry is the construction order
       (equal registry (subseq (hx-start-order case) 0 (length registry)))
       (equal (mapcar #'service-spec-name
                      (activation-plan-enabled (application-plan application)))
              (hx-start-order case))))))

(defun hx-describe (case)
  "A line of words for CASE: the services and their dependencies, the startup
injection and where it lands, and the teardown injection."
  (format nil "~D service~:P ~{~A~^, ~} (start order ~{~A~^ ~}); startup injection ~(~A~) ~
at ~A of ~A (kind ~D); teardown injection ~(~A~) at ~A (handle ~D); ~:[one stop~;a second stop~]; ~
worker injection ~(~A~) of ~A for ~A; the port is of ~A"
          (hx-case-count case)
          (mapcar (lambda (name dependencies)
                    (format nil "~A~@[ after ~{~A~^ ~}~]" name dependencies))
                  (hx-case-names case) (hx-case-dependencies case))
          (hx-start-order case)
          (hx-case-startup-category case)
          (hx-name (hx-case-startup-service case))
          (hx-case-startup-operation case)
          (hx-case-startup-kind case)
          (hx-teardown-category case)
          (hx-name (hx-case-teardown-service case))
          (hx-case-teardown-handle case)
          (hx-case-second-stop? case)
          (hx-worker-point case)
          (hx-name (hx-case-worker-service case))
          (hx-worker-target-name case)
          (and (hx-case-reconciler case) (hx-name (hx-case-reconciler case)))))

(defun hx-worker-tally-key (point)
  "The key under which the cases with the worker injection POINT are counted."
  (ecase point
    (:preflight :worker-preflight) (:start :worker-start) (:health :worker-health)
    (:running :worker-running) (:drain :worker-drain) (:stop :worker-stop)
    (:stopped :worker-stopped)))

(defun hx-check (case tallies)
  "True when everything about the run of CASE holds. TALLIES is a hash table
that counts the categories seen."
  (multiple-value-bind (world application) (hx-run case)
    (let* ((report (application-final-report application))
           (rows (application-rows application))
           (category (hx-case-startup-category case))
           (teardown (hx-teardown-category case))
           (expected-exit (hx-expected-exit case))
           (checks
             (list
              (cons :state (eq :stopped (application-state application)))
              (cons :handles (hx-handles-ok? world report))
              ;; a startup that APP-17 ends early leaves later services with
              ;; no handle for the injection to act on
              (cons :complete (or (eq :start (hx-worker-point case))
                                  (eq (not (eq teardown :deadline-bites))
                                      (and (final-report-complete? report) t))))
              (cons :exit (and (= expected-exit (application-exit-status application))
                               (= expected-exit (exit-status rows))))
              (cons :key-row
                    (member (ecase category
                              ((:stop-checked :stop-silent) "APP-08")
                              ((:deadline-checked :deadline-silent) "APP-06")
                              ((:error :lock-held) "APP-05")
                              (:none (case (hx-worker-point case)
                                       ((:start :health) "APP-17")
                                       (:running "APP-10")
                                       (t "APP-09"))))
                            rows :test #'string=))
              (cons :aborts
                    (eq (and (member category '(:stop-checked)) t)
                        (and (final-report-aborts report) t)))
              (cons :failures
                    (eq (zerop expected-exit) (null (final-report-failures report))))
              (cons :worker (hx-worker-ok? case world rows (final-report-failures report)))
              (cons :application-rows (eq :stopped (hx-replay-application rows)))
              (cons :service-rows
                    (every (lambda (entry)
                             (not (eq :mismatch (hx-replay-service (service-runtime-rows entry)))))
                           (application-services application)))
              (cons :order (hx-order-ok? case application (fk-events world)))
              (cons :reconciled (hx-reconciled-ok? case (fk-events world))))))
      (incf (gethash (if (eq category :none) teardown category) tallies 0))
      (when (hx-worker-point case)
        (incf (gethash (hx-worker-tally-key (hx-worker-point case)) tallies 0)))
      (when (hx-case-reconciler case)
        (incf (gethash (if (and (eq :reconcile (hx-case-startup-operation case))
                                (not (eq :none category)))
                           (ecase category
                             (:error :reconcile-error)
                             (:stop-silent :reconcile-stop)
                             (:deadline-silent :reconcile-deadline))
                           :reconcile)
                       tallies 0)))
      (let ((failed (find nil checks :key #'cdr)))
        (when failed
          (error "history check ~(~A~) failed for category ~(~A~), rows ~S~%  case: ~A"
                 (car failed) category rows (hx-describe case)))
        t))))

(define-test generated-histories-reach-stopped-and-release-each-handle-once
  (let ((tallies (make-hash-table :test 'eq)))
    (multiple-value-bind (passed? failure)
        (check-property
         "every history reaches :stopped, releases each handle once and exits as the tables say"
         (gen-history-case)
         (lambda (items) (hx-check (hx-decode items) tallies))
         :cases 1500)
      (when failure
        (format *error-output* "~&  decoded shrunk case: ~A~%"
                (hx-describe (hx-decode (konbini.lib.test-support:property-failure-shrunk
                                         failure)))))
      (true passed? "the property failed"))
    (dolist (category '(:none :error :stop-silent :stop-checked :deadline-checked
                        :deadline-silent :lock-held :drain-error :stop-error
                        :release-error :deadline-bites :worker-preflight :worker-start
                        :worker-health :worker-running :worker-drain :worker-stop
                        :worker-stopped :reconcile :reconcile-error :reconcile-stop
                        :reconcile-deadline))
      (true (>= (gethash category tallies 0) 10)
            "only ~D cases of ~(~A~)" (gethash category tallies 0) category))))
