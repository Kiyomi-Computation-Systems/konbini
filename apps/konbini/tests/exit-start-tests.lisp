(in-package #:konbini.app.tests)

;;;; Exit criteria of Phase 3 that no earlier test held: starts and stops with Koseki (WP41). A purge and a
;;;; password hash that outlast the grace of a shutdown, and the reconciliation of a start with a disabled
;;;; participant. The helpers are prefixed XS-.

;;; A stop whose grace runs out. The clock of the application is the real one and a number that a test adds
;;; to, so a deadline passes when the test says so, however fast the machine is.

(defconstant +xs-grace-ms+ 30000
  "The grace of a shutdown, as the configuration gives it. A clock that jumps by it has passed the deadline,
and no stall threshold of a worker of Koseki.")

(defun xs-clock (ahead)
  "The real clock, as far AHEAD as the car of that list says."
  (lambda () (+ (monotonic-ms) (car ahead))))

(defun xs-call-encapsulated (name wrapper function)
  "Call FUNCTION while WRAPPER, a function of the function NAME and its arguments, stands in its place."
  (sb-int:encapsulate name 'xs-encapsulated wrapper)
  (unwind-protect (funcall function)
    (sb-int:unencapsulate name 'xs-encapsulated)))

(defun xs-run (application)
  "A thread that runs APPLICATION as `serve` does, to its exit status."
  (dp-safe-thread (lambda () (run-application! application)) "xs run"))

(defun xs-exit-status (thread)
  "What THREAD, an XS-RUN, answered. The bound is for a stop that waits for what is held."
  (sb-thread:join-thread thread :timeout *ksi-limit-seconds* :default :never))

(defun xs-unreleased (report name)
  "The kinds that the final REPORT names as not released for the component NAME."
  (cdr (assoc name (final-report-unreleased report) :test #'string=)))

(defun xs-incomplete! (report)
  "The final REPORT says that the shutdown was not complete, and why."
  (false (final-report-complete? report))
  (true (member '("application" . "shutdown_deadline_exceeded") (final-report-failures report)
                :test #'equal)
        "~S" (final-report-failures report)))

(defun xs-release-rest! (application)
  "Release what the stop of APPLICATION has left, once nothing is held any more. The end of the process does
it otherwise."
  (dolist (entry (application-services application))
    (konbini.lib.lifecycle:release-handles! (konbini.app::service-runtime-ledger entry))))

(defun xs-application (directory ahead &key pairs (on-event (constantly nil)))
  "An application of RC-PROFILE on the databases in DIRECTORY that binds nothing, on the XS-CLOCK of AHEAD."
  (make-application (rc-profile) (rc-configuration directory pairs)
                    :clock (xs-clock ahead) :on-event on-event
                    :listen-function (fk-null-listen-function)))

(defun xs-call-holding-purge (function)
  "Call FUNCTION with two functions while every purge, once it has deleted the rows and written the receipt,
waits inside its transaction: the first waits for one to have come there, the second lets them go. They are
let go in the end whatever happens."
  (let ((arrived (sb-thread:make-semaphore))
        (release (sb-thread:make-semaphore)))
    (flet ((let-go! () (sb-thread:signal-semaphore release 1000)))
      (xs-call-encapsulated
       'konbini.lib.deletion:purge-subject!
       (lambda (next &rest arguments)
         (multiple-value-prog1 (apply next arguments)
           (sb-thread:signal-semaphore arrived)
           (sb-thread:wait-on-semaphore release)))
       (lambda ()
         (unwind-protect (funcall function (lambda () (true (ksi-reached? arrived))) #'let-go!)
           (let-go!)))))))

(defun xs-stop-in-purge! (directory left pairs waiting)
  "Run an application on the databases in DIRECTORY, ask it to stop while the archives are purged, and let the
grace run out in the turn of the service WAITING, which is the one that waits for the purge. The files as they
are once it has answered its exit status, the purge still held, are copied to the directory LEFT: what the end
of the process leaves. Then the purge is let go, and nothing of the application is left. Its exit status, and
its final report of that same moment, which says what was held then."
  (let* ((before (sb-thread:list-all-threads))
         (ahead (list 0))
         (application (xs-application directory ahead :pairs pairs))
         (status nil)
         (report nil))
    (xs-call-holding-purge
     (lambda (await-purge! let-go!)
       (xs-call-encapsulated
        'konbini.app::%wait-for-openings!
        (lambda (next application entry)
          (when (string= waiting (service-runtime-name entry))
            (incf (car ahead) +xs-grace-ms+))
          (funcall next application entry))
        (lambda ()
          (let ((thread (xs-run application)))
            (funcall await-purge!)
            (request-stop! application)
            (setf status (xs-exit-status thread)
                  report (application-final-report application))
            (dj-copy! directory left)
            (funcall let-go!)
            (true (dp-wait-until (lambda () (endp (ls-named-threads "konbini worker")))
                                 *ksi-limit-seconds*)))))))
    (xs-release-rest! application)
    (is equal '() (ls-threads-left before))
    (values status report)))

(defun xs-purge-outlasts-grace! (pairs waiting kind)
  "With the configuration PAIRS, a purge of the archives is held past the grace of a shutdown in the turn of
the service WAITING, whose KIND of handle is then not released; and the next process finishes the deletion."
  (rc-call
   (lambda (directory)
     (let ((left (ctf-directory directory "left"))
           (events (list '())))
       (pp-ask-for-deletion! (rc-koseki directory))
       (rc-add-item! (rc-archives directory) +fixture-subject-id+)
       (multiple-value-bind (status report) (xs-stop-in-purge! directory left pairs waiting)
         (is eql 1 status)
         (xs-incomplete! report)
         (true (member kind (xs-unreleased report waiting)) "~S" (final-report-unreleased report)))
       ;; the next process finds what the first one left at its end
       (dj-copy! left directory)
       (is equal (list (list +fixture-subject-id+) '()) (pp-data (rc-archives directory)))
       (is equal '(("leased" 1 0))
           (ks-rows (rc-koseki directory)
                    "SELECT state, attempts, process_recoveries FROM deletion_operations WHERE lease_token IS NOT NULL"))
       ;; in the place of a wait for the end of the lease
       (kss-execute! (rc-koseki directory) "UPDATE deletion_operations SET lease_expires_at_ms = 1")
       (let ((next (xs-application directory (list 0)
                                   :pairs pairs
                                   :on-event (lambda (&rest event)
                                               (sb-ext:atomic-push event (car events))))))
         (unwind-protect
              (progn (is eq :running (start-application! next))
                     (true (pp-await-completed (rc-koseki directory))))
           (stop-application! next))
         (is eql 0 (application-exit-status next)))
       (is equal (list '() (list (cons +fixture-subject-id+ +pp-deletion+)))
           (pp-data (rc-archives directory)))
       (is equal '("free")
           (mapcar (lambda (event) (second (member "outcome" event :test #'equal)))
                   (remove "deletion_recovered" (car events) :key #'second :test-not #'string=)))))))

(defun xs-call-quietly (function)
  "Call FUNCTION with a stand-in for libargon2 and without the batches of the maintenance worker."
  (ctf-call-hashing (make-ksi-hasher) (lambda () (ks-call-without-maintenance function))))

(define-test a-purge-held-past-the-grace-is-not-committed-and-the-next-process-completes-it
  ;; ADR 0012 AC 24 and ADR 0007 AC 20, the last sentences. The purge has written and not committed. An enabled
  ;; participant's own stop waits for it.
  ;; WATCHED: %WAIT-FOR-OPENINGS! that records no handle; an exit status of 0 after APP-15; the rows deleted in
  ;; a transaction before the receipt's; no recovery of leases
  (xs-call-quietly
   (lambda () (xs-purge-outlasts-grace! '() "fake-akaibu" :deletion-opening))))

(define-test a-purge-of-a-disabled-participant-held-past-the-grace-is-not-committed-either
  ;; ADR 0007, "Drain and leased work": "For a disabled participant the call runs through the deletion-only
  ;; opening, and Koseki's own stop waits for the worker".
  ;; WATCHED: %FINISH! that does not look at the ledgers, so that the report is complete; an exit status of 0
  ;; after APP-15; the rows deleted in a transaction before the receipt's; no recovery of leases
  (xs-call-quietly
   (lambda ()
     (xs-purge-outlasts-grace! '(("application.service.fake-akaibu.enabled" . "false")) "koseki" :worker))))

;;; A hash that outlasts the grace

(define-test a-hash-held-past-the-grace-is-not-interrupted-and-the-exit-status-is-1
  ;; ADR 0007 AC 46, the hash: "A thread held in a fake blocking SQLite or hash call past the shutdown deadline
  ;; is not interrupted; the process reports an incomplete shutdown and exits nonzero". The sign-in goes on to
  ;; its answer once the hash ends, so nothing waited to unwind it.
  ;; WATCHED: the threads of the requests terminated at the deadline; the requests in flight left out of the report;
  ;; an exit status of 0 after APP-15
  (call-with-spine-directory
   (lambda (directory)
     (let* ((path (ctf-migrate! directory "koseki" (konbini.service.koseki:koseki-registry)))
            (before (sb-thread:list-all-threads))
            (hasher (make-ksi-hasher))
            (port (hc-free-port))
            (ahead (list 0))
            (entered (sb-thread:make-semaphore))
            (release (sb-thread:make-semaphore))
            (hash :not-begun)
            (application (make-application
                          (ks-profile)
                          (ks-configuration directory port
                                            '(("application.shutdown.request-drain-ms" . "0")))
                          :clock (xs-clock ahead) :listen-function (ct-listen-function))))
       (ctf-call-hashing
        hasher
        (lambda ()
          (xs-call-encapsulated
           'konbini.app::%stop-listener!
           ;; the deadline passes in the wait for the requests that follows
           (lambda (next application)
             (multiple-value-prog1 (funcall next application)
               (incf (car ahead) +xs-grace-ms+)))
           (lambda ()
             (let ((run (xs-run application)))
               (true (dp-wait-until (lambda () (eq :running (application-state application)))
                                    *ksi-limit-seconds*))
               (ksi-add-account! path +ks-subject+ "hana" :phc (ksi-hash application))
               (setf (ksi-hasher-before-verify hasher)
                     (lambda ()
                       (setf hash :held)
                       (sb-thread:signal-semaphore entered)
                       (sb-thread:wait-on-semaphore release)
                       (setf hash :ended)))
               (let ((client (dp-safe-thread
                              (lambda () (values (ks-sign-in port "hana" *ks-password*))) "xs sign-in")))
                 (unwind-protect
                      (progn
                        (true (ksi-reached? entered))
                        (request-stop! application)
                        (is eql 1 (xs-exit-status run))
                        (let ((report (application-final-report application)))
                          (xs-incomplete! report)
                          (is equal '(:requests) (xs-unreleased report "application")))
                        (is eq :held hash)
                        (is = 1 (application-in-flight application)))
                   (sb-thread:signal-semaphore release 1000))
                 (is eql 201 (sb-thread:join-thread client :timeout *ksi-limit-seconds* :default :never))
                 (is eq :ended hash)
                 (true (dp-wait-until (lambda () (zerop (application-in-flight application)))
                                      *ksi-limit-seconds*))))))))
       (xs-release-rest! application)
       (is equal '() (ls-threads-left before))))
   *ks-directory-name*))

;;; A start with a participant that is disabled: the reader. Its service is never constructed, and its
;;; database is reconciled as that of any other.

(defun xs-start-without-reader (directory look)
  "Start an application of RC-PROFILE whose reader is disabled on the databases in DIRECTORY, and stop it. The
state that the start reached, its events in order, and what LOOK, a function of no arguments, answered at each
of these moments: (:PARTICIPANT . ANSWER) when a service of the fixture of the archives is about to start, and
\(:LISTENER . ANSWER) when the listener is to be bound, which comes before the application is ready."
  (let* ((events (list '()))
         (looks '())
         (application (make-application
                       (rc-profile)
                       (rc-configuration directory '(("application.service.fake-reader.enabled" . "false")))
                       :on-event (lambda (&rest event) (sb-ext:atomic-push event (car events)))
                       :listen-function (lambda (handler settings context)
                                          (declare (ignore handler settings context))
                                          (push (cons :listener (funcall look)) looks)
                                          (constantly t))))
         (state nil))
    (xs-call-quietly
     (lambda ()
       (xs-call-encapsulated
        'start-service!
        (lambda (next service &rest arguments)
          (when (typep service 'konbini.service.fake-akaibu::fake-akaibu)
            (push (cons :participant (funcall look)) looks))
          (apply next service arguments))
        (lambda ()
          (setf state (start-application! application))
          (stop-application! application)))))
    (values state (reverse (car events)) (reverse looks))))

(defun xs-told (events code)
  "Those of EVENTS whose code is CODE."
  (remove code events :key #'second :test-not #'string=))

(define-test a-start-counts-the-unknown-data-of-a-disabled-participant-and-runs
  ;; ADR 0007 AC 37; ADR 0012 AC 36. WATCHED: the reconciliation of a start over the enabled participants alone;
  ;; the unknown subjects purged
  (rc-call
   (lambda (directory)
     (rc-add-item! (rc-reader directory) +rc-other+)
     (multiple-value-bind (state events) (xs-start-without-reader directory (constantly nil))
       (is eq :running state)
       (is equal '((:warn "unknown_subject_data" "subjects" "archives=0,reader=1"))
           (xs-told events "unknown_subject_data"))
       (false (search +rc-other+ (prin1-to-string events))))
     (is equal (list (list +rc-other+) '()) (pp-data (rc-reader directory))))))

(define-test a-start-purges-a-deleted-subject-from-a-disabled-participant-before-it-is-ready
  ;; ADR 0007 AC 38: "startup purges that subject there and writes the receipt before that participant's
  ;; start-service is called, for an enabled and for a disabled participant". The disabled one has no such
  ;; call, so the first start of a participant and the listener stand for it. The archives lack nothing.
  ;; WATCHED: the reconciliation of a start over the enabled participants alone; the pass after the participants
  (rc-call
   (lambda (directory)
     (rc-add-operation! directory +rc-subject+ +rc-operation+ "completed" t)
     (rc-purge! (rc-archives directory) +rc-subject+)
     (rc-add-item! (rc-reader directory) +rc-subject+)
     (let ((purged (list '() (list (cons +rc-subject+ +rc-operation+)))))
       (multiple-value-bind (state events looks)
           (xs-start-without-reader directory (lambda () (pp-data (rc-reader directory))))
         (is eq :running state)
         (is equal (list (cons :participant purged) (cons :listener purged)) looks)
         (is equal (list (list :info "deletion_repaired" "action" "purged" "operation_id" +rc-operation+
                               "participant" "reader"))
             (xs-told events "deletion_repaired"))
         (is equal '() (xs-told events "unknown_subject_data")))))))

(define-test a-start-deletes-again-whom-a-receipt-of-a-disabled-participant-names
  ;; ADR 0007 AC 39: "With a receipt whose subject Koseki holds as active, startup makes Koseki re-admit the
  ;; deletion before any participant starts". Only the reader has the receipt.
  ;; WATCHED: the reconciliation of a start over the enabled participants alone; the pass after the participants
  (rc-call
   (lambda (directory)
     (rc-add-account! directory +rc-subject+)
     (rc-add-account! directory +rc-third+)
     (rc-purge! (rc-reader directory) +rc-subject+)
     (let ((readmitted (list (list (list +rc-subject+ "deletion-pending" 0) (list +rc-third+ "active" 1))
                             (list (list +rc-subject+ "pending")))))
       (multiple-value-bind (state events looks)
           (xs-start-without-reader
            directory
            (lambda ()
              (list (rc-accounts directory)
                    (ks-rows (rc-koseki directory) "SELECT subject, state FROM deletion_operations"))))
         (is eq :running state)
         (is equal (list (cons :participant readmitted) (cons :listener readmitted)) looks)
         (is equal (list (list :info "deletion_repaired" "action" "readmitted" "operation_id" +rc-operation+))
             (xs-told events "deletion_repaired")))))))
