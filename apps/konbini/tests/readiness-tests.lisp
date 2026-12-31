;;;; Readiness with a busy database and a shrunken pool (CD-28), on the full
;;;; profile over a real listener: Koseki is required, fake-akaibu
;;;; optional.
;;;;
;;;; In WAL a reader does not wait for a writer. It does wait while the
;;;; write-ahead log's index is being recovered, so the database is made busy
;;;; as a recovery by another writer would: the index's header is zeroed and
;;;; its write and recovery locks are held (bytes 120 and 122 of the -shm
;;;; file, as SQLite's WAL format gives them). The locks are Linux open file
;;;; description locks, which conflict with SQLite's own locks within one
;;;; process. Closing the descriptor lets go of them, and the next reader
;;;; recovers the index from the log.

(in-package #:konbini.app.tests)

(defconstant +rd-timeout-ms+ 200
  "The readiness timeout of both databases in these tests.")

(defun rd-lock-byte! (descriptor offset)
  "Take a write lock on the byte at OFFSET of DESCRIPTOR: fcntl F_OFD_SETLK (37)
with a struct flock of type F_WRLCK (1), SEEK_SET, one byte."
  (sb-alien:with-alien ((lock (sb-alien:array (sb-alien:unsigned 8) 32)))
    (let ((sap (sb-alien:alien-sap lock)))
      (dotimes (i 32) (setf (sb-sys:sap-ref-8 sap i) 0))
      (setf (sb-sys:signed-sap-ref-16 sap 0) 1
            (sb-sys:signed-sap-ref-64 sap 8) offset
            (sb-sys:signed-sap-ref-64 sap 16) 1)
      (unless (zerop (sb-alien:alien-funcall
                      (sb-alien:extern-alien "fcntl" (function sb-alien:int sb-alien:int
                                                               sb-alien:int (* t)))
                      descriptor 37 (sb-alien:addr (sb-alien:deref lock 0))))
        (error 'simple-error :format-control "the lock of byte ~D was not had"
                             :format-arguments (list offset))))))

(defun rd-call-with-busy-database (path function)
  "Call FUNCTION while a reader of the database at PATH finds it busy. This is
not an ordinary busy database: in WAL a read does not wait for a writer (a
second connection's BEGIN IMMEDIATE, or BEGIN EXCLUSIVE after a truncating
checkpoint, leaves readiness at 200). It imitates another process holding the
recovery lock of the write-ahead log's index. Linux only: it takes open file
description locks."
  (let ((shm (concatenate 'string path "-shm")))
    (let ((descriptor (sb-unix:unix-open shm sb-unix:o_rdwr 0)))
      (unwind-protect
           (progn
             (rd-lock-byte! descriptor 120)
             (rd-lock-byte! descriptor 122)
             (with-open-file (stream shm :direction :io :element-type '(unsigned-byte 8)
                                         :if-exists :overwrite)
               (write-sequence (make-array 96 :element-type '(unsigned-byte 8)
                                              :initial-element 0)
                               stream))
             (funcall function))
        (sb-unix:unix-close descriptor)))))

(defun rd-call-with-full (pairs function &key on-event)
  "Call FUNCTION with a started full application, its port and the directory of
its databases, the readiness timeouts +RD-TIMEOUT-MS+ and PAIRS set besides."
  (call-with-spine-directory
   (lambda (directory)
     (let ((timeout (princ-to-string +rd-timeout-ms+)))
       (ctf-call-with-application
        directory
        (append pairs
                (list (cons "koseki.database.readiness-timeout-ms" timeout)
                      (cons "fake-akaibu.database.readiness-timeout-ms" timeout)))
        (lambda (application port)
          ;; Koseki's worker is not critical, so the start does not wait for its first report,
          ;; and until it comes the service is degraded
          (true (fk-wait-until (lambda () (every #'null (mapcar #'third (rd-report application))))))
          (funcall function application port directory))
        :on-event on-event)))))

(defun rd-ready (port)
  "The status and body of GET /health/ready."
  (multiple-value-bind (status headers body) (hc-get port "/health/ready" :timeout 30)
    (declare (ignore headers))
    (list status body)))

(defun rd-report (application)
  "(NAME READY? REASONS) of each service of the health report."
  (mapcar (lambda (entry)
            (list (getf entry :name) (getf entry :ready?) (getf entry :reasons)))
          (application-health-report application)))

(defun rd-lose-connection! (pool)
  "Break one connection of POOL as a borrower would: closed while borrowed, it
is not put back."
  (konbini.lib.sqlite:with-pooled-connection (connection pool)
    (konbini.lib.sqlite:close-connection! connection)))

(defun rd-pool (application name)
  (let ((service (spine-service application name)))
    (if (string= name "koseki")
        (konbini.service.koseki:koseki-pool service)
        (konbini.service.fake-akaibu::%pool service))))

(defun rd-busy-makes-not-ready (file expected-report)
  "A busy database FILE: the report is EXPECTED-REPORT, the
answer 503 after the readiness timeout, and ready again when it is over."
  (rd-call-with-full
   '()
   (lambda (application port directory)
     (is equal '(200 "{\"status\":\"ready\"}") (rd-ready port))
     (rd-call-with-busy-database
      (concatenate 'string directory file)
      (lambda ()
        (is equal expected-report (rd-report application))
        (let ((start (get-internal-real-time)))
          (is equal '(503 "{\"status\":\"not_ready\"}") (rd-ready port))
          (let ((milliseconds (floor (* 1000 (- (get-internal-real-time) start))
                                     internal-time-units-per-second)))
            (true (<= +rd-timeout-ms+ milliseconds 1500)
                  "answered in ~D ms" milliseconds)))))
     (is equal '(200 "{\"status\":\"ready\"}") (rd-ready port)))))

(define-test readiness-a-busy-required-database-is-not-ready
  (rd-busy-makes-not-ready "koseki.db"
                           '(("koseki" nil (:database-busy))
                             ("fake-akaibu" t ())
                             ("fake-shimbun" t ())
                             ("fake-tenki" t ()))))

(define-test readiness-a-busy-database-of-an-optional-service-is-not-ready-either
  "ADR 0007: an enabled service's database is readiness-critical, optional
service or not."
  (rd-busy-makes-not-ready "akaibu.db"
                           '(("koseki" t ())
                             ("fake-akaibu" nil (:database-busy))
                             ("fake-shimbun" t ())
                             ("fake-tenki" t ()))))

(defun rd-degraded-events (events)
  (remove "readiness_degraded" (funcall events) :key #'second :test-not #'string=))

(define-test readiness-a-shrunken-pool-is-ready-but-degraded-and-ends-saturated
  "A pool does not replace a connection its borrower broke: it shrinks. While
one is left the service is ready and degraded, :POOL-SHRUNKEN, and the change
is reported once (the owner's decision of 2026-12-28); with
none left readiness is :POOL-SATURATED for good (that of 2026-12-21). A leased
connection is no loss."
  (multiple-value-bind (on-event events) (bz-events-recorder)
    (rd-call-with-full
     '(("fake-akaibu.database.pool-size" . "2"))
     (lambda (application port directory)
       (declare (ignore directory))
       (let ((pool (rd-pool application "fake-akaibu")))
         (konbini.lib.sqlite:with-pooled-connection (connection pool)
           (declare (ignore connection))
           (is equal '(200 "{\"status\":\"ready\"}") (rd-ready port)))
         (is equal '() (rd-degraded-events events))
         (rd-lose-connection! pool)
         (dotimes (i 10)
           (is equal '(200 "{\"status\":\"ready\",\"degraded\":true}") (rd-ready port)))
         (is equal '((:warn "readiness_degraded" "service" "fake-akaibu"
                      "reasons" "pool-shrunken"))
             (rd-degraded-events events))
         (let ((entry (find "fake-akaibu" (application-health-report application)
                            :key (lambda (entry) (getf entry :name)) :test #'string=)))
           (is equal '(t t (:pool-shrunken))
               (list (getf entry :ready?) (getf entry :degraded?) (getf entry :reasons))))
         (rd-lose-connection! pool)
         (is equal '("fake-akaibu" nil (:pool-saturated))
             (assoc "fake-akaibu" (rd-report application) :test #'string=))
         (is equal '(503 "{\"status\":\"not_ready\"}") (rd-ready port))
         (is = 1 (length (rd-degraded-events events)) "a not ready answer is not degraded")))
     :on-event on-event)))

(define-test readiness-the-required-service-s-shrunken-pool-is-degraded-then-not-ready
  (multiple-value-bind (on-event events) (bz-events-recorder)
    (rd-call-with-full
     '(("koseki.database.pool-size" . "2"))
     (lambda (application port directory)
       (declare (ignore directory))
       (rd-lose-connection! (rd-pool application "koseki"))
       (is equal '(200 "{\"status\":\"ready\",\"degraded\":true}") (rd-ready port))
       (is equal '((:warn "readiness_degraded" "service" "koseki"
                    "reasons" "pool-shrunken"))
           (rd-degraded-events events))
       (rd-lose-connection! (rd-pool application "koseki"))
       (is equal '("koseki" nil (:pool-saturated))
           (assoc "koseki" (rd-report application) :test #'string=))
       (is equal '(503 "{\"status\":\"not_ready\"}") (rd-ready port)))
     :on-event on-event)))

(define-test readiness-spine-store-s-shrunken-pool-is-ready-but-degraded
  "The store's worker decides the rest of its health; a lost connection adds to
it."
  (call-with-spine-directory
   (lambda (directory)
     (let ((path (concatenate 'string directory "app.db")))
       (spine-migrate! path)
       (let ((application (spine-application path '("spine-store.database.pool-size" . "2"))))
         (is eq :running (start-application! application))
         (unwind-protect
              (let* ((store (spine-service application "spine-store"))
                     (pool (konbini.service.spine-store:spine-store-pool store)))
                (flet ((health ()
                         (let ((health (konbini.lib.lifecycle:service-health store)))
                           (list (konbini.lib.lifecycle:health-ready? health)
                                 (konbini.lib.lifecycle:health-degraded? health)
                                 (konbini.lib.lifecycle:health-reasons health)))))
                  (is equal '(t nil ()) (health))
                  (rd-lose-connection! pool)
                  (is equal '(t t (:pool-shrunken)) (health))
                  (is eq :degraded (application-readiness application))
                  (rd-lose-connection! pool)
                  (is equal '(nil nil (:pool-saturated)) (health))
                  (is eq :not-ready (application-readiness application))))
           (stop-application! application)))))))

;;; The events of degraded readiness: on a change only (ADR 0007: the reports are
;;; for logs). The services are the coordinator's fakes, whose health a test
;;; sets.

(defun rd-health (&rest reasons)
  "A health action of the fakes: ready, and degraded for REASONS when any."
  (lambda ()
    (konbini.lib.lifecycle:make-health :ready? t :degraded? (and reasons t)
                                       :reasons reasons)))

(defun rd-set-health! (world &rest overrides)
  "Set the health of the services of WORLD, (NAME . ACTION) each."
  (setf (fk-world-health-override world) overrides))

(defun rd-changes (world)
  "The readiness events of WORLD, oldest first."
  (remove-if-not (lambda (code) (member code '("readiness_degraded" "readiness_recovered")
                                        :test #'string=))
                 (fk-reported world)
                 :key #'second))

(defun rd-probe (application)
  "The status and body of one /health/ready."
  (let ((response (handle-request! application :get "/health/ready")))
    (list (first response) (third response))))

(alexandria:define-constant +rd-degraded-answer+
  '(200 "{\"status\":\"ready\",\"degraded\":true}")
  :test #'equal)

(defun rd-call-with-fakes (function)
  "Call FUNCTION with the world and a started application of the fakes, whose
events the world keeps."
  (let ((recorder nil))
    (multiple-value-bind (world profile application)
        (fk-setup :on-event (lambda (level code &rest fields)
                              (when (string= code "readiness_degraded")
                                (sleep 0.02))
                              (apply recorder level code fields)))
      (declare (ignore profile))
      (setf recorder (fk-recording-on-event world))
      (start-application! application)
      (unwind-protect (funcall function world application)
        (stop-application! application)))))

(define-test readiness-a-degradation-is-reported-once-while-it-lasts
  (rd-call-with-fakes
   (lambda (world application)
     (rd-set-health! world (cons "gamma" (rd-health :slow)))
     (dotimes (i 10)
       (is equal +rd-degraded-answer+ (rd-probe application)))
     (is equal '((:warn "readiness_degraded" "service" "gamma" "reasons" "slow"))
         (rd-changes world)))))

(define-test readiness-a-change-of-reasons-is-reported-and-their-order-is-none
  (rd-call-with-fakes
   (lambda (world application)
     (rd-set-health! world (cons "gamma" (rd-health :slow)))
     (rd-probe application)
     (rd-set-health! world (cons "gamma" (rd-health :slow :stale)))
     (rd-probe application)
     (rd-set-health! world (cons "gamma" (rd-health :stale :slow)))
     (rd-probe application)
     (is equal '((:warn "readiness_degraded" "service" "gamma" "reasons" "slow")
                 (:warn "readiness_degraded" "service" "gamma" "reasons" "slow,stale"))
         (rd-changes world)))))

(define-test readiness-a-recovery-is-reported-once-for-each-service
  (rd-call-with-fakes
   (lambda (world application)
     (rd-probe application)
     (is equal '() (rd-changes world) "a healthy service has nothing to recover from")
     (rd-set-health! world (cons "alpha" (rd-health :slow)) (cons "gamma" (rd-health :stale)))
     (rd-probe application)
     (rd-set-health! world (cons "gamma" (rd-health :stale)))
     (rd-probe application)
     (rd-probe application)
     (rd-set-health! world)
     (rd-probe application)
     (rd-probe application)
     (is equal '((:warn "readiness_degraded" "service" "alpha" "reasons" "slow")
                 (:warn "readiness_degraded" "service" "gamma" "reasons" "stale")
                 (:info "readiness_recovered" "service" "alpha")
                 (:info "readiness_recovered" "service" "gamma"))
         (rd-changes world)))))

(define-test readiness-a-not-ready-answer-reports-no-change
  "A probe that ends at a service that is not ready has not asked the others."
  (rd-call-with-fakes
   (lambda (world application)
     (rd-set-health! world (cons "gamma" (rd-health :slow)))
     (rd-probe application)
     (rd-set-health! world (cons "alpha" :not-ready))
     (is eql 503 (first (rd-probe application)))
     (rd-set-health! world (cons "gamma" (rd-health :slow)))
     (rd-probe application)
     (is equal '((:warn "readiness_degraded" "service" "gamma" "reasons" "slow"))
         (rd-changes world)))))

(define-test readiness-probes-at-once-report-one-change-once
  "Eight probes on eight threads, each held in the health of the last service
until all have arrived; the event function takes its time."
  (rd-call-with-fakes
   (lambda (world application)
     (let ((arrived (sb-thread:make-semaphore))
           (go-on (sb-thread:make-semaphore)))
       (rd-set-health! world (cons "gamma" (lambda ()
                                             (sb-thread:signal-semaphore arrived)
                                             (sb-thread:wait-on-semaphore go-on :timeout 5)
                                             (funcall (rd-health :slow)))))
       (let ((threads (mapcar (lambda (number)
                                (declare (ignore number))
                                (sb-thread:make-thread (lambda () (rd-probe application))))
                              (alexandria:iota 8))))
         (dotimes (i 8)
           (true (sb-thread:wait-on-semaphore arrived :timeout 5)))
         (sb-thread:signal-semaphore go-on 8)
         (dolist (thread threads)
           (is equal +rd-degraded-answer+
               (sb-thread:join-thread thread :timeout 10 :default :timeout))))
       (is equal '((:warn "readiness_degraded" "service" "gamma" "reasons" "slow"))
           (rd-changes world))))))

(define-test readiness-an-answer-older-than-the-last-change-reports-nothing
  "A probe that saw the service well, and is answered after another has reported
it degraded, is not a recovery."
  (rd-call-with-fakes
   (lambda (world application)
     (let ((asked (sb-thread:make-semaphore))
           (go-on (sb-thread:make-semaphore)))
       (rd-set-health! world (cons "gamma" (lambda ()
                                             (sb-thread:signal-semaphore asked)
                                             (sb-thread:wait-on-semaphore go-on :timeout 5)
                                             (funcall (rd-health)))))
       (let ((old (sb-thread:make-thread (lambda () (rd-probe application)))))
         (true (sb-thread:wait-on-semaphore asked :timeout 5))
         (rd-set-health! world (cons "gamma" (rd-health :slow)))
         (rd-probe application)
         (sb-thread:signal-semaphore go-on)
         (is equal '(200 "{\"status\":\"ready\"}")
             (sb-thread:join-thread old :timeout 10 :default :timeout)))
       (rd-probe application)
       (is equal '((:warn "readiness_degraded" "service" "gamma" "reasons" "slow"))
           (rd-changes world))))))
