(in-package #:konbini.service.koseki.tests)

;;;; The runs of the two groups of konbini.lib.leases/conformance over the deletion operation (ADR 0018,
;;;; "Which service runs which group": koseki, LEASE-TOKEN-EXPIRY-DRAIN and LEASE-ATTEMPTS-BACKOFF,
;;;; "deletion operation"). The steps are those of src/deletion-leases.lisp and, for the completion,
;;;; FINALIZE-DELETION!; the item is made and read by the tests' own SQL. Helpers are prefixed
;;;; CONFORMING-DELETION-.

(alexandria:define-constant +conforming-deletion-build+ '("archives") :test #'equal
  :documentation "The build of the run. The snapshot of an item has \"gone\" too, which is not in it: the
participant of DEL-05.")

(defun conforming-deletion-policy ()
  "As the defaults of the configuration, but with a limit of 3, so that a case reaches it soon."
  (deletion-policy 300 60 3 2))

(defun conforming-deletion-uuid (prefix number)
  "The UUIDv7 of NUMBER in the row of PREFIX, a hexadecimal digit: they ascend with NUMBER."
  (format nil "0199d0c5-7a10-7c3e-9f1~A-~12,'0x" prefix number))

(defun conforming-deletion-create! (connection now)
  "A new account that is deletion-pending and its operation, due at NOW. The operation's identifier."
  (with-write-transaction (connection)
    ;; an operation is never removed, so their number names the next one
    (let* ((number (1+ (query-value connection "SELECT count(*) FROM deletion_operations")))
           (subject (conforming-deletion-uuid "1" number))
           (id (conforming-deletion-uuid "2" number)))
      (store-account! connection :subject subject :login-name (format nil "person-~D" number)
                                 :state "deletion-pending")
      (deletion-add! connection :id id :subject subject :next-due now :created-at now
                                :participants '("archives" "gone"))
      id)))

(defun conforming-deletion-again! (connection now id)
  "DEL-06: an administrator resumes ID, which is blocked. The same operation goes on."
  (with-write-transaction (connection)
    (resume-deletion! connection :operation id :actor +store-subject+
                                 :event-id (conforming-deletion-event-id connection)
                                 :request-id +store-request-id+ :now now))
  id)

(defun conforming-deletion-event-id (connection)
  "An identifier for the next audit event."
  (conforming-deletion-uuid "3" (1+ (query-value connection "SELECT count(*) FROM audit_events"))))

(defun conforming-deletion-read (connection id)
  "The LEASE of the operation ID by the tests' own SQL, or NIL. Its failure count is the one that the next
charge goes to: the first unacknowledged participant of the build, or the finalization."
  (let ((row (first (query-rows connection
                                "SELECT state, attempts, lease_token, lease_expires_at_ms, lease_generation, process_recoveries, next_due_ms, coalesce((SELECT failures FROM deletion_participants WHERE operation = id AND participant = 'archives' AND status = 'unacknowledged'), finalization_failures) FROM deletion_operations WHERE id = ?"
                                id))))
    (when row
      (multiple-value-bind (state attempts token expires-at generation recoveries next-due failures)
          (values-list row)
        (konbini.lib.leases:make-lease
         :state (cdr (assoc state '(("pending" . :waiting) ("retry" . :waiting) ("leased" . :leased)
                                    ("blocked" . :ended) ("completed" . :ended))
                            :test #'string=))
         :attempt attempts :token token :expires-at-ms expires-at :generation generation
         :process-recoveries recoveries :failure-count failures :next-due-ms next-due)))))

(defun conforming-deletion-claimer ()
  "The CLAIM of an adapter. Each call has a token of its own."
  (let ((calls 0))
    (lambda (connection policy now generation)
      (with-write-transaction (connection)
        (claim-deletion! connection policy :build +conforming-deletion-build+
                                           :token (format nil "token-~D" (incf calls))
                                           :generation generation :now now
                                           :claims-open? (constantly t))))))

(defun conforming-deletion-recover! (connection policy now generation)
  (recover-deletions! connection policy :build +conforming-deletion-build+ :generation generation
                                        :now now))

(defun conforming-deletion-settle! (step participant)
  "The checkpoint of an adapter that STEP makes of PARTICIPANT."
  (lambda (connection policy now generation id token)
    (declare (ignore generation))
    (with-write-transaction (connection)
      (funcall step connection policy :operation id :participant participant :token token :now now))))

(defun conforming-deletion-fail! (connection policy now generation id token)
  "FAIL as the library names its outcomes: a blocked operation is at the end of its failures."
  (declare (ignore generation))
  (let ((outcome (with-write-transaction (connection)
                   (fail-deletion! connection policy :operation id :build +conforming-deletion-build+
                                                     :reason "database_unavailable" :token token
                                                     :now now))))
    (if (eq :blocked outcome) :terminal outcome)))

(defun conforming-deletion-release! (connection policy now generation id token)
  (declare (ignore generation))
  (with-write-transaction (connection)
    (release-deletion! connection policy :operation id :token token :now now)))

(defun conforming-deletion-complete! (connection policy now generation id token)
  "COMPLETE: the finalization, which is asked FIRST, so that it is its own look at the token that refuses
a stale one. It is not permitted while someone has not confirmed; then the participants do, and it is asked
again."
  (declare (ignore generation))
  (with-write-transaction (connection)
    (flet ((finalize! ()
             (finalize-deletion! connection policy
                                 :operation id :build +conforming-deletion-build+ :token token
                                 :event-id (conforming-deletion-event-id connection) :now now)))
      (let ((outcome (finalize!)))
        (cond ((eq :not-permitted outcome)
               (dolist (participant '("archives" "gone"))
                 (acknowledge-participant! connection policy :operation id :participant participant
                                                             :token token :now now))
               (finalize!))
              (t outcome))))))

(defun conforming-deletion-adapter ()
  "The deletion operations as a work table. The worker claims from no other, and it holds one lease at a
time."
  (konbini.lib.leases.conformance:make-lease-adapter
   :work "deletion operation" :registry (koseki-registry) :policy (conforming-deletion-policy)
   :beside '() :without '() :stating '(:one-held-lease)
   :create-item #'conforming-deletion-create! :again #'conforming-deletion-again!
   :read-lease #'conforming-deletion-read :claim (conforming-deletion-claimer)
   :recover #'conforming-deletion-recover! :complete #'conforming-deletion-complete!
   :checkpoint (conforming-deletion-settle! 'record-not-in-build! "gone")
   :renewing-checkpoint (conforming-deletion-settle! 'acknowledge-participant! "archives")
   :fail #'conforming-deletion-fail! :release #'conforming-deletion-release!))

(konbini.lib.test-support:define-conformance-run
    (konbini.lib.leases.conformance:lease-token-expiry-drain)
  :service "koseki" :adapter-label "deletion operation" :adapter (conforming-deletion-adapter))

(konbini.lib.test-support:define-conformance-run
    (konbini.lib.leases.conformance:lease-attempts-backoff)
  :service "koseki" :adapter-label "deletion operation" :adapter (conforming-deletion-adapter))

;; What the runs take on the adapter's word. A word more is an assertion less.
(define-test what-the-runs-of-the-lease-groups-take-as-stated
  (is equal '(:one-held-lease)
      (konbini.lib.leases.conformance:lease-waivers (conforming-deletion-adapter))))

(define-test the-service-runs-both-lease-groups-for-the-deletion-operation
  ;; Without one of them `make lint` has the finding conformance-run/suite-not-run
  ;; WATCHED: no run defined. And of the runs themselves: every expiry free; a release, and an
  ;; acknowledgement, that does not ask for the time; a second lease beside the first
  (is equal '(("koseki" "lease-token-expiry-drain" "deletion operation"))
      (conforming-runs "lease-token-expiry-drain"))
  (is equal '(("koseki" "lease-attempts-backoff" "deletion operation"))
      (conforming-runs "lease-attempts-backoff")))
