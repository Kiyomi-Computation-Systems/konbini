(in-package #:konbini.service.koseki.tests)

;;;; Rows of deletions for the tests of WP34 to WP37, written by the tests' own SQL, so that a test of
;;;; one step needs no other step to be built. Every helper is prefixed DELETION-. The policy is made
;;;; with the library, for the same reason.

(alexandria:define-constant +deletion-id+ "0199d0c5-7a10-7c3e-9f10-2b8e6a4d1d01" :test #'string=
  :documentation "The identifier of the deletion operation of a test.")

(alexandria:define-constant +deletion-token+ "the-token-of-a-test" :test #'string=)

(alexandria:define-constant +deletion-build+ '("archives" "reader") :test #'equal
  :documentation "The participants of the build of a test, two.")

(defun deletion-test-policy (&key (limit 10) (free-recovery-limit 2))
  "What DELETION-POLICY is to make of the defaults of the configuration, or of another limit."
  (konbini.lib.leases:make-lease-policy
   :lease-seconds 300 :charging-mode :failures :limit limit :backoff-base-seconds 60
   :backoff-cap-seconds 3600 :free-recovery-limit free-recovery-limit))

(defun deletion-add! (connection &key (id +deletion-id+) (subject +store-subject+)
                                   (trigger "owner") (state "pending") (attempts 0)
                                   (finalization-failures 0) (process-recoveries 0)
                                   (next-due (and (member state '("pending" "retry") :test #'string=)
                                                  +store-now+))
                                   (reason (and (string= "blocked" state) "database_unavailable"))
                                   (created-at +store-now+)
                                   (completed-at (and (string= "completed" state) created-at))
                                   (participants +deletion-build+))
  "The row of a deletion operation that is not leased, and one for each of PARTICIPANTS: an identifier,
which is unacknowledged without a failure, or (ID STATUS FAILURES SETTLED-AT)."
  (execute! connection
            "INSERT INTO deletion_operations (id, subject, requested_by, state, attempts, finalization_failures, process_recoveries, next_due_ms, reason, created_at_ms, completed_at_ms) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
            id subject trigger state attempts finalization-failures process-recoveries next-due reason
            created-at completed-at)
  (dolist (participant participants)
    (destructuring-bind (name &optional (status "unacknowledged") (failures 0) settled-at)
        (alexandria:ensure-list participant)
      (execute! connection
                "INSERT INTO deletion_participants (operation, participant, status, failures, settled_at_ms) VALUES (?, ?, ?, ?, ?)"
                id name status failures settled-at))))

(defun deletion-lease! (connection &key (id +deletion-id+) (token +deletion-token+)
                                     (expires-at (+ +store-now+ 300000))
                                     (generation "generation-1"))
  "Lease the operation ID, as a claim does, by the tests' own SQL."
  (execute! connection
            "UPDATE deletion_operations SET state = 'leased', attempts = attempts + 1, next_due_ms = NULL, reason = NULL, lease_token = ?, lease_expires_at_ms = ?, lease_generation = ? WHERE id = ?"
            token expires-at generation id))

(defun deletion-row (connection &optional (id +deletion-id+))
  "(STATE ATTEMPTS FINALIZATION-FAILURES PROCESS-RECOVERIES NEXT-DUE REASON LEASE-TOKEN COMPLETED-AT) of the
operation ID, or NIL."
  (first (query-rows connection
                     "SELECT state, attempts, finalization_failures, process_recoveries, next_due_ms, reason, lease_token, completed_at_ms FROM deletion_operations WHERE id = ?"
                     id)))

(defun deletion-participant-rows (connection &optional (id +deletion-id+))
  "(PARTICIPANT STATUS FAILURES SETTLED-AT) of each participant of the operation ID, ascending."
  (query-rows connection
              "SELECT participant, status, failures, settled_at_ms FROM deletion_participants WHERE operation = ? ORDER BY participant"
              id))

(defmacro with-deletion-database ((connection) &body body)
  "BODY with CONNECTION, of a worker, to a new database whose one account, Hana's, is deletion-pending."
  (alexandria:with-gensyms (path)
    `(with-database (,path)
       (with-connection (,connection ,path)
         (store-account! ,connection :state "deletion-pending")
         ,@body))))

(defun deletion-table (connection table)
  "Every row of TABLE, for a test that says that nothing has changed."
  (query-rows connection (format nil "SELECT * FROM ~A ORDER BY 1, 2" table)))
