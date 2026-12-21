;;;; The deletion worker, one transaction per step. Source: the Koseki account
;;;; state model, "Deletion worker and policy", DEL-02, DEL-03, DEL-05, DEL-08
;;;; and the port-result table. Leases, heartbeats, retries and deadlines are
;;;; left out (INTERFACES.org); a lease guard is read as "pending".
;;;;
;;;; MEMORY is NIL, or a plist made of strings and keywords only:
;;;;   (:operation ID)                              holding a claimed operation
;;;;   (:operation ID :participant P :result R :receipt RECEIPT)
;;;;                                                holding an unrecorded result

(in-package #:deletion-fence)

(declaim (ftype function worker-step!))

(defun %claim-step! (env)
  "Memory NIL: the pending operation with the lowest ID, claimed (DEL-02)."
  (with-db (db (koseki-path env))
    (let ((pending (first (koseki-pending-operations db))))
      (cond ((null pending) (values nil :idle))
            (t (let ((operation (first pending)))
                 (ecase (koseki-claim! db operation (env-build env))
                   (:claimed (values (list :operation operation) :claimed))
                   ;; Not reachable: it was pending in the read just above and
                   ;; nothing else writes between the read and the claim in one
                   ;; process. If it happens, the next call looks again.
                   (:not-pending (values nil :recorded)))))))))

(defun %record-step! (env memory)
  "Memory holds a result: record it (DEL-03, DEL-05)."
  (destructuring-bind (&key operation participant result receipt) memory
    (let ((outcome (with-db (db (koseki-path env))
                     (koseki-record-result! db operation participant result receipt))))
      ;; JUDGEMENT: the model has no line for a refused record. A refusal means
      ;; the operation or the snapshot changed under the worker, so the result
      ;; is dropped and the operation is kept; the next call reads it as
      ;; stored. The call reports :recorded (a record step was made), because
      ;; :idle would claim nothing is due.
      (ecase outcome
        ((:recorded :no-op :refused)
         (values (list :operation operation) :recorded))))))

(defun %first-unsettled (operation)
  "The first participant in ascending order that is neither acknowledged nor
recorded not-in-build."
  (first (find :unacknowledged (fifth operation) :key #'second)))

(defun %operation-step! (env memory)
  "Memory holds a claimed operation, no result: call, or finalize."
  (let* ((id (getf memory :operation))
         (decision
           ;; One connection for the read, and for the finalization when that is
           ;; the decision. It is closed before any port call.
           (with-db (db (koseki-path env))
             (let* ((operation (koseki-operation db id))
                    (participant (and operation (eq (third operation) :pending)
                                      (%first-unsettled operation))))
               (cond ((or (null operation) (not (eq (third operation) :pending)))
                      (list :let-go))
                     (participant
                      (list :call participant (second operation)))
                     (t
                      (list :finalized (koseki-finalize! db id (env-build env)))))))))
    (ecase (first decision)
      (:let-go
       ;; The operation is gone or no longer pending (finalized elsewhere).
       ;; Nothing was written, so this call may go on to claim the next one.
       (worker-step! env nil))
      (:call
       (destructuring-bind (participant subject) (rest decision)
         ;; No Koseki connection is open here.
         (multiple-value-bind (result receipt) (port-purge env participant subject id)
           (values (list :operation id :participant participant
                         :result result :receipt receipt)
                   :called))))
      (:finalized
       (ecase (second decision)
         (:completed (values nil :finalized))
         ;; The guard failed with no unsettled participant: a participant
         ;; recorded not-in-build is in the build again (DEL-08 clause 2).
         ;; JUDGEMENT: the model does not say what the worker does. It lets go
         ;; of the operation (memory NIL) and reports :recorded, as a step that
         ;; only looked. The next call claims the lowest pending operation, and
         ;; the claim (DEL-02) sets the participant back to unacknowledged, so
         ;; the next round calls it. This cannot repeat for ever: the claim
         ;; changes the stored state that made the guard fail.
         (:not-ready (values nil :recorded))
         (:not-pending (values nil :recorded)))))))

(defun worker-step! (env memory)
  "One step of the deletion worker: (values new-memory did). At most one
transaction on one database."
  (cond ((null memory) (%claim-step! env))
        ((getf memory :result) (%record-step! env memory))
        (t (%operation-step! env memory))))

;;; Examples.

(defun run-worker (env memory &key (limit 40) (crash-after nil))
  "Call WORKER-STEP! until it says :idle; returns (values dids memory). With
CRASH-AFTER (a number of steps) the memory is lost after that many steps."
  (nlet again ((memory memory) (dids '()) (count 0))
    (cond ((>= count limit) (values (nreverse dids) memory))
          (t (multiple-value-bind (new did) (worker-step! env memory)
               (cond ((eq did :idle) (values (nreverse (cons did dids)) new))
                     (t (again (if (eql (1+ count) crash-after) nil new)
                               (cons did dids)
                               (1+ count)))))))))

(defun world! (env &key (subjects '("a" "b")) (files '("archives" "reader")))
  "Koseki holds SUBJECTS, active; each participant of FILES has a file with a
row for every subject. Returns nothing."
  (koseki-create-file! env)
  (with-db (db (koseki-path env))
    (dolist (subject subjects) (koseki-provision! db subject)))
  (dolist (participant files)
    (participant-create-file! env participant)
    (with-db (db (participant-path env participant))
      (dolist (subject subjects) (participant-write! db subject "x")))))

(defun admit! (env subject &optional (participants *participants*))
  (with-db (db (koseki-path env))
    (let ((operation (next-operation-id! env)))
      (koseki-admit-deletion! db subject operation participants "administrator")
      operation)))

(defun koseki-statuses (env operation)
  (with-db (db (koseki-path env)) (fifth (koseki-operation db operation))))

(defun koseki-state-of (env subject)
  (with-db (db (koseki-path env)) (koseki-account-state db subject)))

(defun koseki-tombstones-of (env)
  (with-db (db (koseki-path env)) (koseki-tombstones db)))

(define-example "worker" "DEL-08" "a full deletion with two participants, step by step"
  (world! env)
  (let ((operation (admit! env "a")))
    (let ((memory nil) (dids '()))
      (dotimes (i 7)
        (multiple-value-bind (new did) (worker-step! env memory)
          (setf memory new)
          (push did dids)))
      (expect (equal (nreverse dids)
                     '(:claimed :called :recorded :called :recorded :finalized :idle)))
      (expect (null memory)))
    (expect (equal (port-data-subjects env "archives") '("b")))
    (expect (equal (port-data-subjects env "reader") '("b")))
    (expect (equal (port-receipts env "archives") (list (list "a" operation))))
    (expect (equal (port-receipts env "reader") (list (list "a" operation))))
    (expect (equal (koseki-tombstones-of env) (list (list "a" operation))))
    (expect (eq (koseki-state-of env "a") :deleted))
    (expect (eq (koseki-state-of env "b") :active))
    (expect (equal (koseki-statuses env operation)
                   '(("archives" :acknowledged) ("reader" :acknowledged))))))

(define-example "worker" "DEL-03" "one step is one transaction: after :called the receipt exists and Koseki does not know"
  (world! env)
  (let ((operation (admit! env "a")))
    (multiple-value-bind (memory did) (worker-step! env nil)
      (expect (eq did :claimed))
      (multiple-value-bind (memory did) (worker-step! env memory)
        (expect (eq did :called))
        (expect (equal (port-receipts env "archives") (list (list "a" operation))))
        (expect (equal (port-data-subjects env "archives") '("b")))
        (expect (equal (koseki-statuses env operation)
                       '(("archives" :unacknowledged) ("reader" :unacknowledged))))
        (multiple-value-bind (memory did) (worker-step! env memory)
          (expect (eq did :recorded))
          (expect (equal (koseki-statuses env operation)
                         '(("archives" :acknowledged) ("reader" :unacknowledged))))
          (expect (null (port-receipts env "reader")))
          (expect (equal (port-data-subjects env "reader") '("a" "b")))
          (expect memory))))))

(define-example "worker" "DEL-03" "a crash after :called loses the result; the next call gives already-purged and the deletion completes"
  (world! env)
  (let ((operation (admit! env "a")))
    (let ((memory (worker-step! env nil)))
      (setf memory (worker-step! env memory))
      (expect (getf memory :result))
      (expect (eq (getf memory :result) :purged))
      ;; the crash: memory is NIL
      (multiple-value-bind (dids) (run-worker env nil)
        ;; claim again, archives called again (already-purged), and so on
        (expect (equal dids '(:claimed :called :recorded :called :recorded :finalized :idle)))))
    (expect (equal (port-receipts env "archives") (list (list "a" operation))))
    (expect (eq (koseki-state-of env "a") :deleted))
    (expect (equal (port-data-subjects env "archives") '("b")))))

(define-example "worker" "DEL-03" "the repeated call after a crash is already-purged and the receipt keeps its operation"
  (world! env)
  (let ((operation (admit! env "a")))
    (let* ((memory (worker-step! env nil))
           (memory (worker-step! env memory)))
      (expect (eq (getf memory :result) :purged))
      (multiple-value-bind (memory) (worker-step! env nil)
        (expect (equal memory (list :operation operation)))
        (let ((memory (worker-step! env memory)))
          (expect (eq (getf memory :result) :already-purged))
          (expect (equal (getf memory :receipt) (list "a" operation))))))))

(define-example "worker" "DEL-08" "a crash after every step, at every point, still ends in a completed deletion"
  (declare (ignorable env))
  (dotimes (crash 8)
    (let ((directory (merge-pathnames (format nil "crash-~D/" crash)
                                      (env-directory env))))
      (ensure-directories-exist directory)
      (let ((env (make-env :directory directory)))
        (world! env)
        (let ((operation (admit! env "a")))
          (multiple-value-bind (dids memory) (run-worker env nil :crash-after (1+ crash))
            (declare (ignore memory))
            (expect (eq (car (last dids)) :idle)))
          (expect (eq (koseki-state-of env "a") :deleted))
          (expect (equal (koseki-tombstones-of env) (list (list "a" operation))))
          (expect (equal (port-receipts env "archives") (list (list "a" operation))))
          (expect (equal (port-receipts env "reader") (list (list "a" operation))))
          (expect (equal (port-data-subjects env "archives") '("b")))
          (expect (equal (port-data-subjects env "reader") '("b"))))))))

(define-example "worker" "DEL-03" "a participant whose file is absent is acknowledged with no data, and nothing is created"
  (world! env :files '("reader"))
  (let ((operation (admit! env "a")))
    (expect (equal (run-worker env nil)
                   '(:claimed :called :recorded :called :recorded :finalized :idle)))
    (expect (not (probe-file (participant-path env "archives"))))
    (expect (null (port-receipts env "archives")))
    (expect (equal (koseki-statuses env operation)
                   '(("archives" :acknowledged) ("reader" :acknowledged))))
    (expect (equal (port-receipts env "reader") (list (list "a" operation))))
    (expect (eq (koseki-state-of env "a") :deleted))))

(define-example "worker" "DEL-05" "a participant dropped from the build before the call is recorded not-in-build, the deletion finalizes, its rows stay"
  (world! env)
  (let ((operation (admit! env "a")))
    (setf (env-build env) '("archives"))
    (expect (equal (run-worker env nil)
                   '(:claimed :called :recorded :called :recorded :finalized :idle)))
    (expect (equal (koseki-statuses env operation)
                   '(("archives" :acknowledged) ("reader" :not-in-build))))
    (expect (equal (port-data-subjects env "reader") '("a" "b")))
    (expect (null (port-receipts env "reader")))
    (expect (equal (port-data-subjects env "archives") '("b")))
    (expect (eq (koseki-state-of env "a") :deleted))))

(define-example "worker" "DEL-02" "dropped, then added back while pending: the next claim resets it and it is purged before finalization"
  (world! env)
  (let ((operation (admit! env "a")))
    (setf (env-build env) '("archives"))
    ;; claim, archives called and recorded, reader called and recorded
    ;; not-in-build; stop before the finalization
    (let ((memory nil))
      (dotimes (i 5)
        (setf memory (worker-step! env memory)))
      (expect (equal (koseki-statuses env operation)
                     '(("archives" :acknowledged) ("reader" :not-in-build))))
      (setf (env-build env) '("archives" "reader"))
      ;; the guard refuses: the build contains a participant that is not acknowledged
      (multiple-value-bind (memory did) (worker-step! env memory)
        (expect (eq did :recorded))
        (expect (null memory))
        (expect (eq (koseki-state-of env "a") :deletion-pending))
        (expect (equal (port-data-subjects env "reader") '("a" "b")))
        (expect (equal (run-worker env memory)
                       '(:claimed :called :recorded :finalized :idle)))))
    (expect (equal (port-receipts env "reader") (list (list "a" operation))))
    (expect (equal (port-data-subjects env "reader") '("b")))
    (expect (eq (koseki-state-of env "a") :deleted))))

(define-example "worker" "DEL-02" "two pending operations: the lowest ID first"
  (world! env)
  (let* ((first-operation (admit! env "b"))
         (second-operation (admit! env "a")))
    (expect (string< first-operation second-operation))
    (multiple-value-bind (memory did) (worker-step! env nil)
      (expect (eq did :claimed))
      (expect (equal memory (list :operation first-operation))))
    (expect (equal (run-worker env nil)
                   '(:claimed :called :recorded :called :recorded :finalized
                     :claimed :called :recorded :called :recorded :finalized :idle)))
    (expect (equal (koseki-tombstones-of env)
                   (list (list "a" second-operation) (list "b" first-operation))))))

(define-example "worker" "DEL-02" "nothing pending: :idle, memory stays NIL, nothing is written"
  (world! env)
  (multiple-value-bind (memory did) (worker-step! env nil)
    (expect (null memory))
    (expect (eq did :idle)))
  (expect (null (koseki-tombstones-of env)))
  (expect (eq (koseki-state-of env "a") :active)))

(define-example "worker" "DEL-03" "a result that Koseki refuses is dropped, and the deletion still completes"
  (world! env)
  (let ((operation (admit! env "a")))
    (let* ((memory (worker-step! env nil))
           (memory (worker-step! env memory)))
      ;; the operation finalizes elsewhere while the worker holds the result
      (with-db (db (koseki-path env))
        (run! db "update operations set state = 'completed' where id = ?" operation))
      (multiple-value-bind (memory did) (worker-step! env memory)
        (expect (eq did :recorded))
        (expect (equal memory (list :operation operation)))
        (expect (equal (koseki-statuses env operation)
                       '(("archives" :unacknowledged) ("reader" :unacknowledged))))
        ;; the operation is no longer pending: let go, nothing else is due
        (multiple-value-bind (memory did) (worker-step! env memory)
          (expect (null memory))
          (expect (eq did :idle)))))))
