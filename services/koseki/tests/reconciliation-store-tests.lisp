(in-package #:konbini.service.koseki.tests)

;;;; Koseki's reconciliation port (WP38; ADR 0012, "Tombstone authority and reconciliation"; KAC-11,
;;;; KAC-12): src/reconciliation.lisp. The helpers are prefixed RECONCILIATION-.

(defun reconciliation-service (path &rest options)
  "A service on PATH, constructed and not started, in a build of +DELETION-BUILD+ at +STORE-NOW+."
  (apply #'service-of (slice-for path)
         ;; of two values of one key the first counts
         (append options (list :wall-clock (constantly +store-now+)
                               :deletion-participants +deletion-build+))))

(define-test an-account-in-any-state-and-a-tombstone-are-known
  ;; ADR 0012 AC 29: "An account in any state, disabled and deletion-pending included, is an account".
  ;; WATCHED: state = 'active' in the query; the tombstones not looked at; a subject given twice answered
  ;; twice
  (with-database (path)
    (with-connection (connection path)
      (dolist (row '((1 "hana" "active") (2 "ren" "disabled") (3 "nao" "deletion-pending")))
        (destructuring-bind (number login-name state) row
          (store-account! connection :subject (invariant-uuid number) :login-name login-name
                                     :state state)))
      (deletion-add! connection :subject (invariant-uuid 4) :state "completed" :participants '())
      (execute! connection
                "INSERT INTO tombstones (subject, operation, deleted_at_ms) VALUES (?, ?, 1)"
                (invariant-uuid 4) +deletion-id+)
      (is equal (list (invariant-uuid 5) (invariant-uuid 6))
          (unknown-subjects (reconciliation-service path) connection
                            (mapcar #'invariant-uuid '(6 1 2 3 4 5 6))))
      (is equal '() (unknown-subjects (reconciliation-service path) connection '())))))

(define-test the-pending-deletions-are-listed-with-what-was-acknowledged
  ;; ADR 0012, operation 2. WATCHED: every participant listed, whatever its status; the completed one listed
  (with-database (path)
    (with-connection (connection path)
      (is equal '() (list-pending-deletions (reconciliation-service path) connection))
      (dolist (row '((3 13 "pending") (1 11 "blocked" ("weather" "acknowledged" 0 5)
                                       ("archives" "acknowledged" 0 5) ("reader" "unacknowledged" 2)
                                       ("gone" "not_in_build" 0 5))
                     (2 12 "completed" ("archives" "acknowledged" 0 5))
                     (4 14 "retry" ("archives" "unacknowledged" 1))))
        (destructuring-bind (subject operation state &rest participants) row
          (deletion-add! connection :subject (invariant-uuid subject) :id (invariant-uuid operation)
                                    :state state :participants participants)))
      (is equal (list (list (invariant-uuid 1) (invariant-uuid 11) "archives" "weather")
                      (list (invariant-uuid 3) (invariant-uuid 13))
                      (list (invariant-uuid 4) (invariant-uuid 14)))
          (list-pending-deletions (reconciliation-service path) connection)))))

(define-test a-receipt-of-the-last-administrator-deletes-the-account-again
  ;; KAC-11; ADR 0012, step 1: "The last-administrator guard is not applied". WATCHED: the guard applied;
  ;; the trigger "administrator"
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection :permissions '("admin") :phc (history-phc 1))
      (let ((service (reconciliation-service path)))
        (is eq :readmitted (readmit-account-deletion! service connection :subject +store-subject+))
        (is eq :already-deleting
            (readmit-account-deletion! service connection :subject +store-subject+))
        (is eq :no-account
            (readmit-account-deletion! service connection :subject +store-other-subject+))
        (is equal '(("reconciliation" "pending"))
            (query-rows connection "SELECT requested_by, state FROM deletion_operations"))
        (is equal '(("deletion_readmitted" nil nil))
            (query-rows connection "SELECT kind, actor, request_id FROM audit_events"))))))

(define-test a-tombstone-for-nobodys-account-has-a-completed-operation-that-can-be-read
  ;; KAC-12; ADR 0012 AC 30; ADR 0014 AC 23. WATCHED: the operation of the receipt replaced by a new one;
  ;; the tombstone written beside an account
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection :state "disabled")
      (let ((service (reconciliation-service path))
            (subject (invariant-uuid 7)))
        (flet ((record! (subject operation)
                 (multiple-value-list
                  (record-tombstone! service connection :subject subject :operation operation))))
          (is equal (list :recorded +deletion-id+) (record! subject +deletion-id+))
          (is equal (list :already-recorded +deletion-id+) (record! subject (invariant-uuid 8)))
          (is equal '(:has-account nil) (record! +store-subject+ nil))
          (is equal (list +store-now+ +deletion-id+)
              (multiple-value-list (find-tombstone connection subject)))
          (is equal (list "completed" 0 0 0 nil nil nil +store-now+) (deletion-row connection))
          (is equal '(("tombstone_recorded" nil nil))
              (query-rows connection "SELECT kind, actor, request_id FROM audit_events"))
          ;; a receipt whose operation is no UUIDv7 is refused before anything is written, and not shown
          (true (replacement-silent-type-error?
                 (lambda () (record! (invariant-uuid 9) "canary-operation"))))
          (is = 1 (query-value connection "SELECT count(*) FROM tombstones")))))))

(define-test the-tombstones-are-listed-by-subject
  ;; ADR 0012, operation 1. WATCHED: the order of the rows, by operation
  (with-database (path)
    (with-connection (connection path)
      (dolist (row '((2 11) (1 12)))
        (destructuring-bind (subject operation) (mapcar #'invariant-uuid row)
          (deletion-add! connection :subject subject :id operation :state "completed"
                                    :participants '())
          (execute! connection
                    "INSERT INTO tombstones (subject, operation, deleted_at_ms) VALUES (?, ?, 1)"
                    subject operation)))
      (is equal (list (cons (invariant-uuid 1) (invariant-uuid 12))
                      (cons (invariant-uuid 2) (invariant-uuid 11)))
          (list-tombstones (reconciliation-service path) connection)))))

;;; Koseki in every state of one subject, Hana, beside Ada, an administrator who stays. Each state is made
;;; by the product's own steps, so that AUDIT finds nothing to begin with.

(alexandria:define-constant +reconciliation-receipt+ "0199d0c5-7a10-7c3e-9f10-2b8e6a4d1d77"
  :test #'string=
  :documentation "The operation that a receipt of Hana's names: one that Koseki does not know.")

(defun reconciliation-admit! (connection)
  "An administrator asks for the deletion of Hana: +DELETION-ID+, pending."
  (admission-request! connection))

(defun reconciliation-finish! (connection operation now)
  "What the worker does with OPERATION, which is due at NOW, to its end."
  (is equal operation (leased-claim! connection now))
  (with-write-transaction (connection)
    (dolist (participant +deletion-build+)
      (is eq :checkpointed
          (acknowledge-participant! connection (deletion-test-policy)
                                    :operation operation :participant participant
                                    :token +deletion-token+ :now now))))
  (is eq :completed (finalization! connection :operation operation :event-id (invariant-uuid 900)
                                              :now now)))

(defun reconciliation-arrange! (connection state)
  "Ada, and Hana in STATE, one of +RECONCILIATION-STATES+."
  (admission-account! connection (store-keys) 11 :subject +store-other-subject+ :login-name "ada"
                                                 :phc (history-phc 1))
  (unless (eq :nobody state)
    (admission-account! connection (store-keys) 1 :phc (history-phc 2)))
  (ecase state
    ((:nobody :active))
    (:disabled
     (with-write-transaction (connection)
       (is eq :disabled
           (set-account-state! connection :subject +store-subject+ :target :disabled :current? (constantly t)
                                          :actor +store-other-subject+ :event-id (invariant-uuid 901)
                                          :request-id nil :now +store-now+))))
    (:pending (reconciliation-admit! connection))
    (:leased (reconciliation-admit! connection) (leased-claim! connection +store-now+))
    (:retry (reconciliation-admit! connection) (leased-claim! connection +store-now+)
     (leased-fail! connection +store-now+))
    (:blocked (reconciliation-admit! connection) (leased-claim! connection +store-now+)
     (leased-fail! connection +store-now+ :policy (deletion-test-policy :limit 1)))
    (:deleted (reconciliation-admit! connection)
     (reconciliation-finish! connection +deletion-id+ +store-now+))))

(alexandria:define-constant +reconciliation-states+
    '(:nobody :active :disabled :pending :leased :retry :blocked :deleted)
  :test #'equal)

(defun reconciliation-violations (path)
  "The names of the invariants of AUDIT that the database at PATH breaks."
  (mapcar #'finding-name
          (remove :violation (verify-invariants path) :key #'finding-severity :test-not #'eq)))

(defmacro with-reconciliation ((path connection state) &body body)
  "BODY with CONNECTION to the database at PATH, as RECONCILIATION-ARRANGE! leaves it, which is sound."
  `(with-database (,path)
     (with-connection (,connection ,path)
       (reconciliation-arrange! ,connection ,state)
       (is equal '() (reconciliation-violations ,path) "~A" ,state)
       ,@body)))

(defun reconciliation-readmit! (path connection &optional (seed 5))
  "KAC-11 for Hana, by a service whose identifiers come from SEED. Its values as a list."
  (multiple-value-list
   (readmit-account-deletion! (reconciliation-service path :random-octets (make-fake-entropy seed))
                              connection :subject +store-subject+)))

(defun reconciliation-record! (path connection &optional (seed 6))
  "KAC-12 for Hana and her receipt, by a service whose identifiers come from SEED. Its values as a list."
  (multiple-value-list
   (record-tombstone! (reconciliation-service path :random-octets (make-fake-entropy seed))
                      connection :subject +store-subject+ :operation +reconciliation-receipt+)))

(define-test each-state-of-a-subject-has-its-outcome-and-a-repetition-writes-nothing
  ;; The state matrix of the model, columns KAC-11 and KAC-12. Each call twice, by two services, as two
  ;; starts are; AUDIT after each. WATCHED: a disabled account not admitted; a pending one admitted again;
  ;; the account not looked for before the tombstone; the event of a request
  (dolist (state +reconciliation-states+)
    (let* ((account? (not (member state '(:nobody :deleted))))
           (row (list (list #'reconciliation-readmit!
                            (case state
                              ((:active :disabled) '(:readmitted))
                              ((:nobody :deleted) '(:no-account))
                              (t '(:already-deleting)))
                            (if account? '(:already-deleting) '(:no-account)))
                      (list #'reconciliation-record!
                            (case state
                              (:nobody (list :recorded +reconciliation-receipt+))
                              (:deleted (list :already-recorded +deletion-id+))
                              (t '(:has-account nil)))
                            (case state
                              (:nobody (list :already-recorded +reconciliation-receipt+))
                              (:deleted (list :already-recorded +deletion-id+))
                              (t '(:has-account nil)))))))
      (dolist (entry row)
        (destructuring-bind (call! first second) entry
          (with-reconciliation (path connection state)
            (let ((before (admission-rows connection))
                  (writes? (member (first first) '(:readmitted :recorded))))
              (is equal first (funcall call! path connection) "~A" state)
              (is equal '() (reconciliation-violations path) "~A" state)
              (is eq (not writes?) (equalp before (admission-rows connection)) "~A" state)
              (let ((after (admission-rows connection)))
                (is equal second (funcall call! path connection 7) "~A, again" state)
                (is equalp after (admission-rows connection) "~A, again" state)
                (is equal '() (reconciliation-violations path) "~A, again" state)))))))))

(define-test a-subject-is-unknown-in-one-state-alone-and-in-none-after-a-repair
  ;; ADR 0012 AC 29. WATCHED: the tombstones not looked at
  (dolist (state +reconciliation-states+)
    (with-reconciliation (path connection state)
      (flet ((unknown () (unknown-subjects (reconciliation-service path) connection
                                           (list +store-subject+ +store-other-subject+))))
        (is equal (and (eq :nobody state) (list +store-subject+)) (unknown) "~A" state)
        (reconciliation-readmit! path connection)
        (reconciliation-record! path connection)
        (is equal '() (unknown) "~A" state)))))

;;; KAC-11

(define-test a-readmission-has-every-effect-of-an-admission-and-touches-no-other
  ;; KAC-11: "exactly those of KAC-07, with a new deletion operation ... and a deletion-re-admitted audit
  ;; event"; "no participant starts acknowledged". WATCHED: no participant given; the trigger
  ;; "administrator"; the event of a request
  (dolist (state '(:active :disabled))
    (with-reconciliation (path connection state)
      (let ((ada (admission-of connection +store-other-subject+))
            (events (length (store-audit-rows connection))))
        (is equal '(:readmitted) (reconciliation-readmit! path connection))
        (is equalp ada (admission-of connection +store-other-subject+))
        (let* ((operation (find-subject-deletion connection +store-subject+))
               (id (deletion-operation-id operation)))
          (true (uuidv7? id))
          (is equal (list "pending" 0 0 0 +store-now+ nil nil nil) (deletion-row connection id))
          (is eq :reconciliation (deletion-operation-trigger operation))
          (is = +store-now+ (deletion-operation-created-at operation))
          (is equal '(("archives" "unacknowledged" 0 nil) ("reader" "unacknowledged" 0 nil))
              (deletion-participant-rows connection id))
          (is equal (list (list "deletion_readmitted" "succeeded" +store-subject+ id nil nil
                                +store-now+))
              (nthcdr events (store-audit-rows connection)))
          (is equal '(("hana" "deletion-pending"))
              (query-rows connection "SELECT login_name, state FROM accounts WHERE subject = ?"
                          +store-subject+))
          (is = 0 (query-value connection "SELECT count(*) FROM account_permissions WHERE subject = ?"
                               +store-subject+))
          (dolist (table '("sessions" "api_tokens" "password_setup_tokens"))
            (is = 0 (query-value connection
                                 (format nil "SELECT count(*) FROM ~A WHERE subject = ? AND revoked_at_ms IS NULL" table)
                                 +store-subject+)
                "~A" table)))))))

(define-test the-readmission-of-the-last-counted-administrator-leaves-a-sound-database-without-one
  ;; ADR 0012, step 1: "The last-administrator guard is not applied, because the deletion already happened";
  ;; the state model, KAC-11 in "The last administrator". A request for the same is refused, and the
  ;; question of the start, which follows the pass, then warns. WATCHED: the guard applied
  (with-database (path)
    (with-connection (connection path)
      (admission-account! connection (store-keys) 1 :phc (history-phc 1))
      (is equal '(:last-admin nil) (admission-request! connection))
      (is eq :present (active-administrator-check connection))
      (is equal '(:readmitted) (reconciliation-readmit! path connection))
      (is eq :no-active-admin (active-administrator-check connection))
      (is equal '() (reconciliation-violations path)))))

(define-test a-readmitted-deletion-is-carried-to-its-end-and-its-receipt-then-changes-nothing
  ;; KAC-11, "Repeat"; the receipt keeps its own operation, and the tombstone names the new one.
  ;; WATCHED: the receipt's operation answered in the place of the stored one
  (with-reconciliation (path connection :active)
    (reconciliation-readmit! path connection)
    (let ((operation (deletion-operation-id (find-subject-deletion connection +store-subject+))))
      (false (string= +reconciliation-receipt+ operation))
      (reconciliation-finish! connection operation +store-now+)
      (is equal '() (reconciliation-violations path))
      (is equal (list (cons +store-subject+ operation))
          (list-tombstones (reconciliation-service path) connection))
      (let ((after (admission-rows connection)))
        (is equal '(:no-account) (reconciliation-readmit! path connection 8))
        (is equal (list :already-recorded operation) (reconciliation-record! path connection 9))
        (is equalp after (admission-rows connection))))))

(define-test a-readmission-while-the-clock-ran-ahead-waits-an-hour-at-most-once-it-is-set-back
  ;; MD-LIF-128: the due time is the clock's as it is. Each row: how far ahead the clock was, and whether
  ;; the work is due at once when it is set right. WATCHED: due a day later than the clock says
  (dolist (row (list (list (* 365 86400000) t) '(3600001 t) '(3600000 nil) '(1 nil) '(0 t)))
    (destructuring-bind (ahead due?) row
      (with-reconciliation (path connection :active)
        (let ((then (+ +store-now+ ahead)))
          (is eq :readmitted
              (readmit-account-deletion! (reconciliation-service path :wall-clock (constantly then))
                                         connection :subject +store-subject+))
          (let* ((operation (find-subject-deletion connection +store-subject+))
                 (id (deletion-operation-id operation)))
            (is = then (deletion-operation-next-due operation))
            (is eq due? (deletion-due? connection +store-now+) "~D" ahead)
            (true (deletion-due? connection then) "~D" ahead)
            (is equal '() (reconciliation-violations path) "~D" ahead)
            ;; and its end, at the time that is right, is sound too
            (reconciliation-finish! connection id (if due? +store-now+ then))
            (is equal '() (reconciliation-violations path) "~D" ahead)))))))

;;; KAC-12

(define-test a-recorded-tombstone-is-a-completed-operation-that-every-reader-finds-and-no-worker
  ;; KAC-12: "insert a tombstone holding the subject ID, a deletion operation ID, and now as completion
  ;; time; insert one deletion-operation row with that ID, in state completed, with the trigger
  ;; reconciliation, an empty participant snapshot, and the same completion time"; KAC-10; ADR 0014 AC 23.
  ;; WATCHED: the tombstone's time 0; the trigger "administrator"; the participants of the build written
  (with-reconciliation (path connection :nobody)
    (let ((ada (admission-of connection +store-other-subject+)))
      (reconciliation-record! path connection)
      (is equalp ada (admission-of connection +store-other-subject+)))
    (let ((found (find-deletion-operation connection +reconciliation-receipt+)))
      (is equal (list +store-subject+ :reconciliation :completed 0 0 0 nil nil nil
                      +store-now+ +store-now+ '())
          (mapcar (lambda (reader) (funcall reader found))
                  (list #'deletion-operation-subject #'deletion-operation-trigger
                        #'deletion-operation-state #'deletion-operation-attempts
                        #'deletion-operation-finalization-failures
                        #'deletion-operation-process-recoveries #'deletion-operation-next-due
                        #'deletion-operation-reason #'deletion-operation-lease-token
                        #'deletion-operation-created-at #'deletion-operation-completed-at
                        #'deletion-operation-participants))))
    (is equal (list +store-now+ +reconciliation-receipt+)
        (multiple-value-list (find-tombstone connection +store-subject+)))
    (is equal (list (list "tombstone_recorded" "succeeded" +store-subject+ +reconciliation-receipt+
                          nil nil +store-now+))
        (store-audit-rows connection))
    (is equal (list +reconciliation-receipt+)
        (mapcar #'deletion-operation-id
                (list-deletion-operations connection :state :completed :limit 5)))
    ;; an administrator who asks for the deletion is told of it, and a worker never sees it
    (is equal (list :existing-operation +reconciliation-receipt+) (admission-request! connection))
    (is eq nil (leased-claim! connection (+ +store-now+ 86400000)))
    (is equal '() (list-pending-deletions (reconciliation-service path) connection))))

(define-test a-tombstone-without-a-receipt-has-a-new-operation-of-the-service
  ;; "From purge-unknown-subjects there is no receipt, so the command supplies a new UUIDv7".
  ;; WATCHED: the event's identifier and the operation's the same one
  (with-reconciliation (path connection :nobody)
    (let* ((service (reconciliation-service path))
           (operations (mapcar (lambda (number)
                                 (multiple-value-bind (outcome operation)
                                     (record-tombstone! service connection
                                                        :subject (invariant-uuid number))
                                   (is eq :recorded outcome)
                                   operation))
                               '(71 72 73)))
           (events (mapcar #'first (query-rows connection "SELECT id FROM audit_events"))))
      (true (every #'uuidv7? operations))
      (is = 6 (length (remove-duplicates (append operations events) :test #'string=)))
      (is equal (mapcar (lambda (number operation) (cons (invariant-uuid number) operation))
                        '(71 72 73) operations)
          (list-tombstones service connection))
      (is equal '() (reconciliation-violations path)))))

(define-test a-receipt-whose-operation-is-no-uuidv7-is-refused-before-a-transaction-begins
  ;; Every reader of an operation requires one, and no command removes a tombstone: such a row would be
  ;; permanent. Another connection holds the write lock, so a refusal that came after the transaction had
  ;; begun would be a DATABASE-BUSY. WATCHED: the identifier asked inside the transaction; not asked at all
  (with-reconciliation (path connection :nobody)
    (let ((service (reconciliation-service path))
          (before (admission-rows connection)))
      (with-connection (rival path)
        (with-write-transaction (rival)
          (dolist (operation (list "" "canary" (string-upcase +reconciliation-receipt+)
                                   ;; of version 4; of another variant; too long
                                   "0199d0c5-7a10-4c3e-9f10-2b8e6a4d1d77"
                                   "0199d0c5-7a10-7c3e-1f10-2b8e6a4d1d77"
                                   (concatenate 'string +reconciliation-receipt+ "0")
                                   17 :canary))
            (true (replacement-silent-type-error?
                   (lambda () (record-tombstone! service connection :subject +store-subject+
                                                                    :operation operation)))
                  "~S" operation))))
      (is equalp before (admission-rows connection)))))

(define-test the-operation-of-another-subject-is-never-taken
  ;; Two receipts of one operation: a participant's defect. WATCHED: INSERT OR IGNORE of the operation
  (dolist (state '(:pending :deleted))
    (with-reconciliation (path connection state)
      (let ((before (admission-rows connection)))
        (fail (record-tombstone! (reconciliation-service path) connection
                                 :subject (invariant-uuid 71) :operation +deletion-id+)
            'konbini.lib.sqlite:database-error)
        (is equalp before (admission-rows connection) "~A" state)
        (is equal '() (reconciliation-violations path) "~A" state)))))

;;; One transaction each

(define-test a-repair-whose-any-write-fails-leaves-nothing-and-is-then-made-whole
  ;; WATCHED: no transaction around the writes of KAC-12
  (dolist (row (list (list :active #'reconciliation-readmit! '(:readmitted) +admission-writes+)
                     (list :nobody #'reconciliation-record!
                           (list :recorded +reconciliation-receipt+)
                           '("INSERT ON deletion_operations" "INSERT ON tombstones"
                             "INSERT ON audit_events"))))
    (destructuring-bind (state call! outcome writes) row
      (with-reconciliation (path connection state)
        (let ((before (admission-rows connection)))
          (dolist (write writes)
            (execute! connection (format nil "CREATE TRIGGER no_write BEFORE ~A BEGIN SELECT RAISE(ABORT, 'no'); END"
                                         write))
            (fail (funcall call! path connection) 'konbini.lib.sqlite:database-error)
            (execute! connection "DROP TRIGGER no_write")
            (is equalp before (admission-rows connection) "~A" write)
            (is equal '() (reconciliation-violations path) "~A" write))
          (is equal outcome (funcall call! path connection)))))))

(define-condition reconciliation-crash (error) ()
  (:documentation "The end of the process, as a test has it."))

(defun reconciliation-crashing (function)
  "Call FUNCTION, and end it as soon as its write transaction has committed."
  (worker-call-encapsulated
   'konbini.lib.sqlite:call-with-write-transaction 'reconciliation-crash
   (lambda (next &rest arguments)
     (apply next arguments)
     (error 'reconciliation-crash))
   function))

(define-test a-start-that-ends-after-the-commit-is-repeated-by-the-next-and-nothing-is-made-twice
  ;; WATCHED: a pending account admitted again; the tombstone that is there not looked for
  (dolist (row (list (list :active #'reconciliation-readmit! (constantly '(:already-deleting)))
                     (list :disabled #'reconciliation-readmit! (constantly '(:already-deleting)))
                     (list :nobody #'reconciliation-record!
                           (constantly (list :already-recorded +reconciliation-receipt+)))))
    (destructuring-bind (state call! again) row
      (with-reconciliation (path connection state)
        (let ((events (length (store-audit-rows connection))))
          (fail (reconciliation-crashing (lambda () (funcall call! path connection)))
              'reconciliation-crash)
          (is equal '() (reconciliation-violations path) "~A" state)
          ;; another process: a connection and a service of its own
          (with-connection (next path)
            (is equal (funcall again) (funcall call! path next 7) "~A" state))
          (is = 1 (query-value connection "SELECT count(*) FROM deletion_operations") "~A" state)
          (is = (1+ events) (length (store-audit-rows connection)) "~A" state)
          (is equal '() (reconciliation-violations path) "~A" state))))))

(define-test what-a-repair-rests-on-is-read-in-its-write-transaction-and-the-clock-once
  ;; WATCHED: the account read before the transaction; the clock read twice
  (dolist (row (list (list :active (lambda (service connection)
                                     (readmit-account-deletion! service connection
                                                                :subject +store-subject+)))
                     (list :nobody (lambda (service connection)
                                     (record-tombstone! service connection
                                                        :subject +store-subject+)))))
    (destructuring-bind (state call!) row
      (with-reconciliation (path connection state)
        (let ((inside '())
              (readings 0))
          (flet ((watch (next connection &rest arguments)
                   (push (konbini.lib.sqlite:connection-in-write-transaction? connection) inside)
                   (apply next connection arguments)))
            (worker-call-encapsulated
             'find-account 'reconciliation-watch #'watch
             (lambda ()
               (worker-call-encapsulated
                'find-tombstone 'reconciliation-watch #'watch
                (lambda ()
                  (funcall call! (reconciliation-service
                                  path :wall-clock (lambda () (+ +store-now+ (incf readings))))
                           connection))))))
          (true inside "~A" state)
          (true (every #'identity inside) "~A" state)
          (is = 1 readings "~A" state))))))

;;; The readers

(define-test the-three-readers-write-nothing-and-answer-in-every-state
  ;; On a connection that can only read, while another holds the write lock. WATCHED: a write
  ;; transaction around the reading
  (dolist (state +reconciliation-states+)
    (with-reconciliation (path connection state)
      (let ((service (reconciliation-service path)))
        (with-connection (reader path :verifier)
          (with-write-transaction (connection)
            (is equal (and (eq :deleted state) (list (cons +store-subject+ +deletion-id+)))
                (list-tombstones service reader) "~A" state)
            (is equal (and (member state '(:pending :leased :retry :blocked))
                           (list (list +store-subject+ +deletion-id+)))
                (list-pending-deletions service reader) "~A" state)
            (is equal (and (eq :nobody state) (list +store-subject+))
                (unknown-subjects service reader (list +store-subject+)) "~A" state)))))))

(define-test any-number-of-subjects-is-asked-about-at-once-and-the-list-is-left-as-it-was
  ;; 40 000, in no order, is above the number of parameters that one statement of SQLite can have.
  ;; 2 000 of them have an account. WATCHED: the argument sorted in its place; the answer in another order; the
  ;; subjects that Koseki knows read up to the 500th
  (with-reconciliation (path connection :nobody)
    (let* ((subjects (append (mapcar (lambda (index) (invariant-uuid (+ 10000 (mod (* 7919 index) 40000))))
                                     (alexandria:iota 40000))
                             (list +store-other-subject+)))
           (known (mapcar (lambda (index) (invariant-uuid (+ 10000 (* 20 index)))) (alexandria:iota 2000)))
           (given (copy-list subjects)))
      (with-write-transaction (connection)
        (dolist (subject known)
          (store-account! connection :subject subject :login-name subject)))
      (is equal (sort (set-difference (butlast subjects) known :test #'equal) #'string<)
          (unknown-subjects (reconciliation-service path) connection given))
      (is equal subjects given))))

;;; What is told

(define-test no-repair-tells-a-name-and-none-writes-to-the-log
  ;; Identifiers only. WATCHED: an event of the log with the login name
  (with-database (path)
    (with-connection (connection path)
      (finalization-person! connection +store-subject+ +finalization-login-name+
                            +finalization-display-name+ (history-phc 1) +finalization-label+ 200 "active")
      (let* ((recorder (make-log-recorder))
             (service (reconciliation-service path :log-event (recorder-function recorder))))
        (is eq :readmitted (readmit-account-deletion! service connection :subject +store-subject+))
        (is eq :recorded (record-tombstone! service connection :subject (invariant-uuid 71)))
        (is equal '() (recorded-events recorder))
        (let ((written (admission-text
                        (remove-if-not (lambda (entry)
                                         (member (first entry)
                                                 '("audit_events" "deletion_operations"
                                                   "deletion_participants" "tombstones")
                                                 :test #'string=))
                                       (admission-rows connection)))))
          (true (search +store-subject+ written))
          (false (search "canary" written :test #'char-equal)))))))

(define-test an-argument-of-the-port-is-refused-and-not-shown-and-nothing-is-written
  ;; WATCHED: the subjects asked with LIST, so that a dotted one reaches DOLIST, whose condition holds it
  (with-reconciliation (path connection :active)
    (let ((service (reconciliation-service path))
          (before (admission-rows connection)))
      (redaction-each
        (list-tombstones m connection) (list-tombstones service m)
        (list-pending-deletions m connection) (list-pending-deletions service m)
        (readmit-account-deletion! m connection :subject +store-subject+)
        (readmit-account-deletion! service m :subject +store-subject+)
        (readmit-account-deletion! service connection :subject m)
        (readmit-account-deletion! service connection)
        (record-tombstone! m connection :subject (invariant-uuid 71))
        (record-tombstone! service m :subject (invariant-uuid 71))
        (record-tombstone! service connection :subject m)
        (record-tombstone! service connection)
        (record-tombstone! service connection :subject (invariant-uuid 71) :operation m)
        (unknown-subjects m connection '()) (unknown-subjects service m '())
        (unknown-subjects service connection m) (unknown-subjects service connection w)
        (unknown-subjects service connection (cons +store-subject+ m)))
      (is equalp before (admission-rows connection)))))

(define-test a-subject-of-an-audit-event-alone-is-unknown
  ;; ADR 0012: "unknown" is no account and no tombstone. The log names people who are neither, and their data
  ;; has to be found. WATCHED: a subject of an audit event counted as known
  (with-database (path)
    (with-connection (connection path)
      (execute! connection
                "INSERT INTO audit_events VALUES (?, 'deletion_finalized', 'succeeded', ?, ?, NULL, NULL, 1)"
                (invariant-uuid 50) (invariant-uuid 7) (invariant-uuid 8))
      (is equal (list (invariant-uuid 7))
          (unknown-subjects (reconciliation-service path) connection (list (invariant-uuid 7)))))))
