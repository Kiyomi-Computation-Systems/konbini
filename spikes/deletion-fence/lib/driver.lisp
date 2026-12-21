;;;; The driver: a world of three database files, the events that can happen
;;;; to it, an exploration of every event sequence up to a length, and the
;;;; checks made after each sequence.
;;;;
;;;; The checks read the tables with their own SQL. They call none of the
;;;; functions under test to decide what is true.

(in-package #:deletion-fence)

(defparameter *subjects* '("a" "b"))

(defparameter *databases* '("koseki" "archives" "reader"))

(defvar *victims* '("a")
  "The subjects whose deletion is requested and who write. The other subject
is the live account beside them: nothing is ever asked of it.")

(defparameter *default-depth* 5)

(defparameter *alphabet* '(:core :partial-start :flight :build :file :operator :disable)
  "The event groups an exploration uses. :CORE is deletion requests, worker
steps, plain writes, crashes, completed starts and restores.")

(defparameter *step-cap* 40
  "More reconciliation or worker steps than this in one go is 'does not
finish'.")

;;; The world.

(defstruct (world (:copier nil))
  "PHASE is :STOPPED or :RUNNING. MEMORY is the deletion worker's, and FLIGHT
a write that passed authentication and the first fence check and has not run
its transaction: (subject participant). Both are lost in a crash. BACKUPS maps
a database name to the distinct contents it has had, each (key . bytes).

The rest is the driver's own ledger of what was asked for. It is written
from the driver's events, never from what the code under test stored.
REQUESTED: the subjects whose deletion the driver asked for and Koseki
answered as admitted, and the subjects the driver itself found unknown when
it ran purge-unknown-subjects. Only these may ever become deletion-pending,
tombstoned or purged. COMPLETED: those of them that have had a tombstone.
FORGOTTEN: those of them whose deletion Koseki knew and a restore of Koseki's
database took away, until Koseki knows it again."
  (env nil :read-only t)
  (phase :stopped)
  (memory nil)
  (flight nil)
  (backups '())
  (requested '())
  (completed '())
  (forgotten '()))

(defun database-path (world database)
  (if (string= database "koseki")
      (koseki-path (world-env world))
      (participant-path (world-env world) database)))

(defun database-tables (database)
  (if (string= database "koseki")
      '("accounts" "operations" "operation_participants" "tombstones")
      '("data" "receipts")))

(defun content-key (world database)
  (prin1-to-string (table-content (database-path world database)
                                  (database-tables database))))

;;; The driver's own reads.

(defun raw (world database sql &rest parameters)
  "Rows of SQL in DATABASE; NIL when its file is absent."
  (let ((path (database-path world database)))
    (when (probe-file path)
      (with-db (db path) (apply #'rows db sql parameters)))))

(defun file? (world database)
  (and (probe-file (database-path world database)) t))

(defun covered-participants (world)
  "The participants a start reconciles: in the build, with a file."
  (remove-if-not (lambda (participant)
                   (and (in-build? (world-env world) participant)
                        (file? world participant)))
                 *participants*))

(defun data-of (world participant)
  "Every data row of PARTICIPANT as (subject payload)."
  (raw world participant "select subject, payload from data order by 1, 2"))

(defun rows-of (world participant subject)
  (raw world participant "select payload from data where subject = ? order by 1" subject))

(defun receipt? (world participant subject)
  (and (raw world participant "select 1 from receipts where subject = ?" subject) t))

(defun tombstoned (world)
  (mapcar #'first (raw world "koseki" "select subject from tombstones order by 1")))

(defun account-state (world subject)
  "\"active\", \"disabled\", \"deletion-pending\", or NIL."
  (first (first (raw world "koseki" "select state from accounts where subject = ?" subject))))

(defun pending-accounts (world)
  (mapcar #'first (raw world "koseki" "select subject from accounts
                                         where state = 'deletion-pending' order by 1")))

(defun unknown-with-data (world)
  "The subjects with rows in a covered participant that Koseki has no account
and no tombstone for."
  (remove-if-not (lambda (subject)
                   (and (null (account-state world subject))
                        (not (member subject (tombstoned world) :test #'string=))
                        (some (lambda (participant) (rows-of world participant subject))
                              (covered-participants world))))
                 *subjects*))

(defun open-operations (world)
  (mapcar #'first (raw world "koseki" "select id from operations
                                         where state <> 'completed' order by 1")))

;;; What really happened.

(defun known-deleted? (world subject)
  "Koseki holds SUBJECT as deleted or deletion-pending."
  (or (and (member subject (tombstoned world) :test #'string=) t)
      (equal (account-state world subject) "deletion-pending")))

(defun requested? (world subject)
  (and (member subject (world-requested world) :test #'string=) t))

(defun note-history! (world)
  "Bring COMPLETED, FORGOTTEN and BACKUPS up to date with the files."
  (let ((dead (tombstoned world)))
    (setf (world-completed world)
          (union (world-completed world)
                 (remove-if-not (lambda (subject) (requested? world subject)) dead)
                 :test #'string=)
          (world-forgotten world)
          (remove-if (lambda (subject) (known-deleted? world subject))
                     (world-forgotten world))))
  (dolist (database *databases*)
    (when (file? world database)
      (let ((key (content-key world database))
            (known (assoc database (world-backups world) :test #'string=)))
        (unless (member key (rest known) :key #'car :test #'string=)
          (setf (world-backups world)
                (acons database
                       (append (rest known)
                               (list (cons key (file-bytes (database-path world database)))))
                       (remove known (world-backups world)))))))))

(defun capture (world)
  "Everything needed to put WORLD back as it is now."
  (let ((env (world-env world)))
    (list (world-phase world) (world-memory world) (world-flight world)
          (copy-list (env-build env)) (env-next-id env)
          (mapcar (lambda (database) (file-bytes (database-path world database))) *databases*)
          (world-backups world) (world-requested world) (world-completed world)
          (world-forgotten world))))

(defun reinstate! (world saved)
  (destructuring-bind (phase memory flight build next-id files backups requested completed
                       forgotten)
      saved
    (let ((env (world-env world)))
      (setf (world-phase world) phase
            (world-memory world) memory
            (world-flight world) flight
            (env-build env) build
            (env-next-id env) next-id
            (world-backups world) backups
            (world-requested world) requested
            (world-completed world) completed
            (world-forgotten world) forgotten))
    (mapc (lambda (database bytes) (put-file-bytes! (database-path world database) bytes))
          *databases* files)
    world))

;;; The state key. Two worlds with the same key behave the same from here
;;; on, so a sequence that reaches a key seen before need not be continued.
;;; Operation IDs are opaque and only their order matters, so they are
;;; renamed by rank.

(defun operation-ids-in (string)
  (nlet scan ((start 0) (found '()))
    (let ((at (search "op-" string :start2 start)))
      (if (null at)
          (sort (remove-duplicates found :test #'string=) #'string<)
          (scan (+ at 7) (cons (subseq string at (+ at 7)) found))))))

(defun rank-operation-ids (string)
  (let ((ids (operation-ids-in string)))
    (with-output-to-string (out)
      (nlet copy ((start 0))
        (let ((at (search "op-" string :start2 start)))
          (cond ((null at) (write-string string out :start start))
                (t (write-string string out :start start :end at)
                   (format out "op#~D" (position (subseq string at (+ at 7)) ids
                                                  :test #'string=))
                   (copy (+ at 7)))))))))

(defun state-key (world)
  (rank-operation-ids
   (let ((*print-pretty* nil))
     (prin1-to-string
      (list (world-phase world) (world-memory world) (world-flight world)
            (env-build (world-env world))
            (mapcar (lambda (database) (content-key world database)) *databases*)
            (mapcar (lambda (database)
                      (sort (mapcar #'car (rest (assoc database (world-backups world)
                                                       :test #'string=)))
                            #'string<))
                    *databases*)
            (sort (copy-list (world-requested world)) #'string<)
            (sort (copy-list (world-completed world)) #'string<)
            (sort (copy-list (world-forgotten world)) #'string<))))))

;;; The start of every exploration.

(defun build-world (env &key absent)
  "Koseki with accounts a and b, made one at a time so that a backup exists
from before each; every participant not in ABSENT with one row for each
subject. Stopped, with every participant in the build."
  (let ((world (make-world :env env)))
    (koseki-create-file! env)
    (note-history! world)
    (dolist (subject *subjects*)
      (with-db (db (koseki-path env)) (koseki-provision! db subject))
      (note-history! world))
    (dolist (participant *participants*)
      (unless (member participant absent :test #'string=)
        (participant-create-file! env participant)
        (with-db (db (participant-path env participant))
          (dolist (subject *subjects*)
            (participant-write! db subject "seed")))))
    (note-history! world)
    world))

;;; Events.

(defun group? (group) (and (member group *alphabet*) t))

(defun set-build (world participant in?)
  (let ((env (world-env world)))
    (setf (env-build env)
          (remove-if-not (lambda (candidate)
                           (if (string= candidate participant)
                               in?
                               (in-build? env candidate)))
                         *participants*))))

(defun writable? (world subject participant)
  "A request of SUBJECT can reach PARTICIPANT: the account authenticates and
the service is there."
  (and (equal (account-state world subject) "active")
       (in-build? (world-env world) participant)
       (file? world participant)))

(defun running-events (world)
  (append
   (mapcan (lambda (subject)
             (when (member (account-state world subject) '("active" "disabled") :test #'equal)
               (list (list :delete subject))))
           *victims*)
   (when (group? :disable)
     (mapcan (lambda (subject)
               (when (equal (account-state world subject) "active")
                 (list (list :disable subject))))
             *victims*))
   (when (or (world-memory world) (open-operations world))
     (list '(:work)))
   (mapcan (lambda (subject)
             (mapcan (lambda (participant)
                       (when (writable? world subject participant)
                         (append (list (list :write subject participant))
                                 (when (and (group? :flight) (null (world-flight world))
                                            (not (receipt? world participant subject)))
                                   (list (list :begin-write subject participant))))))
                     *participants*))
           *victims*)
   (when (world-flight world) (list '(:finish-write)))
   (when (group? :file)
     (mapcan (lambda (participant)
               (when (and (in-build? (world-env world) participant)
                          (not (file? world participant)))
                 (list (list :create-file participant))))
             *participants*))
   (list '(:crash))))

(defun stopped-events (world)
  (append
   (list '(:start))
   (when (group? :partial-start)
     (list '(:start-crash 1) '(:start-crash 2) '(:start-crash 3)))
   (mapcan (lambda (database)
             (let ((now (and (file? world database) (content-key world database))))
               (mapcan (lambda (backup)
                         (unless (equal (car backup) now)
                           (list (list :restore database (car backup)
                                       (backup-label world database (car backup))))))
                       (rest (assoc database (world-backups world) :test #'string=)))))
           *databases*)
   (when (group? :build)
     (mapcar (lambda (participant)
               (list (if (in-build? (world-env world) participant) :drop :add) participant))
             *participants*))
   (when (group? :operator)
     (cons '(:purge-unknown)
           (mapcan (lambda (subject)
                     (mapcar (lambda (participant) (list :import subject participant))
                             (covered-participants world)))
                   *victims*)))))

(defun backup-label (world database key)
  "Which earlier content: its number in the order this database first had it."
  (position key (rest (assoc database (world-backups world) :test #'string=))
            :key #'car :test #'string=))

(defun enabled-events (world)
  (ecase (world-phase world)
    (:running (running-events world))
    (:stopped (stopped-events world))))

(define-condition does-not-finish (error)
  ((what :initarg :what :reader does-not-finish-what))
  (:report (lambda (condition stream)
             (format stream "~A did not finish in ~D steps"
                     (does-not-finish-what condition) *step-cap*))))

(defun reconcile-fully! (world)
  (nlet again ((left *step-cap*))
    (cond ((zerop left) (error 'does-not-finish :what "reconciliation"))
          ((eq (reconcile-step! (world-env world)) :done) :done)
          (t (again (1- left))))))

(defun apply-event! (world event)
  (let ((env (world-env world)))
    (ecase (first event)
      (:delete
       (let ((answer (with-db (db (koseki-path env))
                       (koseki-admit-deletion! db (second event) (next-operation-id! env)
                                               (copy-list (env-build env)) "administrator"))))
         (when (eq answer :admitted)
           (pushnew (second event) (world-requested world) :test #'string=))))
      (:disable
       (with-db (db (koseki-path env)) (koseki-disable! db (second event))))
      (:work
       (multiple-value-bind (memory did) (worker-step! env (world-memory world))
         (declare (ignore did))
         (setf (world-memory world) memory)))
      (:write
       (destructuring-bind (subject participant) (rest event)
         (with-db (db (participant-path env participant))
           (unless (participant-fenced? db subject)
             (participant-write! db subject "new")))))
      (:begin-write
       (setf (world-flight world) (rest event)))
      (:finish-write
       (destructuring-bind (subject participant) (world-flight world)
         (setf (world-flight world) nil)
         (when (file? world participant)
           (with-db (db (participant-path env participant))
             (participant-write! db subject "new")))))
      (:create-file
       (participant-create-file! env (second event)))
      (:crash
       (setf (world-phase world) :stopped
             (world-memory world) nil
             (world-flight world) nil))
      (:start
       (reconcile-fully! world)
       (setf (world-phase world) :running))
      (:start-crash
       (dotimes (step (second event))
         (reconcile-step! env)))
      (:restore
       (destructuring-bind (database key &optional label) (rest event)
         (declare (ignore label))
         (let ((known (remove-if-not (lambda (subject) (known-deleted? world subject))
                                     (world-requested world))))
           (put-file-bytes! (database-path world database)
                            (cdr (assoc key (rest (assoc database (world-backups world)
                                                         :test #'string=))
                                        :test #'string=)))
           ;; Only a restore of Koseki's database may make Koseki forget.
           (when (string= database "koseki")
             (dolist (subject known)
               (unless (known-deleted? world subject)
                 (pushnew subject (world-forgotten world) :test #'string=)))))))
      (:drop (set-build world (second event) nil))
      (:add (set-build world (second event) t))
      (:purge-unknown
       ;; The driver's own reading of "unknown", taken before the command:
       ;; rows in a covered participant, no account, no tombstone.
       (dolist (subject (unknown-with-data world))
         (pushnew subject (world-requested world) :test #'string=))
       (purge-unknown-subjects! env))
      (:import
       ;; An operator command that writes subject data: the full pass first,
       ;; then only for an active subject (ADR 0012).
       (destructuring-bind (subject participant) (rest event)
         (reconcile-fully! world)
         (when (and (equal (account-state world subject) "active")
                    (file? world participant))
           (with-db (db (participant-path env participant))
             (participant-write! db subject "import"))))))
    world))

;;; Findings.

(defstruct (finding (:copier nil))
  (class nil :read-only t)
  (detail nil :read-only t)
  (sequence nil :read-only t))

(defun live-view (world)
  "What a subject that was never admitted for deletion must not lose: its
account, and its rows in each participant file."
  (list (mapcar (lambda (subject) (list subject (account-state world subject))) *subjects*)
        (mapcar (lambda (participant) (cons participant (data-of world participant)))
                *participants*)))

(defun live-losses (world before event)
  "Details of what subjects that are still not admitted lost since BEFORE.
A restore may take anything away from the database it replaces."
  (let ((restored (and event (eq (first event) :restore) (second event))))
    (destructuring-bind (accounts data) before
      (append
       (mapcan (lambda (entry)
                 (destructuring-bind (subject state) entry
                   (when (and state
                              (not (equal restored "koseki"))
                              ;; The driver's own event.
                              (not (equal event (list :disable subject)))
                              (not (requested? world subject))
                              (not (equal state (account-state world subject))))
                     (list (format nil "account ~A was ~A and is ~A"
                                   subject state (account-state world subject))))))
               accounts)
       (mapcan (lambda (entry)
                 (destructuring-bind (participant &rest rows) entry
                   (unless (equal restored participant)
                     (let ((now (data-of world participant)))
                       (mapcan (lambda (row)
                                 (when (and (not (requested? world (first row)))
                                            (not (member row now :test #'equal)))
                                   (list (format nil "row ~S gone from ~A" row participant))))
                               rows)))))
               data)))))

(defun unrequested-deletions (world)
  "Details of every sign of a deletion nobody asked for."
  (mapcan (lambda (subject)
            (unless (requested? world subject)
              (append
               (when (known-deleted? world subject)
                 (list (format nil "~A is ~:[deletion-pending~;tombstoned~] and no deletion of it was requested"
                               subject (member subject (tombstoned world) :test #'string=))))
               (mapcan (lambda (participant)
                         (when (receipt? world participant subject)
                           (list (format nil "~A holds a receipt for ~A, whose deletion was never requested"
                                         participant subject))))
                       *participants*))))
          *subjects*))

(defun running-findings (world)
  "What must hold in a running application, without a start in between:
(class detail) for each breach."
  (let ((found '()))
    (flet ((note (class control &rest arguments)
             (push (list class (apply #'format nil control arguments)) found)))
      (dolist (participant (covered-participants world))
        (dolist (subject (tombstoned world))
          (when (rows-of world participant subject)
            (note :tombstoned-data-while-running
                  "~A is tombstoned and has rows in ~A" subject participant)))
        (dolist (subject *subjects*)
          (when (and (receipt? world participant subject)
                     (member (account-state world subject) '("active" "disabled")
                             :test #'equal))
            (note :receipt-of-live-account-while-running
                  "~A holds a receipt for ~A, which is ~A"
                  participant subject (account-state world subject))))
        (dolist (row (raw world "koseki"
                          "select o.subject from operations o
                             join operation_participants p on p.operation = o.id
                            where o.state = 'pending' and p.status = 'acknowledged'
                              and p.participant = ?"
                          participant))
          (when (rows-of world participant (first row))
            (note :acknowledged-with-data-while-running
                  "~A is recorded acknowledged for ~A and holds its rows"
                  participant (first row))))))
    (nreverse found)))

(defun settle-findings (world)
  "Make one completed start, let the worker run until it is idle, and return
(class detail) for everything that is then wrong."
  (let ((found '())
        (env (world-env world)))
    (flet ((note (class control &rest arguments)
             (push (list class (apply #'format nil control arguments)) found)))
      (setf (world-phase world) :stopped
            (world-memory world) nil
            (world-flight world) nil)
      (reconcile-fully! world)
      (note-history! world)
      ;; A completed start. Koseki's tombstones against the participants.
      (dolist (subject (tombstoned world))
        (dolist (participant (covered-participants world))
          (when (rows-of world participant subject)
            (note :tombstoned-data-survives-start
                  "~A is tombstoned and has rows in ~A" subject participant))))
      (dolist (participant (covered-participants world))
        (dolist (subject *subjects*)
          (when (and (receipt? world participant subject)
                     (member (account-state world subject) '("active" "disabled")
                             :test #'equal))
            (note :receipt-of-live-account
                  "~A holds a receipt for ~A, which is ~A"
                  participant subject (account-state world subject)))))
      ;; REC-05: the start must count exactly the unknown subjects with data.
      (let ((counted (unknown-subject-counts env)))
        (dolist (participant (covered-participants world))
          (let ((mine (count-if (lambda (subject)
                                  (and (null (account-state world subject))
                                       (not (member subject (tombstoned world) :test #'string=))
                                       (rows-of world participant subject)))
                                *subjects*))
                (theirs (second (assoc participant counted :test #'string=))))
            (unless (eql mine theirs)
              (note :unknown-data-miscounted
                    "~A holds data of ~D unknown subject~:P and the start counts ~A"
                    participant mine theirs)))))
      ;; The worker runs until nothing is due.
      (setf (world-phase world) :running)
      (nlet work ((left *step-cap*) (memory nil))
        (if (zerop left)
            (note :worker-does-not-finish "still working after ~D steps" *step-cap*)
            (multiple-value-bind (next did) (worker-step! env memory)
              (unless (eq did :idle)
                (work (1- left) next)))))
      (note-history! world)
      (dolist (operation (open-operations world))
        (note :operation-not-final "operation ~A is not completed" operation))
      (dolist (subject (pending-accounts world))
        (note :operation-not-final "account ~A is still deletion-pending" subject))
      (dolist (subject (tombstoned world))
        (dolist (participant (covered-participants world))
          (when (rows-of world participant subject)
            (note :tombstoned-data-survives
                  "~A is tombstoned and has rows in ~A after the worker" subject participant))))
      (dolist (found-running (running-findings world))
        (push found-running found))
      (dolist (detail (unrequested-deletions world))
        (note :unrequested-deletion "~A" detail))
      ;; What was asked for against what Koseki knows now.
      (dolist (subject (world-requested world))
        (let* ((rows-in (remove-if-not (lambda (participant)
                                         (rows-of world participant subject))
                                       (covered-participants world)))
               (receipt-covered? (some (lambda (participant)
                                         (receipt? world participant subject))
                                       (covered-participants world)))
               (receipt-elsewhere? (some (lambda (participant)
                                           (receipt? world participant subject))
                                         *participants*))
               (completed? (member subject (world-completed world) :test #'string=))
               (restored? (member subject (world-forgotten world) :test #'string=)))
          (cond ((known-deleted? world subject) nil)
                (receipt-covered?
                 (note :deletion-forgotten-despite-receipt
                       "~A is ~S in Koseki while a reconciled participant holds its receipt"
                       subject (account-state world subject)))
                ((not restored?)
                 (note :deletion-forgotten-without-a-restore
                       "~A's requested deletion is gone from Koseki, and no restore of Koseki took it"
                       subject))
                (receipt-elsewhere?
                 (note :receipt-outside-the-build
                       "~A's ~:[admission~;completed deletion~] is forgotten after a Koseki restore; its only receipt is in a participant the start does not reconcile; the account is ~S~@[; rows in ~{~A~^, ~}~]"
                       subject completed? (account-state world subject) rows-in))
                (completed?
                 (note :limit-completed-deletion-no-receipt
                       "~A's completed deletion is forgotten after a Koseki restore and no receipt is left; the account is ~S~@[; rows in ~{~A~^, ~}~]"
                       subject (account-state world subject) rows-in))
                (t
                 (note :limit-admission-no-receipt
                       "~A's admitted deletion is forgotten after a Koseki restore and no receipt is left"
                       subject)))))
      ;; The fence itself: a write for a subject with a receipt.
      (dolist (participant (covered-participants world))
        (dolist (subject *subjects*)
          (when (receipt? world participant subject)
            (with-db (db (participant-path env participant))
              (participant-write! db subject "probe"))
            (when (rows-of world participant subject)
              (note :fence-open "a write for ~A was stored in ~A despite its receipt"
                    subject participant)))))
      (nreverse found))))

;;; Exploration.

(defstruct (exploration (:copier nil))
  (visited (make-hash-table :test 'equal))
  (checked (make-hash-table :test 'equal))
  (findings '())
  (transitions 0)
  (sequences 0)
  (roots 0))

(defun record! (exploration class detail sequence)
  (push (make-finding :class class :detail detail :sequence (reverse sequence))
        (exploration-findings exploration)))

(defun guarded (exploration sequence function)
  "Call FUNCTION; an error under test is a finding, not the end of the run."
  (handler-case (funcall function)
    (error (condition)
      (let ((*print-pretty* nil))
        (record! exploration :error (princ-to-string condition) sequence))
      nil)))

(defun check-here! (world exploration sequence)
  (let ((saved (capture world))
        (before (live-view world)))
    (guarded exploration sequence
             (lambda ()
               (when (eq (world-phase world) :running)
                 (dolist (found (running-findings world))
                   (record! exploration (first found) (second found) sequence)))
               (dolist (detail (unrequested-deletions world))
                 (record! exploration :unrequested-deletion detail sequence))
               (dolist (found (settle-findings world))
                 (record! exploration (first found) (second found) sequence))
               (dolist (loss (live-losses world before nil))
                 (record! exploration :live-account-lost-data loss sequence))))
    (reinstate! world saved)))

(defun visit! (world exploration remaining sequence)
  "Explore every sequence of at most REMAINING more events from here."
  (let* ((key (state-key world))
         (seen (gethash key (exploration-visited exploration))))
    (incf (exploration-sequences exploration))
    (unless (gethash key (exploration-checked exploration))
      (setf (gethash key (exploration-checked exploration)) t)
      (check-here! world exploration sequence))
    (unless (and seen (>= seen remaining))
      (setf (gethash key (exploration-visited exploration)) remaining)
      (when (plusp remaining)
        (dolist (event (enabled-events world))
          (let ((saved (capture world))
                (before (live-view world))
                (longer (cons event sequence)))
            (incf (exploration-transitions exploration))
            (when (guarded exploration longer
                           (lambda ()
                             (apply-event! world event)
                             (note-history! world)
                             (dolist (loss (live-losses world before event))
                               (record! exploration :live-account-lost-data loss longer))
                             t))
              (visit! world exploration (1- remaining) longer))
            (reinstate! world saved)))))))

(defparameter *prefixes*
  '(;; One whole deletion with the full build: the claim, a call and its
    ;; recording for each participant, finalization, one idle step.
    ((:start) (:delete "a") (:work) (:work) (:work) (:work) (:work) (:work) (:work))
    ;; A write that passed the first check before the deletion was admitted.
    ((:start) (:begin-write "a" "archives") (:delete "a") (:work) (:work) (:work))
    ((:start) (:begin-write "a" "reader") (:delete "a") (:work) (:work) (:work) (:work)
     (:work))
    ;; reader leaves the build part-way and comes back while the operation
    ;; is pending.
    ((:start) (:delete "a") (:work) (:work) (:work) (:crash) (:drop "reader") (:start)
     (:work) (:work) (:work) (:crash) (:add "reader") (:start) (:work) (:work) (:work)
     (:work) (:work))
    ;; reader is outside the build at the admission and comes back.
    ((:drop "reader") (:start) (:delete "a") (:crash) (:add "reader") (:start) (:work)
     (:work) (:work) (:work) (:work) (:work))
    ;; reader is outside the build for the whole deletion and comes back after.
    ((:drop "reader") (:start) (:delete "a") (:work) (:work) (:work) (:work) (:crash)
     (:add "reader") (:start)))
  "Scripted beginnings. An exploration starts from the world after each
beginning of each of them, so every step boundary of these deletions is a
starting point.")

(defun roots (world)
  "The world after each beginning of each prefix, as (sequence . capture),
the empty beginning once. A prefix whose next event is not enabled stops
there. Leaves WORLD as it was."
  (let ((start (capture world)))
    (prog1 (cons (cons '() start)
                 (mapcan (lambda (prefix)
                           (reinstate! world start)
                           (nlet walk ((left prefix) (done '()) (found '()))
                             (if (or (endp left)
                                     (not (member (first left) (enabled-events world)
                                                  :test #'equal)))
                                 (nreverse found)
                                 (let ((sequence (cons (first left) done)))
                                   (apply-event! world (first left))
                                   (note-history! world)
                                   (walk (rest left) sequence
                                         (cons (cons sequence (capture world)) found))))))
                         *prefixes*))
      (reinstate! world start))))

(defun explore (world depth)
  "Every sequence of up to DEPTH events from each root, shortest first, so the
first sequence recorded for a finding has a shortest continuation."
  (let ((exploration (make-exploration))
        (roots (roots world)))
    (dotimes (length (1+ depth) exploration)
      (clrhash (exploration-visited exploration))
      (setf (exploration-sequences exploration) 0
            (exploration-transitions exploration) 0)
      (dolist (root roots)
        (reinstate! world (cdr root))
        (visit! world exploration length (car root)))
      (setf (exploration-roots exploration) (length roots)))))

;;; The report.

(defparameter *limit-classes*
  '(:limit-completed-deletion-no-receipt :limit-admission-no-receipt)
  "Findings that ADR 0012 states under 'Limits after restoring Koseki': a
restore of Koseki took the deletion away and no participant database holds a
receipt.")

(defparameter *open-classes*
  '(:receipt-outside-the-build)
  "Findings on which the records disagree; RESULT.org says how.")

(defun class-kind (class)
  (cond ((member class *limit-classes*) "stated limit")
        ((member class *open-classes*) "records disagree")
        (t "VIOLATION")))

(defun event-text (event)
  (let ((*print-pretty* nil))
    (if (eq (first event) :restore)
        (format nil "(:restore ~S ~D)" (second event) (fourth event))
        (string-downcase (prin1-to-string event)))))

(defun summarize (findings)
  "Per class: the count, and the first finding of each distinct detail."
  (let ((classes '()))
    (dolist (finding (reverse findings))
      (let ((entry (or (assoc (finding-class finding) classes)
                       (first (push (list (finding-class finding) 0 '()) classes)))))
        (incf (second entry))
        (unless (member (finding-detail finding) (third entry)
                        :key #'finding-detail :test #'string=)
          (setf (third entry) (append (third entry) (list finding))))))
    (sort classes #'string< :key (lambda (entry) (symbol-name (first entry))))))

(defun report-exploration (title exploration depth seconds stream)
  (let ((findings (exploration-findings exploration)))
    (format stream "~&** ~A~%~%" title)
    (format stream "- Subjects whose deletion may be requested: ~{~A~^, ~}.~%" *victims*)
    (format stream "- Starting points: ~D, the world after each beginning of the ~D scripted deletions in =*prefixes*=.~%"
            (exploration-roots exploration) (length *prefixes*))
    (format stream "- From each: every sequence of up to ~D more events.~%" depth)
    (format stream "- Sequences of that length or less that were followed: ~D (~D event applications).~%"
            (exploration-sequences exploration) (exploration-transitions exploration))
    (format stream "- Distinct states reached and checked: ~D.~%"
            (hash-table-count (exploration-checked exploration)))
    (format stream "- Time: ~,1F s.~%~%" seconds)
    (format stream "| Class | Kind | Findings | Distinct details |~%|-~%")
    (dolist (entry (summarize findings))
      (format stream "| ~(~A~) | ~A | ~D | ~D |~%" (first entry)
              (class-kind (first entry))
              (second entry) (length (third entry))))
    (format stream "~%")
    (dolist (entry (summarize findings))
      (format stream "*** ~(~A~)~%~%" (first entry))
      (dolist (finding (third entry))
        (format stream "- ~A~%  ~{~A~^ ~}~%" (finding-detail finding)
                (mapcar #'event-text (finding-sequence finding))))
      (format stream "~%"))
    (count-if (lambda (finding) (string= (class-kind (finding-class finding)) "VIOLATION"))
              findings)))

(defparameter *runs*
  '(("Both participant files present" () ("a") 0)
    ("The reader file absent at first" ("reader") ("a") 0)
    ("Both subjects may be deleted" () ("a" "b") -1))
  "Title, the participants whose file does not exist at the start, the
subjects whose deletion may be requested, and a change to the depth.")

(defun chosen-depth ()
  (let ((text (uiop:getenv "DEPTH")))
    (if (and text (string/= text ""))
        (parse-integer text)
        *default-depth*)))

(defun run-driver! (here example-failures)
  "Explore each starting world, write out/report.org, and return the exit
code: 0 when no example failed. Violations are results, not failures."
  (let ((depth (chosen-depth))
        (path (merge-pathnames "out/report.org" here))
        (violations 0))
    (ensure-directories-exist path)
    (with-open-file (stream path :direction :output :if-exists :supersede)
      (format stream "#+title: Deletion-fence spike: report~%~%")
      (format stream "Written by =make spike NAME=deletion-fence=. Event groups: ~(~{~A~^, ~}~).~%~%"
              *alphabet*)
      (format stream "* Examples~%~%| File | Rule | Example | Result |~%|-~%")
      (run-examples nil stream)
      (format stream "~%* Exploration~%~%")
      (dolist (run *runs*)
        (destructuring-bind (title absent victims change) run
          (call-with-fresh-env
           (lambda (env)
             (let* ((*victims* victims)
                    (depth (max 0 (+ depth change)))
                    (start (get-internal-real-time))
                    (exploration (explore (build-world env :absent absent) depth))
                    (seconds (/ (- (get-internal-real-time) start)
                                internal-time-units-per-second)))
               (incf violations
                     (report-exploration title exploration depth seconds stream))
               (format t "~&~A: ~D states, ~D violations so far~%" title
                       (hash-table-count (exploration-checked exploration)) violations)))))))
    (format t "~&Violations: ~D~%Report: ~A~%" violations path)
    (if (zerop example-failures) 0 1)))
