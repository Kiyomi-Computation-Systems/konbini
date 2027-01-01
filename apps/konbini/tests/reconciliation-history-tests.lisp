;;;; Generated histories of restores and deletions over real files (WP38; the verification plan,
;;;; "Reconciliation (ADR 0012 ...) is a required scenario"): Koseki and two participants, each with its
;;;; database; copies of them put back; the pass of the application, the steps of Koseki's worker through the
;;;; application's openings, and the operator's command. After every command the rows are compared with a model
;;;; of this file, which calls nothing of the product, and the command audit finds no violation. Koseki's own
;;;; model (services/koseki/tests/model.lisp) has the leases, the failures and the clock, which are left out
;;;; here: a test of the application cannot depend on another system's tests (ADR 0002). The helpers are
;;;; prefixed RH-.

(in-package #:konbini.app.tests)

(defparameter *rh-subjects*
  '("0199d0c5-7a10-7c3e-9f10-2b8e6a4d3e01" "0199d0c5-7a10-7c3e-9f10-2b8e6a4d3e02"
    "0199d0c5-7a10-7c3e-9f10-2b8e6a4d3e03" "0199d0c5-7a10-7c3e-9f10-2b8e6a4d3e04"
    "0199d0c5-7a10-7c3e-9f10-2b8e6a4d3e05" "0199d0c5-7a10-7c3e-9f10-2b8e6a4d3e06")
  "The people of the histories, ascending.")

(alexandria:define-constant +rh-keeper+ "0199d0c5-7a10-7c3e-9f10-2b8e6a4d3eff" :test #'string=
  :documentation "An administrator whom nobody deletes, so that no request is of the last one.")

(defparameter *rh-participants* '("archives" "reader"))

;;; The model

(defstruct (rh-state (:conc-name rh-) (:copier nil) (:predicate nil))
  "RUNNING?: whether a process runs. READER?: whether its build has the participant reader. DATABASES: an alist
of a name and what the database holds, or :ABSENT. Koseki's is a list of (SUBJECT ACCOUNT DELETION), ascending,
with ACCOUNT NIL or its state, and DELETION NIL or (LABEL STATE . PARTICIPANTS), where STATE is :OPEN or
:COMPLETED, which has the tombstone, and PARTICIPANTS an alist of each and its status. A participant's is
\(ITEMS RECEIPTS), the subjects that have data, ascending, and an alist of a subject and a LABEL. COPIES: an
alist of (NAME . SLOT) and a content. NEXT: the next LABEL, a number, which stands for an operation's
identifier."
  (running? nil :read-only t)
  (reader? t :read-only t)
  (databases '(("koseki") ("archives" () ()) ("reader" () ())) :read-only t)
  (copies '() :read-only t)
  (next 0 :read-only t))

(defun rh-changed (state &key (running? (rh-running? state)) (reader? (rh-reader? state))
                           (databases (rh-databases state)) (copies (rh-copies state)) (next (rh-next state)))
  (make-rh-state :running? running? :reader? reader? :databases databases :copies copies :next next))

(defun rh-database (state name)
  (rest (assoc name (rh-databases state) :test #'string=)))

(defun rh-there? (state name) (not (eq :absent (rh-database state name))))

(defun rh-put (state name content)
  (rh-changed state :databases (mapcar (lambda (entry)
                                         (if (string= name (first entry)) (cons name content) entry))
                                       (rh-databases state))))

(defun rh-person (state subject)
  "The account and the deletion of SUBJECT in Koseki, two values."
  (values-list (rest (assoc subject (rh-database state "koseki") :test #'string=))))

(defun rh-put-person (state subject account deletion)
  (rh-put state "koseki"
          (sort (cons (list subject account deletion)
                      ;; REMOVE can answer with a tail of the state's own list
                      (copy-list (remove subject (rh-database state "koseki") :key #'first :test #'string=)))
                #'string< :key #'first)))

(defun rh-items (state participant) (first (rh-database state participant)))

(defun rh-receipt (state participant subject)
  "The LABEL of the receipt of SUBJECT that PARTICIPANT has, which has a file, or NIL."
  (cdr (assoc subject (second (rh-database state participant)) :test #'string=)))

(defun rh-build (state) (if (rh-reader? state) *rh-participants* '("archives")))

(defun rh-open-subjects (state)
  (mapcar #'first (remove-if-not (lambda (person) (eq :open (second (third person))))
                                 (rh-database state "koseki"))))

(defun rh-purged (state participant subject label)
  "ADR 0012: a purge deletes the data and leaves one receipt for a subject, the first. A participant without
a file has nothing, and none is made."
  (cond ((not (rh-there? state participant)) state)
        ((rh-receipt state participant subject) state)
        (t (destructuring-bind (items receipts) (rh-database state participant)
             (rh-put state participant
                     (list (remove subject items :test #'string=)
                           (sort (acons subject label (copy-list receipts)) #'string< :key #'car)))))))

(defun rh-admitted (state subject)
  "KAC-07 and KAC-11: pending, with a new operation that nobody of the build has acknowledged."
  (rh-changed (rh-put-person state subject :deletion-pending
                             (list* (rh-next state) :open
                                    (mapcar (lambda (each) (cons each :unacknowledged)) (rh-build state))))
              :next (1+ (rh-next state))))

(defun rh-reached (state)
  "The participants a pass asks: of the running build, and with a database file."
  (remove-if-not (lambda (participant) (rh-there? state participant)) (rh-build state)))

(defun rh-repair-of-koseki (state)
  "REC-01 and REC-02, the first that is due: the state after it and its word, or NIL."
  (dolist (participant (rh-reached state))
    (dolist (receipt (second (rh-database state participant)))
      (destructuring-bind (subject . label) receipt
        (multiple-value-bind (account deletion) (rh-person state subject)
          (cond ((member account '(:active :disabled))
                 (return-from rh-repair-of-koseki
                   (values (rh-admitted state subject)
                           (if (eq :active account) :readmitted-active :readmitted-disabled))))
                ((and (null account) (null deletion))
                 (return-from rh-repair-of-koseki
                   (values (rh-put-person state subject nil (list label :completed)) :tombstone)))))))))

(defun rh-repair-of-a-participant (state)
  "REC-03 and REC-04, the first that is due: the state after it and its word, or NIL."
  (dolist (participant (rh-reached state))
    (dolist (person (rh-database state "koseki"))
      (destructuring-bind (subject account &optional deletion) person
        (declare (ignore account))
        (destructuring-bind (&optional label kind &rest participants) deletion
          (when (and deletion
                     (not (rh-receipt state participant subject))
                     (or (eq :completed kind)
                         (eq :acknowledged (cdr (assoc participant participants :test #'string=)))))
            (return-from rh-repair-of-a-participant
              (values (rh-purged state participant subject label)
                      (if (eq :completed kind) :purged-for-a-tombstone :purged-for-an-acknowledgement)))))))))

(defun rh-repair (state)
  "The next repair of a pass over STATE. ADR 0012: \"Step 1 finishes for every participant before step 2
starts\"."
  (multiple-value-bind (after word) (rh-repair-of-koseki state)
    (if after (values after word) (rh-repair-of-a-participant state))))

(defun rh-pass (state &optional stops-after)
  "The state after the pass, or after its repair STOPS-AFTER, when that many were due; the words of the repairs;
and whether it was whole."
  (serapeum:nlet next ((state state) (words '()) (left stops-after))
    (if (eql 0 left)
        (values state (reverse words) nil)
        (multiple-value-bind (after word) (rh-repair state)
          (if after
              (next after (cons word words) (and left (1- left)))
              (values state (reverse words) t))))))

(defun rh-unknown (state)
  "REC-05: (PARTICIPANT . SUBJECTs) with data there, whom Koseki has neither an account nor a tombstone of."
  (mapcar (lambda (participant)
            (cons participant (remove-if (lambda (subject)
                                           (multiple-value-bind (account deletion) (rh-person state subject)
                                             (or account deletion)))
                                         (rh-items state participant))))
          (rh-reached state)))

(defun rh-worked (state subject steps end)
  "What a worker does that claims the deletion of SUBJECT: STEPS steps, and then END, one of :RELEASE,
:UNAVAILABLE, a last participant that cannot be asked, and :CRASH, a last one that purges and is not recorded."
  (multiple-value-bind (account deletion) (rh-person state subject)
    (destructuring-bind (label kind &rest before) deletion
      (serapeum:nlet next ((left steps)
                           (state state)
                           ;; DEL-02: every participant of the build is in the snapshot of a claim
                           (known (mapcar (lambda (participant)
                                            (let ((status (cdr (assoc participant before :test #'string=)))
                                                  (in? (member participant (rh-build state) :test #'string=)))
                                              (cons participant
                                                    (if (and in? (not (eq :acknowledged status)))
                                                        :unacknowledged
                                                        status))))
                                          (remove-if-not
                                           (lambda (participant)
                                             (or (assoc participant before :test #'string=)
                                                 (member participant (rh-build state) :test #'string=)))
                                           *rh-participants*))))
        (let ((due (car (rassoc :unacknowledged known))))
          (flet ((settled (status)
                   (mapcar (lambda (entry) (if (equal due (car entry)) (cons due status) entry)) known)))
            (cond ((zerop left) (rh-put-person state subject account (list* label kind known)))
                  ((null due) (rh-put-person state subject nil (list* label :completed known)))
                  ((not (member due (rh-build state) :test #'string=))
                   (next (1- left) state (settled :not-in-build)))
                  ((and (= 1 left) (eq :unavailable end)) (next 0 state known))
                  ((and (= 1 left) (eq :crash end)) (next 0 (rh-purged state due subject label) known))
                  (t (next (1- left) (rh-purged state due subject label) (settled :acknowledged))))))))))

(defun rh-purged-unknown (state)
  "`purge-unknown-subjects --confirm`, which the whole build runs: the pass, then a tombstone with a new
operation and every purge for each unknown subject. The state, and how many there were."
  (let* ((passed (rh-pass (rh-changed state :reader? t)))
         (subjects (remove-duplicates (mappend #'rest (rh-unknown passed)) :test #'string=)))
    (values (reduce (lambda (state subject)
                      (let ((label (rh-next state)))
                        (reduce (lambda (state participant) (rh-purged state participant subject label))
                                *rh-participants*
                                :initial-value (rh-changed (rh-put-person state subject nil
                                                                          (list label :completed))
                                                           :next (1+ label)))))
                    subjects :initial-value passed)
            (length subjects))))

(defun rh-applies? (state command)
  "Whether COMMAND can be given in STATE. A shrunk history has commands that cannot, and they are left out."
  (destructuring-bind (name &optional what which &rest more) command
    (declare (ignore more))
    (let ((account (and (stringp what) (rh-person state what))))
      (and (or (eq :copy name)
               (eq (and (rh-running? state) t)
                   (and (member name '(:join :disable :enable :store :ask :work :stop)) t)))
           (ecase name
             ;; an identifier is never given twice
             (:join (and (null account) (null (nth-value 1 (rh-person state what)))
                         (notany (lambda (participant)
                                   (and (rh-there? state participant)
                                        (or (rh-receipt state participant what)
                                            (member what (rh-items state participant) :test #'string=))))
                                 *rh-participants*)))
             (:disable (eq :active account))
             (:ask (member account '(:active :disabled)))
             (:enable (eq :disabled account))
             (:store (and (eq :active account)
                          (member which (rh-reached state) :test #'string=)
                          (not (rh-receipt state which what))
                          (not (member what (rh-items state which) :test #'string=))))
             ((:work :stop :start :purge-unknown) t)
             (:copy (rh-there? state what))
             (:put-back (assoc (cons what which) (rh-copies state) :test #'equal))
             (:remove (rh-there? state what))
             (:create (not (rh-there? state what))))))))

(defun rh-run (state command claimed)
  "The state after COMMAND, which applies, and what it answers. CLAIMED is whose deletion the worker took, for
:WORK: which of those that are due is Koseki's own test's."
  (destructuring-bind (name &rest arguments) command
    (ecase name
      (:join (values (rh-put-person state (first arguments) :active nil) :done))
      (:disable (values (rh-put-person state (first arguments) :disabled nil) :done))
      (:enable (values (rh-put-person state (first arguments) :active nil) :done))
      (:ask (values (rh-admitted state (first arguments)) :done))
      (:store (destructuring-bind (subject participant) arguments
                (destructuring-bind (items receipts) (rh-database state participant)
                  (values (rh-put state participant
                                  (list (sort (cons subject (copy-list items)) #'string<) receipts))
                          :done))))
      (:work (let ((open (rh-open-subjects state)))
               (cond ((null open) (values state '(:claimed nil)))
                     ((member claimed open :test #'equal)
                      (values (rh-worked state claimed (first arguments) (second arguments))
                              (list :claimed claimed)))
                     (t (values state (list :claimed-one-of open))))))
      (:stop (values (rh-changed state :running? nil) :done))
      (:copy (destructuring-bind (name slot) arguments
               (values (rh-changed state :copies (acons (cons name slot) (rh-database state name)
                                                        (rh-copies state)))
                       :done)))
      (:put-back (destructuring-bind (name slot) arguments
                   (values (rh-put state name (cdr (assoc (cons name slot) (rh-copies state) :test #'equal)))
                           :done)))
      (:remove (values (rh-put state (first arguments) :absent) :done))
      (:create (values (rh-put state (first arguments) (list '() '())) :done))
      (:start (destructuring-bind (&key reader? broken stops-after) arguments
                (let ((state (rh-changed state :reader? reader?)))
                  (if (member broken (rh-reached state) :test #'equal)
                      (values state (list :failed broken))
                      (multiple-value-bind (after words whole?) (rh-pass state stops-after)
                        (if whole?
                            (values (rh-changed after :running? t)
                                    (list :reconciled
                                          (mapcar (lambda (entry) (cons (car entry) (length (cdr entry))))
                                                  (rh-unknown after))
                                          (length words)))
                            (values after :cut-off)))))))
      (:purge-unknown
       (if (first arguments)
           (multiple-value-bind (after count) (rh-purged-unknown state)
             (values after (list 0 (princ-to-string count))))
           (values state
                   (list 0 (princ-to-string
                            (length (remove-duplicates
                                     (mappend #'rest
                                              ;; what the run with --confirm would find after its pass
                                              (rh-unknown (values (rh-pass (rh-changed state :reader? t) nil))))
                                     :test #'string=))))))))))

;;; The cases of the verification plan's table

(defun rh-cases (state command)
  "What of the table of disagreements STATE, before COMMAND, puts before a pass."
  (if (not (eq :start (first command)))
      '()
      (destructuring-bind (&key reader? broken stops-after) (rest command)
        (let ((state (rh-changed state :reader? reader?)))
          (if (member broken (rh-reached state) :test #'equal)
              '(:broken)
              (multiple-value-bind (after words whole?) (rh-pass state stops-after)
                (append
                 words
                 (unless whole? '(:cut-off))
                 (when (some #'rest (rh-unknown after)) '(:unknown))
                 (when (set-difference (rh-build state) (rh-reached state) :test #'string=) '(:absent))
                 (mappend (lambda (person)
                            (destructuring-bind (subject account &optional deletion) person
                              (append
                               (when (and (member account '(:disabled :deletion-pending))
                                          (some (lambda (participant)
                                                  (member subject (rh-items state participant) :test #'string=))
                                                (rh-reached state)))
                                 (list (if (eq :disabled account) :data-of-a-disabled :data-of-a-pending)))
                               (when (and (not reader?) (rassoc :not-in-build (cddr deletion)))
                                 '(:not-in-build))
                               (when (and (member account '(:active :disabled))
                                          (equal *rh-participants* (rh-reached state))
                                          (every (lambda (participant) (rh-receipt state participant subject))
                                                 *rh-participants*))
                                 '(:two-receipts)))))
                          (rh-database state "koseki")))))))))

(defparameter *rh-wanted*
  '(:readmitted-active :readmitted-disabled :two-receipts :tombstone :purged-for-a-tombstone
    :purged-for-an-acknowledgement :not-in-build :unknown :data-of-a-disabled :data-of-a-pending :absent
    :broken :cut-off)
  "The rows of the table, and a pass that was cut off.")

;;; The same over files

(defstruct (rh-driver (:conc-name rh-d-) (:copier nil) (:predicate nil))
  "The databases in DIRECTORY, whose clock NOW only the driver moves, and LABELS: of each operation's
identifier that was seen, the LABEL of the model. SERVICES: Koseki, constructed once for each build, a list of
\(READER? . SERVICE)."
  (directory nil :read-only t)
  (configuration nil :read-only t)
  (now 1800000000000)
  (generation 0)
  (reader? t)
  (services '())
  (labels (make-hash-table :test 'equal) :read-only t))

(defparameter *rh-full* (rc-profile))
(defparameter *rh-narrow* (make-profile :id :reconciliation-test
                                        :services (list (profile-service *rh-full* :koseki)
                                                        (profile-service *rh-full* :fake-akaibu)))
  "The build without the participant reader.")

(defun rh-path (driver name &optional slot)
  (format nil "~A~A.db~@[.~A~]" (rh-d-directory driver)
          (if (string= "archives" name) "akaibu" name) slot))

(defun rh-replace! (from to)
  "The database FROM, which nobody has open, as TO, with its log: the last reader of a database that it may
not write leaves one."
  (rh-remove! to)
  (dolist (suffix '("" "-wal"))
    (let ((file (concatenate 'string from suffix)))
      (when (probe-file file)
        (uiop:copy-file file (concatenate 'string to suffix))))))

(defun rh-remove! (path)
  (dolist (suffix '("" "-wal" "-shm"))
    (uiop:delete-file-if-exists (concatenate 'string path suffix))))

(defun rh-profile (driver) (if (rh-d-reader? driver) *rh-full* *rh-narrow*))

(defun rh-service (driver)
  "Koseki as the running build has it, constructed as for an operator command."
  (let ((reader? (rh-d-reader? driver))
        (profile (rh-profile driver)))
    (or (cdr (assoc reader? (rh-d-services driver)))
        (let ((service (konbini.app::%construct-for-command
                        (profile-service profile :koseki) (rh-d-configuration driver)
                        (lambda () (rh-d-now driver))
                        (konbini.lib.logging:make-sink :info (constantly 1) (constantly nil))
                        (participant-identifiers profile))))
          (push (cons reader? service) (rh-d-services driver))
          service))))

(defun rh-identifier (driver)
  (konbini.service.koseki:service-identifier (rh-service driver) (rh-d-now driver)))

(defun rh-done (wanted outcome)
  "What the model answers when OUTCOME of the store is WANTED, else OUTCOME."
  (if (eq wanted outcome) :done outcome))

(defun rh-write! (driver function &rest arguments)
  "FUNCTION of Koseki's store with ARGUMENTS, in a write transaction on its database."
  (pp-with-database (rh-path driver "koseki")
                    (lambda (connection)
                      (konbini.lib.sqlite:with-write-transaction (connection)
                        (apply function connection arguments)))))

(defparameter *rh-policy*
  (konbini.lib.leases:make-lease-policy
   :lease-seconds 300 :charging-mode :failures :limit 1000 :backoff-base-seconds 60
   :backoff-cap-seconds 3600 :free-recovery-limit 1000)
  "No deletion of a history is ever blocked: Koseki's own model has that.")

(defun rh-ask-participant! (driver participant subject operation)
  "What the worker's port answers: the purge of PARTICIPANT through the application's opening."
  (let ((spec (find participant (profile-participants (rh-profile driver))
                    :key #'service-spec-deletion-participant :test #'string=)))
    (if (null spec)
        '(:not-in-build)
        (multiple-value-bind (opened answer)
            (konbini.app::%call-with-deletion-opening
             spec (rh-d-configuration driver)
             (lambda (connection)
               (multiple-value-list (funcall (service-spec-deletion-purge spec) connection
                                             :subject subject :operation operation))))
          (ecase opened
            (:opened answer)
            (:absent '(:acknowledged-no-data)))))))

(defun rh-work! (driver steps end)
  "A worker that claims, takes STEPS steps as NEXT-DELETION-STEP says, and ends as RH-WORKED has it. The
subject of its deletion, or NIL when there is none."
  (let* ((build (participant-identifiers (rh-profile driver)))
         (generation (format nil "generation-~D" (incf (rh-d-generation driver))))
         (token (format nil "token-~A" generation)))
    ;; longer than any lease and any pause
    (incf (rh-d-now driver) 7200000)
    (pp-with-database
     (rh-path driver "koseki")
     (lambda (connection)
       (flet ((held! (function &rest arguments)
                (konbini.lib.sqlite:with-write-transaction (connection)
                  (values (apply function connection *rh-policy* :token token :now (rh-d-now driver)
                                 arguments)))))
         (konbini.service.koseki:recover-deletions! connection *rh-policy* :build build
                                                    :generation generation :now (rh-d-now driver))
         (let ((id (held! #'konbini.service.koseki:claim-deletion! :build build :generation generation
                                                                   :claims-open? (constantly t))))
           (when id
             (serapeum:nlet next ((left steps))
               (let* ((operation (konbini.service.koseki:find-deletion-operation connection id))
                      (subject (konbini.service.koseki:deletion-operation-subject operation))
                      (step (konbini.service.koseki:next-deletion-step
                             :cancellation nil :gate-open? t :operation operation :token token)))
                 (cond ((zerop left)
                        (unless (eq :crash end)
                          (held! #'konbini.service.koseki:release-deletion! :operation id))
                        subject)
                       ((eq :finalize (first step))
                        ;; whether it did, the rows say
                        (held! #'konbini.service.koseki:finalize-deletion!
                               :operation id :build build :event-id (rh-identifier driver))
                        subject)
                       ((and (= 1 left) (eq :unavailable end)
                             (member (second step) build :test #'string=))
                        (held! #'konbini.service.koseki:fail-deletion!
                               :operation id :build build :reason "database_unavailable")
                        subject)
                       (t (let ((verdict (first (konbini.service.koseki:judge-purge-answer
                                                 (rh-ask-participant! driver (second step) subject id)
                                                 subject))))
                            (if (and (= 1 left) (eq :crash end) (eq :acknowledged verdict))
                                subject
                                (progn
                                  (held! (ecase verdict
                                           (:acknowledged #'konbini.service.koseki:acknowledge-participant!)
                                           (:not-in-build #'konbini.service.koseki:record-not-in-build!))
                                         :operation id :participant (second step))
                                  (next (1- left))))))))))))))))

(defun rh-start! (driver &key reader? broken stops-after)
  "The pass of a start of the build with the participant READER?. The file of BROKEN is no database meanwhile.
STOPS-AFTER: the process ends right after the commit of that repair."
  (setf (rh-d-reader? driver) reader?)
  (let* ((path (and broken (rh-path driver broken)))
         (aside (and path (probe-file path) (concatenate 'string path ".aside")))
         (repairs 0)
         (spec (profile-service (rh-profile driver) :koseki)))
    (when aside
      (rh-replace! path aside)
      (alexandria:write-string-into-file (make-string 8192 :initial-element #\x) path :if-exists :supersede))
    (unwind-protect
         (catch 'rh-cut-off
           (pp-with-database
            (rh-path driver "koseki")
            (lambda (connection)
              (multiple-value-bind (outcome detail)
                  (konbini.app::reconcile-deletions!
                   spec (rh-service driver) connection
                   :participants (profile-participants (rh-profile driver))
                   :configuration (rh-d-configuration driver)
                   :on-repair (lambda (action participant operation)
                                (declare (ignore action participant operation))
                                (when (eql stops-after (incf repairs)) (throw 'rh-cut-off :cut-off))))
                (if (eq :reconciled outcome) (list outcome detail repairs) (list outcome detail))))))
      (when aside
        (rh-replace! aside path)))))

(defun rh-purge-unknown! (driver confirm?)
  "The operator's command: its status and the number of subjects in its last line."
  (multiple-value-bind (status lines)
      (us-run (rh-d-directory driver) (list* "purge-unknown-subjects" (and confirm? '("--confirm")))
              :wall-clock (lambda () (rh-d-now driver)))
    (list status (us-count lines (if confirm? "purge_completed" "purge_planned")))))

(defun rh-drive! (driver command)
  "Carry COMMAND out, which applies, and answer as RH-RUN does."
  (destructuring-bind (name &optional what which &rest more) command
    (declare (ignore more))
    ;; so that no two deletions are due at one time, and the random part of an identifier decides nothing
    (incf (rh-d-now driver) 1000)
    (flet ((state! (target)
             (rh-done (if (eq :active target) :enabled target)
                      (rh-write! driver #'konbini.service.koseki:set-account-state!
                                 :subject what :target target :current? (constantly t)
                                 :actor +rh-keeper+ :event-id (rh-identifier driver)
                                 :request-id nil :now (rh-d-now driver)))))
      (ecase name
        (:join (rh-done :created (rh-provision! driver what '())))
        (:disable (state! :disabled))
        (:enable (state! :active))
        (:ask (rh-done :accepted
                       (rh-write! driver #'konbini.service.koseki:request-deletion!
                                     :subject what :participants (participant-identifiers (rh-profile driver))
                                     :actor +rh-keeper+ :operation (rh-identifier driver)
                                     :event-id (rh-identifier driver) :request-id nil :now (rh-d-now driver))))
        (:store (rc-add-item! (rh-path driver which) what) :done)
        (:work (list :claimed (rh-work! driver what which)))
        (:stop :done)
        (:copy (rh-replace! (rh-path driver what) (rh-path driver what which)) :done)
        (:put-back (let ((copy (rh-path driver what which)))
                     (if (probe-file copy)
                         (rh-replace! copy (rh-path driver what))
                         (rh-remove! (rh-path driver what))))
         :done)
        (:remove (rh-remove! (rh-path driver what)) :done)
        (:create (rh-replace! (rh-path driver what "empty") (rh-path driver what)) :done)
        (:start (apply #'rh-start! driver (rest command)))
        (:purge-unknown (rh-purge-unknown! driver what))))))

(defun rh-provision! (driver subject permissions)
  (rh-write! driver #'konbini.service.koseki:provision-account!
             :subject subject :login-name (format nil "p~A" (subseq subject 24)) :display-name "P"
             :permissions permissions :phc nil :event-id (rh-identifier driver) :actor nil :request-id nil
             :now (rh-d-now driver)))

;;; The comparison

(defun rh-seen (state)
  "What RH-STORED answers of a store in STATE."
  (list (rh-database state "koseki")
        (mapcar (lambda (participant) (rh-database state participant)) *rh-participants*)))

(defun rh-learn! (driver state operations)
  "Give every new identifier of OPERATIONS, rows of (SUBJECT ID STATE), the LABEL that STATE has for its
subject."
  (dolist (row operations)
    (destructuring-bind (subject id state-text) row
      (declare (ignore state-text))
      (unless (gethash id (rh-d-labels driver))
        (setf (gethash id (rh-d-labels driver)) (first (nth-value 1 (rh-person state subject))))))))

(defun rh-koseki-rows (driver)
  "The accounts, the operations, their participants and the tombstones, four lists of rows."
  (pp-with-database
   (rh-path driver "koseki")
   (lambda (connection)
     (mapcar (lambda (statement) (konbini.lib.sqlite:query-rows connection statement))
             '("SELECT subject, state FROM accounts"
               "SELECT subject, id, state FROM deletion_operations"
               "SELECT operation, participant, status FROM deletion_participants ORDER BY participant"
               "SELECT subject, operation FROM tombstones")))))

(defun rh-stored (driver state)
  "The people and the participants' rows, as the model has them. A tombstone that is missing, or is there too
early, or names another operation than the completed one, shows as :TOMBSTONE. The identifiers that are new
get the labels of STATE."
  (destructuring-bind (accounts operations participants tombstones) (rh-koseki-rows driver)
    (rh-learn! driver state operations)
    (flet ((label (id) (gethash id (rh-d-labels driver) id))
           (word (text) (cdr (assoc text '(("active" . :active) ("disabled" . :disabled)
                                           ("deletion-pending" . :deletion-pending)
                                           ("acknowledged" . :acknowledged)
                                           ("unacknowledged" . :unacknowledged)
                                           ("not_in_build" . :not-in-build))
                                    :test #'string=))))
      (list
       (mappend
        (lambda (subject)
          (let ((account (word (second (assoc subject accounts :test #'string=))))
                (operation (rest (assoc subject operations :test #'string=)))
                (tombstone (second (assoc subject tombstones :test #'string=))))
            (when (or account operation tombstone)
              (list (list subject account
                          (when operation
                            (destructuring-bind (id state) operation
                              (list* (label id)
                                     (cond ((not (string= "completed" state)) (if tombstone :tombstone :open))
                                           ((equal id tombstone) :completed)
                                           (t :tombstone))
                                     (mapcar (lambda (row) (cons (second row) (word (third row))))
                                             (remove id participants
                                                     :key #'first :test-not #'string=))))))))))
        *rh-subjects*)
       (mapcar (lambda (participant)
                 (let ((path (rh-path driver participant)))
                   (if (probe-file path)
                       (destructuring-bind (items receipts) (pp-data path)
                         (list items (mapcar (lambda (receipt) (cons (car receipt) (label (cdr receipt))))
                                             receipts)))
                       :absent)))
               *rh-participants*)))))

(defun rh-audit (driver)
  "What the command audit answers of Koseki's database."
  (pp-with-database (rh-path driver "koseki")
                    (lambda (connection)
                      (konbini.lib.sqlite:with-read-transaction (connection)
                        (konbini.service.koseki:audit-database! (rh-service driver) connection)))))

(defvar *rh-met* (make-hash-table)
  "The words of *RH-WANTED* that the files have been through, each a key.")

(defun rh-step (driver state command)
  "Give COMMAND, which applies, to both. The state after it, and NIL or what is wrong."
  (dolist (case (rh-cases state command))
    (setf (gethash case *rh-met*) t))
  (let* ((answer (rh-drive! driver command))
         (claimed (and (eq :work (first command)) (second answer))))
    (multiple-value-bind (after expected) (rh-run state command claimed)
      (let ((stored (rh-stored driver after)))
        (values after
                (cond ((not (equal expected answer))
                       (list :answer command :expected expected :got answer))
                      ((not (equal (rh-seen after) stored))
                       (list :rows command :expected (rh-seen after) :got stored))
                      ;; of a store that it was not asked about yet
                      ((not (or (equal (rh-database state "koseki") (rh-database after "koseki"))
                                (eq :done (rh-audit driver))))
                       (list :audit command (rh-audit driver)))))))))

(defun rh-end-fault (stored)
  "What is wrong in STORED, the value of RH-STORED once a whole start and the worker have ended, or NIL. Every
person has an account and no receipt anywhere, or a tombstone and a receipt and no data everywhere. The one
other end is of somebody whom Koseki, older than the account, does not know: no receipt, and the data counted."
  (destructuring-bind (people participants) stored
    (let ((there (remove :absent participants)))
      (find-if-not
       (lambda (subject)
         (destructuring-bind (&optional account deletion)
             (rest (assoc subject people :test #'string=))
           (flet ((data? (participant) (member subject (first participant) :test #'string=))
                  (receipt? (participant) (assoc subject (second participant) :test #'string=)))
             (if (and (null account) (eq :completed (second deletion)))
                 (and (every #'receipt? there) (notany #'data? there))
                 (and (member account '(nil :active :disabled)) (null deletion) (notany #'receipt? there))))))
       *rh-subjects*))))

(defun rh-finish (driver state)
  "NIL or what is wrong at the end: a whole start, the worker until nothing is open, and a second start, which
has nothing to repair and counts the same."
  (serapeum:nlet next ((state state)
                       (commands (append (when (rh-running? state) '((:stop)))
                                         '((:start :reader? t))
                                         (make-list (length *rh-subjects*) :initial-element '(:work 9 :release))
                                         '((:stop) (:start :reader? t)))))
    (if (endp commands)
        (let* ((stored (rh-stored driver state))
               (wrong (rh-end-fault stored)))
          (and wrong (list :end wrong stored)))
        (let ((repairs (and (endp (rest commands)) (nth-value 1 (rh-pass state)))))
          (multiple-value-bind (after wrong) (rh-step driver state (first commands))
            (cond (wrong)
                  (repairs (list :a-second-pass-repairs repairs))
                  (t (next after (rest commands)))))))))

(defun rh-fault (directory configuration history)
  "NIL, or what is wrong when HISTORY and its end run over new databases in DIRECTORY."
  (let ((driver (make-rh-driver :directory directory :configuration configuration)))
    (dolist (name '("koseki" "archives" "reader"))
      (rh-replace! (rh-path driver name "empty") (rh-path driver name)))
    (serapeum:nlet next ((state (make-rh-state)) (commands history))
      (cond ((endp commands) (rh-finish driver state))
            ((not (rh-applies? state (first commands))) (next state (rest commands)))
            (t (multiple-value-bind (after wrong) (rh-step driver state (first commands))
                 (or wrong (next after (rest commands)))))))))

(defun rh-call (function)
  "Call FUNCTION with a function of a history that answers as RH-FAULT does."
  (rc-call
   (lambda (directory)
     (let* ((configuration (rc-configuration directory))
            (driver (make-rh-driver :directory directory :configuration configuration)))
       (rh-provision! driver +rh-keeper+ '(:admin))
       (dolist (name '("koseki" "archives" "reader"))
         (rh-replace! (rh-path driver name) (rh-path driver name "empty")))
       (funcall function (lambda (history) (rh-fault directory configuration history)))))))

;;; The generated histories

(defun rh-draw-put-back (state source)
  "The arguments of :PUT-BACK: mostly a copy that is not what the database holds, and every other time one
of Koseki's."
  (let* ((copies (rh-copies state))
         (older (remove-if (lambda (copy) (equal (cdr copy) (rh-database state (caar copy)))) copies))
         (koseki (and (zerop (konbini.lib.test-support:draw-below source 2))
                      (remove "koseki" older :key #'caar :test-not #'string=)))
         (from (or koseki older copies)))
    (if from
        (destructuring-bind (name . slot) (car (konbini.lib.test-support:draw-choice source from))
          (list name slot))
        (list "koseki" 0))))

(defun rh-draw (state source)
  "A command for STATE, which may not apply."
  (flet ((below (limit) (konbini.lib.test-support:draw-below source limit))
         (one-of (list) (konbini.lib.test-support:draw-choice source list)))
    (let ((name (cond ((and (rh-running? state) (rh-open-subjects state) (plusp (below 4)))
                       (if (zerop (below 4)) :stop :work))
                      ((rh-running? state)
                       (konbini.lib.test-support:draw-weighted
                        source '((6 . :join) (12 . :store) (7 . :disable) (1 . :enable) (7 . :ask)
                                 (7 . :copy) (4 . :stop))))
                      (t (konbini.lib.test-support:draw-weighted
                          source '((16 . :put-back) (14 . :start) (1 . :copy) (1 . :remove) (4 . :create)
                                   (1 . :purge-unknown)))))))
      (cons name
            (ecase name
              ((:join :disable :enable :ask) (list (one-of *rh-subjects*)))
              (:store (list (one-of *rh-subjects*) (one-of *rh-participants*)))
              (:work (list (below 5) (konbini.lib.test-support:draw-weighted
                                      source '((5 . :release) (1 . :unavailable) (2 . :crash)))))
              (:stop '())
              (:copy (list (one-of '("koseki" "archives" "reader")) (below 2)))
              (:put-back (rh-draw-put-back state source))
              ((:remove :create) (list (one-of *rh-participants*)))
              (:start (append (list :reader? (plusp (below 4)))
                              (when (zerop (below 20)) (list :broken (one-of *rh-participants*)))
                              (when (zerop (below 4)) (list :stops-after (1+ (below 2))))))
              (:purge-unknown (list (zerop (below 2)))))))))

(defun rh-gen-history (length)
  "A generator of histories of LENGTH commands that apply, if the worker takes the first deletion."
  (lambda (source)
    (serapeum:nlet next ((left length) (state (make-rh-state)) (history '()))
      (if (zerop left)
          (nreverse history)
          (let ((command (rh-draw state source)))
            (if (rh-applies? state command)
                (next (1- left)
                      (values (rh-run state command (first (rh-open-subjects state))))
                      (cons command history))
                (next left state history)))))))

(defun rh-history-cases (history)
  "The cases of *RH-WANTED* that HISTORY has, as the generator saw it."
  (serapeum:nlet next ((state (make-rh-state)) (commands history) (cases '()))
    (if (endp commands)
        cases
        (next (values (rh-run state (first commands) (first (rh-open-subjects state))))
              (rest commands)
              (append (rh-cases state (first commands)) cases)))))

(alexandria:define-constant +rh-length+ 60)

(define-test after-any-restore-over-real-files-a-start-leaves-everybody-whole-or-gone
  ;; ADR 0012, "Tombstone authority and reconciliation"; ADR 0005, restore cases 1 and 2. The audit is run
  ;; after every command that changes Koseki. WATCHED: in the product, REC-04 left out, a disabled account left,
  ;; no list of the tombstones after step 1; in the driver, a copy that is not put back
  (rh-call
   (lambda (fault)
     (true (check-property "the files do what the model does" (rh-gen-history +rh-length+)
                           (lambda (history)
                             (let ((wrong (funcall fault history)))
                               (or (null wrong) (error "~S" wrong))))
                           :cases 25)))))

(define-test each-disagreement-of-the-plan-is-met-over-real-files
  ;; the table of the verification plan, "Reconciliation". For each row that no history before has met, the
  ;; histories that are to meet it, until one does: the worker of the files chooses its deletion by itself.
  ;; WATCHED, in the generator: nobody disabled; a build that always has the reader. In the
  ;; product: the tombstones forgotten by UNKNOWN-SUBJECTS
  (let ((*rh-met* (make-hash-table))
        (generator (rh-gen-history +rh-length+))
        (histories '()))
    (true (check-property "the histories" generator (lambda (history) (push history histories) t) :cases 300))
    (rh-call
     (lambda (fault)
       (dolist (case *rh-wanted*)
         (serapeum:nlet next ((left histories))
           (unless (or (gethash case *rh-met*) (endp left))
             (when (member case (rh-history-cases (first left)))
               (is equal nil (funcall fault (first left))))
             (next (rest left))))
         (true (gethash case *rh-met*) "~S" case))))))

(define-test every-receipt-is-looked-at-before-the-first-purge-over-real-files
  ;; ADR 0012: "Step 1 finishes for every participant before step 2 starts". The archives lack the purge of the
  ;; first person, Koseki does not know the second, and the process ends after the first repair.
  ;; WATCHED: the order the other way round in the model
  (destructuring-bind (first second &rest others) *rh-subjects*
    (declare (ignore others))
    (let ((history `((:start :reader? t) (:join ,first) (:store ,first "archives") (:copy "archives" 0)
                     (:ask ,first) (:work 9 :release) (:copy "koseki" 0)
                     (:join ,second) (:ask ,second) (:work 9 :release) (:stop)
                     (:put-back "koseki" 0) (:put-back "archives" 0) (:start :reader? t :stops-after 1))))
      ;; or a command did not apply, and was left out
      (is equal '(:tombstone :cut-off) (rh-history-cases history))
      (rh-call (lambda (fault) (is equal nil (funcall fault history)))))))
