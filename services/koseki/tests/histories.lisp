(in-package #:konbini.service.koseki.tests)

;;;; Generated histories of the reference model, their replay against a system under test, and
;;;; the model's accounts as rows. A history is a list of commands with every input written in,
;;;; so the printed list is its trace (the verification plan, "Reproducible traces"): read it
;;;; back and give it to REPLAY-HISTORY!. CHECK-PROPERTY prints the seed and shrinks it.

(defconstant +history-start-ms+ 1790000000000
  "The time at which every history starts.")

;;; Generating

(defparameter *history-login-names* #("ren" "sora" "aoi")
  "Few, so that a claim is often held.")

(defun draw-subject (state source)
  "The subject of an account of STATE; now and then, or when there is none, an unknown one."
  (let ((accounts (state-accounts state)))
    (if (or (null accounts) (zerop (draw-below source 8)))
        (funcall (gen-uuid) source)
        (account-subject (draw-choice source accounts)))))

(defun draw-target (state source)
  "The arguments that name an account and a revision: mostly its own, else one beside it."
  (let* ((subject (draw-subject state source))
         (account (find subject (state-accounts state) :key #'account-subject :test #'string=)))
    (list :subject subject
          :expected-revision (+ (if account (account-revision account) 1)
                                (draw-weighted source '((8 . 0) (1 . -1) (1 . 1)))))))

(defun draw-permissions (source)
  "ADR 0004's vocabulary has one permission so far."
  (draw-choice source '(() ("admin"))))

(defun history-phc (number)
  "A well-formed hash of the current profile that is no password's, another for each NUMBER
under 1000."
  (format nil "$argon2id$v=19$m=65536,t=3,p=4$MDEyMzQ1Njc4OWFiY2RlZg$~3,'0D~A" number
          (make-string 40 :initial-element #\A)))

(defgeneric draw-command (name state source)
  (:documentation "The arguments of a command NAME that is worth trying in STATE, legal or
not, drawn from SOURCE. A package that adds a command to the model adds a method here."))

(defmethod draw-command ((name (eql :create-admin)) state source)
  (list :subject (funcall (gen-uuid) source)
        :login-name (draw-choice source *history-login-names*)
        :phc (history-phc (draw-below source 100))))

(defmethod draw-command ((name (eql :provision-subject)) state source)
  (list :subject (funcall (gen-uuid) source)
        :login-name (draw-choice source *history-login-names*)
        :display-name (draw-choice source #("One" "Two"))
        :permissions (draw-permissions source)))

(defmethod draw-command ((name (eql :read-subject)) state source)
  (list :subject (draw-subject state source)))

(defmethod draw-command ((name (eql :replace-subject)) state source)
  (append (draw-target state source)
          (list :changes
                (append (when (zerop (draw-below source 2))
                          (list :login-name (draw-choice source *history-login-names*)))
                        (when (zerop (draw-below source 2))
                          (list :display-name (draw-choice source #("One" "Two"))))
                        (when (zerop (draw-below source 2))
                          (list :permissions (draw-permissions source)))))))

(defmethod draw-command ((name (eql :disable-subject)) state source)
  (draw-target state source))

(defmethod draw-command ((name (eql :enable-subject)) state source)
  (draw-target state source))

(defmethod draw-command ((name (eql :advance-clock)) state source)
  (list :by-ms (draw-choice source #(1 1000 86400000))))

(defun gen-history (names max-length)
  "A generator of histories of 1 to MAX-LENGTH commands, each named by one of NAMES, a list of
the commands that the system under test has. Each command is drawn from the state that the
model has reached."
  (let ((names (coerce names 'simple-vector)))
    (lambda (source)
      (nlet next ((remaining (1+ (draw-below source max-length)))
                  (state (initial-state +history-start-ms+))
                  (history '()))
        (if (zerop remaining)
            (nreverse history)
            (let* ((name (draw-choice source names))
                   (command (cons name (draw-command name state source))))
              (next (1- remaining) (values (run-command state command))
                    (cons command history))))))))

;;; Replaying

(define-condition history-mismatch (error)
  ((step :initarg :step :reader history-mismatch-step)
   (command :initarg :command :reader history-mismatch-command)
   (expected :initarg :expected :reader history-mismatch-expected)
   (actual :initarg :actual :reader history-mismatch-actual))
  (:report (lambda (condition stream)
             (format stream "~A, SQLite ~A, SBCL ~A: step ~D, ~S~%  expected ~S~%  actual   ~S"
                     +model-version+ (loaded-sqlite-version) (lisp-implementation-version)
                     (history-mismatch-step condition) (history-mismatch-command condition)
                     (history-mismatch-expected condition)
                     (history-mismatch-actual condition))))
  (:documentation "The first step, counted from 1, at which the model and the system under
test differ, in the outcome or, where that agrees, in the accounts."))

(defun replay-history! (history apply! observe)
  "Run HISTORY in the model and in a system under test that starts empty at
+HISTORY-START-MS+, and signal HISTORY-MISMATCH at the first difference. APPLY! is a function
of a command that carries it out through the production port and returns its outcome in the
model's word. OBSERVE is a function of no arguments that returns the accounts as PROJECTION
does. The whole projection is compared after every command, a refused one too, so a write that
no effect names is found. Returns the number of steps.

What the driver of a real service must do in the two functions (WP22):
- map subjects. A command names subjects that the generator made up, and production makes its
  own: APPLY! keeps the pairs, gives production's subject for the model's, and OBSERVE maps back;
- sort again. PROJECTION is in the order of the model's subjects, not of production's;
- map the password. :PHC is an input of the model and an output of production: APPLY! enrolls a
  password of the test's own, and OBSERVE answers the command's :PHC for the string it finds;
- put no real password and no canary in a command. The report of a mismatch, the shrunk input
  and the trace print commands as they are;
- judge the effects itself, where they matter. The model's effects are not compared here: they
  say which writes were due, and only the resulting accounts are looked at."
  (nlet next ((rest history) (step 1) (state (initial-state +history-start-ms+)))
    (if (endp rest)
        (1- step)
        (multiple-value-bind (after outcome) (run-command state (first rest))
          (flet ((compare! (expected actual)
                   (unless (equal expected actual)
                     (error 'history-mismatch :step step :command (first rest)
                                              :expected expected :actual actual))))
            (compare! outcome (funcall apply! (first rest)))
            (compare! (projection after) (funcall observe)))
          (next (rest rest) (1+ step) after)))))

;;; The rows

(defun store-accounts! (connection state)
  "Write the accounts of STATE as rows, by the test's own SQL. No value."
  (dolist (account (state-accounts state) (values))
    (let ((subject (account-subject account)))
      (execute! connection
                "INSERT INTO accounts (subject, login_name, display_name, state, revision, created_at_ms, updated_at_ms) VALUES (?, ?, ?, ?, ?, ?, ?)"
                subject (account-login-name account) (account-display-name account)
                (ecase (account-state account) (:active "active") (:disabled "disabled"))
                (account-revision account) (account-created-at account)
                (account-updated-at account))
      (dolist (permission (account-permissions account))
        (execute! connection "INSERT INTO account_permissions (subject, permission) VALUES (?, ?)"
                  subject permission))
      (when (account-password account)
        (execute! connection
                  "INSERT INTO password_credentials (subject, phc, version) VALUES (?, ?, ?)"
                  subject (first (account-password account)) (second (account-password account)))))))

(defun accounts-in-database (connection)
  "The accounts of the database in the form of PROJECTION."
  (mapcar (lambda (row)
            (destructuring-bind (subject login-name display-name state revision created updated)
                row
              (list :subject subject :login-name login-name :display-name display-name
                    :permissions (mapcar #'first
                                         (query-rows connection "SELECT permission FROM account_permissions WHERE subject = ? ORDER BY permission" subject))
                    :state (cond ((string= state "active") :active)
                                 ((string= state "disabled") :disabled)
                                 (t state))
                    :revision revision :created-at created :updated-at updated
                    :password (first (query-rows connection "SELECT phc, version FROM password_credentials WHERE subject = ?" subject)))))
          (query-rows connection "SELECT subject, login_name, display_name, state, revision, created_at_ms, updated_at_ms FROM accounts ORDER BY subject")))
