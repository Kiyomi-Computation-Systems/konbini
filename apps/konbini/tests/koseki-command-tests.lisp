(in-package #:konbini.app.tests)

;;;; konbini create-admin from the command line to Koseki's database (WP22; ADR 0014, AC 2, 3 and
;;;; 19). The first test makes the one real Argon2id hash; the others use KC-CALL-WITHOUT-HASHING.
;;;; The command beside a real `serve`, two processes and a real lock, is the built executable's.
;;;; Helpers are prefixed KC-.

(alexandria:define-constant +kc-phc+
    "$argon2id$v=19$m=65536,t=3,p=4$MDEyMzQ1Njc4OWFiY2RlZg$001AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
  :test #'string= :documentation "A hash of the current profile that is no password's.")

(defun kc-call-without-hashing (function)
  "Call FUNCTION while every hash is +KC-PHC+."
  (sb-int:encapsulate 'konbini.service.koseki:open-argon2! 'kc-hashing
                      (lambda (open)
                        (declare (ignore open))
                        (konbini.service.koseki:make-argon2
                         :hash-function (lambda (&rest arguments)
                                          (declare (ignore arguments))
                                          (values 0 (copy-seq +kc-phc+)))
                         :verify-function (constantly -35))))
  (unwind-protect (funcall function)
    (sb-int:unencapsulate 'konbini.service.koseki:open-argon2! 'kc-hashing)))

(defmacro kc-without-hashing (&body body)
  `(kc-call-without-hashing (lambda () ,@body)))

(defun kc-entries (directory &rest more)
  "The environment of KS-RUN with Koseki's database in DIRECTORY, and MORE, (NAME . VALUE) pairs."
  (st-entries (mapcar (lambda (pair) (format nil "~A=~A" (car pair) (cdr pair)))
                      (append (mapcar (lambda (pair)
                                        (cons (konbini.lib.config:environment-name (car pair))
                                              (cdr pair)))
                                      (ks-pairs directory))
                              *ks-secrets* more))))

(defun kc-create (directory options &key more (lock-function
                                               #'konbini.lib.sqlite:acquire-database-lock!))
  "SC-RUN of create-admin with OPTIONS, and MORE in the environment."
  (sc-run (cons "create-admin" options) (apply #'kc-entries directory more)
          :factory #'ks-profile :lock-function lock-function))

(defparameter *kc-good* '("--login-name" "Hana" "--password-ref" "env:KS_PASSWORD"))

(defun kc-path (directory) (concatenate 'string directory "koseki.db"))

(defun kc-rows (directory)
  "Every row that the command may write."
  (mapcar (lambda (table)
            (op-query (kc-path directory) (format nil "SELECT * FROM ~A ORDER BY 1, 2" table)))
          '("accounts" "account_permissions" "password_credentials" "audit_events")))

(defun kc-check-silent (text)
  "TEXT, what the command wrote, holds no secret, no login name and no reference."
  (dolist (value (list *ks-password* "canary" "argon2" "hana" "KS_"))
    (false (search value text :test #'char-equal) "~A is in ~A" value text)))

(defun kc-check-refused (reason directory options &rest keys)
  "Run create-admin and check that it is refused with REASON: status 1 and one line. The line."
  (multiple-value-bind (status lines err) (apply #'kc-create directory options keys)
    (is = 1 status "~A" reason)
    (is equal "" err "~A" reason)
    (is = 1 (length lines) "~A: ~S" reason lines)
    (let ((line (first lines)))
      (true (op-field? line "event" "\"command_failed\"") "~A" line)
      (true (op-field? line "command" "\"create-admin\"") "~A" line)
      (true (op-field? line "service" "\"koseki\"") "~A" line)
      (true (op-field? line "reason" (format nil "\"~A\"" reason)) "~A is not in ~A" reason line)
      (kc-check-silent (format nil "~A" line))
      line)))

(define-test create-admin-prints-the-new-subject-once-and-refuses-the-name-the-second-time
  (with-sc-directory (directory)
    (is = 0 (ks-run directory "migrate" "koseki"))
    (flet ((subjects ()
             (op-query (kc-path directory) "SELECT subject FROM accounts ORDER BY subject")))
      ;; the one real hash of this file
      (multiple-value-bind (status lines err)
          (ks-run directory "create-admin" "--login-name" "Hana" "--password-ref" "env:KS_PASSWORD")
        (is = 0 status)
        (is equal "" err)
        (is = 1 (length lines))
        (kc-check-silent (first lines))
        (true (op-field? (first lines) "event" "\"admin_created\""))
        (true (op-field? (first lines) "level" "\"info\""))
        (true (op-field? (first lines) "service" "\"koseki\""))
        (true (op-field? (first lines) "subject_id"
                         (format nil "\"~A\"" (first (first (subjects)))))))
      (is eq :current (konbini.service.koseki:phc-standing
                       (first (first (op-query (kc-path directory)
                                               "SELECT phc FROM password_credentials")))))
      (let ((before (kc-rows directory)))
        (is equal '(1 1 1 1) (mapcar #'length before))
        (kc-without-hashing (kc-check-refused "login_name_conflict" directory *kc-good*))
        (is equal before (kc-rows directory))))))

(define-test create-admin-takes-a-display-name-and-a-password-from-a-file
  (with-sc-directory (directory)
    (is = 0 (ks-run directory "migrate" "koseki"))
    (let ((file (concatenate 'string directory "password")))
      (alexandria:write-string-into-file (format nil "~A~%" *ks-password*) file)
      (is = 0 (kc-without-hashing
                (kc-create directory (list "--display-name" "Hana Sato" "--login-name" "Hana"
                                           "--password-ref" (format nil "file:~A" file)))))
      (is equal '(("hana" "Hana Sato"))
          (op-query (kc-path directory) "SELECT login_name, display_name FROM accounts"))))
  (true (search (format nil "~%  create-admin --login-name NAME --password-ref REFERENCE [--display-name TEXT]~%")
                (nth-value 1 (sc-parse #'ks-profile "--help")))))

(define-test each-refusal-of-create-admin-is-one-line-and-writes-nothing
  (with-sc-directory (directory)
    (is = 0 (ks-run directory "migrate" "koseki"))
    (let ((before (kc-rows directory)))
      (dolist (row '(("login_name_invalid" "ha na" "Hana" "canary~~~password~~~")
                     ("display_name_invalid" "hana" " " "canary~~~password~~~")
                     ("password_too_short" "hana" "Hana" "canary~~~shrt")
                     ("password_blocked" "hana" "Hana" "CANARY~~~blocklisted~~~")))
        (destructuring-bind (reason login-name display-name password) row
          (kc-check-refused reason directory
                            (list "--login-name" login-name "--display-name" display-name
                                  "--password-ref" "env:KS_TRIED")
                            :more (list (cons "KS_TRIED" password)))))
      (kc-check-refused "password_too_long" directory
                        '("--login-name" "hana" "--password-ref" "env:KS_TRIED")
                        :more (list (cons "KS_TRIED" (make-string 257 :initial-element #\x))))
      (true (op-field? (kc-check-refused "secret_unresolvable" directory
                                         '("--login-name" "hana" "--password-ref" "env:KS_ABSENT"))
                       "option" "\"password-ref\""))
      (is equal before (kc-rows directory)))))

(define-test create-admin-takes-no-password-as-an-argument
  ;; ADR 0014, AC 3: "rejects a literal password argument"
  (dolist (options (list (list "--login-name" "Hana" "--password-ref" *ks-password*)
                         (list "--login-name" "Hana" "--password" *ks-password*)
                         (list "--login-name" "Hana" "--password-ref" "env:X" *ks-password*)
                         (list "--login-name" "Hana"
                               (format nil "--password-ref=~A" *ks-password*))))
    (multiple-value-bind (status out err action) (apply #'sc-parse #'ks-profile "create-admin"
                                                        options)
      (is = 2 status)
      (is equal "" out)
      (is eq nil action)
      (false (search "canary" err)))))

(defun kc-unreadable-stream (output)
  "A two-way stream onto OUTPUT of which every read signals: its input is closed."
  (let ((input (make-string-input-stream "canary")))
    (prog1 (make-two-way-stream input output)
      (close input))))

(define-test create-admin-reads-nothing-from-standard-input
  ;; ADR 0014, AC 3: "reads nothing from standard input"; "never prompts"
  (fail (read-char (kc-unreadable-stream (make-broadcast-stream))))
  (with-sc-directory (directory)
    (is = 0 (ks-run directory "migrate" "koseki"))
    (let ((asked (make-string-output-stream)))
      (let* ((*standard-input* (kc-unreadable-stream asked))
             (*query-io* *standard-input*)
             (*terminal-io* *standard-input*))
        (is = 0 (kc-without-hashing (kc-create directory *kc-good*)))
        ;; nor does it ask for what is not there
        (kc-check-refused "secret_unresolvable" directory
                          '("--login-name" "ren" "--password-ref" "env:KS_ABSENT")))
      (is equal "" (get-output-stream-string asked)))))

(define-test create-admin-beside-a-held-lock-writes-nothing
  ;; ADR 0014, AC 19; ADR 0005, AC 7; ADR 0012, AC 42
  (with-sc-directory (directory)
    (is = 0 (ks-run directory "migrate" "koseki"))
    (let ((before (kc-rows directory))
          (locked '()))
      (kc-check-refused "operator_lock_held" directory *kc-good* :lock-function #'op-refusing-lock)
      (is equal before (kc-rows directory))
      ;; the lock is of Koseki's database, and it is taken before anything is written
      (is = 0 (kc-without-hashing
                (kc-create directory *kc-good*
                           :lock-function (lambda (path)
                                            (push (list path (equal before (kc-rows directory)))
                                                  locked)
                                            (konbini.lib.sqlite:acquire-database-lock! path)))))
      (is equal (list (list (kc-path directory) t)) locked))))

(define-test create-admin-needs-a-migrated-database-and-makes-none
  ;; ADR 0014: "requires a valid, fully migrated Koseki database, and does not migrate"
  (with-sc-directory (directory)
    (true (op-field? (kc-check-refused "database_not_migrated" directory *kc-good*)
                     "detail" "\"fresh\""))
    (false (probe-file (kc-path directory)))
    ;; all but the last migration
    (let ((registry (konbini.service.koseki:koseki-registry)))
      (ctf-migrate! directory "koseki"
                    (konbini.lib.sqlite:make-registry
                     "koseki" (butlast (konbini.lib.sqlite:registry-migrations registry)))))
    (let ((history (op-history (kc-path directory))))
      (true (op-field? (kc-check-refused "database_not_migrated" directory *kc-good*)
                       "detail" "\"pending\""))
      (is equal history (op-history (kc-path directory)))
      (is equal '(() () () ()) (kc-rows directory)))))

;;; audit (WP27)

(define-test kc-audit-runs-beside-a-started-application-and-takes-no-lock
  ;; The plan's "audit beside a started application". WATCHED: the command declared :writes? t
  (ks-call-with-application
   (lambda (application port events path)
     (declare (ignore application port events path))
     (let ((directory (directory-namestring path)))
       (multiple-value-bind (status lines err)
           (sc-run '("audit") (kc-entries directory) :factory #'ks-profile
                   :lock-function #'op-refusing-lock)
         (is = 0 status)
         (is equal "" err)
         (let ((line (sv-line-with lines "audit_completed")))
           (true (op-field? line "service" "\"koseki\"") "~A" lines)))))))
