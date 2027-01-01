(in-package #:konbini.app.tests)

;;;; The operator commands of a service (Phase 3 plan, WP11; ADR 0014, "First
;;;; administrator"; ADR 0005, "Operator command lock" and AC 7; MD-LIF-104):
;;;; from the command line to the database, over the full profile, whose
;;;; Koseki has a command that writes, create-admin, and whose fake-akaibu one that reads.
;;;; The built executable's are in scripts/tests/full-test.sh.

(defparameter *sc-secret* "canary-7d1f-password"
  "The secret the tests give by reference: no output may hold it.")

(defun sc-facts (factory)
  "The facts of a build whose profile FACTORY makes."
  (make-build-facts :version "9.9.9" :profile "full" :revision "0123abc"
                    :profile-factory factory))

(defun sc-parse (factory &rest arguments)
  "The values of COMMAND-OUTCOME for ARGUMENTS in a build of FACTORY."
  (command-outcome arguments (sc-facts factory) 1024))

(defun sc-path (directory service)
  (format nil "~A~A.db" directory service))

(defun sc-entries (directory &rest more)
  "The environment of the full profile with its databases in DIRECTORY, Koseki's references and
what they resolve to, and MORE."
  (st-entries
   (append (mapcar (lambda (pair)
                     (format nil "~A=~A" (konbini.lib.config:environment-name (car pair)) (cdr pair)))
                   (ks-pairs directory))
           (mapcar (lambda (secret) (format nil "~A=~A" (car secret) (cdr secret))) (symbol-value '*ks-secrets*))
           (list (format nil "KONBINI_FAKE_AKAIBU_DATABASE_PATH=~A"
                         (sc-path directory "akaibu"))
                 (format nil "SC_SECRET=~A" *sc-secret*))
           more)))

(defun sc-catching-errors (stream function)
  "The values of FUNCTION with what is written to standard error on this thread in STREAM: every variable
through which a command can write there. A command runs on the calling thread."
  (let ((*error-output* stream)
        (*trace-output* stream)
        (sb-sys:*stderr* stream))
    (funcall function)))

(defun sc-run (arguments entries &rest keys &key (factory #'konbini.app.full:make-full-profile)
                                           &allow-other-keys)
  "Parse and run the command line ARGUMENTS with the environment ENTRIES, as the
toplevel does; KEYS go to RUN-OPERATOR-COMMAND!. The exit status, the lines of
standard output and the text of standard error."
  (multiple-value-bind (status out err action) (apply #'sc-parse factory arguments)
    (if (null action)
        (values status (sv-lines out) err)
        (let ((output (make-string-output-stream))
              (errors (make-string-output-stream)))
          (values (sc-catching-errors
                   errors
                   (lambda ()
                     (apply #'run-operator-command!
                            action (funcall factory) (sc-facts factory)
                            :environment (lambda () entries) :output output
                            :write-failure (lambda (line)
                                             (write-line line errors)
                                             (true nil "a failure line: ~A" line))
                            (alexandria:remove-from-plist keys :factory))))
                  (sv-lines output)
                  (get-output-stream-string errors))))))

(defmacro with-sc-directory ((directory) &body body)
  `(call-with-spine-directory (lambda (,directory) ,@body)))

(defun sc-migrate! (directory &rest services)
  "Migrate the databases of SERVICES, names of the full profile."
  (dolist (service services)
    (is = 0 (sc-run (list "migrate" service) (sc-entries directory)))))

(defun sc-accounts (directory)
  "The login names of the accounts of Koseki's database, in order."
  (mapcar #'first (op-query (sc-path directory "koseki")
                            "SELECT login_name FROM accounts ORDER BY login_name")))

(defparameter *sc-add* '("create-admin" "--login-name" "ada" "--password-ref" "env:SC_SECRET")
  "The command line that creates the administrator ada.")

;;; Parsed, listed and run

(define-test a-services-command-is-parsed-listed-and-run
  ;; ADR 0014: konbini create-admin --login-name NAME --password-ref REFERENCE
  (multiple-value-bind (status out err action)
      (apply #'sc-parse #'konbini.app.full:make-full-profile *sc-add*)
    (is = 0 status)
    (is equal "" out)
    (is equal "" err)
    (true action))
  (true (search (format nil "~%  create-admin --login-name NAME --password-ref REFERENCE [--display-name TEXT]~%")
                (nth-value 1 (sc-parse #'konbini.app.full:make-full-profile "--help"))))
  (with-sc-directory (directory)
    (sc-migrate! directory "koseki")
    (multiple-value-bind (status lines err) (sc-run *sc-add* (sc-entries directory))
      (is = 0 status)
      (is equal "" err)
      (is = 1 (length lines))
      (true (op-field? (sv-line-with lines "admin_created") "service" "\"koseki\"")))
    (is equal '("ada") (sc-accounts directory))))

(define-test a-command-of-a-service-that-is-not-in-the-profile-does-not-exist
  ;; ADR 0002: a profile holds what it compiles in, and no more.
  (dolist (factory (list #'konbini.app.spine:make-spine-profile nil))
    (multiple-value-bind (status out err action) (apply #'sc-parse factory *sc-add*)
      (is = 2 status)
      (is equal "" out)
      (is eq nil action)
      (is equal "konbini: unknown command: create-admin" (first (sv-lines err))))
    (let ((help (nth-value 1 (sc-parse factory "--help"))))
      (false (search "create-admin" help))
      (false (search "count-items" help)))))

(define-test the-help-lists-the-commands-of-the-services-in-profile-order-once
  (let ((lines (sv-lines (nth-value 1 (sc-parse #'konbini.app.full:make-full-profile "--help"))))
        (plain (sv-lines (nth-value 1 (sc-parse nil "--help"))))
        (added '("  create-admin --login-name NAME --password-ref REFERENCE [--display-name TEXT]"
                 "              create an administrator; REFERENCE is env:NAME or file:/absolute/path"
                 "  audit"
                 "              check the accounts database and change nothing"
                 "  count-items"
                 "              say how many items the archives hold")))
    (let ((at (search added lines :test #'equal)))
      (true at)
      (is equal plain (append (subseq lines 0 at) (subseq lines (+ at (length added)))))
      ;; between the commands and the options
      (is equal "              secrets redacted" (nth (1- at) lines))
      (true (alexandria:starts-with-subseq "  --version" (nth (+ at (length added)) lines))))))

(define-test the-names-no-service-may-take-are-the-applications-commands
  (let ((listed (mapcan (lambda (line)
                          (if (and (< 2 (length line)) (string= "  " line :end2 2)
                                   (alpha-char-p (char line 2)))
                              (list (subseq line 2 (position #\Space line :start 2)))
                              '()))
                        (sv-lines (nth-value 1 (sc-parse nil "--help"))))))
    (is equal (sort (list* "help" "version" listed) #'string<)
        (sort (copy-list konbini.app::+application-command-names+) #'string<))))

;;; Usage errors

(define-test a-command-line-that-is-not-the-commands-is-a-usage-error-that-echoes-nothing
  (dolist (row '((() "create-admin needs --login-name NAME")
                 (("--login-name" "ada") "create-admin needs --password-ref REFERENCE")
                 (("--password-ref" "env:X") "create-admin needs --login-name NAME")
                 (("--login-name") "--login-name needs a value")
                 (("--login-name" "") "--login-name needs a value")
                 (("--login-name" "--password-ref" "env:X") "--login-name needs a value")
                 (("--login-name" "hunter2" "--login-name" "hunter2" "--password-ref" "env:X")
                  "--login-name is given twice")
                 (("--login-name" "hunter2" "--password-ref" "env:X" "hunter2")
                  "create-admin takes nothing besides its options")
                 (("koseki" "--login-name" "hunter2" "--password-ref" "env:X")
                  "create-admin takes nothing besides its options")
                 (("--login-name" "hunter2" "--password-ref" "env:X" "--password" "hunter2")
                  "create-admin does not have an option that was given")
                 (("--password-ref=hunter2")
                  "create-admin does not have an option that was given")
                 (("--") "create-admin does not have an option that was given")
                 ;; ADR 0014: "never accepts a literal password argument"
                 (("--login-name" "ada" "--password-ref" "hunter2")
                  "--password-ref must be env:NAME or file:/absolute/path")
                 (("--login-name" "ada" "--password-ref" "file:hunter2")
                  "--password-ref must be env:NAME or file:/absolute/path")
                 (("--login-name" "ada" "--password-ref" "env:hunter2!")
                  "--password-ref must be env:NAME or file:/absolute/path")))
    (destructuring-bind (arguments message) row
      (multiple-value-bind (status out err action)
          (apply #'sc-parse #'konbini.app.full:make-full-profile "create-admin" arguments)
        (is = 2 status "~S" arguments)
        (is equal "" out "~S" arguments)
        (is eq nil action "~S" arguments)
        (is equal (format nil "konbini: ~A" message) (first (sv-lines err)))
        (true (search "Usage: konbini COMMAND" err))
        (true (search "  create-admin --login-name NAME" err))
        (false (search "hunter2" err) "~S is echoed" arguments))))
  (is = 2 (sc-parse #'konbini.app.full:make-full-profile "count-items" "x")))

(define-test the-options-of-a-command-stand-in-any-order
  (dolist (arguments '(("--login-name" "ada" "--password-ref" "env:X")
                       ("--password-ref" "env:X" "--login-name" "ada")))
    (let ((action (nth-value 3 (apply #'sc-parse #'konbini.app.full:make-full-profile
                                      "create-admin" arguments))))
      (is equal '(:service-command :service "koseki" :command "create-admin")
          (subseq action 0 5))
      (let ((options (getf (rest action) :options)))
        (is = 4 (length options))
        (is equal "ada" (getf options :login-name))
        (is eq :env (konbini.lib.config:secret-reference-scheme (getf options :password-ref)))
        ;; an action that is printed shows no payload
        (false (search "env:X" (prin1-to-string action)))))))

;;; A command that is refused

(defun sc-refused (reason arguments entries &rest keys)
  "Run ARGUMENTS and check that the command is refused with REASON: status 1, and one
line, the event command_failed, that holds no value given. The line."
  (multiple-value-bind (status lines err) (apply #'sc-run arguments entries keys)
    (is = 1 status "~A" reason)
    (is = 1 (length lines) "~A: ~S" reason lines)
    (is equal "" err)
    (let ((line (first lines)))
      (true (op-field? line "event" "\"command_failed\"") "~A" line)
      (true (op-field? line "reason" (format nil "\"~A\"" reason)) "~A" line)
      (true (op-field? line "command" (format nil "\"~A\"" (first arguments))) "~A" line)
      (dolist (value (cons *sc-secret* '("SC_" "\"ada\"" "/")))
        (false (search value line) "~A is in ~A" value line))
      line)))

(define-test a-commands-own-refusal-is-one-event-and-writes-nothing
  (with-sc-directory (directory)
    (sc-migrate! directory "koseki")
    (is = 0 (sc-run *sc-add* (sc-entries directory)))
    (let ((line (sc-refused "login_name_conflict" *sc-add* (sc-entries directory))))
      (true (op-field? line "service" "\"koseki\"")))
    (is equal '("ada") (sc-accounts directory))
    (is equal '((1)) (op-query (sc-path directory "koseki")
                               "SELECT count(*) FROM password_credentials"))))

(define-test the-command-of-a-disabled-service-is-refused-and-listed
  ;; MD-LIF-104. The help is made from the profile, which knows no configuration.
  (with-sc-directory (directory)
    (sc-migrate! directory "koseki" "fake-akaibu")
    (multiple-value-bind (status lines) (sc-run '("count-items") (sc-entries directory))
      (is = 0 status)
      (is = 1 (length lines))
      (true (op-field? (first lines) "event" "\"items_counted\""))
      (true (op-field? (first lines) "service" "\"fake-akaibu\""))
      (true (op-field? (first lines) "item_count" "0")))
    (let ((line (sc-refused
                 "service_disabled" '("count-items")
                 (sc-entries directory "KONBINI_APPLICATION_SERVICE_FAKE_AKAIBU_ENABLED=false"))))
      (true (op-field? line "service" "\"fake-akaibu\"")))
    (true (search "  count-items"
                  (nth-value 1 (sc-parse #'konbini.app.full:make-full-profile "--help"))))))

(define-test a-writing-command-takes-its-databases-lock-before-anything-and-a-reading-one-none
  (with-sc-directory (directory)
    (sc-migrate! directory "koseki" "fake-akaibu")
    (sc-refused "operator_lock_held" *sc-add* (sc-entries directory)
                :lock-function #'op-refusing-lock)
    (is equal '() (sc-accounts directory))
    ;; the lock comes before the look at the database and at the secret
    (sc-refused "operator_lock_held"
                '("create-admin" "--login-name" "ada" "--password-ref" "env:SC_ABSENT")
                (sc-entries (concatenate 'string directory "absent/"))
                :lock-function #'op-refusing-lock)
    ;; and the command holds it for its own database alone
    (let ((locked '()))
      (is = 0 (sc-run *sc-add* (sc-entries directory)
                      :lock-function (lambda (path)
                                       (push path locked)
                                       (konbini.lib.sqlite:acquire-database-lock! path))))
      (is equal (list (sc-path directory "koseki")) locked))
    (is = 0 (sc-run '("count-items") (sc-entries directory) :lock-function #'op-no-lock))))

(define-test a-command-needs-a-migrated-database-and-does-not-migrate
  (with-sc-directory (directory)
    (true (op-field? (sc-refused "database_not_migrated" *sc-add* (sc-entries directory))
                     "detail" "\"fresh\""))
    (false (probe-file (sc-path directory "koseki")))
    (sc-refused "database_not_migrated" '("count-items") (sc-entries directory))
    (false (probe-file (sc-path directory "akaibu")))
    ;; one migration of the two
    (let ((path (sc-path directory "koseki"))
          (registry (konbini.service.koseki:koseki-registry)))
      (konbini.lib.sqlite:migrate-database!
       (konbini.lib.sqlite:acquire-database-lock! path)
       (konbini.lib.sqlite:make-registry
        "koseki" (subseq (konbini.lib.sqlite:registry-migrations registry) 0 1))
       (constantly "2026-01-01T00:00:00Z") "test")
      (true (op-field? (sc-refused "database_not_migrated" *sc-add* (sc-entries directory))
                       "detail" "\"pending\""))
      (is equal '("0001-accounts") (mapcar #'first (op-history path)))
      (is equal '() (sc-accounts directory)))))

(define-test a-command-checks-the-whole-configuration
  ;; MD-LIF-94: as `serve`, and as the other commands
  (with-sc-directory (directory)
    (sc-migrate! directory "koseki")
    (flet ((problem (entries)
             (multiple-value-bind (status lines) (sc-run *sc-add* entries)
               (is = 1 status)
               (true (sv-line-with lines "configuration_invalid"))
               (is equal '() (sc-accounts directory))
               (sv-line-with lines "configuration_problem"))))
      (true (op-field? (problem (remove-if (lambda (entry)
                                             (search "PUBLIC_ORIGIN" entry))
                                           (sc-entries directory)))
                       "names" "\"application.public-origin\""))
      ;; a key of another service
      (true (op-field? (problem (sc-entries directory
                                            "KONBINI_FAKE_AKAIBU_DATABASE_POOL_SIZE=none"))
                       "names" "\"fake-akaibu.database.pool-size\"")))))

(define-test a-secret-that-cannot-be-resolved-refuses-the-command
  (with-sc-directory (directory)
    (sc-migrate! directory "koseki")
    (flet ((add (reference) (list "create-admin" "--login-name" "ada" "--password-ref" reference)))
      (dolist (reference (list "env:SC_ABSENT" "env:SC_PADDED"
                               (format nil "file:~Aabsent" directory)))
        (true (op-field? (sc-refused "secret_unresolvable" (add reference)
                                     (sc-entries directory "SC_PADDED= x"))
                         "option" "\"password-ref\"")))
      (sc-refused "secret_too_large" (add "env:SC_LONG")
                  (sc-entries directory (format nil "SC_LONG=~A"
                                                (make-string 4097 :initial-element #\x))))
      (is equal '() (sc-accounts directory))
      (let ((file (concatenate 'string directory "secret")))
        (alexandria:write-string-into-file (format nil "~A~%" *sc-secret*) file)
        (is = 0 (sc-run (add (format nil "file:~A" file)) (sc-entries directory)))
        ;; the stored hash is of the file's secret without its end of line
        (let ((phc (first (first (op-query (sc-path directory "koseki")
                                           "SELECT phc FROM password_credentials")))))
          (konbini.service.koseki:with-hash-slot
              (slot (konbini.service.koseki:make-password-hasher
                     (konbini.service.koseki:open-argon2!)
                     :random-octets (lambda (count)
                                      (make-array count :element-type '(unsigned-byte 8)
                                                        :initial-element 1))
                     :slots 1 :wait-ms 10000))
            (true (konbini.service.koseki:verify-password
                   slot phc (konbini.service.koseki:make-password *sc-secret*)))
            (false (konbini.service.koseki:verify-password
                    slot phc (konbini.service.koseki:make-password
                              (format nil "~A~%" *sc-secret*))))))))))

;;; What the function is given and what becomes of its answer, with a command of the
;;; test's own on Koseki

(defun sc-factory (function &key (writes? t)
                              (constructor #'konbini.service.koseki:make-koseki-service))
  "A factory of a profile with Koseki alone, whose command `probe` calls FUNCTION."
  (lambda ()
    (make-profile
     :id :full
     :services
     (list (make-service-spec
            :id :koseki :required? t :database? t
            :migration-registry #'konbini.service.koseki:koseki-registry
            :declarations (konbini.service.koseki:koseki-declarations "koseki")
            :rules (konbini.service.koseki:koseki-rules "koseki")
            :constructor constructor
            :commands (list (make-operator-command
                             :id :probe :description "a test's" :writes? writes?
                             :options (list (make-command-option :id :word)
                                            (make-command-option :id :key :secret? t))
                             :function function)))))))

(defun sc-probe-entries (directory)
  "SC-ENTRIES without the key of a service the probe's profile has not."
  (remove-if (lambda (entry) (search "AKAIBU" entry)) (sc-entries directory)))

(defmacro with-sc-probe-directory ((directory) &body body)
  `(with-sc-directory (,directory)
     (sc-migrate! ,directory "koseki")
     ,@body))

(define-test a-command-is-given-its-service-a-connection-and-its-options
  (with-sc-probe-directory (directory)
    (let ((given '())
          (constructed '())
          (entries (sc-probe-entries directory)))
      (flet ((run (&rest arguments)
               (setf given '())
               (is = 0 (sc-run (cons "probe" arguments) entries
                               :wall-clock (constantly 1700000000123)
                               :factory (sc-factory
                                         (lambda (service connection &rest options)
                                           (setf given (list service connection options
                                                             (konbini.lib.sqlite:connection-open?
                                                              connection)))
                                           :done)
                                         :constructor
                                         (lambda (&rest keys)
                                           (setf constructed keys)
                                           (apply #'konbini.service.koseki:make-koseki-service
                                                  keys)))))
               (third given)))
        (is equal '() (run))
        (is equal '(:word "a") (run "--word" "a"))
        (let ((options (run "--key" "env:SC_SECRET" "--word" "a")))
          (is = 4 (length options))
          (is equal "a" (getf options :word))
          (is equal *sc-secret* (konbini.lib.config:reveal-secret (getf options :key))))
        (destructuring-bind (service connection options open?) given
          (declare (ignore options))
          ;; the service is not started: it has no pool
          (false (konbini.service.koseki:koseki-pool service))
          (is equal (sc-path directory "koseki")
              (konbini.lib.sqlite:connection-path connection))
          (is eq :worker (konbini.lib.sqlite:connection-role connection))
          (true open?)
          (false (konbini.lib.sqlite:connection-open? connection)))
        ;; what `serve` gives a constructor, so that a command shares a handler's code
        (is = 1700000000123 (funcall (getf constructed :wall-clock)))
        (is = 16 (length (funcall (getf constructed :random-octets) 16)))
        (is = 32 (length (getf constructed :process-generation)))
        (dolist (key '(:clock :jitter :report-worker-event :log-event))
          (true (functionp (getf constructed key)) "~S" key))
        (true (evenp (length (getf constructed :worker-settings))))))))

(define-test a-reading-command-is-given-a-connection-that-checks
  (with-sc-probe-directory (directory)
    (let ((role nil))
      (is = 0 (sc-run '("probe") (sc-probe-entries directory)
                      :factory (sc-factory (lambda (service connection)
                                             (declare (ignore service))
                                             (setf role (konbini.lib.sqlite:connection-role
                                                         connection))
                                             :done)
                                           :writes? nil)))
      (is eq :verifier role))))

(define-test a-reading-command-cannot-write
  ;; ADR 0005: what writes takes the lock, and a reading command took none.
  (with-sc-probe-directory (directory)
    (flet ((insert (connection)
             (konbini.lib.sqlite:execute!
              connection
              "INSERT INTO accounts VALUES ('unlocked', 'unlocked', 'U', 'active', 1, 1, 1)")))
      (dolist (write (list #'insert
                           (lambda (connection)
                             (konbini.lib.sqlite:with-write-transaction (connection)
                               (insert connection)))
                           (lambda (connection)
                             (konbini.lib.sqlite:with-read-transaction (connection)
                               (insert connection)))))
        (true (op-field? (sc-refused "database_error" '("probe") (sc-probe-entries directory)
                                     :factory (sc-factory (lambda (service connection)
                                                            (declare (ignore service))
                                                            (funcall write connection)
                                                            :done)
                                                          :writes? nil))
                         "condition" "\"CONNECTION-MISUSE\""))
        (is equal '() (sc-accounts directory))))))

(define-test a-commands-refusal-cannot-pass-for-one-of-the-applications
  (with-sc-probe-directory (directory)
    (dolist (reason '("operator_lock_held" "service_disabled" "database_not_migrated"
                      "construction_failed" "secret_unresolvable" "secret_too_large"
                      "command_error" "answer_invalid" "database_busy" "backup_required"))
      (true (op-field? (sc-refused "command_error" '("probe") (sc-probe-entries directory)
                                   :factory (sc-factory (lambda (service connection)
                                                          (declare (ignore service connection))
                                                          (values :refused reason))))
                       "detail" "\"answer_invalid\"")
            "~A" reason))))

(defun sc-form-reasons (form)
  "Two values over FORM and the forms in it: the reasons given to %REFUSE, and the forms
of those the source does not show."
  (let ((reasons '())
        (unknown '()))
    (labels ((walk (form)
               (when (consp form)
                 (let ((reason (cond ((au-named? (first form) "%REFUSE") (rest form))
                                     ((and (au-named? (first form) "APPLY")
                                           (equal '(function konbini.app::%refuse) (second form)))
                                      (cddr form)))))
                   (when reason
                     (multiple-value-bind (literals complete?) (au-literals (first reason))
                       (setf reasons (append literals reasons))
                       (unless complete?
                         (push (au-text (first reason)) unknown)))))
                 (walk-list form)))
             (walk-list (rest)
               (when (consp rest)
                 (walk (car rest))
                 (walk-list (cdr rest)))))
      (walk form))
    (values reasons unknown)))

(defun sc-database-reasons (forms)
  "The first string of each clause of the TYPECASE of %DATABASE-REASON in FORMS."
  (let* ((definition (find-if (lambda (form)
                                (and (consp form) (au-named? (second form) "%DATABASE-REASON")))
                              forms))
         (typecase (third (alexandria:lastcar definition))))
    (true (au-named? (first typecase) "TYPECASE"))
    (mapcar (lambda (clause) (second (second clause))) (cddr typecase))))

(define-test the-list-of-the-applications-reasons-is-what-its-source-gives
  (let ((forms (au-source-forms)))
    (multiple-value-bind (reasons unknown)
        (sc-form-reasons (remove-if (lambda (form)
                                      (and (consp form) (au-named? (second form) "%REFUSE")))
                                    forms))
      ;; the one place that passes on a reason, the function's own
      (is equal '("REASON") unknown)
      (is equal (sort (remove-duplicates
                       ;; answer_invalid is a detail, and kept from being a reason
                       (list* "answer_invalid" (append reasons (sc-database-reasons forms)))
                       :test #'equal)
                      #'string<)
          konbini.app::+command-reasons+))))

(define-test a-command-that-logs-the-applications-own-event-fails-once
  (with-sc-probe-directory (directory)
    (let ((log nil))
      (true (op-field? (sc-refused
                        "command_error" '("probe") (sc-probe-entries directory)
                        :factory
                        (sc-factory (lambda (service connection)
                                      (declare (ignore service connection))
                                      (funcall log (konbini.lib.logging:make-event
                                                    0 :error "command_failed"))
                                      :done)
                                    :constructor
                                    (lambda (&rest keys)
                                      (setf log (getf keys :log-event))
                                      :a-service)))
                       "condition" "\"EVENT-CODE-RESERVED\"")))))

(define-test a-command-constructs-its-own-service-once-and-no-other
  (with-sc-directory (directory)
    (sc-migrate! directory "koseki")
    (let ((constructed '()))
      (flet ((service (id &rest more)
               (apply #'make-service-spec
                      :id id :required? t :database? t
                      :constructor (lambda (&key name &allow-other-keys)
                                     (push name constructed)
                                     :a-service)
                      :migration-registry #'konbini.service.koseki:koseki-registry
                      more)))
        (is = 0 (sc-run '("probe") (sc-entries directory)
                        :factory
                        (lambda ()
                          (make-profile
                           :id :full
                           :services (list (service :fake-akaibu)
                                           (service :koseki
                                                    :declarations (konbini.service.koseki:koseki-declarations "koseki")
                                                    :rules (konbini.service.koseki:koseki-rules "koseki")
                                                    :commands
                                                    (list (make-operator-command
                                                           :id :probe :description "a test's"
                                                           :function (constantly :done)))))))))
        (is equal '("koseki") constructed)))))

(define-test a-command-that-fails-is-one-event-with-no-value-in-it
  (with-sc-probe-directory (directory)
    (flet ((refused (reason function &rest keys)
             (apply #'sc-refused reason '("probe" "--word" "ada" "--key" "env:SC_SECRET")
                    (sc-probe-entries directory)
                    :factory (apply #'sc-factory function keys) '())))
      (flet ((answering (&rest values)
               (lambda (service connection &rest options)
                 (declare (ignore service connection options))
                 (values-list values))))
        (refused "too_short" (answering :refused "too_short"))
        ;; an answer that is none: a reason could hold a value
        (dolist (values (list '(nil) '() '(t) '(:refused) (list :refused *sc-secret*)
                              '(:refused :too-short)))
          (true (op-field? (refused "command_error" (apply #'answering values))
                           "detail" "\"answer_invalid\"")
                "~S" values)))
      ;; an ERROR: its type, never its report
      (true (op-field? (refused "command_error"
                                (lambda (service connection &key word key)
                                  (declare (ignore service connection))
                                  (error "~A ~A" word (konbini.lib.config:reveal-secret key))))
                       "condition" "\"SIMPLE-ERROR\""))
      ;; an error of the database: the reason the other commands give
      (refused "database_error" (lambda (service connection &rest options)
                                  (declare (ignore service options))
                                  (konbini.lib.sqlite:execute! connection "INSERT INTO none (a) VALUES (1)")
                                  :done))
      (dolist (constructor (list (constantly nil)
                                 (lambda (&rest keys)
                                   (declare (ignore keys))
                                   (error "~A" *sc-secret*))))
        (refused "construction_failed" (constantly :done) :constructor constructor)))))

(define-test a-command-that-is-left-halfway-writes-nothing-and-closes-its-connection
  (with-sc-probe-directory (directory)
    (let ((used nil))
      (flet ((leaving (function)
               (sc-factory (lambda (service connection &rest options)
                             (declare (ignore service options))
                             (setf used connection)
                             (konbini.lib.sqlite:with-write-transaction (connection)
                               (konbini.lib.sqlite:execute!
                                connection
                                "INSERT INTO accounts VALUES ('half', 'half', 'H', 'active', 1, 1, 1)")
                               (funcall function))
                             :done))))
        (sc-refused "command_error" '("probe") (sc-probe-entries directory)
                    :factory (leaving (lambda () (error "halfway"))))
        (false (konbini.lib.sqlite:connection-open? used))
        (is equal '() (sc-accounts directory))
        ;; a signal, as the toplevel's handler makes it
        (multiple-value-bind (status lines)
            (sc-run '("probe") (sc-probe-entries directory)
                    :factory (leaving (lambda ()
                                        (error 'command-interrupted :signal-number 15))))
          (is = 143 status)
          (is = 1 (length lines))
          (true (op-field? (first lines) "event" "\"command_interrupted\""))
          (true (op-field? (first lines) "command" "\"probe\"")))
        (false (konbini.lib.sqlite:connection-open? used))
        (is equal '() (sc-accounts directory))))))

(defun sc-opened (function)
  "The paths of the databases opened while FUNCTION ran, those closed again too, each
once: what OPEN-CONNECTION! and the binding's own CONNECT were given."
  (let ((paths '())
        (names '(konbini.lib.sqlite:open-connection! sqlite:connect)))
    (unwind-protect
         (progn
           (dolist (name names)
             (sb-int:encapsulate name 'sc-opened
                                 (lambda (called path &rest arguments)
                                   (push (if (pathnamep path)
                                             (sb-ext:native-namestring path)
                                             path)
                                         paths)
                                   (apply called path arguments))))
           (funcall function))
      (dolist (name names)
        (sb-int:unencapsulate name 'sc-opened)))
    (remove-duplicates paths :test #'equal)))

(define-test a-command-opens-its-own-database-and-no-other
  (with-sc-directory (directory)
    (sc-migrate! directory "koseki" "fake-akaibu")
    (dolist (row (list (list *sc-add* "koseki") (list '("count-items") "akaibu")))
      (destructuring-bind (arguments database) row
        (is equal (list (sc-path directory database))
            (sc-opened (lambda () (is = 0 (sc-run arguments (sc-entries directory))))))))))

(define-test a-command-listens-nowhere-starts-no-thread-and-opens-no-other-database
  (with-sc-directory (directory)
    (sc-migrate! directory "koseki" "fake-akaibu")
    ;; once before, so that what is loaded or locked once is there
    (is = 0 (sc-run *sc-add* (sc-entries directory)))
    (let ((add (operator-command-function
                (cdr (first (konbini.app::profile-commands
                             (konbini.app.full:make-full-profile))))))
          (before (rs-hold directory))
          (sockets 0)
          (seen '()))
      (let ((*rs-on-socket* (lambda () (incf sockets))))
        (is = 0 (sc-run
                 '("create-admin" "--login-name" "eve" "--password-ref" "env:SC_SECRET")
                 (sc-entries directory)
                 :factory
                 (lambda ()
                   (sc-with-function
                    (konbini.app.full:make-full-profile)
                    (lambda (&rest arguments)
                      (multiple-value-prog1 (apply add arguments)
                        (setf seen (list (rs-new-descriptors before)
                                         (rs-new-threads before))))))))))
      (is = 0 sockets)
      (destructuring-bind (descriptors threads) seen
        (true descriptors)
        (is equal '()
            (remove-if (lambda (target)
                         (alexandria:starts-with-subseq (sc-path directory "koseki") target))
                       descriptors))
        (is equal '() threads))
      (is equal '() (rs-new-descriptors before)))))

(defun sc-with-function (profile function)
  "PROFILE with FUNCTION in place of that of its command create-admin."
  (make-profile
   :id (profile-id profile)
   :services
   (mapcar
    (lambda (spec)
      (if (eq :koseki (service-spec-id spec))
          (let ((command (first (service-spec-commands spec))))
            (make-service-spec
             :id :koseki :required? t :database? t
             :declarations (konbini.service.koseki:koseki-declarations "koseki")
             :rules (konbini.service.koseki:koseki-rules "koseki")
             :constructor (service-spec-constructor spec)
             :capabilities (service-spec-capabilities spec)
             :migration-registry (konbini.app::service-spec-migration-registry spec)
             :commands (list (make-operator-command
                              :id (operator-command-id command)
                              :description (operator-command-description command)
                              :options (operator-command-options command)
                              :writes? t :function function))))
          spec))
    (profile-services profile))))

;;; The log beside a database (FL-APP-19)

(defparameter *sc-logged-rows*
  '(("koseki" "koseki"
     "INSERT INTO accounts VALUES ('logged', 'logged', 'L', 'active', 1, 1, 1)")
    ("fake-akaibu" "akaibu"
     "INSERT INTO items (id, subject, title, revision, created_at) VALUES ('1', 's', 'logged', 1, 't')"))
  "A service, the name of its file and an insert into it.")

(defun sc-check-refused-and-kept (directory damage reason detail)
  "Damage both databases and check that the command of each is refused with
REASON and DETAIL and leaves the files as they were."
  (mapc (lambda (row arguments)
          (let ((path (sc-path directory (second row))))
            (op-leave-log! path (third row))
            (op-damage-main! path damage)
            (op-check-files-kept
             path
             (lambda ()
               (true (op-field? (sc-refused reason arguments (sc-entries directory))
                                "detail" detail)))
             (list damage (first arguments)))))
        *sc-logged-rows* (list *sc-add* '("count-items"))))

(define-test a-services-command-refused-a-damaged-database-leaves-its-log
  (dolist (row *op-damages*)
    (destructuring-bind (damage reason detail) row
      (with-sc-directory (directory)
        (sc-migrate! directory "koseki" "fake-akaibu")
        (sc-check-refused-and-kept directory damage reason detail)))))

(define-test a-services-command-that-reads-leaves-the-log-of-a-sound-database
  (with-sc-directory (directory)
    (sc-migrate! directory "fake-akaibu")
    (let ((path (sc-path directory "akaibu")))
      (op-leave-log! path (third (second *sc-logged-rows*)))
      (dotimes (run 2)
        (op-check-files-kept
         path
         (lambda ()
           (multiple-value-bind (status lines) (sc-run '("count-items") (sc-entries directory))
             (is = 0 status)
             (true (op-field? (first lines) "item_count" "1"))))
         run)))))
