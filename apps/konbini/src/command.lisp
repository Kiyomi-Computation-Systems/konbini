;;;; The command line of the executable: pure. The shell in main.lisp reads
;;;; the arguments, writes what this file decides and exits.

(in-package #:konbini.app)

(deftype non-empty-string ()
  '(and string (not (string 0))))

(defun strings? (object)
  "True when OBJECT is a proper list of strings."
  (and (alexandria:proper-list-p object) (every #'stringp object)))

(deftype argument-list ()
  "A command line after the program name: a list of strings."
  '(satisfies strings?))

(defstruct (build-facts (:constructor %make-build-facts) (:copier nil)
                        (:predicate build-facts?))
  "What a build fixes in its executable (ADR 0002, \"Profile selection\"):
the version of the application, the name of the profile, the function of
no argument that makes the profile, which `serve` calls, and the source
revision the build was made from (ADR 0015, \"Release\"). No runtime
configuration replaces any of them."
  (revision "unknown" :type string :read-only t)
  (version "" :type string :read-only t)
  (profile "" :type string :read-only t)
  (profile-factory nil :type (or null function) :read-only t))

(defun revision? (object)
  "True when OBJECT is a source revision as a build may state it: the string
\"unknown\", or 7 to 64 lowercase hexadecimal digits (a commit id, whole or
abbreviated)."
  (and (stringp object)
       (or (string= object "unknown")
           (and (<= 7 (length object) 64)
                (every (lambda (character) (find character "0123456789abcdef")) object)))))

(deftype revision ()
  "A source revision: see REVISION?."
  '(satisfies revision?))

(defun make-build-facts (&key version profile profile-factory (revision "unknown"))
  "The BUILD-FACTS of VERSION and PROFILE, two non-empty strings, and
PROFILE-FACTORY, a function of no argument that returns the profile, or NIL
for facts that only describe a build, and REVISION, a REVISION?, \"unknown\"
when the build was not told; anything else is a TYPE-ERROR."
  (check-type revision revision)
  (check-type version non-empty-string)
  (check-type profile non-empty-string)
  (check-type profile-factory (or null function))
  (%make-build-facts :version version :profile profile :profile-factory profile-factory
                     :revision revision))

(defun help-text ()
  "The help text of the executable."
  (format nil "Usage: konbini COMMAND~@
               ~@
               Commands:~@
               ~2Tserve       run the application until SIGTERM or SIGINT~@
               ~2Tmigrate SERVICE [--backup DESTINATION]~@
               ~2T            apply the pending migrations of SERVICE's database~@
               ~2Tverify-db SERVICE~@
               ~2T            check SERVICE's database and change nothing~@
               ~2Tbackup SERVICE DESTINATION~@
               ~2T            copy SERVICE's database to a new file~@
               ~2Trestore SERVICE SOURCE --backup DESTINATION [--confirm]~@
               ~2T            replace SERVICE's database with the backup SOURCE;~@
               ~2T            without --confirm, say what would be done~@
               ~2Teffective-config~@
               ~2T            print every configuration key and its value, with~@
               ~2T            secrets redacted~@
               ~2T--version   print the version, the build profile and the heap size~@
               ~2T--help      print this text~@
               ~@
               Runtime options, anywhere on the command line:~@
               ~2T--dynamic-space-size MiB   the size of the heap~@
               ~2T--control-stack-size MiB   the size of a thread's control stack~@
               ~2T--tls-limit N              the number of thread-local values~@
               ~2T--merge-core-pages         ask the kernel to share identical pages~@
               ~2T--no-merge-core-pages      do not ask~%"))

(defun %safe-argument (argument)
  "ARGUMENT as it may be echoed: at most 60 characters, each printable
ASCII, a question mark standing for any other."
  (map 'string (lambda (character)
                 (if (<= 32 (char-code character) 126) character #\?))
       (subseq argument 0 (min 60 (length argument)))))

(defun usage-error (reason)
  "The outcome of a command line that is not a command: status 2, REASON and
the help text on standard error."
  (values 2 "" (format nil "konbini: ~A~%~A" reason (help-text))))

;;; The operator commands

(alexandria:define-constant +operator-commands+
    '(("migrate" :migrate ("SERVICE") ("--backup"))
      ("verify-db" :verify-db ("SERVICE") ())
      ("backup" :backup ("SERVICE" "DESTINATION") ())
      ("restore" :restore ("SERVICE" "SOURCE") ("--backup" "--confirm")))
  :test #'equal
  :documentation "Each operator command: its name, its action, the names of
its positional arguments and the options it takes.")

(defun %absolute-path? (text)
  "True when TEXT begins with a slash."
  (and (plusp (length text)) (char= #\/ (char text 0))))

(defun %split-arguments (arguments)
  "ARGUMENTS of an operator command, the command's name left out, as two
values: the positional arguments in order, and a property list of the options
given, :BACKUP with the argument that follows --backup and :CONFIRM? with T.
When they cannot be split (an option given twice, --backup as the last
argument, another argument that begins with two hyphens) the third value is
the reason, a string."
  (nlet split ((remaining arguments) (positional '()) (options '()))
    (cond ((endp remaining) (values (reverse positional) options nil))
          ((string= "--confirm" (first remaining))
           (if (getf options :confirm?)
               (values nil nil "--confirm is given twice")
               (split (rest remaining) positional (list* :confirm? t options))))
          ((string= "--backup" (first remaining))
           (cond ((getf options :backup) (values nil nil "--backup is given twice"))
                 ((endp (rest remaining)) (values nil nil "--backup needs a path"))
                 (t (split (cddr remaining) positional
                           (list* :backup (second remaining) options)))))
          ((and (<= 2 (length (first remaining))) (string= "--" (first remaining) :end2 2))
           (values nil nil (format nil "unknown option: ~A"
                                   (%safe-argument (first remaining)))))
          (t (split (rest remaining) (cons (first remaining) positional) options)))))

(defun %operator-fault (name positional-names allowed positional options)
  "Why POSITIONAL and OPTIONS, as %SPLIT-ARGUMENTS gives them, are not the
arguments of the operator command NAME, as a string; NIL when they are."
  (flet ((refused (option key)
           (and (getf options key) (not (member option allowed :test #'string=))
                (format nil "~A does not take ~A" name option))))
    (cond ((refused "--backup" :backup))
          ((refused "--confirm" :confirm?))
          ((/= (length positional) (length positional-names))
           (format nil "~A takes ~{~A~^ ~}" name positional-names))
          ((not (%service-name? (first positional))) "SERVICE must be a service name")
          ((notevery #'%absolute-path? (rest positional))
           (format nil "~A must be an absolute path" (second positional-names)))
          ((and (string= name "restore") (not (getf options :backup)))
           "restore needs --backup DESTINATION")
          ((and (getf options :backup) (not (%absolute-path? (getf options :backup))))
           "--backup must be an absolute path")
          (t nil))))

(defun %operator-action (action positional options)
  "The action of an operator command whose arguments were found valid."
  (let ((service (first positional)))
    (ecase action
      (:verify-db (list :verify-db :service service))
      (:backup (list :backup :service service :destination (second positional)))
      (:migrate (list :migrate :service service :backup (getf options :backup)))
      (:restore (list :restore :service service :source (second positional)
                               :backup (getf options :backup)
                               :confirm? (and (getf options :confirm?) t))))))

(defun %operator-outcome (command arguments)
  "The outcome of the operator command COMMAND, one row of
+OPERATOR-COMMANDS+, for ARGUMENTS, what follows its name."
  (destructuring-bind (name action positional-names allowed) command
    (multiple-value-bind (positional options fault) (%split-arguments arguments)
      (let ((fault (or fault
                       (%operator-fault name positional-names allowed positional options))))
        (if fault
            (usage-error fault)
            (values 0 "" "" (%operator-action action positional options)))))))

(defun command-outcome (arguments facts heap-mib)
  "What the executable does for ARGUMENTS, the list of strings after the
program name, as three values: the exit status, the text for standard
output and the text for standard error. A command that runs something has a
fourth value, the action the caller takes in place of exiting with the
status.

- (\"serve\"): status 0, nothing to print, and the action :SERVE: the caller
  runs the application and exits with its status.
- (\"effective-config\"): status 0, nothing to print, and the action
  :EFFECTIVE-CONFIG: the caller runs RUN-EFFECTIVE-CONFIG! and exits with its
  status.
- An operator command (ADR 0005): status 0, nothing to print, and the action,
  a list the caller gives to RUN-OPERATOR-COMMAND!:

  | Arguments | Action |
  | migrate SERVICE [--backup DESTINATION] | (:MIGRATE :SERVICE s :BACKUP d-or-NIL) |
  | verify-db SERVICE | (:VERIFY-DB :SERVICE s) |
  | backup SERVICE DESTINATION | (:BACKUP :SERVICE s :DESTINATION d) |
  | restore SERVICE SOURCE --backup DESTINATION [--confirm] | (:RESTORE :SERVICE s :SOURCE p :BACKUP d :CONFIRM? boolean) |

  An option may stand anywhere after the command's name. SERVICE must have
  the form of a service name; whether the build holds such a service is the
  command's to find. SOURCE and each DESTINATION must begin with a slash.
  Anything else (a missing or surplus argument, an option the command does
  not take or takes twice, another argument beginning with two hyphens, a
  restore without --backup) is a usage error, as below.

- (\"--version\"): status 0 and four lines, \"konbini VERSION\", \"profile:
  NAME\", \"heap-mib: HEAP-MIB\" and \"revision: REVISION\", from FACTS and
  HEAP-MIB, the size of the heap of the running process in MiB.
- (\"--help\"): status 0 and the help text.
- Anything else, no argument included: status 2, nothing on standard
  output, and a line that says why, then the help text, on standard error.
  An argument is echoed as at most 60 characters of printable ASCII."
  (check-type arguments argument-list)
  (check-type facts build-facts)
  (check-type heap-mib (integer 1))
  (ematch arguments
    ((list "--version")
     (values 0
             (format nil "konbini ~A~%profile: ~A~%heap-mib: ~D~%revision: ~A~%"
                     (build-facts-version facts) (build-facts-profile facts) heap-mib
                     (build-facts-revision facts))
             ""))
    ((list "--help") (values 0 (help-text) ""))
    ((list) (usage-error "no command given"))
    ((list "serve") (values 0 "" "" :serve))
    ((list "effective-config") (values 0 "" "" :effective-config))
    ((list* (or "--version" "--help" "serve" "effective-config") _)
     (usage-error (format nil "~A takes no argument" (first arguments))))
    ((list* (and name (or "migrate" "verify-db" "backup" "restore")) rest)
     (%operator-outcome (assoc name +operator-commands+ :test #'string=) rest))
    ((list* command _)
     (usage-error (format nil "unknown command: ~A" (%safe-argument command))))))
