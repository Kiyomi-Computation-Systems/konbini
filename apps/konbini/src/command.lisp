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
the version of the application, the name of the profile, and the function of
no argument that makes the profile, which `serve` calls. No runtime
configuration replaces any of them."
  (version "" :type string :read-only t)
  (profile "" :type string :read-only t)
  (profile-factory nil :type (or null function) :read-only t))

(defun make-build-facts (&key version profile profile-factory)
  "The BUILD-FACTS of VERSION and PROFILE, two non-empty strings, and
PROFILE-FACTORY, a function of no argument that returns the profile, or NIL
for facts that only describe a build; anything else is a TYPE-ERROR."
  (check-type version non-empty-string)
  (check-type profile non-empty-string)
  (check-type profile-factory (or null function))
  (%make-build-facts :version version :profile profile :profile-factory profile-factory))

(defun help-text ()
  "The help text of the executable."
  (format nil "Usage: konbini COMMAND~@
               ~@
               Commands:~@
               ~2Tserve       run the application until SIGTERM or SIGINT~@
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

(defun command-outcome (arguments facts heap-mib)
  "What the executable does for ARGUMENTS, the list of strings after the
program name, as three values: the exit status, the text for standard
output and the text for standard error. A command that runs something has a
fourth value, the action the caller takes in place of exiting with the
status.

- (\"serve\"): status 0, nothing to print, and the action :SERVE: the caller
  runs the application and exits with its status.

- (\"--version\"): status 0 and three lines, \"konbini VERSION\", \"profile:
  NAME\" and \"heap-mib: HEAP-MIB\", from FACTS and HEAP-MIB, the size of the
  heap of the running process in MiB.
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
             (format nil "konbini ~A~%profile: ~A~%heap-mib: ~D~%"
                     (build-facts-version facts) (build-facts-profile facts) heap-mib)
             ""))
    ((list "--help") (values 0 (help-text) ""))
    ((list) (usage-error "no command given"))
    ((list "serve") (values 0 "" "" :serve))
    ((list* (or "--version" "--help" "serve") _)
     (usage-error (format nil "~A takes no argument" (first arguments))))
    ((list* command _)
     (usage-error (format nil "unknown command: ~A" (%safe-argument command))))))
