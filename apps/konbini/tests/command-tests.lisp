(in-package #:konbini.app.tests)

;;;; The command line of the executable (ADR 0015, "Heap size": every
;;;; argument the runtime does not take reaches Konbini's own parser).

(defun command-of (&rest arguments)
  "The outcome of ARGUMENTS for a build of version 1.2.3 and profile spine
with a heap of 1024 MiB, as a list: status, standard output, standard error."
  (multiple-value-list
   (konbini.app:command-outcome
    arguments (konbini.app:make-build-facts :version "1.2.3" :profile "spine") 1024)))

(defun command-of-values (&rest arguments)
  "The outcome of ARGUMENTS, as COMMAND-OF, as multiple values."
  (konbini.app:command-outcome
   arguments (konbini.app:make-build-facts :version "1.2.3" :profile "spine") 1024))

(defun lines-of (text)
  "The lines of TEXT, without the newline that ends the last."
  (uiop:split-string (string-right-trim '(#\Newline) text) :separator '(#\Newline)))

(define-test command-version-reports-the-build
  (destructuring-bind (status out err) (command-of "--version")
    (is = 0 status)
    (is equal '("konbini 1.2.3" "profile: spine" "heap-mib: 1024" "revision: unknown")
        (lines-of out))
    (is equal "" err)))

(define-test command-version-reports-the-facts-it-was-given
  (is equal '("konbini 0.9.0" "profile: full" "heap-mib: 512"
              "revision: 0123456789abcdef0123456789abcdef01234567")
      (lines-of (nth-value 1 (konbini.app:command-outcome
                              '("--version")
                              (konbini.app:make-build-facts
                               :version "0.9.0" :profile "full"
                               :revision "0123456789abcdef0123456789abcdef01234567")
                              512)))))

(define-test command-a-revision-is-unknown-or-a-commit-id
  ;; ADR 0015, "Release": the binary reports the source revision the image
  ;; build passed in. It is echoed on a terminal, so nothing else gets in.
  (flet ((facts (revision)
           (konbini.app:make-build-facts :version "1" :profile "p" :revision revision)))
    (is equal "unknown" (konbini.app:build-facts-revision
                         (konbini.app:make-build-facts :version "1" :profile "p")))
    (is equal "abcdef0" (konbini.app:build-facts-revision (facts "abcdef0")))
    (dolist (bad (list "" "abcdef" "ABCDEF0" "abcdefg" "abcdef0 " "unknown "
                       (make-string 65 :initial-element #\a) (format nil "abcdef0~%") nil 7))
      (fail (facts bad) 'type-error "~S" bad))
    (true (konbini.app:revision? (make-string 64 :initial-element #\a)))
    (false (konbini.app:revision? "Unknown"))))

(define-test command-help-is-konbinis-own
  (destructuring-bind (status out err) (command-of "--help")
    (is = 0 status)
    (is equal "" err)
    (is equal "Usage: konbini COMMAND" (first (lines-of out)))
    (true (search "--version" out))
    (true (search "--help" out))
    (dolist (option '("--dynamic-space-size" "--control-stack-size" "--tls-limit"
                      "--merge-core-pages" "--no-merge-core-pages"))
      (true (search option out) "~A" option))
    (false (search "sbcl" (string-downcase out)))))

(define-test command-effective-config-is-an-action-and-takes-no-argument
  (is equal '(0 "" "" :effective-config) (command-of "effective-config"))
  (true (search "  effective-config" (second (command-of "--help"))))
  (dolist (arguments '(("effective-config" "x") ("effective-config" "--help")
                       ("effective-config" "spine-store") ("effective-config" "--confirm")))
    (destructuring-bind (status out err &rest action) (apply #'command-of arguments)
      (is = 2 status "~S" arguments)
      (is equal "" out "~S" arguments)
      (is equal '() action "~S" arguments)
      (is equal "konbini: effective-config takes no argument" (first (lines-of err))))))

(define-test command-nothing-is-a-usage-error
  (destructuring-bind (status out err) (command-of)
    (is = 2 status)
    (is equal "" out)
    (is equal "konbini: no command given" (first (lines-of err)))
    (true (search "Usage: konbini COMMAND" err))))

(define-test command-an-unknown-command-is-a-usage-error
  (dolist (arguments '(("migrate") ("Serve") ("--core" "x") ("--eval" "(print 1)") ("--no-sysinit")
                       ("--end-runtime-options") ("") ("--VERSION") ("-h") ("version")
                       ("--version" "extra") ("--help" "--version") ("x" "--version")))
    (destructuring-bind (status out err) (apply #'command-of arguments)
      (is = 2 status "~S" arguments)
      (is equal "" out "~S" arguments)
      (true (search "Usage: konbini COMMAND" err) "~S" arguments))))

(define-test command-an-unknown-command-is-named-without-its-control-characters
  ;; The argument is the caller's text: what is echoed is printable ASCII.
  (destructuring-bind (status out err)
      (command-of (format nil "bad~Cname~C[31m" #\Newline (code-char 27)))
    (declare (ignore out))
    (is = 2 status)
    (is equal "konbini: unknown command: bad?name?[31m" (first (lines-of err))))
  (let ((err (third (command-of (make-string 500 :initial-element #\a)))))
    (true (< (length (first (lines-of err))) 120) "a long argument is cut")))

(define-test command-outcome-refuses-what-is-not-a-command-line
  (fail (konbini.app:command-outcome "--version"
                                     (konbini.app:make-build-facts :version "1" :profile "p") 1)
      'type-error)
  (fail (konbini.app:command-outcome '(1) (konbini.app:make-build-facts :version "1" :profile "p") 1)
      'type-error)
  (fail (konbini.app:command-outcome '("--version" . "x")
                                     (konbini.app:make-build-facts :version "1" :profile "p") 1)
      'type-error)
  (fail (konbini.app:command-outcome '() :facts 1) 'type-error)
  (fail (konbini.app:make-build-facts :version "" :profile "spine") 'type-error)
  (fail (konbini.app:make-build-facts :version "1.0.0" :profile nil) 'type-error))

(define-test command-toplevel-is-a-function-made-from-facts
  (true (functionp (konbini.app:make-toplevel
                    (konbini.app:make-build-facts :version "1.2.3" :profile "spine"
                                                  :profile-factory (constantly nil)))))
  ;; `serve` needs the profile: facts without a factory make no toplevel
  (fail (konbini.app:make-toplevel
         (konbini.app:make-build-facts :version "1.2.3" :profile "spine"))
      'type-error)
  (fail (konbini.app:make-toplevel "spine") 'type-error))

;;; `serve` (work package 10). The parser decides; the toplevel acts.

(define-test command-serve-is-an-action-with-nothing-to-print
  (is equal '(0 "" "" :serve) (command-of "serve")))

(define-test command-only-serve-has-an-action
  (dolist (arguments '(("--version") ("--help") () ("nonsense") ("serve" "now") ("--serve")))
    (is eq nil (nth-value 3 (apply #'command-of-values arguments)))))

(define-test command-serve-takes-no-argument
  (destructuring-bind (status out err &optional action) (command-of "serve" "--port" "80")
    (is = 2 status)
    (is equal "" out)
    (is eq nil action)
    (is equal "konbini: serve takes no argument" (first (lines-of err))))
  ;; The word is a command only in the first place
  (is equal "konbini: unknown command: now" (first (lines-of (third (command-of "now" "serve"))))))

(define-test command-help-names-serve
  (true (find-if (lambda (line) (search "serve " line :end2 (min (length line) 12)))
                 (lines-of (second (command-of "--help"))))))

(define-test command-build-facts-hold-the-profile-factory
  (let ((factory (constantly :a-profile)))
    (is eq factory (konbini.app:build-facts-profile-factory
                    (konbini.app:make-build-facts :version "1" :profile "p"
                                                  :profile-factory factory))))
  (is eq nil (konbini.app:build-facts-profile-factory
              (konbini.app:make-build-facts :version "1" :profile "p")))
  (fail (konbini.app:make-build-facts :version "1" :profile "p" :profile-factory 'identity)
      'type-error))

;;; The operator commands (ADR 0005; work package 11b)

(defun action-of (&rest arguments)
  "The action of ARGUMENTS, after a check that the status is 0 and nothing
is to be printed."
  (multiple-value-bind (status out err action) (apply #'command-of-values arguments)
    (is = 0 status "~S" arguments)
    (is equal "" out "~S" arguments)
    (is equal "" err "~S" arguments)
    action))

(defun usage-error-of (&rest arguments)
  "The first line on standard error of ARGUMENTS, after a check that they are
a usage error with no action."
  (multiple-value-bind (status out err action) (apply #'command-of-values arguments)
    (is = 2 status "~S" arguments)
    (is equal "" out "~S" arguments)
    (false action "~S" arguments)
    (true (search "Usage: konbini COMMAND" err) "~S" arguments)
    (first (lines-of err))))

(define-test command-verify-db-names-a-service
  (is equal '(:verify-db :service "spine-store") (action-of "verify-db" "spine-store"))
  (is equal '(:verify-db :service "a1-b") (action-of "verify-db" "a1-b")))

(define-test command-backup-names-a-service-and-a-destination
  (is equal '(:backup :service "spine-store" :destination "/var/backups/store.db")
      (action-of "backup" "spine-store" "/var/backups/store.db")))

(define-test command-migrate-takes-a-backup-destination-or-none
  (is equal '(:migrate :service "spine-store" :backup nil) (action-of "migrate" "spine-store"))
  (is equal '(:migrate :service "spine-store" :backup "/b/pre.db")
      (action-of "migrate" "spine-store" "--backup" "/b/pre.db"))
  (is equal '(:migrate :service "spine-store" :backup "/b/pre.db")
      (action-of "migrate" "--backup" "/b/pre.db" "spine-store")))

(define-test command-restore-is-confirmed-only-by-the-flag
  (is equal '(:restore :service "spine-store" :source "/b/taken.db" :backup "/b/before.db"
              :confirm? nil)
      (action-of "restore" "spine-store" "/b/taken.db" "--backup" "/b/before.db"))
  (is equal '(:restore :service "spine-store" :source "/b/taken.db" :backup "/b/before.db"
              :confirm? t)
      (action-of "restore" "spine-store" "/b/taken.db" "--backup" "/b/before.db" "--confirm"))
  (is equal '(:restore :service "spine-store" :source "/b/taken.db" :backup "/b/before.db"
              :confirm? t)
      (action-of "restore" "--confirm" "--backup" "/b/before.db" "spine-store" "/b/taken.db")))

(define-test command-an-operator-command-with-the-wrong-arguments-is-a-usage-error
  (dolist (case '((("verify-db") "verify-db takes SERVICE")
                  (("verify-db" "a" "b") "verify-db takes SERVICE")
                  (("backup" "spine-store") "backup takes SERVICE DESTINATION")
                  (("backup" "spine-store" "/a" "/b") "backup takes SERVICE DESTINATION")
                  (("migrate") "migrate takes SERVICE")
                  (("migrate" "spine-store" "/b") "migrate takes SERVICE")
                  (("restore" "spine-store" "--backup" "/b") "restore takes SERVICE SOURCE")
                  (("restore" "spine-store" "/s") "restore needs --backup DESTINATION")
                  (("restore" "spine-store" "/s" "--confirm")
                   "restore needs --backup DESTINATION")
                  (("verify-db" "spine-store" "--confirm") "verify-db does not take --confirm")
                  (("migrate" "spine-store" "--confirm") "migrate does not take --confirm")
                  (("backup" "spine-store" "/a" "--backup" "/b")
                   "backup does not take --backup")
                  (("purge-unknown-subjects" "koseki")
                   "purge-unknown-subjects takes no argument besides its options")
                  (("purge-unknown-subjects" "--backup" "/b")
                   "purge-unknown-subjects does not take --backup")
                  (("purge-unknown-subjects" "--confirm" "--confirm") "--confirm is given twice")
                  (("migrate" "spine-store" "--force") "unknown option: --force")
                  (("migrate" "spine-store" "--backup") "--backup needs a path")
                  (("migrate" "spine-store" "--backup" "/a" "--backup" "/b")
                   "--backup is given twice")
                  (("restore" "s" "/s" "--backup" "/b" "--confirm" "--confirm")
                   "--confirm is given twice")))
    (destructuring-bind (arguments message) case
      (is equal (format nil "konbini: ~A" message) (apply #'usage-error-of arguments)
          "~S" arguments))))

(define-test command-a-path-that-is-not-absolute-is-a-usage-error
  (is equal "konbini: DESTINATION must be an absolute path"
      (usage-error-of "backup" "spine-store" "relative.db"))
  (is equal "konbini: DESTINATION must be an absolute path"
      (usage-error-of "backup" "spine-store" ""))
  (is equal "konbini: SOURCE must be an absolute path"
      (usage-error-of "restore" "spine-store" "taken.db" "--backup" "/b"))
  (is equal "konbini: --backup must be an absolute path"
      (usage-error-of "migrate" "spine-store" "--backup" "pre.db"))
  (is equal "konbini: --backup must be an absolute path"
      (usage-error-of "restore" "spine-store" "/s" "--backup" "--confirm")))

(define-test command-a-service-argument-that-is-not-a-service-name-is-a-usage-error
  (dolist (name (list "Spine" "a--b" "../x" "" "1a" "a-" "/abs" (format nil "a~Cb" #\Newline)))
    (is equal "konbini: SERVICE must be a service name" (usage-error-of "verify-db" name)
        "~S" name)))

(define-test command-help-lists-the-operator-commands
  (let ((out (second (command-of "--help"))))
    (dolist (text '("migrate SERVICE [--backup DESTINATION]" "verify-db SERVICE"
                    "backup SERVICE DESTINATION"
                    "restore SERVICE SOURCE --backup DESTINATION [--confirm]"
                    "purge-unknown-subjects [--confirm]"))
      (true (search text out) "~A" text))))

(define-test command-purge-unknown-subjects-is-confirmed-only-by-the-flag
  ;; the owner's answer 9A. WATCHED: confirmed when the flag is absent
  (is equal '(:purge-unknown-subjects :confirm? nil) (action-of "purge-unknown-subjects"))
  (is equal '(:purge-unknown-subjects :confirm? t) (action-of "purge-unknown-subjects" "--confirm")))
