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
    (is equal '("konbini 1.2.3" "profile: spine" "heap-mib: 1024") (lines-of out))
    (is equal "" err)))

(define-test command-version-reports-the-facts-it-was-given
  (is equal '("konbini 0.9.0" "profile: full" "heap-mib: 512")
      (lines-of (nth-value 1 (konbini.app:command-outcome
                              '("--version")
                              (konbini.app:make-build-facts :version "0.9.0" :profile "full")
                              512)))))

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
