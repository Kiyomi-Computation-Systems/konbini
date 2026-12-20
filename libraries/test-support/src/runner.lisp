(in-package #:konbini.lib.test-support)

;;;; The test runner. A /tests system's test operation calls
;;;; RUN-PACKAGE-TESTS! on its package, and `make test` reaches that through
;;;; TEST-COMMAND!. A failed test is a condition and then a non-zero exit
;;;; status: a failing summary is never printed with status zero (ADR 0002).

(defvar *verbose-report?* nil
  "True when RUN-PACKAGE-TESTS! should print a line for every assertion,
false for the concise report that lists only failures. TEST-COMMAND! binds
it; nothing assigns it.")

(defvar *run-counter* nil
  "NIL, or a one-element list holding the number of packages
RUN-PACKAGE-TESTS! has run since TEST-COMMAND! bound it. TEST-COMMAND!
allocates the list and reads it back, so that a test operation that ran no
package is not taken for a pass.")

(define-condition tests-failed (error)
  ((package-name :initarg :package-name :reader tests-failed-package-name
                 :type string))
  (:report (lambda (condition stream)
             (format stream "Tests failed in ~A." (tests-failed-package-name condition))))
  (:documentation "At least one test of a package did not pass."))

(define-condition no-tests-found (error)
  ((package-name :initarg :package-name :reader no-tests-found-package-name
                 :type string))
  (:report (lambda (condition stream)
             (format stream "~A defines no tests, or is not a package."
                     (no-tests-found-package-name condition))))
  (:documentation "A package that was to be tested defines no tests. A run of
nothing must not count as a pass."))

(defun run-package-tests! (package-name)
  "Run every Parachute test whose home is the package named PACKAGE-NAME, a
string, and print the report to *STANDARD-OUTPUT*. Return the report when
every test passed. Signal TESTS-FAILED when one did not, and NO-TESTS-FOUND
when the package defines none or does not exist."
  (check-type package-name string)
  (let ((package (find-package package-name)))
    (unless (and package (parachute:package-tests package))
      (error 'no-tests-found :package-name package-name))
    (when *run-counter*
      (incf (first *run-counter*)))
    (let ((report (parachute:test package
                                  :report (if *verbose-report?*
                                              'parachute:plain
                                              'parachute:summary)
                                  :output *standard-output*)))
      (unless (eq :passed (parachute:status report))
        (error 'tests-failed :package-name package-name))
      report)))

(defun project-system-name? (name)
  "True when NAME, a string, has the shape of a project system name: the
lower-case prefix konbini. and then letters, digits, dots and hyphens, with
at most one slash-qualified facet."
  (let ((slash (position #\/ name)))
    (flet ((word? (text)
             (and (plusp (length text))
                  (every (lambda (character)
                           (or (char<= #\a character #\z)
                               (digit-char-p character)
                               (member character '(#\. #\-))))
                         text))))
      (and (uiop:string-prefix-p "konbini." name)
           (word? (subseq name 0 slash))
           (or (null slash) (word? (subseq name (1+ slash))))))))

(defun usage! ()
  "Print how to call TEST-COMMAND! to *ERROR-OUTPUT* and return 2."
  (format *error-output*
          "~&usage: run-tests (concise|verbose) SYSTEM~%  SYSTEM is a konbini.* system name.~%")
  2)

(defun test-command! (arguments)
  "Run the ASDF test operation the command line asks for and return the
process exit status. ARGUMENTS is a list of two strings: the report mode,
\"concise\" or \"verbose\", and the name of a project system. The status is
0 when at least one package's tests ran and every test passed; 1 when a
test failed, the system did not load, or its test operation ran no tests;
and 2 when ARGUMENTS is not a valid command. The system name arrives as
data and is never read as Lisp."
  (check-type arguments list)
  (ematch arguments
    ((list (and mode (or "concise" "verbose")) (and system (type string)))
     (if (project-system-name? system)
         (handler-case
             (let ((*verbose-report?* (string= mode "verbose"))
                   (*run-counter* (list 0)))
               (asdf:test-system system)
               (cond ((plusp (first *run-counter*)) 0)
                     (t (format *error-output*
                                "~&run-tests: the test operation of ~A ran no tests; ~
                                 is it wired to a /tests system?~%"
                                system)
                        1)))
           (error (condition)
             (format *error-output* "~&run-tests: ~A~%" condition)
             1))
         (usage!)))
    (_ (usage!))))
