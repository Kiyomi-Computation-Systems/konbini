(in-package #:konbini.lib.test-support.tests)

;;; RUN-PACKAGE-TESTS! and TEST-COMMAND!, run on the packages that
;;; tests/planted.lisp defines.

(defmacro with-report-output ((variable) &body body)
  "Run BODY with what it prints to *STANDARD-OUTPUT* collected in the stream
VARIABLE. Return the values of BODY followed by the collected text. BODY
runs outside the Parachute test that contains it: without that, the report
of a run started in BODY would be counted as a result of the outer test, and
a planted failure would fail it. So no assertion goes inside BODY: it
would be counted nowhere."
  `(let ((,variable (make-string-output-stream)))
     (multiple-value-call #'values
       (let ((*standard-output* ,variable)
             (parachute:*context* nil)
             (parachute:*parent* nil))
         ,@body)
       (get-output-stream-string ,variable))))

(define-test run-package-tests-signals-on-a-failing-test
  (fail (with-report-output (output)
          (run-package-tests! "KONBINI.LIB.TEST-SUPPORT.PLANTED.TESTS"))
      'tests-failed))

(define-test run-package-tests-names-the-failed-test
  (multiple-value-bind (package-name text)
      (with-report-output (output)
        (handler-case (run-package-tests! "KONBINI.LIB.TEST-SUPPORT.PLANTED.TESTS")
          (tests-failed (condition) (tests-failed-package-name condition))))
    (is string= "KONBINI.LIB.TEST-SUPPORT.PLANTED.TESTS" package-name)
    (true (search "PLANTED-FAILURE" text))))

(define-test run-package-tests-returns-for-a-passing-package
  (true (with-report-output (output)
          (run-package-tests! "KONBINI.LIB.TEST-SUPPORT.PASSING.TESTS"))))

(define-test run-package-tests-refuses-a-package-without-tests
  (fail (with-report-output (output)
          (run-package-tests! "KONBINI.LIB.TEST-SUPPORT.EMPTY.TESTS"))
      'no-tests-found)
  (fail (with-report-output (output)
          (run-package-tests! "KONBINI.LIB.TEST-SUPPORT.NO-SUCH-PACKAGE.TESTS"))
      'no-tests-found))

(define-test run-package-tests-verbose-report-lists-passing-assertions
  (flet ((report-text (verbose?)
           (nth-value 1 (with-report-output (output)
                          (let ((*verbose-report?* verbose?))
                            (run-package-tests! "KONBINI.LIB.TEST-SUPPORT.PASSING.TESTS"))))))
    (true (search "PLANTED-PASS" (report-text t)))
    (false (search "PLANTED-PASS" (report-text nil)))))

(defun command-status (arguments)
  "The exit status TEST-COMMAND! returns for ARGUMENTS, with its output
discarded."
  (let ((*standard-output* (make-broadcast-stream))
        (*error-output* (make-broadcast-stream))
        (parachute:*context* nil)
        (parachute:*parent* nil))
    (test-command! arguments)))

(define-test test-command-rejects-bad-usage
  (is = 2 (command-status '()))
  (is = 2 (command-status '("concise")))
  (is = 2 (command-status '("loud" "konbini.lib.test-support")))
  (is = 2 (command-status '("concise" "konbini.lib.test-support" "extra"))))

(define-test test-command-fails-on-a-system-that-does-not-exist
  (is = 1 (command-status '("concise" "konbini.lib.no-such-system"))))

(define-test test-command-refuses-a-name-outside-the-project
  ;; The name is passed safely, but only project systems are testable.
  (is = 2 (command-status '("concise" "alexandria")))
  (is = 2 (command-status '("concise" "konbini")))
  (is = 2 (command-status '("concise" "Konbini.Lib.Test-Support"))))

(define-test test-command-fails-when-no-test-ran
  ;; A project system whose test operation is not wired to anything: ASDF
  ;; performs it and nothing happens. That is not a pass.
  (asdf:load-asd (asdf:system-relative-pathname "konbini.lib.test-support"
                                                "tests/fixtures/konbini.lib.unwired.asd"))
  (is = 1 (command-status '("concise" "konbini.lib.unwired"))))

(define-test test-command-passes-and-fails-with-the-tests
  (asdf:load-asd (asdf:system-relative-pathname "konbini.lib.test-support"
                                                "tests/fixtures/konbini.lib.unwired.asd"))
  (is = 0 (command-status '("concise" "konbini.lib.unwired/passing")))
  (is = 1 (command-status '("concise" "konbini.lib.unwired/failing"))))
