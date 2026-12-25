(in-package #:konbini.lib.test-support.tests)

;;;; The conformance group and run protocol (ADR 0018, "Conformance suites").
;;;; Helpers of this file are prefixed CONFORMANCE-.

(defpackage #:konbini.lib.test-support.conformance-scratch.tests
  (:documentation "Where the tests of the run macro intern the tests it defines,
so that the tests of this package never find them.")
  (:use #:common-lisp))

(defun conformance-holding-group (&optional (name "sample"))
  "A group of two cases that both hold."
  (flet ((holds (adapter)
           (declare (ignore adapter))
           '()))
    (make-conformance-group name "A sample."
                            (list (cons "first" #'holds) (cons "second" #'holds)))))

(defun conformance-failing-group ()
  "A group whose second case has two findings."
  (make-conformance-group "failing" "A failing group."
                          (list (cons "holds" (lambda (adapter) (declare (ignore adapter)) '()))
                                (cons "breaks" (lambda (adapter) (declare (ignore adapter))
                                                 (list "the first thing" "the second thing"))))))

(import '(conformance-holding-group conformance-failing-group)
        '#:konbini.lib.test-support.conformance-scratch.tests)

(defvar *conformance-adapter-evaluations* 0
  "How many times the adapter form of a scratch run has been evaluated.")

(defun conformance-run-test (name)
  "The status of the scratch test NAME, run outside the test that calls this."
  (let ((parachute:*context* nil)
        (parachute:*parent* nil))
    (parachute:status (parachute:test name :report 'parachute:quiet))))

(defun conformance-scratch-clear! ()
  "Remove every test of the scratch package."
  (parachute:remove-all-tests-in-package '#:konbini.lib.test-support.conformance-scratch.tests))

(defun conformance-scratch-runs ()
  (conformance-runs '#:konbini.lib.test-support.conformance-scratch.tests))

(defun conformance-scratch-symbol (name)
  (intern name '#:konbini.lib.test-support.conformance-scratch.tests))

(defun conformance-eval-run (form)
  "Evaluate FORM, a DEFINE-CONFORMANCE-RUN form, with the scratch package current."
  (let ((*package* (find-package '#:konbini.lib.test-support.conformance-scratch.tests)))
    (eval form)))

;;; The group

(define-test conformance-a-group-has-its-name-documentation-and-case-names
  (let ((group (conformance-holding-group)))
    (true (conformance-group? group))
    (false (conformance-group? "sample"))
    (is string= "sample" (conformance-group-name group))
    (is string= "A sample." (conformance-group-documentation group))
    (is equal '("first" "second") (conformance-group-case-names group))))

(define-test conformance-case-names-are-a-fresh-list
  (let* ((group (conformance-holding-group))
         (names (conformance-group-case-names group)))
    (is equal '("first" "second") (progn (setf (first names) "changed")
                                         (conformance-group-case-names group)))))

(define-test conformance-a-group-is-not-changed-by-its-argument-list
  (let* ((cases (list (cons "one" (lambda (adapter) (declare (ignore adapter)) '()))))
         (group (make-conformance-group "g" "d" cases)))
    (setf (car (first cases)) "changed")
    (is equal '("one") (conformance-group-case-names group))))

(define-test conformance-a-group-refuses-what-is-no-group
  (fail (make-conformance-group 1 "d" '()) 'type-error)
  (fail (make-conformance-group "g" 1 '()) 'type-error)
  (fail (make-conformance-group "g" "d" 5) 'type-error)
  (fail (make-conformance-group "g" "d" '(("one" . 5))) 'type-error)
  (fail (make-conformance-group "g" "d" '("one")) 'type-error)
  (fail (make-conformance-group "g" "d" (list (cons 1 (lambda (adapter) adapter)))) 'type-error))

(define-test conformance-a-group-refuses-an-empty-or-repeated-case-name
  (flet ((reason (name-1 name-2)
           (handler-case (make-conformance-group
                          "g" "d" (list (cons name-1 (lambda (adapter) adapter))
                                        (cons name-2 (lambda (adapter) adapter))))
             (conformance-group-invalid (condition) (conformance-group-invalid-reason condition)))))
    (is eq :empty-case-name (reason "one" ""))
    (is eq :duplicate-case-name (reason "one" "one"))
    (is eq :empty-group-name
        (handler-case (make-conformance-group "" "d" '())
          (conformance-group-invalid (condition) (conformance-group-invalid-reason condition))))))

;;; Checking a group

(define-test conformance-check-answers-one-cons-per-case-in-order
  (is equal '(("first") ("second"))
      (check-conformance-group (conformance-holding-group) :adapter))
  (is equal '(("holds") ("breaks" "the first thing" "the second thing"))
      (check-conformance-group (conformance-failing-group) :adapter)))

(define-test conformance-check-gives-each-case-the-adapter
  (let ((group (make-conformance-group
                "g" "d" (list (cons "echo" (lambda (adapter) (list (format nil "~A" adapter))))))))
    (is equal '(("echo" "the-adapter")) (check-conformance-group group "the-adapter"))))

(define-test conformance-check-answers-a-fresh-list
  (let* ((group (conformance-failing-group))
         (first-answer (check-conformance-group group :adapter)))
    (setf (cdr (second first-answer)) '("changed"))
    (is equal '("the first thing" "the second thing")
        (cdr (second (check-conformance-group group :adapter))))))

(define-test conformance-a-case-that-signals-gives-its-type-name-only
  (let* ((group (make-conformance-group
                 "g" "d" (list (cons "signals" (lambda (adapter) (declare (ignore adapter))
                                                 (error 'type-error :datum "a-secret-value"
                                                                    :expected-type 'integer)))
                               (cons "holds" (lambda (adapter) (declare (ignore adapter)) '())))))
         (answer (check-conformance-group group :adapter)))
    (is equal '(("signals" "the case signalled TYPE-ERROR") ("holds")) answer)
    (false (search "a-secret-value" (princ-to-string answer)))))

(define-test conformance-a-case-that-answers-no-list-of-strings-has-one-finding
  (flet ((findings-of (answer)
           (cdr (first (check-conformance-group
                        (make-conformance-group
                         "g" "d" (list (cons "c" (lambda (adapter)
                                           (declare (ignore adapter))
                                           answer))))
                        :adapter)))))
    (is equal '("the case answered no list of findings") (findings-of 5))
    (is equal '("the case answered no list of findings") (findings-of :holds))
    (is equal '("the case answered no list of findings") (findings-of '("a" 1)))
    (is equal '("the case answered no list of findings") (findings-of '(1)))
    (is equal '("the case answered no list of findings") (findings-of '(:x)))
    (is equal '("the case answered no list of findings") (findings-of '("a" "b" 3)))
    (is equal '("the case answered no list of findings") (findings-of (cons "a" "b")))
    (is equal '("the case answered no list of findings")
        (findings-of (let ((cycle (list "a" "b"))) (setf (cdr (last cycle)) cycle) cycle)))
    (is equal '() (findings-of '()))
    (is equal '("a" "b") (findings-of '("a" "b")))))

(define-test conformance-failures-are-the-cases-with-findings
  (is equal '() (conformance-group-failures (conformance-holding-group) :adapter))
  (is equal '(("breaks" "the first thing" "the second thing"))
      (conformance-group-failures (conformance-failing-group) :adapter)))

;;; Runs

(define-test conformance-a-run-defines-a-test-named-for-service-group-and-label
  (conformance-scratch-clear!)
  (conformance-eval-run '(define-conformance-run (conformance-holding-group
                                                  "two words")
                          :service "fixture" :adapter-label "service" :adapter :the-adapter))
  (let ((name (conformance-scratch-symbol "FIXTURE/TWO-WORDS/SERVICE")))
    (true (parachute:find-test name '#:konbini.lib.test-support.conformance-scratch.tests))
    (is eq :passed (conformance-run-test name)))
  (conformance-scratch-clear!))

(define-test conformance-a-run-test-fails-for-a-case-with-findings
  (conformance-scratch-clear!)
  (conformance-eval-run '(define-conformance-run (conformance-failing-group)
                          :service "fixture" :adapter-label "service" :adapter :the-adapter))
  (is eq :failed (conformance-run-test (conformance-scratch-symbol "FIXTURE/FAILING/SERVICE")))
  (conformance-scratch-clear!))

(define-test conformance-a-run-test-asserts-once-for-each-case-and-names-the-findings
  (conformance-scratch-clear!)
  (conformance-eval-run '(define-conformance-run (conformance-failing-group)
                          :service "fixture" :adapter-label "service" :adapter :the-adapter))
  (let* ((report (let ((parachute:*context* nil)
                       (parachute:*parent* nil))
                   (parachute:test (conformance-scratch-symbol "FIXTURE/FAILING/SERVICE")
                                   :report 'parachute:quiet)))
         (assertions (remove-if-not (lambda (result) (typep result 'parachute:comparison-result))
                                    (coerce (parachute:results report) 'list)))
         (failed (remove-if-not (lambda (result) (eq :failed (parachute:status result)))
                                 assertions))
         (text (parachute:description (first failed))))
    (is = 2 (length assertions))
    (is = 1 (length failed))
    (true (search "breaks" text))
    (true (search "the first thing" text))
    (true (search "the second thing" text)))
  (conformance-scratch-clear!))

(define-test conformance-a-run-test-evaluates-the-adapter-when-it-runs
  (conformance-scratch-clear!)
  (setf *conformance-adapter-evaluations* 0)
  (conformance-eval-run '(define-conformance-run (conformance-holding-group)
                          :service "fixture" :adapter-label "service"
                          :adapter (progn (incf konbini.lib.test-support.tests::
                                          *conformance-adapter-evaluations*)
                                          :adapter)))
  (is = 0 *conformance-adapter-evaluations*)
  (is eq :passed (conformance-run-test (conformance-scratch-symbol "FIXTURE/SAMPLE/SERVICE")))
  (is = 1 *conformance-adapter-evaluations*)
  (conformance-scratch-clear!))

(define-test conformance-a-run-form-must-have-literal-strings-and-an-adapter
  (flet ((reason (form)
           (handler-case (progn (macroexpand-1 form) nil)
             (conformance-form-invalid (condition) (conformance-form-invalid-reason condition)))))
    (is eq :service (reason '(define-conformance-run (g) :service 5 :adapter-label "a" :adapter 1)))
    (is eq :service (reason '(define-conformance-run (g) :adapter-label "a" :adapter 1)))
    (is eq :service
        (reason '(define-conformance-run (g) :service "" :adapter-label "a" :adapter 1)))
    (is eq :adapter-label
        (reason '(define-conformance-run (g) :service "s" :adapter-label some-variable
                  :adapter 1)))
    (is eq :adapter-label (reason '(define-conformance-run (g) :service "s" :adapter 1)))
    (is eq :adapter (reason '(define-conformance-run (g) :service "s" :adapter-label "a")))
    (false (reason '(define-conformance-run (g) :service "s" :adapter-label "a" :adapter nil)))))

(define-test conformance-runs-lists-the-runs-of-a-package-sorted
  (conformance-scratch-clear!)
  (conformance-eval-run '(define-conformance-run (conformance-holding-group "two")
                          :service "koseki" :adapter-label "service" :adapter :a))
  (conformance-eval-run '(define-conformance-run (conformance-holding-group "one")
                          :service "koseki" :adapter-label "service" :adapter :a))
  (conformance-eval-run '(define-conformance-run (conformance-holding-group "one")
                          :service "akaibu" :adapter-label "http" :adapter :b))
  (conformance-eval-run '(define-conformance-run (conformance-holding-group "one")
                          :service "koseki" :adapter-label "http" :adapter :b))
  (let ((runs (conformance-scratch-runs)))
    (is equal '("akaibu" "koseki" "koseki" "koseki") (mapcar #'conformance-assignment-service runs))
    (is equal '("one" "one" "one" "two") (mapcar #'conformance-assignment-group runs))
    (is equal '("http" "http" "service" "service") (mapcar #'conformance-assignment-adapter runs))
    (true (every (lambda (run) (typep run 'conformance-assignment)) runs)))
  (conformance-scratch-clear!))

(define-test conformance-defining-a-run-again-replaces-it
  (conformance-scratch-clear!)
  (dotimes (count 3)
    (declare (ignorable count))
    (conformance-eval-run '(define-conformance-run (conformance-holding-group "one")
                            :service "koseki" :adapter-label "service" :adapter :a)))
  (is = 1 (length (conformance-scratch-runs)))
  (conformance-eval-run '(define-conformance-run (conformance-holding-group "one")
                          :service "koseki" :adapter-label "other" :adapter :a))
  (is equal '("other" "service")
      (mapcar #'conformance-assignment-adapter (conformance-scratch-runs)))
  (conformance-scratch-clear!))

(define-test conformance-a-plain-test-is-not-a-run
  (conformance-scratch-clear!)
  (conformance-eval-run '(parachute:define-test a-plain-test (parachute:true t)))
  (conformance-eval-run '(define-conformance-run (conformance-holding-group)
                          :service "koseki" :adapter-label "service" :adapter :a))
  (is = 2 (length (parachute:package-tests '#:konbini.lib.test-support.conformance-scratch.tests)))
  (is equal '("koseki") (mapcar #'conformance-assignment-service (conformance-scratch-runs)))
  (conformance-scratch-clear!))

(define-test conformance-a-run-test-holds-its-service-group-and-label
  (conformance-scratch-clear!)
  (conformance-eval-run '(define-conformance-run (conformance-holding-group "g")
                          :service "koseki" :adapter-label "service" :adapter :a))
  (let ((test (parachute:find-test (conformance-scratch-symbol "KOSEKI/G/SERVICE")
                                   '#:konbini.lib.test-support.conformance-scratch.tests)))
    (is string= "koseki" (conformance-run-test-service test))
    (is string= "g" (conformance-run-test-group test))
    (is string= "service" (conformance-run-test-adapter-label test)))
  (conformance-scratch-clear!))

(define-test conformance-runs-answers-a-fresh-list-and-an-empty-one-for-no-run
  (conformance-scratch-clear!)
  (is equal '() (conformance-scratch-runs))
  (is equal '() (conformance-runs "KONBINI.LIB.TEST-SUPPORT.TESTS"))
  (conformance-eval-run '(define-conformance-run (conformance-holding-group)
                          :service "koseki" :adapter-label "service" :adapter :a))
  (let ((runs (conformance-scratch-runs)))
    (setf (first runs) nil)
    (true (typep (first (conformance-scratch-runs)) 'conformance-assignment)))
  (fail (conformance-runs 5) 'type-error)
  (fail (conformance-runs "NO-SUCH-PACKAGE-OF-KONBINI") 'type-error)
  (conformance-scratch-clear!))

(define-test conformance-loading-a-group-defines-no-test
  (conformance-scratch-clear!)
  (conformance-holding-group "loaded-only")
  (conformance-failing-group)
  (is = 0 (length (parachute:package-tests '#:konbini.lib.test-support.conformance-scratch.tests)))
  (is equal '() (conformance-scratch-runs)))

;;; Review corrections (WP9)

;;; H. An adapter form that signals

(define-test conformance-an-adapter-form-that-signals-is-one-failing-assertion
  (conformance-scratch-clear!)
  (conformance-eval-run '(define-conformance-run (conformance-holding-group)
                          :service "fixture" :adapter-label "service"
                          :adapter (error 'type-error :datum "tok-s3cret" :expected-type 'null)))
  (let* ((report (let ((parachute:*context* nil)
                       (parachute:*parent* nil))
                   (parachute:test (conformance-scratch-symbol "FIXTURE/SAMPLE/SERVICE")
                                   :report 'parachute:quiet)))
         (results (coerce (parachute:results report) 'list))
         (assertions (remove-if-not (lambda (result) (typep result 'parachute:comparison-result))
                                    results))
         (text (format nil "~{~A~%~}" (mapcar #'parachute:description assertions))))
    (is eq :failed (parachute:status report))
    (is = 1 (length assertions))
    (is eq :failed (parachute:status (first assertions)))
    (true (search "TYPE-ERROR" text))
    (false (search "tok-s3cret" (format nil "~{~A~%~}"
                                        (mapcar (lambda (result)
                                                  (format nil "~A ~A" (parachute:expression result)
                                                          (parachute:description result)))
                                                results)))))
  (conformance-scratch-clear!))

;;; I. Names that cannot collide

(define-test conformance-a-run-form-refuses-names-that-could-collide
  (flet ((reason (service label)
           (handler-case (progn (macroexpand-1 `(define-conformance-run (g) :service ,service
                                                  :adapter-label ,label :adapter 1))
                                nil)
             (conformance-form-invalid (condition) (conformance-form-invalid-reason condition)))))
    (is eq :service (reason "fetch-work" "service"))
    (is eq :service (reason "Fetch" "service"))
    (is eq :service (reason "fetch work" "service"))
    (is eq :service (reason "fetch2" "service"))
    (is eq :service (reason "" "service"))
    (is eq :adapter-label (reason "fetch" "fetch-work"))
    (is eq :adapter-label (reason "fetch" "Fetch Work"))
    (is eq :adapter-label (reason "fetch" "fetch  work"))
    (is eq :adapter-label (reason "fetch" ""))
    (is eq :adapter-label (reason "fetch" " x"))
    (is eq :adapter-label (reason "fetch" "x "))
    (is eq :adapter-label (reason "fetch" "x/y"))
    (false (reason "fetch" "service"))
    (false (reason "fetch" "fetch work 2"))
    (false (reason "fetch" "h2"))))

;;; J. The protocol is documented

(define-test conformance-the-protocol-states-when-the-adapter-is-evaluated
  (let ((text (conformance-flatten-text (documentation 'define-conformance-run 'function))))
    (dolist (phrase '("evaluated once for each run of the test, never at load"
                      "every case of the run is given that one adapter"
                      "takes a factory in its adapter"
                      "for each case"
                      "name of a run's test is made by this protocol"
                      "case names are the group's data"))
      (true (search phrase text) "The docstring lacks ~S." phrase))))

(defun conformance-flatten-text (text)
  (with-output-to-string (out)
    (reduce (lambda (space? char)
              (cond ((member char '(#\Space #\Newline))
                     (unless space? (write-char #\Space out))
                     t)
                    (t (write-char char out) nil)))
            text :initial-value nil)))

;;; L. Survivors of the review

(define-test conformance-runs-sort-by-service-before-group
  (conformance-scratch-clear!)
  (conformance-eval-run '(define-conformance-run (conformance-holding-group "a")
                          :service "koseki" :adapter-label "service" :adapter :a))
  (conformance-eval-run '(define-conformance-run (conformance-holding-group "z")
                          :service "akaibu" :adapter-label "service" :adapter :a))
  (is equal '("akaibu" "koseki")
      (mapcar #'conformance-assignment-service (conformance-scratch-runs)))
  (conformance-scratch-clear!))

(define-test conformance-a-group-copies-its-name-strings
  (let* ((name (copy-seq "group"))
         (documentation (copy-seq "doc"))
         (case-name (copy-seq "case"))
         (group (make-conformance-group name documentation
                                        (list (cons case-name (lambda (adapter) adapter))))))
    (setf (char name 0) #\X
          (char documentation 0) #\X
          (char case-name 0) #\X)
    (is string= "group" (conformance-group-name group))
    (is string= "doc" (conformance-group-documentation group))
    (is equal '("case") (conformance-group-case-names group))))

(define-test conformance-runs-answers-fresh-strings
  (conformance-scratch-clear!)
  (conformance-eval-run '(define-conformance-run (conformance-holding-group "g")
                          :service "koseki" :adapter-label "service" :adapter :a))
  (let ((run (first (conformance-scratch-runs))))
    (setf (char (conformance-assignment-service run) 0) #\X
          (char (conformance-assignment-group run) 0) #\X
          (char (conformance-assignment-adapter run) 0) #\X))
  (let ((again (first (conformance-scratch-runs))))
    (is equal '("koseki" "g" "service")
        (list (conformance-assignment-service again) (conformance-assignment-group again)
              (conformance-assignment-adapter again))))
  (is string= "koseki" (conformance-run-test-service
                        (parachute:find-test
                         (conformance-scratch-symbol "KOSEKI/G/SERVICE")
                         '#:konbini.lib.test-support.conformance-scratch.tests)))
  (conformance-scratch-clear!))

(define-test conformance-check-answers-fresh-findings-and-names
  (let* ((shared (list "a" "b"))
         (group (make-conformance-group "g" "d" (list (cons "case" (lambda (adapter)
                                                                     (declare (ignore adapter))
                                                                     shared)))))
         (answer (check-conformance-group group :adapter)))
    (setf (first (cdr (first answer))) "changed")
    (setf (char (car (first answer)) 0) #\X)
    (is equal '("a" "b") shared)
    (is equal '("case") (conformance-group-case-names group))
    (is equal '(("case" "a" "b")) (check-conformance-group group :adapter))))

(define-test conformance-a-circular-list-of-cases-is-refused
  (let ((cases (list (cons "one" (lambda (adapter) adapter)))))
    (setf (cdr cases) cases)
    (is eq :refused
        (handler-case (sb-ext:with-timeout 5
                        (make-conformance-group "g" "d" cases)
                        :made)
          (type-error () :refused)
          (sb-ext:timeout () :timed-out)))))

;;; The groups a suite names (ADR 0002, "Conformance checks", bullet 4)

(defpackage #:konbini.lib.test-support.suite-scratch-ok.tests
  (:use #:common-lisp)
  (:export #:conformance-groups))

(defun konbini.lib.test-support.suite-scratch-ok.tests:conformance-groups ()
  (list (conformance-holding-group "zebra") (conformance-holding-group "apple")))

(defpackage #:konbini.lib.test-support.suite-scratch-internal.tests
  (:use #:common-lisp))

(defun konbini.lib.test-support.suite-scratch-internal.tests::conformance-groups ()
  (list (conformance-holding-group "apple")))

(defpackage #:konbini.lib.test-support.suite-scratch-bare.tests
  (:use #:common-lisp))

(defpackage #:konbini.lib.test-support.suite-scratch-text.tests
  (:use #:common-lisp)
  (:export #:conformance-groups))

(defun konbini.lib.test-support.suite-scratch-text.tests:conformance-groups ()
  "not a list")

(defpackage #:konbini.lib.test-support.suite-scratch-mixed.tests
  (:use #:common-lisp)
  (:export #:conformance-groups))

(defun konbini.lib.test-support.suite-scratch-mixed.tests:conformance-groups ()
  (list (conformance-holding-group "apple") "banana"))

(defun conformance-suite-reason (package)
  "The reason of the CONFORMANCE-SUITE-INVALID that (SUITE-GROUP-NAMES PACKAGE)
signals, and the package name in it, or NIL when it signals none."
  (handler-case (progn (suite-group-names package) nil)
    (conformance-suite-invalid (condition)
      (list (conformance-suite-invalid-reason condition)
            (conformance-suite-invalid-package-name condition)))))

(define-test conformance-a-suite-names-its-groups-sorted-and-fresh
  (let ((names (suite-group-names '#:konbini.lib.test-support.suite-scratch-ok.tests)))
    (is equal '("apple" "zebra") names)
    (false (eq names (suite-group-names "KONBINI.LIB.TEST-SUPPORT.SUITE-SCRATCH-OK.TESTS")))
    (is equal '("apple" "zebra")
        (suite-group-names "KONBINI.LIB.TEST-SUPPORT.SUITE-SCRATCH-OK.TESTS"))))

(define-test conformance-a-package-without-the-function-is-an-invalid-suite
  (is equal '(:no-groups-function "KONBINI.LIB.TEST-SUPPORT.SUITE-SCRATCH-BARE.TESTS")
      (conformance-suite-reason '#:konbini.lib.test-support.suite-scratch-bare.tests))
  ;; internal in the package: not external, so not the suite's interface
  (is equal '(:no-groups-function "KONBINI.LIB.TEST-SUPPORT.SUITE-SCRATCH-INTERNAL.TESTS")
      (conformance-suite-reason '#:konbini.lib.test-support.suite-scratch-internal.tests)))

(define-test conformance-an-answer-that-is-no-list-of-groups-is-an-invalid-suite
  (is equal '(:not-a-list-of-groups "KONBINI.LIB.TEST-SUPPORT.SUITE-SCRATCH-TEXT.TESTS")
      (conformance-suite-reason '#:konbini.lib.test-support.suite-scratch-text.tests))
  (is equal '(:not-a-list-of-groups "KONBINI.LIB.TEST-SUPPORT.SUITE-SCRATCH-MIXED.TESTS")
      (conformance-suite-reason '#:konbini.lib.test-support.suite-scratch-mixed.tests)))

(define-test conformance-a-name-of-no-package-is-an-invalid-suite
  (is equal '(:no-package "KONBINI.LIB.TEST-SUPPORT.NO-SUCH-SUITE")
      (conformance-suite-reason "KONBINI.LIB.TEST-SUPPORT.NO-SUCH-SUITE")))

(define-test conformance-the-report-of-an-invalid-suite-names-the-package-and-the-reason
  (let ((text (handler-case (suite-group-names '#:konbini.lib.test-support.suite-scratch-bare.tests)
                (conformance-suite-invalid (condition) (princ-to-string condition)))))
    (true (search "SUITE-SCRATCH-BARE.TESTS" text))
    (true (search "no-groups-function" text))))

(defpackage #:konbini.lib.test-support.suite-scratch-unbound.tests
  (:use #:common-lisp)
  (:export #:conformance-groups))

(defpackage #:konbini.lib.test-support.suite-scratch-dotted.tests
  (:use #:common-lisp)
  (:export #:conformance-groups))

(defun konbini.lib.test-support.suite-scratch-dotted.tests:conformance-groups ()
  (cons (conformance-holding-group "apple") 5))

(defpackage #:konbini.lib.test-support.suite-scratch-circular.tests
  (:use #:common-lisp)
  (:export #:conformance-groups))

(defun konbini.lib.test-support.suite-scratch-circular.tests:conformance-groups ()
  (let ((list (list (conformance-holding-group "apple"))))
    (setf (cdr list) list)
    list))

(defpackage #:konbini.lib.test-support.suite-scratch-inherits.tests
  (:use #:common-lisp #:konbini.lib.test-support.suite-scratch-ok.tests))

(define-test conformance-an-exported-symbol-with-no-function-is-an-invalid-suite
  (is equal '(:no-groups-function "KONBINI.LIB.TEST-SUPPORT.SUITE-SCRATCH-UNBOUND.TESTS")
      (conformance-suite-reason '#:konbini.lib.test-support.suite-scratch-unbound.tests)))

(define-test conformance-a-dotted-or-circular-answer-is-an-invalid-suite
  (is equal '(:not-a-list-of-groups "KONBINI.LIB.TEST-SUPPORT.SUITE-SCRATCH-DOTTED.TESTS")
      (conformance-suite-reason '#:konbini.lib.test-support.suite-scratch-dotted.tests))
  ;; A check that walks a circular list never ends: the timeout turns that
  ;; into a failure of the test and not a hang of the build.
  (is equal '(:not-a-list-of-groups "KONBINI.LIB.TEST-SUPPORT.SUITE-SCRATCH-CIRCULAR.TESTS")
      (handler-case
          (sb-ext:with-timeout 20
            (conformance-suite-reason '#:konbini.lib.test-support.suite-scratch-circular.tests))
        (sb-ext:timeout () :timed-out))))

(define-test conformance-an-inherited-conformance-groups-is-not-the-suites-own
  ;; The package uses a suite's package, so the symbol is accessible in it
  ;; and is not external there: the suite names its groups with its own word.
  (is equal '(:no-groups-function "KONBINI.LIB.TEST-SUPPORT.SUITE-SCRATCH-INHERITS.TESTS")
      (conformance-suite-reason '#:konbini.lib.test-support.suite-scratch-inherits.tests)))

(define-test conformance-a-suite-gives-each-group-with-its-case-names
  (let ((groups (suite-groups '#:konbini.lib.test-support.suite-scratch-ok.tests)))
    (is equal '(("apple" "first" "second") ("zebra" "first" "second")) groups)
    (false (eq groups (suite-groups '#:konbini.lib.test-support.suite-scratch-ok.tests)))))

;;; A run carries its group's identity

(define-test conformance-a-run-test-holds-the-case-names-of-its-group
  (conformance-scratch-clear!)
  (conformance-eval-run '(define-conformance-run (conformance-failing-group)
                          :service "fixture" :adapter-label "service" :adapter :the-adapter))
  (let* ((test (parachute:find-test (conformance-scratch-symbol "FIXTURE/FAILING/SERVICE")
                                    '#:konbini.lib.test-support.conformance-scratch.tests))
         (names (conformance-run-test-case-names test)))
    (is equal '("holds" "breaks") names)
    (false (eq names (conformance-run-test-case-names test)))
    (false (eq (first names) (first (conformance-run-test-case-names test)))))
  (conformance-scratch-clear!))

(define-test conformance-the-records-of-a-package-name-service-group-adapter-package-and-cases
  (conformance-scratch-clear!)
  (conformance-eval-run '(define-conformance-run (conformance-holding-group "two")
                          :service "koseki" :adapter-label "service" :adapter nil))
  (conformance-eval-run '(define-conformance-run (conformance-failing-group)
                          :service "akaibu" :adapter-label "other one" :adapter nil))
  (let ((records (conformance-run-records
                  '#:konbini.lib.test-support.conformance-scratch.tests)))
    (is = 2 (length records))
    (true (every #'conformance-run? records))
    (is equal '("akaibu" "failing" "other one" "KONBINI.LIB.TEST-SUPPORT.CONFORMANCE-SCRATCH.TESTS"
                ("holds" "breaks"))
        (let ((record (first records)))
          (list (conformance-run-service record) (conformance-run-group record)
                (conformance-run-adapter record) (conformance-run-package-name record)
                (conformance-run-case-names record))))
    (is equal '("koseki" "two" "service" ("first" "second"))
        (let ((record (second records)))
          (list (conformance-run-service record) (conformance-run-group record)
                (conformance-run-adapter record) (conformance-run-case-names record)))))
  (conformance-scratch-clear!)
  (is equal '() (conformance-run-records
                 '#:konbini.lib.test-support.conformance-scratch.tests)))

(define-test conformance-the-records-are-sorted-by-group-and-not-by-test-name-or-definition
  ;; The test of the group "x-y" is named FIXTURE/X-Y/SERVICE, which sorts
  ;; before FIXTURE/X/SERVICE because a hyphen sorts before a slash; the group
  ;; "x" sorts before "x-y". The answer is the same in either order of definition.
  (dolist (groups '(("x-y" "x") ("x" "x-y")))
    (conformance-scratch-clear!)
    (dolist (group groups)
      (conformance-eval-run `(define-conformance-run (conformance-holding-group ,group)
                               :service "fixture" :adapter-label "service" :adapter nil)))
    (is equal '("x" "x-y")
        (mapcar #'conformance-run-group
                (conformance-run-records
                 '#:konbini.lib.test-support.conformance-scratch.tests))))
  (conformance-scratch-clear!))
