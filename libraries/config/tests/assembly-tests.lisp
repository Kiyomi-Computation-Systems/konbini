(in-package #:konbini.lib.config.tests)

;;; Helpers

(defun flunk (message)
  "Fail the running test with MESSAGE."
  (is equal :unreachable message))

(defmacro expect-signal (type &body body)
  "Pass when BODY signals a condition of TYPE."
  `(fail (progn ,@body) ,type))

(defun port-declaration ()
  "The declaration of the first test."
  (decl "application.listener.port" :owner "application"
                    :type '(:integer 1 65535) :default 5000))

(defun reader-of (&rest pairs)
  "A reader that returns PAIRS, (NAME . VALUE), and PATH."
  (lambda () (append pairs '(("PATH" . "/bin")))))

(defun assembly-problems (declarations &rest arguments)
  "The problems of the INVALID-CONFIGURATION that assembling DECLARATIONS
signals, each as (CLASS . NAMES), or :ASSEMBLED when it returns."
  (handler-case (progn (apply #'assemble-configuration declarations arguments) :assembled)
    (invalid-configuration (condition)
      (mapcar (lambda (problem)
                (cons (config-problem-class problem) (config-problem-names problem)))
              (invalid-configuration-problems condition)))))

(defun string-decl (key &rest arguments)
  "A string declaration of KEY owned by the first segment of KEY."
  (apply #'decl key :owner (subseq key 0 (position #\. key)) :type :string
         arguments))

(defun int-decl (key &rest arguments)
  "An integer 0 to 1000 declaration of KEY."
  (apply #'decl key :owner (subseq key 0 (position #\. key))
         :type '(:integer 0 1000) arguments))

(defun secret-decl (key &rest arguments)
  "A secret reference declaration of KEY."
  (apply #'decl key :owner (subseq key 0 (position #\. key))
         :type :secret-reference arguments))

(defun counting-resolver (answer)
  "A resolver that returns ANSWER, a string, NIL, or a function of the
reference, and a function that returns the references it was called with."
  (let ((calls '()))
    (values (lambda (reference)
              (push reference calls)
              (if (functionp answer) (funcall answer reference) answer))
            (lambda () (reverse calls)))))

;;; The first test: a misspelled variable

(define-test unknown-variable-is-reported
  (is equal '((:unknown-variable "KONBINI_APPLICATION_LISTNER_PORT"))
      (assembly-problems (list (port-declaration))
                         :reader (reader-of '("KONBINI_APPLICATION_LISTNER_PORT" . "80")))))

(define-test problem-is-a-config-problem-with-exactly-those-names
  (let ((problems (handler-case
                      (assemble-configuration
                       (list (port-declaration))
                       :reader (lambda () '(("KONBINI_APPLICATION_LISTNER_PORT" . "80")
                                            ("PATH" . "/bin"))))
                    (invalid-configuration (condition)
                      (invalid-configuration-problems condition)))))
    (is = 1 (length problems))
    (is eq :unknown-variable (config-problem-class (first problems)))
    (is equal '("KONBINI_APPLICATION_LISTNER_PORT") (config-problem-names (first problems)))))

(define-test the-defaults-assemble
  (let ((config (assemble-configuration (list (port-declaration))
                                        :reader (lambda () '()))))
    (is = 5000 (config-value config "application.listener.port"))
    (true (config-applicable? config "application.listener.port"))))

(define-test the-environment-overrides-the-default
  (let ((config (assemble-configuration
                 (list (port-declaration))
                 :reader (reader-of '("KONBINI_APPLICATION_LISTENER_PORT" . "8080")))))
    (is = 8080 (config-value config "application.listener.port"))))

;;; Errors from the functions the application supplies

(defparameter +distinct+ "DISTINCT-SUPPLIED-7731"
  "A value whose text a supplied function puts in its error.")

(define-condition supplied-trouble (error)
  ((text :initarg :text :reader supplied-trouble-text))
  (:report (lambda (condition stream)
             (format stream "trouble with ~A" (supplied-trouble-text condition)))))

(defun trouble (&rest arguments)
  "Signal a SUPPLIED-TROUBLE whose text is +DISTINCT+, whatever ARGUMENTS."
  (declare (ignore arguments))
  (error 'supplied-trouble :text +distinct+))

(defun outcome-with-texts (declarations &rest arguments)
  "Two values: the problems of the INVALID-CONFIGURATION that assembling
DECLARATIONS signals, each as (CLASS . NAMES), or :ASSEMBLED; and every
printed form of the condition and of its problems."
  (handler-case (progn (apply #'assemble-configuration declarations arguments)
                       (values :assembled '()))
    (invalid-configuration (condition)
      (let ((problems (invalid-configuration-problems condition)))
        (values (mapcar (lambda (problem)
                          (cons (config-problem-class problem) (config-problem-names problem)))
                        problems)
                (all-problem-text problems condition))))))

(defun no-distinct-text? (texts)
  "True when no text of TEXTS contains +DISTINCT+."
  (notany (lambda (text) (contains? +distinct+ text)) texts))

(defun function-failure (declarations &rest arguments)
  "The role and key of the CONFIG-FUNCTION-FAILED that assembling
DECLARATIONS signals, and whether no printed form of it shows +DISTINCT+;
:NONE when nothing is signalled."
  (handler-case (progn (apply #'assemble-configuration declarations arguments) :none)
    (config-function-failed (condition)
      (list (config-function-failed-role condition) (config-function-failed-key condition)
            (no-distinct-text? (list (princ-to-string condition) (prin1-to-string condition)
                                     (format nil "~S" (config-function-failed-key condition))))))))

(define-test a-validator-that-signals-makes-the-key-malformed
  (multiple-value-bind (problems texts)
      (outcome-with-texts (list (string-decl "a.x" :validator #'trouble) (int-decl "a.n"))
                          :reader (reader-of (cons "KONBINI_A_X" +distinct+)
                                             '("KONBINI_A_N" . "bad")
                                             '("KONBINI_ZZ" . "1")))
    (is equal '((:malformed "a.n") (:malformed "a.x") (:unknown-variable "KONBINI_ZZ")) problems)
    (true (no-distinct-text? texts))))

(define-test a-default-function-that-signals-leaves-the-key-without-a-default
  (multiple-value-bind (problems texts)
      (outcome-with-texts (list (int-decl "a.n" :default-function #'trouble))
                          :reader (lambda () '()))
    (is equal '((:malformed "a.n")) problems)
    (true (no-distinct-text? texts)))
  ;; a set variable needs no default, and an inapplicable key is not judged
  (is eq :assembled
      (assembly-problems (list (int-decl "a.n" :default-function #'trouble))
                         :reader (reader-of '("KONBINI_A_N" . "5"))))
  (is eq :assembled
      (assembly-problems (list (int-decl "a.n" :default-function #'trouble
                                               :applicable? (constantly nil)))
                         :reader (lambda () '())))
  ;; the lookup of that key gives NIL, and the other problems are still reported
  (let ((answer :unset))
    (is equal '((:malformed "a.n") (:unknown-variable "KONBINI_ZZ"))
        (assembly-problems (list (int-decl "a.n" :default-function #'trouble))
                           :reader (reader-of '("KONBINI_ZZ" . "1"))
                           :context-function (lambda (lookup)
                                               (setf answer (funcall lookup "a.n"))
                                               nil)))
    (is eq nil answer)))

(define-test a-rule-check-that-signals-is-a-conflict-with-the-rules-names
  (multiple-value-bind (problems texts)
      (outcome-with-texts (list (int-decl "a.x" :default 1) (int-decl "a.y" :default 2))
                          :reader (lambda () '())
                          :rules (list (make-rule '("a.x" "a.y") #'trouble
                                                  :names '("a.y" "a.x" "b.z"))))
    (is equal '((:conflict "a.y" "a.x" "b.z")) problems)
    (true (no-distinct-text? texts))))

(define-test a-resolver-that-signals-makes-the-key-unresolvable
  (multiple-value-bind (problems texts)
      (outcome-with-texts (list (secret-decl "a.token") (secret-decl "a.fine"))
                          :reader (reader-of '("KONBINI_A_TOKEN" . "env:X")
                                             '("KONBINI_A_FINE" . "env:FINE"))
                          :resolver (lambda (reference)
                                      (if (string= "X" (secret-reference-payload reference))
                                          (trouble reference)
                                          "ok")))
    (is equal '((:unresolvable-secret "a.token")) problems)
    (true (no-distinct-text? texts))))

(define-test an-applicable-function-that-signals-is-a-function-failure
  (is equal '(:applicable "a.x" t)
      (function-failure (list (string-decl "a.x" :default +distinct+ :applicable? #'trouble))
                        :reader (reader-of (cons "KONBINI_A_X" +distinct+)))))

(define-test a-context-function-that-signals-is-a-function-failure
  (is equal '(:context nil t)
      (function-failure (list (string-decl "a.x" :default +distinct+))
                        :reader (reader-of (cons "KONBINI_A_X" +distinct+))
                        :context-function #'trouble))
  ;; the library's own signal for an unknown key still reaches the caller
  (expect-signal 'unknown-config-key
    (assemble-configuration (list (port-declaration)) :reader (lambda () '())
                            :context-function (lambda (lookup) (funcall lookup "no.such.key")))))

;;; Step 2: collecting

(define-test other-names-are-ignored
  (is eq :assembled
      (assembly-problems (list (port-declaration))
                         :reader (reader-of '("konbini_whatever" . "1") '("KONBINI" . "1")
                                            '("OTHER_KONBINI_X" . "1") '("HOME" . "/")))))

(define-test the-bare-prefix-is-an-unknown-variable
  (is equal '((:unknown-variable "KONBINI_"))
      (assembly-problems '() :reader (reader-of '("KONBINI_" . "1")))))

(define-test duplicate-variable-is-reported-once-per-name-and-treated-as-unset
  (let ((declarations (list (port-declaration))))
    (is equal '((:duplicate-variable "KONBINI_APPLICATION_LISTENER_PORT"))
        (assembly-problems declarations
                           :reader (reader-of '("KONBINI_APPLICATION_LISTENER_PORT" . "1")
                                              '("KONBINI_APPLICATION_LISTENER_PORT" . "1")
                                              '("KONBINI_APPLICATION_LISTENER_PORT" . "1"))))
    ;; treated as unset, but the key is not also missing, as a malformed one is not
    (is equal '((:duplicate-variable "KONBINI_A_X"))
        (assembly-problems (list (string-decl "a.x"))
                           :reader (reader-of '("KONBINI_A_X" . "v") '("KONBINI_A_X" . "w"))))))

(define-test a-duplicate-variable-of-a-key-with-a-default-or-an-inapplicable-key
  (is equal '((:duplicate-variable "KONBINI_A_N"))
      (assembly-problems (list (int-decl "a.n" :default 1))
                         :reader (reader-of '("KONBINI_A_N" . "1") '("KONBINI_A_N" . "2"))))
  (is equal '((:duplicate-variable "KONBINI_A_N"))
      (assembly-problems (list (int-decl "a.n" :applicable? (constantly nil)))
                         :reader (reader-of '("KONBINI_A_N" . "1") '("KONBINI_A_N" . "2")))))

(define-test duplicate-unknown-variable-is-both
  (is equal '((:duplicate-variable "KONBINI_Z") (:unknown-variable "KONBINI_Z"))
      (assembly-problems '() :reader (reader-of '("KONBINI_Z" . "1") '("KONBINI_Z" . "2")))))

(define-test the-reader-is-called-exactly-once
  (let ((calls 0))
    (assemble-configuration (list (port-declaration) (int-decl "a.n" :default 1))
                            :reader (lambda () (incf calls) '()))
    (is = 1 calls)
    (setf calls 0)
    (assembly-problems (list (string-decl "a.x"))
                       :reader (lambda () (incf calls) '(("KONBINI_Q" . "1"))))
    (is = 1 calls)))

;;; Step 3: parsing

(define-test malformed-value
  (is equal '((:malformed "application.listener.port"))
      (assembly-problems (list (port-declaration))
                         :reader (reader-of '("KONBINI_APPLICATION_LISTENER_PORT" . "99999"))))
  (is equal '((:malformed "application.listener.port"))
      (assembly-problems (list (port-declaration))
                         :reader (reader-of '("KONBINI_APPLICATION_LISTENER_PORT" . " 80")))))

(define-test validator-failure-is-malformed
  (is equal '((:malformed "a.x"))
      (assembly-problems (list (string-decl "a.x" :validator (lambda (text) (string= text "ok"))))
                         :reader (reader-of '("KONBINI_A_X" . "bad"))))
  (is eq :assembled
      (assembly-problems (list (string-decl "a.x" :validator (lambda (text) (string= text "ok"))))
                         :reader (reader-of '("KONBINI_A_X" . "ok")))))

(define-test malformed-key-is-not-also-missing
  (is equal '((:malformed "a.x"))
      (assembly-problems (list (string-decl "a.x") (int-decl "a.n"))
                         :reader (reader-of '("KONBINI_A_X" . "") '("KONBINI_A_N" . "5")))))

(define-test malformed-key-with-a-default-is-still-reported
  (is equal '((:malformed "a.n"))
      (assembly-problems (list (int-decl "a.n" :default 7))
                         :reader (reader-of '("KONBINI_A_N" . "x")))))

(define-test invalid-reference
  (multiple-value-bind (resolver calls) (counting-resolver "secret-value")
    (is equal '((:invalid-reference "a.token"))
        (assembly-problems (list (secret-decl "a.token"))
                           :reader (reader-of '("KONBINI_A_TOKEN" . "TOKEN"))
                           :resolver resolver))
    (is equal '() (funcall calls)))
  (dolist (text '("vault:x" "env:" "file:relative" " env:X" "ENV:X"))
    (is equal '((:invalid-reference "a.token"))
        (assembly-problems (list (secret-decl "a.token"))
                           :reader (reader-of (cons "KONBINI_A_TOKEN" text))
                           :resolver (constantly "s"))
        text)))

;;; Step 4: the context

(define-test the-context-function-is-called-once-and-its-result-reaches-everything
  (let ((calls 0)
        (seen '()))
    (let ((config (assemble-configuration
                   (list (string-decl "a.x" :default "d"
                                            :applicable? (lambda (context)
                                                           (push context seen)
                                                           (eq :go (getf context :mode))))
                         (string-decl "b.y" :default "e"
                                            :applicable? (lambda (context)
                                                           (push context seen)
                                                           t)))
                   :reader (lambda () '())
                   :context-function (lambda (lookup)
                                       (declare (ignore lookup))
                                       (incf calls)
                                       (list :mode :go)))))
      (is = 1 calls)
      (is equal '((:mode :go) (:mode :go)) seen)
      (is equal '(:mode :go) (config-context config))
      (true (config-applicable? config "a.x")))))

(define-test the-context-function-is-called-once-even-when-problems-were-found
  (let ((calls 0))
    (assembly-problems (list (port-declaration))
                       :reader (reader-of '("KONBINI_ZZZ" . "1"))
                       :context-function (lambda (lookup) (declare (ignore lookup))
                                           (incf calls) nil))
    (is = 1 calls)))

(define-test the-context-defaults-to-nil
  (let ((config (assemble-configuration
                 (list (port-declaration))
                 :reader (lambda () '()))))
    (is eq nil (config-context config)))
  (let ((seen :unset))
    (assemble-configuration (list (string-decl "a.x" :default "d"
                                                     :applicable? (lambda (context)
                                                                    (setf seen context)
                                                                    t)))
                            :reader (lambda () '()))
    (is eq nil seen)))

(define-test the-lookup-gives-parsed-value-then-default-then-nil
  (let ((answers '()))
    (assemble-configuration
     (list (int-decl "a.set")
           (int-decl "a.defaulted" :default 7)
           (int-decl "a.computed"
                     :default-function (lambda (lookup) (+ 1 (funcall lookup "a.set"))))
           (string-decl "a.bad" :applicable? (constantly nil)))
     :reader (reader-of '("KONBINI_A_SET" . "41"))
     :context-function (lambda (lookup)
                         (setf answers (list (funcall lookup "a.set")
                                             (funcall lookup "a.defaulted")
                                             (funcall lookup "a.computed")
                                             (funcall lookup "a.bad")))
                         nil))
    (is equal '(41 7 42 nil) answers)))

(define-test the-lookup-of-an-unknown-key-signals
  (handler-case
      (progn (assemble-configuration (list (port-declaration))
                                     :reader (lambda () '())
                                     :context-function (lambda (lookup)
                                                         (funcall lookup "no.such.key")))
             (flunk "no signal"))
    (unknown-config-key (condition)
      (is string= "no.such.key" (unknown-config-key-key condition)))))

(define-test the-lookup-gives-the-default-of-a-malformed-key-not-its-text
  (let ((answer nil))
    (assembly-problems (list (int-decl "a.n" :default 3))
                       :reader (reader-of '("KONBINI_A_N" . "oops"))
                       :context-function (lambda (lookup) (setf answer (funcall lookup "a.n")) nil))
    (is = 3 answer)))

;;; Defaults that are computed

(define-test default-function-uses-another-key-that-was-set
  (let ((declarations
          (list (int-decl "a.base")
                (int-decl "a.derived"
                          :default-function (lambda (lookup) (* 2 (funcall lookup "a.base")))))))
    (is = 42 (config-value (assemble-configuration
                            declarations :reader (reader-of '("KONBINI_A_BASE" . "21")))
                           "a.derived"))
    (is = 10 (config-value (assemble-configuration
                            declarations
                            :reader (reader-of '("KONBINI_A_BASE" . "21")
                                               '("KONBINI_A_DERIVED" . "10")))
                           "a.derived"))))

(define-test default-function-uses-another-keys-default
  (let ((config (assemble-configuration
                 (list (int-decl "a.base" :default 4)
                       (int-decl "a.derived"
                                 :default-function (lambda (lookup)
                                                     (+ 1 (funcall lookup "a.base")))))
                 :reader (lambda () '()))))
    (is = 5 (config-value config "a.derived"))))

(define-test default-function-looking-up-itself-gets-nil
  (let ((got :unset))
    (let ((config (assemble-configuration
                   (list (int-decl "a.self"
                                   :default-function (lambda (lookup)
                                                       (setf got (funcall lookup "a.self"))
                                                       9)))
                   :reader (lambda () '()))))
      (is eq nil got)
      (is = 9 (config-value config "a.self")))))

(define-test default-functions-that-look-up-each-other-terminate
  (let ((config (assemble-configuration
                 (list (int-decl "a.p" :default-function
                                 (lambda (lookup) (or (funcall lookup "a.q") 1)))
                       (int-decl "a.q" :default-function
                                 (lambda (lookup) (or (funcall lookup "a.p") 2))))
                 :reader (lambda () '()))))
    ;; computing p looks up q, which computes q with p already in progress (NIL), so
    ;; p = q = 2; computing q looks up p with q in progress, so q = p = 1
    (is = 2 (config-value config "a.p"))
    (is = 1 (config-value config "a.q"))))

(define-test default-function-lookup-of-an-unknown-key-signals
  (expect-signal 'unknown-config-key (assemble-configuration
     (list (int-decl "a.n" :default-function (lambda (lookup) (funcall lookup "a.ghost"))))
     :reader (lambda () '()))))

(define-test computed-default-out-of-range-is-malformed
  (is equal '((:malformed "a.n"))
      (assembly-problems (list (int-decl "a.n" :default-function (constantly 1001))
                               (int-decl "a.ok" :default-function (constantly 1000)))
                         :reader (lambda () '()))))

(define-test computed-default-of-the-wrong-kind-or-failing-the-validator-is-malformed
  (is equal '((:malformed "a.n"))
      (assembly-problems (list (int-decl "a.n" :default-function (constantly "5")))
                         :reader (lambda () '())))
  (is equal '((:malformed "a.n"))
      (assembly-problems (list (int-decl "a.n" :default-function (constantly nil)))
                         :reader (lambda () '())))
  (is equal '((:malformed "a.s"))
      (assembly-problems (list (string-decl "a.s" :validator (lambda (text) (string= text "x"))
                                                  :default-function (constantly "y")))
                         :reader (lambda () '())))
  (is equal '((:malformed "a.b"))
      (assembly-problems (list (decl "a.b" :owner "a" :type :boolean
                                                       :default-function (constantly t)))
                         :reader (lambda () '()))))

(define-test a-boolean-default-function-that-returns-nil-is-malformed
  ;; NIL is no boolean here: :FALSE is, and it must not reach the report
  (is equal '((:malformed "a.b"))
      (assembly-problems (list (decl "a.b" :owner "a" :type :boolean
                                           :default-function (constantly nil)))
                         :reader (lambda () '())))
  (is eq :assembled
      (assembly-problems (list (decl "a.b" :owner "a" :type :boolean
                                           :default-function (constantly :false)))
                         :reader (lambda () '()))))

(define-test computed-default-is-not-judged-when-the-value-was-set
  (is eq :assembled
      (assembly-problems (list (int-decl "a.n" :default-function (constantly 5000)))
                         :reader (reader-of '("KONBINI_A_N" . "5")))))

;;; Step 5: judging the declarations

(define-test inapplicable-variable-set-and-well-formed
  (is equal '((:inapplicable "a.x"))
      (assembly-problems (list (string-decl "a.x" :applicable? (constantly nil)))
                         :reader (reader-of '("KONBINI_A_X" . "v")))))

(define-test inapplicable-variable-set-and-not-parsing
  (let ((problems (assembly-problems (list (int-decl "a.n" :applicable? (constantly nil)))
                                     :reader (reader-of '("KONBINI_A_N" . "not a number")))))
    (true (member '(:inapplicable "a.n") problems :test #'equal))))

(define-test inapplicable-variable-with-a-default-is-still-inapplicable
  (is equal '((:inapplicable "a.n"))
      (assembly-problems (list (int-decl "a.n" :default 3 :applicable? (constantly nil)))
                         :reader (reader-of '("KONBINI_A_N" . "5")))))

(define-test inapplicable-key-unset-is-fine-and-has-no-value-even-with-a-default
  (let ((config (assemble-configuration
                 (list (int-decl "a.n" :default 3 :applicable? (constantly nil)))
                 :reader (lambda () '()))))
    (false (config-applicable? config "a.n"))
    (expect-signal 'inapplicable-config-key (config-value config "a.n"))))

(define-test missing-required
  (is equal '((:missing-required "a.x"))
      (assembly-problems (list (string-decl "a.x")) :reader (lambda () '()))))

(define-test an-inapplicable-required-key-is-not-missing
  (is eq :assembled
      (assembly-problems (list (string-decl "a.x" :applicable? (constantly nil)))
                         :reader (lambda () '()))))

(define-test applicability-follows-the-context
  (let ((declarations (list (string-decl "a.x" :applicable? (lambda (context) context)))))
    (is eq :assembled
        (assembly-problems declarations :reader (reader-of '("KONBINI_A_X" . "v"))
                                        :context-function (constantly t)))
    (is equal '((:inapplicable "a.x"))
        (assembly-problems declarations :reader (reader-of '("KONBINI_A_X" . "v"))
                                        :context-function (constantly nil)))))

;;; Step 5: rules

(defparameter +drain-declarations+
  (list (int-decl "application.drain.budget-seconds" :default 30)
        (int-decl "application.worker.stop-seconds" :default 10)
        (int-decl "other.margin")))

(defun drain-rule ()
  "The rule that the stop time is shorter than the drain budget."
  (make-rule '("application.drain.budget-seconds" "application.worker.stop-seconds")
             (lambda (budget stop) (< stop budget))))

(define-test a-rule-that-holds
  (is eq :assembled
      (assembly-problems (list (first +drain-declarations+) (second +drain-declarations+))
                         :reader (lambda () '()) :rules (list (drain-rule)))))

(define-test a-rule-that-fails-names-every-one-of-its-keys-in-order
  (is equal '((:conflict "application.drain.budget-seconds" "application.worker.stop-seconds"))
      (assembly-problems (list (first +drain-declarations+) (second +drain-declarations+))
                         :reader (reader-of '("KONBINI_APPLICATION_WORKER_STOP_SECONDS" . "40"))
                         :rules (list (drain-rule))))
  ;; the same two keys, the other way round, name in the rule's order
  (is equal '((:conflict "b.k" "a.k"))
      (assembly-problems (list (int-decl "a.k" :default 1) (int-decl "b.k" :default 2))
                         :reader (lambda () '())
                         :rules (list (make-rule '("b.k" "a.k") (constantly nil))))))

(define-test a-failing-rule-names-all-of-three-keys-and-an-added-name
  (is equal '((:conflict "a.x" "a.y" "a.z"))
      (assembly-problems (list (int-decl "a.x" :default 1) (int-decl "a.y" :default 2)
                               (int-decl "a.z" :default 3))
                         :reader (lambda () '())
                         :rules (list (make-rule '("a.x" "a.y" "a.z") (constantly nil)))))
  (is equal '((:conflict "other.margin" "a.x"))
      (assembly-problems (list (int-decl "a.x" :default 1))
                         :reader (lambda () '())
                         :rules (list (make-rule '("a.x") (constantly nil)
                                                 :names '("other.margin" "a.x"))))))

(define-test a-rule-receives-the-values-in-key-order
  (let ((received nil))
    (assemble-configuration
     (list (int-decl "a.x" :default 1) (int-decl "a.y" :default 2) (int-decl "a.z" :default 3))
     :reader (lambda () '())
     :rules (list (make-rule '("a.z" "a.x" "a.y")
                             (lambda (&rest values) (setf received values) t))))
    (is equal '(3 1 2) received)))

(define-test a-rule-sees-booleans-as-keywords-and-secret-references-unresolved
  (let ((received nil))
    (assemble-configuration
     (list (decl "a.b" :owner "a" :type :boolean :default :false)
           (secret-decl "a.t"))
     :reader (reader-of '("KONBINI_A_T" . "env:X"))
     :resolver (constantly "s")
     :rules (list (make-rule '("a.b" "a.t")
                             (lambda (flag reference)
                               (setf received (list flag (type-of reference)))
                               t))))
    (is equal '(:false secret-reference) received)))

(define-test a-rule-is-not-judged-when-a-key-is-unset-without-a-default
  (let ((calls 0))
    (is equal '((:missing-required "a.x"))
        (assembly-problems (list (string-decl "a.x") (int-decl "a.y" :default 1))
                           :reader (lambda () '())
                           :rules (list (make-rule '("a.x" "a.y")
                                                   (lambda (x y) (declare (ignore x y))
                                                     (incf calls) nil)))))
    (is = 0 calls)))

(define-test a-rule-is-not-judged-when-a-key-is-inapplicable
  (let ((calls 0))
    (is eq :assembled
        (assembly-problems (list (int-decl "a.x" :default 1 :applicable? (constantly nil))
                                 (int-decl "a.y" :default 1))
                           :reader (lambda () '())
                           :rules (list (make-rule '("a.x" "a.y")
                                                   (lambda (x y) (declare (ignore x y))
                                                     (incf calls) nil)))))
    (is = 0 calls)))

(define-test a-rule-is-not-judged-when-a-key-is-malformed
  (let ((calls 0))
    (is equal '((:malformed "a.x"))
        (assembly-problems (list (int-decl "a.x" :default 1) (int-decl "a.y" :default 1))
                           :reader (reader-of '("KONBINI_A_X" . "bad"))
                           :rules (list (make-rule '("a.x" "a.y")
                                                   (lambda (x y) (declare (ignore x y))
                                                     (incf calls) nil)))))
    (is = 0 calls)))

(define-test a-rule-is-judged-once-and-two-failing-rules-are-two-conflicts
  (is equal '((:conflict "a.x") (:conflict "a.y"))
      (assembly-problems (list (int-decl "a.x" :default 1) (int-decl "a.y" :default 1))
                         :reader (lambda () '())
                         :rules (list (make-rule '("a.y") (constantly nil))
                                      (make-rule '("a.x") (constantly nil))
                                      (make-rule '("a.x" "a.y") (constantly t))))))

(define-test the-rule-across-owners-names-the-key-behind-the-threshold
  (is equal '((:conflict "alpha.lease" "alpha.deadline" "beta.margin"))
      (assembly-problems
       (list (int-decl "alpha.lease" :default 10) (int-decl "alpha.deadline" :default 20)
             (int-decl "beta.margin" :default 30))
       :reader (lambda () '())
       :rules (list (make-rule '("alpha.lease" "alpha.deadline")
                               (lambda (lease deadline) (> lease deadline))
                               :names '("alpha.lease" "alpha.deadline" "beta.margin"))))))

;;; Problems together

(define-test all-problems-are-reported-together-and-sorted
  (is equal '((:conflict "c.p" "c.q")
              (:duplicate-variable "KONBINI_D_DUP")
              (:inapplicable "e.off")
              (:invalid-reference "f.ref")
              (:malformed "a.bad")
              (:missing-required "b.need")
              (:unknown-variable "KONBINI_UNKNOWN_ONE")
              (:unknown-variable "KONBINI_UNKNOWN_TWO"))
      (assembly-problems
       (list (int-decl "a.bad") (string-decl "b.need") (int-decl "c.p" :default 1)
             (int-decl "c.q" :default 1) (int-decl "d.dup" :default 1)
             (int-decl "e.off" :applicable? (constantly nil))
             (secret-decl "f.ref"))
       :reader (reader-of '("KONBINI_UNKNOWN_TWO" . "1") '("KONBINI_A_BAD" . "x")
                          '("KONBINI_D_DUP" . "1") '("KONBINI_D_DUP" . "2")
                          '("KONBINI_E_OFF" . "1") '("KONBINI_F_REF" . "nope")
                          '("KONBINI_UNKNOWN_ONE" . "1"))
       :resolver (constantly "s")
       :rules (list (make-rule '("c.p" "c.q") (constantly nil))))))

(define-test problems-with-one-class-are-sorted-by-names
  (is equal '((:malformed "a.b") (:malformed "a.c") (:malformed "b.a"))
      (assembly-problems (list (int-decl "b.a") (int-decl "a.c") (int-decl "a.b"))
                         :reader (reader-of '("KONBINI_B_A" . "x") '("KONBINI_A_C" . "x")
                                            '("KONBINI_A_B" . "x")))))

(define-test the-report-does-not-depend-on-the-order-of-the-input
  (let ((declarations (list (int-decl "a.x") (int-decl "a.y") (string-decl "a.z")
                            (int-decl "b.u") (int-decl "b.v")))
        (pairs '(("KONBINI_A_Y" . "q") ("KONBINI_ZZ" . "1") ("KONBINI_YY" . "1")
                 ("KONBINI_B_U" . "x") ("KONBINI_B_V" . "x") ("KONBINI_XX" . "1")
                 ("KONBINI_YY" . "2"))))
    (flet ((run (declarations pairs)
             (handler-case (assemble-configuration declarations :reader (lambda () pairs))
               (invalid-configuration (condition) (princ-to-string condition)))))
      (let ((expected (run declarations pairs)))
        (true (contains? "unknown-variable: KONBINI_XX" expected))
        (is string= expected (run (reverse declarations) (reverse pairs)))
        (is string= expected (run declarations (reverse pairs)))
        (is string= expected (run (reverse declarations) pairs))))))

(define-test the-problems-of-a-conflict-do-not-share-the-rules-names-list
  (let* ((rule (make-rule '("a.x" "a.y") (constantly nil)))
         (problems (handler-case
                       (assemble-configuration
                        (list (int-decl "a.x" :default 1) (int-decl "a.y" :default 1))
                        :reader (lambda () '()) :rules (list rule))
                     (invalid-configuration (condition)
                       (invalid-configuration-problems condition)))))
    (is equal '("a.x" "a.y") (config-problem-names (first problems)))
    (setf (first (config-problem-names (first problems))) "damaged")
    (is equal '("a.x" "a.y") (rule-names rule))
    (is equal '("a.x" "a.y") (rule-keys rule))))

(define-test an-entry-prints-no-value
  (let* ((config (assemble-configuration
                  (list (string-decl "a.key" :sensitivity :sensitive
                                             :default "DISTINCT-ENTRY-VALUE-5"))
                  :reader (lambda () '())))
         (entry (gethash "a.key" (konbini.lib.config::%effective-config-entries config))))
    (true (typep entry 'konbini.lib.config::config-entry))
    (dolist (form (print-forms entry))
      (false (contains? "DISTINCT-ENTRY" form) form))
    (true (contains? "a.key" (prin1-to-string entry)))))

(define-test an-entry-of-the-reader-that-is-not-a-pair-of-strings-is-refused
  (dolist (answer (list '(("KONBINI_A_X" . 42)) '((42 . "x")) '(("KONBINI_A_X" "x")) '(42)
                        '(nil) 42 :distinct '(("KONBINI_A_X" . "x") . 5)))
    (handler-bind ((error (lambda (condition)
                            (false (find-restart 'store-value condition) (format nil "~S" answer))
                            (false (find-restart 'use-value condition) (format nil "~S" answer)))))
      (handler-case (progn (assemble-configuration (list (string-decl "a.x"))
                                                   :reader (lambda () answer))
                           (flunk "no signal"))
        (invalid-reader-entry (condition)
          (true (contains? "pair of strings" (princ-to-string condition)))
          (false (contains? "DISTINCT" (princ-to-string condition))))))))

(define-test identical-problems-are-reported-once
  (is equal '((:conflict "a.x") (:conflict "a.x" "a.y"))
      (assembly-problems (list (int-decl "a.x" :default 1) (int-decl "a.y" :default 1))
                         :reader (lambda () '())
                         :rules (list (make-rule '("a.x" "a.y") (constantly nil))
                                      (make-rule '("a.x") (constantly nil))
                                      (make-rule '("a.y" "a.x") (constantly nil)
                                                 :names '("a.x" "a.y"))
                                      (make-rule '("a.x" "a.y") (constantly nil))))))

(define-test a-proper-prefix-of-names-sorts-first
  (is equal '((:conflict "a.x") (:conflict "a.x" "a.y"))
      (assembly-problems (list (int-decl "a.x" :default 1) (int-decl "a.y" :default 1))
                         :reader (lambda () '())
                         :rules (list (make-rule '("a.x" "a.y") (constantly nil))
                                      (make-rule '("a.x") (constantly nil))))))

(define-test invalid-declaration-set-is-signalled-first
  (handler-case
      (progn (assemble-configuration (list (string-decl "a.x") (string-decl "a.x"))
                                     :reader (lambda () (flunk "the reader was called")))
             (flunk "no signal"))
    (invalid-declaration-set (condition)
      (is equal '((:duplicate-key "a.x")) (invalid-declaration-set-problems condition))))
  (expect-signal 'invalid-declaration-set (assemble-configuration (list (string-decl "a.x"))
                            :reader (lambda () '())
                            :rules (list (make-rule '("a.ghost") #'identity)))))

;;; Step 6: secrets

(define-test a-resolved-secret-becomes-a-handle
  (multiple-value-bind (resolver calls) (counting-resolver "the-secret")
    (let ((config (assemble-configuration
                   (list (secret-decl "a.token"))
                   :reader (reader-of '("KONBINI_A_TOKEN" . "env:API_KEY"))
                   :resolver resolver)))
      (is string= "the-secret" (reveal-secret (config-value config "a.token")))
      (let ((references (funcall calls)))
        (is = 1 (length references))
        (is eq :env (secret-reference-scheme (first references)))
        (is string= "API_KEY" (secret-reference-payload (first references)))))))

(define-test the-resolver-is-not-called-when-an-earlier-step-found-a-problem
  (dolist (trouble '(("KONBINI_UNKNOWN" . "1") ("KONBINI_A_N" . "bad")))
    (multiple-value-bind (resolver calls) (counting-resolver "s")
      (assembly-problems (list (secret-decl "a.token") (int-decl "a.n" :default 1))
                         :reader (reader-of '("KONBINI_A_TOKEN" . "env:X") trouble)
                         :resolver resolver)
      (is equal '() (funcall calls))))
  ;; a missing required key, a conflict, an inapplicable key, a duplicate
  (dolist (case (list (list (list (string-decl "a.need")) '() '())
                      (list (list (int-decl "a.p" :default 1))
                            '() (list (make-rule '("a.p") (constantly nil))))
                      (list (list (int-decl "a.q" :applicable? (constantly nil)))
                            '(("KONBINI_A_Q" . "1")) '())
                      (list (list (int-decl "a.r" :default 1))
                            '(("KONBINI_A_R" . "1") ("KONBINI_A_R" . "2")) '())))
    (destructuring-bind (extra pairs rules) case
      (multiple-value-bind (resolver calls) (counting-resolver "s")
        (let ((problems (assembly-problems
                         (cons (secret-decl "a.token") extra)
                         :reader (lambda () (append '(("KONBINI_A_TOKEN" . "env:X")) pairs))
                         :resolver resolver :rules rules)))
          (true (listp problems))
          (is equal '() (funcall calls)))))))

(define-test the-resolver-is-not-called-for-an-inapplicable-secret
  (multiple-value-bind (resolver calls) (counting-resolver "s")
    (let ((config (assemble-configuration
                   (list (secret-decl "a.token" :applicable? (constantly nil)))
                   :reader (lambda () '())
                   :resolver resolver)))
      (is equal '() (funcall calls))
      (false (config-applicable? config "a.token")))
    (is equal '((:inapplicable "a.token"))
        (assembly-problems (list (secret-decl "a.token" :applicable? (constantly nil)))
                           :reader (reader-of '("KONBINI_A_TOKEN" . "env:X"))
                           :resolver resolver))
    (is equal '() (funcall calls))))

(define-test an-unresolvable-secret
  (dolist (answer (list nil "" " padded" "padded " (format nil "x~%") (format nil "~Cx" #\Tab)
                        " "))
    (is equal '((:unresolvable-secret "a.token"))
        (assembly-problems (list (secret-decl "a.token"))
                           :reader (reader-of '("KONBINI_A_TOKEN" . "env:X"))
                           :resolver (constantly answer))
        (format nil "~S" answer)))
  (is eq :assembled
      (assembly-problems (list (secret-decl "a.token"))
                         :reader (reader-of '("KONBINI_A_TOKEN" . "env:X"))
                         :resolver (constantly "in side"))))

(define-test a-secret-padded-with-a-unicode-space-is-unresolvable
  (dolist (code '(#xA0 #x85 #x1680 #x2003 #x2028 #x202F #x3000))
    (dolist (answer (list (format nil "~Cx" (code-char code)) (format nil "x~C" (code-char code))))
      (is equal '((:unresolvable-secret "a.token"))
          (assembly-problems (list (secret-decl "a.token"))
                             :reader (reader-of '("KONBINI_A_TOKEN" . "env:X"))
                             :resolver (constantly answer))
          (format nil "~X ~S" code answer)))))

(define-test a-resolver-must-return-a-string
  (dolist (answer (list 42 :secret '("secret") #\x))
    (is equal '((:unresolvable-secret "a.token"))
        (assembly-problems (list (secret-decl "a.token"))
                           :reader (reader-of '("KONBINI_A_TOKEN" . "env:X"))
                           :resolver (constantly answer))
        (format nil "~S" answer))))

(define-test every-unresolvable-secret-is-reported-and-resolution-goes-in-key-order
  (let ((order '()))
    (is equal '((:unresolvable-secret "a.one") (:unresolvable-secret "a.two"))
        (assembly-problems
         (list (secret-decl "a.two") (secret-decl "a.one") (secret-decl "a.fine"))
         :reader (reader-of '("KONBINI_A_ONE" . "env:ONE") '("KONBINI_A_TWO" . "env:TWO")
                            '("KONBINI_A_FINE" . "env:FINE"))
         :resolver (lambda (reference)
                     (push (secret-reference-payload reference) order)
                     (if (string= "FINE" (secret-reference-payload reference)) "ok" nil))))
    (is equal '("FINE" "ONE" "TWO") (sort (copy-list order) #'string<))
    (is equal '("ONE" "TWO") (remove "FINE" (reverse order) :test #'string=))))

;;; Reading the configuration

(define-test config-value-of-unknown-and-inapplicable-keys
  (let ((config (assemble-configuration
                 (list (int-decl "a.on" :default 1)
                       (int-decl "a.off" :default 2 :applicable? (constantly nil)))
                 :reader (lambda () '()))))
    (is = 1 (config-value config "a.on"))
    (handler-case (progn (config-value config "a.nope") (flunk "no signal"))
      (unknown-config-key (condition)
        (is string= "a.nope" (unknown-config-key-key condition))))
    (handler-case (progn (config-value config "a.off") (flunk "no signal"))
      (inapplicable-config-key (condition)
        (is string= "a.off" (inapplicable-config-key-key condition))))
    (expect-signal 'unknown-config-key (config-applicable? config "a.nope"))
    (false (config-applicable? config "a.off"))
    (true (config-applicable? config "a.on"))))

(define-test booleans-are-keywords-in-the-configuration
  (let ((config (assemble-configuration
                 (list (decl "a.f" :owner "a" :type :boolean :default :false)
                       (decl "a.t" :owner "a" :type :boolean :default :false))
                 :reader (reader-of '("KONBINI_A_T" . "true")))))
    (is eq :false (config-value config "a.f"))
    (is eq :true (config-value config "a.t"))))

(define-test config-true-reads-a-boolean-key-as-a-boolean
  (let ((config (assemble-configuration
                 (list (decl "a.f" :owner "a" :type :boolean :default :false)
                       (decl "a.t" :owner "a" :type :boolean :default :false)
                       (decl "a.off" :owner "a" :type :boolean :default :true
                                                 :applicable? (constantly nil))
                       (int-decl "a.n" :default 1)
                       (int-decl "a.n-off" :default 1 :applicable? (constantly nil)))
                 :reader (reader-of '("KONBINI_A_T" . "true")))))
    (is eq t (config-true? config "a.t"))
    (is eq nil (config-true? config "a.f"))
    (expect-signal 'unknown-config-key (config-true? config "a.nope"))
    (expect-signal 'inapplicable-config-key (config-true? config "a.off"))
    (dolist (key '("a.n" "a.n-off"))
      (handler-case (progn (config-true? config key) (flunk "no signal"))
        (config-key-not-boolean (condition)
          (is string= key (config-key-not-boolean-key condition))
          (true (contains? key (princ-to-string condition))))))))

(define-test config-slice-is-the-applicable-keys-of-one-owner-sorted
  (let ((config (assemble-configuration
                 (list (int-decl "a.zeta" :default 3) (int-decl "a.alpha" :default 1)
                       (int-decl "a.off" :default 9 :applicable? (constantly nil))
                       (int-decl "a.mid" :default 2)
                       (int-decl "b.other" :default 4))
                 :reader (lambda () '()))))
    (is equal '(("a.alpha" . 1) ("a.mid" . 2) ("a.zeta" . 3)) (config-slice config "a"))
    (is equal '(("b.other" . 4)) (config-slice config "b"))
    (is equal '() (config-slice config "nobody"))
    (is equal '() (config-slice config "a.alpha"))))

(define-test config-slice-is-a-fresh-list-each-call
  (let* ((config (assemble-configuration
                  (list (int-decl "a.x" :default 1) (int-decl "a.y" :default 2))
                  :reader (lambda () '())))
         (first-slice (config-slice config "a")))
    (setf (car first-slice) :damaged (cdr first-slice) nil)
    (is equal '(("a.x" . 1) ("a.y" . 2)) (config-slice config "a"))
    (false (eq (config-slice config "a") (config-slice config "a")))
    (false (eq (first (config-slice config "a")) (first (config-slice config "a"))))))

(defun string-config (&rest pairs)
  "A configuration of four string-valued keys, read from PAIRS. Its
declarations are a.text, a.path, a.addr and a.fixed, which has a default."
  (assemble-configuration
   (list (string-decl "a.text")
         (decl "a.path" :owner "a" :type :absolute-pathname)
         (decl "a.addr" :owner "a" :type :ip-address)
         (string-decl "a.fixed" :default "fixed"))
   :reader (lambda () (append pairs '(("PATH" . "/bin"))))))

(define-test the-configuration-never-shares-the-readers-strings
  (let* ((text (copy-seq "some text"))
         (path (copy-seq "/some/path"))
         (addr (copy-seq "10.1.2.3"))
         (config (string-config (cons "KONBINI_A_TEXT" text) (cons "KONBINI_A_PATH" path)
                                (cons "KONBINI_A_ADDR" addr))))
    (dolist (string (list text path addr))
      (setf (char string 0) #\Z))
    (is string= "some text" (config-value config "a.text"))
    (is string= "/some/path" (config-value config "a.path"))
    (is string= "10.1.2.3" (config-value config "a.addr"))))

(define-test config-value-and-config-slice-give-out-fresh-strings
  (let ((config (string-config '("KONBINI_A_TEXT" . "some text") '("KONBINI_A_PATH" . "/p")
                               '("KONBINI_A_ADDR" . "::1"))))
    (dolist (key '("a.text" "a.path" "a.addr" "a.fixed"))
      (let ((value (config-value config key)))
        (setf (char value 0) #\Z)
        (false (eq value (config-value config key)) key)
        (false (char= #\Z (char (config-value config key) 0)) key)))
    (let ((slice (config-slice config "a")))
      (dolist (pair slice)
        (setf (char (cdr pair) 0) #\Z))
      (is equal '(("a.addr" . "::1") ("a.fixed" . "fixed") ("a.path" . "/p")
                  ("a.text" . "some text"))
          (config-slice config "a")))))

(define-test the-lookup-and-the-rule-arguments-are-fresh-strings
  (let ((config (assemble-configuration
                 (list (string-decl "a.x" :default "abc") (string-decl "a.y" :default "abc"))
                 :reader (lambda () '())
                 :rules (list (make-rule '("a.x" "a.y")
                                         (lambda (x y)
                                           (setf (char x 0) #\Z (char y 0) #\Z)
                                           t)))
                 :context-function (lambda (lookup)
                                     (setf (char (funcall lookup "a.x") 0) #\Z)
                                     nil))))
    (is string= "abc" (config-value config "a.x"))
    (is string= "abc" (config-value config "a.y"))))

(define-test config-slice-holds-the-handle-of-a-secret
  (let* ((config (assemble-configuration (list (secret-decl "a.token"))
                                         :reader (reader-of '("KONBINI_A_TOKEN" . "env:X"))
                                         :resolver (constantly "tkn")))
         (slice (config-slice config "a")))
    (is string= "a.token" (car (first slice)))
    (is string= "tkn" (reveal-secret (cdr (first slice))))))

;;; ADR 0009, acceptance criterion 6: a compiled-in, disabled service

(defun alpha-declarations ()
  "Service alpha: its path applies whenever it is compiled in; its pool size
only when it is enabled. The context is the plist (:ALPHA-ENABLED? BOOLEAN)."
  (list (decl "alpha.database.path" :owner "alpha" :type :absolute-pathname)
        (decl "alpha.database.pool-size" :owner "alpha" :type '(:integer 1 64)
                                                     :default 4
                                                     :applicable? (lambda (context)
                                                                    (getf context
                                                                          :alpha-enabled?)))
        (decl "application.service.alpha.enabled" :owner "application"
                                                              :type :boolean :default :false)))

(defun alpha-context (lookup)
  "The context of the alpha fixture."
  (list :alpha-enabled? (eq :true (funcall lookup "application.service.alpha.enabled"))))

(define-test disabled-service-requires-its-path
  (is equal '((:missing-required "alpha.database.path"))
      (assembly-problems (alpha-declarations) :reader (lambda () '())
                                              :context-function #'alpha-context)))

(define-test disabled-service-rejects-its-other-keys
  (is equal '((:inapplicable "alpha.database.pool-size"))
      (assembly-problems (alpha-declarations)
                         :reader (reader-of '("KONBINI_ALPHA_DATABASE_PATH" . "/var/alpha.db")
                                            '("KONBINI_ALPHA_DATABASE_POOL_SIZE" . "8"))
                         :context-function #'alpha-context)))

(define-test disabled-service-accepts-the-path-alone-and-does-not-need-the-file
  (let ((config (assemble-configuration
                 (alpha-declarations)
                 :reader (reader-of '("KONBINI_ALPHA_DATABASE_PATH" . "/no/such/dir/alpha.db"))
                 :context-function #'alpha-context)))
    (is string= "/no/such/dir/alpha.db" (config-value config "alpha.database.path"))
    (false (config-applicable? config "alpha.database.pool-size"))
    (is equal '(("alpha.database.path" . "/no/such/dir/alpha.db"))
        (config-slice config "alpha"))))

(define-test enabled-service-takes-its-pool-size
  (let ((config (assemble-configuration
                 (alpha-declarations)
                 :reader (reader-of '("KONBINI_ALPHA_DATABASE_PATH" . "/var/alpha.db")
                                    '("KONBINI_APPLICATION_SERVICE_ALPHA_ENABLED" . "true")
                                    '("KONBINI_ALPHA_DATABASE_POOL_SIZE" . "8"))
                 :context-function #'alpha-context)))
    (is = 8 (config-value config "alpha.database.pool-size"))
    (is equal '(:alpha-enabled? t) (config-context config))))

;;; Nothing supplied appears in a report or a print form

(defun leak-declarations ()
  "A declaration of each type, a sensitive one and two secret references."
  (list (string-decl "app.name")
        (decl "app.port" :owner "app" :type '(:integer 1 65535) :default 5000)
        (decl "app.flag" :owner "app" :type :boolean :default :false)
        (decl "app.addr" :owner "app" :type :ip-address :default "127.0.0.1")
        (decl "app.root" :owner "app" :type :absolute-pathname :default "/srv")
        (decl "app.session-key" :owner "app" :type :string :sensitivity :sensitive)
        (secret-decl "app.token")
        (secret-decl "app.other")))

;;; The generated environment is clean (every required key set well formed,
;;; every other key unset or well formed, the resolver answering) in half the
;;; cases, and arbitrary, with an unknown variable in half of those, in the
;;; other half.

(defun leak-case (token mode-name mode-port mode-flag mode-addr mode-root mode-key mode-token
                  mode-answer unknown?)
  "The reader, the resolver, the supplied value tokens, the resolved secret
tokens and the sensitive value of one generated case. A mode of 0 leaves the
variable unset, 1 sets it well formed and 2 sets a distinctive malformed
text. UNKNOWN? 1 adds a variable no declaration binds."
  (let* ((tag (format nil "VALTOK~D" token))
         (secret (format nil "SECRETTOK~D" token))
         (supplied '())
         (pairs '()))
    (flet ((supply (name mode good bad)
             (case mode
               (1 (when good (push (cons name good) pairs)
                        (when (search "VALTOK" good) (push good supplied))))
               (2 (push (cons name bad) pairs) (push bad supplied)))))
      (supply "KONBINI_APP_NAME" mode-name (format nil "~AA" tag) (format nil "~AB" tag))
      (supply "KONBINI_APP_PORT" mode-port "8080" (format nil "~AC" tag))
      (supply "KONBINI_APP_FLAG" mode-flag "true" (format nil "~AD" tag))
      (supply "KONBINI_APP_ADDR" mode-addr "10.0.0.1" (format nil "~AE" tag))
      (supply "KONBINI_APP_ROOT" mode-root "/data" (format nil "~AF" tag))
      (supply "KONBINI_APP_SESSION_KEY" mode-key (format nil "~AG" tag) (format nil "~AH~%" tag))
      (supply "KONBINI_APP_TOKEN" mode-token "env:TOKEN_VAR" (format nil "~AI" tag))
      (supply "KONBINI_APP_OTHER" 1 "file:/run/secrets/other" nil)
      (when (eql 1 unknown?)
        (push (cons (format nil "KONBINI_UNKNOWN_~D" token) (format nil "~AJ" tag)) pairs)
        (push (format nil "~AJ" tag) supplied)))
    (values (lambda () pairs)
            (lambda (reference)
              (if (string= "TOKEN_VAR" (secret-reference-payload reference))
                  (case mode-answer (0 secret) (1 nil) (t (format nil " ~A" secret)))
                  (format nil "~A-other" secret)))
            supplied
            (list secret (format nil "~A-other" secret))
            (format nil "~AG" tag))))

(defun all-problem-text (problems condition)
  "Every printed form of PROBLEMS and CONDITION."
  (list (princ-to-string condition) (prin1-to-string condition)
        (format nil "~S" problems) (format nil "~A" problems)
        (format nil "~{~S~}" (mapcar #'config-problem-names problems))))

(defun leak-normalized-case (case)
  "CASE, a generated tuple, with the arguments of LEAK-CASE: a clean one when
its second element is 1."
  (destructuring-bind (token clean? name port flag addr root key token-mode answer unknown?) case
    (if (eql 1 clean?)
        (list token 1 (min 1 port) (min 1 flag) (min 1 addr) (min 1 root) 1 1 0 0)
        (list token name port flag addr root key token-mode answer unknown?))))

(defun leak-outcome (case)
  "Run one generated CASE. Return :ASSEMBLED or :REFUSED when no supplied
value, resolved secret or sensitive value is shown where it must not be, and
the list (:LEAK WHERE) when one is."
  (multiple-value-bind (reader resolver supplied secrets sensitive)
      (apply #'leak-case (leak-normalized-case case))
    (flet ((shown? (needles texts)
             (some (lambda (needle) (some (lambda (text) (contains? needle text)) texts))
                   needles)))
      (handler-case
          (let* ((config (assemble-configuration (leak-declarations)
                                                 :reader reader :resolver resolver))
                 (rows (effective-config-report config))
                 (config-forms (list (prin1-to-string config) (princ-to-string config)
                                     (with-output-to-string (s) (describe config s))))
                 (report-forms (append (mapcar (lambda (row) (format nil "~S" row)) rows)
                                       (mapcar #'report-row-value rows)))
                 (handle-forms (append (print-forms (config-value config "app.token"))
                                       (print-forms (config-value config "app.other"))))
                 (slice-forms (mapcar (lambda (pair) (prin1-to-string pair))
                                      (config-slice config "app"))))
            (cond ((shown? (append supplied secrets (list sensitive)) config-forms)
                   (list :leak :config))
                  ((shown? (cons sensitive secrets) report-forms) (list :leak :report))
                  ((shown? secrets handle-forms) (list :leak :handle))
                  ((shown? secrets slice-forms) (list :leak :slice))
                  ((not (string= (second secrets)
                                 (reveal-secret (config-value config "app.other"))))
                   (list :leak :reveal))
                  (t :assembled)))
        (invalid-configuration (condition)
          (let ((problems (invalid-configuration-problems condition)))
            (if (and problems
                     (notany (lambda (text)
                               (or (shown? supplied (list text)) (shown? secrets (list text))))
                             (all-problem-text problems condition)))
                :refused
                (list :leak :problems))))))))

(define-test no-supplied-value-reaches-a-problem-or-a-report
  (let ((assembled 0)
        (refused 0))
    (true (check-property
           "no supplied value or resolved secret is in a problem, a report or a print form"
           (apply #'gen-tuple (gen-integer 0 999999) (gen-integer 0 1)
                  (append (make-list 7 :initial-element (gen-integer 0 2))
                          (list (gen-integer 0 2) (gen-integer 0 1))))
           (lambda (case)
             (let ((outcome (leak-outcome case)))
               (case outcome
                 (:assembled (incf assembled))
                 (:refused (incf refused)))
               (member outcome '(:assembled :refused))))))
    ;; the property would be vacuous if one branch never ran
    (true (<= 20 assembled))
    (true (<= 20 refused))))

(define-test the-print-form-of-a-configuration-shows-no-key-and-no-value
  (let ((config (assemble-configuration
                 (list (string-decl "secretive.key" :default "distinct-value-123"))
                 :reader (lambda () '()))))
    (dolist (form (print-forms config))
      (false (contains? "secretive" form) form)
      (false (contains? "distinct-value-123" form) form)
      (false (contains? "KEY" (string-upcase (remove #\# (remove #\< (remove #\> form)))))
             form))
    (is string= "#<EFFECTIVE-CONFIG>" (prin1-to-string config))))

;;; The size limit of a secret reference (WP4). Helpers LIM-.

(defun lim-declaration (key &rest options)
  (apply #'make-declaration key :owner "lim" :type :secret-reference
                                :applicable? (constantly t)
                                options))

(defun lim-seen (declarations)
  "The limits the resolver is asked to read within, in order of key."
  (let ((seen '()))
    (assemble-configuration
     declarations
     :reader (lambda ()
               (mapcar (lambda (declaration)
                         (cons (declaration-environment-name declaration) "env:X"))
                       declarations))
     :resolver (lambda (reference)
                 (push (secret-reference-max-octets reference) seen)
                 "s"))
    (nreverse seen)))

(define-test a-secret-declaration-carries-a-limit-of-4096-unless-it-states-another
  (is = 4096 (declaration-max-octets (lim-declaration "lim.a")))
  (is = 16777216 (declaration-max-octets (lim-declaration "lim.b" :max-octets 16777216)))
  (is equal '(4096 16777216)
      (lim-seen (list (lim-declaration "lim.a")
                      (lim-declaration "lim.b" :max-octets 16777216)))))

(define-test a-limit-is-refused-off-a-secret-reference-and-below-one
  (fail (make-declaration "lim.c" :owner "lim" :type :string :max-octets 10
                                  :applicable? (constantly t))
      invalid-declaration)
  (fail (lim-declaration "lim.d" :max-octets 0) invalid-declaration))

(define-test a-secret-over-its-limit-names-the-key-and-the-limit-and-no-content
  (handler-case
      (progn (assemble-configuration
              (list (lim-declaration "lim.a"))
              :reader (constantly '(("KONBINI_LIM_A" . "env:X")))
              :resolver (lambda (reference)
                          (error 'secret-over-limit
                                 :limit (secret-reference-max-octets reference))))
             (true nil "assembled"))
    (invalid-configuration (condition)
      (let ((problem (first (invalid-configuration-problems condition))))
        (is eq :secret-too-large (config-problem-class problem))
        (is equal '("lim.a") (config-problem-names problem))
        (is eql 4096 (config-problem-limit problem))
        (true (search "lim.a (limit 4096 octets)" (princ-to-string condition)))))))

(define-test a-secret-its-declaration-does-not-accept-is-invalid
  (flet ((problems (secret)
           (handler-case
               (progn (assemble-configuration
                       (list (lim-declaration "lim.a" :secret-validator
                                              (lambda (text) (string= text "good"))))
                       :reader (constantly '(("KONBINI_LIM_A" . "env:X")))
                       :resolver (constantly secret))
                      :assembled)
             (invalid-configuration (condition)
               (mapcar (lambda (problem)
                         (cons (config-problem-class problem) (config-problem-names problem)))
                       (invalid-configuration-problems condition))))))
    (is eq :assembled (problems "good"))
    (is equal '((:invalid-secret "lim.a")) (problems "bad"))))

(define-test an-optional-key-that-is-not-set-has-no-value-and-is-not-resolved
  (let ((config (assemble-configuration
                 (list (lim-declaration "lim.a" :optional? t))
                 :reader (constantly '())
                 :resolver (lambda (reference)
                             (declare (ignore reference))
                             (error "resolved")))))
    (true (config-applicable? config "lim.a"))
    (is eq nil (config-value config "lim.a"))
    (is equal '(("lim.a" :none ""))
        (mapcar (lambda (row)
                  (list (report-row-key row) (report-row-origin row) (report-row-value row)))
                (effective-config-report config)))
    (is eq :optional (declaration-default-kind (lim-declaration "lim.a" :optional? t)))
    (false (declaration-required? (lim-declaration "lim.a" :optional? t)))))

(define-test an-optional-key-takes-no-default
  (fail (make-declaration "lim.e" :owner "lim" :type :string :default "x" :optional? t
                                  :applicable? (constantly t))
      invalid-declaration)
  (fail (make-declaration "lim.f" :owner "lim" :type :string :optional? t
                                  :default-function (constantly "x")
                                  :applicable? (constantly t))
      invalid-declaration))

(define-test a-secret-validator-is-refused-off-a-secret-reference
  (fail (make-declaration "lim.g" :owner "lim" :type :string
                                  :secret-validator (constantly t)
                                  :applicable? (constantly t))
      invalid-declaration))

(define-test a-reference-of-no-declaration-is-resolved-by-the-same-rules
  (let ((reference (parse-secret-reference "env:X")))
    (flet ((resolved (answer)
             (multiple-value-bind (handle fault)
                 (resolve-secret-reference
                  reference (lambda (given)
                              (is eq reference given)
                              (if (functionp answer) (funcall answer) answer)))
               (if handle (list (reveal-secret handle) fault) fault))))
      (is equal '("the secret" nil) (resolved "the secret"))
      (dolist (bad (list nil "" " x" "x " (format nil "x~C" #\Return) 7
                         (lambda () (error "no"))))
        (is eq :unresolvable-secret (resolved bad) "~S" bad))
      (is eq :secret-too-large
          (resolved (lambda () (error 'secret-over-limit :limit 4096))))))
  (fail (resolve-secret-reference "env:X" #'identity) type-error)
  (fail (resolve-secret-reference (parse-secret-reference "env:X") nil) type-error))

;;; A secret whose end white space is its content

(define-test a-secret-whose-white-space-is-kept-is-handed-over-unchanged
  (dolist (answer (list " padded" "padded " (format nil "a~C~%~C" #\Return #\Return)
                        (format nil "x~%") (format nil "~Cx" (code-char #xA0)) " "))
    (let ((config (assemble-configuration
                   (list (secret-decl "a.token" :whitespace-kept? t))
                   :reader (reader-of '("KONBINI_A_TOKEN" . "env:X"))
                   :resolver (constantly answer))))
      (is string= answer (reveal-secret (config-value config "a.token")))))
  ;; no value and an empty one are still none
  (dolist (answer (list nil "" 42))
    (is equal '((:unresolvable-secret "a.token"))
        (assembly-problems (list (secret-decl "a.token" :whitespace-kept? t))
                           :reader (reader-of '("KONBINI_A_TOKEN" . "env:X"))
                           :resolver (constantly answer))
        (format nil "~S" answer))))

(define-test keeping-white-space-is-of-the-one-key-that-asks-for-it
  (is equal '((:unresolvable-secret "a.other") (:unresolvable-secret "a.plain"))
      (assembly-problems (list (secret-decl "a.kept" :whitespace-kept? t)
                               (secret-decl "a.other" :whitespace-kept? nil)
                               (secret-decl "a.plain"))
                         :reader (reader-of '("KONBINI_A_KEPT" . "env:A")
                                            '("KONBINI_A_OTHER" . "env:B")
                                            '("KONBINI_A_PLAIN" . "env:C"))
                         :resolver (constantly "padded "))))

(define-test keeping-white-space-is-refused-off-a-secret-reference
  (is eq :whitespace-kept-on-non-reference
      (handler-case (progn (string-decl "a.name" :whitespace-kept? t) nil)
        (invalid-declaration (condition) (invalid-declaration-reason condition)))))
