(in-package #:konbini.lib.test-support.tests)

;;; NLET-PROBLEMS: the self-calls of a SERAPEUM:NLET that are not in tail
;;; position. NLET compiles every self-call to a jump, so such a call does
;;; not return: what was to happen after it is abandoned. The forms under
;;; test are written inside strings, so `make lint` passes on this file.
;;;
;;; Most tests pair a form that must pass with one that must not, so that a
;;; rule that finds nothing fails them.

(defun nlet-problem-lines (&rest lines)
  "The lines NLET-PROBLEMS reports for the source text of LINES."
  (mapcar #'nlet-finding-line (nlet-problems (apply #'lines-text lines))))

(defun tail? (body)
  "True when the rule finds nothing in the loop REC whose body is BODY."
  (endp (nlet-problem-lines (format nil "(nlet rec ((n 3)) ~A)" body))))

(defun found? (body)
  "True when the rule finds one problem in the loop REC whose body is BODY."
  (= 1 (length (nlet-problem-lines (format nil "(nlet rec ((n 3)) ~A)" body)))))

(define-test nlet-lint-finds-the-self-call-that-nlet-abandons
  (is equal '(3)
      (nlet-problem-lines "(nlet rec ((n 3))"
                          "  (if (zerop n) 0"
                          "      (1+ (rec (1- n)))))"))
  (let ((finding (first (nlet-problems "(nlet rec () (1+ (rec)))"))))
    (true finding)
    (when finding
      (is string= "REC" (nlet-finding-name finding))
      (is eq :call (nlet-finding-kind finding)))))

(define-test serapeum-nlet-still-abandons-a-non-tail-self-call
  ;; The fact the rule exists for. The recursion would give 3.
  (is = 0 (funcall (compile nil '(lambda ()
                                  (serapeum:nlet rec ((n 3))
                                    (if (zerop n) 0 (1+ (rec (1- n))))))))))

(define-test nlet-lint-recognises-the-operator-with-any-prefix-and-case
  (dolist (operator '("nlet" "serapeum:nlet" "serapeum::nlet" "SERAPEUM:NLET" "no-such:nlet"))
    (is equal '(1) (nlet-problem-lines (format nil "(~A rec () (list (rec)))" operator))
        "~A" operator)
    (is equal '() (nlet-problem-lines (format nil "(~A rec () (rec))" operator))
        "~A" operator))
  ;; Other names are not NLET.
  (is equal '() (nlet-problem-lines "(my-nlet rec () (list (rec)))"))
  (is equal '(1) (nlet-problem-lines "(defun f () (nlet rec () (list (rec))))")))

(define-test nlet-lint-allows-the-last-form-of-a-body
  (true (tail? "(rec 1)"))
  (true (tail? "(work!) (rec 1)"))
  (true (found? "(rec 1) (work!)"))
  (true (tail? "(progn (work!) (rec 1))"))
  (true (found? "(progn (rec 1) (work!))"))
  (true (tail? "(locally (declare (optimize speed)) (rec 1))"))
  (true (found? "(locally (rec 1) (work!))"))
  (true (tail? "(macrolet ((m () 1)) (rec (m)))"))
  (true (found? "(macrolet ((m () 1)) (rec 1) (m))"))
  (true (tail? "(symbol-macrolet ((m 1)) (rec m))"))
  (true (found? "(symbol-macrolet ((m 1)) (rec m) m)")))

(define-test nlet-lint-allows-the-body-of-a-binding-form
  (dolist (head '("let ((x 1))" "let* ((x 1) (y x))" "multiple-value-bind (x y) (f)"
                  "destructuring-bind (x . y) (f)" "flet ((g () 1))" "labels ((g () 1))"))
    (true (tail? (format nil "(~A (work!) (rec x))" head)) "~A" head)
    (true (found? (format nil "(~A (rec x) (work!))" head)) "~A" head))
  (true (found? "(let ((x (rec 1))) x)"))
  (true (found? "(let* (y (x (rec 1))) x)"))
  (true (found? "(multiple-value-bind (x) (rec 1) x)"))
  (true (found? "(destructuring-bind (x) (rec 1) x)")))

;;; Inside a loop, its name may stand only as the operator of a call that the
;;; rule judges, or as the name of a local function or macro that shadows it.

(defun kinds (body)
  "The kinds of the findings in the loop REC whose body is BODY, each once."
  (remove-duplicates
   (mapcar #'nlet-finding-kind
           (nlet-problems (format nil "(nlet rec ((n 3)) ~A)" body)))))

(define-test nlet-lint-refuses-a-variable-with-the-loop-s-name
  (dolist (body '("(let ((rec n)) n)"
                  "(let* (rec) n)"
                  "(multiple-value-bind (rec x) (f) x)"
                  "(destructuring-bind (rec x) (f) x)"
                  "(destructuring-bind (x &optional rec) (f) x)"
                  "(destructuring-bind (x &key (y 1 rec)) (f) y)"
                  "(destructuring-bind (x . rec) (f) x)"
                  "(flet ((g (rec) 1)) (g 1))"
                  "(funcall (lambda (rec) 1) 1)"
                  "(handler-case (work!) (error (rec) 1))"
                  "(dolist (rec (f)) (work!))"
                  "(dotimes (rec 3) (work!))"
                  "(alexandria:if-let (rec (f)) 1 2)"
                  "(serapeum:and-let* ((rec (f))) 1)"))
    (is equal '(:binding) (kinds body) "~A" body))
  (is equal '(:binding)
      (mapcar #'nlet-finding-kind (nlet-problems "(nlet rec ((rec 1)) 2)"))))

(define-test nlet-lint-refuses-the-loop-s-name-anywhere-else
  (dolist (body '("(~> n 1- rec 1+)"
                  "(~>> (1- n) rec (+ 1))"
                  "rec"
                  "(list 'rec 1)"
                  "'(rec 1)"
                  "`(list (rec 1))"
                  "`(list rec)"
                  "(case n (rec 1) (t 2))"
                  "(case n ((a rec) 1))"
                  "(the (member rec) n)"
                  "(typecase n (rec 1))"
                  "(match n ((list rec) 1))"
                  "(locally (declare (type rec n)) n)"))
    (is equal '(:mention) (kinds body) "~A" body))
  ;; The loop's own block is another namespace.
  (true (tail? "(when (a) (return-from rec n)) (rec n)")))

(define-test nlet-lint-finds-a-self-call-in-a-match-pattern
  (dolist (body '("(match n ((guard x (rec (1- x))) 1))"
                  "(ematch n ((guard x (rec (1- x))) 1))"
                  "(match n ((satisfies rec) 1))"
                  "(match n ((access #'rec x) x))"
                  "(match* (n) (((guard x (rec x))) 1))"))
    (is equal '(:mention) (kinds body) "~A" body)))

(define-test nlet-lint-walks-the-default-forms-of-a-lambda-list
  (dolist (body '("(destructuring-bind (a &optional (b (rec 1))) (f) b)"
                  "(destructuring-bind (a &key (b (rec 1))) (f) b)"
                  "(destructuring-bind (a &aux (b (rec 1))) (f) b)"
                  "(destructuring-bind ((a &optional (b (rec 1)))) (f) b)"
                  "(destructuring-bind (&optional ((b) (rec 1))) (f) b)"
                  "(destructuring-bind (&key ((:k b) (rec 1))) (f) b)"
                  "(flet ((g (&optional (x (rec 1))) x)) (g))"
                  "(funcall (lambda (&key (x (rec 1))) x))"))
    (is equal '(:call) (kinds body) "~A" body)))

(define-test nlet-lint-walks-the-code-inside-forms-it-must-not-skip
  (dolist (body '("(macrolet ((m () (rec 1))) 2)"
                  "(handler-bind ((error (rec 1))) 2)"
                  "(dolist (x xs (rec 1)) (work! x))"
                  "(dotimes (i 3 (rec 1)) (work! i))"
                  "(cond (t (rec 1) 2))"
                  "(case n (otherwise (rec 1) 2))"
                  "(ematch n (_ (rec 1) 2))"
                  "(progv names values (rec 1))"
                  "(sb-thread:with-mutex (lock) (rec 1))"
                  "(eval-when (:execute) (rec 1))"
                  "(nlet 5 () (rec 1))"))
    (is equal '(:call) (kinds body) "~A" body)))

(define-test nlet-lint-finds-what-a-local-macro-may-write
  (dolist (body '("(macrolet ((again () `(rec (1- n)))) (1+ (again)))"
                  "(macrolet ((again () '(rec (1- n)))) (1+ (again)))"
                  "(macrolet ((again () (list 'rec '(1- n)))) (1+ (again)))"))
    (is equal '(:mention) (kinds body) "~A" body)))

(define-test nlet-lint-does-not-know-an-operator-that-is-redefined-locally
  (dolist (body '("(flet ((match (a b) (list a b))) (match n (1+ (rec 1))))"
                  "(flet ((match (a b) (list a b))) (match n (rec 1)))"
                  "(labels ((if (a b) (list a b))) (if n (rec 1)))"
                  "(macrolet ((when (a b) `(list ,a ,b))) (when n (rec 1)))"))
    (is equal '(:call) (kinds body) "~A" body))
  ;; Outside the definition's scope the operator is itself again.
  (true (tail? "(flet ((match (a) a)) (match n)) (match n (x (rec 1)))"))
  (true (tail? "(flet ((g () 1)) (match n (x (rec 1))))")))

(define-test nlet-lint-follows-the-binding-forms-of-the-libraries
  (dolist (head '("alexandria:when-let ((x (f)))" "alexandria:when-let (x (f))"
                  "alexandria:when-let* ((x (f)) (y x))"
                  "serapeum:and-let* ((x (f)) ((g x)))"))
    (true (tail? (format nil "(~A (work!) (rec 1))" head)) "~A" head)
    (true (found? (format nil "(~A (rec 1) (work!))" head)) "~A" head))
  (true (found? "(alexandria:when-let ((x (rec 1))) x)"))
  (true (found? "(alexandria:when-let* ((x (rec 1))) x)"))
  (true (found? "(serapeum:and-let* ((x (rec 1))) x)"))
  (true (found? "(serapeum:and-let* (((rec 1))) 2)"))
  (true (tail? "(alexandria:if-let ((x (f))) (rec 1) (rec 2))"))
  (true (tail? "(alexandria:if-let (x (f)) (rec x) (rec 2))"))
  (true (found? "(alexandria:if-let ((x (rec 1))) 2 3)"))
  (true (found? "(alexandria:when-let ((*x* 1)) (rec 1))"))
  (dolist (head '("trivia:match* (n m)" "trivia:ematch* (n m)"
                  "trivia:multiple-value-match (f n)" "trivia:multiple-value-ematch (f n)"))
    (true (tail? (format nil "(~A ((0 _) (work!) (rec 1)) ((_ _) (rec 2)))" head)) "~A" head)
    (true (found? (format nil "(~A ((_ _) (rec 1) (work!)))" head)) "~A" head))
  (true (found? "(trivia:match* (n (rec 1)) ((_ _) 2))"))
  (true (found? "(trivia:multiple-value-match (rec 1) ((_ _) 2))"))
  ;; These are still barriers.
  (true (found? "(handler-case (work!) (error () (rec 1)))")))

(define-test nlet-lint-puts-what-follows-a-special-binding-behind-it
  (true (found? "(let* ((*x* 1) (y (when (a) (return-from rec (rec 1))))) y)"))
  (true (found? "(let* ((x 1) (y (when (a) (return-from rec (rec 1))))) (declare (special x)) y)"))
  (true (found? "(let ((x 1) (y 2)) (declare (fixnum y)) (declare (special x)) (rec y))"))
  ;; A LET binds in parallel: its initial forms are outside.
  (true (tail? "(let ((*x* 1) (y (when (a) (return-from rec (rec 1))))) y)")))

(define-test nlet-lint-tells-a-lambda-list-s-variables-from-its-default-forms
  ;; A default that reads a special variable binds none.
  (true (tail? "(destructuring-bind (a &optional (b *default*)) (f) (rec a))"))
  (true (tail? "(destructuring-bind (a &key ((*k* b) *default*)) (f) (rec a))"))
  (dolist (lambda-list '("(*a*)" "(a &optional (*b* 1))" "(a &optional (b 1 *p*))"
                         "(a &key ((:k *b*) 1))" "((*a*) b)" "(a . *r*)"))
    (true (found? (format nil "(destructuring-bind ~A (f) (rec 1))" lambda-list))
          "~A" lambda-list)))

(define-test nlet-lint-reports-a-special-loop-variable
  (dolist (text '("(nlet rec ((*x* 1)) (rec 2))"
                  "(nlet rec ((x 1)) (declare (special x)) (rec 2))"))
    (is equal '(:special-variable)
        (mapcar #'nlet-finding-kind (nlet-problems text)) "~A" text))
  ;; A jump of an enclosing loop would undo the inner loop's binding.
  (is equal '((:special-variable . nil) (:call . :special))
      (mapcar (lambda (finding)
                (cons (nlet-finding-kind finding) (nlet-finding-reason finding)))
              (nlet-problems (lines-text "(nlet outer ()"
                                         "  (nlet inner ((*x* 1))"
                                         "    (outer)))")))))

(define-test serapeum-nlet-never-binds-a-declared-special-loop-variable
  ;; Why the rule reports one: the declaration goes to NLET's temporaries.
  (is eq :unbound
      (funcall (compile nil '(lambda ()
                              (serapeum:nlet rec ((nlet-lint-unbound 1))
                                (declare (special nlet-lint-unbound))
                                (if (boundp 'nlet-lint-unbound) :bound :unbound)))))))

(define-test nlet-lint-says-why-a-self-call-is-reported
  (flet ((why (body)
           (let ((finding (first (nlet-problems (format nil "(nlet rec () ~A)" body)))))
             (and finding
                  (list (nlet-finding-reason finding) (nlet-finding-operator finding))))))
    (is equal '(:not-tail "1+") (why "(1+ (rec))"))
    (is equal '(:not-tail "progn") (why "(progn (rec) 1)"))
    (is equal '(:not-tail "nlet") (why "(rec) 1"))
    (is equal '(:not-tail "rec") (why "(rec (rec))"))
    (is equal '(:not-tail "unwind-protect") (why "(unwind-protect (rec) (work!))"))
    (is equal '(:unknown "with-thing") (why "(with-thing (rec))"))
    (is equal '(:unknown "with-thing") (why "(with-thing (progn (rec)))"))
    (is equal '(:not-tail "list") (why "(with-thing (list (rec)))"))
    (is equal '(:special "let") (why "(let ((*x* 1)) (rec))"))))

(define-test nlet-lint-reads-a-comma-wherever-a-template-holds-it
  ;; What a comma holds is code: a self-call, not only a mention.
  (dolist (body '("`(a ,(rec 1))" "`#(,(rec 1))" "`(a . ,(rec 1))" "`(nlet inner () ,(rec 1))"
                  "`(a ,@(rec 1))"))
    (is equal '(:call) (kinds body) "~A" body))
  (is equal '(:mention) (kinds "`(nlet ,name () (rec 1))")))

(define-test nlet-lint-judges-a-template-s-loop-apart-from-where-it-stands
  ;; The template's loop is in tail position, and so is the template; the call
  ;; of OUTER in it is still not.
  (is equal '(1)
      (nlet-problem-lines "(nlet outer () `(nlet inner () (outer)))")))

(define-test nlet-lint-stops-at-a-form-that-holds-itself
  (dolist (text '("(f #1=(a . #1#))"
                  "(nlet rec () (f #1=(#1# b)) (rec))"
                  "(f '#1=#(#1#))"))
    (is equal '(:circular) (mapcar #'nlet-finding-kind (nlet-problems text)) "~A" text))
  ;; Shared structure is not a cycle.
  (is equal '() (nlet-problems "(f '#1=(a) '#1#)")))

(define-test nlet-lint-keeps-feature-expressions-and-labels-readable
  (is equal '(2) (nlet-problem-lines "(nlet rec ()"
                                     "  (list #+:sbcl (rec) #-:sbcl 1))"))
  (is equal '(1) (nlet-problem-lines "(nlet rec () (list #+(or) pkg:x (rec)))"))
  (is equal '() (nlet-problems "(list #1=no.such:x #1#)")))

(define-test nlet-lint-blanks-only-package-prefixes
  (flet ((blanked (text)
           (konbini.lib.test-support::%without-package-prefixes text)))
    (is string= "(  b    c)" (blanked "(a:b d::c)"))
    (dolist (text '("; a:b" "#| a:b |#" "\"a:b\"" "#\\:" "#:a" ":a" "|a:b|" "a\\:b"
                    "#+:sbcl" "#-:sbcl" "#1=:a" "#1=#:a"))
      (is string= text (blanked text)))
    ;; A token ends where a comment, a string or a list begins.
    (dolist (text '("x;a:b" "x\"a:b\"" "#\\(;a:b"))
      (is string= text (blanked text)))
    ;; The character of a literal opens no string and no comment.
    (is string= "#\\\"   b" (blanked "#\\\" a:b"))
    (is string= "#\\|   b" (blanked "#\\| a:b"))
    (is string= "x(   b)" (blanked "x(aa:b)"))
    (is string= "#1=  x" (blanked "#1=a:x"))))

(define-test nlet-lint-gives-the-line-of-a-function-reference
  (is equal '(3)
      (nlet-problem-lines "(nlet rec ()"
                          "  (mapcar"
                          "   #'rec xs))")))

(define-test nlet-lint-reports-in-the-order-of-the-lines
  (is equal '(1 2)
      (nlet-problem-lines "(nlet rec () (let ((x (list"
                          "                      (rec))) (rec 2)) x))")))

(define-test nlet-lint-lets-a-return-from-leave-a-binding-s-initial-form
  (true (tail? "(let ((x (if (a) (return-from rec (rec 1)) 2))) (work! x))")))

(define-test nlet-findings-keeps-the-file-and-what-was-found
  (uiop:with-temporary-file (:pathname file :type "lisp")
    (alexandria:write-string-into-file "(nlet rec () #'rec)" file :if-exists :supersede)
    (let ((finding (first (nlet-findings (list file)))))
      (true finding)
      (when finding
        (is equal file (nlet-finding-file finding))
        (is eq :reference (nlet-finding-kind finding))
        (is string= "REC" (nlet-finding-name finding))))))

(define-test lint-command-reads-tests-and-system-definitions-for-nlet-problems
  (let ((dirty "(nlet rec () (list (rec)))"))
    (call-with-scratch-repository
     (list (cons "konbini.product.asd" dirty)
           (cons "libraries/c/c.asd" dirty)
           (cons "libraries/c/tests/c.lisp" dirty))
     (lambda (root)
       (multiple-value-bind (status errors) (command-result #'lint-command! root)
         (is = 1 status)
         (dolist (file '("konbini.product.asd:1:" "libraries/c/c.asd:1:"
                         "libraries/c/tests/c.lisp:1:"))
           (true (search file errors) "~A is not reported: ~A" file errors)))))))

(define-test lint-command-fails-on-a-file-it-cannot-read
  (call-with-scratch-repository
   (list (cons "libraries/c/src/c.lisp"
               (lines-text "(defun f ())" "(defun g ()" "  (list 1)" "")))
   (lambda (root)
     (multiple-value-bind (status errors) (command-result #'lint-command! root)
       (is = 1 status)
       (true (search "libraries/c/src/c.lisp:2: the nlet lint cannot read" errors)
             "~A" errors)))))

(define-test lint-command-fails-on-a-reference-alone
  (call-with-scratch-repository
   '(("libraries/c/src/c.lisp" . "(nlet rec () #'rec)"))
   (lambda (root)
     (multiple-value-bind (status errors) (command-result #'lint-command! root)
       (is = 1 status)
       (true (search "c.lisp:1: nlet loop REC is used as a function" errors) "~A" errors)))))

(define-test nlet-lint-allows-the-branches-of-a-conditional
  (true (tail? "(if (zerop n) (rec 1) (rec 2))"))
  (true (found? "(if (rec 1) 2 3)"))
  (true (tail? "(when (plusp n) (work!) (rec 1))"))
  (true (found? "(when (plusp n) (rec 1) (work!))"))
  (true (found? "(when (rec 1) (work!))"))
  (true (tail? "(unless (zerop n) (work!) (rec 1))"))
  (true (found? "(unless (zerop n) (rec 1) (work!))"))
  (true (found? "(unless (rec 1) (work!))"))
  (true (tail? "(cond ((a) (rec 1)) (t (work!) (rec 2)))"))
  (true (found? "(cond ((a) (rec 1) (work!)) (t 2))"))
  (true (found? "(cond (t 1) ((rec 1) 2))"))
  (true (found? "(cond ((rec 1)) (t 2))")))

(define-test nlet-lint-allows-the-last-form-of-a-case-clause
  (dolist (head '("case n" "ecase n" "typecase n" "etypecase n" "ecase-of my-type n"
                  "etypecase-of my-type n" "match n" "ematch n"))
    (true (tail? (format nil "(~A (a (work!) (rec 1)) (b (rec 2)))" head)) "~A" head)
    (true (found? (format nil "(~A (a (rec 1) (work!)) (b 2))" head)) "~A" head))
  (true (found? "(case (rec 1) (a 2))"))
  (true (found? "(ecase-of my-type (rec 1) (a 2))"))
  (true (found? "(ematch (rec 1) (a 2))")))

(define-test nlet-lint-allows-the-last-argument-of-and-and-or
  (dolist (operator '("and" "or"))
    (true (tail? (format nil "(~A (a) (rec 1))" operator)) "~A" operator)
    (true (found? (format nil "(~A (rec 1) (a))" operator)) "~A" operator))
  (true (tail? "(and (a) (or (b) (rec 1)))")))

(define-test nlet-lint-finds-a-self-call-anywhere-else
  (dolist (body '("(list (rec 1))"
                  "(1+ (rec 1))"
                  "(values (rec 1))"
                  "(setf x (rec 1))"
                  "(rec (rec 1))"
                  "(the fixnum (rec 1))"
                  "(prog1 (rec 1) (work!))"
                  "(prog1 1 (rec 1))"
                  "(multiple-value-prog1 (rec 1) (work!))"
                  "(unwind-protect (rec 1) (work!))"
                  "(handler-case (rec 1) (error () 2))"
                  "(handler-case (work!) (error () (rec 1)))"
                  "(handler-bind ((error #'f)) (rec 1))"
                  "(restart-case (rec 1) (skip () 2))"
                  "(catch 'tag (rec 1))"
                  "(with-open-file (s path) (rec 1))"
                  "(my-macro (rec 1))"
                  "(tagbody (rec 1))"
                  "(dolist (x xs) (rec x))"
                  "(mapc (lambda (x) (rec x)) xs)"
                  "((lambda () (rec 1)))"
                  "(flet ((again () (rec 1))) (again))"
                  "(labels ((again () (rec 1))) (again))"
                  "(macrolet ((again () '(rec 1))) (again))"
                  "(symbol-macrolet ((again (rec 1))) 2)"))
    (true (found? body) "~A" body)))

(define-test nlet-lint-treats-a-special-binding-as-a-barrier
  (true (found? "(let ((*depth* n)) (rec 1))"))
  (true (found? "(let* ((x 1) (*depth* x)) (rec 1))"))
  (true (found? "(multiple-value-bind (*a* b) (f) (rec b))"))
  (true (found? "(destructuring-bind (*a* b) (f) (rec b))"))
  (true (found? "(let ((depth n)) (declare (special depth)) (rec 1))"))
  (true (tail? "(let ((depth n)) (declare (fixnum depth)) (rec depth))"))
  ;; The multiplication operator is no special variable.
  (true (tail? "(let ((* n)) (rec *))")))

(define-test nlet-lint-follows-return-from-to-the-block-it-names
  ;; The loop's own block, or a block that is itself in tail position.
  (true (tail? "(when (a) (return-from rec (rec 1))) 2"))
  (true (found? "(when (a) (return-from rec (list (rec 1)))) 2"))
  (true (tail? "(block here (when (a) (return-from here (rec 1))) 2)"))
  (true (tail? "(block nil (when (a) (return (rec 1))) 2)"))
  (true (found? "(block here (when (a) (return-from here (rec 1))) 2) (work!)"))
  (true (tail? "(block here (work!) (rec 1))"))
  (true (found? "(block here (rec 1)) (work!)"))
  ;; A block the rule does not see, or one outside the loop.
  (true (found? "(return-from elsewhere (rec 1))"))
  (is equal '(1) (nlet-problem-lines
                  "(block out (nlet rec () (return-from out (rec))) (work!))"))
  ;; A jump out of a cleanup or a special binding runs it early.
  (true (found? "(unwind-protect (return-from rec (rec 1)) (work!))"))
  (true (found? "(let ((*x* 1)) (return-from rec (rec 1)))"))
  (true (found? "(dolist (x xs) (return (rec 1)))")))

(define-test nlet-lint-lets-an-inner-definition-shadow-the-loop
  (true (tail? "(flet ((rec (x) x)) (list (rec 1)))"))
  (true (tail? "(labels ((rec (x) (list (rec x)))) (list (rec 1)))"))
  (true (tail? "(macrolet ((rec (x) x)) (list (rec 1)))"))
  ;; A FLET's own functions still see the loop.
  (true (found? "(flet ((rec () (rec 1))) 2)"))
  ;; After the shadow's scope the rule is back.
  (true (found? "(flet ((rec () 1)) (rec)) (list (rec 1))"))
  ;; An inner NLET of the same name is its own loop; its initial values are
  ;; still the outer loop's.
  (true (tail? "(list (nlet rec ((x 1)) (rec x)))"))
  (true (found? "(nlet rec ((x (rec 1))) x)"))
  ;; A block outside an inner loop of the same name says nothing of it: here
  ;; the jump drops the RETURN-FROM, and IF tests the inner loop's value.
  (true (found? "(block b (if (nlet rec () (return-from b (rec))) 1 2))")))

(define-test nlet-lint-judges-nested-loops-each-by-its-own-tail
  (flet ((lines (outer-position)
           (nlet-problem-lines "(nlet outer ()"
                               (format nil outer-position
                                       (lines-text "(nlet inner ()"
                                                   "  (if (a)"
                                                   "      (inner)"
                                                   "      (outer)))")))))
    ;; The inner loop in tail position passes the outer loop's calls on.
    (is equal '() (lines "~A)"))
    ;; Not in tail position, only the inner loop's own call is sound.
    (is equal '(5) (lines "(list ~A))"))))

(define-test nlet-lint-finds-a-function-reference-to-the-loop
  ;; The loop is a local macro: #' of it does not compile.
  (dolist (body '("(mapcar #'rec xs)" "(funcall #'rec 1)" "#'rec" "(function rec)"))
    (let ((findings (nlet-problems (format nil "(nlet rec () ~A)" body))))
      (is equal '(:reference) (mapcar #'nlet-finding-kind findings) "~A" body)))
  (true (tail? "(mapcar #'other xs)"))
  (is equal '(:mention) (kinds "(funcall 'rec 1)")))

(define-test nlet-lint-judges-no-data-but-the-loops-a-backquote-writes
  (true (tail? "'(list (other 1))"))
  (true (tail? "(print \"(rec 1) 2\") (rec 1)"))
  (true (tail? "`(list (other 1))"))
  (true (tail? "(:rec (a))"))
  (true (found? "`(list ,(rec 1))"))
  (is equal '() (nlet-problems "'(nlet rec () (list (rec)))"))
  (is equal '(1) (nlet-problem-lines
                  "(defmacro m () `(nlet rec () (list (rec))))")))

(define-test nlet-lint-reports-every-self-call-and-the-line-of-each
  (is equal '(3 4 7)
      (nlet-problem-lines "(defun f ()"
                          "  (nlet rec ((n 3))"
                          "    (list (rec 1)"
                          "          (rec 2))"
                          "    (if (a)"
                          "        (rec 3)"
                          "        (mapcar #'rec"
                          "                xs))))")))

(define-test nlet-lint-reads-without-the-packages-and-without-evaluating
  (is equal '(2) (nlet-problem-lines
                  "(in-package #:no.such.package)"
                  "(nlet rec () (no.such:f (rec) no.such::*x* :key #:g 'a:b))"))
  (is equal '(1) (nlet-problem-lines
                  "(nlet rec () (list #\\: \"a:b\" |c:d| e\\:f (rec)))"))
  (is equal '(1) (nlet-problem-lines "(nlet rec () `(,@no.such:x ,@(rec)))"))
  ;; SBCL reads the form after a prefix that ends a token, package::(a b).
  (is equal '(2) (nlet-problem-lines "(nlet rec () (list no.such::"
                                     "                   (rec)))"))
  ;; #. and #S are read and thrown away: neither runs anything.
  (is equal '(:call)
      (mapcar #'nlet-finding-kind
              (nlet-problems
               "(nlet rec () (list #.(error \"evaluated\") #S(no-such :a 1) (rec)))")))
  ;; The read leaves no package behind.
  (let ((before (length (list-all-packages))))
    (true (nlet-problems "(nlet rec () (list (rec)))"))
    (is = before (length (list-all-packages)))))

(define-test nlet-lint-fails-closed-on-text-it-cannot-read
  (let ((findings (nlet-problems (lines-text "(defun f ())" "(nlet rec () (rec)"))))
    (is equal '(:unreadable) (mapcar #'nlet-finding-kind findings)))
  (is equal '() (nlet-problems "")))

(define-test lint-command-fails-on-an-nlet-problem-and-names-it
  (call-with-scratch-repository
   (list (cons "libraries/c/src/c.lisp"
               (lines-text "(defun f ()" "  (nlet rec () (list (rec))))")))
   (lambda (root)
     (multiple-value-bind (status errors) (command-result #'lint-command! root)
       (is = 1 status)
       (true (search "libraries/c/src/c.lisp:2: nlet" errors) "~A" errors)
       (true (search "REC" errors))))))
