(in-package #:konbini.lib.test-support.tests)

;;; CD-48's reading side and CD-49: a name defined twice in one system.
;;; Both checks scan the text of source files, so every test gives literal
;;; text.

(define-test defined-test-names-reads-the-top-level-define-test-forms
  (is equal '("one" "two" "three")
      (defined-test-names (format nil "(in-package #:x)~%(define-test one~%  (is = 1 1))~%(define-test TWO :parent one)~%(parachute:define-test three)~%"))))

(define-test defined-test-names-ignores-indented-and-commented-forms
  (is equal '("real")
      (defined-test-names (format nil ";; (define-test commented)~%  (define-test indented)~%(define-test real)~%(is-define-test other)~%"))))

(defun system-of (name &rest files)
  "A system NAME with FILES, each a (PATH . TEXT) cons, as
DUPLICATE-DEFINITION-FINDINGS takes it."
  (cons name files))

(defun duplicates-in (&rest systems)
  "The findings of DUPLICATE-DEFINITION-FINDINGS on SYSTEMS."
  (duplicate-definition-findings systems))

(defun lines (&rest lines)
  "LINES joined by newlines, with a final newline."
  (format nil "~{~A~%~}" lines))

(define-test a-name-defined-in-two-files-of-one-system-is-a-finding
  (let ((findings (duplicates-in
                   (system-of "s"
                              (cons "a.lisp" (lines "(in-package #:p)" "(defun helper (x) x)"))
                              (cons "b.lisp" (lines "(in-package #:p)" "" "(defun helper (y) y)"))))))
    (is equal '("definitions/duplicate") (finding-rules findings))
    (let ((message (lint-finding-message (first findings))))
      (true (search "a.lisp:2" message))
      (true (search "b.lisp:3" message))
      (true (search "helper" message)))
    (is equal "helper" (lint-finding-subject (first findings)))))

(define-test a-name-defined-twice-in-one-file-is-a-finding
  (is equal '("definitions/duplicate")
      (finding-rules (duplicates-in
                      (system-of "s" (cons "a.lisp" (lines "(defvar *x* 1)" "(defvar *x* 2)")))))))

(define-test the-same-name-in-two-packages-is-not-a-duplicate
  (is equal '()
      (duplicates-in
       (system-of "s"
                  (cons "a.lisp" (lines "(in-package #:p)" "(defun helper (x) x)"))
                  (cons "b.lisp" (lines "(in-package #:q)" "(defun helper (y) y)"))))))

(define-test the-package-is-the-last-in-package-above-the-definition
  (is equal '("definitions/duplicate")
      (finding-rules
       (duplicates-in
        (system-of "s"
                   (cons "a.lisp" (lines "(in-package #:p)" "(defun a ())" "(in-package #:q)" "(defun helper ())"))
                   (cons "b.lisp" (lines "(in-package q)" "(defun helper ())")))))))

(define-test the-same-name-in-two-systems-is-not-a-duplicate
  (is equal '()
      (duplicates-in (system-of "s1" (cons "a.lisp" (lines "(in-package #:p)" "(defun helper ())")))
                     (system-of "s2" (cons "a.lisp" (lines "(in-package #:p)" "(defun helper ())"))))))

(define-test a-file-that-belongs-to-two-systems-is-judged-within-each
  (let ((file (cons "a.lisp" (lines "(in-package #:p)" "(defun helper ())"))))
    (is equal '() (duplicates-in (system-of "s1" file) (system-of "s2" file)))
    (is equal '("definitions/duplicate")
        (finding-rules (duplicates-in (system-of "s1" file (cons "b.lisp" (lines "(in-package #:p)" "(defun helper ())")))
                                      (system-of "s2" file))))))

(define-test namespaces-are-separate
  (is equal '()
      (duplicates-in
       (system-of "s" (cons "a.lisp" (lines "(in-package #:p)"
                                            "(defun thing ())"
                                            "(defvar thing 1)"
                                            "(defstruct thing a)"
                                            "(define-test thing)"))))))

(define-test each-form-is-a-definition-in-its-namespace
  (dolist (pair '(("defun" "defmacro") ("defmacro" "defgeneric") ("defgeneric" "defun")
                  ("defvar" "defparameter") ("defparameter" "defconstant")
                  ("defconstant" "defvar") ("alexandria:define-constant" "defvar")
                  ("define-constant" "defconstant")
                  ("defstruct" "defclass") ("defclass" "define-condition")
                  ("define-condition" "deftype") ("deftype" "defstruct")
                  ("define-test" "parachute:define-test")))
    (is equal '("definitions/duplicate")
        (finding-rules (duplicates-in
                        (system-of "s" (cons "a.lisp" (lines "(in-package #:p)"
                                                             (format nil "(~A thing 1)" (first pair))
                                                             (format nil "(~A thing 2)" (second pair)))))))
        "~A then ~A" (first pair) (second pair))))

(define-test defmethod-is-not-a-definition
  (is equal '()
      (duplicates-in
       (system-of "s" (cons "a.lisp" (lines "(in-package #:p)"
                                            "(defgeneric area (shape))"
                                            "(defmethod area ((shape a)) 1)"
                                            "(defmethod area ((shape b)) 2)"))))))

(define-test a-setf-function-is-a-different-name
  (is equal '()
      (duplicates-in (system-of "s" (cons "a.lisp" (lines "(in-package #:p)"
                                                          "(defun foo (x) x)"
                                                          "(defun (setf foo) (v x) v)"))))
      )
  (is equal '("definitions/duplicate")
      (finding-rules (duplicates-in (system-of "s" (cons "a.lisp" (lines "(in-package #:p)"
                                                                         "(defun (setf foo) (v x) v)"
                                                                         "(defun (setf  FOO) (v x) v)")))))))

(define-test a-defstruct-name-may-be-written-with-options
  (is equal '("definitions/duplicate")
      (finding-rules (duplicates-in (system-of "s" (cons "a.lisp" (lines "(in-package #:p)"
                                                                         "(defstruct (thing (:copier nil)) a)"
                                                                         "(defstruct thing b)")))))))

(define-test names-are-compared-without-regard-to-case
  (is equal '("definitions/duplicate")
      (finding-rules (duplicates-in (system-of "s" (cons "a.lisp" (lines "(in-package #:p)"
                                                                         "(defun Helper ())"
                                                                         "(defun HELPER ())")))))))

(define-test only-forms-at-column-zero-are-definitions
  (is equal '()
      (duplicates-in (system-of "s" (cons "a.lisp" (lines "(in-package #:p)"
                                                          "(defun helper ())"
                                                          "  (defun helper ())"
                                                          "(flet ((x ()))"
                                                          "  (defun helper ()))"))))))

(define-test one-finding-for-each-duplicated-key
  (is = 1 (length (duplicates-in
                   (system-of "s" (cons "a.lisp" (lines "(in-package #:p)" "(defun h ())" "(defun h ())" "(defun h ())")))))))

;;; The command: it reads the systems of a repository that it is given.

(defun scratch-definition-files (test-name duplicate?)
  "The files of a scratch repository with the fixture tree of the model lint
and a system konbini.lib.scratch-d of two source files and a test system
that defines the test present. The coverage manifest names TEST-NAME in the
positive_test cell of its first row. When DUPLICATE? a function is defined
in both source files."
  (let ((id (first (cited-transition-ids (first (rest (coerce (konbini.lib.test-support::%text-lines
                                                               (cdr (assoc +coverage-manifest-path+ (tree-files)
                                                                           :test #'string=)))
                                                              'list)))))))
    (append
     (mapcar (lambda (file)
               (if (string= +coverage-manifest-path+ (car file))
                   (cons (car file)
                         (edited (cdr file)
                                 (list (list (format nil "~A~C" id #\Tab)
                                             (format nil "~A~C~A" id #\Tab test-name)))))
                   file))
             (tree-files))
     (list (cons "libraries/d/konbini.lib.scratch-d.asd"
                 (format nil "(defsystem \"konbini.lib.scratch-d\" :pathname \"src/\" :components ((:file \"a\") (:file \"b\")))~%(defsystem \"konbini.lib.scratch-d/tests\" :pathname \"tests/\" :components ((:file \"t\")))~%"))
           (cons "libraries/d/src/a.lisp" (lines "(in-package #:scratch-d)" "(defun helper ())"))
           (cons "libraries/d/src/b.lisp" (lines "(in-package #:scratch-d)"
                                                  (if duplicate? "(defun helper ())" "(defun other ())")))
           (cons "libraries/d/tests/t.lisp" (lines "(in-package #:scratch-d.tests)" "(define-test present)"))))))

(defun scratch-command-result (files &key (repository? t))
  "The status and the standard error of MODEL-LINT-COMMAND! on a scratch
repository of FILES, given itself as the repository when REPOSITORY?."
  (call-with-scratch-repository
   files
   (lambda (root)
     (command-result (lambda (root)
                       (apply #'model-lint-command! root (and repository? (list :repository root))))
                     root))))

(define-test model-lint-command-checks-the-systems-of-the-repository-it-is-given
  (multiple-value-bind (status errors)
      (scratch-command-result (scratch-definition-files "konbini.lib.scratch-d/tests:absent" t))
    (is = 1 status)
    (true (search "definitions/duplicate: " errors) "no duplicate in: ~A" errors)
    (true (search "libraries/d/src/b.lisp:2: " errors))
    (true (search "manifest/unknown-test: " errors) "no unknown test in: ~A" errors)))

(define-test model-lint-command-passes-systems-that-are-right
  (multiple-value-bind (status errors)
      (scratch-command-result (scratch-definition-files "konbini.lib.scratch-d/tests:present" nil))
    (is equal "" errors)
    (is = 0 status)))

(define-test model-lint-command-does-not-read-systems-unless-given-a-repository
  (multiple-value-bind (status errors)
      (scratch-command-result (scratch-definition-files "konbini.lib.scratch-d/tests:absent" t)
                              :repository? nil)
    (is equal "" errors)
    (is = 0 status)))

;;; Text inside a string or a block comment is not code, whatever column it
;;; starts at: the fixtures of boundary-probe-tests.lisp hold whole source
;;; files in strings.

(define-test a-line-inside-a-string-is-neither-a-definition-nor-an-in-package
  (let ((file (lines "(in-package #:p)"
                     "(defun write-fixture ()"
                     "  \"(defpackage #:fixture)"
                     "(in-package #:fixture)"
                     "(defun helper () :fixture)\")"
                     "(defun helper () 1)"
                     "(define-test one)")))
    (is equal '("one") (defined-test-names file))
    (is equal '() (finding-rules (duplicates-in (system-of "s" (cons "a.lisp" file)))))
    ;; The package after the string is still P, so a second file of P that
    ;; defines the name again is a duplicate.
    (is equal '("definitions/duplicate")
        (finding-rules (duplicates-in
                        (system-of "s" (cons "a.lisp" file)
                                   (cons "b.lisp" (lines "(in-package #:p)" "(define-test one)"))))))))

(define-test a-line-inside-a-block-comment-is-not-a-definition
  (is equal '("real")
      (defined-test-names (lines "#|" "(define-test commented)" "#| nested |#"
                                 "(define-test still-commented)" "|#" "(define-test real)"))))

(define-test a-quote-that-opens-no-string-hides-nothing
  (is equal '("one" "two" "three" "four")
      (defined-test-names (lines "(define-test one (is char= #\\\" (quote-character)))"
                                 "(define-test two) ; a \" in a comment"
                                 "(define-test three (is equal \"a \\\" b\" (text)))"
                                 "(define-test four)"))))
