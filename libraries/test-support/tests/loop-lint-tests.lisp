(in-package #:konbini.lib.test-support.tests)

;;; KEYWORD-LOOP-LINES: the lines of a text on which a keyword LOOP begins.
;;; The loops under test are written inside strings, which the lint skips, so
;;; `make lint` passes on this file.

(defun lines-text (&rest lines)
  "LINES, joined with newlines."
  (format nil "~{~A~^~%~}" lines))

(define-test loop-lint-finds-keyword-loops
  (is equal '(1) (keyword-loop-lines "(loop for x in xs collect x)"))
  (is equal '(1) (keyword-loop-lines "(loop while (busy?) do (wait!))"))
  (is equal '(1) (keyword-loop-lines "(loop :for x :in xs :collect x)"))
  (is equal '(1) (keyword-loop-lines "(LOOP REPEAT 3 DO (print 1))"))
  (is equal '(1) (keyword-loop-lines "(cl:loop for x in xs)"))
  (is equal '(1) (keyword-loop-lines "(common-lisp:loop for x in xs)"))
  (is equal '(1) (keyword-loop-lines "(loop named outer do (work!))"))
  ;; Every legal spelling of the operator.
  (is equal '(1) (keyword-loop-lines "( loop for x in xs)"))
  (is equal '(1) (keyword-loop-lines (lines-text "(" "  loop for x in xs)")))
  (is equal '(1) (keyword-loop-lines "(cl::loop for x in xs)"))
  (is equal '(1) (keyword-loop-lines "(cl-user::loop for x in xs)"))
  (is equal '(1) (keyword-loop-lines "(#| why |# loop for x in xs)")))

(define-test loop-lint-allows-the-bare-loop
  (is equal '() (keyword-loop-lines "(loop (work!) (sleep 1))"))
  (is equal '() (keyword-loop-lines "(loop)"))
  (is equal '() (keyword-loop-lines (lines-text "(loop" "  (work!))"))))

(define-test loop-lint-reports-the-line-the-form-opens-on
  (is equal '(2 5)
      (keyword-loop-lines (lines-text "(defun f (xs)"
                                      "  (loop for x in xs"
                                      "        collect x))"
                                      ""
                                      "(defun g () (loop"
                                      "  while t do (work!)))"))))

(define-test loop-lint-sees-a-keyword-after-a-comment
  (is equal '(1) (keyword-loop-lines (lines-text "(loop ; forever"
                                                 "  for x in xs do (work! x))")))
  (is equal '(1) (keyword-loop-lines "(loop #| why |# for x in xs)"))
  (is equal '() (keyword-loop-lines (lines-text "(loop ; forever"
                                                "  (work!))"))))

(define-test loop-lint-skips-strings-comments-and-characters
  (is equal '() (keyword-loop-lines "(print \"(loop for x in xs)\")"))
  (is equal '() (keyword-loop-lines "(print \"a \\\" (loop for x in xs)\")"))
  (is equal '() (keyword-loop-lines "; (loop for x in xs)"))
  (is equal '() (keyword-loop-lines "#| (loop for x in xs) |#"))
  (is equal '() (keyword-loop-lines "#| a #| nested |# (loop for x in xs) |#"))
  (is equal '(1) (keyword-loop-lines "#| a |# (loop for x in xs)"))
  ;; A character literal for a double quote or a semicolon opens nothing.
  (is equal '(1) (keyword-loop-lines "(list #\\\" (loop for x in xs))"))
  (is equal '(1) (keyword-loop-lines "(list #\\; (loop for x in xs))"))
  (is equal '(1) (keyword-loop-lines "(list #\\( (loop for x in xs))")))

(define-test loop-lint-ignores-other-names
  (is equal '() (keyword-loop-lines "(loop-forever for x)"))
  (is equal '() (keyword-loop-lines "(my-loop for x)"))
  (is equal '() (keyword-loop-lines "(looping for x)"))
  (is equal '() (keyword-loop-lines "(list loop for x)"))
  (is equal '() (keyword-loop-lines "(cl:loop-finish)"))
  (is equal '() (keyword-loop-lines "(:loop for x)")))

(define-test loop-lint-fails-closed-on-a-list-that-starts-with-the-symbol
  ;; The scan does not know a form from data. A binding or a clause whose
  ;; first element is the symbol LOOP is reported; name the variable
  ;; something else.
  (is equal '(1) (keyword-loop-lines "(let ((loop 1)) loop)")))

(define-test lint-command-covers-every-source-directory
  (let ((dirty (lines-text "(defun f (xs)" "  (loop for x in xs collect x))")))
    (call-with-scratch-repository
     (list (cons "konbini.product.asd" dirty)
           (cons "apps/a/src/a.lisp" dirty)
           (cons "services/b/b.asd" dirty)
           (cons "libraries/c/tests/deep/c.lisp" dirty)
           (cons "scripts/d.lisp" dirty)
           (cons "spikes/e/run.lisp" dirty)
           ;; Not ours to lint, and not Lisp.
           (cons "ocicl/f/f.lisp" dirty)
           (cons ".guix-env/g.lisp" dirty)
           (cons "libraries/c/notes.txt" dirty))
     (lambda (root)
       (multiple-value-bind (status errors) (command-result #'lint-command! root)
         (is = 1 status)
         (dolist (file '("konbini.product.asd:2" "apps/a/src/a.lisp:2" "services/b/b.asd:2"
                         "libraries/c/tests/deep/c.lisp:2" "scripts/d.lisp:2"
                         "spikes/e/run.lisp:2"))
           (true (search file errors) "~A is not reported" file))
         (false (search "ocicl" errors))
         (false (search "guix-env" errors))
         (false (search "notes.txt" errors)))))))

(define-test lint-command-passes-a-clean-repository
  (call-with-scratch-repository
   '(("libraries/c/src/c.lisp" . "(defun f () (loop (work!)))"))
   (lambda (root)
     (is = 0 (command-result #'lint-command! root)))))

(define-test lint-command-fails-when-it-finds-no-file
  (call-with-scratch-repository
   '(("plans/readme.txt" . "nothing to lint"))
   (lambda (root)
     (is = 1 (command-result #'lint-command! root)))))

(define-test loop-lint-survives-unbalanced-text
  (is equal '() (keyword-loop-lines ""))
  (is equal '() (keyword-loop-lines "(loop"))
  (is equal '() (keyword-loop-lines "\"unterminated (loop for"))
  (is equal '() (keyword-loop-lines "#| unterminated (loop for"))
  (is equal '(1) (keyword-loop-lines "(loop for")))

(define-test loop-lint-of-files-names-file-and-line
  (uiop:with-temporary-file (:pathname clean :type "lisp")
    (uiop:with-temporary-file (:pathname dirty :type "lisp")
      (alexandria:write-string-into-file "(loop (work!))" clean :if-exists :supersede)
      (alexandria:write-string-into-file
       (lines-text "(defun f ()" "  (loop for x in xs collect x))")
       dirty :if-exists :supersede)
      (let ((findings (keyword-loop-findings (list clean dirty))))
        (is = 1 (length findings))
        (is equal dirty (loop-finding-file (first findings)))
        (is = 2 (loop-finding-line (first findings)))))))
