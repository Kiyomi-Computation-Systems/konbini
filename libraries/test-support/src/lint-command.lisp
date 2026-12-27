(in-package #:konbini.lib.test-support)

;;;; The source lints of `make lint`: the files they read and the command
;;;; that runs them.

(defun lisp-files (root)
  "The Lisp source and system definition files of the repository at ROOT, a
directory pathname: every .lisp and .asd file under apps/, services/,
libraries/, scripts/ and spikes/, and the .asd files in ROOT itself. The
vendored ocicl/ tree is not ours to lint."
  (flet ((under (directory type)
           (directory (merge-pathnames (format nil "~A/**/*.~A" directory type) root))))
    (append (directory (merge-pathnames "*.asd" root))
            (mappend (lambda (directory)
                       (append (under directory "lisp") (under directory "asd")))
                     '("apps" "services" "libraries" "scripts" "spikes")))))

(defun %nlet-complaint (finding)
  "What FINDING, an NLET-FINDING, says of its line."
  (let ((name (nlet-finding-name finding))
        (operator (nlet-finding-operator finding)))
    (ecase (nlet-finding-kind finding)
      (:call
       (ecase (nlet-finding-reason finding)
         (:not-tail (format nil "nlet self-call to ~A is not in tail position in ~A: it is a ~
                                 jump, so what ~A was still to do is skipped"
                            name operator operator))
         (:unknown (format nil "nlet self-call to ~A is inside ~A, which the lint does not ~
                                know to keep tail position: restructure so the self-call is ~
                                the last form of a known form"
                           name operator))
         (:special (format nil "nlet self-call to ~A is under the binding of a special ~
                                variable in ~A, which the jump would undo"
                           name operator))))
      (:mention (format nil "~A, the name of an nlet loop, stands here other than as the ~
                             operator of a call: what takes it may call it where the lint ~
                             cannot judge"
                        name))
      (:binding (format nil "~A, the name of an nlet loop, is bound here as a variable: ~
                             rename one, so that a call and a variable differ"
                        name))
      (:reference (format nil "nlet loop ~A is used as a function: it is a local macro, ~
                               so #' of it does not compile"
                          name))
      (:special-variable (format nil "nlet binds the special variable ~A: every jump undoes ~
                                      the binding, and one declared in the loop is never made"
                                 name))
      (:circular "the form holds itself, so the nlet lint cannot judge it")
      (:unreadable "the nlet lint cannot read the form that opens here"))))

(defun lint-command! (root)
  "Lint the Lisp of the repository at ROOT, a directory pathname, and return
the process exit status: 0 when it has files to lint and none holds a keyword
LOOP or a finding of NLET-PROBLEMS; otherwise 1, after printing each as
FILE:LINE to *ERROR-OUTPUT*."
  (check-type root pathname)
  (let* ((files (lisp-files root))
         (findings (keyword-loop-findings files))
         (problems (nlet-findings files)))
    (dolist (finding findings)
      (format *error-output* "~&~A:~D: keyword LOOP is banned; see AGENTS.md, \"Recursion and iteration\"~%"
              (enough-namestring (loop-finding-file finding) root)
              (loop-finding-line finding)))
    (dolist (problem problems)
      (format *error-output* "~&~A:~D: ~A; see AGENTS.md, \"Recursion and iteration\"~%"
              (enough-namestring (nlet-finding-file problem) root)
              (nlet-finding-line problem)
              (%nlet-complaint problem)))
    (cond ((or findings problems) 1)
          ((endp files)
           (format *error-output* "~&lint: found no Lisp file under ~A~%" root)
           1)
          (t (format t "~&lint: no keyword LOOP and no nlet problem in ~D file~:P~%"
                     (length files))
             0))))
