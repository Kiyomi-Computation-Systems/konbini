;;; Regenerate, or with --check verify, the variable list in README.org
;;; (ADR 0015, "Documentation"). Load it through scripts/sbcl-sealed.sh from
;;; the repository root, after --end-toplevel-options:
;;;
;;;   (no argument)  rewrite README.org when its block differs;
;;;   --check        write nothing; exit 1 with one line on standard error
;;;                  when the file would change.
;;;
;;; Exit status: 0 up to date or written, 1 out of date (--check) or a
;;; README without exactly one pair of marker lines, 2 usage error.
(asdf:load-system "konbini.app")

(defun readme-variables-status (arguments)
  "Do what ARGUMENTS ask and return the exit status."
  (let ((check? (equal arguments '("--check"))))
    (cond
      ((not (or check? (null arguments)))
       (format *error-output* "~&usage: readme-variables [--check]~%")
       2)
      (t
       (let* ((path (merge-pathnames "README.org" (uiop:getcwd)))
              (text (uiop:read-file-string path :external-format :utf-8))
              (new (konbini.app:replace-readme-variable-block
                    text (konbini.app:readme-variable-block
                          (konbini.app:application-declarations '())))))
         (cond
           ((null new)
            (format *error-output* "~&README.org does not hold its marker lines exactly once, in order~%")
            1)
           ((string= text new) 0)
           (check?
            (format *error-output* "~&README.org is out of date: run make readme~%")
            1)
           (t
            (with-open-file (out path :direction :output :if-exists :supersede
                                      :external-format :utf-8)
              (write-string new out))
            0)))))))

(uiop:quit (readme-variables-status (uiop:command-line-arguments)))
