;;; The boundary checks' entry point: `make check-boundaries` loads this file.
;;; It fails when a project system breaks a layout, dependency or load rule
;;; of ADR 0002. The repository is the directory above this file's.
(asdf:load-system "konbini.lib.test-support")

(uiop:quit
 (konbini.lib.test-support:boundary-command!
  (uiop:pathname-parent-directory-pathname (uiop:pathname-directory-pathname *load-truename*))))
