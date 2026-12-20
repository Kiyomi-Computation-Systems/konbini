;;; The seal check's entry point: `make verify-sealed` loads this file under the
;;; development compiler policy. It fails when a project system, or anything one
;;; depends on, resolves outside the roots of ADR 0002. The repository is
;;; the directory above this file's.
(asdf:load-system "konbini.lib.test-support")

(uiop:quit
 (konbini.lib.test-support:verify-sealed-command!
  (uiop:pathname-parent-directory-pathname (uiop:pathname-directory-pathname *load-truename*))))
