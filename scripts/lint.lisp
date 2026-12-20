;;; The lint entry point: `make lint` loads this file under the
;;; development compiler policy. It fails on any keyword LOOP in the project's
;;; Lisp. The repository is the directory above this file's.
(asdf:load-system "konbini.lib.test-support")

(uiop:quit
 (konbini.lib.test-support:lint-command!
  (uiop:pathname-parent-directory-pathname (uiop:pathname-directory-pathname *load-truename*))))
