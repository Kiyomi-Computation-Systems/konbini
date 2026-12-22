;;; `make repl PROFILE=...` loads this file through scripts/sbcl-sealed.sh,
;;; under the development policy, and SBCL then reads from the terminal. The
;;; one argument after --end-toplevel-options is the profile name.
(load (merge-pathnames "profiles.lisp" (or *load-truename* *default-pathname-defaults*)))

(multiple-value-bind (name entry) (konbini.build:selected-profile-entry "repl")
  (asdf:load-system (getf entry :system))
  (format t "~&repl: profile ~A loaded (~A)~%" name (getf entry :system))
  (finish-output))
