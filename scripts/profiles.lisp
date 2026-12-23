;;; The build profiles: the one table that maps a profile name, as `make
;;; build PROFILE=...` and `make repl PROFILE=...` give it, to the ASDF
;;; system, the profile factory and the artifact (ADR 0002, "Profile
;;; selection"). scripts/build.lisp and scripts/repl.lisp load this file.
;;;
;;; A name reaches this file as a command-line argument and is only ever
;;; compared with the names below: it is never read as Lisp.
;;; scripts/checked-name.sh holds the same allowlist and refuses another
;;; name before SBCL starts.
;;;
;;; `spine` is the test-artifact profile of the Phase 1 plan. `full` joins
;;; the table when the system exists (Phase 2).

(defpackage #:konbini.build
  (:use #:common-lisp)
  (:export #:profile-entry #:selected-profile-entry #:repository-root))

(in-package #:konbini.build)

(defparameter *profiles*
  '(("spine" :system "konbini.app/spine"
             :factory ("KONBINI.APP.SPINE" "MAKE-SPINE-PROFILE")
             :artifact "build/konbini-spine"))
  "Profile name, then the system that holds the profile, the package and
name of its factory function, and the executable's path under the
repository root.")

(defparameter *repository-root*
  (uiop:pathname-parent-directory-pathname
   (uiop:pathname-directory-pathname (or *load-truename* *default-pathname-defaults*)))
  "The repository root: the directory above the one that holds this file.")

(defun repository-root ()
  "The repository root, whatever the working directory is."
  *repository-root*)

(defun profile-entry (name)
  "The property list of the profile NAME, a string, or NIL."
  (rest (assoc name *profiles* :test #'string=)))

(defun selected-profile-entry (program &key (optional 0))
  "The name and the property list of the profile the command line names,
and the arguments after the name. The command line must hold an allowlisted
name and at most OPTIONAL more arguments; otherwise say so as PROGRAM and
exit with status 2."
  (let* ((arguments (uiop:command-line-arguments))
         (name (first arguments))
         (entry (and name (<= (length (rest arguments)) optional) (profile-entry name))))
    (unless entry
      (format *error-output* "~&~A: PROFILE must be one of: ~{~A~^, ~}~
                              ~[~:;, followed by at most ~:*~D more argument~:P~]~%"
              program (mapcar #'first *profiles*) optional)
      (uiop:quit 2))
    (values name entry (rest arguments))))
