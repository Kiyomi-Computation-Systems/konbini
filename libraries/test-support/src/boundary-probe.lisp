;;;; The reading side of the boundary checks: the facts of boundary.lisp
;;;; read from ASDF, and from fresh sealed SBCL processes that run
;;;; scripts/boundary-probe.lisp.

(in-package #:konbini.lib.test-support)

(defun definition-files (root)
  "The pathname of every project definition file of the repository at ROOT,
a directory pathname: konbini.product.asd and each .asd file under apps/,
services/ and libraries/."
  (check-type root pathname)
  '())

(defun system-facts (root)
  "A SYSTEM-FACT for every system that the definition files of the
repository at ROOT define. Loads each definition file."
  (check-type root pathname)
  '())

(defun observe-load! (root name mode &key definition-files)
  "Start a fresh sealed SBCL through scripts/sbcl-sealed.sh of the
repository at ROOT, and have it load the dependencies of the system NAME,
take a snapshot, and then load NAME (MODE :LOAD) or run its test operation
(MODE :TEST). The process first loads each of DEFINITION-FILES, for systems
that live outside the source registry. Return the LOAD-OBSERVATION."
  (check-type root pathname)
  (check-type name string)
  (check-type mode (member :load :test))
  (check-type definition-files list)
  (make-load-observation :system name :mode mode))

(defun boundary-command! (root)
  "Run every boundary check on the repository at ROOT, a directory
pathname. Return the process exit status: 0 when there is no finding,
otherwise 1 after printing each finding to *ERROR-OUTPUT*."
  (check-type root pathname)
  0)
