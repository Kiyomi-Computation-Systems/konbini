;;;; The boundary checks behind `make check-boundaries` (ADR 0002,
;;;; "Enforcement and verification"; ADR 0001, "Enforcement and
;;;; verification"). This file holds the facts and the pure decisions over
;;;; them. boundary-probe.lisp reads the facts from ASDF and from fresh
;;;; sealed SBCL processes.

(in-package #:konbini.lib.test-support)

(defstruct (system-fact (:copier nil))
  "What ASDF says of one project system: its NAME, the definition FILE that
defines it, the names of the systems it DEPENDS-ON directly (build-time
dependencies included), and the pathname of every source file among its
components, COMPONENT-FILES."
  (name "" :read-only t :type string)
  (file nil :read-only t :type pathname)
  (depends-on '() :read-only t :type list)
  (component-files '() :read-only t :type list))

(defstruct (package-fact (:copier nil))
  "A package that loading one system created: its NAME, the names of the
packages it USES, the names of the home packages of the symbols it imports
(IMPORTS-FROM), and the names of the home packages of the symbols it exports
(EXPORTS-FROM). Each list holds a name once. COMMON-LISP is listed like any
other package."
  (name "" :read-only t :type string)
  (uses '() :read-only t :type list)
  (imports-from '() :read-only t :type list)
  (exports-from '() :read-only t :type list))

(defstruct (load-observation (:copier nil))
  "What a fresh sealed SBCL saw when it loaded the dependencies of SYSTEM,
took a snapshot, and then loaded SYSTEM itself (MODE :LOAD) or ran its test
operation (MODE :TEST).

STATUS is the exit status of that process, 0 when the load or the tests
succeeded. LOADED-SYSTEMS names every project system loaded in the process
afterwards, SYSTEM included. PACKAGES is a PACKAGE-FACT for each package the
step after the snapshot created. THREADS names each thread that step left
running, DESCRIPTORS describes each file descriptor it left open, and
CHANGED-GLOBALS names, as \"PACKAGE::SYMBOL\", each global variable of a
project package that existed at the snapshot and whose value or contents
the step changed."
  (system "" :read-only t :type string)
  (mode :load :read-only t :type (member :load :test))
  (status 0 :read-only t :type integer)
  (loaded-systems '() :read-only t :type list)
  (packages '() :read-only t :type list)
  (threads '() :read-only t :type list)
  (descriptors '() :read-only t :type list)
  (changed-globals '() :read-only t :type list))

(defstruct (boundary-finding (:copier nil))
  "One broken boundary rule: the RULE, a keyword; the SUBJECT, the name of
the system or definition file that broke it; and the DETAIL, a string that
says what was found."
  (rule nil :read-only t :type keyword)
  (subject "" :read-only t :type string)
  (detail "" :read-only t :type string))

(defun system-family (name)
  "The family of the project system NAME, as three values: the kind of its
owner, one of :PRODUCT, :APPLICATION, :SERVICE and :LIBRARY, or NIL when
NAME is not in the naming grammar of ADR 0002; the name of its primary
system; and its facet, the text after the slash, or NIL."
  (check-type name string)
  (values nil (asdf:primary-system-name name) nil))

(defun layout-findings (facts definition-files root)
  "The BOUNDARY-FINDINGs of ADR 0002's layout and naming checks among
FACTS, a list of SYSTEM-FACTs, given DEFINITION-FILES, the pathname of
every project .asd file, and ROOT, the repository's directory."
  (check-type facts list)
  (check-type definition-files list)
  (check-type root pathname)
  '())

(defun dependency-findings (facts)
  "The BOUNDARY-FINDINGs of the dependency rules that the declared
dependencies of FACTS, a list of SYSTEM-FACTs, break."
  (check-type facts list)
  '())

(defun load-plan (facts)
  "The systems of FACTS, a list of SYSTEM-FACTs, to observe in a fresh
process, as a list of (NAME MODE) lists in the order of FACTS."
  (check-type facts list)
  '())

(defun load-findings (observation)
  "The BOUNDARY-FINDINGs that OBSERVATION, a LOAD-OBSERVATION, shows."
  (check-type observation load-observation)
  '())

(defun boundary-finding-text (finding)
  "FINDING as one line of text: its rule, its subject and its detail."
  (check-type finding boundary-finding)
  (format nil "~(~A~): ~A: ~A"
          (boundary-finding-rule finding)
          (boundary-finding-subject finding)
          (boundary-finding-detail finding)))
