;;;; The reading side of the boundary checks: the facts of boundary.lisp
;;;; read from ASDF, and from fresh sealed SBCL processes that run
;;;; scripts/boundary-probe.lisp.

(in-package #:konbini.lib.test-support)

(defun definition-files (root)
  "The pathname of every project definition file of the repository at ROOT,
a directory pathname: konbini.product.asd and each .asd file under apps/,
services/ and libraries/."
  (check-type root pathname)
  (let ((roots (repository-seal-roots root)))
    (append (remove nil (mapcar #'probe-file (seal-roots-project-files roots)))
            (mappend (lambda (directory)
                       (sort (directory (merge-pathnames "**/*.asd" directory))
                             #'string< :key #'namestring))
                     (seal-roots-project roots)))))

(defun lexical-directory (directory)
  "DIRECTORY, the directory component of a pathname, with each :UP or :BACK
removed together with the name before it."
  (nreverse (reduce (lambda (resolved component)
                      (if (and (member component '(:up :back)) (stringp (first resolved)))
                          (rest resolved)
                          (cons component resolved)))
                    directory :initial-value '())))

(defun resolved-pathname (pathname)
  "PATHNAME resolved as far as the file system allows, so that a symbolic
link shows where it leads, and then with any .. still in its directory
removed by name. The reader makes .. in #p\"../x\" an :UP, which neither
ASDF nor UIOP:TRUENAMIZE removes when the file does not exist, and
UIOP:SUBPATHP takes such a path for one inside its directory."
  (let ((true (uiop:truenamize pathname)))
    (make-pathname :directory (lexical-directory (pathname-directory true)) :defaults true)))

(defun system-source-files (component)
  "The pathname of every source file among COMPONENT, an ASDF component, and
its children, in the order they are declared. A static file is a source
file. Each pathname is a RESOLVED-PATHNAME, so a component written with ..
or reached through a symbolic link shows where it really is."
  (etypecase component
    (asdf:source-file
     (let ((pathname (asdf:component-pathname component)))
       (if pathname (list (resolved-pathname pathname)) '())))
    (asdf:parent-component
     (mappend #'system-source-files (asdf:component-children component)))
    (asdf:component '())))

(defun read-system-fact (name)
  "The SYSTEM-FACT of the registered system NAME."
  (let ((system (asdf:registered-system name)))
    (make-system-fact :name name
                      :file (uiop:truenamize (asdf:system-source-file system))
                      :depends-on (direct-dependencies system)
                      :component-files (system-source-files system))))

(defun systems-defined-in (file)
  "The names of the registered systems whose definition file is FILE now."
  (remove-if-not (lambda (name)
                   (let* ((system (asdf:registered-system name))
                          (source (and system (asdf:system-source-file system))))
                     (and source (string= (namestring source) (namestring file)))))
                 (asdf:registered-systems)))

(defun system-facts (root)
  "A SYSTEM-FACT for every system that each definition file of the
repository at ROOT defines, sorted by name. Each file's facts are read right
after that file is loaded, before the next file can define one of its
systems again: a system that two files define has a fact from each, in the
order of DEFINITION-FILES, so both definitions are judged.

Within one ASDF session, as when a test operation calls this, ASDF finds a
system that the session has seen defined through the session's cache, and a
second definition of it reuses that object and keeps the first one's
definition file. So once a file's facts are read, its systems are dropped
from the session's cache. Outside a session each file is loaded in a
session of its own, and dropping them changes nothing."
  (check-type root pathname)
  (stable-sort (mappend (lambda (file)
                          (asdf:load-asd file)
                          (let ((names (systems-defined-in file)))
                            (dolist (name names)
                              (asdf/session:unset-asdf-cache-entry (list 'asdf:find-system name)))
                            (mapcar #'read-system-fact names)))
                        (definition-files root))
               #'string< :key #'system-fact-name))

(defconstant +probe-time-limit+ 120
  "The seconds OBSERVE-LOAD! gives a probe process before it kills it.")

(defconstant +probe-killed-status+ 124
  "The status of the observation of a probe process that passed its time
limit and was killed: the status GNU timeout gives such a command.")

(defconstant +probe-wrote-nothing-status+ 125
  "The status of the observation of a probe process that exited 0 but wrote
no observation. The probe itself is broken, and an empty observation would
pass every check, so it counts as a failed load.")

(defun probe-strings (items)
  "ITEMS, a list that the probe wrote, when every element is a string."
  (mapcar (lambda (item) (ematch item ((type string) item))) items))

(defun probe-package-fact (description)
  "The PACKAGE-FACT of DESCRIPTION, a package plist that the probe wrote."
  (ematch description
    ((list :name (and name (type string)) :uses (and uses (type list))
           :imports-from (and imports (type list)) :exports-from (and exports (type list)))
     (make-package-fact :name name
                        :uses (probe-strings uses)
                        :imports-from (probe-strings imports)
                        :exports-from (probe-strings exports)))))

(defun probe-observation (name mode status plist)
  "The LOAD-OBSERVATION of the system NAME in MODE, from the exit STATUS of
the probe and the PLIST it wrote, or NIL when it wrote none. A probe that
wrote nothing must have failed: one that exited 0 is given the status
+PROBE-WROTE-NOTHING-STATUS+."
  (ematch plist
    ((type null)
     (make-load-observation :system name :mode mode
                            :status (if (zerop status) +probe-wrote-nothing-status+ status)))
    ((list :loaded-systems (and loaded (type list)) :packages (and packages (type list))
           :threads (and threads (type list)) :descriptors (and descriptors (type list))
           :changed-globals (and globals (type list)))
     (make-load-observation :system name :mode mode :status status
                            :loaded-systems (probe-strings loaded)
                            :packages (mapcar #'probe-package-fact packages)
                            :threads (probe-strings threads)
                            :descriptors (probe-strings descriptors)
                            :changed-globals (probe-strings globals)))))

(defun read-probe-output (file)
  "The plist the probe wrote to FILE, or NIL when it wrote nothing. Nothing
in the file is evaluated."
  (with-open-file (stream file :if-does-not-exist nil)
    (and stream
         (with-standard-io-syntax
           (let ((*read-eval* nil))
             (read stream nil nil))))))

(defun probe-command (root name mode output definition-files)
  "The command line that runs scripts/boundary-probe.lisp of the repository
at ROOT on the system NAME in MODE, writing to OUTPUT, after it loads
DEFINITION-FILES."
  (list* (uiop:native-namestring (merge-pathnames "scripts/sbcl-sealed.sh" root))
         "--non-interactive"
         "--load" (uiop:native-namestring (merge-pathnames "scripts/boundary-probe.lisp" root))
         "--end-toplevel-options"
         name
         (ecase mode (:load "load") (:test "test"))
         (uiop:native-namestring output)
         (mapcar #'uiop:native-namestring definition-files)))

(defun wait-or-kill! (process time-limit)
  "Wait for PROCESS, a UIOP process, to exit, for TIME-LIMIT seconds at
most, and kill it when they pass. Return its exit status, or NIL when it
was killed."
  (let ((deadline (+ (get-internal-real-time)
                     (round (* time-limit internal-time-units-per-second)))))
    (nlet poll ()
      (cond ((not (uiop:process-alive-p process))
             (uiop:wait-process process))
            ((< (get-internal-real-time) deadline)
             (sleep 1/20)
             (poll))
            (t (uiop:terminate-process process :urgent t)
               (uiop:wait-process process)
               nil)))))

(defun pass-on-probe-file! (label file &optional (program "boundary-probe"))
  "Print to *ERROR-OUTPUT* the text of FILE, under a line that says PROGRAM
and LABEL, or nothing when FILE is empty."
  (let ((text (uiop:read-file-string file :external-format '(:utf-8 :replacement #\?))))
    (unless (zerop (length text))
      (format *error-output* "~&~A: ~A:~%" program label)
      (write-string text *error-output*)
      (fresh-line *error-output*))))

(defun pass-on-probe-errors! (name mode status why output errors)
  "Print to *ERROR-OUTPUT* that the probe of the system NAME in MODE ended
with STATUS, and WHY when it is not NIL, and then what the probe wrote: its
standard output, from the file OUTPUT, where a test framework reports a
failed test, and its standard error, from the file ERRORS."
  (format *error-output* "~&boundary-probe: ~A (~(~A~)): status ~D~@[, ~A~]~%" name mode status why)
  (pass-on-probe-file! "its standard output" output)
  (pass-on-probe-file! "its standard error" errors))

(defun observe-load! (root name mode &key definition-files (time-limit +probe-time-limit+))
  "Start a fresh sealed SBCL through scripts/sbcl-sealed.sh of the
repository at ROOT, and have it load the dependencies of the system NAME,
take a snapshot, and then load NAME (MODE :LOAD) or run its test operation
(MODE :TEST). The process first loads each of DEFINITION-FILES, for systems
that live outside the source registry. Return the LOAD-OBSERVATION.

The process runs scripts/boundary-probe.lisp, with its input from the null
device. NAME and the paths reach it as command-line arguments, never inside
a Lisp form. When TIME-LIMIT seconds pass first, the process is killed and
the observation has the status +PROBE-KILLED-STATUS+. When the status is
not 0, the process's standard output and standard error are passed on to
*ERROR-OUTPUT*; otherwise nothing is printed."
  (check-type root pathname)
  (check-type name string)
  (check-type mode (member :load :test))
  (check-type definition-files list)
  (check-type time-limit (real (0)))
  (let ((root (uiop:truenamize root)))
    (uiop:with-temporary-file (:pathname output)
      (uiop:with-temporary-file (:pathname errors)
        (uiop:with-temporary-file (:pathname printed)
          (let* ((process (uiop:launch-program
                           (probe-command root name mode output definition-files)
                           :input nil
                           :output printed :if-output-exists :supersede
                           :error-output errors :if-error-output-exists :supersede))
                 (status (wait-or-kill! process time-limit))
                 (plist (and status (read-probe-output output)))
                 (observation (probe-observation name mode (or status +probe-killed-status+) plist)))
            (unless (zerop (load-observation-status observation))
              (pass-on-probe-errors!
               name mode (load-observation-status observation)
               (cond ((null status)
                      (format nil "killed when it passed its time limit of ~D seconds" time-limit))
                     ((and (zerop status) (null plist))
                      "it exited 0 but wrote no observation"))
               printed errors))
            observation))))))

(defun report-boundary-findings! (findings system-count observed-count root)
  "Report the boundary checks of the repository at ROOT, which found
FINDINGS among SYSTEM-COUNT project systems and observed OBSERVED-COUNT of
them in a fresh process. Return the exit status: 1 after printing each
finding to *ERROR-OUTPUT*, or when there was no system to check; otherwise
0 after printing one summary line to *STANDARD-OUTPUT*."
  (dolist (finding findings)
    (format *error-output* "~&check-boundaries: ~A~%" (boundary-finding-text finding)))
  (cond (findings 1)
        ((zerop system-count)
         (format *error-output* "~&check-boundaries: found no project system under ~A~%" root)
         1)
        (t (format t "~&check-boundaries: ~D project system~:P pass the layout and dependency ~
                      checks; ~D observed in a fresh process~%"
                   system-count observed-count)
           0)))

(defun aggregated-test-systems ()
  "The names of the systems whose test operation konbini.product/tests
runs: the systems that the aggregate's test operation depends on the test
operation of. The empty list when there is no such system."
  (let ((aggregate (find-system-quietly "konbini.product/tests"))
        (test-op (asdf:make-operation 'asdf:test-op)))
    (if aggregate
        (mappend (lambda (entry)
                   (ematch entry
                     ((cons operation systems)
                      (if (eq (if (symbolp operation) operation (type-of operation))
                              'asdf:test-op)
                          (mappend (lambda (system)
                                     (if (typep system 'asdf:component)
                                         (list (asdf:component-name system))
                                         (dependency-names system)))
                                   systems)
                          '()))))
                 (asdf:component-depends-on test-op aggregate))
        '())))

(defun external-dependencies (name)
  "The names the registered or findable system NAME depends on directly, or
the empty list when ASDF knows no such system."
  (let ((system (find-system-quietly name)))
    (if system (direct-dependencies system) '())))

(defun boundary-findings (root observe &key (external #'external-dependencies))
  "Every boundary check on the repository at ROOT, a truename. OBSERVE is a
function of a system name and a mode that returns the LOAD-OBSERVATION of
that system; it is called once for each entry of the load plan, in order.
EXTERNAL is the function BINARY-FINDINGS asks for the systems that are not
the project's.
Return three values: the BOUNDARY-FINDINGs, the number of project systems,
each name counted once, and the number of systems observed."
  (let* ((facts (system-facts root))
         (plan (load-plan facts)))
    (values (append (layout-findings facts (definition-files root) root)
                    (dependency-findings facts)
                    (binary-findings facts external)
                    (aggregation-findings facts (aggregated-test-systems))
                    (mappend (lambda (entry)
                               (ematch entry
                                 ((list (and name (type string)) mode)
                                  (load-findings (funcall observe name mode)))))
                             plan))
            (length (remove-duplicates (mapcar #'system-fact-name facts) :test #'string=))
            (length plan))))

(defun boundary-command! (root)
  "Run every boundary check on the repository at ROOT, a directory
pathname. Return the process exit status: 0 when there is no finding,
otherwise 1 after printing each finding to *ERROR-OUTPUT*."
  (check-type root pathname)
  (let ((root (uiop:truenamize root)))
    (multiple-value-bind (findings system-count observed-count)
        (boundary-findings root (lambda (name mode) (observe-load! root name mode)))
      (report-boundary-findings! findings system-count observed-count root))))
