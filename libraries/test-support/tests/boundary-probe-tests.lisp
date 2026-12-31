(in-package #:konbini.lib.test-support.tests)

;;; The reading side of the boundary checks. OBSERVE-LOAD! starts a fresh
;;; sealed SBCL for each observation, so the process tests below are few
;;; and each that observes a fixture's successful load asserts on every
;;; measurement of its observation, the empty ones included.
;;;
;;; A negative fixture never lives in the repository as an .asd file: the
;;; source registry would find it. Each is written into a temporary
;;; directory and reaches the child through :DEFINITION-FILES. Its names
;;; begin konbini.service.probe- or konbini.lib.probe-, which no real system
;;; uses.

(defun repository-root ()
  "The directory of the repository these tests run in."
  (asdf:system-relative-pathname "konbini.lib.test-support" "../../"))

(defun call-with-probe-fixtures (files function)
  "Write FILES, a list of (RELATIVE-PATH . CONTENT) pairs of strings, into a
fresh temporary directory and call FUNCTION with that directory's truename.
Afterwards delete the directory and the fasls a child process compiled from
it, and forget every system this image registered from it."
  (uiop:with-temporary-file (:pathname marker)
    (let ((directory (uiop:parse-native-namestring
                      (concatenate 'string (uiop:native-namestring marker) ".d")
                      :ensure-directory t)))
      (unwind-protect
           (progn
             (dolist (file files)
               (let ((path (merge-pathnames (car file) directory)))
                 (ensure-directories-exist path)
                 (alexandria:write-string-into-file (cdr file) path)))
             (funcall function (truename directory)))
        (dolist (name (asdf:registered-systems))
          (let* ((system (asdf:registered-system name))
                 (file (and system (asdf:system-source-file system))))
            (when (and file (uiop:subpathp file directory))
              (asdf:clear-system name))))
        (dolist (tree (list directory (asdf:apply-output-translations directory)))
          (uiop:delete-directory-tree tree :validate (lambda (path)
                                                       (search ".d/" (namestring path)))
                                           :if-does-not-exist :ignore))))))

(defun observe-fixture (files name &rest options &key (mode :load) &allow-other-keys)
  "The LOAD-OBSERVATION of the fixture system NAME in MODE, from a fresh
process that loads the .asd files among FILES, which are written as for
CALL-WITH-PROBE-FIXTURES. The other OPTIONS go to OBSERVE-LOAD!."
  (call-with-probe-fixtures
   files
   (lambda (directory)
     (apply #'observe-load! (repository-root) name mode
            :definition-files
            (mapcar (lambda (file) (merge-pathnames (car file) directory))
                    (remove-if-not (lambda (file)
                                     (string= "asd" (pathname-type (car file))))
                                   files))
            (alexandria:remove-from-plist options :mode)))))

(defun observe-fixture-quoting-errors (files name &rest options)
  "OBSERVE-FIXTURE of FILES, NAME and OPTIONS, and what it printed to
*ERROR-OUTPUT*, as two values."
  (let* ((errors (make-string-output-stream))
         (observation (let ((*error-output* errors))
                        (apply #'observe-fixture files name options))))
    (values observation (get-output-stream-string errors))))

(defun fixture-definition (name file &rest depends-on)
  "The text of an .asd file that defines the system NAME, with one source
file FILE and the dependencies DEPENDS-ON."
  (format nil "(defsystem ~S :depends-on ~S :components ((:file ~S)))"
          name depends-on file))

(define-test observe-load-sees-a-thread-the-load-left-running
  (multiple-value-bind (observation errors)
      (observe-fixture-quoting-errors
       (list (cons "konbini.service.probe-thread.asd"
                   (fixture-definition "konbini.service.probe-thread" "main"))
             (cons "main.lisp"
                   "(sb-thread:make-thread (lambda () (sleep 600)) :name \"probe sleeper\")"))
       "konbini.service.probe-thread")
    (is = 0 (load-observation-status observation))
    ;; A probe that succeeded passes nothing on.
    (is string= "" errors)
    (is equal '("probe sleeper") (load-observation-threads observation))
    (is equal '() (load-observation-descriptors observation))
    (is equal '() (load-observation-changed-globals observation))
    (is equal '() (load-observation-packages observation))
    (is equal '("konbini.service.probe-thread") (load-observation-loaded-systems observation))))

(define-test observe-load-sees-a-descriptor-the-load-left-open
  ;; One file is left open by the source, while ASDF still holds the fasl
  ;; open, and one by the system's load operation, after the fasl is
  ;; closed. The second takes the lowest free descriptor: the number that
  ;; listing /proc/self/fd took at the snapshot. Only then would a probe
  ;; that counted the listing's own descriptor report one too many.
  (call-with-probe-fixtures
   (list (cons "by-source.txt" "held open") (cons "by-operation.txt" "held open"))
   (lambda (data)
     (let* ((by-source (uiop:native-namestring (merge-pathnames "by-source.txt" data)))
            (by-operation (uiop:native-namestring (merge-pathnames "by-operation.txt" data)))
            (observation
              (observe-fixture
               (list (cons "konbini.service.probe-file.asd"
                           (format nil "(defsystem \"konbini.service.probe-file\"
  :components ((:file \"main\"))
  :perform (load-op :after (operation component)
             (defparameter cl-user::*probe-held-by-operation* (open ~S))))"
                                   by-operation))
                     (cons "main.lisp"
                           (format nil "(defvar cl-user::*probe-held-by-source* (open ~S))"
                                   by-source)))
               "konbini.service.probe-file")))
       (is = 0 (load-observation-status observation))
       (is equal (list by-operation by-source) (load-observation-descriptors observation))
       (is equal '() (load-observation-threads observation))
       (is equal '() (load-observation-changed-globals observation))))))

(define-test observe-load-sees-a-foreign-library-the-load-opened
  ;; libargon2 is a pinned library of the container, and nothing the fixture
  ;; depends on opens it.
  (let ((observation
          (observe-fixture
           (list (cons "konbini.service.probe-foreign.asd"
                       (fixture-definition "konbini.service.probe-foreign" "main" "cffi"))
                 (cons "main.lisp" "(cffi:load-foreign-library \"libargon2.so.1\")"))
           "konbini.service.probe-foreign")))
    (is = 0 (load-observation-status observation))
    (is equal '("libargon2.so.1") (load-observation-foreign-libraries observation))
    (is equal '() (load-observation-threads observation))
    (is equal '() (load-observation-descriptors observation))
    (is equal '() (load-observation-changed-globals observation))
    (is equal '((:opens-foreign-library "konbini.service.probe-foreign"))
        (findings-of (load-findings observation)))))

(defparameter *probe-a-files*
  (list (cons "a/konbini.service.probe-a.asd"
              (fixture-definition "konbini.service.probe-a" "a"))
        (cons "a/a.lisp"
              "(defpackage #:konbini.service.probe-a
  (:use #:common-lisp)
  (:export #:thing))
(in-package #:konbini.service.probe-a)
(defvar *items* (list 1 2))
(defvar *tail* (list 1 2))
(defvar *setting* 1)
(defvar *table* (make-hash-table))
(defvar *queue* (make-array 2 :adjustable t :fill-pointer 0))
(defvar *untouched* (list 1))
(defvar *declared*)
(defvar *gone* 1)
(defun thing () :thing)
(defun helper () :helper)"))
  "Fixture A: a service whose package has globals for fixture B to change,
and a symbol for fixture X to export.")

(define-test observe-load-sees-globals-another-system-changed
  ;; A library's globals are project globals too, and a loaded library is
  ;; a loaded project system.
  (let ((observation
          (observe-fixture
           (list* (cons "b/konbini.service.probe-b.asd"
                        (fixture-definition "konbini.service.probe-b" "b"
                                            "konbini.service.probe-a" "konbini.lib.probe-l"))
                  (cons "b/b.lisp"
                        "(push 3 konbini.service.probe-a::*items*)
(nconc konbini.service.probe-a::*tail* (list 3))
(setf konbini.service.probe-a::*setting* 2)
(setf (gethash :key konbini.service.probe-a::*table*) 1)
(vector-push-extend 1 konbini.service.probe-a::*queue*)
(setf konbini.service.probe-a::*declared* :now-bound)
(makunbound 'konbini.service.probe-a::*gone*)
(incf konbini.lib.probe-l::*count*)")
                  (cons "l/konbini.lib.probe-l.asd" (fixture-definition "konbini.lib.probe-l" "l"))
                  (cons "l/l.lisp"
                        "(defpackage #:konbini.lib.probe-l (:use #:common-lisp))
(in-package #:konbini.lib.probe-l)
(defvar *count* 0)")
                  *probe-a-files*)
           "konbini.service.probe-b")))
    (is = 0 (load-observation-status observation))
    (is equal '("KONBINI.LIB.PROBE-L::*COUNT*"
                "KONBINI.SERVICE.PROBE-A::*DECLARED*"
                "KONBINI.SERVICE.PROBE-A::*GONE*"
                "KONBINI.SERVICE.PROBE-A::*ITEMS*"
                "KONBINI.SERVICE.PROBE-A::*QUEUE*"
                "KONBINI.SERVICE.PROBE-A::*SETTING*"
                "KONBINI.SERVICE.PROBE-A::*TABLE*"
                "KONBINI.SERVICE.PROBE-A::*TAIL*")
        (load-observation-changed-globals observation))
    ;; A's package was made before the snapshot; B makes none.
    (is equal '() (load-observation-packages observation))
    (is equal '("konbini.lib.probe-l" "konbini.service.probe-a" "konbini.service.probe-b")
        (load-observation-loaded-systems observation))))

(define-test observe-load-runs-nothing-of-another-system-after-the-snapshot
  ;; Two systems of the shared library take the same source file, so they
  ;; write the same fasl, as serapeum/iter and serapeum/defining-types do
  ;; with unlocked.lisp. The second writes it again a second later, after
  ;; the first was loaded: slow.lisp sleeps while it compiles. If the step
  ;; after the snapshot planned the dependencies again, ASDF would take the
  ;; first system's load for out of date and load shared.lisp again, which
  ;; changes *LOADS*.
  (let ((observation
          (observe-fixture
           (list (cons "shared/konbini.lib.probe-shared.asd"
                       "(defsystem \"konbini.lib.probe-shared\" :components ((:file \"shared\")))
(defsystem \"konbini.lib.probe-shared/again\"
  :depends-on (\"konbini.lib.probe-shared\")
  :serial t
  :components ((:file \"slow\") (:file \"shared\")))")
                 (cons "shared/shared.lisp"
                       "(defpackage #:konbini.lib.probe-shared (:use #:common-lisp))
(in-package #:konbini.lib.probe-shared)
(defparameter *loads* (list :loaded))")
                 (cons "shared/slow.lisp" "(eval-when (:compile-toplevel) (sleep 1.1))")
                 (cons "steady/konbini.service.probe-steady.asd"
                       (fixture-definition "konbini.service.probe-steady" "main"
                                           "konbini.lib.probe-shared/again"))
                 (cons "steady/main.lisp"
                       "(defpackage #:konbini.service.probe-steady (:use #:common-lisp))"))
           "konbini.service.probe-steady")))
    (is = 0 (load-observation-status observation))
    (is equal '() (load-observation-changed-globals observation))
    (is equal '("KONBINI.SERVICE.PROBE-STEADY")
        (mapcar #'package-fact-name (load-observation-packages observation)))
    (is equal '() (load-observation-threads observation))
    (is equal '() (load-observation-descriptors observation))
    (is equal '("konbini.lib.probe-shared" "konbini.lib.probe-shared/again"
                "konbini.service.probe-steady")
        (load-observation-loaded-systems observation))))

(defun package-fact-fields (fact)
  "The four fields of the PACKAGE-FACT FACT, as a list."
  (list (package-fact-name fact) (package-fact-uses fact)
        (package-fact-imports-from fact) (package-fact-exports-from fact)))

(define-test observe-load-describes-the-packages-the-load-made
  (let ((observation
          (observe-fixture
           (list* (cons "x/konbini.service.probe-x.asd"
                        (fixture-definition "konbini.service.probe-x" "x"
                                            "konbini.service.probe-a"))
                  ;; Exporting an inherited symbol imports it first.
                  (cons "x/x.lisp"
                        "(defpackage #:konbini.service.probe-x.internal
  (:use #:konbini.service.probe-a)
  (:import-from #:common-lisp #:car)
  (:export #:thing))")
                  *probe-a-files*)
           "konbini.service.probe-x")))
    (is = 0 (load-observation-status observation))
    (is equal '(("KONBINI.SERVICE.PROBE-X.INTERNAL"
                 ("KONBINI.SERVICE.PROBE-A")
                 ("COMMON-LISP" "KONBINI.SERVICE.PROBE-A")
                 ("KONBINI.SERVICE.PROBE-A")))
        (mapcar #'package-fact-fields (load-observation-packages observation)))
    (is equal '() (load-observation-changed-globals observation))))

(define-test observe-load-gives-a-nonzero-status-for-a-load-that-signals
  (multiple-value-bind (observation errors)
      (observe-fixture-quoting-errors
       (list (cons "konbini.service.probe-broken.asd"
                   (fixture-definition "konbini.service.probe-broken" "main"))
             (cons "main.lisp"
                   "(error 'simple-error :format-control \"The probe fixture fails to load.\")"))
       "konbini.service.probe-broken")
    (false (zerop (load-observation-status observation)))
    (is equal "konbini.service.probe-broken" (load-observation-system observation))
    (is eq :load (load-observation-mode observation))
    ;; The probe's own standard error is passed on, so a LOAD-FAILED
    ;; finding is more than an exit status.
    (true (search "The probe fixture fails to load." errors))))

(define-test observe-load-runs-the-test-operation-in-test-mode
  (multiple-value-bind (observation errors)
      (observe-fixture-quoting-errors
       (list (cons "konbini.service.probe-tests-fail.asd"
                   "(defsystem \"konbini.service.probe-tests-fail\"
  :perform (test-op (operation component)
             (error 'simple-error :format-control \"The probe fixture's tests fail.\")))"))
       "konbini.service.probe-tests-fail"
       :mode :test)
    (false (zerop (load-observation-status observation)))
    (is eq :test (load-observation-mode observation))
    (true (search "The probe fixture's tests fail." errors))))

;; FL-BND-03: a test framework reports a failed test on standard output, so
;; a probe that discards it leaves a failure with nothing to read.
(define-test observe-load-passes-on-the-standard-output-of-a-failed-probe
  (multiple-value-bind (observation errors)
      (observe-fixture-quoting-errors
       (list (cons "konbini.service.probe-tests-report.asd"
                   "(defsystem \"konbini.service.probe-tests-report\"
  :perform (test-op (operation component)
             (format *standard-output* \"~&The report names the failed test.~%\")
             (finish-output *standard-output*)
             (error 'simple-error :format-control \"The tests failed.\")))"))
       "konbini.service.probe-tests-report"
       :mode :test)
    (false (zerop (load-observation-status observation)))
    (true (search "The report names the failed test." errors))
    (true (search "The tests failed." errors))))

(define-test observe-load-prints-nothing-of-a-probe-that-succeeds
  (multiple-value-bind (observation errors)
      (observe-fixture-quoting-errors
       (list (cons "konbini.service.probe-tests-pass.asd"
                   "(defsystem \"konbini.service.probe-tests-pass\"
  :perform (test-op (operation component)
             (format *standard-output* \"~&A report nobody needs.~%\")))"))
       "konbini.service.probe-tests-pass"
       :mode :test)
    (is = 0 (load-observation-status observation))
    (is equal "" errors)))

(define-test observe-load-kills-a-probe-that-passes-its-time-limit
  (let ((start (get-internal-real-time)))
    (multiple-value-bind (observation errors)
        (observe-fixture-quoting-errors
         (list (cons "konbini.service.probe-sleeper.asd"
                     (fixture-definition "konbini.service.probe-sleeper" "main"))
               (cons "main.lisp" "(sleep 600)"))
         "konbini.service.probe-sleeper"
         :time-limit 2)
      (false (zerop (load-observation-status observation)))
      (true (< (- (get-internal-real-time) start) (* 60 internal-time-units-per-second)))
      (true (search "konbini.service.probe-sleeper" errors))
      (true (search "time limit of 2 seconds" errors)))))

(define-test observe-load-fails-a-probe-that-exits-without-an-observation
  (multiple-value-bind (observation errors)
      (observe-fixture-quoting-errors
       (list (cons "konbini.service.probe-quitter.asd"
                   (fixture-definition "konbini.service.probe-quitter" "main"))
             (cons "main.lisp" "(sb-ext:exit :code 0 :abort t)"))
       "konbini.service.probe-quitter")
    (false (zerop (load-observation-status observation)))
    (is equal '(:load-failed) (rules-of (load-findings observation)))
    (true (search "wrote no observation" errors))))

(define-test observe-load-fails-when-the-descriptors-cannot-be-listed
  ;; The definition file runs in the probe before the snapshot, so it can
  ;; point the probe's descriptor listing at a directory that is not there.
  (multiple-value-bind (observation errors)
      (observe-fixture-quoting-errors
       (list (cons "konbini.service.probe-blind.asd"
                   "(setf boundary-probe::*descriptor-directory* #p\"/no-such-proc/self/fd/\")
(defsystem \"konbini.service.probe-blind\")"))
       "konbini.service.probe-blind")
    (is = 2 (load-observation-status observation))
    (true (search "/no-such-proc/self/fd/" errors))))

(define-test observe-load-of-a-real-service-primary-is-clean
  ;; Later work adds packages and dependencies to the spine services, so
  ;; the real systems are checked for what they must have, not for all
  ;; they have.
  (let ((observation (observe-load! (repository-root) "konbini.service.spine-store" :load)))
    (is = 0 (load-observation-status observation))
    (true (member "KONBINI.SERVICE.SPINE-STORE"
                  (mapcar #'package-fact-name (load-observation-packages observation))
                  :test #'string=))
    (is equal '() (load-observation-threads observation))
    (is equal '() (load-observation-descriptors observation))
    (is equal '() (load-observation-changed-globals observation))
    (true (member "konbini.service.spine-store" (load-observation-loaded-systems observation)
                  :test #'string=))
    (false (member "konbini.app" (load-observation-loaded-systems observation)
                   :test #'string=))))

(define-test observe-test-of-a-real-service-runs-without-the-application
  (let ((observation (observe-load! (repository-root) "konbini.service.spine-store/tests" :test)))
    (is = 0 (load-observation-status observation))
    ;; The packages of a tests system are judged too, so the snapshot comes
    ;; before the system's own files are loaded.
    (true (member "KONBINI.SERVICE.SPINE-STORE.TESTS"
                  (mapcar #'package-fact-name (load-observation-packages observation))
                  :test #'string=))
    (true (member "konbini.service.spine-store/tests"
                  (load-observation-loaded-systems observation) :test #'string=))
    (false (member "konbini.app" (load-observation-loaded-systems observation)
                   :test #'string=))))

(define-test definition-files-are-the-project-asd-files
  (let* ((root (repository-root))
         (files (definition-files root)))
    (is equal (truename (merge-pathnames "konbini.product.asd" root)) (first files))
    (true (member (truename (merge-pathnames "apps/konbini/konbini.app.asd" root)) files
                  :test #'equal))
    (true (member (truename (merge-pathnames "libraries/test-support/konbini.lib.test-support.asd"
                                             root))
                  files :test #'equal))
    (true (every (lambda (file) (string= "asd" (pathname-type file))) files))
    (true (every (lambda (file) (equal file (truename file))) files))
    (false (find-if (lambda (file) (search "/ocicl/" (namestring file))) files))))

(define-test system-facts-reads-the-real-systems
  (let* ((facts (system-facts (repository-root)))
         (names (mapcar #'system-fact-name facts))
         (echo-http (find "konbini.service.spine-echo/http" facts
                          :key #'system-fact-name :test #'string=)))
    (true (member "konbini.app" names :test #'string=))
    (false (member "alexandria" names :test #'string=))
    (is equal (sort (copy-list names) #'string<) names)
    (true echo-http)
    (true (member "konbini.service.spine-echo" (system-fact-depends-on echo-http)
                  :test #'string=))
    (is equal (truename (merge-pathnames
                         "apps/konbini/tests/fixtures/spine-echo/konbini.service.spine-echo.asd"
                         (repository-root)))
        (system-fact-file echo-http))
    (true (member (merge-pathnames "src/http/package.lisp"
                                   (uiop:pathname-directory-pathname (system-fact-file echo-http)))
                  (system-fact-component-files echo-http)
                  :test #'equal))))

(defun stray-definition-findings (stray-directory)
  "The layout and dependency findings, as (RULE SUBJECT) lists, of a
temporary tree in which a definition file under services/STRAY-DIRECTORY/
defines konbini.service.probe-dupe/http a second time, depending on the
application, and the number of facts of that system."
  (call-with-probe-fixtures
   (list (cons "services/probe-dupe/konbini.service.probe-dupe.asd"
               "(defsystem \"konbini.service.probe-dupe\")
(defsystem \"konbini.service.probe-dupe/http\" :depends-on (\"konbini.service.probe-dupe\"))")
         (cons (format nil "services/~A/konbini.service.~:*~A.asd" stray-directory)
               (format nil "(defsystem \"konbini.service.~A\")
(defsystem \"konbini.service.probe-dupe/http\" :depends-on (\"konbini.app\"))"
                       stray-directory)))
   (lambda (root)
     (let ((facts (system-facts root)))
       (values (findings-of (append (layout-findings facts (definition-files root) root)
                                    (dependency-findings facts)))
               (count "konbini.service.probe-dupe/http" facts
                      :key #'system-fact-name :test #'string=))))))

(define-test system-facts-reads-each-definition-of-a-system-defined-twice
  ;; Whichever file the directory order loads last, both definitions are
  ;; judged: "a-stray" sorts before "probe-dupe", "z-stray" after it.
  (dolist (stray '("a-stray" "z-stray"))
    (multiple-value-bind (findings count) (stray-definition-findings stray)
      (is = 2 count)
      (is equal '((:secondary-file "konbini.service.probe-dupe/http")
                  (:service-depends-on-application "konbini.service.probe-dupe/http"))
          findings))))

(define-test system-facts-walks-modules-and-shows-an-escaping-component
  (call-with-probe-fixtures
   '(("libraries/m/konbini.lib.probe-modules.asd"
      . "(defsystem \"konbini.lib.probe-modules\"
  :defsystem-depends-on (\"alexandria\")
  :depends-on ((:feature :sbcl \"serapeum\"))
  :components ((:file \"top\")
               (:module \"inner\" :components ((:file \"deep\") (:static-file \"notes.txt\")))
               (:file \"../escape\")
               (:file \"up\" :pathname #p\"../up-escape.lisp\")))"))
   (lambda (root)
     (let ((facts (system-facts root)))
       (is equal '("konbini.lib.probe-modules") (mapcar #'system-fact-name facts))
       (is equal '("alexandria" "serapeum") (system-fact-depends-on (first facts)))
       (is equal (list (merge-pathnames "libraries/m/top.lisp" root)
                       (merge-pathnames "libraries/m/inner/deep.lisp" root)
                       (merge-pathnames "libraries/m/inner/notes.txt" root)
                       (merge-pathnames "libraries/escape.lisp" root)
                       ;; The reader makes .. in #p"..." an :UP, which
                       ;; neither ASDF nor UIOP:TRUENAMIZE removes when the
                       ;; file does not exist.
                       (merge-pathnames "libraries/up-escape.lisp" root))
           (system-fact-component-files (first facts)))))))

(define-test a-probe-that-wrote-nothing-is-a-failed-observation
  ;; REPORT-BOUNDARY-FINDINGS! and PROBE-OBSERVATION are internal: the
  ;; package does not export them.
  (let ((observation (konbini.lib.test-support::probe-observation "konbini.lib.x" :load 2 '())))
    (is = 2 (load-observation-status observation))
    (is equal '() (load-observation-loaded-systems observation))
    (is equal '() (load-observation-packages observation)))
  ;; Status 0 and no observation: the probe is broken, and an empty
  ;; observation would pass every check. It is a failed load.
  (let ((observation (konbini.lib.test-support::probe-observation "konbini.lib.x" :load 0 '())))
    (false (zerop (load-observation-status observation)))
    (is equal '((:load-failed "konbini.lib.x")) (findings-of (load-findings observation))))
  ;; Anything but the plist the probe writes is refused.
  (fail (konbini.lib.test-support::probe-observation "konbini.lib.x" :load 0 '(:threads ("a"))))
  (fail (konbini.lib.test-support::probe-observation
         "konbini.lib.x" :load 0
         '(:loaded-systems () :packages () :threads (:not-a-string) :descriptors ()
           :changed-globals () :foreign-libraries ()))))

(define-test boundary-findings-are-reported-on-the-error-output
  (let* ((errors (make-string-output-stream))
         (output (make-string-output-stream))
         (status (let ((*error-output* errors)
                       (*standard-output* output))
                   (konbini.lib.test-support::report-boundary-findings!
                    (list (make-boundary-finding :rule :starts-thread :subject "konbini.lib.x"
                                                 :detail "left thread t running"))
                    3 2 #p"/repo/"))))
    (is = 1 status)
    (is string= (format nil "check-boundaries: starts-thread: konbini.lib.x: left thread t running~%")
        (get-output-stream-string errors))
    (is string= "" (get-output-stream-string output)))
  (let* ((errors (make-string-output-stream))
         (output (make-string-output-stream))
         (status (let ((*error-output* errors)
                       (*standard-output* output))
                   (konbini.lib.test-support::report-boundary-findings! '() 3 2 #p"/repo/"))))
    (is = 0 status)
    (is string= "" (get-output-stream-string errors))
    (true (search "3 project systems" (get-output-stream-string output)))))

(define-test boundary-findings-judge-an-observation-of-every-planned-system
  ;; BOUNDARY-FINDINGS is internal. A stand-in observer reports every
  ;; system as failed to load, so each planned system must yield a finding.
  (let* ((root (uiop:truenamize (repository-root)))
         (recorded (make-array 0 :adjustable t :fill-pointer 0))
         (findings (konbini.lib.test-support::boundary-findings
                    root
                    (lambda (name mode)
                      (vector-push-extend (list name mode) recorded)
                      (make-load-observation :system name :mode mode :status 3))
                    :profiles '()))
         (calls (coerce recorded 'list)))
    (is equal (load-plan (system-facts root)) calls)
    (true calls)
    (is equal (sort (mapcar #'first calls) #'string<)
        (sort (remove-duplicates (mapcar #'boundary-finding-subject findings) :test #'string=)
              #'string<))))

(define-test boundary-findings-include-the-layout-and-dependency-findings
  ;; A misplaced service, and a service that depends on it. The stand-in
  ;; observer reports clean loads, so every finding is of the facts.
  (call-with-probe-fixtures
   '(("libraries/probe-lib/konbini.service.probe-placed.asd"
      . "(defsystem \"konbini.service.probe-placed\")")
     ("services/probe-sib/konbini.service.probe-sib.asd"
      . "(defsystem \"konbini.service.probe-sib\" :depends-on (\"konbini.service.probe-placed\"))"))
   (lambda (root)
     (multiple-value-bind (findings system-count observed-count)
         (konbini.lib.test-support::boundary-findings
          root
          (lambda (name mode)
            (make-load-observation :system name :mode mode :loaded-systems (list name))))
       (is equal '((:owner-directory "konbini.service.probe-placed")
                   (:sibling-service "konbini.service.probe-sib"))
           (findings-of findings))
       (is = 2 system-count)
       (is = 2 observed-count)))))

(define-test boundary-findings-include-the-conformance-findings
  ;; Facts read by ASDF from definition files: a suite that depends on an
  ;; agreed utility, and a service whose /http system depends on the suite.
  (call-with-probe-fixtures
   '(("libraries/probe-suite/konbini.lib.probe-suite.asd"
      . "(defsystem \"konbini.lib.probe-suite\")
(defsystem \"konbini.lib.probe-suite/conformance\"
  :depends-on (\"konbini.lib.probe-suite\" \"parachute\" \"alexandria\"))")
     ("services/probe-user/konbini.service.probe-user.asd"
      . "(defsystem \"konbini.service.probe-user\" :depends-on (\"konbini.lib.probe-suite\"))
(defsystem \"konbini.service.probe-user/http\"
  :depends-on (\"konbini.service.probe-user\" \"konbini.lib.probe-suite/conformance\"))"))
   (lambda (root)
     (let ((findings (konbini.lib.test-support::boundary-findings
                      root
                      (lambda (name mode)
                        (make-load-observation :system name :mode mode
                                               :loaded-systems (list name))))))
       (is equal '((:conformance-depends-outside "konbini.lib.probe-suite/conformance")
                   (:conformance-used-outside-tests "konbini.service.probe-user/http"))
           (findings-of findings))
       (is equal "depends on alexandria"
           (boundary-finding-detail (first findings)))))))

(define-test boundary-findings-include-a-tests-system-outside-the-aggregate
  ;; The aggregate is the real konbini.product/tests, which does not run
  ;; this fixture's tests.
  (call-with-probe-fixtures
   '(("services/probe-agg/konbini.service.probe-agg.asd"
      . "(defsystem \"konbini.service.probe-agg\")
(defsystem \"konbini.service.probe-agg/tests\")"))
   (lambda (root)
     (let ((findings (konbini.lib.test-support::boundary-findings
                      root
                      (lambda (name mode)
                        (make-load-observation :system name :mode mode
                                               :loaded-systems (list name))))))
       (is equal '((:test-system-not-aggregated "konbini.service.probe-agg/tests"))
           (findings-of findings))))))

(define-test the-real-aggregate-runs-the-real-test-systems
  (let ((aggregated (konbini.lib.test-support::aggregated-test-systems)))
    (true (member "konbini.lib.test-support/tests" aggregated :test #'string=))
    (true (member "konbini.service.spine-store/tests" aggregated :test #'string=))
    (false (member "konbini.lib.test-support" aggregated :test #'string=))))

(define-test boundary-command-fails-when-it-finds-no-system
  (call-with-probe-fixtures
   '(("plans/readme.txt" . "nothing to check"))
   (lambda (root)
     (multiple-value-bind (status errors) (command-result #'boundary-command! root)
       (is = 1 status)
       (true (search "found no project system" errors))))))

;; The real repository, with alexandria, which the application depends on,
;; answering that it depends on cl-libyaml: a definition file cannot stand in
;; for konbini.app, which this image may hold.
(define-test boundary-findings-include-an-application-that-reaches-cl-libyaml
  (flet ((binary-findings-with (external)
           (only :binary-reaches-libyaml
                 (konbini.lib.test-support::boundary-findings
                  (uiop:truenamize (repository-root))
                  (lambda (name mode)
                    (make-load-observation :system name :mode mode :loaded-systems (list name)))
                  :external external
                  :profiles '()))))
    (is equal '() (binary-findings-with #'konbini.lib.test-support::external-dependencies))
    (is equal '((:binary-reaches-libyaml "konbini.app")
                (:binary-reaches-libyaml "konbini.app/full")
                (:binary-reaches-libyaml "konbini.app/spine"))
        (binary-findings-with
         (lambda (name)
           (if (string= name "alexandria")
               '("cl-libyaml")
               (konbini.lib.test-support::external-dependencies name)))))))
;;; The dependencies a closure follows, read through ASDF, and the profile
;;; checks against a fresh process (CD-01, CD-02, CD-05).

(define-test system-facts-reads-every-dependency-a-closure-follows
  (call-with-probe-fixtures
   '(("libraries/r/konbini.lib.probe-reach.asd"
      . "(defsystem \"konbini.lib.probe-reach\"
  :defsystem-depends-on (\"alexandria\")
  :depends-on (\"serapeum\")
  :weakly-depends-on (\"trivia\")
  :in-order-to ((test-op (test-op \"konbini.lib.probe-reach/tests\"))
                (load-op (load-op \"parachute\")))
  :components ((:module \"m\" :in-order-to ((compile-op (load-op \"chunga\")))
                             :components ())))"))
   (lambda (root)
     (let ((fact (first (system-facts root))))
       (is equal '("alexandria" "chunga" "parachute" "serapeum" "trivia")
           (sort (copy-list (system-fact-reaches fact)) #'string<))
       ;; The other rules still read the declared dependencies alone.
       (is equal '("alexandria" "serapeum") (system-fact-depends-on fact))))))

(define-test the-profile-declarations-are-those-of-the-profile-table
  (is equal '(("konbini.app/spine" "KONBINI.APP.SPINE" "MAKE-SPINE-PROFILE" ())
              ("konbini.app/full" "KONBINI.APP.FULL" "MAKE-FULL-PROFILE" ()))
      (mapcar (lambda (declaration)
                (list (profile-declaration-system declaration)
                      (profile-declaration-package declaration)
                      (profile-declaration-factory declaration)
                      (profile-declaration-build-only declaration)))
              (read-profile-declarations (repository-root))))
  (is equal '()
      (call-with-probe-fixtures '(("plans/readme.txt" . "no table"))
                                #'read-profile-declarations)))

(defun probe-profile-declaration (system)
  (make-profile-declaration :system system
                            :package (string-upcase (substitute #\. #\/ system))
                            :factory "MAKE-PROBE-PROFILE"))

(defun profile-definition (name &rest depends-on)
  "An .asd of the profile system NAME and its source, profile.lisp, a pair of
fixture files under services/probe-profile/."
  (format nil "(defsystem ~S :depends-on ~S :components ((:file \"profile\")))"
          name (cons "konbini.app" depends-on)))

(defun profile-source (name services)
  "The source of the profile system NAME, whose factory MAKE-PROBE-PROFILE
answers a profile of SERVICES, the text of zero or more make-service-spec forms."
  (let ((package (string-upcase (substitute #\. #\/ name))))
    (format nil "(defpackage #:~A (:use #:common-lisp) (:export #:make-probe-profile))
(in-package #:~A)
(defun make-probe-profile ()
  (konbini.app:make-profile :id :probe :services (list ~A)))" package package services)))

(defun service-form (id manifest)
  "A make-service-spec form of the service ID, whose one capability, ID, has the
manifest function MANIFEST, a symbol as text."
  (format nil "(konbini.app:make-service-spec
   :id ~(~S~) :constructor #'identity
   :capabilities (list (konbini.app:make-capability-spec
                        :id ~(~S~) :default-mount \"/api/v1/~(~A~)\"
                        :manifest #'~A :fragment #'~A)))" id id id manifest manifest))

(define-test a-profile-whose-closure-holds-an-unnamed-http-system-is-found
  ;; probe-cap's capability takes its manifest from the primary system, so
  ;; nothing names probe-cap/http; probe-named's takes it from its /http
  ;; system.
  (let ((files
          (list (cons "services/probe-cap/konbini.service.probe-cap.asd"
                      "(defsystem \"konbini.service.probe-cap\" :components ((:file \"cap\")))
(defsystem \"konbini.service.probe-cap/http\" :depends-on (\"konbini.service.probe-cap\")
  :components ((:file \"cap-http\")))")
                (cons "services/probe-cap/cap.lisp"
                      "(defpackage #:konbini.service.probe-cap (:use #:common-lisp) (:export #:manifest))
(in-package #:konbini.service.probe-cap)
(defun manifest () (list :operations '()))")
                (cons "services/probe-cap/cap-http.lisp"
                      "(defpackage #:konbini.service.probe-cap.http (:use #:common-lisp))")
                (cons "services/probe-named/konbini.service.probe-named.asd"
                      "(defsystem \"konbini.service.probe-named\")
(defsystem \"konbini.service.probe-named/http\" :components ((:file \"named-http\")))")
                (cons "services/probe-named/named-http.lisp"
                      "(defpackage #:konbini.service.probe-named.http (:use #:common-lisp) (:export #:manifest))
(in-package #:konbini.service.probe-named.http)
(defun manifest () (list :operations '()))")
                (cons "services/probe-profile/konbini.service.probe-profile.asd"
                      (profile-definition "konbini.service.probe-profile"
                                          "konbini.service.probe-cap/http"
                                          "konbini.service.probe-named/http"))
                (cons "services/probe-profile/profile.lisp"
                      (profile-source
                       "konbini.service.probe-profile"
                       (format nil "~A ~A"
                               (service-form :cap "konbini.service.probe-cap:manifest")
                               (service-form :named "konbini.service.probe-named.http:manifest")))))))
    (call-with-probe-fixtures
     files
     (lambda (root)
       (let* ((definitions (mapcar (lambda (file) (merge-pathnames (car file) root))
                                   (remove-if-not (lambda (file)
                                                    (string= "asd" (pathname-type (car file))))
                                                  files)))
              (findings (konbini.lib.test-support::boundary-findings
                         root
                         (lambda (name mode)
                           (make-load-observation :system name :mode mode
                                                  :loaded-systems (list name)))
                         :profiles (list (probe-profile-declaration "konbini.service.probe-profile"))
                         :observe-profile (lambda (declaration providers)
                                            (observe-profile! (repository-root) declaration providers
                                                              :definition-files definitions)))))
         (is equal '((:provider-not-represented "konbini.service.probe-profile"))
             (only :provider-not-represented findings))
         (is equal '() (only :load-failed findings))
         (is equal '() (only :load-changes-router findings))
         (let ((finding (find :provider-not-represented findings :key #'boundary-finding-rule)))
           (true (and finding (search "konbini.service.probe-cap/http"
                                      (boundary-finding-detail finding))))))))))

(defun observe-router-changes (source)
  "The PROFILE-OBSERVATION of a profile whose one provider,
konbini.service.probe-reg/http, has the source SOURCE, and whose profile value
has no service."
  (let ((files (list (cons "services/probe-reg/konbini.service.probe-reg.asd"
                           "(defsystem \"konbini.service.probe-reg\")
(defsystem \"konbini.service.probe-reg/http\" :components ((:file \"reg\")))")
                     (cons "services/probe-reg/reg.lisp" source)
                     (cons "services/probe-profile/konbini.service.probe-profile.asd"
                           (profile-definition "konbini.service.probe-profile"
                                               "konbini.service.probe-reg/http"))
                     (cons "services/probe-profile/profile.lisp"
                           (profile-source "konbini.service.probe-profile" "")))))
    (call-with-probe-fixtures
     files
     (lambda (root)
       (observe-profile! (repository-root)
                         (probe-profile-declaration "konbini.service.probe-profile")
                         '("konbini.service.probe-reg/http")
                         :definition-files
                         (mapcar (lambda (file) (merge-pathnames (car file) root))
                                 (remove-if-not (lambda (file)
                                                  (string= "asd" (pathname-type (car file))))
                                                files)))))))

(define-test observe-profile-sees-a-route-registered-at-load
  ;; FL-BND-02's ways to register, each into something a router reads: a new
  ;; list, a change in place, a function of the router replaced, and a method
  ;; on the server's dispatch.
  (dolist (case '(("KONBINI.APP::*OPERATIONAL-ROUTES* value"
                   "(let ((routes (find-symbol \"*OPERATIONAL-ROUTES*\" \"KONBINI.APP\")))
  (setf (symbol-value routes)
        (append (symbol-value routes) (list (list :get \"/probe\" \"probe.x\" :health)))))")
                  ("KONBINI.APP::*OPERATIONAL-ROUTES* value"
                   "(setf (second (first (symbol-value
                        (find-symbol \"*OPERATIONAL-ROUTES*\" \"KONBINI.APP\"))))
      \"/probe\")")
                  ("KONBINI.LIB.HTTP::FIND-ROUTE function"
                   "(let* ((name (find-symbol \"FIND-ROUTE\" \"KONBINI.LIB.HTTP\"))
       (found (fdefinition name)))
  (setf (fdefinition name) (lambda (&rest arguments) (apply found arguments))))")
                  ("HUNCHENTOOT:ACCEPTOR-DISPATCH-REQUEST methods"
                   "(defclass cl-user::probe-acceptor () ())
(defmethod hunchentoot:acceptor-dispatch-request ((acceptor cl-user::probe-acceptor) request)
  (declare (ignore request))
  nil)")))
    (destructuring-bind (place source) case
      (let ((observation (observe-router-changes source)))
        (is = 0 (profile-observation-status observation))
        (is equal (list (list "konbini.service.probe-reg/http" place))
            (profile-observation-router-changes observation))))))

(define-test observe-profile-of-a-provider-that-registers-nothing-is-clean
  (let ((observation (observe-router-changes
                      "(defpackage #:konbini.service.probe-reg.http (:use #:common-lisp))
(in-package #:konbini.service.probe-reg.http)
(defvar *own* (list 1))")))
    (is = 0 (profile-observation-status observation))
    (is equal '() (profile-observation-router-changes observation))
    (is equal '() (profile-observation-manifest-packages observation))))

(define-test observe-profile-of-the-real-profiles-is-clean
  (is = 2 (length (read-profile-declarations (repository-root))))
  (dolist (declaration (read-profile-declarations (repository-root)))
    (let ((observation (observe-profile!
                        (repository-root) declaration
                        (provider-systems (system-facts (repository-root))
                                          (profile-declaration-system declaration)
                                          #'konbini.lib.test-support::external-dependencies))))
      (is = 0 (profile-observation-status observation))
      (is equal '() (profile-observation-router-changes observation))
      (true (profile-observation-manifest-packages observation)))))

(define-test boundary-findings-include-the-closure-findings
  (call-with-probe-fixtures
   '(("services/probe-alone/konbini.service.probe-alone.asd"
      . "(defsystem \"konbini.service.probe-alone\")
(defsystem \"konbini.service.probe-alone/standalone\" :weakly-depends-on (\"parachute\"))"))
   (lambda (root)
     (let ((findings (konbini.lib.test-support::boundary-findings
                      root
                      (lambda (name mode)
                        (make-load-observation :system name :mode mode
                                               :loaded-systems (list name))))))
       (is equal '((:closure-holds-test-code "konbini.service.probe-alone/standalone"))
           (only :closure-holds-test-code findings))))))

(define-test boundary-findings-judge-the-profiles-of-the-table-in-a-process
  (flet ((quiet (name mode)
           (make-load-observation :system name :mode mode :loaded-systems (list name))))
    (let ((seen '()))
      (konbini.lib.test-support::boundary-findings
       (uiop:truenamize (repository-root)) #'quiet
       :observe-profile (lambda (declaration providers)
                          (push (list (profile-declaration-system declaration)
                                      (and providers t))
                                seen)
                          (make-profile-observation
                           :system (profile-declaration-system declaration))))
      (is equal '(("konbini.app/spine" t) ("konbini.app/full" t)) (reverse seen)))
    ;; Without a stand-in, each profile is observed in a process of its own,
    ;; which fails for a system that is not there.
    (let ((findings (let ((*error-output* (make-broadcast-stream)))
                      (konbini.lib.test-support::boundary-findings
                       (uiop:truenamize (repository-root)) #'quiet
                       :profiles (list (probe-profile-declaration
                                        "konbini.service.probe-absent"))))))
      (is equal '((:load-failed "konbini.service.probe-absent"))
          (only :load-failed findings)))))

(defun build-script-facets ()
  "The facets that scripts/build.lisp refuses in a loaded system, read from
the script without running it, or NIL when it names none."
  (with-open-file (stream (merge-pathnames "scripts/build.lisp" (repository-root)))
    (let ((*read-eval* nil)
          (*package* (find-package "KONBINI.LIB.TEST-SUPPORT.TESTS")))
      (nlet next ()
        (let ((form (read stream nil :end)))
          (cond ((eq form :end) nil)
                ((and (consp form) (consp (rest form)) (symbolp (second form))
                      (string= "*TEST-ONLY-FACETS*" (symbol-name (second form))))
                 (second (third form)))
                (t (next))))))))

(define-test the-build-refuses-the-facets-the-closure-rule-refuses
  (is equal konbini.lib.test-support::+test-only-facets+ (build-script-facets)))
