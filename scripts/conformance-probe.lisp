;;; The child side of the conformance lint behind `make lint` (ADR 0002,
;;; "Conformance checks", bullets 2 and 4). CONFORMANCE-LINT-COMMAND! in
;;; konbini.lib.test-support starts a fresh sealed SBCL, as OBSERVE-LOAD!
;;; does for the boundary checks, that loads this file:
;;;
;;;   scripts/sbcl-sealed.sh --non-interactive --load scripts/conformance-probe.lisp \
;;;     --end-toplevel-options OUTPUT TESTS [SUITE...] [-- DEFINITION-FILE...]
;;;
;;; TESTS is the name of a /tests system, or - for none. Each SUITE is the
;;; name of a /conformance system. The probe loads each DEFINITION-FILE, for
;;; systems outside the source registry; konbini.lib.test-support; each SUITE,
;;; whose groups it asks (SUITE-GROUPS of the package that mirrors the
;;; system's name); then every dependency of TESTS. It then records the runs
;;; of every package (CONFORMANCE-RUN-RECORDS), loads TESTS, and records them
;;; again. The runs that the load added, in whatever package, are the
;;; service's: a run that a dependency made is older and is not. It writes one
;;; plist to OUTPUT:
;;;
;;;   (:suites ((SUITE (GROUP-NAME CASE-NAME ...) ...) ...)
;;;    :invalid ((SUITE REASON) ...)
;;;    :runs ((SERVICE GROUP ADAPTER PACKAGE (CASE-NAME ...)) ...))
;;;
;;; all strings, :RUNS sorted. The exit status is 0 when it wrote the plist, 1
;;; when something did not load or signalled an error, and 2, after a usage
;;; message, for a wrong command line. Each failure is explained on standard
;;; error and names the system that failed. The arguments arrive as strings
;;; and are never read as Lisp.

(defpackage #:conformance-probe
  (:documentation "The child side of the conformance lint: see the head of
scripts/conformance-probe.lisp. Its name does not begin KONBINI.")
  (:use #:common-lisp))

(in-package #:conformance-probe)

(defvar *step* "starting"
  "What the probe is doing, for the message of an error.")

(defun test-support-function (name)
  "The function NAME of konbini.lib.test-support, which this process has
loaded by now."
  (symbol-function (find-symbol name "KONBINI.LIB.TEST-SUPPORT")))

(defun suite-package-name (system)
  "The name of the package of the suite SYSTEM: the system's name in upper
case, with each slash a dot."
  (substitute #\. #\/ (string-upcase system)))

(defun suite-entry (system)
  "Two values: the list (SYSTEM (GROUP-NAME CASE-NAME ...) ...) of the groups
SYSTEM's suite names, or NIL when the suite is invalid; and the list (SYSTEM
REASON), REASON a lowercase string, or NIL when it is valid."
  (let ((invalid-type (find-symbol "CONFORMANCE-SUITE-INVALID" "KONBINI.LIB.TEST-SUPPORT")))
    (handler-case
        (values (cons system (funcall (test-support-function "SUITE-GROUPS")
                                      (suite-package-name system)))
                nil)
      (error (condition)
        (if (typep condition invalid-type)
            (values nil
                    (list system
                          (string-downcase
                           (symbol-name (funcall (test-support-function
                                                  "CONFORMANCE-SUITE-INVALID-REASON")
                                                 condition)))))
            (error condition))))))

(defun record-list (record)
  "The list (SERVICE GROUP ADAPTER PACKAGE (CASE-NAME ...)) of RECORD, a
CONFORMANCE-RUN."
  (flet ((field (name) (funcall (test-support-function name) record)))
    (list (field "CONFORMANCE-RUN-SERVICE") (field "CONFORMANCE-RUN-GROUP")
          (field "CONFORMANCE-RUN-ADAPTER") (field "CONFORMANCE-RUN-PACKAGE-NAME")
          (field "CONFORMANCE-RUN-CASE-NAMES"))))

(defun all-records ()
  "The record lists of the runs of every package now, in a fresh list."
  (mapcan (lambda (package)
            (mapcar #'record-list
                    (funcall (test-support-function "CONFORMANCE-RUN-RECORDS") package)))
          (list-all-packages)))

(defun records-added-since (before)
  "The record lists of ALL-RECORDS now that BEFORE, a list of record lists, does
not hold, sorted. BEFORE is turned into a hash table: it is not searched."
  (let ((known (make-hash-table :test 'equal)))
    (dolist (record before)
      (setf (gethash record known) t))
    (sort (remove-if (lambda (record) (gethash record known)) (all-records))
          (lambda (left right) (string< (prin1-to-string left) (prin1-to-string right))))))

(defun probe! (output tests suites definition-files)
  "Do what the head of this file says and write the plist to OUTPUT."
  (setf *step* "loading the definition files")
  (dolist (file definition-files)
    (asdf:load-asd (uiop:parse-native-namestring file)))
  (setf *step* "loading konbini.lib.test-support")
  (asdf:load-system "konbini.lib.test-support")
  (let ((entries (mapcar (lambda (suite)
                           (setf *step* (format nil "loading the suite ~A" suite))
                           (asdf:load-system suite)
                           (setf *step* (format nil "asking the groups of the suite ~A" suite))
                           (multiple-value-list (suite-entry suite)))
                         suites))
        (runs (if (string= tests "-")
                  '()
                  (progn
                    (setf *step* (format nil "loading the dependencies of ~A" tests))
                    (asdf:operate 'asdf:prepare-op tests)
                    (let ((before (all-records)))
                      (setf *step* (format nil "loading the tests system ~A" tests))
                      (asdf:load-system tests :force-not t)
                      (records-added-since before))))))
    (setf *step* "writing the plist")
    (with-open-file (stream output :direction :output
                                   :if-exists :supersede :if-does-not-exist :create)
      (with-standard-io-syntax
        (prin1 (list :suites (remove nil (mapcar #'first entries))
                     :invalid (remove nil (mapcar #'second entries))
                     :runs runs)
               stream)
        (terpri stream)))))

(defun main! (arguments)
  "Run the probe on ARGUMENTS, the command line, and return the exit status."
  (if (and (consp arguments) (consp (rest arguments)))
      (destructuring-bind (output tests &rest more) arguments
        (let* ((split (position "--" more :test #'string=))
               (suites (subseq more 0 split))
               (definition-files (and split (subseq more (1+ split)))))
          (handler-case (progn (probe! (uiop:parse-native-namestring output) tests suites
                                       definition-files)
                               0)
            (error (condition)
              (format *error-output* "~&conformance-probe: ~A (~A): ~A~%" *step* tests condition)
              1))))
      (progn
        (format *error-output*
                "~&usage: conformance-probe OUTPUT TESTS [SUITE...] [-- DEFINITION-FILE...]~%")
        2)))

(let ((status (main! (uiop:command-line-arguments))))
  (finish-output *standard-output*)
  (finish-output *error-output*)
  (sb-ext:exit :code status :abort t))
