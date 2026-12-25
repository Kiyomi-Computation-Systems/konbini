(in-package #:konbini.lib.test-support)

;;;; The conformance group and run protocol (ADR 0018, "Conformance suites";
;;;; ADR 0002, "Shared-library conformance secondary system").
;;;;
;;;; A library's /conformance system makes /groups/: immutable values that
;;;; hold named cases. A case is a function of one argument, the adapter the
;;;; consuming service supplies, and answers a list of findings, strings that
;;;; each say what was wrong. A service's /tests system creates the Parachute
;;;; test of one group and one adapter with DEFINE-CONFORMANCE-RUN. That test
;;;; is a CONFORMANCE-RUN-TEST, so the runs of a package can be listed from
;;;; Parachute's index without running a test (CONFORMANCE-RUNS). No global
;;;; of ours holds them: a /tests system that loads changes none.
;;;;
;;;; The adapter form of a run is evaluated once for each run of its test, never
;;;; at load, and every case of the run is given that one adapter. A suite whose
;;;; cases change stored state takes a factory in its adapter and makes what it
;;;; needs for each case. The name of a run's test is made here, and the case
;;;; names are the group's data (ADR 0002: "the names of the tests each group
;;;; creates for one run").
;;;;
;;;; A suite depends only on its library, konbini.lib.sqlite, Parachute and
;;;; this system, so nothing here uses a library the suite may not have.

;;; Conditions

(define-condition conformance-group-invalid (error)
  ((reason :initarg :reason :reader conformance-group-invalid-reason))
  (:report (lambda (condition stream)
             (format stream "A conformance group was refused: ~(~A~)."
                     (conformance-group-invalid-reason condition))))
  (:documentation "MAKE-CONFORMANCE-GROUP was given a name or case names it
refuses. REASON is :EMPTY-GROUP-NAME, :EMPTY-CASE-NAME or
:DUPLICATE-CASE-NAME. The report prints the reason and no name."))

(define-condition conformance-form-invalid (error)
  ((reason :initarg :reason :reader conformance-form-invalid-reason))
  (:report (lambda (condition stream)
             (format stream "A DEFINE-CONFORMANCE-RUN form was refused: ~(~A~) is missing or is ~
                             not as described."
                     (conformance-form-invalid-reason condition))))
  (:documentation "A DEFINE-CONFORMANCE-RUN form lacks a literal, non-empty
string for :SERVICE or :ADAPTER-LABEL, or lacks :ADAPTER. REASON is :SERVICE,
:ADAPTER-LABEL or :ADAPTER."))

;;; The group

(defun %string-list? (value)
  "True when VALUE is a proper list, possibly empty, of strings. A dotted or a
circular list is not."
  (labels ((walk (slow fast)
             (cond ((null fast) t)
                   ((not (consp fast)) nil)
                   ((not (stringp (car fast))) nil)
                   (t (let ((next (cdr fast)))
                        (cond ((null next) t)
                              ((not (consp next)) nil)
                              ((not (stringp (car next))) nil)
                              (t (let ((slow (cdr slow))
                                       (fast (cdr next)))
                                   (if (and (consp fast) (eq slow fast))
                                       nil
                                       (walk slow fast))))))))))
    (walk value value)))

(defun %case-list? (value)
  "True when VALUE is a proper list of conses (NAME . FUNCTION), NAME a string
and FUNCTION a function."
  (labels ((walk (remaining)
             (cond ((null remaining) t)
                   ((not (consp remaining)) nil)
                   ((not (consp (car remaining))) nil)
                   ((not (stringp (car (car remaining)))) nil)
                   ((not (functionp (cdr (car remaining)))) nil)
                   (t (walk (cdr remaining))))))
    ;; a circular list has no end: bound the walk by the length first
    (and (listp value)
         (handler-case (list-length value)
           (type-error () nil))
         (walk value))))

(defstruct (conformance-group (:constructor %make-conformance-group (%name %documentation %cases))
                              (:copier nil)
                              (:predicate conformance-group?))
  "A group of conformance cases. Immutable. Made by MAKE-CONFORMANCE-GROUP."
  (%name "" :type string :read-only t)
  (%documentation "" :type string :read-only t)
  (%cases '() :type list :read-only t))

(defmethod print-object ((group conformance-group) stream)
  (print-unreadable-object (group stream)
    (format stream "CONFORMANCE-GROUP ~A" (conformance-group-%name group))))

(defun make-conformance-group (name documentation cases)
  "A CONFORMANCE-GROUP. NAME is its name, a non-empty string such as
\"request-stage-order\". DOCUMENTATION is a string. CASES is a proper list of
conses (CASE-NAME . FUNCTION): CASE-NAME a non-empty string, distinct from
the others, and FUNCTION a function of one argument, the adapter, that answers
a list of findings: strings that each say what was wrong; the empty list when
the case holds. The names and the list are copied.

Signals a TYPE-ERROR for an argument of the wrong type, and a
CONFORMANCE-GROUP-INVALID, with reason :EMPTY-GROUP-NAME, :EMPTY-CASE-NAME or
:DUPLICATE-CASE-NAME, for a name that is empty or repeated."
  (check-type name string)
  (check-type documentation string)
  (check-type cases (satisfies %case-list?))
  (when (zerop (length name))
    (error 'conformance-group-invalid :reason :empty-group-name))
  (when (some (lambda (entry) (zerop (length (car entry)))) cases)
    (error 'conformance-group-invalid :reason :empty-case-name))
  (let ((names (make-hash-table :test 'equal)))
    (dolist (entry cases)
      (when (gethash (car entry) names)
        (error 'conformance-group-invalid :reason :duplicate-case-name))
      (setf (gethash (car entry) names) t)))
  (%make-conformance-group (copy-seq name) (copy-seq documentation)
                           (mapcar (lambda (entry) (cons (copy-seq (car entry)) (cdr entry)))
                                   cases)))

(defun conformance-group-name (group)
  "The name of GROUP, a conformance group: a fresh string."
  (check-type group conformance-group)
  (copy-seq (conformance-group-%name group)))

(defun conformance-group-documentation (group)
  "The documentation of GROUP, a conformance group: a fresh string. A suite
states in it what the group cannot prove."
  (check-type group conformance-group)
  (copy-seq (conformance-group-%documentation group)))

(defun conformance-group-case-names (group)
  "The names of the cases of GROUP, in order: a fresh list of fresh strings."
  (check-type group conformance-group)
  (mapcar #'copy-seq (mapcar #'car (conformance-group-%cases group))))

;;; Checking a group

(defun %case-findings (function adapter)
  "The findings of one case: what FUNCTION answers for ADAPTER, or one
finding when it signals an error (the condition's type name only: its report
may hold a request) or answers no list of strings."
  (handler-case
      (let ((answer (funcall function adapter)))
        (if (%string-list? answer)
            (copy-list answer)
            (list "the case answered no list of findings")))
    (error (condition)
      (list (format nil "the case signalled ~A" (class-name (class-of condition)))))))

(defun check-conformance-group (group adapter)
  "Run every case of GROUP, a conformance group, with ADAPTER. Answers a
fresh list, in case order, of conses (CASE-NAME . FINDINGS), one for every
case; FINDINGS is empty for a case that holds. A case that signals an error
has the single finding \"the case signalled <TYPE-NAME>\", the type name of
the condition and never its report; a case that answers something that is no
proper list of strings has the single finding \"the case answered no list of
findings\"."
  (check-type group conformance-group)
  (mapcar (lambda (entry)
            (cons (copy-seq (car entry)) (%case-findings (cdr entry) adapter)))
          (conformance-group-%cases group)))

(defun conformance-group-failures (group adapter)
  "The conses of CHECK-CONFORMANCE-GROUP for GROUP and ADAPTER whose findings
are not empty: a fresh list, in case order."
  (check-type group conformance-group)
  (remove-if (lambda (result) (null (cdr result)))
             (check-conformance-group group adapter)))

;;; The run

(defclass conformance-run-test (parachute:test)
  ((service :initarg :service :reader conformance-run-test-service :type string)
   (group :initarg :group :reader conformance-run-test-group :type string)
   (adapter-label :initarg :adapter-label :reader conformance-run-test-adapter-label
                  :type string)
   (case-names :initarg :case-names :reader %conformance-run-test-case-names :type list))
  (:documentation "The Parachute test of one run of a conformance group: the
SERVICE that runs it, the name of the GROUP and the ADAPTER-LABEL, strings,
and the CASE-NAMES of the group at the time of the run, which are the group's
identity: a group of the same name with other cases is another group.
The test holds the run, so the runs of a package can be listed from Parachute's
index of its tests without running one (ADR 0018) and without any global state
of ours."))

(defun conformance-runs (package)
  "The runs defined in PACKAGE, a package designator: a fresh list of
CONFORMANCE-ASSIGNMENTs, one for each test of the package that is a
CONFORMANCE-RUN-TEST, sorted by service, group and adapter label (STRING<), so
the answer does not depend on the order of definition. It runs no test. A
package with no run answers the empty list; a designator of no package is a
TYPE-ERROR."
  (check-type package (or package string symbol))
  (let ((package (or (find-package package)
                     (error 'type-error :datum package :expected-type 'package))))
    (flet ((key< (left right)
             (labels ((compare (accessors)
                        (cond ((endp accessors) nil)
                              ((string< (funcall (first accessors) left)
                                        (funcall (first accessors) right))
                               t)
                              ((string= (funcall (first accessors) left)
                                        (funcall (first accessors) right))
                               (compare (rest accessors)))
                              (t nil))))
               (compare (list #'conformance-assignment-service
                              #'conformance-assignment-group
                              #'conformance-assignment-adapter)))))
      (sort (mapcar (lambda (test)
                      (make-conformance-assignment
                       :service (copy-seq (conformance-run-test-service test))
                       :group (copy-seq (conformance-run-test-group test))
                       :adapter (copy-seq (conformance-run-test-adapter-label test))))
                    (remove-if-not (lambda (test) (typep test 'conformance-run-test))
                                   (parachute:package-tests package)))
            #'key<))))


(defstruct (conformance-run (:copier nil) (:predicate conformance-run?))
  "One run, as the test of a package records it. Immutable. SERVICE, GROUP
and ADAPTER are the strings of the run's DEFINE-CONFORMANCE-RUN form,
PACKAGE-NAME is the name of the package that holds its test, and CASE-NAMES
are the names of the cases of the group the run was made with, in order."
  (service "" :read-only t :type string)
  (group "" :read-only t :type string)
  (adapter "" :read-only t :type string)
  (package-name "" :read-only t :type string)
  (case-names '() :read-only t :type list))

(defun conformance-run-test-case-names (test)
  "The names of the cases of the group of TEST, a CONFORMANCE-RUN-TEST, in
order: a fresh list of fresh strings."
  (check-type test conformance-run-test)
  (mapcar #'copy-seq (%conformance-run-test-case-names test)))

(defun %run-record< (left right)
  "True when the run LEFT sorts before RIGHT: by service, group and adapter
label (STRING<), then by package name."
  (nlet compare ((accessors (list #'conformance-run-service #'conformance-run-group
                                  #'conformance-run-adapter #'conformance-run-package-name)))
    (cond ((endp accessors) nil)
          ((string< (funcall (first accessors) left) (funcall (first accessors) right)) t)
          ((string= (funcall (first accessors) left) (funcall (first accessors) right))
           (compare (rest accessors)))
          (t nil))))

(defun conformance-run-records (package)
  "The runs defined in PACKAGE, a package designator: a fresh list of
CONFORMANCE-RUNs, one for each test of the package that is a
CONFORMANCE-RUN-TEST, sorted by service, group and adapter label (STRING<),
then by package name. Each holds the case names of its group, which
CONFORMANCE-RUNS does not. It runs no test. A package with no run answers the
empty list; a designator of no package is a TYPE-ERROR."
  (check-type package (or package string symbol))
  (let ((package (or (find-package package)
                     (error 'type-error :datum package :expected-type 'package))))
    (sort (mapcar (lambda (test)
                    (make-conformance-run
                     :service (copy-seq (conformance-run-test-service test))
                     :group (copy-seq (conformance-run-test-group test))
                     :adapter (copy-seq (conformance-run-test-adapter-label test))
                     :package-name (copy-seq (package-name package))
                     :case-names (conformance-run-test-case-names test)))
                  (remove-if-not (lambda (test) (typep test 'conformance-run-test))
                                 (parachute:package-tests package)))
          #'%run-record<)))

(defun %run-test-name (service group label package)
  "The symbol, interned in PACKAGE, of the test of a run: SERVICE, the group
name and LABEL, joined by slashes, in upper case, with spaces as hyphens."
  (intern (string-upcase (substitute #\- #\Space (format nil "~A/~A/~A" service group label)))
          package))

(defun %install-conformance-run! (group service label adapter-function package)
  "What DEFINE-CONFORMANCE-RUN does when it is loaded: define, in PACKAGE, the
test of GROUP for SERVICE and LABEL, a CONFORMANCE-RUN-TEST that replaces one
of the same name. When it runs it calls ADAPTER-FUNCTION for the adapter and asserts, once for each
case, that the case has no findings. Answers the test's name."
  (check-type group conformance-group)
  (let ((name (%run-test-name service (conformance-group-name group) label package)))
    (setf (parachute:find-test name package)
          (make-instance
           'conformance-run-test
           :service (copy-seq service) :group (conformance-group-name group)
           :adapter-label (copy-seq label)
           :case-names (conformance-group-case-names group)
           :name name :home package :parent nil
           :tests (list (lambda ()
                          (multiple-value-bind (adapter signalled)
                              (handler-case (funcall adapter-function)
                                (error (condition)
                                  (values (class-name (class-of condition)) t)))
                            (if signalled
                                (parachute:true nil "The adapter form signalled ~A." adapter)
                                (dolist (result (check-conformance-group group adapter))
                                  (parachute:true (null (cdr result))
                                                  "The case ~S has findings: ~{~A~^; ~}"
                                                  (car result) (cdr result)))))))))
    name))

(defun %lowercase-letter? (char)
  (char<= #\a char #\z))

(defun %service-name? (value)
  "True when VALUE is a string of one or more lowercase ASCII letters."
  (and (stringp value) (plusp (length value)) (every #'%lowercase-letter? value)))

(defun %adapter-label? (value)
  "True when VALUE is a string of lowercase ASCII letters and digits in words
separated by single spaces, with no space at either end."
  (and (stringp value)
       (plusp (length value))
       (char/= #\Space (char value 0))
       (char/= #\Space (char value (1- (length value))))
       (not (search "  " value))
       (every (lambda (char) (or (%lowercase-letter? char) (char<= #\0 char #\9)
                                 (char= char #\Space)))
              value)))

(defmacro define-conformance-run (group-form &key service adapter-label (adapter nil adapter?))
  "Run the conformance group that GROUP-FORM answers for one adapter, in a
consuming service's /tests system. SERVICE is a literal string of one or more
lowercase ASCII letters. ADAPTER-LABEL is a literal string, the third column of
ADR 0018's table \"Which service runs which group\", for example \"service\": lowercase
ASCII letters and digits in words separated by single spaces, with no space at
either end and no hyphen. Both are checked when the form is expanded, so no two
runs can have one test name. ADAPTER is a form, evaluated once for each run of
the test, never at load, and every case of the run is given that one adapter.
A suite whose cases change stored state takes a factory in its adapter and
makes what it needs for each case. An ADAPTER form that signals an ERROR makes
one failing assertion, whose text is the condition's type name only.

It defines a Parachute test in the current package, named
<SERVICE>/<GROUP-NAME>/<ADAPTER-LABEL>, upcased and with spaces as hyphens.
The name of a run's test is made by this protocol, and the case names are the
group's data: that is how ADR 0002's \"the names of the tests each group
creates for one run\" is met. The test asserts, once for every case of the
group, that it has no findings. It is a CONFORMANCE-RUN-TEST, which
CONFORMANCE-RUNS lists. GROUP-FORM is evaluated when the form is loaded; nothing
global is touched. Signals CONFORMANCE-FORM-INVALID, when the form is expanded,
for a SERVICE or ADAPTER-LABEL that is not as described, or for no ADAPTER."
  (progn
    (unless (%service-name? service)
      (error 'conformance-form-invalid :reason :service))
    (unless (%adapter-label? adapter-label)
      (error 'conformance-form-invalid :reason :adapter-label))
    (unless adapter?
      (error 'conformance-form-invalid :reason :adapter)))
  `(%install-conformance-run! ,group-form ,service ,adapter-label
                              (lambda () ,adapter)
                              (find-package ,(package-name *package*))))

;;; The groups of a suite

(define-condition conformance-suite-invalid (error)
  ((package-name :initarg :package-name :reader conformance-suite-invalid-package-name)
   (reason :initarg :reason :reader conformance-suite-invalid-reason))
  (:report (lambda (condition stream)
             (format stream "The conformance suite ~A is invalid: ~(~A~)."
                     (conformance-suite-invalid-package-name condition)
                     (conformance-suite-invalid-reason condition))))
  (:documentation "A package that should hold a conformance suite does not
name its groups as SUITE-GROUP-NAMES requires. REASON is :NO-PACKAGE,
:NO-GROUPS-FUNCTION or :NOT-A-LIST-OF-GROUPS."))

(defun %group-list? (value)
  "True when VALUE is a proper list, possibly empty, of conformance groups."
  (and (listp value)
       (handler-case (list-length value)
         (type-error () nil))
       (every #'conformance-group? value)))

(defun suite-groups (package)
  "The groups of the conformance suite whose package is PACKAGE, a package
designator, each as a cons (GROUP-NAME . CASE-NAMES): a fresh list sorted by
group name (STRING<), of fresh strings. A suite names its groups by exporting
the function CONFORMANCE-GROUPS of no argument from its package, which answers
a fresh list of its groups; the package of konbini.lib.http/conformance is
KONBINI.LIB.HTTP.CONFORMANCE. The function is found through the external
symbol of that name, which must be bound to a function, and called once.
CONFORMANCE-GROUPS is the suite's own word: nothing checks it against the
groups the suite's code makes elsewhere, so a group missing from it is a group
the lint cannot see.

Signals a CONFORMANCE-SUITE-INVALID, with the package name and the reason
:NO-PACKAGE, :NO-GROUPS-FUNCTION (no such external symbol, an inherited or an
internal one, or one with no function) or :NOT-A-LIST-OF-GROUPS (the function
answers something other than a proper list of conformance groups)."
  (check-type package (or package string symbol))
  (let* ((found (find-package package))
         (label (cond (found (package-name found))
                      ((symbolp package) (symbol-name package))
                      (t (copy-seq package)))))
    (flet ((invalid (reason)
             (error 'conformance-suite-invalid :package-name label :reason reason)))
      (unless found
        (invalid :no-package))
      (multiple-value-bind (symbol status) (find-symbol "CONFORMANCE-GROUPS" found)
        (unless (and (eq status :external) (fboundp symbol))
          (invalid :no-groups-function))
        (let ((groups (funcall symbol)))
          (unless (%group-list? groups)
            (invalid :not-a-list-of-groups))
          (sort (mapcar (lambda (group)
                          (cons (conformance-group-name group)
                                (conformance-group-case-names group)))
                        groups)
                #'string< :key #'car))))))

(defun suite-group-names (package)
  "The names of the groups of the conformance suite whose package is PACKAGE:
a fresh sorted list (STRING<) of fresh strings. See SUITE-GROUPS, whose
conditions it signals."
  (mapcar #'car (suite-groups package)))
