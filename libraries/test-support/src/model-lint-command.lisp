(in-package #:konbini.lib.test-support)

;;;; The model lint as a whole: the files it reads, MODEL-LINT-FINDINGS,
;;;; which runs every check on their texts, and MODEL-LINT-COMMAND!, which
;;;; reads the files and prints the findings for `make lint`.

(alexandria:define-constant +model-documents+
    '(("koseki" . ".plans/characterization/koseki-account-state-model.org")
      ("akaibu" . ".plans/characterization/akaibu-bookmark-state-model.org")
      ("shimbun" . ".plans/characterization/shimbun-feed-state-model.org")
      ("tenki" . ".plans/characterization/tenki-weather-state-model.org")
      ("lifecycle" . ".plans/decisions/0007-service-lifecycle-worker-supervision-and-health.org"))
  :test #'equal
  :documentation "The source documents of the verification plan, each a
cons of its model and its path from the repository root.")

(alexandria:define-constant +coverage-manifest-path+
    ".plans/verification/state-machine-coverage.tsv"
  :test #'string=
  :documentation "The path of the coverage manifest from the repository root.")

(alexandria:define-constant +conformance-groups-path+
    ".plans/verification/conformance-groups.tsv"
  :test #'string=
  :documentation "The path of the checked-in copy of ADR 0018's table \"Which
service runs which group\" from the repository root.")

(alexandria:define-constant +conformance-pending-path+
    ".plans/verification/conformance-pending.tsv"
  :test #'string=
  :documentation "The path from the repository root of the list of the assigned
conformance runs that a service being built does not create yet.")

(alexandria:define-constant +verification-plan-path+
    ".plans/state-machine-verification.org"
  :test #'string=
  :documentation "The path of the verification plan from the repository root.")

(defstruct (conformance-assignment (:copier nil) (:predicate conformance-assignment?))
  "A row of the checked-in copy of ADR 0018's assignment, on LINE: the
SERVICE runs GROUP once for ADAPTER."
  (line 1 :read-only t :type (integer 1))
  (service "" :read-only t :type string)
  (group "" :read-only t :type string)
  (adapter "" :read-only t :type string))

(defun read-conformance-groups (name text)
  "The CONFORMANCE-ASSIGNMENTs of NAME, the checked-in copy of ADR 0018's
table \"Which service runs which group\", whose text is TEXT, and the
findings on its form, as two values. The copy is tab-separated: a header
line service, group, adapter, then one line for each service, group and
adapter (ADR 0018; verification plan, \"Checks around the groups\"). A
line with a finding gives no assignment.

- conformance-groups/header: the first line is not the header;
- conformance-groups/shape: a line does not have three fields, or has an
  empty one;
- conformance-groups/service: the service is not koseki, akaibu, shimbun
  or tenki.

Whether a group is one that a shared rule maps to is not judged here: ADR
0018 may gain a group, and the copy is held to ADR 0018 by a test."
  (check-type name string)
  (check-type text string)
  (let ((lines (%tab-separated-lines text)))
    (if (not (equal '("service" "group" "adapter") (rest (first lines))))
        (values '()
                (list (%manifest-finding name "conformance-groups/header" (car (first lines)) nil
                                         "the header is not service, group and adapter, separated by tabs")))
        (let ((checked
                (mapcar (lambda (line)
                          (flet ((finding (rule control &rest arguments)
                                   (apply #'%manifest-finding name rule (car line) nil control arguments)))
                            (ematch line
                              ((list number service group adapter)
                               (cond ((some (lambda (field) (string= "" field)) (rest line))
                                      (finding "conformance-groups/shape" "a field is empty"))
                                     ((not (%member-string? service (remove "lifecycle" +coverage-models+
                                                                            :test #'string=)))
                                      (finding "conformance-groups/service"
                                               "\"~A\" is not a service with a state model" service))
                                     (t (make-conformance-assignment :line number :service service
                                                                     :group group :adapter adapter))))
                              (_ (finding "conformance-groups/shape" "the line has ~D field~:P, not 3"
                                          (length (rest line)))))))
                        (rest lines))))
          (values (remove-if-not #'conformance-assignment? checked)
                  (remove-if-not #'lint-finding? checked))))))

(defstruct (conformance-pending (:copier nil) (:predicate conformance-pending?))
  "A line of the list of pending runs, on LINE: SERVICE does not yet run GROUP
for ADAPTER, and WORK-PACKAGE, the plan's name such as \"WP27\", will add the run
and remove the line."
  (line 1 :read-only t :type (integer 1))
  (service "" :read-only t :type string)
  (group "" :read-only t :type string)
  (adapter "" :read-only t :type string)
  (work-package "" :read-only t :type string))

(defun %work-package-name? (text)
  "True when TEXT names a work package: \"WP\", one or more digits, then at most
one lowercase letter, such as \"WP19\" or \"WP19a\"."
  (flet ((digit? (character) (char<= #\0 character #\9)))
    (and (uiop:string-prefix-p "WP" text)
         (let* ((rest (subseq text 2))
                (end (or (position-if-not #'digit? rest) (length rest))))
           (and (plusp end)
                (or (= end (length rest))
                    (and (= (1+ end) (length rest))
                         (char<= #\a (char rest end) #\z))))))))

(defun read-conformance-pending (name text)
  "The CONFORMANCE-PENDINGs of NAME, the list of pending runs, whose text is
TEXT, and the findings on its form, as two values. The list is tab-separated:
a header line service, group, adapter, package, then one line for each pending
run. A line with a finding gives no entry.

- conformance-pending/header: the first line is not the header;
- conformance-pending/shape: a line does not have four fields, or has an empty
  one, or its package is not \"WP\", digits and at most one lowercase letter;
- conformance-pending/duplicate: a line names the service, group and adapter of
  an earlier one, whatever its package.

Whether an entry names an assigned run of a service is
CONFORMANCE-LINT-FINDINGS' to judge."
  (check-type name string)
  (check-type text string)
  (let ((lines (%tab-separated-lines text))
        (seen (make-hash-table :test 'equal)))
    (if (not (equal '("service" "group" "adapter" "package") (rest (first lines))))
        (values '()
                (list (%manifest-finding name "conformance-pending/header" (car (first lines)) nil
                                         (concatenate 'string "the header is not service, group, "
                                                      "adapter and package, separated by tabs"))))
        (let ((checked
                (mapcar (lambda (line)
                          (flet ((finding (rule control &rest arguments)
                                   (apply #'%manifest-finding name rule (car line) nil control arguments)))
                            (ematch line
                              ((list number service group adapter work-package)
                               (let ((key (list service group adapter)))
                                 (cond ((some (lambda (field) (string= "" field)) (rest line))
                                        (finding "conformance-pending/shape" "a field is empty"))
                                       ((not (%work-package-name? work-package))
                                        (finding "conformance-pending/shape"
                                                 "\"~A\" is not a work package such as WP19a"
                                                 work-package))
                                       ((gethash key seen)
                                        (finding "conformance-pending/duplicate"
                                                 "line ~D already lists this run" (gethash key seen)))
                                       (t (setf (gethash key seen) number)
                                          (make-conformance-pending
                                           :line number :service service :group group
                                           :adapter adapter :work-package work-package)))))
                              (_ (finding "conformance-pending/shape" "the line has ~D field~:P, not 4"
                                          (length (rest line)))))))
                        (rest lines))))
          (values (remove-if-not #'conformance-pending? checked)
                  (remove-if-not #'lint-finding? checked))))))

(defun %model-lint-paths ()
  "The paths, from the repository root, of the files the model lint reads."
  (append (mapcar #'cdr +model-documents+)
          (list +coverage-manifest-path+ +conformance-groups-path+ +verification-plan-path+)))

(defun model-lint-findings (sources &optional (test-sources '()))
  "The findings of the model and traceability lint (verification plan,
\"Layer 0\") on SOURCES, a list of (PATH . TEXT) conses: the texts of the
files it reads, keyed by their paths from the repository root, and on
TEST-SOURCES, a list of (PATH . TEXT) conses: the project's Lisp test
sources, from the repository root. It is pure. It runs:

- on each source document of +MODEL-DOCUMENTS+: TRANSITION-ID-FINDINGS and
  MATRIX-FINDINGS; on the four state models among them, not on ADR 0007,
  SHARED-RULE-CITATION-FINDINGS with the groups that the copy at
  +CONFORMANCE-GROUPS-PATH+ gives the model's service;
- COVERAGE-MANIFEST-FINDINGS on the manifest at +COVERAGE-MANIFEST-PATH+
  against the source documents;
- CROSS-DOCUMENT-ID-FINDINGS on the source documents;
- READ-CONFORMANCE-GROUPS' findings on the copy;
- SHARED-RULE-TABLE-FINDINGS on the plan at +VERIFICATION-PLAN-PATH+;
- RETIRED-ID-IN-TEST-FINDINGS on TEST-SOURCES, with the retired IDs of the
  manifest. The files under libraries/test-support/tests/ are exempt: the
  lint's own tests and fixtures name SES-08 and MO-05 on purpose.

A file that SOURCES lacks is a finding, source/missing."
  (check-type sources list)
  (check-type test-sources list)
  (flet ((source-text (path) (cdr (assoc path sources :test #'string=))))
    (multiple-value-bind (assignments copy-findings)
        (let ((copy (source-text +conformance-groups-path+)))
          (if copy (read-conformance-groups +conformance-groups-path+ copy) (values '() '())))
      (let ((documents (remove nil (mapcar (lambda (entry)
                                             (let ((text (source-text (cdr entry))))
                                               (and text (cons (car entry)
                                                               (read-org-document (cdr entry) text)))))
                                           +model-documents+)))
            (manifest (source-text +coverage-manifest-path+))
            (plan (source-text +verification-plan-path+)))
        (append
         (mapcar (lambda (path)
                   (make-lint-finding :file path :rule "source/missing"
                                      :message "the model lint reads this file, and it is absent"))
                 (remove-if #'source-text (%model-lint-paths)))
         (mappend (lambda (entry)
                    (let ((model (car entry)) (document (cdr entry)))
                      (append (transition-id-findings document)
                              (matrix-findings document model)
                              (and (string/= model "lifecycle")
                                   (shared-rule-citation-findings
                                    document
                                    (mapcar #'conformance-assignment-group
                                            (remove-if-not (lambda (assignment)
                                                             (string= model (conformance-assignment-service
                                                                             assignment)))
                                                           assignments)))))))
                  documents)
         (and manifest (coverage-manifest-findings +coverage-manifest-path+ manifest documents))
         (cross-document-id-findings documents)
         copy-findings
         (and plan (shared-rule-table-findings (read-org-document +verification-plan-path+ plan)))
         (and manifest (retired-id-in-test-findings (retired-ids manifest) test-sources)))))))

(defun %test-lisp-files (root)
  "The pathnames of the Lisp test sources of the repository at ROOT, a
directory pathname: every .lisp file under a tests/ directory of libraries/,
services/ and apps/, at any depth."
  (mappend (lambda (directory)
             (directory (merge-pathnames (format nil "~A/**/tests/**/*.lisp" directory) root)))
           '("libraries" "services" "apps")))

(defun %read-test-sources! (root)
  "The (PATH . TEXT) conses of the files of %TEST-LISP-FILES under ROOT, PATH
from ROOT."
  (mapcar (lambda (file)
            (cons (enough-namestring file root) (uiop:read-file-string file)))
          (%test-lisp-files root)))

(defun %read-model-lint-sources! (root)
  "The (PATH . TEXT) conses of the files of %MODEL-LINT-PATHS that exist
under ROOT, a directory pathname."
  (remove nil (mapcar (lambda (path)
                        (let ((file (probe-file (merge-pathnames path root))))
                          (and file (cons path (uiop:read-file-string file)))))
                      (%model-lint-paths))))

(defun %definition-findings! (repository manifest)
  "Two values: the findings of the two checks on the Lisp sources of the systems of the
repository at REPOSITORY, a directory pathname: COVERAGE-TEST-FINDINGS on
MANIFEST, the text of the coverage manifest, or NIL for none, and
DUPLICATE-DEFINITION-FINDINGS; and the number of systems read. It loads
the definition files of the repository, as the boundary checks do
(SYSTEM-FACTS)."
  (let* ((repository (uiop:truenamize repository))
         (sources (system-definition-sources (system-facts repository) repository)))
    (values (append (and manifest
                         (coverage-test-findings
                          +coverage-manifest-path+ manifest
                          (mapcar (lambda (system)
                                    (cons (car system)
                                          (mappend (lambda (file) (defined-test-names (cdr file)))
                                                   (cdr system))))
                                  sources)))
                    (duplicate-definition-findings sources))
            (length sources))))

(defun model-lint-command! (root &key repository)
  "Run the model and traceability lint on the files under ROOT, a directory
pathname, and return the process exit status: 0 when MODEL-LINT-FINDINGS
finds nothing; otherwise 1, after printing each finding, one line each, to
*ERROR-OUTPUT*.

It also reads the Lisp test sources under every tests/ directory of
libraries/, services/ and apps/ (%TEST-LISP-FILES), except the files under
libraries/test-support/tests/, which name retired IDs on purpose.

When REPOSITORY, a directory pathname, is given, it also checks the Lisp
sources of the systems that the definition files under REPOSITORY define:
each test the coverage manifest under ROOT names is defined, and no name is
defined twice in one system (%DEFINITION-FINDINGS!), and the line it prints
when it finds nothing gives the number of systems read. Without it, as in a
fixture tree that has no system, it does not.

The lint does not check these bullets of the verification plan's
\"Layer 0\", because no file it reads records them: \"a race row or
cross-machine invariant has no assigned proof\", and \"an implementation
test names no model revision\"."
  (check-type root pathname)
  (check-type repository (or null pathname))
  (multiple-value-bind (findings system-count)
      (let* ((sources (%read-model-lint-sources! root))
             (model-findings (model-lint-findings sources (%read-test-sources! root))))
        (if repository
            (multiple-value-bind (definition-findings count)
                (%definition-findings! repository (cdr (assoc +coverage-manifest-path+ sources
                                                              :test #'string=)))
              (values (append model-findings definition-findings) count))
            (values model-findings nil)))
    (dolist (finding findings)
      (format *error-output* "~&~A~%" (lint-finding-text finding)))
    (cond (findings
           (format *error-output* "~&model lint: ~D finding~:P~%" (length findings))
           1)
          (t
           (format t "~&model lint: no finding in ~D files~@[ and ~D systems~]~%"
                   (length (%model-lint-paths)) system-count)
           0))))
