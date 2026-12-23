(in-package #:konbini.lib.test-support)

;;;; The model lint's checks on the coverage manifest,
;;;; .plans/verification/state-machine-coverage.tsv (verification plan,
;;;; "Layer 0"). The manifest is an index of the transition IDs that the
;;;; source documents define, with the evidence for each: a tab-separated
;;;; file with one header line and one row for each ID.

(alexandria:define-constant +coverage-columns+
    '("model" "model_revision" "transition_id" "positive_test" "guard_tests"
      "repository_test" "race_test" "recovery_test" "mutation_id" "formal_action"
      "status")
  :test #'equal
  :documentation "The columns of the coverage manifest, in order (verification
plan, \"Layer 0\").")

(alexandria:define-constant +coverage-models+
    '("koseki" "akaibu" "shimbun" "tenki" "lifecycle")
  :test #'equal
  :documentation "The values of the manifest's model column.")

(alexandria:define-constant +coverage-statuses+
    '("planned" "complete" "retired")
  :test #'equal
  :documentation "The values of the manifest's status column. planned: the
slice is pending; complete: the slice is accepted and its evidence is
filled; retired: the ID is withdrawn and keeps its row so that it is not
reused.")

(defstruct (coverage-row (:copier nil) (:predicate coverage-row?))
  "A row of the coverage manifest on LINE: its MODEL, REVISION, transition
ID, the seven EVIDENCE cells from positive_test to formal_action in order,
and STATUS."
  (line 1 :read-only t :type (integer 1))
  (model "" :read-only t :type string)
  (revision "" :read-only t :type string)
  (id "" :read-only t :type string)
  (evidence '() :read-only t :type list)
  (status "" :read-only t :type string))

(defun %tab-separated-lines (text)
  "The lines of TEXT that are not blank, each as a cons of its line number
and the list of its tab-separated fields."
  (let ((lines (%text-lines text)))
    (mapcar (lambda (number)
              (cons number (uiop:split-string (aref lines (1- number))
                                              :separator (string #\Tab))))
            (remove-if (lambda (number) (string= "" (%blank-trim (aref lines (1- number)))))
                       (iota (length lines) :start 1)))))

(defun %manifest-finding (name rule line subject control &rest arguments)
  "A LINT-FINDING in the file NAME of RULE at LINE about SUBJECT, with the
message CONTROL formatted with ARGUMENTS."
  (make-lint-finding :file name :line line :rule rule :subject subject
                     :message (apply #'format nil control arguments)))

(defun %not-applicable-without-reason? (cell)
  "True when CELL cites not-applicable and gives no reason after it."
  (and (uiop:string-prefix-p "not-applicable" cell)
       (string= "" (string-trim '(#\Space #\Tab #\:) (subseq cell (length "not-applicable"))))))

(defun %member-string? (string strings)
  "True when STRING is one of STRINGS, a short list."
  (and (member string strings :test #'string=) t))

(defun %row-findings (name row definitions)
  "The findings on ROW, a COVERAGE-ROW of the manifest NAME, that need no
other row. DEFINITIONS is a hash table from a model that has a source
document to a hash table from each ID it defines to its TRANSITION-ROW."
  (let* ((id (coverage-row-id row))
         (line (coverage-row-line row))
         (status (coverage-row-status row))
         (evidence (coverage-row-evidence row))
         (defined (gethash (coverage-row-model row) definitions))
         (definition (and defined (gethash id defined))))
    (flet ((finding (rule control &rest arguments)
             (list (apply #'%manifest-finding name rule line id control arguments))))
      (append
       (and (not (%member-string? (coverage-row-model row) +coverage-models+))
            (finding "manifest/model" "the model \"~A\" is not one of ~{~A~^, ~}"
                     (coverage-row-model row) +coverage-models+))
       (and (not (%member-string? status +coverage-statuses+))
            (finding "manifest/status" "the status \"~A\" is not one of ~{~A~^, ~}"
                     status +coverage-statuses+))
       (and defined (null definition)
            (finding "manifest/unknown-id" "no transition table of the ~A model defines ~A"
                     (coverage-row-model row) id))
       (and definition (transition-row-withdrawn? definition) (string/= status "retired")
            (finding "manifest/retired" "~A is withdrawn in its table, so its status is retired, not ~A"
                     id status))
       (and definition (not (transition-row-withdrawn? definition)) (string= status "retired")
            (finding "manifest/retired" "~A is live in its table, and its status is retired" id))
       (and (string= status "retired") (some (lambda (cell) (string/= "" cell)) evidence)
            (finding "manifest/retired-evidence" "the retired ID ~A carries evidence" id))
       (and (string= status "complete")
            (or (string= "" (first evidence)) (uiop:string-prefix-p "not-applicable" (first evidence)))
            (finding "manifest/positive-test" "the complete row ~A names no positive test" id))
       (mappend (lambda (column cell)
                  (and (string= status "complete") (string= "" cell)
                       (finding "manifest/evidence-empty"
                                "the complete row ~A has an empty ~A; cite not-applicable with a reason"
                                id column)))
                (subseq +coverage-columns+ 4 9) (subseq evidence 1 6))
       (mappend (lambda (column cell)
                  (and (%not-applicable-without-reason? cell)
                       (finding "manifest/not-applicable"
                                "~A of ~A cites not-applicable without a reason" column id)))
                (subseq +coverage-columns+ 3 10) evidence)))))

(defun %definitions (documents)
  "A hash table from the model of each of DOCUMENTS, (MODEL . ORG-DOCUMENT)
conses, to a hash table from each ID its document defines to the first
TRANSITION-ROW that defines it."
  (reduce (lambda (definitions entry)
            (setf (gethash (car entry) definitions)
                  (reduce (lambda (ids row)
                            (unless (gethash (transition-row-id row) ids)
                              (setf (gethash (transition-row-id row) ids) row))
                            ids)
                          (transition-rows (cdr entry))
                          :initial-value (make-hash-table :test 'equal)))
            definitions)
          documents
          :initial-value (make-hash-table :test 'equal)))

(defun coverage-manifest-findings (name text documents)
  "The findings on the coverage manifest NAME, whose text is TEXT, against
DOCUMENTS, a list of (MODEL . ORG-DOCUMENT) conses: the source documents
the lint read (verification plan, \"Layer 0\"). A row of a model that is
not among DOCUMENTS is checked on its own, not against a document.

- manifest/header: the first line is not the columns of +COVERAGE-COLUMNS+;
  nothing else is checked then;
- manifest/shape: a row does not have one field for each column;
- manifest/model, manifest/status: a value not of +COVERAGE-MODELS+ or of
  +COVERAGE-STATUSES+;
- manifest/missing-row: an ID that a transition table defines, a withdrawn
  one included, has no row;
- manifest/duplicate-row: a second row for one model and ID;
- manifest/unknown-id: the row's ID does not exist in its source document;
- manifest/retired: a withdrawn ID's status is not retired, or a live ID's
  is;
- manifest/retired-evidence: a retired row has a cell of evidence;
- manifest/positive-test: a complete row names no positive test (a
  transition has no positive scenario);
- manifest/evidence-empty: a complete row leaves an evidence cell empty
  other than formal_action, which may stay empty;
- manifest/not-applicable: a cell cites not-applicable without a reason.

Not checked here, because nothing the lint reads records it: whether any
test names a retired ID, whether a race row or cross-machine invariant has
an assigned proof, whether an implementation test names a model revision,
and which slices are accepted."
  (check-type name string)
  (check-type text string)
  (check-type documents list)
  (let ((lines (%tab-separated-lines text))
        (definitions (%definitions documents)))
    (if (not (equal +coverage-columns+ (rest (first lines))))
        (list (%manifest-finding name "manifest/header" (car (first lines)) nil
                                 "the header is not the columns ~{~A~^ ~}, separated by tabs"
                                 +coverage-columns+))
        (let* ((read-lines (mapcar #'%read-coverage-line (rest lines)))
               (rows (remove-if-not #'coverage-row? read-lines))
               (shape-findings (mapcar (lambda (line)
                                         (%manifest-finding name "manifest/shape" (first line) nil
                                                            "the row has ~D field~:P, not ~D"
                                                            (length (rest line))
                                                            (length +coverage-columns+)))
                                       (remove-if #'coverage-row? read-lines)))
               ;; ROW-FINDINGS fills KEYS, which MISSING-ROW-FINDINGS reads,
               ;; so the order of these two bindings is the order of the work.
               (keys (make-hash-table :test 'equal))
               (row-findings (%coverage-row-findings name rows definitions keys))
               (missing-row-findings (%missing-row-findings name documents definitions keys)))
          (append shape-findings row-findings missing-row-findings)))))

(defun %read-coverage-line (line)
  "The COVERAGE-ROW that LINE is, a line of the manifest as a cons of its
number and the list of its fields; LINE itself when it has not one field for
each column."
  (ematch line
    ((list number model revision id positive guards repository race recovery mutation formal status)
     (make-coverage-row :line number :model model :revision revision :id id
                        :evidence (list positive guards repository race recovery mutation formal)
                        :status status))
    ((list* _ _)
     line)))

(defun %coverage-row-findings (name rows definitions keys)
  "The findings on ROWS, COVERAGE-ROWs of the manifest NAME, in order: a
second row for one model and ID, or else the findings of %ROW-FINDINGS.
KEYS, a hash table the caller allocated, is filled with the (MODEL . ID) of
each row, to the line of the first row for it."
  (nlet next ((rows rows) (findings '()))
    (if (endp rows)
        (nreverse findings)
        (let* ((row (first rows))
               (key (cons (coverage-row-model row) (coverage-row-id row)))
               (earlier (gethash key keys)))
          (unless earlier
            (setf (gethash key keys) (coverage-row-line row)))
          (next (rest rows)
                (revappend (if earlier
                               (list (%manifest-finding
                                      name "manifest/duplicate-row" (coverage-row-line row)
                                      (coverage-row-id row)
                                      "a second row for ~A ~A; line ~D is the first"
                                      (coverage-row-model row) (coverage-row-id row) earlier))
                               (%row-findings name row definitions))
                           findings))))))

(defun %missing-row-findings (name documents definitions keys)
  "A finding for each ID that a transition table of DOCUMENTS defines, a
withdrawn one included, which KEYS, filled by %COVERAGE-ROW-FINDINGS, has no
row for. Only the first row that defines an ID counts: a duplicate is
TRANSITION-ID-FINDINGS' to report."
  (mappend (lambda (entry)
             (mapcar (lambda (row)
                       (%manifest-finding name "manifest/missing-row" nil (transition-row-id row)
                                          "~A ~A (~A:~D) has no row"
                                          (car entry) (transition-row-id row)
                                          (org-document-name (cdr entry)) (transition-row-line row)))
                     (remove-if (lambda (row)
                                  (or (gethash (cons (car entry) (transition-row-id row)) keys)
                                      (/= (transition-row-line row)
                                          (transition-row-line
                                           (gethash (transition-row-id row)
                                                    (gethash (car entry) definitions))))))
                                (transition-rows (cdr entry)))))
           documents))

(alexandria:define-constant +own-test-directory+ "libraries/test-support/tests/"
  :test #'string=
  :documentation "The directory of this system's own tests and fixtures,
from the repository root. They name the retired IDs SES-08 and MO-05 on
purpose, so RETIRED-ID-IN-TEST-FINDINGS does not read them.")

(defun retired-ids (text)
  "The IDs of the rows of the coverage manifest whose text is TEXT with the
status retired, in order. A line that has not one field for each column
gives none; COVERAGE-MANIFEST-FINDINGS reports it."
  (check-type text string)
  (mappend (lambda (line)
             (ematch (%read-coverage-line line)
               ((and row (type coverage-row))
                (and (string= "retired" (coverage-row-status row))
                     (list (coverage-row-id row))))
               ((list* _ _) '())))
           (rest (%tab-separated-lines text))))

(defun retired-id-in-test-findings (ids files)
  "The findings on the Lisp test sources FILES, a list of (PATH . TEXT)
conses, PATH from the repository root, that name a retired ID (verification
plan, \"Layer 0\": \"any test names a retired ID\"). IDS are the retired
IDs, strings.

- manifest/retired-id-in-test: a line of a file names one of IDS as a whole
  token, as CITED-TRANSITION-IDS reads one, so SES-080 and XSES-08 do not
  name SES-08. A finding for each mention, at its line.

The files under +OWN-TEST-DIRECTORY+, libraries/test-support/tests/, are
exempt: the lint's own tests and fixtures name SES-08 and MO-05 on purpose."
  (check-type ids list)
  (check-type files list)
  (let ((retired (%string-set ids)))
    (mappend (lambda (file)
               (let ((lines (%text-lines (cdr file))))
                 (mappend (lambda (number)
                            (mapcar (lambda (id)
                                      (%manifest-finding (car file) "manifest/retired-id-in-test"
                                                         number id
                                                         "a test names the retired ID ~A" id))
                                    (remove-if-not (lambda (id) (gethash id retired))
                                                   (cited-transition-ids (aref lines (1- number))))))
                          (iota (length lines) :start 1))))
             (remove-if (lambda (file) (uiop:string-prefix-p +own-test-directory+ (car file)))
                        files))))

(defun %test-references (cell)
  "The test names that CELL, a test cell of the manifest, cites, each a cons
of a system name and a test name, in order. A cell holds none, one or
several names separated by semicolons. A part that is empty, that cites
not-applicable, or that has no colon (prose) is not a name."
  (mappend (lambda (part)
             (let ((part (%blank-trim part)))
               (if (or (string= "" part) (string= "not-applicable" part)
                       (uiop:string-prefix-p "not-applicable:" part))
                   '()
                   (let ((colon (position #\: part)))
                     (and colon
                          (list (cons (%blank-trim (subseq part 0 colon))
                                      (%blank-trim (subseq part (1+ colon))))))))))
           (uiop:split-string cell :separator ";")))

(defun coverage-test-findings (name text defined-tests)
  "The findings on the coverage manifest NAME, whose text is TEXT, about the
tests it names. DEFINED-TESTS is a list of conses: a name of a system of
this repository and the list of the test names it defines, lower case. The
check is pure; DEFINED-TEST-NAMES reads a source.

A test cell is positive_test, guard_tests, repository_test, race_test or
recovery_test. A name in it is SYSTEM:TEST; names are compared without
regard to case.

- manifest/unknown-test-system: the system before the colon is not among
  DEFINED-TESTS;
- manifest/unknown-test: the system is, and it defines no test of that
  name.

A row that is not of the manifest's shape is left to
COVERAGE-MANIFEST-FINDINGS."
  (check-type name string)
  (check-type text string)
  (check-type defined-tests list)
  (let ((systems (make-hash-table :test 'equal)))
    ;; SYSTEMS is allocated here: a system's name, lower case, to the table
    ;; of its test names.
    (dolist (system defined-tests)
      (let ((tests (make-hash-table :test 'equal)))
        (dolist (test (cdr system))
          (setf (gethash (string-downcase test) tests) t))
        (setf (gethash (string-downcase (car system)) systems) tests)))
    (mappend
     (lambda (line)
       (let ((row (%read-coverage-line line)))
         (if (not (coverage-row? row))
             '()
             (mappend
              (lambda (column cell)
                (mappend
                 (lambda (reference)
                   (let* ((system (car reference))
                          (test (cdr reference))
                          (tests (gethash (string-downcase system) systems)))
                     (cond ((null tests)
                            (list (%manifest-finding
                                   name "manifest/unknown-test-system" (coverage-row-line row)
                                   (coverage-row-id row)
                                   "~A of ~A names the test ~A:~A, and ~A is not a system of this repository"
                                   column (coverage-row-id row) system test system)))
                           ((gethash (string-downcase test) tests) '())
                           (t
                            (list (%manifest-finding
                                   name "manifest/unknown-test" (coverage-row-line row)
                                   (coverage-row-id row)
                                   "~A of ~A names ~A:~A, and ~A defines no such test"
                                   column (coverage-row-id row) system test system))))))
                 (%test-references cell)))
              (subseq +coverage-columns+ 3 8) (subseq (coverage-row-evidence row) 0 5)))))
     (rest (%tab-separated-lines text)))))
