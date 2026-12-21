(in-package #:konbini.lib.test-support)

;;;; The model and traceability lint (verification plan, "Layer 0"): the
;;;; findings, the transition IDs of a source document, and the checks on
;;;; its IDs and its state and event matrices. Every check is a pure
;;;; function from read documents to a list of LINT-FINDINGs.

(defstruct (lint-finding (:copier nil) (:predicate lint-finding?))
  "A rule of the model lint that a file breaks: the FILE, as the lint was
given its name; the LINE, counted from 1, or NIL when the finding is about
the whole file; the text of the HEADING the line stands under, or NIL; the
RULE, a string such as \"matrix/empty-cell\"; the SUBJECT, the transition
ID, cell, state or rule key concerned, or NIL; and a MESSAGE for a person."
  (file "" :read-only t :type string)
  (line nil :read-only t :type (or null (integer 1)))
  (heading nil :read-only t :type (or null string))
  (rule "" :read-only t :type string)
  (subject nil :read-only t :type (or null string))
  (message "" :read-only t :type string))

(defun lint-finding-text (finding)
  "FINDING as one line: FILE:LINE: RULE: MESSAGE, and the heading."
  (check-type finding lint-finding)
  (format nil "~A:~@[~D:~] ~A: ~A~@[ (under \"~A\")~]"
          (lint-finding-file finding) (lint-finding-line finding)
          (lint-finding-rule finding) (lint-finding-message finding)
          (lint-finding-heading finding)))

(defun %finding (document rule line heading subject control &rest arguments)
  "A LINT-FINDING in DOCUMENT, an ORG-DOCUMENT, of RULE at LINE under
HEADING, an ORG-HEADING or NIL, about SUBJECT, with the message CONTROL
formatted with ARGUMENTS."
  (make-lint-finding :file (org-document-name document)
                     :line line
                     :heading (and heading (org-heading-text heading))
                     :rule rule
                     :subject subject
                     :message (apply #'format nil control arguments)))

(defun %header-cells (table)
  "The cells of the header of TABLE, an ORG-TABLE; the empty list when it
has none."
  (let ((header (org-table-header table)))
    (if header (org-row-cells header) '())))

(defun %first-header-cell? (table text)
  "True when the first header cell of TABLE reads TEXT, Org marks aside."
  (let ((first (first (%header-cells table))))
    (and first (string= text (plain-text first)))))

(defun transition-table? (table)
  "True when TABLE, an ORG-TABLE, is a transition table: its first column
is headed ID. Only a transition table defines a transition ID (verification
plan, \"Layer 0\")."
  (%first-header-cell? table "ID"))

(defun %state-table? (table)
  "True when the first column of TABLE, an ORG-TABLE, is headed State."
  (%first-header-cell? table "State"))

(defun %machines (document)
  "The machines of DOCUMENT, an ORG-DOCUMENT, in order: for each
transition table, a cons of that table and the list of its matrices, the
tables headed State that follow it before the next transition table. A
table headed State that comes before every transition table is no matrix."
  (nlet next ((tables (document-tables document)) (current nil) (matrices '()) (machines '()))
    (flet ((with-current ()
             (if current (cons (cons current (reverse matrices)) machines) machines)))
      (cond ((endp tables) (nreverse (with-current)))
            ((transition-table? (first tables))
             (next (rest tables) (first tables) '() (with-current)))
            ((and current (%state-table? (first tables)))
             (next (rest tables) current (cons (first tables) matrices) machines))
            (t (next (rest tables) current matrices machines))))))

(defun %row-state (row)
  "The state that ROW, an ORG-ROW of a matrix, is about: its first cell,
Org marks aside."
  (plain-text (or (first (org-row-cells row)) "")))

(defun %dash? (character)
  "True when CHARACTER is a hyphen-minus, an en dash or an em dash."
  (and (find character '(#\- #\EN_DASH #\EM_DASH)) t))

(defun %empty-cell? (cell)
  "True when CELL, a string, has nothing in it: it is empty, or it holds only
whitespace of any kind, the no-break space included, or it holds only one or
more dashes (-, an en dash, an em dash) between whitespace. Text such as TBD
or n/a is an answer, not an empty cell."
  (let ((text (%trim-if #'sb-unicode:whitespace-p cell)))
    (or (string= "" text) (every #'%dash? text))))

(defun %empty-cell-findings (document matrix)
  "A finding for each empty cell of MATRIX, an ORG-TABLE of DOCUMENT, the
header included, and for each cell of a row beyond the header's width."
  (let* ((header (coerce (%header-cells matrix) 'vector))
         (width (length header)))
    (mappend
     (lambda (row)
       (let ((cells (coerce (org-row-cells row) 'vector))
             (state (%row-state row)))
         (remove nil
                 (mapcar (lambda (index)
                           (let ((subject (format nil "~A / ~A" state
                                                  (if (< index width)
                                                      (plain-text (aref header index))
                                                      (format nil "cell ~D" (1+ index))))))
                             (cond ((>= index width)
                                    (%finding document "matrix/cell-without-event" (org-row-line row)
                                              (org-table-heading matrix) subject
                                              "row \"~A\" has a cell ~D beyond the ~D columns of the header"
                                              state (1+ index) width))
                                   ((or (>= index (length cells))
                                        (%empty-cell? (aref cells index)))
                                    (%finding document "matrix/empty-cell" (org-row-line row)
                                              (org-table-heading matrix) subject
                                              "row \"~A\", column \"~A\" is empty"
                                              state (plain-text (aref header index))))
                                   (t nil))))
                         (iota (max width (length cells)))))))
     (cons (org-table-header matrix) (org-table-rows matrix)))))

(defun %trim-if (predicate string)
  "STRING without the characters that satisfy PREDICATE at either end."
  (let ((start (position-if-not predicate string)))
    (if start
        (subseq string start (1+ (position-if-not predicate string :from-end t)))
        "")))

(defun %upper-case-letter? (character)
  "True when CHARACTER is one of the letters A to Z."
  (char<= #\A character #\Z))

(defun %decimal-digit? (character)
  "True when CHARACTER is one of the digits 0 to 9."
  (char<= #\0 character #\9))

(defun %id-character? (character)
  "True when CHARACTER may not stand next to a transition ID in a word."
  (or (alphanumericp character) (char= #\- character)))

(defun %run-end (text start predicate)
  "The index of the first character of TEXT at or after START that fails
PREDICATE, or the length of TEXT."
  (or (position-if-not predicate text :start start) (length text)))

(defun %id-end (text start)
  "When a transition ID starts at START in TEXT, the index after it;
otherwise NIL. An ID is one or more letters A to Z, a hyphen and one or
more digits, with no letter, digit or hyphen on either side: so RET-12 in
SHB-RET-12 is no ID, and neither is KAC-01 in the range KAC-01--KAC-12."
  (let ((letters-end (%run-end text start #'%upper-case-letter?)))
    (and (< start letters-end)
         (< letters-end (length text))
         (char= #\- (char text letters-end))
         (let ((digits-end (%run-end text (1+ letters-end) #'%decimal-digit?)))
           (and (< (1+ letters-end) digits-end)
                (or (zerop start) (not (%id-character? (char text (1- start)))))
                (or (= digits-end (length text))
                    (not (%id-character? (char text digits-end))))
                digits-end)))))

(defun cited-transition-ids (text)
  "The transition IDs that stand in TEXT, in order, such as APP-05 and
SVC-07 in \"SVC-06 or SVC-07 (inside their release); APP-05\"."
  (check-type text string)
  (nlet next ((index 0) (ids '()))
    (if (>= index (length text))
        (nreverse ids)
        (let ((end (%id-end text index)))
          (if end
              (next end (cons (subseq text index end) ids))
              (next (1+ index) ids))))))

(defun %transition-id? (text)
  "True when TEXT is one transition ID and nothing else."
  (eql (length text) (%id-end text 0)))

(defstruct (transition-row (:copier nil) (:predicate nil))
  "A row of a transition table that defines the transition ID: the LINE it
is on, the HEADING it stands under (an ORG-HEADING or NIL), and WITHDRAWN?,
true when the row is withdrawn, which makes ID a retired ID."
  (id "" :read-only t :type string)
  (line 1 :read-only t :type (integer 1))
  (heading nil :read-only t :type (or null org-heading))
  (withdrawn? nil :read-only t :type boolean))

(defun %withdrawn-row? (row)
  "True when ROW, an ORG-ROW of a transition table, is withdrawn: its cell
after the ID begins with the word \"withdrawn\", as SES-08's and MO-05's
do (\"withdrawn (was: replay secret issuance)\")."
  (uiop:string-prefix-p "withdrawn"
                        (string-downcase (plain-text (or (second (org-row-cells row)) "")))))

(defun %row-id-text (row)
  "The first cell of ROW, an ORG-ROW, Org marks aside."
  (plain-text (or (first (org-row-cells row)) "")))

(defun %table-transition-rows (table)
  "The TRANSITION-ROWs of TABLE, a transition table: its rows whose first
cell is a transition ID, in order."
  (mapcar (lambda (row)
            (make-transition-row :id (%row-id-text row)
                                 :line (org-row-line row)
                                 :heading (org-table-heading table)
                                 :withdrawn? (%withdrawn-row? row)))
          (remove-if-not (lambda (row) (%transition-id? (%row-id-text row)))
                         (org-table-rows table))))

(defun transition-rows (document)
  "The TRANSITION-ROWs of DOCUMENT, an ORG-DOCUMENT: every row of a
transition table whose first cell is a transition ID, in order."
  (check-type document org-document)
  (mappend #'%table-transition-rows
           (remove-if-not #'transition-table? (document-tables document))))

(defun matrix-exempt? (model id)
  "True when the row ID of MODEL acts on no state of a machine, so that it
stands in no matrix and its table needs none. The verification plan lists
them (\"State and event matrices\"), and the lint carries the list: Tenki's
admission rows ADM-..., Koseki's reconciliation rows REC-01 to REC-05, and
Shimbun's RT-17."
  (check-type model string)
  (check-type id string)
  (cond ((string= model "tenki") (uiop:string-prefix-p "ADM-" id))
        ((string= model "koseki")
         (and (member id '("REC-01" "REC-02" "REC-03" "REC-04" "REC-05") :test #'string=) t))
        ((string= model "shimbun") (string= id "RT-17"))
        (t nil)))

(defun %string-set (strings)
  "A hash table whose keys are STRINGS."
  (reduce (lambda (set string) (setf (gethash string set) t) set)
          strings
          :initial-value (make-hash-table :test 'equal)))

(defun %terminal-lines (document)
  "A hash table from each table of DOCUMENT, an ORG-DOCUMENT, to the first
terminal-states line that follows it before the next heading or table."
  (let ((found (make-hash-table :test 'eq)))
    (nlet next ((elements (org-document-elements document)) (table nil))
      (cond ((endp elements) found)
            ((org-table? (first elements)) (next (rest elements) (first elements)))
            ((and table (org-terminal-line? (first elements)))
             (setf (gethash table found) (first elements))
             (next (rest elements) nil))
            (t (next (rest elements) nil))))))

(defun %terminal-findings (document matrix terminal-line)
  "The findings on the terminal states of MATRIX, an ORG-TABLE of DOCUMENT:
TERMINAL-LINE, the ORG-TERMINAL-LINE after it, is NIL, or it names a state
that is not a row of MATRIX."
  (if (null terminal-line)
      (list (%finding document "matrix/terminal-line-missing" (org-table-line matrix)
                      (org-table-heading matrix) nil
                      "the matrix has no \"Terminal states:\" line after it"))
      (let ((rows (%string-set (mapcar #'%row-state (org-table-rows matrix)))))
        (mapcar (lambda (state)
                  (%finding document "matrix/terminal-not-row"
                            (org-terminal-line-line terminal-line)
                            (org-terminal-line-heading terminal-line) state
                            "the terminal state \"~A\" is not a row of the matrix above"
                            state))
                (remove-if (lambda (state) (gethash state rows))
                           (mapcar #'plain-text (org-terminal-line-states terminal-line)))))))

(defun %matrix-ids (matrices)
  "A hash table whose keys are the transition IDs that stand in a cell of
MATRICES, ORG-TABLEs: a cell of a row, not the header, which names the
event, and not the first column, which names the state."
  (%string-set (mappend (lambda (matrix)
                          (mappend (lambda (row)
                                     (mappend #'cited-transition-ids (rest (org-row-cells row))))
                                   (org-table-rows matrix)))
                        matrices)))

(defun %malformed-id-findings (document)
  "A finding for each row of a transition table of DOCUMENT whose first
cell is not a transition ID."
  (mappend (lambda (table)
             (mapcar (lambda (row)
                       (%finding document "transition-id/malformed" (org-row-line row)
                                 (org-table-heading table) (%row-id-text row)
                                 "the first cell \"~A\" of a transition table is not a transition ID"
                                 (%row-id-text row)))
                     (remove-if (lambda (row) (%transition-id? (%row-id-text row)))
                                (org-table-rows table))))
           (remove-if-not #'transition-table? (document-tables document))))

(defun %duplicate-id-findings (document)
  "A finding for each row of a transition table of DOCUMENT that defines an
ID an earlier row defines."
  (let ((first-lines (make-hash-table :test 'equal)))
    (nlet next ((rows (transition-rows document)) (findings '()))
      (if (endp rows)
          (nreverse findings)
          (let* ((row (first rows))
                 (earlier (gethash (transition-row-id row) first-lines)))
            (unless earlier
              (setf (gethash (transition-row-id row) first-lines) (transition-row-line row)))
            (next (rest rows)
                  (if earlier
                      (cons (%finding document "transition-id/duplicate" (transition-row-line row)
                                      (transition-row-heading row) (transition-row-id row)
                                      "~A is defined again; line ~D defines it first"
                                      (transition-row-id row) earlier)
                            findings)
                      findings)))))))

(defun transition-id-findings (document)
  "The findings on the transition IDs of DOCUMENT, an ORG-DOCUMENT
(verification plan, \"Layer 0\"). Only a transition table, one whose first
column is headed ID, defines an ID; the same ID in a rule heading, a
traceability or race table, or an example block is a citation.

- transition-id/duplicate: more than one row of the transition tables of
  DOCUMENT defines an ID, a withdrawn row included; reported at each row
  after the first;
- transition-id/malformed: the first cell of a row of a transition table is
  not one transition ID."
  (check-type document org-document)
  (append (%malformed-id-findings document) (%duplicate-id-findings document)))

(defun %first-rows (rows)
  "ROWS, TRANSITION-ROWs, without any row whose ID an earlier row of ROWS
defines."
  (let ((seen (make-hash-table :test 'equal)))
    (remove-if (lambda (row)
                 (prog1 (gethash (transition-row-id row) seen)
                   (setf (gethash (transition-row-id row) seen) t)))
               rows)))

(defun cross-document-id-findings (documents)
  "The findings on the transition IDs that more than one of DOCUMENTS
defines, a list of (MODEL . ORG-DOCUMENT) conses (verification plan, \"Layer
0\": \"a transition ID is defined by more than one row across the transition
tables of the source documents\").

- transition-id/duplicate-across-documents: a row of a transition table of
  a document defines an ID that a document before it in DOCUMENTS defines;
  reported at that row, the second definition, and naming both files. A
  withdrawn row is a definition. A second row for one ID within one
  document is TRANSITION-ID-FINDINGS' to report, not this check's."
  (check-type documents list)
  (let ((first-definitions (make-hash-table :test 'equal)))
    (nlet next ((documents documents) (findings '()))
      (if (endp documents)
          (nreverse findings)
          (let* ((document (cdr (first documents)))
                 (rows (%first-rows (transition-rows document)))
                 (again (remove-if-not (lambda (row)
                                         (gethash (transition-row-id row) first-definitions))
                                       rows))
                 (found (mapcar (lambda (row)
                                  (destructuring-bind (file . line)
                                      (gethash (transition-row-id row) first-definitions)
                                    (%finding document "transition-id/duplicate-across-documents"
                                              (transition-row-line row) (transition-row-heading row)
                                              (transition-row-id row)
                                              "~A is defined again in ~A; ~A line ~D defines it first"
                                              (transition-row-id row) (org-document-name document)
                                              file line)))
                                again)))
            (dolist (row rows)
              (unless (gethash (transition-row-id row) first-definitions)
                (setf (gethash (transition-row-id row) first-definitions)
                      (cons (org-document-name document) (transition-row-line row)))))
            (next (rest documents) (revappend found findings)))))))

(defun matrix-findings (document model)
  "The findings on the state and event matrices of DOCUMENT, an
ORG-DOCUMENT, the source document of MODEL, a string (verification plan,
\"State and event matrices\"). A matrix is a table whose first column is
headed State and which follows a transition table; it belongs to the last
transition table before it.

- matrix/missing: a transition table has a live row that MATRIX-EXEMPT?
  does not exempt, and no matrix;
- matrix/empty-cell: a cell of a matrix is empty;
- matrix/cell-without-event: a row of a matrix has more cells than its
  header;
- matrix/terminal-line-missing: no \"Terminal states:\" line follows a
  matrix before the next heading or table;
- matrix/terminal-not-row: that line names a state that is no row of the
  matrix;
- matrix/row-id-not-in-cell: a live row ID that MATRIX-EXEMPT? does not
  exempt stands in no cell of any matrix of DOCUMENT.

It does not judge guards, targets or the terminal rule: the reference
model of layers 1 and 2 does."
  (check-type document org-document)
  (check-type model string)
  (let* ((machines (%machines document))
         (terminal-lines (%terminal-lines document))
         (matrix-ids (%matrix-ids (mappend #'rest machines))))
    (flet ((needs-matrix? (row)
             (not (or (transition-row-withdrawn? row)
                      (matrix-exempt? model (transition-row-id row))))))
      (append
       (mappend
        (lambda (machine)
          (let ((table (first machine)))
            (if (endp (rest machine))
                (let ((live (remove-if-not #'needs-matrix? (%table-transition-rows table))))
                  (and live
                       (list (%finding document "matrix/missing" (org-table-line table)
                                       (org-table-heading table) (transition-row-id (first live))
                                       "the transition table of ~A has no state and event matrix after it"
                                       (transition-row-id (first live))))))
                (mappend (lambda (matrix)
                           (append (%empty-cell-findings document matrix)
                                   (%terminal-findings document matrix
                                                       (gethash matrix terminal-lines))))
                         (rest machine)))))
        machines)
       (mapcar (lambda (row)
                 (%finding document "matrix/row-id-not-in-cell" (transition-row-line row)
                           (transition-row-heading row) (transition-row-id row)
                           "the row ~A stands in no cell of a matrix of this document"
                           (transition-row-id row)))
               (remove-if (lambda (row)
                            (or (not (needs-matrix? row))
                                (gethash (transition-row-id row) matrix-ids)))
                          (transition-rows document)))))))
