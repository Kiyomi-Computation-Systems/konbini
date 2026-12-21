(in-package #:konbini.lib.test-support)

;;;; A reader for the part of Org that the model lint reads (verification
;;;; plan, "Layer 0"): headings, tables and "Terminal states:" lines, each
;;;; with its line number. It is pure: text in, structure out.

(defstruct (org-heading (:copier nil) (:predicate org-heading?))
  "A heading of LEVEL stars whose TEXT stands on LINE, counted from 1."
  (level 1 :read-only t :type (integer 1))
  (text "" :read-only t :type string)
  (line 1 :read-only t :type (integer 1)))

(defstruct (org-row (:copier nil) (:predicate nil))
  "A row of a table: the LINE it is on and its CELLS, trimmed strings."
  (line 1 :read-only t :type (integer 1))
  (cells '() :read-only t :type list))

(defstruct (org-table (:copier nil) (:predicate org-table?))
  "A table that starts on LINE under HEADING, an ORG-HEADING or NIL. HEADER
is its first row, an ORG-ROW, or NIL for a table of separator lines only;
ROWS are the ORG-ROWs after the header, in order. Separator lines are not
rows."
  (line 1 :read-only t :type (integer 1))
  (heading nil :read-only t :type (or null org-heading))
  (header nil :read-only t :type (or null org-row))
  (rows '() :read-only t :type list))

(defstruct (org-terminal-line (:copier nil) (:predicate org-terminal-line?))
  "A line that names terminal states: the LINE it is on, the HEADING it
stands under, and STATES, the names it gives before its first full stop, as
written. \"Terminal states: none.\" gives none."
  (line 1 :read-only t :type (integer 1))
  (heading nil :read-only t :type (or null org-heading))
  (states '() :read-only t :type list))

(defstruct (org-document (:copier nil) (:predicate org-document?))
  "What the model lint reads of an Org text. NAME names the text in
findings, LINES is a vector of its lines, and ELEMENTS are its ORG-HEADINGs,
ORG-TABLEs and ORG-TERMINAL-LINEs in the order they appear."
  (name "" :read-only t :type string)
  (lines #() :read-only t :type vector)
  (elements '() :read-only t :type list))

(defun %blank-trim (string)
  "STRING without spaces and tabs at either end."
  (string-trim '(#\Space #\Tab) string))

(defun %after-indent (line)
  "LINE without the spaces and tabs it starts with."
  (string-left-trim '(#\Space #\Tab) line))

(defun %text-lines (text)
  "The lines of TEXT as a vector of strings, without line terminators."
  (coerce (mapcar (lambda (line) (string-right-trim '(#\Return) line))
                  (uiop:split-string text :separator '(#\Newline)))
          'vector))

(defun %table-line? (line)
  "True when LINE is a line of a table: its first character that is not a
blank is a bar."
  (uiop:string-prefix-p "|" (%after-indent line)))

(defun %separator-line? (line)
  "True when LINE, a table line, is a separator line, such as |---+---|."
  (uiop:string-prefix-p "|-" (%after-indent line)))

(defun %block-start? (line)
  "True when LINE opens a block, such as #+begin_example."
  (uiop:string-prefix-p "#+begin_" (string-downcase (%after-indent line))))

(defun %block-end? (line)
  "True when LINE closes a block, such as #+end_example."
  (uiop:string-prefix-p "#+end_" (string-downcase (%after-indent line))))

(defun %heading-level (line)
  "The number of stars that open LINE when it is a heading, otherwise NIL.
A heading is one or more stars at the start of the line and then a space,
so a line that starts with bold text is not one."
  (let ((stars (or (position #\* line :test-not #'char=) (length line))))
    (and (plusp stars)
         (< stars (length line))
         (char= #\Space (char line stars))
         stars)))

(defun %table-cells (line)
  "The trimmed cells of LINE, a table line: the texts between its bars. A
bar at the end of the line closes the last cell; without one, the last cell
runs to the end of the line."
  (let* ((text (string-right-trim '(#\Space #\Tab) (%after-indent line)))
         (end (if (and (> (length text) 1)
                       (char= #\| (char text (1- (length text)))))
                  (1- (length text))
                  (length text))))
    (mapcar #'%blank-trim (uiop:split-string (subseq text 1 end) :separator "|"))))

(defun %terminal-line? (line)
  "True when LINE names terminal states."
  (uiop:string-prefix-p "Terminal states:" (%after-indent line)))

(defun %terminal-state-names (line)
  "The names that LINE, a terminal-states line, gives before its first full
stop, as written; the empty list for \"none\". The names are separated by
commas (verification plan, \"State and event matrices\")."
  (let* ((text (subseq (%after-indent line) (length "Terminal states:")))
         (names (remove "" (mapcar #'%blank-trim
                                   (uiop:split-string
                                    (subseq text 0 (or (position #\. text) (length text)))
                                    :separator ","))
                        :test #'string=)))
    (if (equal names '("none")) '() names)))

(defun %org-table (numbered-lines heading)
  "The ORG-TABLE of NUMBERED-LINES, a list of (NUMBER . LINE) conses of
consecutive table lines in order, under HEADING."
  (let ((rows (mapcar (lambda (entry)
                        (make-org-row :line (car entry) :cells (%table-cells (cdr entry))))
                      (remove-if #'%separator-line? numbered-lines :key #'cdr))))
    (make-org-table :line (car (first numbered-lines))
                    :heading heading
                    :header (first rows)
                    :rows (rest rows))))

(defun %org-elements (lines)
  "The headings, tables and terminal-states lines of LINES, a vector of the
lines of an Org text, in order. Nothing between a #+begin_ line and the
next #+end_ line is read: a diagram in an example block is no table."
  (nlet next ((index 0) (in-block? nil) (heading nil) (table '()) (elements '()))
    ;; TABLE holds the (NUMBER . LINE) conses of the table being read, last
    ;; first; WITH-TABLE is ELEMENTS with that table added once it ends.
    (flet ((with-table ()
             (if table (cons (%org-table (reverse table) heading) elements) elements)))
      (if (>= index (length lines))
          (nreverse (with-table))
          (let* ((line (aref lines index))
                 (number (1+ index))
                 (level (%heading-level line)))
            (cond (in-block?
                   (next (1+ index) (not (%block-end? line)) heading '() elements))
                  ((%table-line? line)
                   (next (1+ index) nil heading (cons (cons number line) table) elements))
                  ((%block-start? line)
                   (next (1+ index) t heading '() (with-table)))
                  (level
                   (let ((new (make-org-heading :level level
                                                :text (%blank-trim (subseq line (1+ level)))
                                                :line number)))
                     (next (1+ index) nil new '() (cons new (with-table)))))
                  ((%terminal-line? line)
                   (next (1+ index) nil heading '()
                         (cons (make-org-terminal-line :line number
                                                       :heading heading
                                                       :states (%terminal-state-names line))
                               (with-table))))
                  (t (next (1+ index) nil heading '() (with-table)))))))))

(defun read-org-document (name text)
  "The ORG-DOCUMENT of TEXT, an Org text, named NAME."
  (check-type name string)
  (check-type text string)
  (let ((lines (%text-lines text)))
    (make-org-document :name name :lines lines :elements (%org-elements lines))))

(defun document-headings (document)
  "The headings of DOCUMENT, an ORG-DOCUMENT, in order."
  (check-type document org-document)
  (remove-if-not #'org-heading? (org-document-elements document)))

(defun document-tables (document)
  "The tables of DOCUMENT, an ORG-DOCUMENT, in order."
  (check-type document org-document)
  (remove-if-not #'org-table? (org-document-elements document)))

(defun plain-text (text)
  "TEXT without Org's verbatim and code marks (= and ~), with each run of
blanks made one space and the ends trimmed: the form in which the lint
compares state names, rule keys and header cells."
  (check-type text string)
  (format nil "~{~A~^ ~}"
          (remove "" (uiop:split-string (remove-if (lambda (character)
                                                     (member character '(#\= #\~)))
                                                   text)
                                        :separator '(#\Space #\Tab))
                  :test #'string=)))
