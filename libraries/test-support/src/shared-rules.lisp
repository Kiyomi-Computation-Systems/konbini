(in-package #:konbini.lib.test-support)

;;;; The model lint's rule shared-rule-citation (verification plan, "Shared
;;;; rules in the state models"). A state model cites the owning record of
;;;; each of six shared rules in one table, in a section "* Shared rules".
;;;; The lint proves that the model names the owning record of every rule
;;;; it uses, that it points to headings it has, and that a model which
;;;; says it does not use a rule neither runs that rule's conformance groups
;;;; nor uses its terms. It does not detect a restatement.

(defstruct (shared-rule (:copier nil) (:predicate nil))
  "A shared rule: its KEY; the CITATIONS a model that uses it must give in
the \"Owning record\" cell; its MARKERS, terms that a model which does not
use it may not contain outside the \"Shared rules\" section, matched as
written, and its ANY-CASE-MARKERS, matched in any letter case; and the
GROUPS of ADR 0018's conformance suites that it maps to (failure case 4)."
  (key "" :read-only t :type string)
  (citations '() :read-only t :type list)
  (markers '() :read-only t :type list)
  (any-case-markers '() :read-only t :type list)
  (groups '() :read-only t :type list))

(defun shared-rules ()
  "The six shared rules, as the verification plan fixes them: its table of
rule keys, and its failure case 4 for the groups. SHARED-RULE-TABLE-FINDINGS
compares the keys, citations and marker terms with the plan's table."
  (list (make-shared-rule :key "lease-handling"
                          :citations '("ADR 0007" "konbini.lib.leases")
                          :markers '("stale-lease" "process-recoveries")
                          :groups '("lease-token-expiry-drain" "lease-attempts-backoff"))
        (make-shared-rule :key "deletion-fence"
                          :citations '("ADR 0012" "konbini.lib.deletion")
                          :markers '("subject-deleted")
                          :groups '("deletion-participant" "request-stage-fence"))
        (make-shared-rule :key "participant-port"
                          :citations '("ADR 0012" "ADR 0002")
                          :markers '("already-purged" "acknowledged-no-data")
                          :groups '("deletion-participant"))
        (make-shared-rule :key "idempotency-cleanup"
                          :citations '("ADR 0003" "konbini.lib.idempotency")
                          :markers '("idempotency-key-reused")
                          :groups '("idempotency-gate"))
        (make-shared-rule :key "stage-order"
                          :citations '("ADR 0018" "konbini.lib.http")
                          :markers '("validation-failed" "revision-precondition-failed")
                          :groups '("request-stage-order"))
        (make-shared-rule :key "fetch-safety"
                          :citations '("ADR 0018" "konbini.lib.fetch")
                          :any-case-markers '("redirect")
                          :groups '("fetch-targets"))))

(alexandria:define-constant +shared-rules-header+
    '("Rule" "Owning record" "Used" "Service-specific part")
  :test #'equal
  :documentation "The header of the table of a \"Shared rules\" section.")

(defun %section-end (document heading)
  "The number of the line that ends the section of HEADING, an ORG-HEADING
of DOCUMENT: the line of the next heading of the same or a higher level, or
the line after the last."
  (let ((next (find-if (lambda (other)
                         (and (> (org-heading-line other) (org-heading-line heading))
                              (<= (org-heading-level other) (org-heading-level heading))))
                       (document-headings document))))
    (if next
        (org-heading-line next)
        (1+ (length (org-document-lines document))))))

(defun %heading-at (document line)
  "The ORG-HEADING of DOCUMENT that LINE stands under, or NIL."
  (find-if (lambda (heading) (<= (org-heading-line heading) line))
           (document-headings document)
           :from-end t))

(defun %delimited-strings (text delimiter)
  "The strings between pairs of DELIMITER, a character, in TEXT, in order.
A delimiter that has no partner opens nothing."
  (nlet next ((pieces (rest (uiop:split-string text :separator (string delimiter))))
              (found '()))
    (if (or (endp pieces) (endp (rest pieces)))
        (nreverse found)
        (next (cddr pieces) (cons (first pieces) found)))))

(defun %quoted-strings (text)
  "The strings between pairs of double quotes in TEXT, in order."
  (%delimited-strings text #\"))

(defun %marker-lines (document start end marker any-case?)
  "The numbers of the lines of DOCUMENT before line START or from line END
on that contain MARKER, in any letter case when ANY-CASE? is true."
  (let ((lines (org-document-lines document)))
    (remove-if-not (lambda (number)
                     (and (or (< number start) (>= number end))
                          (search marker (aref lines (1- number))
                                  :test (if any-case? #'char-equal #'char=))))
                   (iota (length lines) :start 1))))

(defun %row-cells-of (row width)
  "The first WIDTH cells of ROW, an ORG-ROW, as a list of exactly WIDTH
strings: a cell the row lacks is empty."
  (let ((cells (org-row-cells row)))
    (append (subseq cells 0 (min width (length cells)))
            (make-list (max 0 (- width (length cells))) :initial-element ""))))

(defun %no-row-findings (document row rule groups start end)
  "The findings on ROW, a row of DOCUMENT's \"Shared rules\" table that
says no for RULE, a SHARED-RULE: failure case 4 for each of GROUPS that
RULE maps to and for each marker term of RULE outside lines START to END,
and case 5 when the row gives no reason."
  (let ((key (shared-rule-key rule))
        (heading (%heading-at document (org-row-line row))))
    (append
     (mapcar (lambda (group)
               (%finding document "shared-rule-citation/4" (org-row-line row) heading key
                         "~A says no, and the conformance assignment gives the service the group ~A"
                         key group))
             (remove-if-not (lambda (group) (member group (shared-rule-groups rule) :test #'string=))
                            groups))
     (mappend (lambda (marker)
                (let ((lines (%marker-lines document start end (car marker) (cdr marker))))
                  (and lines
                       (list (%finding document "shared-rule-citation/4" (first lines)
                                       (%heading-at document (first lines)) key
                                       "~A says no, and its marker term \"~A\" stands here~[~:;, and on ~:*~D more line~:P~]"
                                       key (car marker) (1- (length lines)))))))
              (append (mapcar (lambda (marker) (cons marker nil)) (shared-rule-markers rule))
                      (mapcar (lambda (marker) (cons marker t)) (shared-rule-any-case-markers rule))))
     (and (ematch (%row-cells-of row 4)
            ((list _ _ _ specific) (string= "" specific)))
          (list (%finding document "shared-rule-citation/5" (org-row-line row) heading key
                          "~A says no and its \"Service-specific part\" gives no reason" key))))))

(defun %yes-row-findings (document row rule headings)
  "The findings on ROW, a row of DOCUMENT's \"Shared rules\" table that
says yes for RULE, a SHARED-RULE: failure case 5 for each citation string
its \"Owning record\" cell lacks, and case 6 when its \"Service-specific
part\" quotes nothing or quotes a string that is not in HEADINGS, a hash
table of the texts of the model's headings."
  (let ((key (shared-rule-key rule))
        (heading (%heading-at document (org-row-line row)))
        (quoted (ematch (%row-cells-of row 4)
                  ((list _ _ _ specific) (%quoted-strings specific)))))
    (append
     (mapcar (lambda (citation)
               (%finding document "shared-rule-citation/5" (org-row-line row) heading key
                         "~A says yes and its \"Owning record\" lacks \"~A\"" key citation))
             (let ((owning (ematch (%row-cells-of row 4)
                             ((list _ owning _ _) owning))))
               (remove-if (lambda (citation) (search citation owning)) (shared-rule-citations rule))))
     (if (endp quoted)
         (list (%finding document "shared-rule-citation/6" (org-row-line row) heading key
                         "~A says yes and its \"Service-specific part\" quotes no heading" key))
         (mapcar (lambda (text)
                   (%finding document "shared-rule-citation/6" (org-row-line row) heading key
                             "~A quotes \"~A\", which is the text of no heading of the model"
                             key text))
                 (remove-if (lambda (text) (gethash text headings)) quoted))))))

(defun %shared-rule-row-findings (document table groups start end)
  "The findings on the rows of TABLE, the \"Shared rules\" table of
DOCUMENT, whose section runs from line START to before line END: cases 2
to 6, and a case-2 finding at the table for each key no row gives."
  (let ((rules (shared-rules))
        (headings (%string-set (mapcar #'org-heading-text (document-headings document))))
        (seen (make-hash-table :test 'equal)))
    (let ((row-findings
            (nlet next ((rows (org-table-rows table)) (findings '()))
              (if (endp rows)
                  (nreverse findings)
                  (let* ((row (first rows))
                         (key (ematch (%row-cells-of row 3)
                                ((list key _ _) (plain-text key))))
                         (rule (find key rules :key #'shared-rule-key :test #'string=))
                         (used (ematch (%row-cells-of row 3)
                                 ((list _ _ used) (plain-text used))))
                         (heading (%heading-at document (org-row-line row)))
                         (found
                           (cond ((null rule)
                                  (list (%finding document "shared-rule-citation/2" (org-row-line row)
                                                  heading key
                                                  "\"~A\" is not one of the six rule keys" key)))
                                 ((gethash key seen)
                                  (list (%finding document "shared-rule-citation/2" (org-row-line row)
                                                  heading key
                                                  "a second row for ~A" key)))
                                 ((string= used "yes") (%yes-row-findings document row rule headings))
                                 ((string= used "no") (%no-row-findings document row rule groups start end))
                                 (t (list (%finding document "shared-rule-citation/3" (org-row-line row)
                                                    heading key
                                                    "the \"Used\" cell of ~A is \"~A\", neither yes nor no"
                                                    key used))))))
                    (setf (gethash key seen) t)
                    (next (rest rows) (revappend found findings)))))))
      (append row-findings
              (mapcar (lambda (rule)
                        (%finding document "shared-rule-citation/2" (org-table-line table)
                                  (org-table-heading table) (shared-rule-key rule)
                                  "the table has no row for ~A" (shared-rule-key rule)))
                      (remove-if (lambda (rule) (gethash (shared-rule-key rule) seen)) rules))))))

(defun shared-rule-citation-findings (document groups)
  "The findings of the rule shared-rule-citation on DOCUMENT, an
ORG-DOCUMENT, a state model whose service the checked-in copy of ADR 0018's
assignment gives GROUPS, a list of group names. The rule is
\"shared-rule-citation/N\" for the plan's failure case N:

1. no top-level heading \"Shared rules\", more than one, no table in the
   section with exactly the header of +SHARED-RULES-HEADER+, or a second
   table;
2. no row for one of the six keys, two rows for one key, or a row whose key
   is not one of them;
3. a \"Used\" cell that is neither yes nor no;
4. a row says no, and GROUPS hold a group of its rule, or a marker term of
   its rule stands in the model outside the section;
5. a yes row's \"Owning record\" lacks a citation string of its rule, or a
   no row's \"Service-specific part\" is empty;
6. a yes row's \"Service-specific part\" quotes no heading, or quotes a
   string that is not the text of a heading of the model."
  (check-type document org-document)
  (check-type groups list)
  (let ((headings (remove-if-not (lambda (heading)
                                   (and (= 1 (org-heading-level heading))
                                        (string= "Shared rules" (org-heading-text heading))))
                                 (document-headings document))))
    (cond ((endp headings)
           (list (%finding document "shared-rule-citation/1" nil nil nil
                           "the model has no top-level heading \"Shared rules\"")))
          ((rest headings)
           (list (%finding document "shared-rule-citation/1" (org-heading-line (second headings))
                           (second headings) nil
                           "a second \"Shared rules\" section; line ~D opens the first"
                           (org-heading-line (first headings)))))
          (t
           (let* ((heading (first headings))
                  (start (org-heading-line heading))
                  (end (%section-end document heading))
                  (tables (remove-if-not (lambda (table) (< start (org-table-line table) end))
                                         (document-tables document)))
                  (table (find +shared-rules-header+ tables :key #'%header-cells :test #'equal)))
             (if (null table)
                 (list (%finding document "shared-rule-citation/1" start heading nil
                                 "the section has no table with the header |~{ ~A |~}"
                                 +shared-rules-header+))
                 (append (mapcar (lambda (other)
                                   (%finding document "shared-rule-citation/1" (org-table-line other)
                                             heading nil "a second table in the section"))
                                 (remove table tables))
                         (%shared-rule-row-findings document table groups start end))))))))

(defun shared-rule-table-findings (plan)
  "The findings where PLAN, the verification plan as an ORG-DOCUMENT, and
SHARED-RULES disagree. The plan's table is the one whose first column is
headed \"Rule key\" (\"Shared rules in the state models\"); its citations
and marker terms are the verbatim strings, =like this=, of its fourth and
fifth columns.

- shared-rule-table/missing: the plan has no such table;
- shared-rule-table/key: a key of the table that SHARED-RULES lacks, or one
  of SHARED-RULES that the table lacks;
- shared-rule-table/citations, shared-rule-table/markers: the citation
  strings or the marker terms of a key differ, or come in another order."
  (check-type plan org-document)
  (let ((table (find-if (lambda (table) (%first-header-cell? table "Rule key"))
                        (document-tables plan)))
        (rules (shared-rules)))
    (if (null table)
        (list (%finding plan "shared-rule-table/missing" nil nil nil
                        "the plan has no table whose first column is headed \"Rule key\""))
        (let ((keys (%string-set (mapcar #'%row-id-text (org-table-rows table)))))
          (append
           (mappend
            (lambda (row)
              (let* ((key (%row-id-text row))
                     (rule (find key rules :key #'shared-rule-key :test #'string=))
                     (citations (ematch (%row-cells-of row 5)
                                  ((list _ _ _ cell _) (%delimited-strings cell #\=))))
                     (markers (ematch (%row-cells-of row 5)
                                ((list _ _ _ _ cell) (%delimited-strings cell #\=)))))
                (flet ((finding (name control &rest arguments)
                         (list (apply #'%finding plan name (org-row-line row) (org-table-heading table)
                                      key control arguments))))
                  (cond ((null rule)
                         (finding "shared-rule-table/key" "the plan's key ~A is not one of the lint's" key))
                        (t
                         (append
                          (and (not (equal citations (shared-rule-citations rule)))
                               (finding "shared-rule-table/citations"
                                        "the plan gives ~A the citations ~{\"~A\"~^ and ~}, the lint ~{\"~A\"~^ and ~}"
                                        key citations (shared-rule-citations rule)))
                          (and (not (equal markers (append (shared-rule-markers rule)
                                                           (shared-rule-any-case-markers rule))))
                               (finding "shared-rule-table/markers"
                                        "the plan gives ~A the marker terms ~{\"~A\"~^, ~}, the lint ~{\"~A\"~^, ~}"
                                        key markers (append (shared-rule-markers rule)
                                                            (shared-rule-any-case-markers rule))))))))))
            (org-table-rows table))
           (mapcar (lambda (rule)
                     (%finding plan "shared-rule-table/key" (org-table-line table) (org-table-heading table)
                               (shared-rule-key rule)
                               "the plan's table has no row for the lint's key ~A" (shared-rule-key rule)))
                   (remove-if (lambda (rule) (gethash (shared-rule-key rule) keys)) rules)))))))
