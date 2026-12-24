(in-package #:konbini.lib.test-support.tests)

;;; The model and traceability lint (verification plan, "Layer 0"). Each
;;; check is a pure function of read text. The fixtures are under
;;; tests/fixtures/model-lint/: positive.org passes every check, and each
;;; negative fixture is that text with one defect. A test that needs a
;;; defect the plan does not list as a fixture makes it from positive.org
;;; with an edit, so the edit is in plain sight.

(defun fixture-text (name)
  "The text of the model-lint fixture file NAME."
  (uiop:read-file-string
   (asdf:system-relative-pathname "konbini.lib.test-support"
                                  (format nil "tests/fixtures/model-lint/~A" name))))

(defun edited (text edits)
  "TEXT with each of EDITS, a list (OLD NEW) of strings, applied in turn:
the one occurrence of OLD replaced by NEW. An edit whose OLD is not in the
text is an error, so that no test runs on an unedited fixture."
  (reduce (lambda (text edit)
            (let ((start (search (first edit) text)))
              (unless start
                (error "The fixture text has no ~S." (first edit)))
              (concatenate 'string (subseq text 0 start) (second edit)
                           (subseq text (+ start (length (first edit)))))))
          edits
          :initial-value text))

(defun fixture-document (name &rest edits)
  "The model-lint fixture file NAME, with EDITS applied (see EDITED), read
as an Org document named NAME."
  (read-org-document name (edited (fixture-text name) edits)))

(defun finding-rules (findings)
  "The rule of each of FINDINGS, in order."
  (mapcar #'lint-finding-rule findings))

(defun finding-lines (findings)
  "The line of each of FINDINGS, in order."
  (mapcar #'lint-finding-line findings))

;;; The Org reader.

(define-test org-reader-reads-headings
  (let ((headings (document-headings
                   (read-org-document "t" (lines-text "* One"
                                                      "text"
                                                      "** Two  words "
                                                      "*bold* is no heading"
                                                      "***Three is none either")))))
    (is equal '(1 2) (mapcar #'org-heading-level headings))
    (is equal '("One" "Two  words") (mapcar #'org-heading-text headings))
    (is equal '(1 3) (mapcar #'org-heading-line headings))))

(define-test org-reader-reads-a-table-under-its-heading
  (let* ((document (read-org-document "t" (lines-text "* Top"
                                                      "** Machine"
                                                      ""
                                                      "  | ID | Event |"
                                                      "  |----+-------|"
                                                      "  | A-01 |  go  |"
                                                      "  | A-02 |"
                                                      "  | A-03 | | stop"
                                                      "after")))
         (table (first (document-tables document))))
    (is = 1 (length (document-tables document)))
    (is = 4 (org-table-line table))
    (is equal "Machine" (org-heading-text (org-table-heading table)))
    (is equal '("ID" "Event") (org-row-cells (org-table-header table)))
    (is equal '(6 7 8) (mapcar #'org-row-line (org-table-rows table)))
    (is equal '(("A-01" "go") ("A-02") ("A-03" "" "stop"))
        (mapcar #'org-row-cells (org-table-rows table)))))

(define-test org-reader-ends-a-table-at-a-line-that-is-not-a-row
  (let ((tables (document-tables (read-org-document "t" (lines-text "| a |"
                                                                    ""
                                                                    "| b |"
                                                                    "| c |")))))
    (is equal '(1 3) (mapcar #'org-table-line tables))
    (is equal '(() (("c")))
        (mapcar (lambda (table) (mapcar #'org-row-cells (org-table-rows table))) tables))))

(define-test org-reader-reads-nothing-inside-a-block
  (let ((document (read-org-document "t" (lines-text "* Before"
                                                     "#+begin_example"
                                                     "* not a heading"
                                                     "| not | a table |"
                                                     "Terminal states: none."
                                                     "#+END_EXAMPLE"
                                                     "#+BEGIN_SRC lisp"
                                                     "| nor | this |"
                                                     "#+end_src"
                                                     "| a | table |"))))
    (is equal '("Before") (mapcar #'org-heading-text (document-headings document)))
    (is equal '(10) (mapcar #'org-table-line (document-tables document)))
    (is = 2 (length (org-document-elements document)))))

(define-test org-reader-reads-terminal-states-to-the-first-full-stop
  (let* ((document (read-org-document "t" (lines-text "* Matrix"
                                                      "Terminal states: =done=, gone away. Then =x=, y."
                                                      "Terminal states: none. Nothing ends."
                                                      "  Terminal states: =only=")))
         (lines (remove-if-not #'org-terminal-line? (org-document-elements document))))
    (is equal '(("=done=" "gone away") () ("=only="))
        (mapcar #'org-terminal-line-states lines))
    (is equal '(2 3 4) (mapcar #'org-terminal-line-line lines))
    (is equal "Matrix" (org-heading-text (org-terminal-line-heading (first lines))))))

(define-test org-reader-keeps-every-line
  (let ((document (read-org-document "t" (format nil "a~C~%b~%" #\Return))))
    (is equalp #("a" "b" "") (org-document-lines document))
    (is equal "t" (org-document-name document))))

(define-test org-reader-reads-the-positive-fixture
  (let ((document (fixture-document "positive.org")))
    (is equal '(12 26 34 47 62 69 78) (mapcar #'org-table-line (document-tables document)))
    (is equal '("Status" "Shared rules" "Lamp machine" "Lamp transition table"
                "LMP-01: switch on" "State and event matrix" "Bulb machine"
                "State and event matrix" "Traceability")
        (mapcar #'org-heading-text (document-headings document)))))

;;; Every check passes the positive fixture.

(define-test model-lint-passes-the-positive-fixture
  (let ((document (fixture-document "positive.org")))
    (is equal '() (transition-id-findings document))
    (is equal '() (matrix-findings document "fixture"))))

;;; State and event matrices.

(define-test matrix-lint-rejects-a-machine-with-one-empty-cell
  ;; The first failing contract of WP2 (phase-01-platform-spine.org).
  (let ((findings (matrix-findings (fixture-document "matrix-empty-cell.org") "fixture")))
    (is equal '("matrix/empty-cell") (finding-rules findings))
    (is equal '(49) (finding-lines findings))
    (is equal "off / switch off" (lint-finding-subject (first findings)))
    (is equal "matrix-empty-cell.org" (lint-finding-file (first findings)))))

(define-test matrix-lint-rejects-a-cell-beyond-the-header
  (let ((findings (matrix-findings
                   (fixture-document "positive.org"
                                     '("| =off= | LMP-01 | =already-off= | LMP-04 |"
                                       "| =off= | LMP-01 | =already-off= | LMP-04 | extra |"))
                   "fixture")))
    (is equal '("matrix/cell-without-event") (finding-rules findings))
    (is equal '(49) (finding-lines findings))))

(define-test matrix-lint-counts-a-missing-cell-and-an-empty-header-cell-as-empty
  (let ((findings (matrix-findings
                   (fixture-document "positive.org"
                                     '("| State | switch on | switch off | break |"
                                       "| State | switch on |  | break |")
                                     '("| =off= | LMP-01 | =already-off= | LMP-04 |"
                                       "| =off= | LMP-01 | =already-off= |"))
                   "fixture")))
    (is equal '("matrix/empty-cell" "matrix/empty-cell") (finding-rules findings))
    (is equal '(47 49) (finding-lines findings))
    (is equal "off / break" (lint-finding-subject (second findings)))))

(defun matrix-cell-findings (cell)
  "The matrix findings on positive.org with CELL, a string, in the place of
the cell of the state off under switch off."
  (matrix-findings (fixture-document "positive.org"
                                     (list "| =off= | LMP-01 | =already-off= | LMP-04 |"
                                           (format nil "| =off= | LMP-01 | ~A | LMP-04 |" cell)))
                   "fixture"))

(define-test matrix-lint-counts-a-cell-of-whitespace-of-any-kind-as-empty
  (flet ((chars (&rest characters) (coerce characters 'string)))
    (dolist (cell (list (chars (code-char #xA0))
                        (chars #\Space (code-char #xA0) #\Tab)
                        (chars (code-char #x2003) (code-char #x3000))
                        (chars (code-char #x202F))))
      (is equal '("matrix/empty-cell") (finding-rules (matrix-cell-findings cell))
          "the cell ~S" cell)
      (is equal '(49) (finding-lines (matrix-cell-findings cell))))))

(define-test matrix-lint-counts-a-cell-of-dashes-only-as-empty
  (dolist (cell '("-" "--" "---" "–" "—" "-–—" " - "))
    (is equal '("matrix/empty-cell") (finding-rules (matrix-cell-findings cell))
        "the cell ~S" cell)))

(define-test matrix-lint-counts-nothing-else-as-empty
  (dolist (cell '("TBD" "n/a" "none" "-x" "a-b" "." "0" "cannot occur: -"))
    (is equal '() (finding-rules (matrix-cell-findings cell)) "the cell ~S" cell)))

(define-test matrix-lint-rejects-a-row-id-that-stands-in-no-cell
  (let ((findings (matrix-findings (fixture-document "matrix-row-id-not-in-cell.org") "fixture")))
    (is equal '("matrix/row-id-not-in-cell") (finding-rules findings))
    (is equal '(37) (finding-lines findings))
    (is equal "LMP-02" (lint-finding-subject (first findings)))))

(define-test matrix-lint-does-not-count-an-id-in-a-column-header
  ;; The header names the event; a cell gives the answer.
  (is equal '("matrix/row-id-not-in-cell")
      (finding-rules
       (matrix-findings (fixture-document "matrix-row-id-not-in-cell.org"
                                          '("| switch off | break |"
                                            "| switch off (LMP-02) | break |"))
                        "fixture"))))

(define-test matrix-lint-exempts-the-rows-the-plan-lists
  ;; Koseki's REC-01 to REC-05, Tenki's ADM-..., Shimbun's RT-17: rows that
  ;; act on no state of a machine stand in no matrix, and their tables need
  ;; none. Withdrawn rows need no cell either: positive.org has LMP-03.
  (flet ((findings-with (id model)
           (finding-rules
            (matrix-findings
             (fixture-document "positive.org"
                               (list "| bulb | BLB-01, BLB-02 |"
                                     (lines-text "| bulb | BLB-01, BLB-02 |"
                                                 ""
                                                 "* Rows that act on no state"
                                                 ""
                                                 "| ID | Finding | Action |"
                                                 "|----+---------+--------|"
                                                 (format nil "| ~A | a finding | an action |" id))))
             model))))
    (is equal '() (findings-with "REC-01" "koseki"))
    (is equal '() (findings-with "REC-05" "koseki"))
    (is equal '() (findings-with "ADM-07" "tenki"))
    (is equal '() (findings-with "RT-17" "shimbun"))
    (is equal '("matrix/missing" "matrix/row-id-not-in-cell") (findings-with "REC-06" "koseki"))
    (is equal '("matrix/missing" "matrix/row-id-not-in-cell") (findings-with "REC-01" "akaibu"))
    (is equal '("matrix/missing" "matrix/row-id-not-in-cell") (findings-with "RT-16" "shimbun"))
    (is equal '("matrix/missing" "matrix/row-id-not-in-cell") (findings-with "LOC-01" "tenki"))))

(define-test matrix-lint-rejects-a-terminal-state-that-is-not-a-row
  (let ((findings (matrix-findings (fixture-document "matrix-terminal-not-row.org") "fixture")))
    (is equal '("matrix/terminal-not-row") (finding-rules findings))
    (is equal '(53) (finding-lines findings))
    (is equal "melted" (lint-finding-subject (first findings)))))

(define-test matrix-lint-rejects-a-matrix-without-a-terminal-states-line
  (let ((findings (matrix-findings (fixture-document "matrix-no-terminal-line.org") "fixture")))
    (is equal '("matrix/terminal-line-missing") (finding-rules findings))
    (is equal '(47) (finding-lines findings))))

(define-test matrix-lint-reads-a-terminal-line-only-before-the-next-heading
  (is equal '("matrix/terminal-line-missing")
      (finding-rules
       (matrix-findings (fixture-document "positive.org"
                                          '("Terminal states: =broken=."
                                            "*** Notes

Terminal states: =broken=."))
                        "fixture"))))

(define-test matrix-lint-rejects-a-machine-without-a-matrix
  (let ((findings (matrix-findings (fixture-document "matrix-missing.org") "fixture")))
    ;; BLB-01 then stands in no cell either; BLB-02 does, in the lamp's.
    (is equal '("matrix/missing" "matrix/row-id-not-in-cell") (finding-rules findings))
    (is equal '(62 64) (finding-lines findings))))

(define-test matrix-exempt-holds-the-plan-list-and-nothing-else
  ;; Tenki: every ADM- row.
  (dolist (id '("ADM-01" "ADM-07" "ADM-12" "ADM-99"))
    (true (matrix-exempt? "tenki" id) "~A of tenki" id))
  ;; Koseki: REC-01 to REC-05.
  (dolist (id '("REC-01" "REC-02" "REC-03" "REC-04" "REC-05"))
    (true (matrix-exempt? "koseki" id) "~A of koseki" id))
  ;; Shimbun: RT-17.
  (true (matrix-exempt? "shimbun" "RT-17"))
  ;; A near miss of each is no exemption.
  (dolist (id '("REC-06" "REC-00" "REC-1" "XREC-01"))
    (false (matrix-exempt? "koseki" id) "~A of koseki" id))
  (dolist (id '("RT-16" "RT-18" "RT-1" "XRT-17"))
    (false (matrix-exempt? "shimbun" id) "~A of shimbun" id))
  (dolist (id '("BRK-01" "XADM-01" "ADM"))
    (false (matrix-exempt? "tenki" id) "~A of tenki" id))
  (dolist (model '("koseki" "akaibu" "shimbun" "lifecycle"))
    (false (matrix-exempt? model "ADM-01") "ADM-01 of ~A" model))
  (dolist (model '("akaibu" "shimbun" "tenki" "lifecycle"))
    (false (matrix-exempt? model "REC-01") "REC-01 of ~A" model))
  (dolist (model '("koseki" "akaibu" "tenki" "lifecycle"))
    (false (matrix-exempt? model "RT-17") "RT-17 of ~A" model))
  ;; The withdrawn rows SES-08 and MO-05 are exempt as withdrawn rows, in
  ;; any model, and are no exemption of MATRIX-EXEMPT?.
  (false (matrix-exempt? "koseki" "SES-08"))
  (false (matrix-exempt? "shimbun" "MO-05")))

(define-test matrix-lint-exempts-a-withdrawn-row-and-not-a-live-one
  (flet ((findings-with (id event model)
           (finding-rules
            (matrix-findings
             (fixture-document "positive.org"
                               (list "| bulb | BLB-01, BLB-02 |"
                                     (lines-text "| bulb | BLB-01, BLB-02 |"
                                                 ""
                                                 "* Rows that act on no state"
                                                 ""
                                                 "| ID | Event | Source | Target |"
                                                 "|----+-------+--------+--------|"
                                                 (format nil "| ~A | ~A | none | none |" id event))))
             model))))
    (dolist (model '("koseki" "shimbun"))
      (is equal '() (findings-with "SES-08" "withdrawn (was: replay secret issuance)" model))
      (is equal '() (findings-with "MO-05" "withdrawn (was: a motion)" model))
      (is equal '("matrix/missing" "matrix/row-id-not-in-cell")
          (findings-with "SES-08" "replay secret issuance" model)))))

;;; Transition IDs.

(define-test transition-rows-reads-the-ids-and-the-withdrawn-rows
  (is equal '(("LMP-01" nil 36) ("LMP-02" nil 37) ("LMP-03" t 38) ("LMP-04" nil 39)
              ("BLB-01" nil 64) ("BLB-02" nil 65))
      (mapcar (lambda (row)
                (list (transition-row-id row) (transition-row-withdrawn? row)
                      (transition-row-line row)))
              (transition-rows (fixture-document "positive.org")))))

(define-test cited-transition-ids-reads-whole-ids-only
  (is equal '("SVC-06" "SVC-07" "APP-05")
      (cited-transition-ids "SVC-06 or SVC-07 (inside their release); APP-05"))
  (is equal '("DEL-07" "CACHE-13") (cited-transition-ids "DEL-07's case, then =CACHE-13=."))
  (is equal '() (cited-transition-ids "SHB-RET-12 MD-KOS-03 KAC-01--KAC-12 xKAC-01 KAC-01x KAC- -01")))

(define-test transition-id-lint-rejects-an-id-that-two-rows-define
  (let ((findings (transition-id-findings (fixture-document "duplicate-id.org"))))
    (is equal '("transition-id/duplicate") (finding-rules findings))
    (is equal '(66) (finding-lines findings))
    (is equal "LMP-02" (lint-finding-subject (first findings)))))

(define-test transition-id-lint-counts-a-withdrawn-row-as-a-definition
  (is equal '("transition-id/duplicate")
      (finding-rules (transition-id-findings
                      (fixture-document "positive.org"
                                        '("| BLB-02 | drop | fitted | loose |"
                                          "| BLB-02 | drop | fitted | loose |
| LMP-03 | dim | on | on |"))))))

(define-test transition-id-lint-takes-an-id-outside-a-transition-table-for-a-citation
  ;; positive.org also cites IDs in a rule heading, a traceability table
  ;; and an example block.
  (is equal '()
      (transition-id-findings
       (fixture-document "positive.org"
                         '("* Traceability"
                           "* Races

| Race | Required result |
|------+-----------------|
| LMP-01 | the first switch wins |
| BLB-02 | the drop wins |

* Traceability")))))

(define-test transition-id-lint-rejects-a-row-that-is-not-an-id
  (let ((findings (transition-id-findings
                   (fixture-document "positive.org"
                                     '("| LMP-02 | switch off |" "| LMP-2b | switch off |")
                                     '("| BLB-01 | fit |" "|  | fit |")))))
    (is equal '("transition-id/malformed" "transition-id/malformed") (finding-rules findings))
    (is equal '(37 64) (finding-lines findings))
    (is equal "LMP-2b" (lint-finding-subject (first findings)))))

(defparameter *two-row-document*
  "* Machine

| ID | Event |
|----+-------|
| AA-01 | go |
| AA-02 | stop |
"
  "A document that defines AA-01 and AA-02 on lines 5 and 6.")

(define-test cross-document-id-lint-rejects-an-id-that-two-documents-define
  (let ((findings (cross-document-id-findings
                   (list (cons "one" (read-org-document "one.org" *two-row-document*))
                         (cons "two" (read-org-document
                                      "two.org" (edited *two-row-document*
                                                        '(("| AA-02 | stop |" "| AA-03 | stop |")))))))))
    (is equal '("transition-id/duplicate-across-documents") (finding-rules findings))
    (is equal '(5) (finding-lines findings))
    (is equal "AA-01" (lint-finding-subject (first findings)))
    (is equal "two.org" (lint-finding-file (first findings)))
    (true (search "one.org" (lint-finding-message (first findings))))
    (true (search "two.org" (lint-finding-message (first findings))))))

(define-test cross-document-id-lint-passes-documents-with-distinct-ids
  (is equal '() (cross-document-id-findings
                 (list (cons "one" (read-org-document "one.org" *two-row-document*))
                       (cons "two" (read-org-document
                                    "two.org" (edited *two-row-document*
                                                      '(("AA-01" "BB-01") ("AA-02" "BB-02")))))))))

(define-test cross-document-id-lint-leaves-a-duplicate-within-one-document-to-its-own-rule
  (is equal '() (cross-document-id-findings
                 (list (cons "one" (read-org-document
                                    "one.org" (edited *two-row-document*
                                                      '(("| AA-02 | stop |" "| AA-01 | stop |")))))))))

(define-test model-lint-reports-an-id-that-two-source-documents-define
  ;; The tenki document is the akaibu document's text: its six IDs are
  ;; defined twice.
  (let* ((sources (tree-sources))
         (akaibu (assoc (document-path "akaibu") sources :test #'string=))
         (findings (remove-if-not
                    (lambda (finding)
                      (string= "transition-id/duplicate-across-documents" (lint-finding-rule finding)))
                    (model-lint-findings
                     (mapcar (lambda (source)
                               (if (string= (car source) (document-path "tenki"))
                                   (cons (car source) (cdr akaibu))
                                   source))
                             sources)))))
    (is = 6 (length findings))
    (is equal (list (document-path "tenki")) (remove-duplicates (mapcar #'lint-finding-file findings)
                                                                 :test #'string=))
    (true (search (document-path "akaibu") (lint-finding-message (first findings))))))

;;; shared-rule-citation, its six failure cases.

(defun citation-findings (name groups &rest edits)
  "The shared-rule-citation findings on the fixture NAME with EDITS, for a
service that the conformance assignment gives GROUPS."
  (shared-rule-citation-findings (apply #'fixture-document name edits) groups))

(define-test shared-rule-citation-passes-the-positive-fixture
  (is equal '() (citation-findings "positive.org" '()))
  ;; A yes row needs no group, and a group needs a yes row.
  (is equal '() (citation-findings "positive.org" '("lease-token-expiry-drain" "lease-attempts-backoff"
                                                     "deletion-participant" "idempotency-gate"
                                                     "request-stage-order" "request-stage-fence"))))

(define-test shared-rule-citation-1-rejects-a-model-without-the-section
  (let ((findings (citation-findings "shared-rules-missing-section.org" '())))
    (is equal '("shared-rule-citation/1") (finding-rules findings))
    (is equal '(nil) (finding-lines findings))))

(define-test shared-rule-citation-1-rejects-a-second-section
  (let ((findings (citation-findings "positive.org" '()
                                     '("* Traceability" "* Shared rules

* Traceability"))))
    (is equal '("shared-rule-citation/1") (finding-rules findings))
    (is equal '(76) (finding-lines findings))))

(define-test shared-rule-citation-1-rejects-a-table-with-another-header
  (let ((findings (citation-findings "positive.org" '()
                                     '("| Rule | Owning record |" "| Rule | Owner |"))))
    (is equal '("shared-rule-citation/1") (finding-rules findings))
    (is equal '(10) (finding-lines findings))))

(define-test shared-rule-citation-1-rejects-a-second-table
  (let ((findings (citation-findings "positive.org" '()
                                     '("follows no redirect |" "follows no redirect |

| Note |
|------|
| the lamp is a fixture |"))))
    (is equal '("shared-rule-citation/1") (finding-rules findings))
    (is equal '(21) (finding-lines findings))))

(define-test shared-rule-citation-2-rejects-a-missing-row
  (let ((findings (citation-findings "shared-rules-missing-row.org" '())))
    (is equal '("shared-rule-citation/2") (finding-rules findings))
    (is equal '(12) (finding-lines findings))
    (is equal "participant-port" (lint-finding-subject (first findings)))))

(define-test shared-rule-citation-2-rejects-a-seventh-row
  (let ((findings (citation-findings "shared-rules-seventh-row.org" '())))
    (is equal '("shared-rule-citation/2") (finding-rules findings))
    (is equal '(19) (finding-lines findings))
    (is equal "audit-trail" (lint-finding-subject (first findings)))))

(define-test shared-rule-citation-2-rejects-two-rows-for-one-key
  (let ((findings (citation-findings "positive.org" '()
                                     '("| =fetch-safety= |" "| =stage-order= | ADR 0018; =konbini.lib.http= | yes | \"Lamp machine\" |
| =fetch-safety= |"))))
    (is equal '("shared-rule-citation/2") (finding-rules findings))
    (is equal '(19) (finding-lines findings))
    (is equal "stage-order" (lint-finding-subject (first findings)))))

(define-test shared-rule-citation-3-rejects-a-used-cell-that-is-neither-yes-nor-no
  (let ((findings (citation-findings "positive.org" '()
                                     '("| yes | \"State and event matrix\" |"
                                       "| maybe | \"State and event matrix\" |"))))
    (is equal '("shared-rule-citation/3") (finding-rules findings))
    (is equal '(18) (finding-lines findings))))

(define-test shared-rule-citation-4-rejects-no-and-a-marker-term
  (let ((findings (citation-findings "shared-rules-no-with-marker.org" '())))
    (is equal '("shared-rule-citation/4") (finding-rules findings))
    (is equal '(23) (finding-lines findings))
    (is equal "deletion-fence" (lint-finding-subject (first findings)))))

(define-test shared-rule-citation-4-rejects-no-for-stage-order-and-validation-failed
  (let ((findings (citation-findings "shared-rules-no-stage-order-marker.org" '())))
    (is equal '("shared-rule-citation/4") (finding-rules findings))
    (is equal '(43) (finding-lines findings))
    (is equal "stage-order" (lint-finding-subject (first findings)))))

(define-test shared-rule-citation-4-matches-a-marker-term-as-written
  ;; Only "redirect" is matched in any letter case: the marker terms of
  ;; stage-order are matched as written.
  (flet ((rules (term)
           (finding-rules (citation-findings "shared-rules-no-stage-order-marker.org" '()
                                             (list "=validation-failed=" (format nil "=~A=" term))))))
    (is equal '("shared-rule-citation/4") (rules "validation-failed"))
    (is equal '() (rules "Validation-Failed"))))

(define-test shared-rule-citation-4-rejects-no-for-fetch-safety-and-redirect-in-any-case
  (let ((findings (citation-findings "shared-rules-no-fetch-safety-redirect.org" '())))
    (is equal '("shared-rule-citation/4") (finding-rules findings))
    (is equal '(44) (finding-lines findings))
    (is equal "fetch-safety" (lint-finding-subject (first findings)))))

(define-test shared-rule-citation-4-rejects-no-for-a-rule-whose-group-the-service-runs
  ;; The copy of ADR 0018's assignment gives the service fetch-targets, and
  ;; the model says no for fetch-safety.
  (let ((findings (citation-findings "positive.org" '("idempotency-gate" "fetch-targets"))))
    (is equal '("shared-rule-citation/4") (finding-rules findings))
    (is equal '(19) (finding-lines findings))
    (is equal "fetch-safety" (lint-finding-subject (first findings)))))

(define-test shared-rule-citation-5-rejects-a-yes-row-without-a-citation-string
  (let ((findings (citation-findings "shared-rules-yes-without-citation.org" '())))
    (is equal '("shared-rule-citation/5") (finding-rules findings))
    (is equal '(14) (finding-lines findings))
    (is equal "lease-handling" (lint-finding-subject (first findings)))))

(define-test shared-rule-citation-5-rejects-a-no-row-without-a-reason
  (let ((findings (citation-findings "positive.org" '()
                                     '("| no | the lamp fetches nothing and follows no redirect |"
                                       "| no |  |"))))
    (is equal '("shared-rule-citation/5") (finding-rules findings))
    (is equal '(19) (finding-lines findings))))

(define-test shared-rule-citation-6-rejects-a-yes-row-that-quotes-no-heading-of-the-model
  (let ((findings (citation-findings "shared-rules-yes-unknown-heading.org" '())))
    (is equal '("shared-rule-citation/6") (finding-rules findings))
    (is equal '(14) (finding-lines findings))
    (is equal "lease-handling" (lint-finding-subject (first findings)))))

(define-test shared-rule-citation-6-rejects-a-yes-row-that-quotes-nothing
  (let ((findings (citation-findings "positive.org" '()
                                     '("| yes | \"Lamp machine\" |" "| yes | the whole lamp |"))))
    (is equal '("shared-rule-citation/6") (finding-rules findings))
    (is equal '(15) (finding-lines findings))))

;;; The coverage manifest.

(defun tsv (&rest fields)
  "FIELDS joined with tabs: a line of a tab-separated file."
  (format nil (format nil "~~{~~A~~^~C~~}" #\Tab) fields))

(defun lamp-row (id status &rest evidence)
  "A coverage-manifest line of the model akaibu for ID with STATUS and the
seven EVIDENCE cells, empty where EVIDENCE stops."
  (apply #'tsv "akaibu" "2026-12-21" id
         (append evidence (make-list (- 7 (length evidence)) :initial-element "") (list status))))

(defun manifest-findings (name &rest edits)
  "The coverage-manifest findings on the fixture NAME with EDITS, with
positive.org as the source document of the model akaibu."
  (coverage-manifest-findings name (edited (fixture-text name) edits)
                              (list (cons "akaibu" (fixture-document "positive.org")))))

(defparameter *complete-lamp-row*
  (lamp-row "LMP-01" "complete" "lamp-switches-on" "lamp-switch-on-guards"
            "not-applicable: the lamp has no durable state" "not-applicable: the lamp has no race"
            "not-applicable: nothing to recover" "FL-LMP-01" "")
  "The line of coverage.tsv for LMP-01, a complete row with every evidence
cell filled but the formal action, which may stay empty.")

(define-test coverage-manifest-passes-the-positive-fixture
  (is equal '() (manifest-findings "coverage.tsv"))
  ;; A model whose source document the lint was not given is not judged.
  (is equal '() (manifest-findings "coverage.tsv"
                                   (list (lamp-row "BLB-02" "planned")
                                         (format nil "~A~%~A" (lamp-row "BLB-02" "planned")
                                                 (tsv "tenki" "2026-12-21" "LOC-01" "" "" "" "" ""
                                                      "" "" "planned"))))))

(define-test coverage-manifest-rejects-a-manifest-that-lacks-a-live-id
  (let ((findings (manifest-findings "coverage-missing-live-id.tsv")))
    (is equal '("manifest/missing-row") (finding-rules findings))
    (is equal "LMP-02" (lint-finding-subject (first findings)))
    (is equal "coverage-missing-live-id.tsv" (lint-finding-file (first findings)))))

(define-test coverage-manifest-requires-a-row-for-a-retired-id
  (is equal '("manifest/missing-row")
      (finding-rules (manifest-findings "coverage.tsv"
                                        (list (format nil "~A~%" (lamp-row "LMP-03" "retired")) "")))))

(define-test coverage-manifest-rejects-an-id-that-no-table-defines
  (let ((findings (manifest-findings "coverage-unknown-id.tsv")))
    (is equal '("manifest/unknown-id") (finding-rules findings))
    (is equal '(8) (finding-lines findings))
    (is equal "LMP-09" (lint-finding-subject (first findings)))))

(define-test coverage-manifest-rejects-two-rows-for-one-id
  (let ((findings (manifest-findings "coverage.tsv"
                                     (list (lamp-row "BLB-02" "planned")
                                           (format nil "~A~%~A" (lamp-row "BLB-02" "planned")
                                                   (lamp-row "BLB-02" "planned"))))))
    (is equal '("manifest/duplicate-row") (finding-rules findings))
    (is equal '(8) (finding-lines findings))))

(define-test coverage-manifest-rejects-a-retired-id-that-is-not-marked-retired
  (is equal '("manifest/retired")
      (finding-rules (manifest-findings "coverage.tsv"
                                        (list (lamp-row "LMP-03" "retired")
                                              (lamp-row "LMP-03" "planned"))))))

(define-test coverage-manifest-rejects-a-live-id-marked-retired
  (is equal '("manifest/retired")
      (finding-rules (manifest-findings "coverage.tsv"
                                        (list (lamp-row "LMP-02" "planned")
                                              (lamp-row "LMP-02" "retired"))))))

(define-test coverage-manifest-rejects-a-retired-row-that-carries-evidence
  (let ((findings (manifest-findings "coverage.tsv"
                                     (list (lamp-row "LMP-03" "retired")
                                           (lamp-row "LMP-03" "retired" "" "" "" "" "" "FL-LMP-03")))))
    (is equal '("manifest/retired-evidence") (finding-rules findings))
    (is equal '(4) (finding-lines findings))))

(define-test coverage-manifest-rejects-a-complete-row-without-a-positive-test
  (is equal '("manifest/positive-test")
      (finding-rules (manifest-findings "coverage.tsv"
                                        (list "lamp-switches-on" ""))))
  (is equal '("manifest/positive-test")
      (finding-rules (manifest-findings "coverage.tsv"
                                        (list "lamp-switches-on" "not-applicable: no scenario"))))
  ;; A planned row needs none.
  (is equal '()
      (finding-rules (manifest-findings "coverage.tsv"
                                        (list *complete-lamp-row*
                                              (lamp-row "LMP-01" "planned"))))))

(define-test coverage-manifest-rejects-a-complete-row-with-an-empty-evidence-cell
  (let ((findings (manifest-findings "coverage.tsv" (list "FL-LMP-01" ""))))
    (is equal '("manifest/evidence-empty") (finding-rules findings))
    (is equal "LMP-01" (lint-finding-subject (first findings))))
  (is equal '("manifest/evidence-empty")
      (finding-rules (manifest-findings "coverage.tsv" (list "lamp-switch-on-guards" "")))))

(define-test coverage-manifest-rejects-not-applicable-without-a-reason
  (is equal '("manifest/not-applicable")
      (finding-rules (manifest-findings "coverage.tsv"
                                        (list "not-applicable: the lamp has no race"
                                              "not-applicable"))))
  (is equal '("manifest/not-applicable")
      (finding-rules (manifest-findings "coverage.tsv"
                                        (list (lamp-row "LMP-02" "planned")
                                              (lamp-row "LMP-02" "planned" "" "" "not-applicable:  "))))))

(define-test coverage-manifest-rejects-an-unknown-model-or-status
  (is equal '("manifest/status")
      (finding-rules (manifest-findings "coverage.tsv"
                                        (list (lamp-row "LMP-02" "planned")
                                              (lamp-row "LMP-02" "done")))))
  (is equal '("manifest/model" "manifest/missing-row")
      (finding-rules (manifest-findings "coverage.tsv"
                                        (list (lamp-row "LMP-02" "planned")
                                              (tsv "akaibu-bookmark" "2026-12-21" "LMP-02" "" ""
                                                   "" "" "" "" "" "planned"))))))

(define-test coverage-manifest-rejects-a-bad-header-or-row-width
  (is equal '("manifest/header")
      (finding-rules (manifest-findings "coverage.tsv" (list "transition_id" "id"))))
  (let ((findings (manifest-findings "coverage.tsv"
                                     (list (lamp-row "BLB-02" "planned")
                                           (tsv "akaibu" "2026-12-21" "BLB-02" "planned")))))
    (is equal '("manifest/shape" "manifest/missing-row") (finding-rules findings))
    (is equal '(7 nil) (finding-lines findings))))

;;; The verification plan's table of shared rules.

(define-test shared-rule-table-agrees-with-the-plan-fixture
  (is equal '() (shared-rule-table-findings (fixture-document "plan.org"))))

(define-test shared-rule-table-rejects-a-plan-that-says-otherwise
  (let ((findings (shared-rule-table-findings
                   (fixture-document "plan.org" '("=ADR 0003= and =konbini.lib.idempotency="
                                                  "=ADR 0003= and =konbini.lib.idem=")))))
    (is equal '("shared-rule-table/citations") (finding-rules findings))
    (is equal "idempotency-cleanup" (lint-finding-subject (first findings)))
    (is equal '(15) (finding-lines findings)))
  (is equal '("shared-rule-table/markers")
      (finding-rules (shared-rule-table-findings
                      (fixture-document "plan.org" '("=subject-deleted= |"
                                                     "=subject-deleted=, =subject-gone= |")))))
  (is equal '("shared-rule-table/key" "shared-rule-table/key")
      (finding-rules (shared-rule-table-findings
                      (fixture-document "plan.org" '("| =stage-order= |" "| =stage-ordering= |")))))
  (is equal '("shared-rule-table/missing")
      (finding-rules (shared-rule-table-findings
                      (fixture-document "plan.org" '("| Rule key |" "| Key |"))))))

;;; The checked-in copy of ADR 0018's assignment.

(define-test read-conformance-groups-reads-the-copy
  (multiple-value-bind (assignments findings)
      (read-conformance-groups "tree-groups.tsv" (fixture-text "tree-groups.tsv"))
    (is equal '() findings)
    (is equal '(("koseki" "idempotency-gate" "service")
                ("akaibu" "deletion-participant" "service")
                ("akaibu" "lease-token-expiry-drain" "metadata refresh"))
        (mapcar (lambda (assignment)
                  (list (conformance-assignment-service assignment)
                        (conformance-assignment-group assignment)
                        (conformance-assignment-adapter assignment)))
                assignments))))

(define-test read-conformance-groups-rejects-a-malformed-copy
  (flet ((rules (&rest edits)
           (finding-rules (nth-value 1 (read-conformance-groups
                                        "tree-groups.tsv"
                                        (edited (fixture-text "tree-groups.tsv") edits))))))
    (is equal '("conformance-groups/header") (rules (list (tsv "service" "group") "service")))
    (is equal '("conformance-groups/shape")
        (rules (list (tsv "koseki" "idempotency-gate" "service") (tsv "koseki" "idempotency-gate"))))
    (is equal '("conformance-groups/shape")
        (rules (list (tsv "koseki" "idempotency-gate" "service") (tsv "koseki" "idempotency-gate" ""))))
    (is equal '("conformance-groups/service")
        (rules (list (tsv "koseki" "idempotency-gate") (tsv "Koseki" "idempotency-gate"))))
    ;; A group that no shared rule maps to is not the copy's to judge: ADR
    ;; 0018 may gain one, and the test below holds the copy to ADR 0018.
    (is equal '()
        (rules (list (tsv "koseki" "idempotency-gate") (tsv "koseki" "a-group-of-tomorrow"))))))

;;; The lint as a whole.

(defun replace-all (text old new)
  "TEXT with every OLD replaced by NEW."
  (with-output-to-string (out)
    (nlet next ((start 0))
      (let ((found (search old text :start2 start)))
        (cond (found (write-string text out :start start :end found)
                     (write-string new out)
                     (next (+ found (length old))))
              (t (write-string text out :start start)))))))

(defun with-distinct-ids (path text)
  "TEXT, the text read as PATH in the fixture tree, with the IDs of the
fixture, LMP-... and BLB-..., given a letter of their model in front when
PATH is the source document of koseki, shimbun, tenki or lifecycle, so that
no two documents of the tree define one ID. The akaibu document, and every
file that is no source document, keep their text. The lines do not change."
  (let ((prefix (second (assoc path '((".plans/characterization/koseki-account-state-model.org" "K")
                                      (".plans/characterization/shimbun-feed-state-model.org" "S")
                                      (".plans/characterization/tenki-weather-state-model.org" "T")
                                      (".plans/decisions/0007-service-lifecycle-worker-supervision-and-health.org" "L"))
                               :test #'string=))))
    (if prefix
        (reduce (lambda (text id-stem)
                  (replace-all text id-stem (concatenate 'string prefix id-stem)))
                '("LMP-" "BLB-")
                :initial-value text)
        text)))

(defun tree-sources (&rest replacements)
  "The sources MODEL-LINT-FINDINGS reads in the fixture tree: positive.org
as every source document, tree-coverage.tsv, tree-groups.tsv and plan.org.
REPLACEMENTS is a plist from a path to the fixture file read there instead,
or to NIL for a file that is absent."
  (remove nil
          (mapcar (lambda (entry)
                    (let ((name (if (member (car entry) replacements :test #'equal)
                                    (getf replacements (car entry) :absent)
                                    (cdr entry))))
                      (and name (cons (car entry)
                                      (with-distinct-ids (car entry) (fixture-text name))))))
                  (append (mapcar (lambda (document) (cons (cdr document) "positive.org"))
                                  +model-documents+)
                          (list (cons +coverage-manifest-path+ "tree-coverage.tsv")
                                (cons +conformance-groups-path+ "tree-groups.tsv")
                                (cons +verification-plan-path+ "plan.org"))))))

(defun document-path (model)
  "The path of the source document of MODEL."
  (cdr (assoc model +model-documents+ :test #'string=)))

(define-test model-lint-passes-the-fixture-tree
  (is = 8 (length (tree-sources)))
  (is equal '() (model-lint-findings (tree-sources))))

(define-test model-lint-reports-a-missing-file
  (let ((findings (model-lint-findings (tree-sources +coverage-manifest-path+ nil))))
    (is equal '("source/missing") (finding-rules findings))
    (is equal +coverage-manifest-path+ (lint-finding-file (first findings))))
  (is equal '("source/missing")
      (finding-rules (model-lint-findings (tree-sources (document-path "tenki") nil)))))

(define-test model-lint-runs-the-document-checks-on-every-source-document
  (dolist (model '("koseki" "akaibu" "shimbun" "tenki" "lifecycle"))
    (let ((findings (model-lint-findings (tree-sources (document-path model) "matrix-empty-cell.org"))))
      (is equal '("matrix/empty-cell") (finding-rules findings) "for ~A" model)
      (is equal (document-path model) (lint-finding-file (first findings)))))
  (dolist (model '("koseki" "akaibu" "shimbun" "tenki" "lifecycle"))
    (is equal '("transition-id/duplicate")
        (finding-rules (model-lint-findings (tree-sources (document-path model) "duplicate-id.org")))
        "for ~A" model)))

(define-test model-lint-runs-shared-rule-citation-on-the-four-state-models-only
  (dolist (model '("koseki" "akaibu" "shimbun" "tenki"))
    (is equal '("shared-rule-citation/1")
        (finding-rules (model-lint-findings
                        (tree-sources (document-path model) "shared-rules-missing-section.org")))
        "for ~A" model))
  (is equal '()
      (model-lint-findings (tree-sources (document-path "lifecycle")
                                         "shared-rules-missing-section.org"))))

(define-test model-lint-gives-shared-rule-citation-the-groups-of-the-copy
  ;; tree-groups.tsv gives akaibu deletion-participant: a no for
  ;; deletion-fence in akaibu's model fails, and in tenki's it does not.
  (flet ((findings-for (model)
           (let ((sources (tree-sources)))
             (model-lint-findings
              (mapcar (lambda (source)
                        (if (string= (car source) (document-path model))
                            (cons (car source)
                                  (edited (cdr source)
                                          '(("=konbini.lib.deletion= | yes | \"Lamp machine\" |"
                                             "=konbini.lib.deletion= | no | not a participant |"))))
                            source))
                      sources)))))
    (is equal '("shared-rule-citation/4") (finding-rules (findings-for "akaibu")))
    (is equal '() (finding-rules (findings-for "tenki")))))

(define-test model-lint-checks-the-manifest-copy-and-plan
  ;; coverage.tsv has rows for akaibu only: the six IDs of each of the four
  ;; other models have none.
  (is equal (make-list 24 :initial-element "manifest/missing-row")
      (finding-rules (model-lint-findings (tree-sources +coverage-manifest-path+ "coverage.tsv"))))
  (is equal '("conformance-groups/header")
      (finding-rules (model-lint-findings (tree-sources +conformance-groups-path+ "coverage.tsv"))))
  (is equal '("shared-rule-table/missing")
      (finding-rules (model-lint-findings (tree-sources +verification-plan-path+ "positive.org")))))

;;; A retired ID named by a test (verification plan, "Layer 0").

(define-test retired-ids-reads-the-retired-rows-of-the-manifest
  (is equal '("KLMP-03" "LMP-03" "SLMP-03" "TLMP-03" "LLMP-03")
      (retired-ids (fixture-text "tree-coverage.tsv")))
  (is equal '() (retired-ids (tsv "model" "x"))))

(define-test retired-id-in-test-lint-reports-a-test-that-names-a-retired-id
  (let ((findings (retired-id-in-test-findings
                   '("SES-08" "MO-05")
                   '(("libraries/a/tests/a.lisp" . "(define-test a
  (is equal 'SES-08 x)
  ;; and MO-05, and SES-08 again
  )")))))
    (is equal '("manifest/retired-id-in-test" "manifest/retired-id-in-test" "manifest/retired-id-in-test")
        (finding-rules findings))
    (is equal '(2 3 3) (finding-lines findings))
    (is equal '("SES-08" "MO-05" "SES-08") (mapcar #'lint-finding-subject findings))
    (is equal "libraries/a/tests/a.lisp" (lint-finding-file (first findings)))))

(define-test retired-id-in-test-lint-takes-a-longer-token-for-no-mention
  (is equal '()
      (retired-id-in-test-findings
       '("SES-08")
       '(("libraries/a/tests/a.lisp" . "SES-080 XSES-08 SES-08x xSES-08 SES-08-1 KSES-08 ASES-08")))))

(define-test retired-id-in-test-lint-names-no-id-that-is-not-retired
  (is equal '()
      (retired-id-in-test-findings '("SES-08") '(("libraries/a/tests/a.lisp" . "SES-09 MO-05")))))

(define-test retired-id-in-test-lint-exempts-its-own-tests-and-fixtures
  ;; The lint's own tests and fixtures name SES-08 and MO-05 on purpose.
  (is equal '()
      (retired-id-in-test-findings
       '("SES-08")
       '(("libraries/test-support/tests/model-lint-tests.lisp" . "SES-08")
         ("libraries/test-support/tests/fixtures/model-lint/x.lisp" . "SES-08"))))
  (is equal '("libraries/test-support/src/x.lisp" "libraries/test-support-extra/tests/x.lisp")
      (mapcar #'lint-finding-file
              (retired-id-in-test-findings
               '("SES-08")
               '(("libraries/test-support/src/x.lisp" . "SES-08")
                 ("libraries/test-support-extra/tests/x.lisp" . "SES-08"))))))

(define-test model-lint-reports-a-retired-id-that-a-test-names
  ;; tree-coverage.tsv retires LMP-03.
  (let ((findings (model-lint-findings (tree-sources)
                                       '(("libraries/a/tests/a.lisp" . "(is eql 1 2)
(is eql 'LMP-03 x)")
                                         ("libraries/b/tests/b.lisp" . "LMP-030")))))
    (is equal '("manifest/retired-id-in-test") (finding-rules findings))
    (is equal '(2) (finding-lines findings))
    (is equal "libraries/a/tests/a.lisp" (lint-finding-file (first findings)))))

(define-test model-lint-command-reads-the-test-files-under-tests-directories
  (call-with-scratch-repository
   (append (tree-files)
           '(("libraries/a/tests/deep/a.lisp" . "(is eql 'LMP-03 x)")
             ("services/b/tests/b.lisp" . "(is eql 'LMP-03 x)")
             ("apps/c/tests/c.lisp" . "(is eql 'LMP-03 x)")
             ("libraries/test-support/tests/own.lisp" . "(is eql 'LMP-03 x)")
             ("libraries/d/src/d.lisp" . "(is eql 'LMP-03 x)")
             ("scripts/tests/e.lisp" . "(is eql 'LMP-03 x)")))
   (lambda (root)
     (multiple-value-bind (status errors) (command-result #'model-lint-command! root)
       (is = 1 status)
       (dolist (file '("libraries/a/tests/deep/a.lisp:1" "services/b/tests/b.lisp:1"
                       "apps/c/tests/c.lisp:1"))
         (true (search (format nil "~A: manifest/retired-id-in-test: " file) errors)
               "~A is not reported" file))
       (false (search "test-support" errors))
       (false (search "d.lisp" errors))
       (false (search "e.lisp" errors))))))

(defun tree-files (&rest replacements)
  "TREE-SOURCES with REPLACEMENTS, as the (PATH . TEXT) files of a scratch
repository."
  (apply #'tree-sources replacements))

(define-test model-lint-command-passes-a-clean-tree
  (call-with-scratch-repository
   (tree-files)
   (lambda (root)
     (multiple-value-bind (status errors) (command-result #'model-lint-command! root)
       (is = 0 status)
       (is equal "" errors)))))

(define-test model-lint-command-prints-each-finding-and-fails
  (call-with-scratch-repository
   (tree-files (document-path "tenki") "matrix-empty-cell.org" +coverage-manifest-path+ nil)
   (lambda (root)
     (multiple-value-bind (status errors) (command-result #'model-lint-command! root)
       (is = 1 status)
       (true (search (format nil "~A:49: matrix/empty-cell: " (document-path "tenki")) errors))
       (true (search (format nil "~A: source/missing: " +coverage-manifest-path+) errors))))))

;;; The repository's copy of ADR 0018's assignment. ADR 0002 ("Conformance
;;; checks"): the checked-in assignment that the lint reads has the same
;;; rows as ADR 0018's table. The lint does not parse ADR 0018 (ADR 0018,
;;; "Which service runs which group"); this test does. It reads the
;;; repository's files, not fixtures.

(defun repository-file (path)
  "The pathname of PATH, a path from the root of this repository."
  (merge-pathnames path (uiop:pathname-parent-directory-pathname
                         (uiop:pathname-parent-directory-pathname
                          (asdf:system-source-directory "konbini.lib.test-support")))))

(defun adr-0018-assignment ()
  "The entries of ADR 0018's table \"Which service runs which group\", one
(SERVICE GROUP ADAPTER) list for each adapter of each row: the service in
lower case, the group without its verbatim marks, and the adapters of the
last column split at their semicolons."
  (let* ((path ".plans/decisions/0018-shared-behavior-libraries-and-conformance-suites.org")
         (document (read-org-document path (uiop:read-file-string (repository-file path))))
         (table (find '("Service" "Group" "One run for each of") (document-tables document)
                      :key (lambda (table) (org-row-cells (org-table-header table)))
                      :test #'equal)))
    (and table
         (mappend (lambda (row)
                    (let ((cells (org-row-cells row)))
                      (mapcar (lambda (adapter)
                                (list (string-downcase (first cells)) (plain-text (second cells))
                                      (string-trim " " adapter)))
                              (uiop:split-string (third cells) :separator ";"))))
                  (org-table-rows table)))))

(defun sorted-entries (entries)
  "ENTRIES, lists of strings, in a fixed order, in a new list."
  (sort (copy-list entries) #'string< :key (lambda (entry) (format nil "~{~A~^/~}" entry))))

(define-test conformance-groups-copy-has-the-rows-of-adr-0018
  (multiple-value-bind (assignments findings)
      (read-conformance-groups +conformance-groups-path+
                               (uiop:read-file-string (repository-file +conformance-groups-path+)))
    (let ((copy (mapcar (lambda (assignment)
                          (list (conformance-assignment-service assignment)
                                (conformance-assignment-group assignment)
                                (conformance-assignment-adapter assignment)))
                        assignments))
          (table (adr-0018-assignment)))
      (is equal '() findings)
      (true (plusp (length table)) "ADR 0018's table was not found")
      (is = (length copy) (length (remove-duplicates copy :test #'equal)))
      (is equal (sorted-entries table) (sorted-entries copy)))))

;;; CD-48: a row of the coverage manifest that names a test no system
;;; defines. The check is pure: it is given the names each system defines.

(defun test-manifest (&rest rows)
  "A coverage manifest of ROWS, each a list of the eleven columns, in the
manifest's tab-separated form."
  (with-output-to-string (out)
    (dolist (fields (cons konbini.lib.test-support::+coverage-columns+ rows))
      (format out "~{~A~}~%"
              (cons (first fields)
                    (mapcan (lambda (field) (list #\Tab field)) (rest fields)))))))

(defun test-row (&key (positive "") (guards "") (repository "") (race "") (recovery "")
                   (id "APP-01"))
  "A row of eleven columns, with the five test cells given."
  (list "lifecycle" "2026-12-21" id positive guards repository race recovery "" "" "complete"))

(defparameter *defined-tests*
  '(("konbini.app/tests" "coordinator-one" "coordinator-two")
    ("konbini.lib.lifecycle/tests" "matrix-test")))

(defun test-reference-rules (&rest cells)
  "The rules of the findings on a manifest with one row whose cells are CELLS,
keyword arguments of TEST-ROW."
  (finding-rules (coverage-test-findings "m.tsv" (test-manifest (apply #'test-row cells))
                                         *defined-tests*)))

(define-test test-references-that-exist-give-no-finding
  (is equal '() (test-reference-rules :positive "konbini.app/tests:coordinator-one"))
  (is equal '() (test-reference-rules
                 :positive "konbini.app/tests:coordinator-one; konbini.lib.lifecycle/tests:matrix-test"
                 :guards "konbini.app/tests:coordinator-two")))

(define-test test-references-ignore-empty-prose-and-not-applicable-cells
  (is equal '() (test-reference-rules :guards "not-applicable: the row has no guard"
                                      :race "a start has ended before a service is stopped"
                                      :recovery ""))
  (is equal '() (coverage-test-findings "m.tsv" (test-manifest) *defined-tests*)))

(define-test a-test-no-system-defines-is-unknown
  (let ((findings (coverage-test-findings
                   "m.tsv" (test-manifest (test-row :repository "konbini.app/tests:coordinator-three"))
                   *defined-tests*)))
    (is equal '("manifest/unknown-test") (finding-rules findings))
    (is equal '(2) (finding-lines findings))
    (is equal "m.tsv" (lint-finding-file (first findings)))
    (is equal "APP-01" (lint-finding-subject (first findings)))
    (true (search "coordinator-three" (lint-finding-message (first findings))))
    (true (search "repository_test" (lint-finding-message (first findings))))))

(define-test every-unknown-test-of-a-cell-is-a-finding
  (is equal '("manifest/unknown-test" "manifest/unknown-test")
      (test-reference-rules
       :recovery "konbini.app/tests:nope; konbini.app/tests:coordinator-one; konbini.app/tests:nada")))

(define-test a-test-is-compared-without-regard-to-case
  (is equal '() (test-reference-rules :positive "konbini.app/tests:Coordinator-ONE")))

(define-test a-test-is-looked-up-in-the-system-it-names
  (is equal '("manifest/unknown-test")
      (test-reference-rules :positive "konbini.lib.lifecycle/tests:coordinator-one")))

(define-test a-system-the-repository-does-not-have-is-unknown
  (is equal '("manifest/unknown-test-system")
      (test-reference-rules :positive "konbini.nowhere/tests:coordinator-one"))
  (is equal '("manifest/unknown-test-system")
      (test-reference-rules :positive "not-applicable-ish:whatever")))

(define-test a-not-applicable-cell-is-not-read-as-a-test-name
  (is equal '() (test-reference-rules :positive "konbini.app/tests:coordinator-one"
                                      :guards "not-applicable: the lifecycle keeps no durable state"
                                      :race "not-applicable:no reason needed here")))

(define-test retired-and-short-rows-are-left-to-the-other-checks
  (is equal '() (finding-rules
                 (coverage-test-findings "m.tsv" (format nil "~A~%lifecycle~CX~%"
                                                         (test-manifest) #\Tab)
                                         *defined-tests*))))
