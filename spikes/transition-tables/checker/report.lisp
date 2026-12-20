;;;; Writes out/<source>.org for each source and out/summary.org for a full
;;;; run. Spike code: read it, never reuse it (spikes/README.org).

(in-package #:transition-tables)

(defparameter *statuses*
  '(:exactly-one :one-row :stated :partly-not-applicable :not-applicable :hole :ambiguous
    :conflict :undecided))

(defparameter *declaration-kinds*
  '(:row-not-declared :declared-row-missing :source-not-resolved :table-not-found
    :cite-not-found :otherwise-unknown :odd-row :other-series :unclaimed-table
    :row-never-matches)
  "Findings that say the declarations are unfinished. :malformed-row,
:duplicate-id, :guard-not-found and :terminal-exit are findings about the
tables.")

(defun cell (string)
  "STRING made safe for an org table cell."
  (substitute #\/ #\| (squeeze (or string ""))))

(defun cube-text (cube)
  (if (null cube)
      "always"
      (format nil "~{~A~^, ~}"
              (mapcar (lambda (binding)
                        (format nil "~(~A~)=~(~A~)" (first binding) (rest binding)))
                      cube))))

(defun guard-text (guard)
  (if (equal guard '())
      "always"
      (format nil "~{~A~^ OR ~}"
              (mapcar (lambda (clause)
                        (format nil "~{~A~^; ~}"
                                (mapcar (lambda (literal)
                                          (format nil "~(~A~) in {~{~(~A~)~^, ~}}"
                                                  (first literal) (rest literal)))
                                        clause)))
                      (clauses guard)))))

(defun literals-text (row)
  (cond ((not (trow-declared? row)) "NOT DECLARED")
        ((trow-undecided? row) "not encoded")
        (t (guard-text (trow-literals row)))))

(defun problem-text (problem)
  (destructuring-bind (kind key cubes) problem
    (format nil "~A~@[ ~{~A~^, ~}~]: ~{~A~^ / ~}"
            (ecase kind
              (:no-row "no row and nothing stated")
              (:gap "no row matches")
              (:ambiguous "rows overlap")
              (:conflict "a row and a stated answer both match")
              (:two-answers "two stated answers")
              (:not-applicable "declared not applicable")
              (:too-many-atoms "too many guard atoms to enumerate"))
            key
            (mapcar #'cube-text cubes))))

(defun count-status (results status)
  (reduce #'+ results
          :key (lambda (result)
                 (count status (result-pairs result) :key #'pair-status))))

(defun write-machine (result stream)
  (let* ((machine (result-machine result)) (pairs (result-pairs result)))
    (format stream "~&* ~A~%~%" (machine-name machine))
    (format stream "- File: =~A=~%" (machine-file machine))
    (format stream "- Tables: ~{~A~^; ~}~%"
            (mapcar (lambda (table)
                      (format nil "\"~A\" at line ~D" (org-table-heading table)
                              (org-table-line table)))
                    (result-tables result)))
    (format stream "- States (~D): ~{~A~^, ~}~%" (length (machine-states machine))
            (machine-states machine))
    (format stream "- Events (~D): ~{~A~^; ~}~%" (length (result-events result))
            (result-events result))
    (format stream "- Rows: ~D live~@[, retired: ~{~A~^, ~}~]~%" (length (result-rows result))
            (machine-retired machine))
    (format stream "- Pairs (~D):~{ ~(~A~) ~D~^,~}~%~%" (length pairs)
            (mapcan (lambda (status)
                      (let ((n (count status pairs :key #'pair-status)))
                        (and (plusp n) (list status n))))
                    *statuses*))
    (when (machine-atoms machine)
      (format stream "** Guard atoms~%~%| Atom | Meaning | Values |~%|-~%")
      (dolist (entry (machine-atoms machine))
        (format stream "| ~(~A~) | ~A | ~{~(~A~)~^, ~} |~%" (first entry) (cell (second entry))
                (atom-domain machine (first entry))))
      (terpri stream))
    (when (machine-never machine)
      (format stream "** Guard assignments declared impossible~%~%| When | Reason |~%|-~%")
      (dolist (entry (machine-never machine))
        (format stream "| ~A | ~A |~%" (guard-text (getf entry :when)) (cell (getf entry :why))))
      (terpri stream))
    (format stream "** Rows as read and as encoded~%~%")
    (format stream "| ID | Line | Event cell | Event | Source cell | Source | Guard text | Encoded guard | Note |~%|-~%")
    (dolist (row (result-rows result))
      (format stream "| ~A | ~D | ~A | ~A | ~A | ~{~A~^, ~} | ~A | ~A | ~A |~%"
              (trow-id row) (trow-line row) (cell (trow-event-text row))
              (if (string= (trow-event row) (trow-event-text row)) "(same)" (cell (trow-event row)))
              (cell (trow-source-text row)) (trow-source row) (cell (trow-guard-text row))
              (literals-text row) (cell (trow-note row))))
    (terpri stream)
    (when (machine-otherwise machine)
      (format stream "** Answers declared for where no row applies~%~%")
      (format stream "| Kind | Events | States | When | Answer | Quote or reason |~%|-~%")
      (dolist (entry (machine-otherwise machine))
        (flet ((set-text (key)
                 (let ((set (getf entry key :all)))
                   (if (eq set :all) "all" (format nil "~{~A~^; ~}" set)))))
          (format stream "| ~(~A~) | ~A | ~A | ~A | ~A | ~A |~%"
                  (getf entry :kind) (cell (set-text :events)) (cell (set-text :states))
                  (guard-text (getf entry :when))
                  (cell (getf entry :outcome))
                  (cell (format nil "~A~@[ (in ~A)~]" (or (getf entry :cite) (getf entry :why))
                                (getf entry :cite-file))))))
      (terpri stream))
    (format stream "** Pairs that are not decided as exactly one~%~%")
    (let ((open (remove-if (lambda (pair)
                             (member (pair-status pair) '(:exactly-one :stated)))
                           pairs)))
      (if (null open)
          (format stream "None.~%~%")
          (progn
            (format stream "| State | Event | Status | Rows | Detail |~%|-~%")
            (dolist (pair open)
              (format stream "| ~A | ~A | ~(~A~) | ~{~A~^, ~} | ~A |~%"
                      (pair-state pair) (cell (pair-event pair)) (pair-status pair)
                      (pair-rows pair)
                      (cell (format nil "~{~A~^. ~}"
                                    (mapcar #'problem-text
                                            (append (pair-problems pair)
                                                    (remove :two-answers (pair-remarks pair)
                                                            :key #'first)))))))
            (terpri stream))))
    (let ((double (remove-if-not (lambda (pair) (find :two-answers (pair-remarks pair)
                                                      :key #'first))
                                 pairs)))
      (when double
        (format stream "** Assignments with no row and two different stated answers~%~%")
        (format stream "The checker does not know which answer comes first.~%~%")
        (format stream "| State | Event | Answers and assignments |~%|-~%")
        (dolist (pair double)
          (format stream "| ~A | ~A | ~A |~%" (pair-state pair) (cell (pair-event pair))
                  (cell (format nil "~{~A~^. ~}"
                                (mapcar #'problem-text
                                        (remove :two-answers (pair-remarks pair)
                                                :key #'first :test-not #'eq))))))
        (terpri stream)))
    (format stream "** All pairs~%~%| Event | ~{~A~^ | ~} |~%|-~%" (machine-states machine))
    (dolist (event (result-events result))
      (format stream "| ~A |~{ ~A |~}~%" (cell event)
              (mapcar (lambda (state)
                        (let ((pair (find-if (lambda (pair)
                                               (and (string= (pair-state pair) state)
                                                    (string= (pair-event pair) event)))
                                             pairs)))
                          (format nil "~(~A~)~@[ ~{~A~^, ~}~]" (pair-status pair)
                                  (pair-rows pair))))
                      (machine-states machine))))
    (terpri stream)
    (when (result-findings result)
      (format stream "** Findings about the tables and the declarations~%~%")
      (format stream "| Kind | Where | Detail |~%|-~%")
      (dolist (finding (result-findings result))
        (format stream "| ~(~A~) | ~A | ~A |~%" (finding-kind finding)
                (cell (finding-where finding)) (cell (finding-detail finding))))
      (terpri stream))))

(defun write-source (source results file-findings path)
  (with-open-file (stream path :direction :output :if-exists :supersede)
    (format stream "#+title: Transition-table check: ~A~%~%" source)
    (format stream "Written by =make spike NAME=transition-tables=. Do not edit.~%~%")
    (format stream "Pairs by status over ~D machine~:P:~{ ~(~A~) ~D~^,~}.~%~%"
            (length results)
            (mapcan (lambda (status) (list status (count-status results status))) *statuses*))
    (when file-findings
      (format stream "* Findings about the file~%~%| Kind | Where | Detail |~%|-~%")
      (dolist (finding file-findings)
        (format stream "| ~(~A~) | ~A | ~A |~%" (finding-kind finding)
                (cell (finding-where finding)) (cell (finding-detail finding))))
      (terpri stream))
    (dolist (result results)
      (write-machine result stream))))

(defun summary-line (source results file-findings stream)
  (let ((findings (append file-findings (mapcan (lambda (result)
                                                  (copy-list (result-findings result)))
                                                results))))
    (format stream "~&| ~A | ~D | ~D | ~D |~{ ~D |~} ~D | ~D |~%" source (length results)
            (reduce #'+ results :key (lambda (result) (length (result-rows result))))
            (reduce #'+ results :key (lambda (result) (length (result-pairs result))))
            (mapcar (lambda (status) (count-status results status)) *statuses*)
            (count-if (lambda (finding)
                        (member (finding-kind finding) *declaration-kinds*))
                      findings)
            (count-if-not (lambda (finding)
                            (member (finding-kind finding) *declaration-kinds*))
                          findings))))

(defun summary-header (stream)
  (format stream "~&| Source | Machines | Live rows | Pairs |~{ ~(~A~) |~} Declaration findings | Table findings |~%|-~%"
          *statuses*))
