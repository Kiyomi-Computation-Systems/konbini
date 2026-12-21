;;;; make spike NAME=transition-tables
;;;;
;;;; Reads the transition tables of the four state models and ADR 0007,
;;;; checks every (state, event) pair, and writes out/<source>.org and
;;;; out/summary.org. Set SOURCE to check one source and leave the others'
;;;; files alone:
;;;;
;;;;   scripts/guix-env sh -c 'SOURCE=akaibu make spike NAME=transition-tables'

(require "asdf")

(defparameter *spike*
  (uiop:pathname-directory-pathname *load-truename*))

(dolist (file '("checker/org.lisp" "checker/check.lisp" "checker/report.lisp"))
  (load (merge-pathnames file *spike*)))

(in-package #:transition-tables)

(defparameter *sources* '("akaibu" "koseki" "shimbun" "tenki" "lifecycle"))

(defparameter *verification-plan* ".plans/state-machine-verification.org")

(defun inventory ()
  "The live-ID count the verification plan's dated snapshot gives each source."
  (let ((table (find-if (lambda (heading)
                          ;; The heading carries the snapshot's date.
                          (eql 0 (search "Transition inventory on " heading)))
                        (org-file-tables (org-file *verification-plan*))
                        :key #'org-table-heading)))
    (mapcar (lambda (row)
              (destructuring-bind (model series live) (rest row)
                (declare (ignore series))
                (cons (string-downcase (subseq model 0 (position #\Space model)))
                      (parse-integer live))))
            (org-table-rows table))))

(defun check-source (source)
  "Check every machine of SOURCE, write its report, and return the results
and the findings about its file."
  (let* ((machines (remove source *machines* :key #'machine-source :test-not #'string=))
         (results (mapcar #'check-machine machines))
         (files (remove-duplicates (mapcar #'machine-file machines) :test #'string=))
         (file-findings
           (mapcan (lambda (path)
                     (check-file path (remove path results
                                              :key (lambda (result)
                                                     (machine-file (result-machine result)))
                                              :test-not #'string=)))
                   files)))
    (write-source source results file-findings
                  (merge-pathnames (format nil "out/~A.org" source) *here*))
    (values results file-findings)))

(defun run-checker ()
  (let* ((one (uiop:getenv "SOURCE"))
         (sources (if (and one (string/= one "")) (list one) *sources*))
         (inventory (inventory))
         (lines (make-string-output-stream))
         (notes (make-string-output-stream)))
    (dolist (source sources)
      (let ((path (merge-pathnames (format nil "sources/~A.lisp" source) *here*)))
        (if (probe-file path)
            (load path)
            (format t "~&no declarations yet for ~A (~A)~%" source (enough-namestring path *root*)))))
    (summary-header lines)
    (dolist (source sources)
      (multiple-value-bind (results file-findings) (check-source source)
        (summary-line source results file-findings lines)
        (let ((live (reduce #'+ results :key (lambda (result) (length (result-rows result)))))
              (expected (rest (assoc source inventory :test #'string=))))
          (format notes "~&- ~A: ~D live rows read; the verification plan's snapshot says ~D~A~%"
                  source live expected (if (eql live expected) "" " -- DIFFERENT")))))
    (let ((text (format nil "~A~%~A" (get-output-stream-string lines)
                        (get-output-stream-string notes))))
      (write-string text)
      (unless (rest sources)
        (format t "~&report: spikes/transition-tables/out/~A.org~%" (first sources)))
      (when (rest sources)
        (with-open-file (stream (merge-pathnames "out/summary.org" *here*)
                                :direction :output :if-exists :supersede)
          (format stream "#+title: Transition-table check: summary~%~%")
          (format stream "Written by =make spike NAME=transition-tables=. Do not edit.~%~%")
          (write-string text stream))))))

(handler-case (run-checker)
  (declaration-error (condition)
    (format t "~&DECLARATION ERROR: ~A~%" condition)
    (uiop:quit 2)))
(uiop:quit 0)
