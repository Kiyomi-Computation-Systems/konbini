;;;; Reads the parts of an org file that the checker needs: tables, headings,
;;;; rule sections ("*** KAC-01: provision subject") and the whole text for
;;;; checking quotes. Spike code: read it, never reuse it (spikes/README.org).

(asdf:load-system "serapeum")
(asdf:load-system "cl-ppcre")

(defpackage #:transition-tables
  (:use #:cl)
  (:import-from #:serapeum #:nlet)
  (:export #:define-machine #:run-checker))
(in-package #:transition-tables)

(defparameter *here*
  (uiop:pathname-parent-directory-pathname
   (uiop:pathname-directory-pathname *load-truename*)))
(defparameter *root*
  (uiop:pathname-parent-directory-pathname
   (uiop:pathname-parent-directory-pathname *here*)))

;;; A table as it stands in the file. ROWS is a list of (line-number . cells).
(defstruct org-table heading line header rows)

;;; RULES maps a transition ID to (line . guard-text) for the files that state
;;; guards under a heading per transition and not in a table column.
(defstruct org-file path tables headings rules text)

(defun trim (string)
  (string-trim '(#\Space #\Tab) string))

(defun squeeze (string)
  "STRING with every run of white space as one space."
  (trim (ppcre:regex-replace-all "\\s+" string " ")))

(defun split-on (char string)
  (nlet rec ((start 0) (acc '()))
    (let ((end (position char string :start start)))
      (if end
          (rec (1+ end) (cons (subseq string start end) acc))
          (nreverse (cons (subseq string start) acc))))))

(defun table-line? (line)
  (let ((line (trim line)))
    (and (plusp (length line)) (char= (char line 0) #\|))))

(defun separator-line? (line)
  (uiop:string-prefix-p "|-" (trim line)))

(defun row-cells (line)
  (let* ((line (trim line))
         (end (if (and (> (length line) 1) (char= (char line (1- (length line))) #\|))
                  (1- (length line))
                  (length line))))
    (mapcar #'trim (split-on #\| (subseq line 1 end)))))

(defun heading-text (line)
  "The text of an org heading line, or nil."
  (multiple-value-bind (match groups) (ppcre:scan-to-strings "^\\*+ +(.*)$" line)
    (and match (trim (aref groups 0)))))

(defun guard-of-rule (lines start)
  "The text of the '- Guard:' bullet in the section that starts at line index
START, or nil. The section ends at the next heading."
  (nlet rec ((i (1+ start)) (in? nil) (acc '()))
    (let ((line (and (< i (length lines)) (aref lines i))))
      (cond ((or (null line) (heading-text line))
             (and acc (squeeze (format nil "~{~A~^ ~}" (nreverse acc)))))
            ((uiop:string-prefix-p "- Guard:" line)
             (rec (1+ i) t (list (subseq line (length "- Guard:")))))
            ((and in? (or (string= (trim line) "") (uiop:string-prefix-p "- " line)))
             (and acc (squeeze (format nil "~{~A~^ ~}" (nreverse acc)))))
            (in? (rec (1+ i) t (cons line acc)))
            (t (rec (1+ i) nil acc))))))

(defun read-org (path)
  (let ((lines (coerce (uiop:read-file-lines path) 'vector))
        (tables '()) (headings '()) (rules (make-hash-table :test 'equal))
        (heading nil) (table nil))
    (flet ((close-table! ()
             (when table
               (setf (org-table-rows table) (nreverse (org-table-rows table)))
               (push table tables)
               (setf table nil))))
      (dotimes (i (length lines))
        (let* ((line (aref lines i)) (title (heading-text line)))
          (cond (title
                 (close-table!)
                 (setf heading title)
                 (push title headings)
                 (multiple-value-bind (match groups)
                     (ppcre:scan-to-strings "^([A-Z]+-[0-9]+):" title)
                   (when match
                     (setf (gethash (aref groups 0) rules)
                           (cons (1+ i) (guard-of-rule lines i))))))
                ((not (table-line? line)) (close-table!))
                ((separator-line? line))
                (table (push (cons (1+ i) (row-cells line)) (org-table-rows table)))
                (t (setf table (make-org-table :heading heading :line (1+ i)
                                               :header (row-cells line) :rows '()))))))
      (close-table!))
    (make-org-file :path path :tables (nreverse tables) :headings (nreverse headings)
                   :rules rules
                   :text (squeeze (format nil "~{~A~^ ~}" (coerce lines 'list))))))

(defvar *org-files* (make-hash-table :test 'equal))

(defun org-file (relative-path)
  "The parsed file at RELATIVE-PATH under the repository root, read once."
  (or (gethash relative-path *org-files*)
      (setf (gethash relative-path *org-files*)
            (read-org (merge-pathnames relative-path *root*)))))

(defun quoted-in-file? (quote file)
  "True when QUOTE stands in FILE word for word, white space aside."
  (search (squeeze quote) (org-file-text file)))

(defun transition-id? (string)
  (ppcre:scan "^[A-Z]+-[0-9]+$" string))

(defun id-series (id)
  (subseq id 0 (position #\- id)))

(defun id-table? (table)
  "True for a table whose first column is headed ID and holds transition IDs."
  (and (equal (first (org-table-header table)) "ID")
       (some (lambda (row) (transition-id? (second row))) (org-table-rows table))))
