(in-package #:konbini.lib.test-support)

;;;; The keyword-LOOP lint behind `make lint` (AGENTS.md: keyword LOOP is
;;;; banned; the bare form is allowed). It scans text without reading it as
;;;; Lisp, so it needs no package to exist, and it steps over the places
;;;; where a parenthesis is not code: strings, comments and character
;;;; literals.

(defun whitespace? (character)
  "True when CHARACTER separates tokens."
  (member character '(#\Space #\Tab #\Newline #\Return #\Page #\Linefeed)))

(defun %after-line-comment (text index)
  "The index after the line comment that starts at INDEX in TEXT."
  (let ((newline (position #\Newline text :start index)))
    (if newline (1+ newline) (length text))))

(defun %after-block-comment (text index)
  "The index after the #| |# comment that opens at INDEX in TEXT, nested
comments included; the length of TEXT when it never closes."
  (nlet next ((index (+ index 2)) (depth 1))
    (cond ((zerop depth) index)
          ((>= (1+ index) (length text)) (length text))
          ((and (char= #\# (char text index)) (char= #\| (char text (1+ index))))
           (next (+ index 2) (1+ depth)))
          ((and (char= #\| (char text index)) (char= #\# (char text (1+ index))))
           (next (+ index 2) (1- depth)))
          (t (next (1+ index) depth)))))

(defun %after-delimited (text index delimiter)
  "The index after the string or |symbol| that opens at INDEX in TEXT and
closes at the next DELIMITER not escaped with a backslash; the length of
TEXT when it never closes."
  (nlet next ((index (1+ index)))
    (cond ((>= index (length text)) (length text))
          ((char= #\\ (char text index)) (next (+ index 2)))
          ((char= delimiter (char text index)) (1+ index))
          (t (next (1+ index))))))

(defun after-blank (text index)
  "The index of the first character at or after INDEX in TEXT that is not
whitespace and not inside a comment; the length of TEXT when there is none."
  (nlet next ((index index))
    (cond ((>= index (length text)) (length text))
          ((whitespace? (char text index)) (next (1+ index)))
          ((char= #\; (char text index)) (next (%after-line-comment text index)))
          ((and (char= #\# (char text index))
                (< (1+ index) (length text))
                (char= #\| (char text (1+ index))))
           (next (%after-block-comment text index)))
          (t index))))

(defun token-end (text index)
  "The index at which the token that starts at INDEX in TEXT ends: the next
whitespace, parenthesis, semicolon or double quote, or the length of TEXT."
  (or (position-if (lambda (character)
                     (or (whitespace? character) (member character '(#\( #\) #\; #\"))))
                   text :start index)
      (length text)))

(defun loop-operator-end (text index)
  "When the form that opens at INDEX in TEXT, the index of a left
parenthesis, has LOOP as its operator, the index after that symbol;
otherwise NIL. The symbol may be written in any case, after whitespace or a
comment, and with any package prefix: CL:LOOP, CL::LOOP and CL-USER::LOOP
are the same symbol. The keyword :LOOP is not."
  (let* ((start (after-blank text (1+ index)))
         (end (token-end text start))
         (colon (position #\: text :start start :end end :from-end t)))
    (and (string-equal "loop" text :start2 (if colon (1+ colon) start) :end2 end)
         (not (eql colon start))
         end)))

(defun %keyword-loop? (text index)
  "True when a keyword LOOP form opens at INDEX in TEXT, the index of a left
parenthesis: its operator is LOOP and its first argument is not a compound
form. A LOOP with no argument, or cut off by the end of TEXT, is not one."
  (let ((operator-end (loop-operator-end text index)))
    (and operator-end
         (let ((argument (after-blank text operator-end)))
           (and (< argument (length text))
                (not (member (char text argument) '(#\( #\)))))))))

(defun keyword-loop-indices (text)
  "The indices in TEXT, in ascending order, at which a keyword LOOP form
opens."
  (nlet next ((index 0) (found '()))
    (if (>= index (length text))
        (nreverse found)
        (let ((character (char text index)))
          (cond ((char= #\; character)
                 (next (%after-line-comment text index) found))
                ((char= #\" character)
                 (next (%after-delimited text index #\") found))
                ((char= #\| character)
                 (next (%after-delimited text index #\|) found))
                ((and (char= #\# character) (< (1+ index) (length text)))
                 (case (char text (1+ index))
                   (#\| (next (%after-block-comment text index) found))
                   ;; #\x is a character literal: step over the x as well.
                   (#\\ (next (+ index 3) found))
                   (t (next (1+ index) found))))
                ((and (char= #\( character) (%keyword-loop? text index))
                 (next (1+ index) (cons index found)))
                (t (next (1+ index) found)))))))

(defun %line-numbers (text indices)
  "The 1-based line number in TEXT of each of INDICES, a list of indices in
ascending order, found in one pass over TEXT."
  (nlet next ((index 0) (line 1) (remaining indices) (lines '()))
    (cond ((endp remaining) (nreverse lines))
          ((= index (first remaining))
           (next index line (rest remaining) (cons line lines)))
          ((char= #\Newline (char text index))
           (next (1+ index) (1+ line) remaining lines))
          (t (next (1+ index) line remaining lines)))))

(defun keyword-loop-lines (text)
  "The 1-based numbers of the lines of TEXT, Lisp source as a string, on
which a keyword LOOP form opens, in ascending order. A LOOP whose first
argument is a compound form is the bare form and is not reported. Text
inside a string, a comment or a character literal is not code.

The scan does not read Lisp, so it cannot tell a form from data: any list
whose first element is the symbol LOOP followed by an atom is reported, a
LET binding of a variable called LOOP included. It errs toward reporting."
  (check-type text string)
  (%line-numbers text (keyword-loop-indices text)))

(defstruct (loop-finding (:copier nil))
  "A keyword LOOP: the FILE it is in and the LINE it opens on."
  (file nil :read-only t :type pathname)
  (line 0 :read-only t :type (integer 1)))

(defun keyword-loop-findings (files)
  "A LOOP-FINDING for every keyword LOOP in FILES, a list of pathnames of
UTF-8 Lisp source files, in the order of FILES and then of line."
  (check-type files list)
  (mappend (lambda (file)
             (mapcar (lambda (line) (make-loop-finding :file (pathname file) :line line))
                     (keyword-loop-lines (uiop:read-file-string file))))
           files))

(defun lisp-files (root)
  "The Lisp source and system definition files of the repository at ROOT, a
directory pathname: every .lisp and .asd file under apps/, services/,
libraries/, scripts/ and spikes/, and the .asd files in ROOT itself. The
vendored ocicl/ tree is not ours to lint."
  (flet ((under (directory type)
           (directory (merge-pathnames (format nil "~A/**/*.~A" directory type) root))))
    (append (directory (merge-pathnames "*.asd" root))
            (mappend (lambda (directory)
                       (append (under directory "lisp") (under directory "asd")))
                     '("apps" "services" "libraries" "scripts" "spikes")))))

(defun lint-command! (root)
  "Lint the repository at ROOT, a directory pathname, and return the process
exit status: 0 when it has files to lint and none holds a keyword LOOP;
otherwise 1, after printing each keyword LOOP as FILE:LINE to
*ERROR-OUTPUT*."
  (check-type root pathname)
  (let* ((files (lisp-files root))
         (findings (keyword-loop-findings files)))
    (dolist (finding findings)
      (format *error-output* "~&~A:~D: keyword LOOP is banned; see AGENTS.md, \"Recursion and iteration\"~%"
              (enough-namestring (loop-finding-file finding) root)
              (loop-finding-line finding)))
    (cond (findings 1)
          ((endp files)
           (format *error-output* "~&lint: found no Lisp file under ~A~%" root)
           1)
          (t (format t "~&lint: no keyword LOOP in ~D file~:P~%" (length files))
             0))))
