(in-package #:konbini.lib.test-support)

;;;; Two checks that scan the text of the Lisp sources of the project's
;;;; systems, without loading them (phase 2 plan, WP1, carried debt CD-48
;;;; and CD-49):
;;;;
;;;; - the tests that a system defines, for COVERAGE-TEST-FINDINGS;
;;;; - the names that one system defines twice, which silently replaces the
;;;;   first definition with the second.
;;;;
;;;; A definition is a line that starts at column 0 with one of a closed set
;;;; of definition forms, outside a string and outside a block comment. The
;;;; scan does not read Lisp: a form that is indented, that sits inside
;;;; another form, or that a macro writes, is not seen.

(alexandria:define-constant +definition-heads+
    '(("defun" . :function) ("defmacro" . :function) ("defgeneric" . :function)
      ("defvar" . :variable) ("defparameter" . :variable) ("defconstant" . :variable)
      ("alexandria:define-constant" . :variable) ("define-constant" . :variable)
      ("defstruct" . :type) ("defclass" . :type) ("define-condition" . :type)
      ("deftype" . :type)
      ("define-test" . :test) ("parachute:define-test" . :test))
  :test #'equal
  :documentation "The definition forms, each with the namespace of the name
it defines. defmethod is not one: a second method is not a second
definition.")

(defun %state-after-line (line state)
  "The state of the scan after LINE, which begins in STATE: :CODE, :STRING
inside a string, or the depth of the block comments open, an integer above
0. It knows strings with their escapes, line comments, block comments and
the character syntax #\x, and nothing else of the reader."
  (let ((end (length line)))
    (nlet scan ((index 0) (state state))
      (if (>= index end)
          state
          (let ((character (char line index))
                (next (and (< (1+ index) end) (char line (1+ index)))))
            (cond ((eq state :string)
                   (case character
                     (#\\ (scan (+ index 2) state))
                     (#\" (scan (1+ index) :code))
                     (t (scan (1+ index) state))))
                  ((integerp state)
                   (cond ((and (char= character #\|) (eql next #\#))
                          (scan (+ index 2) (if (= state 1) :code (1- state))))
                         ((and (char= character #\#) (eql next #\|))
                          (scan (+ index 2) (1+ state)))
                         (t (scan (1+ index) state))))
                  ((char= character #\") (scan (1+ index) :string))
                  ((char= character #\;) state)
                  ((and (char= character #\#) (eql next #\|)) (scan (+ index 2) 1))
                  ((and (char= character #\#) (eql next #\\)) (scan (+ index 3) state))
                  (t (scan (1+ index) state))))))))

(defun %token-end (line start)
  "The index in LINE of the end of the token that starts at START: the first
blank or parenthesis at or after it."
  (or (position-if (lambda (character) (member character '(#\Space #\Tab #\( #\))))
                   line :start start)
      (length line)))

(defun %skip-blanks (line start)
  "The index of the first character of LINE at or after START that is not a
blank, or the length of LINE."
  (or (position-if-not (lambda (character) (member character '(#\Space #\Tab))) line :start start)
      (length line)))

(defun %definition-name (namespace line start)
  "The name, in lower case, that the definition in LINE gives, which starts
at START, after the form's head, or NIL when LINE has no name there. A
function name may be a list, (setf foo); a type name may be the first
element of a list, (defstruct (foo ...) ...)."
  (let ((start (%skip-blanks line start)))
    (cond ((>= start (length line)) nil)
          ((char/= (char line start) #\()
           (let ((end (%token-end line start)))
             (and (< start end) (string-downcase (subseq line start end)))))
          ((eq namespace :function)
           (let ((end (position #\) line :start start)))
             (and end
                  (format nil "(~{~A~^ ~})"
                          (remove "" (uiop:split-string (string-downcase (subseq line (1+ start) end))
                                                        :separator '(#\Space #\Tab))
                                  :test #'string=)))))
          (t
           (let* ((start (%skip-blanks line (1+ start)))
                  (end (%token-end line start)))
             (and (< start end) (string-downcase (subseq line start end))))))))

(defun %line-definition (line)
  "The definition that LINE is, as a list of its namespace and its name in
lower case, or NIL when LINE starts no definition at column 0."
  (and (plusp (length line))
       (char= #\( (char line 0))
       (let* ((end (%token-end line 1))
              (entry (assoc (string-downcase (subseq line 1 end)) +definition-heads+
                            :test #'string=))
              (name (and entry (%definition-name (cdr entry) line end))))
         (and name (list (cdr entry) name)))))

(defun %line-package (line)
  "The package, in lower case, that LINE selects when it is an in-package
form at column 0; otherwise NIL."
  (and (uiop:string-prefix-p "(in-package" line)
       (let* ((start (%skip-blanks line (length "(in-package")))
              (end (%token-end line start))
              (token (string-trim "#:'\"" (subseq line start end))))
         (and (string/= "" token) (string-downcase token)))))

(defun %file-definitions (file)
  "The definitions in FILE, a (PATH . TEXT) cons, in order, each a list of
its package, namespace, name, path and line. The package is that of the last
in-package above it, or NIL. A line that begins inside a string or a block
comment is passed over."
  (let* ((lines (%text-lines (cdr file)))
         (count (length lines)))
    (nlet next ((number 1) (state :code) (package nil) (found '()))
      (if (> number count)
          (nreverse found)
          (let* ((line (aref lines (1- number)))
                 (code? (eq state :code))
                 (package (or (and code? (%line-package line)) package))
                 (definition (and code? (%line-definition line))))
            (next (1+ number) (%state-after-line line state) package
                  (if definition
                      (cons (list package (first definition) (second definition) (car file) number)
                            found)
                      found)))))))

(defun defined-test-names (text)
  "The names, in lower case and in order, of the tests that the Lisp source
TEXT defines: each (define-test NAME form that starts at column 0, outside
a string and outside a block comment."
  (check-type text string)
  (mappend (lambda (definition)
             (and (eq :test (second definition)) (list (third definition))))
           (%file-definitions (cons "" text))))

(defun %system-duplicate-findings (system files)
  "The findings on SYSTEM, a system name, whose source FILES are (PATH . TEXT)
conses, in order."
  (let* ((places (make-hash-table :test 'equal))
         (definitions (mappend #'%file-definitions
                               (remove-duplicates files :key #'car :test #'string= :from-end t)))
         ;; PLACES is allocated here and not yet shared: it gathers the
         ;; places of each key, in reverse; KEYS holds the keys in the order
         ;; of their first definition.
         (keys (reduce (lambda (keys definition)
                         (destructuring-bind (package namespace name path number) definition
                           (let ((key (list package namespace name)))
                             (prog1 (if (gethash key places) keys (cons key keys))
                               (push (cons path number) (gethash key places))))))
                       definitions :initial-value '())))
    (mappend (lambda (key)
               (let ((occurrences (reverse (gethash key places))))
                 (and (rest occurrences)
                      (destructuring-bind (package namespace name) key
                        (list (make-lint-finding
                               :file (car (second occurrences))
                               :line (cdr (second occurrences))
                               :rule "definitions/duplicate"
                               :subject name
                               :message (format nil "~A ~(~A~) ~A is defined ~D times in the system ~A: ~
                                                     ~{~A:~D~^, ~}"
                                                (or package "(no package)") namespace name
                                                (length occurrences) system
                                                (mappend (lambda (place) (list (car place) (cdr place)))
                                                         occurrences))))))))
             (reverse keys))))

(defun duplicate-definition-findings (systems)
  "The findings on SYSTEMS, a list of conses of a system name and the list of
its Lisp source files, each a (PATH . TEXT) cons, in order. A system's files
are judged together, and a file of two systems is judged within each. It is
pure.

- definitions/duplicate: a name is defined twice in one system, in one
  file or in two. A definition is a line at column 0 that starts with
  defun, defmacro, defgeneric, defvar, defparameter, defconstant,
  define-constant, defstruct, defclass, define-condition, deftype or
  define-test. The key is the package (that of the last in-package above
  the line in its file), the namespace (function, variable, type or test)
  and the name, lower case; (setf foo) is a name of its own. defmethod is
  not a definition. One finding for each key, at the second place, with
  every place in its message."
  (check-type systems list)
  (mappend (lambda (system) (%system-duplicate-findings (car system) (cdr system)))
           systems))

(defun system-definition-sources (facts root)
  "The Lisp source files of the systems of FACTS, a list of SYSTEM-FACTs of the
repository at ROOT, a directory pathname: a list of conses of a system name
and its (PATH . TEXT) files, PATH from ROOT, each file in the order the
system declares it. A system that FACTS holds twice is read once. Only
files of type lisp that exist are read."
  (check-type facts list)
  (check-type root pathname)
  (mapcar (lambda (fact)
            (cons (system-fact-name fact)
                  (mapcar (lambda (file)
                            (cons (enough-namestring file root) (uiop:read-file-string file)))
                          (remove-if-not (lambda (file)
                                           (and (equal "lisp" (pathname-type file)) (probe-file file)))
                                         (system-fact-component-files fact)))))
          (remove-duplicates facts :key #'system-fact-name :test #'string= :from-end t)))
