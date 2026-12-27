(in-package #:konbini.lib.test-support)

;;;; The nlet lint behind `make lint` (AGENTS.md, "Recursion and
;;;; iteration"). SERAPEUM:NLET compiles every self-call to a jump, and
;;;; checks nothing: a self-call that is not in tail position does not
;;;; return, so what was to happen after it is silently abandoned.
;;;; (1+ (rec (1- n))) never adds.
;;;;
;;;; Unlike the keyword-LOOP lint, which scans text, this one judges forms,
;;;; which the Lisp reader reads. Package prefixes are blanked out first, so
;;;; no package need exist; nothing is evaluated.

(defstruct (nlet-finding (:copier nil))
  "A problem with an NLET: the FILE it is in, the LINE, the NAME of the loop or
variable, and its KIND:

  :CALL              a self-call outside tail position
  :MENTION           the loop's name other than as the operator of a call
  :BINDING           the loop's name bound as a variable
  :REFERENCE         #' of the loop
  :SPECIAL-VARIABLE  a loop variable that is special
  :CIRCULAR          a form that holds itself
  :UNREADABLE        text the lint could not read

For a :CALL, REASON says why it is not in tail position, :NOT-TAIL (the rule
knows), :UNKNOWN (inside an operator the rule does not know) or :SPECIAL
(under a special binding), and OPERATOR names that operator."
  (file nil :read-only t :type (or null pathname))
  (line 1 :read-only t :type (integer 1))
  (name nil :read-only t :type (or null string))
  (kind :call :read-only t :type (member :call :mention :binding :reference
                                         :special-variable :circular :unreadable))
  (reason nil :read-only t :type (member nil :not-tail :unknown :special))
  (operator nil :read-only t :type (or null string)))

;;; Reading

(defun %token-limit (text start)
  "Where the token that starts at START in TEXT ends, and, as a second value,
the index of its last colon that no escape covers, or NIL."
  (nlet next ((index start) (colon nil))
    (if (>= index (length text))
        (values (length text) colon)
        (let ((character (char text index)))
          (cond ((or (whitespace? character) (member character '(#\( #\) #\; #\" #\' #\` #\,)))
                 (values index colon))
                ((char= #\\ character) (next (+ index 2) colon))
                ((char= #\| character) (next (%after-delimited text index #\|) colon))
                ((char= #\: character) (next (1+ index) index))
                (t (next (1+ index) colon)))))))

(defun %after-label (text start end)
  "The index after the #n= label that the token from START to END of TEXT
opens with, or START when it opens with none."
  (let ((mark (and (char= #\# (char text start))
                   (position-if-not #'digit-char-p text :start (1+ start) :end end))))
    (if (and mark (> mark (1+ start)) (char= #\= (char text mark)))
        (1+ mark)
        start)))

(defun %prefix-start (text start end)
  "Where the package prefix of the token from START to END of TEXT would
start, or NIL when a colon in that token is no package marker: in a keyword,
an uninterned symbol or the feature of #+ and #-."
  (let ((from (%after-label text start end)))
    (flet ((starts? (prefix)
             (let ((after (+ from (length prefix))))
               (and (<= after end) (string= prefix text :start2 from :end2 after)))))
      (and (< from end)
           (not (or (starts? ":") (starts? "#:") (starts? "#+") (starts? "#-")))
           from))))

(defun %without-package-prefixes (text)
  "A copy of TEXT, Lisp source, in which the package prefix of every symbol
is spaces, so that every character keeps its line. Keywords, uninterned
symbols, strings, comments and character literals stay as they are."
  (let ((code (copy-seq text))
        (length (length text)))
    (nlet next ((index 0))
      (if (>= index length)
          code
          (let ((character (char text index))
                (following (and (< (1+ index) length) (char text (1+ index)))))
            (cond ((char= #\; character) (next (%after-line-comment text index)))
                  ((char= #\" character) (next (%after-delimited text index #\")))
                  ((and (char= #\# character) (eql following #\|))
                   (next (%after-block-comment text index)))
                  ((and (char= #\# character) (eql following #\\)) (next (+ index 3)))
                  ;; ,@ and ,. are one mark: the @ starts no symbol.
                  ((and (char= #\, character) (member following '(#\@ #\.)))
                   (next (+ index 2)))
                  ((or (whitespace? character) (member character '(#\( #\) #\' #\` #\,)))
                   (next (1+ index)))
                  (t (multiple-value-bind (end colon) (%token-limit text index)
                       (let ((start (and colon (%prefix-start text index end))))
                         (when start
                           (fill code #\Space :start start :end (1+ colon))))
                       (next end)))))))))

(defun %line-table (text)
  "A vector that gives, for each index of TEXT and the index after its last,
the 1-based line it is on."
  (let ((table (make-array (1+ (length text)))))
    (nlet next ((index 0) (line 1))
      (setf (aref table index) line)
      (if (= index (length text))
          table
          (next (1+ index) (if (char= #\Newline (char text index)) (1+ line) line))))))

(defun %lint-readtable (positions open)
  "A standard readtable that records in POSITIONS, a hash table, the index at
which each list and each #' form starts, and that reads #. and #S and throws
their object away: neither may run anything. The CAR of OPEN holds the
indices of the lists being read, the innermost first."
  (let* ((standard (copy-readtable nil))
         (readtable (copy-readtable nil))
         (list-reader (get-macro-character #\( standard))
         (function-reader (get-dispatch-macro-character #\# #\' standard)))
    (flet ((record (form start)
             (when (consp form)
               (setf (gethash form positions) start))
             form)
           (discard (stream character argument)
             (declare (ignore character argument))
             (read stream t nil t)
             nil))
      (set-macro-character #\( (lambda (stream character)
                                 (let ((start (1- (file-position stream))))
                                   (push start (car open))
                                   ;; A failed read leaves its starts there.
                                   (let ((form (funcall list-reader stream character)))
                                     (pop (car open))
                                     (record form start))))
                           nil readtable)
      (set-dispatch-macro-character
       #\# #\' (lambda (stream character argument)
                 (let ((start (- (file-position stream) 2)))
                   (record (funcall function-reader stream character argument) start)))
       readtable)
      (set-dispatch-macro-character #\# #\. #'discard readtable)
      (set-dispatch-macro-character #\# #\S #'discard readtable))
    readtable))

(defun %read-forms (code)
  "The top-level forms of CODE; a hash table from each list among them to the
index in CODE at which it starts; and, when CODE cannot be read to its end,
the index at which the outermost unfinished form starts, or at which the
reader gave up outside any form, else NIL. The symbols are read into a
package that is deleted before this returns: only their names are of use."
  (let* ((positions (make-hash-table :test 'eq))
         (open (list '()))
         (package (make-package (symbol-name (gensym "KONBINI-NLET-LINT-"))
                                :use '("COMMON-LISP"))))
    (unwind-protect
         (with-input-from-string (stream code)
           (let ((*package* package)
                 (*readtable* (%lint-readtable positions open))
                 (*read-eval* nil)
                 (*read-suppress* nil)
                 (*read-base* 10))
             (nlet next ((forms '()))
               ;; STREAM marks the end, POSITIONS a failure: no text reads
               ;; as either.
               (let ((form (handler-case (read stream nil stream)
                             (error () positions))))
                 (cond ((eq form stream) (values (nreverse forms) positions nil))
                       ((eq form positions)
                        (values (nreverse forms) positions
                                (if (car open)
                                    (first (last (car open)))
                                    (file-position stream))))
                       (t (next (cons form forms))))))))
      (delete-package package))))

;;; Circularity

(defun %parts (object)
  "The elements of the list OBJECT, and after them its last CDR when that is
not NIL."
  (nlet next ((rest object) (taken '()))
    (cond ((consp rest) (next (cdr rest) (cons (car rest) taken)))
          ((null rest) (nreverse taken))
          (t (nreverse (cons rest taken))))))

(defun %children (object)
  "The objects that OBJECT, as the reader made it, holds."
  (cond ((consp object) (list (car object) (cdr object)))
        ((sb-impl::comma-p object) (list (sb-impl::comma-expr object)))
        ((and (vectorp object) (not (stringp object)) (not (bit-vector-p object)))
         (coerce object 'list))
        (t '())))

(defun %circular? (form)
  "True when FORM holds itself. It keeps its own stack: a list may be long."
  (let ((states (make-hash-table :test 'eq)))
    (nlet next ((stack (list (cons :enter form))))
      (and stack
           (destructuring-bind (step . object) (first stack)
             (cond ((eq step :leave)
                    (setf (gethash object states) :done)
                    (next (rest stack)))
                   ((eq (gethash object states) :open) t)
                   ((or (gethash object states) (null (%children object)))
                    (next (rest stack)))
                   (t
                    (setf (gethash object states) :open)
                    (next (reduce (lambda (stack child) (acons :enter child stack))
                                  (%children object)
                                  :initial-value (acons :leave object (rest stack)))))))))))

;;; Judging
;;;
;;; Inside a loop, its name may stand only as the operator of a call, which
;;; the rule judges, as the name of a local function or macro that shadows it,
;;; or as the name of its own block. Every other place it stands in is a
;;; finding: a macro the rule does not know may make a call of it.
;;;
;;; A SCOPE says, of one position in the source, what a self-call there would
;;; do. LOOPS holds the names of the loops visible there; TAIL those of them
;;; for which the position is a tail position. EXITS is an alist from the
;;; name of each visible block to the loops for which a value returned from
;;; that block is in tail position. HIDDEN holds the names bound to local
;;; functions and macros. REASON and OPERATOR say what last took the tail
;;; position away.

(defstruct (%scope (:copier nil))
  (loops '() :read-only t :type list)
  (tail '() :read-only t :type list)
  (exits '() :read-only t :type list)
  (hidden '() :read-only t :type list)
  (reason nil :read-only t)
  (operator nil :read-only t)
  (line 1 :read-only t)
  (positions nil :read-only t)
  (lines #() :read-only t))

(defun %scope-with (scope &key (loops (%scope-loops scope)) (tail (%scope-tail scope))
                               (exits (%scope-exits scope)) (hidden (%scope-hidden scope))
                               (reason (%scope-reason scope))
                               (operator (%scope-operator scope)) (line (%scope-line scope)))
  "SCOPE with the given parts replaced."
  (make-%scope :loops loops :tail tail :exits exits :hidden hidden :reason reason
               :operator operator :line line
               :positions (%scope-positions scope) :lines (%scope-lines scope)))

(defun %non-tail (scope operator)
  "SCOPE for a form whose value OPERATOR uses, or after which it runs more."
  (%scope-with scope :tail '() :reason :not-tail :operator operator))

(defun %barrier (scope operator &optional (reason :not-tail))
  "SCOPE inside OPERATOR, out of which no jump may go: nothing is in tail
position, RETURN-FROM included."
  (%scope-with scope :tail '() :exits '() :reason reason :operator operator))

(defun %shadow (scope names)
  "SCOPE where NAMES are bound to local functions or macros."
  (flet ((bound? (loop)
           (member loop names :test #'string=)))
    (%scope-with scope
                 :loops (remove-if #'bound? (%scope-loops scope))
                 :tail (remove-if #'bound? (%scope-tail scope))
                 :hidden (append names (%scope-hidden scope)))))

(defun %at (scope form)
  "SCOPE at the line FORM starts on, when the reader recorded it."
  (let ((start (gethash form (%scope-positions scope))))
    (if start
        (%scope-with scope :line (aref (%scope-lines scope) start))
        scope)))

(defun %name (object)
  "The name of OBJECT when it is a symbol that can name an operator, else
NIL."
  (and (symbolp object) (not (keywordp object)) (symbol-name object)))

(defun %loop-name (object scope)
  "The name of OBJECT when it is the name of a loop visible in SCOPE."
  (let ((name (%name object)))
    (and name (find name (%scope-loops scope) :test #'string=))))

(defun %report (scope kind name &key reason operator)
  "A list of one finding at the line of SCOPE."
  (list (make-nlet-finding :line (%scope-line scope) :kind kind :name name
                           :reason reason :operator operator)))

(defun %mentions (object scope)
  "A finding for each loop name in OBJECT, which the rule does not judge as
code: quoted data, a pattern, a key or a type."
  (cond ((symbolp object)
         (let ((name (%loop-name object scope)))
           (and name (%report scope :mention name))))
        ((consp object)
         (let ((scope (%at scope object)))
           (mappend (lambda (part) (%mentions part scope)) (%parts object))))
        (t (mappend (lambda (part) (%mentions part scope)) (%children object)))))

(defun %earmuffed? (name)
  "True when NAME is written as a special variable is: *name*."
  (let ((length (length name)))
    (and (> length 2) (char= #\* (char name 0)) (char= #\* (char name (1- length))))))

(defun %variable-names (tree)
  "The names of the symbols in TREE, a variable, a list of variables or a
lambda list."
  (cond ((consp tree) (mappend #'%variable-names (%parts tree)))
        ((and tree (symbolp tree)) (list (symbol-name tree)))
        (t '())))

(defun %declared-special (body)
  "The names that the declarations of BODY declare special."
  (mappend (lambda (form)
             (and (consp form)
                  (equal "DECLARE" (%name (car form)))
                  (mappend (lambda (declaration)
                             (and (consp declaration)
                                  (equal "SPECIAL" (%name (car declaration)))
                                  (%variable-names (cdr declaration))))
                           (%parts (cdr form)))))
           (%parts body)))

(defun %special-among (variables body)
  "The names among VARIABLES that a binding with BODY would bind specially."
  (let ((declared (%declared-special body)))
    (remove-if-not (lambda (name)
                     (or (%earmuffed? name) (member name declared :test #'string=)))
                   variables)))

(defun %bound (variables scope)
  "A finding for each of VARIABLES, names, that is the name of a loop."
  (mappend (lambda (name)
             (and (member name (%scope-loops scope) :test #'string=)
                  (%report scope :binding name)))
           variables))

(defun %walk-each (forms scope)
  "The findings in FORMS, each judged in SCOPE."
  (mappend (lambda (form) (%walk form scope)) (%parts forms)))

(defun %walk-body (forms scope operator)
  "The findings in FORMS, a body of OPERATOR: only the last form is in the
tail position that SCOPE gives."
  (nlet next ((rest forms) (found '()))
    (cond ((not (consp rest)) (nreverse found))
          ((consp (cdr rest))
           (next (cdr rest)
                 (revappend (%walk (car rest) (%non-tail scope operator)) found)))
          (t (next (cdr rest) (revappend (%walk (car rest) scope) found))))))

(defun %walk-clauses (clauses scope operator)
  "The findings in CLAUSES, each a key or a pattern followed by a body."
  (mappend (lambda (clause)
             (if (consp clause)
                 (append (%mentions (car clause) (%at scope clause))
                         (%walk-body (cdr clause) scope operator))
                 (%mentions clause scope)))
           (%parts clauses)))

;;; Binding forms

(defun %binding (binding)
  "The variable names that BINDING, of LET and its kin, binds, and, as a
second value, its initial forms."
  (if (consp binding)
      (values (%variable-names (car binding)) (cdr binding))
      (values (%variable-names binding) '())))

(defun %and-binding (binding)
  "As %BINDING, for one clause of AND-LET*: a variable to test, a form to
test, or a variable and its form."
  (cond ((not (consp binding)) (values '() (list binding)))
        ((endp (cdr binding)) (values '() binding))
        (t (values (%variable-names (car binding)) (cdr binding)))))

(defun %walk-parallel (bindings body scope operator)
  "The findings in the initial forms and variables of BINDINGS, made all at
once, and, as a second value, the scope of BODY under them. Leaving a special
binding undoes it, so a jump out of one is not a tail call."
  (let ((variables (mappend (lambda (binding) (values (%binding binding))) bindings)))
    (values (append (mappend (lambda (binding)
                               (%walk-each (nth-value 1 (%binding binding))
                                           (%non-tail scope operator)))
                             bindings)
                    (%bound variables scope))
            (if (%special-among variables body)
                (%barrier scope operator :special)
                scope))))

(defun %walk-sequential (bindings body scope operator parse)
  "As %WALK-PARALLEL, for BINDINGS made one after another, each read by PARSE:
what follows a special binding is under it."
  (nlet next ((rest bindings) (scope scope) (found '()))
    (if (endp rest)
        (values (nreverse found) scope)
        (multiple-value-bind (variables forms) (funcall parse (first rest))
          (let ((here (append (%walk-each forms (%non-tail scope operator))
                              (%bound variables scope))))
            (next (rest rest)
                  (if (%special-among variables body)
                      (%barrier scope operator :special)
                      scope)
                  (revappend here found)))))))

(defun %walk-lambda-list (lambda-list scope)
  "The findings in LAMBDA-LIST, an ordinary or a destructuring one: the
variables it binds, and its default forms, judged in SCOPE. The second value
is the names of those variables."
  (labels ((variable (pattern)
             (if (consp pattern)
                 (%walk-lambda-list pattern scope)
                 (let ((names (%variable-names pattern)))
                   (values (%bound names scope) names))))
           (defaulted (parameter mode)
             (let ((place (car parameter))
                   (more (consp (cdr parameter))))
               (multiple-value-bind (found names)
                   (variable (if (and (eq mode :key) (consp place))
                                 (first (rest place))
                                 place))
                 (let ((supplied (and more (%variable-names (cddr parameter)))))
                   (values (append found
                                   (and more (%walk-each (list (second parameter)) scope))
                                   (%bound supplied scope))
                           (append names supplied)))))))
    (nlet next ((rest lambda-list) (mode :required) (found '()) (names '()))
      (cond ((null rest) (values (nreverse found) names))
            ((atom rest)
             (multiple-value-bind (here bound) (variable rest)
               (values (nreverse (revappend here found)) (append bound names))))
            (t
             (let ((parameter (car rest)))
               (if (member parameter lambda-list-keywords :test #'eq)
                   (next (cdr rest)
                         (case parameter
                           ((&optional &aux) :optional)
                           (&key :key)
                           (&allow-other-keys mode)
                           (t :required))
                         found
                         names)
                   (multiple-value-bind (here bound)
                       (if (and (consp parameter) (not (eq mode :required)))
                           (defaulted parameter mode)
                           (variable parameter))
                     (next (cdr rest) mode (revappend here found)
                           (append bound names))))))))))

(defun %walk-function (lambda-list body scope operator)
  "The findings in a function of LAMBDA-LIST and BODY: a self-call in either
is a jump out of the function."
  (let ((inside (%barrier scope operator)))
    (append (%walk-lambda-list lambda-list inside)
            (%walk-each body inside))))

(defun %walk-local-definitions (definitions scope operator)
  "The findings in DEFINITIONS, the list of FLET, LABELS or MACROLET."
  (mappend (lambda (definition)
             (if (and (consp definition) (consp (cdr definition)))
                 (%walk-function (second definition) (cddr definition)
                                 (%at scope definition) operator)
                 (%mentions definition scope)))
           (%parts definitions)))

(defun %local-names (definitions)
  "The names that DEFINITIONS, the list of a local binding form, bind."
  (mappend (lambda (definition)
             (let ((name (and (consp definition) (%name (car definition)))))
               (and name (list name))))
           (%parts definitions)))

(defun %walk-nlet (arguments scope)
  "The findings in the NLET whose ARGUMENTS are its name, bindings and body,
in SCOPE. Its initial values are not in its loop; its body is in tail
position for itself, and passes on what SCOPE gives the loops around it,
unless it binds a special variable."
  (let ((name (%name (first arguments)))
        (bindings (%parts (second arguments)))
        (body (cddr arguments)))
    (if (null name)
        (%walk-each arguments (%barrier scope "nlet" :unknown))
        (let* ((variables (mappend (lambda (binding) (values (%binding binding))) bindings))
               (special (%special-among variables body))
               (inner (%scope-with scope :loops (cons name (%scope-loops scope))))
               (around (if special (%barrier inner "nlet" :special) inner))
               (tail (cons name (remove name (%scope-tail around) :test #'equal))))
          (append
           (mappend (lambda (binding)
                      (%walk-each (nth-value 1 (%binding binding)) (%non-tail scope "nlet")))
                    bindings)
           (%bound variables inner)
           (mappend (lambda (variable) (%report scope :special-variable variable)) special)
           (%walk-body body
                       (%scope-with around
                                    :tail tail
                                    :exits (acons name tail
                                                  (mapcar (lambda (exit)
                                                            (cons (car exit)
                                                                  (remove name (cdr exit)
                                                                          :test #'equal)))
                                                          (%scope-exits around))))
                       "nlet"))))))

(defun %walk-template (template scope)
  "The findings in TEMPLATE, the object of a backquote: in its commas, which
are code, in the NLET forms that it writes, and the loop names in the rest."
  (cond ((sb-impl::comma-p template)
         (%walk (sb-impl::comma-expr template) (%barrier scope "backquote")))
        ((symbolp template) (%mentions template scope))
        ((consp template)
         (let ((scope (%at scope template)))
           (if (and (equal "NLET" (%name (car template)))
                    (consp (cdr template))
                    (%name (second template)))
               (%walk-nlet (cdr template) (%barrier scope "backquote"))
               (mappend (lambda (part) (%walk-template part scope)) (%parts template)))))
        (t (mappend (lambda (part) (%walk-template part scope)) (%children template)))))

(alexandria:define-constant +known-operators+
    '(("QUOTE" . :data) ("DECLARE" . :data) ("QUASIQUOTE" . :template) ("NLET" . :nlet)
      ("PROGN" . :body) ("LOCALLY" . :body) ("AND" . :body) ("OR" . :body)
      ("WHEN" . :guarded) ("UNLESS" . :guarded) ("IF" . :if) ("COND" . :cond)
      ("CASE" . :clauses) ("ECASE" . :clauses) ("TYPECASE" . :clauses)
      ("ETYPECASE" . :clauses) ("MATCH" . :clauses) ("EMATCH" . :clauses)
      ("ECASE-OF" . :typed-clauses) ("ETYPECASE-OF" . :typed-clauses)
      ("MATCH*" . :clauses*) ("EMATCH*" . :clauses*)
      ("MULTIPLE-VALUE-MATCH" . :clauses) ("MULTIPLE-VALUE-EMATCH" . :clauses)
      ("LET" . :let) ("LET*" . :let*)
      ("IF-LET" . :if-let) ("WHEN-LET" . :when-let) ("WHEN-LET*" . :when-let*)
      ("AND-LET*" . :and-let*)
      ("MULTIPLE-VALUE-BIND" . :multiple-value-bind)
      ("DESTRUCTURING-BIND" . :destructuring-bind)
      ("FLET" . :flet) ("LABELS" . :labels) ("MACROLET" . :macrolet)
      ("SYMBOL-MACROLET" . :symbol-macrolet) ("BLOCK" . :block)
      ("RETURN-FROM" . :return-from) ("RETURN" . :return)
      ("FUNCTION" . :function) ("LAMBDA" . :lambda) ("THE" . :the)
      ("HANDLER-CASE" . :cases) ("RESTART-CASE" . :cases)
      ("HANDLER-BIND" . :binds) ("RESTART-BIND" . :binds)
      ("DOLIST" . :iteration) ("DOTIMES" . :iteration))
  :test #'equal
  :documentation "The operators that the nlet lint reads the shape of. Any
other is a barrier: nothing in it is in tail position. Some of these are
barriers too, and are named so that their variables and types are read as
what they are.")

(alexandria:define-constant +barrier-operators+
    '("UNWIND-PROTECT" "CATCH" "PROG1" "PROG2" "MULTIPLE-VALUE-PROG1" "MULTIPLE-VALUE-CALL"
      "PROGV" "SETQ" "SETF" "PSETQ" "PSETF" "INCF" "DECF" "PUSH" "PUSHNEW")
  :test #'equal
  :documentation "Special operators and macros of the language out of which
the rule knows no self-call can be in tail position. A function of the
language is known the same way.")

(defun %reason-inside (operator name scope)
  "Why a self-call inside the form whose operator is the symbol OPERATOR,
named NAME, is not in tail position: :NOT-TAIL when the rule knows the
operator, else :UNKNOWN."
  (if (and (not (member name (%scope-hidden scope) :test #'string=))
           (or (member name +barrier-operators+ :test #'string=)
               (and (eq (symbol-package operator) (find-package "COMMON-LISP"))
                    (fboundp operator)
                    (not (macro-function operator))
                    (not (special-operator-p operator)))))
      :not-tail
      :unknown))

(defun %walk-operator (name form scope)
  "The findings in FORM, whose operator is named NAME and is no loop. Tail
position passes through the operators named here and no other."
  (let* ((arguments (cdr form))
         (operator (string-downcase name))
         (kind (and (not (member name (%scope-hidden scope) :test #'string=))
                    (cdr (assoc name +known-operators+ :test #'string=)))))
    (flet ((value (form)
             (%walk form (%non-tail scope operator)))
           (body (forms in)
             (%walk-body forms in operator))
           (closed (forms)
             (%walk-each forms (%barrier scope operator))))
      (ecase (or kind :unknown)
        (:data (mappend (lambda (argument) (%mentions argument scope)) (%parts arguments)))
        (:template (%walk-template (first arguments) scope))
        (:nlet (%walk-nlet arguments scope))
        (:body (body arguments scope))
        (:guarded (append (value (first arguments)) (body (rest arguments) scope)))
        (:if (append (value (first arguments)) (%walk-each (rest arguments) scope)))
        (:cond (mappend (lambda (clause)
                          (if (consp clause)
                              (let ((scope (%at scope clause)))
                                (append (%walk (car clause) (%non-tail scope operator))
                                        (body (cdr clause) scope)))
                              (%mentions clause scope)))
                        (%parts arguments)))
        (:clauses (append (value (first arguments))
                          (%walk-clauses (rest arguments) scope operator)))
        (:typed-clauses (append (%mentions (first arguments) scope)
                                (value (second arguments))
                                (%walk-clauses (cddr arguments) scope operator)))
        (:clauses* (append (%walk-each (first arguments) (%non-tail scope operator))
                           (%walk-clauses (rest arguments) scope operator)))
        ((:let :when-let)
         (let ((bindings (first arguments)))
           ;; WHEN-LET takes one binding without a list around it.
           (multiple-value-bind (found inside)
               (%walk-parallel (if (and (eq kind :when-let) (symbolp (car bindings)))
                                   (list bindings)
                                   (%parts bindings))
                               (rest arguments) scope operator)
             (append found (body (rest arguments) inside)))))
        (:if-let
         (let ((bindings (first arguments)))
           (multiple-value-bind (found inside)
               (%walk-parallel (if (symbolp (car bindings)) (list bindings) (%parts bindings))
                               '() scope operator)
             (append found (%walk-each (rest arguments) inside)))))
        ((:let* :when-let* :and-let*)
         (multiple-value-bind (found inside)
             (%walk-sequential (%parts (first arguments)) (rest arguments) scope operator
                               (if (eq kind :and-let*) #'%and-binding #'%binding))
           (append found (body (rest arguments) inside))))
        (:multiple-value-bind
         (let ((variables (%variable-names (first arguments))))
           (append (value (second arguments))
                   (%bound variables scope)
                   (body (cddr arguments)
                         (if (%special-among variables (cddr arguments))
                             (%barrier scope operator :special)
                             scope)))))
        (:destructuring-bind
         (multiple-value-bind (found variables)
             (%walk-lambda-list (first arguments) (%non-tail scope operator))
           (append (value (second arguments))
                   found
                   (body (cddr arguments)
                         (if (%special-among variables (cddr arguments))
                             (%barrier scope operator :special)
                             scope)))))
        (:flet
         ;; A FLET's functions see the loop.
         (append (%walk-local-definitions (first arguments) scope operator)
                 (body (rest arguments) (%shadow scope (%local-names (first arguments))))))
        (:labels
         ;; A LABELS's functions see each other instead.
         (let ((inner (%shadow scope (%local-names (first arguments)))))
           (append (%walk-local-definitions (first arguments) inner operator)
                   (body (rest arguments) inner))))
        (:macrolet
         (append (%walk-local-definitions (first arguments) scope operator)
                 (body (rest arguments) (%shadow scope (%local-names (first arguments))))))
        (:symbol-macrolet
         (append (mappend (lambda (binding)
                            (if (consp binding)
                                (append (%bound (%variable-names (car binding)) scope)
                                        (closed (cdr binding)))
                                (%mentions binding scope)))
                          (%parts (first arguments)))
                 (body (rest arguments) scope)))
        (:block
         (body (rest arguments)
               (%scope-with scope :exits (acons (%name (first arguments)) (%scope-tail scope)
                                                (%scope-exits scope)))))
        ((:return-from :return)
         (let ((target (if (eq kind :return) "NIL" (%name (first arguments)))))
           (%walk (if (eq kind :return) (first arguments) (second arguments))
                  (%scope-with scope
                               :tail (cdr (assoc target (%scope-exits scope) :test #'equal))
                               :reason :not-tail
                               :operator operator))))
        (:function
         (let ((referred (%loop-name (first arguments) scope)))
           (cond (referred (%report scope :reference referred))
                 ((symbolp (first arguments)) '())
                 (t (%walk (first arguments) (%barrier scope operator))))))
        (:lambda (%walk-function (first arguments) (rest arguments) scope operator))
        (:the (append (%mentions (first arguments) scope) (closed (rest arguments))))
        (:cases
         (append (%walk (first arguments) (%barrier scope operator))
                 (mappend (lambda (clause)
                            (if (and (consp clause) (consp (cdr clause)))
                                (let ((scope (%at scope clause)))
                                  (append (%mentions (car clause) scope)
                                          (%walk-function (second clause) (cddr clause)
                                                          scope operator)))
                                (%mentions clause scope)))
                          (%parts (rest arguments)))))
        (:binds
         (append (mappend (lambda (binding)
                            (if (consp binding)
                                (append (%mentions (car binding) scope) (closed (cdr binding)))
                                (%mentions binding scope)))
                          (%parts (first arguments)))
                 (closed (rest arguments))))
        (:iteration
         (let ((spec (first arguments)))
           (append (if (consp spec)
                       (append (%bound (%variable-names (car spec)) scope) (closed (cdr spec)))
                       (closed (list spec)))
                   (closed (rest arguments)))))
        (:unknown
         (%walk-each arguments
                     (%barrier scope operator (%reason-inside (car form) name scope))))))))

(defun %walk (form scope)
  "The findings in FORM, judged in SCOPE."
  (cond ((sb-impl::comma-p form) (%walk (sb-impl::comma-expr form) scope))
        ((atom form) (%mentions form scope))
        (t (let* ((scope (%at scope form))
                  (name (%name (car form)))
                  (loop (%loop-name (car form) scope)))
             (cond (loop
                    (append (and (not (member loop (%scope-tail scope) :test #'string=))
                                 (%report scope :call loop
                                          :reason (%scope-reason scope)
                                          :operator (%scope-operator scope)))
                            (%walk-each (cdr form) (%non-tail scope (string-downcase loop)))))
                   (name (%walk-operator name form scope))
                   ;; A lambda form, or a list whose first element is a
                   ;; keyword, a number or a list: data for some macro.
                   (t (%walk-each form (%barrier scope "a form" :unknown))))))))

(defun nlet-problems (text)
  "What is wrong with the NLET loops of TEXT, Lisp source as a string, as
NLET-FINDINGs without a file, in the order of their lines: a self-call that is
not in tail position, the loop's name in any other place than the operator of
a call, a special loop variable, a form that holds itself, and text that
cannot be read to its end. The rule fails closed.

Tail position passes through the last form of an NLET body, PROGN, LOCALLY,
LET, LET*, FLET, LABELS, MACROLET, SYMBOL-MACROLET, MULTIPLE-VALUE-BIND,
DESTRUCTURING-BIND, WHEN, UNLESS, WHEN-LET, WHEN-LET*, AND-LET*, BLOCK and
each clause of COND, CASE, ECASE, TYPECASE, ETYPECASE, ECASE-OF,
ETYPECASE-OF, MATCH, EMATCH, MATCH*, EMATCH*, MULTIPLE-VALUE-MATCH and
MULTIPLE-VALUE-EMATCH; the branches of IF and IF-LET; the last argument of
AND and OR; and the value of a RETURN-FROM or RETURN whose block is the
loop's, or one inside it that is itself in tail position. A binding form that
binds a variable written *so*, or declared special in its body, passes nothing
on, and in one that binds in sequence neither does what follows that binding.
An operator of this list that a FLET, LABELS or MACROLET binds is not itself
in that scope. Nor does any operator not named here pass anything on.

Its limits. It cannot tell that a variable without earmuffs, not declared in
the form that binds it, is special. It does not expand macros: it reports a
self-call inside one it does not know, and a loop name that a local macro
definition holds, but not a self-call that a macro of another place writes
without the name standing in the loop. It does not judge an NLET that a
backquote writes with a computed name. It does not read what #+ or #- leaves
out, what #. or #S holds, or an array of rank other than one."
  (check-type text string)
  (multiple-value-bind (forms positions failure)
      (%read-forms (%without-package-prefixes text))
    (let* ((lines (%line-table text))
           (scope (make-%scope :positions positions :lines lines))
           (found (mappend (lambda (form)
                             (if (%circular? form)
                                 (%report (%at scope form) :circular nil)
                                 (%walk form scope)))
                           forms)))
      (stable-sort (if failure
                       (append found (list (make-nlet-finding
                                            :line (aref lines (min failure (length text)))
                                            :kind :unreadable)))
                       (copy-list found))
                   #'< :key #'nlet-finding-line))))

(defun nlet-findings (files)
  "An NLET-FINDING for every problem of NLET-PROBLEMS in FILES, a list of
pathnames of UTF-8 Lisp source files, in the order of FILES and then of
line."
  (check-type files list)
  (mappend (lambda (file)
             (mapcar (lambda (finding)
                       (make-nlet-finding :file (pathname file)
                                          :line (nlet-finding-line finding)
                                          :name (nlet-finding-name finding)
                                          :kind (nlet-finding-kind finding)
                                          :reason (nlet-finding-reason finding)
                                          :operator (nlet-finding-operator finding)))
                     (nlet-problems (uiop:read-file-string file))))
           files))
