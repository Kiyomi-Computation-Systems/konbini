;;;; The declarations a source file makes and the check that reads them
;;;; against the tables. DECLARING.org explains the declaration form.
;;;; Spike code: read it, never reuse it (spikes/README.org).

(in-package #:transition-tables)

;;; ------------------------------------------------------------------------
;;; Declarations

(defstruct machine
  name file tables series states aliases terminal terminal-exits atoms never
  rows retired otherwise)

(defparameter *machine-keys*
  '(:file :tables :series :states :aliases :terminal :terminal-exits :atoms
    :never :rows :retired :otherwise))

(defvar *machines* '() "Every declared machine, in the order declared.")

(define-condition declaration-error (error)
  ((text :initarg :text :reader declaration-error-text))
  (:report (lambda (condition stream)
             (write-string (declaration-error-text condition) stream))))

(defun declaration-error (control &rest arguments)
  (error 'declaration-error :text (apply #'format nil control arguments)))

(defun plist-keys (plist)
  (nlet rec ((rest plist) (acc '()))
    (if (endp rest) (nreverse acc) (rec (cddr rest) (cons (first rest) acc)))))

(defun check-keys! (name what plist allowed)
  (let ((unknown (set-difference (plist-keys plist) allowed)))
    (when unknown
      (declaration-error "machine ~A, ~A: unknown key~P ~{~S~^, ~}"
                         name what (length unknown) unknown))))

(defun register-machine! (name plist)
  (check-keys! name "machine" plist *machine-keys*)
  (dolist (row (getf plist :rows))
    (check-keys! name (first row) (rest row) '(:event :source :when :note)))
  (dolist (entry (getf plist :otherwise))
    (check-keys! name "otherwise" entry
                 '(:events :states :when :kind :outcome :cite :cite-file :why)))
  (dolist (entry (getf plist :never))
    (check-keys! name "never" entry '(:when :why)))
  (dolist (key '(:file :tables :series :states :rows))
    (unless (getf plist key)
      (declaration-error "machine ~A: ~S is required" name key)))
  (setf *machines*
        (append (remove name *machines* :key #'machine-name :test #'string=)
                (list (apply #'make-machine :name name plist))))
  name)

(defmacro define-machine (name &rest plist)
  "Declare one machine. Nothing in PLIST is evaluated."
  `(register-machine! ,name ',plist))

(defun machine-source (machine)
  "The part of the machine's name before the slash: akaibu, koseki, ..."
  (let ((name (machine-name machine)))
    (subseq name 0 (or (position #\/ name) (length name)))))

(defun atom-entry (machine atom)
  (or (assoc atom (machine-atoms machine))
      (declaration-error "machine ~A: atom ~S is used and not declared"
                         (machine-name machine) atom)))

(defun atom-domain (machine atom)
  (or (cddr (atom-entry machine atom)) '(t nil)))

(defun clauses (guard)
  "GUARD as a list of conjunctions. A guard is one conjunction of literals,
or (:or conjunction...)."
  (if (eq (first guard) :or) (rest guard) (list guard)))

(defun guard-atoms (guard)
  (mapcan (lambda (clause) (mapcar #'first clause)) (clauses guard)))

(defun check-literals! (machine where guard)
  (dolist (literal (apply #'append (clauses guard)))
    (unless (and (consp literal) (rest literal))
      (declaration-error "machine ~A, ~A: ~S is not (atom value...)"
                         (machine-name machine) where literal))
    (let ((bad (set-difference (rest literal) (atom-domain machine (first literal)))))
      (when bad
        (declaration-error "machine ~A, ~A: ~S is not a value of ~S"
                           (machine-name machine) where (first bad) (first literal))))))

;;; ------------------------------------------------------------------------
;;; Rows as read from the tables, joined with their declarations

(defstruct trow
  id line event event-text source source-text guard-text target-text
  literals undecided? note declared?)

(defstruct finding machine kind where detail)

(defun column (header pattern)
  (position-if (lambda (cell) (ppcre:scan pattern cell)) header))

(defun plain (cell)
  "CELL without the = marks that open and close org code spans. An = inside a
span, as in <=, stays."
  (squeeze (ppcre:regex-replace-all
            "(?<![\\w<>=!])=(?=\\S)|(?<=[^\\s<>!=])=(?![\\w=])" cell "")))

(defun parse-source (cell machine)
  "The states a Source cell names, and the words that are no state."
  (let* ((cell (plain cell))
         (aliases (machine-aliases machine))
         (whole (assoc cell aliases :test #'string-equal)))
    (if whole
        (values (rest whole) '())
        (let ((states '()) (unknown '()))
          (dolist (token (ppcre:split "\\s*,\\s*(?:or\\s+)?|\\s+or\\s+" cell))
            (let ((alias (assoc token aliases :test #'string-equal)))
              (cond ((string= token ""))
                    ((member token (machine-states machine) :test #'string=)
                     (push token states))
                    (alias (setf states (revappend (rest alias) states)))
                    (t (push token unknown)))))
          (values (remove-duplicates (nreverse states) :test #'string=)
                  (nreverse unknown))))))

(defun machine-tables-in-file (machine)
  "The ID tables under the headings the machine names, and the headings that
have none."
  (let* ((file (org-file (machine-file machine)))
         (found (remove-if-not
                 (lambda (table)
                   (and (id-table? table)
                        (member (org-table-heading table) (machine-tables machine)
                                :test #'string=)))
                 (org-file-tables file))))
    (values found
            (remove-if (lambda (heading)
                         (member heading found :key #'org-table-heading :test #'string=))
                       (machine-tables machine)))))

(defun row-declaration (machine id)
  (assoc id (machine-rows machine) :test #'string=))

(defun read-row (machine table line cells)
  "One table row as a TROW, with a list of findings about it."
  (let* ((header (org-table-header table))
         (id (first cells))
         (declaration (rest (row-declaration machine id)))
         (source-column (column header "^Source"))
         (guard-column (column header "^Guard"))
         (rule (gethash id (org-file-rules (org-file (machine-file machine)))))
         (source-text (if source-column (nth source-column cells) "*"))
         (findings '())
         (literals (getf declaration :when :undecided)))
    (flet ((note! (kind control &rest arguments)
             (push (make-finding :machine (machine-name machine) :kind kind :where id
                                 :detail (apply #'format nil control arguments))
                   findings)))
      (unless (row-declaration machine id)
        (note! :row-not-declared "the table row at line ~D has no declaration" line))
      (when (and (not guard-column) rule (not (rest rule)))
        (note! :guard-not-found "the rule section at line ~D has no '- Guard:' bullet"
               (first rule)))
      (unless (eq literals :undecided)
        (check-literals! machine id literals))
      (multiple-value-bind (states unknown)
          (cond ((getf declaration :source) (values (getf declaration :source) '()))
                (source-column (parse-source source-text machine))
                (t (values (machine-states machine) '())))
        (when unknown
          (note! :source-not-resolved "source cell ~S: no state or alias for ~{~S~^, ~}"
                 source-text unknown))
        (let ((strangers (set-difference states (machine-states machine) :test #'string=)))
          (when strangers
            (note! :source-not-resolved "declared source ~{~S~^, ~} is no state of the machine"
                   strangers)))
        (values
         (make-trow :id id :line line
                    :event-text (plain (second cells))
                    :event (or (getf declaration :event) (plain (second cells)))
                    :source states :source-text (plain source-text)
                    :guard-text (cond (guard-column (plain (nth guard-column cells)))
                                      ((rest rule) (plain (rest rule)))
                                      (t ""))
                    :target-text (plain (format nil "~{~A~^ / ~}"
                                                (nthcdr (1+ (max (or source-column 1)
                                                                 (or guard-column 1)))
                                                        cells)))
                    :literals (if (eq literals :undecided) '() literals)
                    :undecided? (eq literals :undecided)
                    :note (getf declaration :note)
                    :declared? (and (row-declaration machine id) t))
         findings)))))

(defun read-rows (machine)
  "Every live row of the machine's tables as a TROW, and the findings."
  (multiple-value-bind (tables missing) (machine-tables-in-file machine)
    (let ((rows '()) (findings '()) (name (machine-name machine)))
      (flet ((note! (kind where control &rest arguments)
               (push (make-finding :machine name :kind kind :where where
                                   :detail (apply #'format nil control arguments))
                     findings)))
        (dolist (heading missing)
          (note! :table-not-found heading "no ID table under the heading ~S" heading))
        (dolist (table tables)
          (dolist (row (org-table-rows table))
            (destructuring-bind (line . cells) row
              (let ((id (first cells)))
                (cond ((not (transition-id? id))
                       (note! :odd-row (format nil "line ~D" line)
                              "first cell ~S is not a transition ID" id))
                      ((/= (length cells) (length (org-table-header table)))
                       (note! :malformed-row id "line ~D has ~D cells, the header has ~D"
                              line (length cells) (length (org-table-header table))))
                      ((not (member (id-series id) (machine-series machine) :test #'string=))
                       (note! :other-series id "line ~D is in a table of this machine but ~
                                               not in its series" line))
                      ((member id (machine-retired machine) :test #'string=))
                      ((find id rows :key #'trow-id :test #'string=)
                       (note! :duplicate-id id "defined again at line ~D" line))
                      (t (multiple-value-bind (trow row-findings)
                             (read-row machine table line cells)
                           (push trow rows)
                           (setf findings (append row-findings findings)))))))))
        (dolist (declaration (machine-rows machine))
          (unless (find (first declaration) rows :key #'trow-id :test #'string=)
            (note! :declared-row-missing (first declaration)
                   "declared, and no live row of the tables has this ID"))))
      (values (nreverse rows) (nreverse findings) tables))))

;;; ------------------------------------------------------------------------
;;; What the model says happens where no row applies

(defun otherwise-applies? (entry state event)
  (flet ((covers? (key value)
           (let ((set (getf entry key :all)))
             (or (eq set :all) (member value set :test #'string=)))))
    (and (covers? :states state) (covers? :events event))))

(defun check-otherwise (machine events)
  "Findings about the machine's :otherwise entries."
  (let ((findings '()) (index 0))
    (dolist (entry (machine-otherwise machine) (nreverse findings))
      (incf index)
      (let ((where (format nil "otherwise ~D" index))
            (file (org-file (or (getf entry :cite-file) (machine-file machine)))))
        (flet ((note! (kind control &rest arguments)
                 (push (make-finding :machine (machine-name machine) :kind kind :where where
                                     :detail (apply #'format nil control arguments))
                       findings)))
          (check-literals! machine where (getf entry :when))
          (let ((kind (getf entry :kind)))
            (unless (member kind '(:stated :not-applicable))
              (declaration-error "machine ~A, ~A: :kind must be :stated or :not-applicable"
                                 (machine-name machine) where))
            (cond ((and (eq kind :stated) (not (getf entry :cite)))
                   (declaration-error "machine ~A, ~A: a :stated entry needs :cite"
                                      (machine-name machine) where))
                  ((and (eq kind :not-applicable) (not (getf entry :why)))
                   (declaration-error "machine ~A, ~A: a :not-applicable entry needs :why"
                                      (machine-name machine) where))))
          (when (and (getf entry :cite) (not (quoted-in-file? (getf entry :cite) file)))
            (note! :cite-not-found "the file does not hold the quote ~S" (getf entry :cite)))
          (let ((states (getf entry :states :all)) (named (getf entry :events :all)))
            (unless (eq states :all)
              (dolist (state states)
                (unless (member state (machine-states machine) :test #'string=)
                  (note! :otherwise-unknown "~S is no state of the machine" state))))
            (unless (eq named :all)
              (dolist (event named)
                (unless (member event events :test #'string=)
                  (note! :otherwise-unknown "~S is no event of the machine" event))))))))))

;;; ------------------------------------------------------------------------
;;; Deciding one (state, event) pair

(defparameter *most-assignments* 50000)

(defun assignments (atoms machine)
  "Every assignment of a value to each of ATOMS, as alists."
  (reduce (lambda (atom partials)
            (mapcan (lambda (value)
                      (mapcar (lambda (partial) (acons atom value partial)) partials))
                    (atom-domain machine atom)))
          atoms :from-end t :initial-value (list '())))

(defun assignment-count (atoms machine)
  (reduce #'* atoms :key (lambda (atom) (length (atom-domain machine atom)))))

(defun holds? (guard assignment)
  (some (lambda (clause)
          (every (lambda (literal)
                   (member (rest (assoc (first literal) assignment)) (rest literal)))
                 clause))
        (clauses guard)))

(defun never? (machine assignment)
  "True when the machine declares ASSIGNMENT impossible. An entry counts only
when the assignment binds every atom it names."
  (some (lambda (entry)
          (let ((guard (getf entry :when)))
            (and (every (lambda (atom) (assoc atom assignment)) (guard-atoms guard))
                 (holds? guard assignment))))
        (machine-never machine)))

(defun possible (assignments machine)
  (remove-if (lambda (assignment) (never? machine assignment)) assignments))

(defun extensions (cube atoms machine)
  (possible
   (mapcar (lambda (rest) (append cube rest))
           (assignments (remove-if (lambda (atom) (assoc atom cube)) atoms) machine))
   machine))

(defun cubes (assignments atoms machine same-class?)
  "ASSIGNMENTS, each widened by dropping every atom whose value does not
matter to SAME-CLASS?, without repeats."
  (let ((emitted '()))
    (dolist (assignment assignments (nreverse emitted))
      (unless (some (lambda (cube) (subsetp cube assignment :test #'equal)) emitted)
        (push (reduce (lambda (cube atom)
                        (let ((smaller (remove atom cube :key #'first)))
                          (if (every same-class? (extensions smaller atoms machine))
                              smaller
                              cube)))
                      atoms :initial-value assignment)
              emitted)))))

;;; STATUS is one of
;;;   :exactly-one  every guard assignment has one row, or one stated answer
;;;   :one-row      one row, guard not encoded: nothing to compare it with
;;;   :stated       no row; the model says what happens (quote checked)
;;;   :not-applicable   no row; the declaration says the pair cannot occur
;;;   :hole         no row and nothing stated for some or all assignments
;;;   :ambiguous    two rows match one assignment
;;;   :conflict     a row and a stated answer match one assignment
;;;   :undecided    rows overlap and a guard is not encoded
;;;   :partly-not-applicable  no problem, and some assignment is answered only
;;;                 by a :not-applicable entry
;;; PROBLEMS is a list of (kind key cubes). REMARKS has the same shape and
;;; does not change the status: :two-answers is an assignment with no row and
;;; two different stated answers, :not-applicable one that only a
;;; :not-applicable entry answers.
(defstruct pair state event rows status problems remarks answers)

(defun entry-label (entry)
  (or (getf entry :outcome) (getf entry :why) "?"))

(defun classify-pair (machine state event trows)
  (let* ((rows (remove-if-not
                (lambda (row)
                  (and (string= (trow-event row) event)
                       (member state (trow-source row) :test #'string=)))
                trows))
         (others (remove-if-not (lambda (entry) (otherwise-applies? entry state event))
                                (machine-otherwise machine)))
         (ids (mapcar #'trow-id rows))
         (atoms (remove-duplicates
                 (append (mapcan (lambda (row) (guard-atoms (trow-literals row))) rows)
                         (mapcan (lambda (entry) (guard-atoms (getf entry :when))) others))))
         (answers (remove-duplicates (mapcar #'entry-label others) :test #'string=)))
    (flet ((pair (status &optional problems remarks)
             (make-pair :state state :event event :rows ids :status status
                        :problems problems :remarks remarks :answers answers)))
      (cond ((and (null rows) (null others)) (pair :hole (list (list :no-row nil '(())))))
            ((some #'trow-undecided? rows)
             (pair (if (rest rows) :undecided :one-row)))
            ((> (assignment-count atoms machine) *most-assignments*)
             (pair :undecided (list (list :too-many-atoms nil '(())))))
            (t
             (flet ((problem-class (assignment)
                      (let ((matching (remove-if-not
                                       (lambda (row) (holds? (trow-literals row) assignment))
                                       rows))
                            (stated (remove-if-not
                                     (lambda (entry) (holds? (getf entry :when) assignment))
                                     others)))
                        (cond ((rest matching)
                               (list :ambiguous (mapcar #'trow-id matching)))
                              ((and matching stated)
                               (list :conflict (append (mapcar #'trow-id matching)
                                                       (mapcar #'entry-label stated))))
                              ((and (null matching) (null stated))
                               (list (if rows :gap :no-row) nil))
                              (matching nil)
                              (t
                               (let ((said (remove-duplicates
                                            (mapcar #'entry-label
                                                    (remove :not-applicable stated
                                                            :key (lambda (entry)
                                                                   (getf entry :kind))))
                                            :test #'string=)))
                                 (cond ((null said)
                                        (list :not-applicable
                                              (remove-duplicates
                                               (mapcar #'entry-label stated)
                                               :test #'string=)))
                                       ((rest said) (list :two-answers said))
                                       (t nil))))))))
               (let* ((all (possible (assignments atoms machine) machine))
                      (classes (remove-duplicates (remove nil (mapcar #'problem-class all))
                                                  :test #'equal))
                      (found
                        (mapcar (lambda (class)
                                  (flet ((same? (assignment)
                                           (equal (problem-class assignment) class)))
                                    (list (first class) (second class)
                                          (cubes (remove-if-not #'same? all)
                                                 atoms machine #'same?))))
                                classes))
                      (remark? (lambda (item)
                                 (member (first item) '(:two-answers :not-applicable))))
                      (problems (remove-if remark? found))
                      (remarks (remove-if-not remark? found))
                      (kinds (mapcar #'first problems))
                      (judged (count :not-applicable (mapcar #'problem-class all)
                                     :key #'first)))
                 (pair (cond ((member :ambiguous kinds) :ambiguous)
                             ((member :conflict kinds) :conflict)
                             (kinds :hole)
                             ((zerop judged) (if rows :exactly-one :stated))
                             ((and (null rows) (= judged (length all))) :not-applicable)
                             (t :partly-not-applicable))
                       problems remarks))))))))

;;; ------------------------------------------------------------------------
;;; One machine

(defstruct result machine rows events pairs findings tables)

(defun check-machine (machine)
  (multiple-value-bind (rows findings tables) (read-rows machine)
    (let* ((events (remove-duplicates (mapcar #'trow-event rows)
                                      :test #'string= :from-end t))
           (terminal-findings
             (mapcan (lambda (row)
                       (let ((ends (intersection (trow-source row) (machine-terminal machine)
                                                 :test #'string=)))
                         (and ends
                              (not (member (trow-id row) (machine-terminal-exits machine)
                                           :test #'string=))
                              (list (make-finding
                                     :machine (machine-name machine) :kind :terminal-exit
                                     :where (trow-id row)
                                     :detail (format nil "leaves the terminal state~P ~{~A~^, ~}"
                                                     (length ends) ends))))))
                     rows)))
      (dolist (entry (machine-never machine))
        (check-literals! machine "never" (getf entry :when))
        (unless (getf entry :why)
          (declaration-error "machine ~A: a :never entry needs :why" (machine-name machine))))
      (dolist (state (append (machine-terminal machine)
                             (mapcan (lambda (alias) (copy-list (rest alias)))
                                     (machine-aliases machine))))
        (unless (member state (machine-states machine) :test #'string=)
          (declaration-error "machine ~A: ~S is no state of the machine"
                             (machine-name machine) state)))
      (dolist (row rows)
        (unless (or (trow-undecided? row)
                    (some (lambda (assignment) (holds? (trow-literals row) assignment))
                          (possible (assignments (remove-duplicates
                                                  (guard-atoms (trow-literals row)))
                                                 machine)
                                    machine)))
          (push (make-finding :machine (machine-name machine) :kind :row-never-matches
                              :where (trow-id row)
                              :detail "the encoded guard holds for no assignment the machine allows")
                findings)))
      (make-result
       :machine machine :rows rows :events events :tables tables
       :pairs (mapcan (lambda (event)
                        (mapcar (lambda (state) (classify-pair machine state event rows))
                                (machine-states machine)))
                      events)
       :findings (append findings terminal-findings (check-otherwise machine events))))))

;;; ------------------------------------------------------------------------
;;; Checks over one source file, across its machines

(defun check-file (path results)
  "Findings about the ID tables of the file at PATH that no machine claims,
and about an ID that two machines define."
  (let* ((file (org-file path))
         (claimed (mapcan (lambda (result) (copy-list (result-tables result))) results))
         (findings '()) (seen (make-hash-table :test 'equal)))
    (dolist (table (org-file-tables file))
      (when (and (id-table? table) (not (member table claimed)))
        (push (make-finding :machine path :kind :unclaimed-table
                            :where (format nil "line ~D" (org-table-line table))
                            :detail (format nil "the ID table under ~S (~{~A~^ | ~}) belongs ~
                                                 to no declared machine"
                                            (org-table-heading table) (org-table-header table)))
              findings)))
    (dolist (result results)
      (dolist (row (result-rows result))
        (let ((earlier (gethash (trow-id row) seen)))
          (when earlier
            (push (make-finding :machine path :kind :duplicate-id :where (trow-id row)
                                :detail (format nil "defined by ~A and by ~A" earlier
                                                (machine-name (result-machine result))))
                  findings))
          (setf (gethash (trow-id row) seen) (machine-name (result-machine result))))))
    (nreverse findings)))
