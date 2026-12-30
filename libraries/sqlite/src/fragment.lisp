(in-package #:konbini.lib.sqlite)

;;;; Migration fragments: the statements of a table that a shared library
;;;; defines, and the judgement of a service's registry against them (ADR
;;;; 0005, "Library migration fragments"). All pure, and for the build's
;;;; tests: nothing here runs when a service is served or migrated.

(defstruct (migration-fragment (:copier nil) (:predicate nil)
                               (:constructor %make-migration-fragment (name versions)))
  "The statements a library publishes for a table of its own: NAME, the
library that publishes it, and VERSIONS, a list whose Nth element is the list
of the statements of version N. Immutable; it shares no string with its
maker."
  (name "" :read-only t :type string)
  (versions '() :read-only t :type list))

(defmethod print-object ((fragment migration-fragment) stream)
  "Print the name and the number of versions, nothing else: the rest is SQL."
  (print-unreadable-object (fragment stream :type t)
    (format stream "~A, ~D version~:P" (migration-fragment-name fragment)
            (length (migration-fragment-versions fragment)))))

(defun invalid-fragment! (reason fragment version)
  "Signal MIGRATION-FRAGMENT-INVALID with REASON, FRAGMENT, a name, and VERSION."
  (error 'migration-fragment-invalid :reason reason :fragment fragment :version version))

(defun only-comments? (statement)
  "True when STATEMENT, a string, holds nothing but white space and SQL
comments: from -- to the end of the line, or from /* to */. A comment with no
end runs to the end of STATEMENT, as it does for SQLite."
  (nlet next ((start 0))
    (let* ((from (position-if-not #'statement-whitespace? statement :start start))
           (opening (and from (subseq statement from (min (+ from 2) (length statement))))))
      (cond
        ((null from) t)
        ((string= opening "--")
         (let ((end (position #\Newline statement :start from)))
           (if end (next (1+ end)) t)))
        ((string= opening "/*")
         (let ((end (search "*/" statement :start2 (+ from 2))))
           (if end (next (+ end 2)) t)))
        (t nil)))))

(defun check-fragment-version! (name number version)
  "Signal MIGRATION-FRAGMENT-INVALID unless VERSION, a list, is NUMBER and
then one or more statements."
  (check-type version cons)
  (destructuring-bind (given . statements) version
    (check-type statements list)
    (unless (eql given number) (invalid-fragment! :version-number name given))
    (when (endp statements) (invalid-fragment! :no-statement name number))
    (when (some (lambda (statement)
                  (or (blank-statement? statement) (only-comments? statement)))
                statements)
      (invalid-fragment! :empty-statement name number))))

(defun check-distinct-statements! (name versions)
  "Signal MIGRATION-FRAGMENT-INVALID :DUPLICATE-STATEMENT at the first of
VERSIONS that holds a statement for the second time in the fragment."
  (let ((seen (make-hash-table :test 'equal)))
    (dolist (version versions)
      (dolist (statement (rest version))
        (when (gethash statement seen)
          (invalid-fragment! :duplicate-statement name (first version)))
        (setf (gethash statement seen) t)))))

(defun make-migration-fragment (name versions)
  "The fragment that the library NAME publishes. VERSIONS is a list with one
element for each version, in order: the version's number, counted from 1,
followed by its statements, each a string that holds one SQL statement.
Version 1 creates the table, and each later one holds only what changes it.
A published version is never edited: a change is a new version.

Signal MIGRATION-FRAGMENT-INVALID with the name, the version and, in this
order of checks, :NAME unless NAME is a string with a character in it;
:NO-VERSION for an empty list; then for each version :VERSION-NUMBER when its
number is not the next one, :NO-STATEMENT, and :EMPTY-STATEMENT for a
statement that MAKE-MIGRATION would refuse as one or that holds only
comments; and last :DUPLICATE-STATEMENT when one text stands twice in the
fragment, in one version or in two.

What a publisher has to know:
- Two statements in one string are not noticed here, since a semicolon can
  stand inside a literal. MIGRATE-DATABASE! refuses such a string.
- The judgement knows a version by the texts of its statements, so a text
  must belong to one version only. Where a later version needs an earlier
  statement again, vary the text: give the index another name.
- Write CREATE TABLE, never CREATE TABLE IF NOT EXISTS. A service may hold a
  retyped copy of a version beside the right one, which the judgement takes
  for a migration of the service's own. The plain form makes
  MIGRATE-DATABASE! refuse that copy, because the table exists already."
  (unless (and (stringp name) (not (empty-string? name)))
    (invalid-fragment! :name nil nil))
  (check-type versions list)
  (when (endp versions) (invalid-fragment! :no-version name nil))
  (mapc (lambda (number version) (check-fragment-version! name number version))
        (alexandria:iota (length versions) :start 1) versions)
  (check-distinct-statements! name versions)
  (%make-migration-fragment
   (copy-string name)
   (mapcar (lambda (version) (mapcar #'copy-string (rest version))) versions)))

(defun migration-fragment-statements (fragment version)
  "The statements of VERSION of FRAGMENT, in order. A service includes them in
a migration of its own, which holds nothing else:

  (make-migration \"0003-receipts\" (migration-fragment-statements fragment 1)
                  \"the digest, as a literal\")

The literal digest is what refuses a published version that was edited.
Signal MIGRATION-FRAGMENT-INVALID :UNKNOWN-VERSION when FRAGMENT has no such
version."
  (check-type fragment migration-fragment)
  (let ((versions (migration-fragment-versions fragment)))
    (unless (typep version `(integer 1 ,(length versions)))
      (invalid-fragment! :unknown-version (migration-fragment-name fragment) version))
    (nth (1- version) versions)))

;;; The judgement

(defstruct (fragment-finding (:copier nil) (:predicate nil)
                             (:constructor %make-fragment-finding
                                 (kind fragment versions migration)))
  "One fault of a registry against a fragment: its KIND, the name of the
FRAGMENT, the VERSIONS it is about, a list of numbers in ascending order, and
the identifier of the MIGRATION it is about, or NIL. Immutable.
MIGRATION-FRAGMENT-FINDINGS lists the kinds."
  (kind nil :read-only t :type keyword)
  (fragment "" :read-only t :type string)
  (versions '() :read-only t :type list)
  (migration nil :read-only t :type (or null string)))

(defmethod print-object ((finding fragment-finding) stream)
  "Print every fact of FINDING; none of them is SQL."
  (print-unreadable-object (finding stream :type t)
    (format stream "~(~A~) ~A~@[ version~{ ~D~}~]~@[ at ~A~]"
            (fragment-finding-kind finding) (fragment-finding-fragment finding)
            (fragment-finding-versions finding) (fragment-finding-migration finding))))

(defstruct (holding (:copier nil) (:predicate nil)
                    (:constructor %make-holding (position migration versions whole others?)))
  "What one migration holds of a fragment: its POSITION in the registry, the
MIGRATION, the VERSIONS it holds a statement of, ascending, those of them that
it holds WHOLE (every statement once and in order), and OTHERS?, true when it
holds a statement that is none of the fragment's."
  (position 0 :read-only t :type (integer 0))
  (migration nil :read-only t :type migration)
  (versions '() :read-only t :type list)
  (whole '() :read-only t :type list)
  (others? nil :read-only t :type boolean))

(defun numbered-versions (fragment)
  "The versions of FRAGMENT in order, each a list of its number and its
statements."
  (let ((versions (migration-fragment-versions fragment)))
    (mapcar #'cons (alexandria:iota (length versions) :start 1) versions)))

(defun statement-owners (numbered)
  "A fresh hash table from each statement of NUMBERED, the NUMBERED-VERSIONS of
a fragment, to its version's number."
  (let ((owners (make-hash-table :test 'equal)))
    (dolist (version numbered owners)
      (dolist (statement (rest version))
        (setf (gethash statement owners) (first version))))))

(defun migration-holding (position migration numbered owners)
  "The HOLDING of MIGRATION, at POSITION, or NIL when it holds no statement of
the fragment whose NUMBERED-VERSIONS are NUMBERED and whose STATEMENT-OWNERS
are OWNERS."
  (let* ((statements (migration-statements migration))
         (held (mapcar (lambda (statement) (gethash statement owners)) statements))
         (versions (sort (remove-duplicates (remove nil held)) #'<)))
    (flet ((whole? (version)
             (equal (remove-if-not (lambda (statement)
                                     (eql (first version) (gethash statement owners)))
                                   statements)
                    (rest version))))
      (and versions
           (%make-holding position migration versions
                          (mapcar #'first (remove-if-not #'whole? numbered))
                          (and (some #'null held) t))))))

(defun holding-findings (holding name)
  "The finding of a migration that holds something else than one version of
the fragment NAME, as a list of one, or () when it holds one version and
nothing else."
  (let* ((versions (holding-versions holding))
         (kind (cond
                 ((rest versions) :versions-joined)
                 ((endp (holding-whole holding)) :statements-changed)
                 ((holding-others? holding) :statements-added))))
    (and kind
         (list (%make-fragment-finding kind name versions
                                       (migration-id (holding-migration holding)))))))

(defun version-findings (version holdings previous name)
  "The findings about VERSION of the fragment NAME as a whole registry holds
it. HOLDINGS are those that hold a statement of VERSION, in registry order,
and PREVIOUS is the first holding of the nearest earlier version that the
registry holds, or NIL when it holds none."
  (flet ((finding (kind holding)
           (%make-fragment-finding kind name (list version)
                                   (and holding (migration-id (holding-migration holding))))))
    (let ((first (first holdings)))
      (cond
        ((and (null first) previous) (list (finding :version-missing nil)))
        ;; Nothing earlier is held either: the first version that is held
        ;; says so, as :STARTS-LATE.
        ((null first) '())
        (t (append
            (and (null previous) (> version 1) (list (finding :starts-late first)))
            (and previous
                 (< (holding-position first) (holding-position previous))
                 (list (finding :versions-out-of-order first)))
            (mapcar (lambda (holding) (finding :version-repeated holding))
                    (rest (remove-if-not (lambda (holding)
                                           (member version (holding-whole holding)))
                                         holdings)))))))))

(defun all-version-findings (holdings numbered name)
  "VERSION-FINDINGS of every version of the fragment NAME, whose
NUMBERED-VERSIONS are NUMBERED, in version order."
  (nlet next ((rest numbered) (previous nil) (findings '()))
    (if (endp rest)
        (nreverse findings)
        (let* ((version (first (first rest)))
               (here (remove-if-not (lambda (holding)
                                      (member version (holding-versions holding)))
                                    holdings)))
          (next (rest rest)
                (or (first here) previous)
                (revappend (version-findings version here previous name) findings))))))

(defun migration-fragment-findings (registry fragment)
  "What is wrong with the way REGISTRY consumes FRAGMENT, a list of
FRAGMENT-FINDINGs that is empty when nothing is. A build-time test of every
service that uses the library calls it. Pure.

REGISTRY consumes FRAGMENT rightly when it includes every version, in version
order, each in a migration that holds the statements of that version and
nothing else (ADR 0005, \"Library migration fragments\"). Migrations of the
service's own may stand before, between and after them. Texts are compared
exactly, white space and letter case included.

When no migration holds any statement of FRAGMENT, the one finding is
:FRAGMENT-NOT-CONSUMED, with no version: a service that does not consume the
fragment does not call this. Otherwise come first, in registry order and at
most one for a migration:
- :VERSIONS-JOINED: it holds statements of several versions;
- :STATEMENTS-CHANGED: it holds statements of one version, but not each of
  them once and in order;
- :STATEMENTS-ADDED: it holds a version whole, and other statements;
then, in version order:
- :STARTS-LATE: this is the lowest version held, and it is not version 1;
- :VERSION-MISSING: no migration holds a statement of this version, though a
  lower one is held;
- :VERSIONS-OUT-OF-ORDER: the version first stands in an earlier migration
  than the nearest lower version that is held;
- :VERSION-REPEATED: a further migration holds the version whole again, one
  finding for each.

Take FRAGMENT from the publishing library's own function. An older copy of it,
judged against a registry, knows nothing of the versions published since, and
gives no finding about them.

What this does not see, or sees as something else:
- A version is known by its texts alone. One whose every statement was retyped
  is reported as absent, not as changed; a version of one statement is always
  that case. A retyped copy that stands beside the right version is taken for
  a migration of the service's own and gives no finding
  (MAKE-MIGRATION-FRAGMENT says how a publisher has the migrator refuse it).
- A migration of the service's own that alters the library's table gives no
  finding, although a change to that table is for the library to publish, as
  a new version (ADR 0005).
- Two fragments with a statement in common, in versions that otherwise
  differ, cannot both be consumed rightly by one registry: the migration of
  the one is a finding against the other."
  (check-type registry registry)
  (check-type fragment migration-fragment)
  (let* ((name (migration-fragment-name fragment))
         (migrations (registry-migrations registry))
         (numbered (numbered-versions fragment))
         (owners (statement-owners numbered))
         (holdings (remove nil (mapcar (lambda (position migration)
                                         (migration-holding position migration numbered owners))
                                       (alexandria:iota (length migrations)) migrations))))
    (if (endp holdings)
        (list (%make-fragment-finding :fragment-not-consumed name '() nil))
        (append (alexandria:mappend (lambda (holding) (holding-findings holding name))
                                    holdings)
                (all-version-findings holdings numbered name)))))
