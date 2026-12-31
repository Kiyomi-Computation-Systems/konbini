(in-package #:konbini.lib.sqlite.tests)

;;;; Migration fragments (ADR 0005, "Library migration fragments"; ADR 0018
;;;; AC 9; the four fixtures of the verification plan, "Fragment order"). No
;;;; library publishes a fragment yet: these are fixtures.

(defparameter *fragment-receipts*
  '((1 "CREATE TABLE receipts (id TEXT PRIMARY KEY, at TEXT NOT NULL)"
     "CREATE INDEX receipts_at ON receipts (at)")
    (2 "ALTER TABLE receipts ADD COLUMN actor TEXT"
     "CREATE INDEX receipts_actor ON receipts (actor)")
    (3 "ALTER TABLE receipts ADD COLUMN note TEXT"))
  "The versions of the fixture fragment. Never modified.")

(defun fragment-fixture (&optional (versions 2))
  "The first VERSIONS versions of the fixture fragment, as a library that
publishes them."
  (make-migration-fragment "fixture.receipts" (subseq *fragment-receipts* 0 versions)))

(defun fragment-registry (&rest statement-lists)
  "A registry with one migration for each of STATEMENT-LISTS, 0001-m, 0002-m, ..."
  (make-registry "fixture"
                 (mapcar (lambda (number statements)
                           (apply #'fixture-migration (format nil "~4,'0D-m" number) statements))
                         (alexandria:iota (length statement-lists) :start 1)
                         statement-lists)))

(defun fragment-version (version)
  "The statements of VERSION of the fixture fragment, as a service includes them."
  (migration-fragment-statements (fragment-fixture 3) version))

(defun fragment-judgement (fragment &rest statement-lists)
  "The findings of FRAGMENT-REGISTRY of STATEMENT-LISTS against FRAGMENT, each
as the list (kind versions migration)."
  (mapcar (lambda (finding)
            (list (fragment-finding-kind finding) (fragment-finding-versions finding)
                  (fragment-finding-migration finding)))
          (migration-fragment-findings (apply #'fragment-registry statement-lists) fragment)))

(defparameter *fragment-own* '("CREATE TABLE own (x)")
  "The statements of a migration that is the service's own. Never modified.")

;;; The four fixtures of the verification plan

(define-test a-registry-that-joins-two-versions-in-one-migration-is-reported
  (is equal '((:versions-joined (1 2) "0002-m"))
      (fragment-judgement (fragment-fixture) *fragment-own*
                          (append (fragment-version 1) (fragment-version 2)))))

(define-test joined-versions-are-all-named-in-ascending-order
  (is equal '((:versions-joined (1 2 3) "0001-m"))
      (fragment-judgement (fragment-fixture 3)
                          (append (fragment-version 1) (fragment-version 2)
                                  (fragment-version 3))))
  (is equal '((:versions-joined (1 3) "0001-m") (:versions-out-of-order (3) "0001-m"))
      (fragment-judgement (fragment-fixture 3)
                          (append (fragment-version 3) (fragment-version 1))
                          (fragment-version 2))
      "versions that are no neighbours")
  (is equal '((:versions-joined (1 2) "0001-m"))
      (fragment-judgement (fragment-fixture)
                          (append (fragment-version 1) (subseq (fragment-version 2) 0 1)))
      "a part of a version"))

(define-test a-registry-that-lacks-a-version-is-reported
  (is equal '((:version-missing (2) nil))
      (fragment-judgement (fragment-fixture) (fragment-version 1) *fragment-own*))
  (is equal '((:version-missing (2) nil))
      (fragment-judgement (fragment-fixture 3) (fragment-version 1) (fragment-version 3))
      "one in the middle")
  (is equal '((:version-missing (2) nil) (:version-missing (3) nil))
      (fragment-judgement (fragment-fixture 3) (fragment-version 1))))

(define-test a-registry-that-holds-the-versions-out-of-order-is-reported
  (is equal '((:versions-out-of-order (2) "0001-m"))
      (fragment-judgement (fragment-fixture) (fragment-version 2) (fragment-version 1)))
  (is equal '((:versions-out-of-order (3) "0002-m"))
      (fragment-judgement (fragment-fixture 3)
                          (fragment-version 1) (fragment-version 3) (fragment-version 2)))
  (is equal '((:version-missing (2) nil) (:versions-out-of-order (3) "0001-m"))
      (fragment-judgement (fragment-fixture 3) (fragment-version 3) (fragment-version 1))
      "the nearest lower version that is held counts"))

(define-test a-registry-that-starts-at-version-2-is-reported
  (is equal '((:starts-late (2) "0002-m"))
      (fragment-judgement (fragment-fixture) *fragment-own* (fragment-version 2)))
  (is equal '((:starts-late (2) "0001-m"))
      (fragment-judgement (fragment-fixture 3) (fragment-version 2) (fragment-version 3))
      "the versions after it are in order")
  (is equal '((:starts-late (3) "0001-m"))
      (fragment-judgement (fragment-fixture 3) (fragment-version 3))))

;;; A right registry

(define-test a-registry-with-each-version-in-a-migration-of-its-own-has-no-finding
  (is equal '() (fragment-judgement (fragment-fixture) (fragment-version 1) (fragment-version 2)))
  (is equal '() (fragment-judgement (fragment-fixture 1) (fragment-version 1))))

(define-test migrations-of-the-service-may-stand-between-the-versions
  (is equal '()
      (fragment-judgement (fragment-fixture 3)
                          *fragment-own* (fragment-version 1) '("CREATE TABLE b (x)")
                          (fragment-version 2) (fragment-version 3) '("CREATE TABLE c (x)"))))

;;; The other faults

(define-test a-registry-that-holds-nothing-of-the-fragment-is-reported
  (is equal '((:fragment-not-consumed () nil))
      (fragment-judgement (fragment-fixture) *fragment-own*))
  (is equal '((:fragment-not-consumed () nil)) (fragment-judgement (fragment-fixture))
      "an empty registry too"))

(define-test a-version-whose-statements-were-changed-is-reported
  (destructuring-bind (table index) (fragment-version 1)
    (flet ((judge (&rest statements) (fragment-judgement (fragment-fixture 1) statements)))
      (let ((changed '((:statements-changed (1) "0001-m"))))
        (is equal changed (judge table (substitute #\b #\a index :count 1 :from-end t))
            "one character")
        (is equal changed (judge table (concatenate 'string index " ")) "a space at the end")
        (is equal changed (judge table (string-downcase index)) "letter case")
        (is equal changed (judge table) "a statement absent")
        (is equal changed (judge index table) "the order")
        (is equal changed (judge table index index) "one twice"))
      (is equal '((:fragment-not-consumed () nil))
          (judge (string-downcase table) (string-downcase index))
          "with every text changed there is nothing to know the version by"))))

(define-test a-version-split-over-two-migrations-is-reported-at-both
  (is equal '((:statements-changed (1) "0001-m") (:statements-changed (1) "0002-m"))
      (fragment-judgement (fragment-fixture 1)
                          (subseq (fragment-version 1) 0 1) (subseq (fragment-version 1) 1))))

(define-test a-version-beside-other-statements-is-reported
  (is equal '((:statements-added (1) "0001-m"))
      (fragment-judgement (fragment-fixture 1) (append *fragment-own* (fragment-version 1))))
  (is equal '((:statements-added (1) "0001-m"))
      (fragment-judgement (fragment-fixture 1) (append (fragment-version 1) *fragment-own*)))
  (destructuring-bind (table index) (fragment-version 1)
    (is equal '((:statements-added (1) "0001-m"))
        (fragment-judgement (fragment-fixture 1) (list table (first *fragment-own*) index))
        "between the statements of the version")))

(define-test a-version-consumed-twice-is-reported
  (is equal '((:version-repeated (1) "0003-m"))
      (fragment-judgement (fragment-fixture)
                          (fragment-version 1) (fragment-version 2) (fragment-version 1)))
  (is equal '((:version-repeated (1) "0002-m") (:version-repeated (1) "0003-m"))
      (fragment-judgement (fragment-fixture 1)
                          (fragment-version 1) (fragment-version 1) (fragment-version 1))))

(define-test several-faults-are-reported-in-a-stable-order
  ;; By migration in registry order, then by version.
  (is equal '((:statements-added (3) "0001-m") (:versions-joined (1 2) "0002-m")
              (:statements-changed (1) "0004-m")
              (:versions-out-of-order (3) "0001-m") (:version-repeated (3) "0003-m"))
      (fragment-judgement (fragment-fixture 3)
                          (append (fragment-version 3) *fragment-own*)
                          (append (fragment-version 1) (fragment-version 2))
                          (fragment-version 3)
                          (subseq (fragment-version 1) 0 1))))

(define-test two-fragments-in-one-registry-are-judged-by-themselves
  (let ((other (make-migration-fragment "fixture.leases"
                                        '((1 "CREATE TABLE leases (id TEXT PRIMARY KEY)")
                                          (2 "ALTER TABLE leases ADD COLUMN until TEXT"))))
        (statements (list (fragment-version 1)
                          '("CREATE TABLE leases (id TEXT PRIMARY KEY)")
                          (fragment-version 2))))
    (is equal '() (apply #'fragment-judgement (fragment-fixture) statements))
    (is equal '((:version-missing (2) nil)) (apply #'fragment-judgement other statements))
    (let ((joined (list (append (fragment-version 1)
                                '("CREATE TABLE leases (id TEXT PRIMARY KEY)")))))
      (is equal '((:statements-added (1) "0001-m"))
          (apply #'fragment-judgement (fragment-fixture 1) joined)
          "one migration for two fragments is no migration of its own")
      (is equal '((:statements-added (1) "0001-m") (:version-missing (2) nil))
          (apply #'fragment-judgement other joined)))))

(define-test two-fragments-with-one-statement-in-common-cannot-both-be-right
  (let ((one (make-migration-fragment "one" '((1 "CREATE TABLE s (x)" "CREATE TABLE a (x)"))))
        (two (make-migration-fragment "two" '((1 "CREATE TABLE s (x)" "CREATE TABLE b (x)")))))
    (is equal '((:statements-changed (1) "0002-m"))
        (fragment-judgement one (migration-fragment-statements one 1)
                            (migration-fragment-statements two 1)))
    (is equal '((:statements-changed (1) "0001-m"))
        (fragment-judgement two (migration-fragment-statements one 1)
                            (migration-fragment-statements two 1)))))

(define-test a-finding-names-its-fragment-and-prints-no-sql
  (let ((finding (first (migration-fragment-findings
                         (fragment-registry (append (fragment-version 1) (fragment-version 2)))
                         (fragment-fixture)))))
    (is string= "fixture.receipts" (fragment-finding-fragment finding))
    (is string= "#<FRAGMENT-FINDING versions-joined fixture.receipts version 1 2 at 0001-m>"
        (let ((*package* (find-package '#:konbini.lib.sqlite))) (prin1-to-string finding)))
    (is string= "#<MIGRATION-FRAGMENT fixture.receipts, 2 versions>"
        (let ((*package* (find-package '#:konbini.lib.sqlite)))
          (prin1-to-string (fragment-fixture))))))

(define-test the-arguments-of-the-judgement-are-checked
  (fail (migration-fragment-findings '() (fragment-fixture)) 'type-error)
  (fail (migration-fragment-findings (fragment-registry) *fragment-receipts*) 'type-error))

;;; The fragment value

(defun fragment-refusal (function)
  "The reason, fragment and version of the MIGRATION-FRAGMENT-INVALID that
FUNCTION signals, or :NONE."
  (handler-case (progn (funcall function) :none)
    (migration-fragment-invalid (condition)
      (list (migration-fragment-invalid-reason condition)
            (migration-fragment-invalid-fragment condition)
            (migration-fragment-invalid-version condition)))))

(define-test a-fragment-that-is-none-is-refused
  (flet ((refusal (name &rest versions)
           (fragment-refusal (lambda () (make-migration-fragment name versions)))))
    (is eq :none (refusal "f" '(1 "a") '(2 "b" "c")))
    (is equal '(:name nil nil) (refusal "" '(1 "a")))
    (is equal '(:name nil nil) (refusal :f '(1 "a")))
    (is equal '(:no-version "f" nil) (refusal "f"))
    (is equal '(:version-number "f" 2) (refusal "f" '(2 "a")))
    (is equal '(:version-number "f" 0) (refusal "f" '(0 "a") '(1 "b")))
    (is equal '(:version-number "f" 3) (refusal "f" '(1 "a") '(3 "b")) "a gap")
    (is equal '(:version-number "f" 2) (refusal "f" '(2 "a") '(1 "b")) "out of order")
    (is equal '(:version-number "f" 1) (refusal "f" '(1 "a") '(1 "b")) "one number twice")
    (is equal '(:version-number "f" "a") (refusal "f" '("a")) "no number")
    (is equal '(:no-statement "f" 2) (refusal "f" '(1 "a") '(2)))
    (is equal '(:empty-statement "f" 1) (refusal "f" '(1 "a" " ")))
    (is equal '(:empty-statement "f" 1) (refusal "f" (list 1 (format nil "a~C" (code-char 0)))))
    (is equal '(:empty-statement "f" 2) (refusal "f" '(1 "a") (list 2 (lambda () "b")))
        "a function is no statement")
    (is equal '(:duplicate-statement "f" 1) (refusal "f" '(1 "a" "a")))
    (is equal '(:duplicate-statement "f" 2) (refusal "f" '(1 "a") '(2 "b" "a")))
    (fail (refusal "f" "a") 'type-error)))

(define-test a-statement-that-holds-only-comments-is-refused
  (flet ((refusal (control &rest arguments)
           (fragment-refusal
            (lambda ()
              (make-migration-fragment
               "f" (list (list 1 (apply #'format nil control arguments))))))))
    (dolist (text '("-- a" "--" "/* a */" "/**/" " /* a~%b */ -- c~%  " "-- a~%-- b~%"
                    "/* no end" "/*/"))
      (is equal '(:empty-statement "f" 1) (refusal text) "~S" text))
    (dolist (text '("-- a~%SELECT 1" "/* a */ SELECT 1" "SELECT 1 -- a" "/* a */SELECT 1/* b */"
                    "SELECT '--'" "/* a /* b */ c" "-" "/"))
      (is eq :none (refusal text) "~S" text))))

(define-test a-fragment-shares-nothing-with-its-maker
  (let* ((name (copy-seq "f"))
         (statement (copy-seq "SELECT 1"))
         (version (list 1 statement))
         (fragment (make-migration-fragment name (list version))))
    (setf (char name 0) #\X (char statement 0) #\X (second version) "changed")
    (is string= "f" (migration-fragment-name fragment))
    (is equal '("SELECT 1") (migration-fragment-statements fragment 1))))

(define-test a-fragment-answers-the-statements-of-a-version-it-has
  (is equal (rest (second *fragment-receipts*))
      (migration-fragment-statements (fragment-fixture) 2))
  (dolist (version '(0 3 -1 nil "1"))
    (is equal (list :unknown-version "fixture.receipts" version)
        (fragment-refusal (lambda () (migration-fragment-statements (fragment-fixture) version))))))

(define-test the-refusal-of-a-fragment-is-reported-without-sql
  (is string= "The migration fragment f is invalid at version 2 (no-statement)."
      (handler-case (make-migration-fragment "f" '((1 "SELECT secret") (2)))
        (migration-fragment-invalid (condition) (princ-to-string condition)))))

;;; Properties

(defun fragment-generated (sizes)
  "A fragment with one version for each of SIZES, of that many statements."
  (make-migration-fragment
   "fixture.generated"
   (mapcar (lambda (version size)
             (cons version (mapcar (lambda (index) (format nil "FRAGMENT ~D ~D" version index))
                                   (alexandria:iota size))))
           (alexandria:iota (length sizes) :start 1) sizes)))

(defun fragment-lists (sizes)
  "The statement lists of the versions of FRAGMENT-GENERATED of SIZES."
  (let ((fragment (fragment-generated sizes)))
    (mapcar (lambda (version) (migration-fragment-statements fragment version))
            (alexandria:iota (length sizes) :start 1))))

(defun fragment-interleave (lists gaps)
  "LISTS with migrations of the service between them: before the Nth of LISTS
as many as the Nth of GAPS says, and after the last as many as the next one
says. GAPS counts as 0 where it is short."
  (let ((gaps (append gaps (make-list (1+ (length lists)) :initial-element 0))))
    (append (alexandria:mappend
             (lambda (index list gap)
               (append (mapcar (lambda (own) (list (format nil "OWN ~D ~D" index own)))
                               (alexandria:iota gap))
                       (list list)))
             (alexandria:iota (length lists)) lists gaps)
            (mapcar (lambda (own) (list (format nil "OWN LAST ~D" own)))
                    (alexandria:iota (nth (length lists) gaps))))))

(defun fragment-kinds (sizes gaps lists)
  "The kinds of the findings of LISTS, interleaved by GAPS, against the
fragment of SIZES."
  (mapcar #'first (apply #'fragment-judgement (fragment-generated sizes)
                         (fragment-interleave lists gaps))))

(defun fragment-replace (lists index replacements)
  "LISTS with its element at INDEX replaced by the elements of REPLACEMENTS."
  (append (subseq lists 0 index) replacements (nthcdr (1+ index) lists)))

(defun fragment-beside (list at)
  "LIST with a statement of the service at the index AT, modulo its places."
  (let ((at (mod at (1+ (length list)))))
    (append (subseq list 0 at) '("OWN BESIDE") (nthcdr at list))))

(defun fragment-with-fault (fault lists at beside)
  "Two values: LISTS, the statement lists of the versions in order, with FAULT
injected at the index AT, and the kinds of which the judgement must give one;
or NIL when LISTS has no place for FAULT. BESIDE says where in its version the
fault :ADD puts a statement."
  (let ((list (nth at lists))
        (last? (= at (1- (length lists)))))
    (ecase fault
      (:join (and (not last?)
                  (values (fragment-replace
                           (fragment-replace lists (1+ at) '()) at
                           (list (append list (nth (1+ at) lists))))
                          '(:versions-joined))))
      (:drop (values (fragment-replace lists at '())
                     (cond ((endp (rest lists)) '(:fragment-not-consumed))
                           ((zerop at) '(:starts-late))
                           (t '(:version-missing)))))
      (:swap (and (not last?)
                  (values (fragment-replace (fragment-replace lists (1+ at) (list list))
                                            at (list (nth (1+ at) lists)))
                          '(:versions-out-of-order))))
      (:alter (and (rest list)
                   (values (fragment-replace
                            lists at (list (cons (concatenate 'string (first list) "!")
                                                 (rest list))))
                           '(:statements-changed))))
      (:add (values (fragment-replace lists at (list (fragment-beside list beside)))
                    '(:statements-added)))
      (:repeat (values (append lists (list list)) '(:version-repeated))))))

(define-test a-registry-made-rightly-from-any-fragment-has-no-finding
  (true (check-property
         "a right registry has no finding"
         (gen-tuple (gen-list (gen-integer 1 4) 5) (gen-list (gen-integer 0 3) 6))
         (lambda (items)
           (destructuring-bind (sizes gaps) items
             (or (endp sizes)
                 (endp (fragment-kinds sizes gaps (fragment-lists sizes)))))))))

(defun fragment-fault-place (lists right)
  "The index in RIGHT, the statement lists before a fault, of the version that
the fault struck; LISTS are those after it. Only :REPEAT adds a list, last."
  (if (> (length lists) (length right))
      (position (first (last lists)) right :test #'equal)
      (mismatch lists right :test #'equal)))

(define-test any-one-fault-in-a-right-registry-is-found
  (let ((faults '(:join :drop :swap :alter :add :repeat))
        (places (make-hash-table))
        (between 0))
    (true (check-property
           "one fault gives its finding"
           (gen-tuple (gen-list (gen-integer 1 4) 5) (gen-list (gen-integer 0 3) 6)
                      (gen-choice faults) (gen-integer 0 4) (gen-integer 0 4))
           (lambda (items)
             (destructuring-bind (sizes gaps fault at beside) items
               (or (endp sizes)
                   (let ((right (fragment-lists sizes)))
                     (multiple-value-bind (lists expected)
                         (fragment-with-fault fault right (mod at (length sizes)) beside)
                       (or (null expected)
                           (let ((kinds (fragment-kinds sizes gaps lists))
                                 (place (fragment-fault-place lists right)))
                             (pushnew place (gethash fault places))
                             (when (and (eq fault :add)
                                        (< 0 (position "OWN BESIDE" (nth place lists)
                                                       :test #'string=)
                                           (nth place sizes)))
                               (incf between))
                             ;; Not judged right, and for the right reason.
                             (and (consp kinds) (subsetp expected kinds)))))))))
           :cases 400))
    (dolist (fault faults)
      (true (rest (gethash fault places)) "~A struck more than one version" fault))
    (true (plusp between) "a statement was added between two of a version")))

;;; A consumed version is an ordinary migration

(defparameter *fragment-digests*
  '("8298eacc478087216b4d23a2f1ca821d8d3144f9c032b134804a86bd80dd71d7"
    "0d31b114bdc8484ccd48c3c780d79f8ae9b5bc3483af807628f194d645a9314d")
  "The literal digests that the consumer declares for versions 1 and 2.")

(defun fragment-consumer (fragment &optional (digest (first *fragment-digests*)))
  "The registry of a service that consumes FRAGMENT, written as a service
writes it: the statements come from the fragment, the digests are literals.
DIGEST is the one it declares for version 1."
  (make-registry "fixture"
                 (list (fixture-migration "0001-notes"
                                          "CREATE TABLE notes (id INTEGER PRIMARY KEY)")
                       (make-migration "0002-receipts" (migration-fragment-statements fragment 1)
                                       digest)
                       (fixture-migration "0003-tags" "CREATE TABLE tags (id INTEGER PRIMARY KEY)")
                       (make-migration "0004-receipts-actor"
                                       (migration-fragment-statements fragment 2)
                                       (second *fragment-digests*)))))

(defun fragment-edited ()
  "The fixture fragment after its publisher edited version 1 in place, which
ADR 0005 forbids."
  (destructuring-bind ((one table index) two three) *fragment-receipts*
    (declare (ignore three))
    (make-migration-fragment
     "fixture.receipts"
     (list (list one table (concatenate 'string index " WHERE at > ''")) two))))

(define-test a-consumer-that-is-judged-right-migrates-to-the-tables-of-the-fragment
  (with-temporary-directory (directory)
    (let* ((registry (fragment-consumer (fragment-fixture)))
           (path (database-path-in directory "app.db")))
      (is equal '() (migration-fragment-findings registry (fragment-fixture)))
      (is equal '("0001-notes" "0002-receipts" "0003-tags" "0004-receipts-actor")
          (migrate-at! path registry))
      (is equal '("notes" "receipts" "schema_migrations" "tags") (table-names-of path))
      (is equal '("id" "at" "actor")
          (mapcar #'second (raw-rows path "PRAGMA table_info(receipts)")))
      (is equal '() (migrate-at! path registry) "a second run applies nothing"))))

(define-test a-later-version-adds-a-column-to-a-strict-table-that-holds-rows
  ;; Both fragments of the libraries are STRICT, and SQLite checks a STRICT table when a column
  ;; is added to it (FL-APP-20)
  (with-temporary-directory (directory)
    (let* ((fragment (make-migration-fragment
                      "fixture.strict"
                      '((1 "CREATE TABLE receipts (id TEXT NOT NULL PRIMARY KEY, at INTEGER NOT NULL CHECK (at > 0)) STRICT")
                        (2 "ALTER TABLE receipts ADD COLUMN actor TEXT"
                         "ALTER TABLE receipts ADD COLUMN tries INTEGER NOT NULL DEFAULT 1 CHECK (tries > 0)"))))
           (first (migration-fragment-statements fragment 1))
           (registry (fragment-registry first (migration-fragment-statements fragment 2)))
           (path (migrated-path directory (fragment-registry first))))
      (is equal '() (migration-fragment-findings registry fragment))
      (with-connection (connection path :worker)
        (execute! connection "INSERT INTO receipts VALUES ('a', 5), ('b', 6)"))
      (is equal '("0002-m") (migrate-at! path registry))
      (is equal '(("a" 5 nil 1) ("b" 6 nil 1))
          (raw-rows path "SELECT * FROM receipts ORDER BY id")))))

(define-test a-fragment-edited-after-publication-fails-the-digest-and-the-database
  ;; ADR 0005 AC 4.
  (is equal '(:digest-mismatch "0002-receipts")
      (registry-invalid-of (lambda () (fragment-consumer (fragment-edited)))))
  (with-temporary-directory (directory)
    (let ((path (migrated-path directory (fragment-consumer (fragment-fixture)))))
      ;; A service that took the edit up with a new digest.
      (check-refused-before-ddl
       path
       (fragment-consumer (fragment-edited)
                          (compute-migration-digest
                           "0002-receipts" (migration-fragment-statements (fragment-edited) 1)))
       :checksum "0002-receipts"))))

(define-test what-the-judgement-leaves-to-the-migrator-is-refused-there
  (flet ((outcome (fragment &rest lists)
           (with-temporary-directory (directory)
             (let ((registry (apply #'fragment-registry lists)))
               (is equal '() (migration-fragment-findings registry fragment))
               (let ((condition (migrate-outcome (database-path-in directory "app.db") registry)))
                 (is eq 'migration-failed (type-of condition))
                 (and (typep condition 'migration-failed) (migration-failed-id condition)))))))
    (let ((two (make-migration-fragment "f" '((1 "CREATE TABLE a (x); CREATE TABLE b (x)")))))
      (is equal "0001-m" (outcome two (migration-fragment-statements two 1))
          "two statements in one string"))
    (is equal "0002-m"
        (outcome (fragment-fixture 1) (fragment-version 1)
                 (mapcar #'string-downcase (fragment-version 1)))
        "a retyped copy beside the right version")))
