(in-package #:konbini.lib.sqlite.tests)

;;;; Migration identifiers, payloads, digests, the registry and the
;;;; judgement of a history. All pure.

(defun registry-invalid-of (thunk)
  "Call THUNK; return the reason and the id of the MIGRATION-REGISTRY-INVALID
it signals, or :NONE when it signals nothing."
  (handler-case (progn (funcall thunk) :none)
    (migration-registry-invalid (condition)
      (list (migration-registry-invalid-reason condition)
            (migration-registry-invalid-id condition)))))

(defun mismatch-of (thunk)
  "Call THUNK; return the reason and the id of the MIGRATION-HISTORY-MISMATCH
it signals, or :NONE when it signals nothing."
  (handler-case (progn (funcall thunk) :none)
    (migration-history-mismatch (condition)
      (list (migration-history-mismatch-reason condition)
            (migration-history-mismatch-id condition)))))

(defun judgement (registry applied &rest keys)
  "The state and the pending identifiers of JUDGE-HISTORY, as a list, or the
mismatch it signals."
  (let ((outcome (mismatch-of (lambda () (apply #'judge-history registry applied keys)))))
    (if (eq outcome :none)
        (multiple-value-bind (state pending) (apply #'judge-history registry applied keys)
          (list state (mapcar #'migration-id pending)))
        outcome)))

;;; Identifiers

(define-test migration-id-syntax
  (true (migration-id? "0001-create-notes"))
  (true (migration-id? "0000-a"))
  (true (migration-id? "9999-a1-b2"))
  (false (migration-id? "0001-"))
  (false (migration-id? "0001"))
  (false (migration-id? "001-a"))
  (false (migration-id? "00001-a"))
  (false (migration-id? "0001_a"))
  (false (migration-id? "0001-A"))
  (false (migration-id? "0001-a b"))
  (false (migration-id? "0001-é"))
  (false (migration-id? "000a-b"))
  (false (migration-id? (format nil "0001-a~%")))
  (false (migration-id? ""))
  (false (migration-id? nil))
  (false (migration-id? :|0001-a|))
  (false (migration-id? 1))
  ;; Arabic-Indic digits are digits for DIGIT-CHAR-P, not ASCII digits.
  (false (migration-id? (format nil "~C~C~C~C-a" (code-char #x660) (code-char #x661)
                                (code-char #x662) (code-char #x663)))))

;;; The payload and the digest

(define-test payload-example-octet-for-octet
  (is equalp (octet-vector 48 48 48 49 45 97 10 56 58 83 69 76 69 67 84 32 49 10)
      (migration-payload "0001-a" '("SELECT 1")))
  (is equalp (octet-vector 48 48 48 49 45 97 10) (migration-payload "0001-a" '()))
  (is equalp (octet-vector 48 48 48 49 45 97 10 49 58 97 10 49 58 98 10)
      (migration-payload "0001-a" '("a" "b")))
  (is equal '(unsigned-byte 8)
      (array-element-type (migration-payload "0001-a" '("SELECT 1")))))

(define-test payload-counts-octets-not-characters
  ;; é is two octets (C3 A9), U+65E5 three (E6 97 A5), U+1F4D3 four.
  (is equalp (octet-vector 48 48 48 49 45 97 10 51 58 #xC3 #xA9 97 10)
      (migration-payload "0001-a" (list (format nil "~Ca" (code-char #xE9)))))
  (is equalp (octet-vector 48 48 48 49 45 97 10 51 58 #xE6 #x97 #xA5 10)
      (migration-payload "0001-a" (list (string (code-char #x65E5)))))
  (is equalp (octet-vector 48 48 48 49 45 97 10 52 58 #xF0 #x9F #x93 #x93 10)
      (migration-payload "0001-a" (list (string (code-char #x1F4D3)))))
  (is equalp (octet-vector 48 48 48 49 45 97 10 49 58 10 10)
      (migration-payload "0001-a" (list (string #\Newline)))))

(define-test payload-is-a-fresh-vector
  (let ((first (migration-payload "0001-a" '("x")))
        (second (migration-payload "0001-a" '("x"))))
    (is equalp first second)
    (false (eq first second))))

(define-test payload-does-not-depend-on-how-strings-were-built
  (is equalp (migration-payload "0001-a" '("SELECT 1"))
      (migration-payload (concatenate 'string "0001-" "a")
                         (list (concatenate 'string "SELECT" " " "1"))))
  (is equalp (migration-payload "0001-a" '("SELECT 1"))
      (migration-payload (coerce "0001-a" '(simple-array character (*)))
                         (list (make-array 8 :element-type 'character :adjustable t
                                             :fill-pointer t :initial-contents "SELECT 1")))))

(define-test digest-of-a-known-payload
  (let ((by-hand (octet-vector 48 48 48 49 45 97 10 56 58 83 69 76 69 67 84 32 49 10)))
    (is string= (sha256-hex by-hand) (compute-migration-digest "0001-a" '("SELECT 1")))
    (is = 64 (length (compute-migration-digest "0001-a" '("SELECT 1"))))
    (is string= (sha256-hex (migration-payload "0001-a" '("SELECT 1")))
        (compute-migration-digest "0001-a" '("SELECT 1")))
    (false (string= (compute-migration-digest "0001-a" '("SELECT 1"))
                    (compute-migration-digest "0001-a" '("SELECT 2"))))
    (false (string= (compute-migration-digest "0001-a" '("SELECT 1"))
                    (compute-migration-digest "0001-b" '("SELECT 1"))))
    ;; Statement boundaries count: one statement "ab" is not "a" and "b".
    (false (string= (compute-migration-digest "0001-a" '("ab"))
                    (compute-migration-digest "0001-a" '("a" "b"))))))

(define-test digest-is-lower-case-hexadecimal
  (let ((digest (compute-migration-digest "0001-a" '("SELECT 1"))))
    (true (every (lambda (character) (or (char<= #\0 character #\9) (char<= #\a character #\f)))
                 digest)
          "~A is not lower-case hexadecimal" digest)
    ;; Some digest among a few has a letter, so lower-casing is exercised.
    (true (some (lambda (number)
                  (some #'alpha-char-p
                        (compute-migration-digest (format nil "~4,'0D-a" number) '("SELECT 1"))))
                '(1 2 3)))))

(define-test the-sha-256-primitive-is-pinned
  ;; FIPS 180-2 test vector: SHA-256("abc").
  (is string= "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
      (sha256-hex (octet-vector 97 98 99)))
  (is string= "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
      (sha256-hex (octet-vector))))

;;; make-migration

(defun valid-migration-digest (id statements) (compute-migration-digest id statements))

(define-test make-migration-builds-and-copies
  (let* ((id (copy-seq "0001-a"))
         (statement (copy-seq "SELECT 1"))
         (statements (list statement))
         (digest (copy-seq (valid-migration-digest id statements)))
         (migration (make-migration id statements digest)))
    (is string= "0001-a" (migration-id migration))
    (is equal '("SELECT 1") (migration-statements migration))
    (is string= digest (migration-digest migration))
    (false (eq id (migration-id migration)))
    (false (eq statement (first (migration-statements migration))))
    (false (eq statements (migration-statements migration)))
    (false (eq digest (migration-digest migration)))
    (setf (char id 0) #\X (char statement 0) #\X (first statements) "changed")
    (is string= "0001-a" (migration-id migration))
    (is equal '("SELECT 1") (migration-statements migration))))

(define-test make-migration-refusals
  (let ((digest (valid-migration-digest "0001-a" '("SELECT 1"))))
    (is equal '(:id-syntax "bad") (registry-invalid-of (lambda () (make-migration "bad" '("SELECT 1") digest))))
    (is equal '(:id-syntax nil) (registry-invalid-of (lambda () (make-migration nil '("SELECT 1") digest))))
    (is equal '(:no-statement "0001-a") (registry-invalid-of (lambda () (make-migration "0001-a" '() digest))))
    (is equal '(:empty-statement "0001-a")
        (registry-invalid-of (lambda () (make-migration "0001-a" '("") digest))))
    (is equal '(:empty-statement "0001-a")
        (registry-invalid-of (lambda () (make-migration "0001-a" (list (format nil " ~C~%~C" #\Tab #\Return)) digest))))
    (is equal '(:empty-statement "0001-a")
        (registry-invalid-of (lambda () (make-migration "0001-a" '("SELECT 1" nil) digest))))
    (is equal '(:empty-statement "0001-a")
        (registry-invalid-of (lambda () (make-migration "0001-a" '("SELECT 1" 5) digest))))
    (is equal '(:digest-syntax "0001-a")
        (registry-invalid-of (lambda () (make-migration "0001-a" '("SELECT 1") (string-upcase digest)))))
    (is equal '(:digest-syntax "0001-a")
        (registry-invalid-of (lambda () (make-migration "0001-a" '("SELECT 1") (subseq digest 1)))))
    (is equal '(:digest-syntax "0001-a")
        (registry-invalid-of (lambda () (make-migration "0001-a" '("SELECT 1") (concatenate 'string digest "0")))))
    (is equal '(:digest-syntax "0001-a")
        (registry-invalid-of (lambda () (make-migration "0001-a" '("SELECT 1") (substitute #\g (char digest 0) digest :count 1)))))
    (is equal '(:digest-syntax "0001-a")
        (registry-invalid-of (lambda () (make-migration "0001-a" '("SELECT 1") nil))))
    (is equal '(:digest-mismatch "0001-a")
        (registry-invalid-of (lambda () (make-migration "0001-a" '("SELECT 2") digest))))
    (is equal '(:digest-mismatch "0001-a")
        (registry-invalid-of (lambda () (make-migration "0001-a" '("SELECT 1") (make-string 64 :initial-element #\0)))))
    (is eq :none (registry-invalid-of (lambda () (make-migration "0001-a" '("SELECT 1") digest))))))

(define-test make-migration-refusal-order
  ;; Every defect at once: the id is judged first, then the statement list,
  ;; then a statement, then the digest syntax, then the digest.
  (is equal '(:id-syntax "X") (registry-invalid-of (lambda () (make-migration "X" '() "zz"))))
  (is equal '(:no-statement "0001-a") (registry-invalid-of (lambda () (make-migration "0001-a" '() "zz"))))
  (is equal '(:empty-statement "0001-a") (registry-invalid-of (lambda () (make-migration "0001-a" '(" ") "zz"))))
  (is equal '(:digest-syntax "0001-a") (registry-invalid-of (lambda () (make-migration "0001-a" '("x") "zz")))))

;;; make-registry

(define-test make-registry-accepts-and-orders
  (let* ((migrations (fixture-migrations 3))
         (registry (make-registry "svc" migrations)))
    (is string= "svc" (registry-service registry))
    (is equal (mapcar #'migration-id migrations)
        (mapcar #'migration-id (registry-migrations registry)))
    (is = 0 (length (registry-migrations (make-registry "svc" '()))))
    ;; Gaps in the numbers are fine.
    (is eq :none (registry-invalid-of
                  (lambda () (make-registry "svc" (list (fixture-migration "0001-a" "x")
                                                        (fixture-migration "0005-b" "x"))))))))

(define-test make-registry-refusals
  (let ((a (fixture-migration "0002-a" "x"))
        (b (fixture-migration "0002-b" "x"))
        (c (fixture-migration "0001-c" "x"))
        (d (fixture-migration "0003-d" "x")))
    (is equal '(:not-increasing "0002-b") (registry-invalid-of (lambda () (make-registry "svc" (list a b)))))
    (is equal '(:not-increasing "0001-c") (registry-invalid-of (lambda () (make-registry "svc" (list a c)))))
    (is equal '(:not-increasing "0001-c") (registry-invalid-of (lambda () (make-registry "svc" (list a d c b)))))
    (is equal '(:not-increasing "0002-a") (registry-invalid-of (lambda () (make-registry "svc" (list d a)))))
    (is equal '(:not-increasing "0002-a") (registry-invalid-of (lambda () (make-registry "svc" (list a a)))))
    (is eq :none (registry-invalid-of (lambda () (make-registry "svc" (list c a d)))))
    (fail (make-registry "" '()) 'type-error)
    (fail (make-registry 'svc '()) 'type-error)))

(define-test make-registry-copies
  (let* ((migrations (fixture-migrations 2))
         (registry (make-registry "svc" migrations)))
    (setf (first migrations) nil)
    (is = 2 (length (registry-migrations registry)))
    (true (migration-p-ish (first (registry-migrations registry))))))

(defun migration-p-ish (object)
  "True when OBJECT has an identifier a migration has."
  (migration-id? (migration-id object)))

;;; judge-history

(define-test judge-fresh-and-no-history
  (let ((registry (fixture-registry 2)))
    (is equal '(:fresh ("0001-m1" "0002-m2"))
        (judgement registry '() :history-table? nil :other-tables? nil))
    (is equal '(:fresh ()) (judgement (fixture-registry 0) '() :history-table? nil))
    (is equal '(:no-history nil) (judgement registry '() :history-table? nil :other-tables? t))
    (is equal '(:no-history nil)
        (judgement registry (list (cons "junk" "junk")) :history-table? nil :other-tables? t))
    ;; A history table with no row and other schema objects is not a state
    ;; the runner makes: the objects came from elsewhere.
    (is equal '(:no-history nil) (judgement registry '() :other-tables? t))
    (is equal '(:pending ("0001-m1" "0002-m2")) (judgement registry '() :other-tables? nil))
    ;; Once rows exist, other objects are the migrations' own.
    (is equal '(:pending ("0002-m2"))
        (judgement registry (applied-of registry 1) :other-tables? t))))

(define-test judge-current-and-pending
  (let ((registry (fixture-registry 3)))
    (is equal '(:current ()) (judgement registry (applied-of registry)))
    (is equal '(:pending ("0002-m2" "0003-m3")) (judgement registry (applied-of registry 1)))
    (is equal '(:pending ("0003-m3")) (judgement registry (applied-of registry 2)))
    (is equal '(:pending ("0001-m1" "0002-m2" "0003-m3")) (judgement registry '()))
    (is equal '(:current ()) (judgement (fixture-registry 0) '()))
    (is equal '(:current ()) (judgement (fixture-registry 0) '() :history-table? t))))

(define-test judge-returns-the-registry-migrations
  (let ((registry (fixture-registry 3)))
    (multiple-value-bind (state pending) (judge-history registry (applied-of registry 1))
      (is eq :pending state)
      (is eq (second (registry-migrations registry)) (first pending)))
    (multiple-value-bind (state pending)
        (judge-history registry '() :history-table? nil)
      (is eq :fresh state)
      (is eq (first (registry-migrations registry)) (first pending)))))

(define-test judge-mismatch-reasons
  (let* ((registry (fixture-registry 3))
         (full (applied-of registry))
         (digest-of (lambda (index) (cdr (nth index full)))))
    ;; duplicate
    (is equal '(:duplicate "0001-m1") (judgement registry (list (first full) (first full))))
    (is equal '(:duplicate "0002-m2")
        (judgement registry (list (first full) (second full) (second full))))
    ;; unknown id
    (is equal '(:unknown-id "0009-x") (judgement registry (list (first full) (cons "0009-x" "abc"))))
    (is equal '(:unknown-id "0002-zzz")
        (judgement registry (list (first full) (cons "0002-zzz" (funcall digest-of 1)))))
    ;; out of order: the identifier that stands too early
    (is equal '(:out-of-order "0002-m2") (judgement registry (list (second full) (first full))))
    (is equal '(:out-of-order "0003-m3")
        (judgement registry (list (first full) (third full) (second full))))
    ;; gap: the missing identifier
    (is equal '(:gap "0001-m1") (judgement registry (list (second full))))
    (is equal '(:gap "0002-m2") (judgement registry (list (first full) (third full))))
    (is equal '(:gap "0001-m1") (judgement registry (list (third full))))
    ;; checksum
    (is equal '(:checksum "0001-m1") (judgement registry (list (cons "0001-m1" (make-string 64 :initial-element #\0)))))
    (is equal '(:checksum "0002-m2")
        (judgement registry (list (first full) (cons "0002-m2" (funcall digest-of 0)))))
    (is equal '(:checksum "0001-m1")
        (judgement registry (list (cons "0001-m1" (string-upcase (funcall digest-of 0))))))
    ;; malformed
    (is equal '(:malformed nil) (judgement registry (list (cons 1 (funcall digest-of 0)))))
    (is equal '(:malformed "0001-m1") (judgement registry (list (cons "0001-m1" nil))))
    (is equal '(:malformed "0001-m1") (judgement registry (list (cons "0001-m1" 7))))
    (is equal '(:malformed nil) (judgement registry (list "0001-m1")))
    (is equal '(:malformed nil) (judgement registry (list nil)))
    ;; more rows than the registry has
    (is equal '(:unknown-id "0004-m4")
        (judgement registry (append full (list (cons "0004-m4" "x")))))))

(define-test judge-precedence
  (let* ((registry (fixture-registry 3))
         (full (applied-of registry))
         (bad (make-string 64 :initial-element #\0)))
    ;; no-history beats everything
    (is equal '(:no-history nil)
        (judgement registry (list (cons 1 2) (cons 1 2)) :history-table? nil :other-tables? t))
    ;; malformed beats duplicate
    (is equal '(:malformed "0001-m1") (judgement registry (list (cons "0001-m1" nil) (cons 2 3))))
    (is equal '(:malformed nil) (judgement registry (list (cons 2 3) (cons "0001-m1" nil))))
    ;; duplicate beats unknown, even when the unknown comes first
    (is equal '(:duplicate "0001-m1")
        (judgement registry (list (cons "0009-x" "x") (first full) (first full))))
    ;; unknown beats out-of-order
    (is equal '(:unknown-id "0009-x")
        (judgement registry (list (second full) (first full) (cons "0009-x" "x"))))
    ;; out-of-order beats gap
    (is equal '(:out-of-order "0003-m3") (judgement registry (list (third full) (first full))))
    ;; gap beats checksum
    (is equal '(:gap "0001-m1") (judgement registry (list (cons "0002-m2" bad))))
    ;; the first checksum in order is reported
    (is equal '(:checksum "0001-m1")
        (judgement registry (list (cons "0001-m1" bad) (cons "0002-m2" bad))))))

;;; The property over generated registries

(defun applied-variants (registry k seed)
  "A list of (KIND APPLIED EXPECTED) for the first K applied entries of
REGISTRY, built from SEED: the plain prefix, and every damage that K allows."
  (let* ((full (applied-of registry k))
         (bad (make-string 64 :initial-element #\0)))
    (append
     (when (plusp k)
       (let ((j (mod seed k)))
         (list (list :checksum
                     (append (subseq full 0 j) (list (cons (car (nth j full)) bad)) (nthcdr (1+ j) full))
                     (list :checksum (car (nth j full)))))))
     (when (>= k 2)
       (let ((j (mod seed (1- k))))
         (list (list :gap (append (subseq full 0 j) (nthcdr (1+ j) full))
                     (list :gap (migration-id (nth j (registry-migrations registry)))))
               (list :out-of-order
                     (append (subseq full 0 j) (list (nth (1+ j) full) (nth j full))
                             (nthcdr (+ j 2) full))
                     (list :out-of-order (car (nth (1+ j) full)))))))
     (list (list :unknown-id (append full (list (cons "9999-unknown" "x")))
                 (list :unknown-id "9999-unknown"))))))

(define-test judge-history-property
  (let ((counts (make-hash-table)))
    (flet ((count! (kind) (incf (gethash kind counts 0))))
      (true (check-property
             "judge-history over generated registries"
             (gen-tuple (gen-integer 0 7) (gen-integer 0 1000))
             (lambda (items)
               (destructuring-bind (n seed) items
                 (let ((registry (fixture-registry n)))
                   (every
                    (lambda (k)
                      (let ((ids (mapcar #'migration-id (registry-migrations registry))))
                        (and
                         (equal (judgement registry (applied-of registry k))
                                (if (= k n) (list :current '()) (list :pending (nthcdr k ids))))
                         (progn (count! (if (= k n) :current :pending)) t)
                         (every (lambda (variant)
                                  (destructuring-bind (kind applied expected) variant
                                    (count! kind)
                                    (equal (judgement registry applied) expected)))
                                (applied-variants registry k seed)))))
                    (alexandria:iota (1+ n))))))
             :cases 60))
      (dolist (kind '(:current :pending :checksum :gap :out-of-order :unknown-id))
        (true (plusp (gethash kind counts 0)) "the property never reached ~S" kind)))))

;;; print-object

(define-test a-migration-prints-its-id-and-no-sql
  (let* ((migration (fixture-migration "0001-print" "CREATE TABLE marker_sql_5521 (x)"
                                       "INSERT INTO marker_sql_5521 VALUES ('marker_value_7')"))
         (texts (list (prin1-to-string migration) (princ-to-string migration)
                      (format nil "~S" (list migration)))))
    (dolist (text texts)
      (true (text-contains? "0001-print" text) "~A" text)
      (false (text-contains? "marker_sql_5521" text) "~A" text)
      (false (text-contains? "marker_value_7" text) "~A" text)
      (false (text-contains? (migration-digest migration) text) "~A" text))))

(define-test a-registry-prints-its-service-and-its-size-and-no-sql
  (let* ((registry (make-registry "fixture-service"
                                  (list (fixture-migration "0001-a" "CREATE TABLE marker_sql_5521 (x)")
                                        (fixture-migration "0002-b" "INSERT INTO marker_sql_5521 VALUES (1)"))))
         (texts (list (prin1-to-string registry) (princ-to-string registry)
                      (format nil "~S" (list registry)))))
    (dolist (text texts)
      (true (text-contains? "fixture-service" text) "~A" text)
      (true (text-contains? "2" text) "~A" text)
      (false (text-contains? "marker_sql_5521" text) "~A" text)
      (false (text-contains? "0001-a" text) "~A" text))))
