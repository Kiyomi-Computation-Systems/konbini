(in-package #:konbini.lib.json.tests)

(defmacro values-outcome ((seconds expected-type) &body body)
  "Runs BODY with a deadline of SECONDS: :EXPECTED when it signals a condition
of EXPECTED-TYPE, :TIMED-OUT when the deadline passes, :RETURNED when it
returns. PARACHUTE:FAIL cannot stand in for this: it counts a timeout as the
expected condition."
  `(handler-case (sb-ext:with-timeout ,seconds (progn ,@body :returned))
     (,expected-type () :expected)
     (sb-ext:timeout () :timed-out)))

(defun values-seconds-since (start)
  "The seconds elapsed since the internal real time START."
  (/ (- (get-internal-real-time) start) internal-time-units-per-second))

(defun values-char-string (&rest codes)
  "A fresh string of the characters with CODES."
  (map 'string #'code-char codes))

(defun values-signalled (thunk)
  "The value of THUNK, or :SIGNALLED when it signals an ERROR."
  (handler-case (funcall thunk)
    (error () :signalled)))

(defun values-infinity ()
  "A positive infinity, made from its bits."
  (sb-kernel:make-double-float #x7ff00000 0))

(defun values-nan ()
  "A NaN, made from its bits."
  (sb-kernel:make-double-float #x7ff80000 1))

(defun values-names (object)
  "The names of OBJECT in its order."
  (mapcar #'car (json-object-members object)))

(defun values-nested-array (depth)
  "An array of DEPTH levels, each holding the next, the innermost empty."
  (do ((level 0 (1+ level))
       (value (vector) (vector value)))
      ((>= level (1- depth)) value)))

(defun values-iota (count)
  "The list 0 to COUNT - 1."
  (do ((index (1- count) (1- index))
       (result '() (cons index result)))
      ((< index 0) result)))

;;; JSON-OBJECT

(define-test the-empty-object-has-no-members
  (let ((object (json-object)))
    (true (json-object? object))
    (is = 0 (json-object-count object))
    (is equal '() (json-object-members object))
    (is equal '(nil nil) (multiple-value-list (json-object-get object "a")))))

(define-test members-keep-the-order-they-were-given-in
  (let ((object (json-object "zulu" 1 "alpha" 2 "mike" 3)))
    (is equal '("zulu" "alpha" "mike") (values-names object))
    (is equal '(("zulu" . 1) ("alpha" . 2) ("mike" . 3)) (json-object-members object))
    (is = 3 (json-object-count object))))

(define-test an-object-from-an-alist-is-the-same-object-as-one-from-arguments
  (is equal (json-object-members (json-object "b" 1 "a" "x" "c" :null))
      (json-object-members (json-object-from-alist (list (cons "b" 1) (cons "a" "x")
                                                         (cons "c" :null)))))
  (is = 0 (json-object-count (json-object-from-alist '()))))

(define-test an-object-keeps-nothing-of-the-alist-or-the-name-strings
  (let* ((name (copy-seq "key"))
         (alist (list (cons name 1) (cons "other" 2)))
         (object (json-object-from-alist alist)))
    (setf (car (first alist)) "changed"
          (cdr (second alist)) 99
          (char name 0) #\X)
    (is equal '(("key" . 1) ("other" . 2)) (json-object-members object))
    (is equal '(1 t) (multiple-value-list (json-object-get object "key")))))

(define-test the-members-list-is-fresh-on-every-call
  (let* ((object (json-object "a" 1 "b" 2))
         (first (json-object-members object)))
    (setf (car (first first)) "changed"
          (cdr (second first)) 99)
    (is equal '(("a" . 1) ("b" . 2)) (json-object-members object))
    (false (eq (first (json-object-members object)) (first (json-object-members object))))))

(define-test get-answers-the-value-and-t-or-nil-and-nil
  (let ((object (json-object "id" 7 "Name" "x" "gone" :null "off" :false "none" (json-array))))
    (is equal '(7 t) (multiple-value-list (json-object-get object "id")))
    (is equal '("x" t) (multiple-value-list (json-object-get object "Name")))
    (is equal '(:null t) (multiple-value-list (json-object-get object "gone")))
    (is equal '(:false t) (multiple-value-list (json-object-get object "off")))
    (is equalp '(#() t) (multiple-value-list (json-object-get object "none")))
    (is equal '(nil nil) (multiple-value-list (json-object-get object "Id")))
    (is equal '(nil nil) (multiple-value-list (json-object-get object "name")))
    (is equal '(nil nil) (multiple-value-list (json-object-get object "")))
    (is equal '(nil nil) (multiple-value-list (json-object-get object "id ")))))

(define-test get-finds-every-member-of-objects-of-every-small-size
  (dotimes (size 40)
    (let* ((names (mapcar (lambda (index) (format nil "n~D" index)) (values-iota size)))
           (object (json-object-from-alist (mapcar #'cons names (values-iota size)))))
      (is = size (json-object-count object))
      (is equal names (values-names object))
      (dolist (name names)
        (is equal (list (parse-integer name :start 1) t)
            (multiple-value-list (json-object-get object name))))
      (is equal '(nil nil) (multiple-value-list (json-object-get object "n-1"))))))

(define-test get-takes-a-string-with-a-fill-pointer-and-a-base-string
  (let ((object (json-object "ab" 1 "xyz" 2)))
    (is equal '(1 t)
        (multiple-value-list
         (json-object-get object (make-array 5 :element-type 'character :fill-pointer 2
                                                :initial-contents "abcde"))))
    (is equal '(2 t)
        (multiple-value-list (json-object-get object (coerce "xyz" 'simple-base-string))))))

(define-test an-object-of-many-members-is-built-and-searched-in-a-short-time
  ;; A search that walks the members for each name takes about 60000 ** 2 / 2
  ;; comparisons, which is many seconds.
  (let* ((size 60000)
         (names (mapcar (lambda (index) (format nil "member-~D" index)) (values-iota size)))
         (start (get-internal-real-time))
         (object (json-object-from-alist (mapcar #'cons names (values-iota size))))
         (found 0))
    (dolist (name names)
      (when (nth-value 1 (json-object-get object name)) (incf found)))
    (is = size found)
    (is = size (json-object-count object))
    (true (< (/ (- (get-internal-real-time) start) internal-time-units-per-second) 2))))

(define-test names-with-a-long-common-prefix-are-built-and-searched-in-a-short-time
  ;; A comparison that is slow per character, or a hash that ignores the end of
  ;; a name, shows here.
  (let* ((size 60000)
         (prefix (make-string 200 :initial-element #\p))
         (names (mapcar (lambda (index) (format nil "~A~D" prefix index)) (values-iota size)))
         (name-vector (coerce names 'simple-vector))
         (start (get-internal-real-time))
         (found 0)
         (outcome (values-outcome (5 type-error)
                    (let ((object (json-object-from-alist (mapcar #'cons names (values-iota size)))))
                      (dotimes (index 20000)
                        (when (nth-value 1 (json-object-get object (svref name-vector index)))
                          (incf found)))))))
    (is eq :returned outcome)
    (is = 20000 found)
    (true (< (values-seconds-since start) 5))))

(define-test a-name-with-a-nul-or-a-surrogate-is-not-a-name
  (dolist (codes '((0) (97 0) (0 97) (97 0 98) (#xd800) (#xdbff) (#xdc00) (#xdfff) (97 #xd83d)))
    (let ((name (apply #'values-char-string codes)))
      (fail (json-object name 1) 'type-error)
      (fail (json-object "ok" 1 name 2) 'type-error)
      (fail (json-object-from-alist (list (cons name 1))) 'type-error)
      (fail (json-object-from-alist (list (cons "ok" 1) (cons name 2))) 'type-error)))
  (is = 1 (json-object-count (json-object (values-char-string #x1f600 #xe000 #xd7ff) 1))))

(define-test two-equal-names-signal-json-duplicate-member
  (fail (json-object "a" 1 "a" 2) 'json-duplicate-member)
  (fail (json-object "a" 1 "b" 2 "a" 3) 'json-duplicate-member)
  (fail (json-object "a" 1 (copy-seq "a") 3) 'json-duplicate-member)
  (fail (json-object-from-alist (list (cons "a" 1) (cons "a" 2))) 'json-duplicate-member)
  (fail (json-object-from-alist (list (cons "x" 1) (cons "y" 2) (cons "x" 3))) 'json-duplicate-member)
  (let ((names (mapcar (lambda (index) (format nil "n~D" index)) (values-iota 50))))
    (fail (json-object-from-alist (mapcar #'cons (append names (list "n7")) (values-iota 51)))
          'json-duplicate-member))
  (is eq nil (typep (make-condition 'json-duplicate-member) 'type-error))
  (true (typep (make-condition 'json-duplicate-member) 'error))
  (is string= "Two members of a JSON object have the same name."
      (princ-to-string (make-condition 'json-duplicate-member)))
  (is string= "Two members of a JSON object have the same name."
      (handler-case (json-object "secret-name" 1 "secret-name" 2)
        (json-duplicate-member (condition) (princ-to-string condition)))))

(define-test the-names-a-caller-gets-back-are-copies
  (let* ((object (json-object "alpha" 1 "beta" 2))
         (members (json-object-members object)))
    (setf (char (car (first members)) 0) #\X)
    (is equal '("alpha" "beta") (mapcar #'car (json-object-members object)))
    (is equal '(1 t) (multiple-value-list (json-object-get object "alpha")))
    (is equal '(nil nil) (multiple-value-list (json-object-get object "Xlpha")))
    (false (eq (car (first (json-object-members object)))
               (car (first (json-object-members object)))))))

(define-test circular-arguments-are-a-type-error-and-do-not-hang
  (let ((alist (list (cons "a" 1) (cons "b" 2)))
        (list (list 1 2 3)))
    (setf (cdr (last alist)) alist
          (cdr (last list)) list)
    (is eq :expected (values-outcome (5 type-error) (json-object-from-alist alist)))
    (is eq :expected (values-outcome (5 type-error) (json-array-from-list list)))))

(define-test an-object-refuses-what-is-not-a-name-and-a-transport-value
  (fail (json-object "a") 'type-error)
  (fail (json-object "a" 1 "b") 'type-error)
  (fail (json-object :a 1) 'type-error)
  (fail (json-object nil 1) 'type-error)
  (fail (json-object 1 1) 'type-error)
  (fail (json-object "a" nil) 'type-error)
  (fail (json-object "a" t) 'type-error)
  (fail (json-object "a" '(1 2)) 'type-error)
  (fail (json-object "a" 'sym) 'type-error)
  (fail (json-object "a" 1.5f0) 'type-error)
  (fail (json-object "a" 1/2) 'type-error)
  (fail (json-object "a" (values-infinity)) 'type-error)
  (fail (json-object "a" (values-nan)) 'type-error)
  (fail (json-object "a" (values-char-string 97 0)) 'type-error)
  (fail (json-object "a" (json-array 1 nil)) 'type-error)
  (fail (json-object-from-alist (list (cons "a" nil))) 'type-error)
  (fail (json-object-from-alist (list "a")) 'type-error)
  (fail (json-object-from-alist (list nil)) 'type-error)
  (fail (json-object-from-alist (list* (cons "a" 1) 5)) 'type-error)
  (fail (json-object-from-alist 5) 'type-error)
  (fail (json-object-from-alist "ab") 'type-error))

(define-test two-names-are-equal-exactly-when-string=-says-so
  (is = 2 (json-object-count (json-object "a" 1 "A" 2)))
  (is = 2 (json-object-count (json-object "a" 1 "a " 2)))
  (is = 2 (json-object-count (json-object "" 1 (values-char-string 1) 2)))
  (let ((names (list (values-char-string #xe9) (values-char-string 101 #x301))))
    (is = 2 (json-object-count (json-object (first names) 1 (second names) 2)))))

(define-test an-object-prints-only-its-member-count
  (let ((object (json-object "password" "hunter2" "token" (json-object "inner-secret" "s3cr3t"))))
    (dolist (text (list (princ-to-string object) (prin1-to-string object)
                        (format nil "~S ~A" object object)
                        (with-output-to-string (stream) (describe object stream))
                        (with-output-to-string (stream) (describe (json-object "x" object) stream))))
      (true (search "member" text))
      (false (search "password" text))
      (false (search "hunter2" text))
      (false (search "token" text))
      (false (search "secret" text))
      (false (search "s3cr3t" text))
      (false (search "hunter" text)))
    (fail (let ((*print-readably* t)) (prin1-to-string object)) 'print-not-readable)))

(define-test an-object-has-no-copier-and-no-public-constructor
  (flet ((function-named? (name)
           (let ((symbol (find-symbol name '#:konbini.lib.json)))
             (and symbol (fboundp symbol)))))
    (false (function-named? "COPY-JSON-OBJECT"))
    (false (function-named? "MAKE-JSON-OBJECT"))
    (false (function-named? "%MAKE-JSON-OBJECT-FROM-LIST")))
  (is eq :external
      (nth-value 1 (find-symbol "JSON-OBJECT" '#:konbini.lib.json)))
  (false (nth-value 1 (find-symbol "COPY-JSON-OBJECT" '#:konbini.lib.json))))

(define-test json-object?-is-true-of-objects-only
  (true (json-object? (json-object)))
  (true (json-object? (json-object "a" 1)))
  (dolist (value (list nil t '() '(1) "a" #() 1 :null (make-hash-table) 'json-object
                       (find-class 'json-object)))
    (false (json-object? value))))

;;; JSON-ARRAY

(define-test an-array-is-a-fresh-simple-vector-of-its-values
  (let ((array (json-array 1 "a" :null)))
    (true (typep array 'simple-vector))
    (is equalp #(1 "a" :null) array))
  (is equalp #() (json-array))
  (true (typep (json-array) 'simple-vector))
  (let ((first (json-array)))
    (setf first (json-array))
    (false (eq (json-array) first)))
  (let* ((inner (json-array 1))
         (outer (json-array inner :true)))
    (is eq inner (aref outer 0))))

(define-test an-array-from-a-list-is-a-fresh-copy-and-the-empty-list-is-the-empty-array
  (let* ((list (list 1 "a" (json-array)))
         (array (json-array-from-list list)))
    (is equalp #(1 "a" #()) array)
    (true (typep array 'simple-vector))
    (setf (first list) 99)
    (is equalp #(1 "a" #()) array))
  (is equalp #() (json-array-from-list '()))
  (true (typep (json-array-from-list '()) 'simple-vector))
  (is = 1000 (length (json-array-from-list (values-iota 1000)))))

(define-test an-array-refuses-what-is-not-a-transport-value
  (fail (json-array nil) 'type-error)
  (fail (json-array 1 t) 'type-error)
  (fail (json-array '(1)) 'type-error)
  (fail (json-array 'a) 'type-error)
  (fail (json-array 1.5f0) 'type-error)
  (fail (json-array (json-array 1 nil)) 'type-error)
  (fail (json-array (values-char-string #xd800)) 'type-error)
  (fail (json-array-from-list (list 1 nil)) 'type-error)
  (fail (json-array-from-list (list 1 '())) 'type-error)
  (fail (json-array-from-list #(1 2)) 'type-error)
  (fail (json-array-from-list 5) 'type-error)
  (fail (json-array-from-list (list* 1 2)) 'type-error))

(define-test json-array?-is-true-of-simple-vectors-and-not-strings
  (true (json-array? (json-array)))
  (true (json-array? (vector 1 nil 'a)))
  (true (json-array? (make-array 0)))
  (false (json-array? "abc"))
  (false (json-array? ""))
  (false (json-array? (make-array 2 :adjustable t :initial-element 1)))
  (false (json-array? (make-array 2 :fill-pointer 1 :initial-element 1)))
  (false (json-array? nil))
  (false (json-array? '(1 2)))
  (false (json-array? (json-object)))
  (false (json-array? 5)))

;;; JSON-VALUE?

(define-test every-kind-of-transport-value-is-a-value
  (dolist (value (list (json-object) (json-object "a" 1) #() (json-array 1 (json-array))
                       "" "abc" (coerce "abc" 'simple-base-string)
                       (values-char-string #xe9 #x65e5 #x1f600 #xd7ff #xe000 #xffff #x10ffff 1 31 127)
                       0 -5 (expt 10 40) (- (expt 10 40))
                       0d0 -0d0 1.5d0 most-positive-double-float most-negative-double-float
                       least-positive-double-float
                       :true :false :null))
    (true (json-value? value))))

(define-test what-is-not-a-transport-value-is-not-a-value
  (dolist (value (list nil t '() '(1) '(:true) 'sym :other :TRUE-ish 'null
                       1.5f0 1/2 #c(1 2) (code-char 97) #\a
                       (values-infinity) (- (values-infinity)) (values-nan)
                       (values-char-string 0) (values-char-string 97 0 98)
                       (values-char-string #xd800) (values-char-string #xdbff)
                       (values-char-string #xdc00) (values-char-string #xdfff)
                       (values-char-string #xd83d #xde00)
                       (make-array 2 :adjustable t :initial-element 1)
                       (make-array 2 :fill-pointer 1 :initial-element 1)
                       (make-array 2 :element-type '(unsigned-byte 8))
                       (make-hash-table) #'car (make-array '(2 2) :initial-element 1)
                       (vector 1 nil) (vector (values-infinity)) (vector (vector "a" '(1)))
                       (make-string-output-stream)))
    (false (json-value? value))))

(define-test json-value?-never-signals-whatever-it-is-given
  (let ((circular (list 1 2)))
    (setf (cdr (cdr circular)) circular)
    (let ((self (make-array 1)))
      (setf (aref self 0) self)
      (dolist (value (list circular self (make-array 3 :fill-pointer 1 :adjustable t)
                           (make-string 3 :initial-element (code-char 0))
                           (let ((string (make-array 3 :element-type 'character :fill-pointer 1
                                                        :initial-element #\a)))
                             string)
                           (make-array 0 :element-type 'character)
                           (sb-ext:make-weak-pointer 1) (find-package :cl)))
        (is eq t (not (eq :signalled (values-signalled (lambda () (json-value? value))))))))))

(define-test an-inactive-part-of-a-fill-pointer-string-does-not-count
  (let ((string (make-array 3 :element-type 'character :fill-pointer 2
                              :initial-contents (values-char-string 97 98 0))))
    (true (json-value? string)))
  (let ((string (make-array 3 :element-type 'character :fill-pointer 3
                              :initial-contents (values-char-string 97 98 0))))
    (false (json-value? string))))

(define-test an-array-is-a-value-only-if-every-element-is
  (true (json-value? (vector "a" 1 (vector :null (json-object "k" 2)))))
  (false (json-value? (vector "a" 1 (vector :null nil))))
  (false (json-value? (vector "a" 1 (vector (vector (vector 1.5f0))))))
  (false (json-value? (vector 1 2 3 (values-char-string 0))))
  (is eq t (json-value? (vector))))

(define-test a-very-deep-array-is-refused-without-exhausting-the-stack
  (false (json-value? (values-nested-array 200000)))
  (false (json-value? (let ((deep (values-nested-array 200000)))
                        (vector deep nil))))
  (let ((deep (do ((level 0 (1+ level))
                   (value (vector nil) (vector value)))
                  ((>= level 200000) value))))
    (false (json-value? deep))))

(defun values-bounded (seconds thunk)
  "The value of THUNK, or :TIMED-OUT when it takes more than SECONDS."
  (handler-case (sb-ext:with-timeout seconds (funcall thunk))
    (sb-ext:timeout () :timed-out)))

(defun values-shared-levels (count)
  "A value of COUNT levels of vectors, each level holding the level below it
twice: 2 ** COUNT paths and COUNT vectors."
  (do ((level 1 (1+ level))
       (value (vector) (let ((inner value)) (vector inner inner))))
      ((>= level count) value)))

(define-test an-array-that-shares-parts-is-checked-in-a-short-time
  (is eq t (values-bounded 2 (lambda () (json-value? (values-shared-levels 64)))))
  (is eq nil (values-bounded 2 (lambda () (json-value? (values-shared-levels 65)))))
  (is eq nil (values-bounded 2 (lambda () (json-value? (values-shared-levels 200)))))
  (is eq nil (values-bounded 2 (lambda ()
                                 (json-value? (vector (values-shared-levels 60)
                                                      (values-shared-levels 64)))))))

(define-test an-object-made-by-the-package-is-a-value-whatever-it-holds
  (true (json-value? (json-object "a" (json-object "b" (json-array (json-object "c" 1)))))))

;;; A random transport value, for the properties of the parser and the writer.

(defparameter *values-string-pool*
  (list "" "a" "a\"b\\c/d" "tab	and
newline" "日本語" "é" "é" "😀 emoji" "  spaces  " "\\u0041 is not an escape"
        (map 'string #'code-char '(1 2 3 8 9 10 12 13 27 31 32 127 128 #x2028 #xfeff #xfffd #xffff)))
  "Strings that are hard to write: quotes, backslashes, controls, other scripts.")

(defparameter *values-double-pool*
  (list 0d0 -0d0 1d0 -1d0 1.5d0 0.1d0 1d21 1d-7 123456789.123456789d0
        most-positive-double-float most-negative-double-float
        least-positive-double-float least-negative-double-float
        2.2250738585072014d-308 4.9406564584124654d-324)
  "Doubles at the edges of the format.")

(defun values-random-double (source)
  "A finite double-float whose 64 bits are drawn at random, or one of the
edge doubles."
  (if (zerop (konbini.lib.test-support:draw-below source 4))
      (konbini.lib.test-support:draw-choice source *values-double-pool*)
      (let ((high (konbini.lib.test-support:draw-below source (expt 2 32)))
            (low (konbini.lib.test-support:draw-below source (expt 2 32))))
        (if (= #x7ff (ldb (byte 11 20) high))
            (values-random-double source)
            (sb-kernel:make-double-float (if (logbitp 31 high) (- high (expt 2 32)) high)
                                         low)))))

(defun values-random-string (source)
  "A string from the pool, or random text."
  (if (konbini.lib.test-support:draw-boolean source)
      (konbini.lib.test-support:draw-choice source *values-string-pool*)
      (funcall (gen-text 12) source)))

(defun values-random-value (source depth tally)
  "A random transport value of at most DEPTH more levels of containers. Each
kind it makes is counted in the EQUAL hash table TALLY, under a keyword."
  (flet ((made (kind value) (incf (gethash kind tally 0)) value)
         (draw (limit) (konbini.lib.test-support:draw-below source limit)))
    (let ((pick (draw (if (plusp depth) 14 11))))
      (case pick
        (0 (made :true :true))
        (1 (made :false :false))
        (2 (made :null :null))
        (3 (made :zero 0))
        ((4 5) (made :integer (- (draw 2000) 1000)))
        (6 (made :bignum (* (if (zerop (draw 2)) 1 -1) (expt 10 (+ 20 (draw 20))) (1+ (draw 9)))))
        ((7 8) (made :double (values-random-double source)))
        (9 (let ((string (values-random-string source)))
             (made (cond ((zerop (length string)) :empty-string)
                         ((some (lambda (character) (> (char-code character) 127)) string)
                          :non-ascii-string)
                         (t :ascii-string))
                   string)))
        (10 (made :integer-edge (konbini.lib.test-support:draw-choice
                                 source (list 1 -1 (1- (expt 2 62)) (expt 2 62) (- (expt 2 63))
                                              (expt 2 64)))))
        ((11 12) (let* ((size (draw 5))
                        (items (konbini.lib.test-support:call-times
                                size (lambda (source) (values-random-value source (1- depth) tally))
                                source)))
                   (made (if (zerop size) :empty-array :array) (json-array-from-list items))))
        (t (let* ((size (draw 5))
                  (members (konbini.lib.test-support:call-times
                            size
                            (lambda (source)
                              (cons (values-random-string source)
                                    (values-random-value source (1- depth) tally)))
                            source))
                  (numbered (let ((count -1))
                              (mapcar (lambda (member)
                                        (cons (format nil "~A~D" (car member) (incf count))
                                              (cdr member)))
                                      members))))
             (made (if (zerop size) :empty-object :object)
                   (json-object-from-alist numbered))))))))
