(in-package #:konbini.lib.json.tests)

(defun writer-octets (text)
  "The UTF-8 octets of TEXT."
  (sb-ext:string-to-octets text :external-format :utf-8))

(defun writer-bytes (&rest octets)
  "A fresh simple octet vector of OCTETS."
  (make-array (length octets) :element-type '(unsigned-byte 8) :initial-contents octets))

(defun writer-reason (value)
  "The reason WRITE-JSON refuses VALUE with, or :WRITTEN."
  (handler-case (progn (write-json value) :written)
    (json-unwritable (condition) (json-unwritable-reason condition))))

(defun writer-round-trip (value)
  "What PARSE-JSON makes of the octets of what WRITE-JSON makes of VALUE."
  (parse-json (writer-octets (write-json value))))

(defun writer-same? (left right)
  "True when LEFT and RIGHT are the same transport value as the round-trip
property of WRITE-JSON means it: objects with the same names and values in the
same order, arrays element by element, strings by STRING=, numbers by EQL,
keywords by EQ."
  (cond ((json-object? left)
         (and (json-object? right)
              (let ((left-members (json-object-members left))
                    (right-members (json-object-members right)))
                (and (= (length left-members) (length right-members))
                     (every (lambda (one two)
                              (and (string= (car one) (car two))
                                   (writer-same? (cdr one) (cdr two))))
                            left-members right-members)))))
        ((json-array? left)
         (and (json-array? right)
              (= (length left) (length right))
              (every #'writer-same? left right)))
        ((stringp left) (and (stringp right) (string= left right)))
        ((keywordp left) (eq left right))
        (t (eql left right))))

(defun writer-mixed (depth)
  "A value of DEPTH levels that alternate vector and object, the outermost a
vector, the innermost empty. A JSON-OBJECT checks its member values, so an
object cannot be made around a deep value; each object is made around a
shallow vector that is filled afterwards."
  (let ((vectors (make-array (+ depth 2) :initial-element nil))
        (objects (make-array (+ depth 2) :initial-element nil)))
    (do ((level 1 (+ level 2)))
        ((> level depth))
      (setf (svref vectors level) (if (= level depth) (vector) (vector 0))))
    (do ((level (if (evenp depth) depth (1- depth)) (- level 2)))
        ((< level 2))
      (setf (svref objects level)
            (if (= level depth) (json-object) (json-object "a" (svref vectors (1+ level))))))
    (do ((level 1 (+ level 2)))
        ((>= level depth))
      (setf (svref (svref vectors level) 0) (svref objects (1+ level))))
    (svref vectors 1)))

(defun writer-deep (depth kind)
  "A value of DEPTH levels of containers of KIND (:array, :object or
:mixed), the innermost empty. An :object chain cannot be made deeper than 65
levels, because JSON-OBJECT checks its member values."
  (ecase kind
    (:array (do ((level 1 (1+ level))
                 (value (vector) (vector value)))
                ((>= level depth) value)))
    (:object (do ((level 1 (1+ level))
                  (value (json-object) (json-object "a" value)))
                 ((>= level depth) value)))
    (:mixed (writer-mixed depth))))

(defun writer-bounded-reason (seconds value)
  "WRITER-REASON of VALUE, or :TIMED-OUT after SECONDS."
  (values-bounded seconds (lambda () (writer-reason value))))

;;; The text

(define-test the-keywords-and-integers-are-written-as-json-literals
  (is string= "true" (write-json :true))
  (is string= "false" (write-json :false))
  (is string= "null" (write-json :null))
  (is string= "0" (write-json 0))
  (is string= "-5" (write-json -5))
  (is string= "42" (write-json 42))
  (is string= "12345678901234567890123" (write-json 12345678901234567890123))
  (is string= "-12345678901234567890123" (write-json -12345678901234567890123))
  (is string= "1000000000000000000000000000000000000000" (write-json (expt 10 39))))

(define-test the-empty-containers-are-written-as-braces-and-brackets
  (is string= "{}" (write-json (json-object)))
  (is string= "[]" (write-json (json-array)))
  (is string= "[[],{},[{}]]" (write-json (json-array (json-array) (json-object)
                                                     (json-array (json-object))))))

(define-test members-are-written-in-the-order-of-the-object-with-no-white-space
  (is string= "{\"zulu\":1,\"alpha\":[true,null,\"x\"],\"mike\":{\"b\":2,\"a\":false}}"
      (write-json (json-object "zulu" 1
                               "alpha" (json-array :true :null "x")
                               "mike" (json-object "b" 2 "a" :false))))
  (is string= "[3,2,1]" (write-json (json-array 3 2 1)))
  (is string= "{\"\":\"\"}" (write-json (json-object "" ""))))

(define-test doubles-are-written-in-the-shortest-form-without-a-lisp-marker
  (is string= "1.5" (write-json 1.5d0))
  (is string= "0.1" (write-json 0.1d0))
  (is string= "1.0" (write-json 1d0))
  (is string= "-1.5" (write-json -1.5d0))
  (is string= "-0.0" (write-json -0d0))
  (is string= "0.0" (write-json 0d0))
  (dolist (double (list 1d21 1d-7 1d100 1d-100 most-positive-double-float least-positive-double-float
                        123456789.123456789d0 1d23 9007199254740993d0))
    (let ((text (write-json double)))
      (true (every (lambda (character) (find character "0123456789.-e+")) text))
      (true (find #\. text))
      (is eql double (writer-round-trip double)))))

(define-test every-double-edge-reads-back-as-the-same-double
  (dolist (double (list 0d0 -0d0 1d0 -1d0 0.1d0 1d21 1d-7 1d22 1d23 5d-324 -5d-324
                        most-positive-double-float most-negative-double-float
                        least-positive-double-float least-negative-double-float
                        2.2250738585072014d-308 2.225073858507201d-308 1.7976931348623157d308
                        9007199254740992d0 9007199254740993d0 4.35d0 0.3d0 100d0 1d15 1d16 1d17))
    (is eql double (writer-round-trip double))))

(define-test a-string-is-quoted-and-escaped
  (is string= "\"\"" (write-json ""))
  (is string= "\"abc\"" (write-json "abc"))
  (is string= "\"a\\\"b\\\\c/d\"" (write-json "a\"b\\c/d"))
  (is string= "\"\\n\\t\\r\\b\\f\"" (write-json (format nil "~C~C~C~C~C" #\Newline #\Tab #\Return
                                                         #\Backspace #\Page)))
  (is string= (format nil "\"\\u0001\\u001f\\u000b~Cx\"" (code-char 127)) (write-json (map 'string #'code-char '(1 31 11 127 120)))))

(define-test every-character-below-space-is-escaped-and-the-others-are-written-as-themselves
  (dotimes (code 32)
    (unless (zerop code)
      (let* ((text (write-json (string (code-char code))))
             (inside (subseq text 1 (1- (length text)))))
        (true (char= #\\ (char inside 0)))
        (true (every (lambda (character) (>= (char-code character) 32)) text))
        (is string= (string (code-char code)) (parse-json (writer-octets text))))))
  (is string= (format nil "\"\\u0001\\u001f~C\"" #\Space) (write-json (map 'string #'code-char '(1 31 32))))
  (dolist (code '(32 33 35 47 91 93 126 127 128 #xe9 #x7ff #x800 #x2028 #x2029 #xd7ff #xe000 #xfeff
                  #xfffd #xffff #x10000 #x1f600 #x10ffff))
    (let ((string (string (code-char code))))
      (is string= (concatenate 'string "\"" string "\"") (write-json string)))))

(define-test non-ascii-text-is-written-as-the-characters
  (is string= (format nil "\"~C~C~C\"" (code-char #x65e5) (code-char #x672c) (code-char #x1f600))
      (write-json (map 'string #'code-char '(#x65e5 #x672c #x1f600))))
  (is equalp (writer-bytes 34 #xc3 #xa9 34) (writer-octets (write-json (string (code-char #xe9))))))

(define-test a-name-is-written-like-a-string
  (is string= (format nil "{\"a\\\"b\":1,\"~C\":2}" (code-char #xe9))
      (write-json (json-object "a\"b" 1 (string (code-char #xe9)) 2))))

(define-test the-result-is-a-fresh-string-and-the-value-is-not-changed
  (let* ((value (json-array 1 "a" (json-object "k" (json-array :null))))
         (copy (json-array 1 "a" (json-object "k" (json-array :null))))
         (first (write-json value))
         (second (write-json value)))
    (true (stringp first))
    (is string= first second)
    (false (eq first second))
    (true (writer-same? copy value)))
  (let ((string (copy-seq "abc")))
    (write-json string)
    (is string= "abc" string)))

(define-test a-string-with-a-fill-pointer-or-of-base-characters-is-written
  (is string= "\"ab\""
      (write-json (make-array 5 :element-type 'character :fill-pointer 2 :initial-contents "abcde")))
  (is string= "\"ab\"" (write-json (coerce "ab" 'simple-base-string)))
  (is string= "\"ab\""
      (write-json (make-array 3 :element-type 'character :fill-pointer 2
                                :initial-contents (map 'string #'code-char '(97 98 0))))))

;;; Refusals

(defun writer-nan ()
  "A NaN, made from its bits."
  (sb-kernel:make-double-float #x7ff80000 1))

(define-test what-is-not-a-transport-value-is-not-written
  (let ((circular (list 1 2)))
    (setf (cdr (cdr circular)) circular)
    (dolist (value (list nil t '() '(1 2) '(:true) circular 'sym :other :|true| 'null
                         1.5f0 1/2 #c(1 2) #\a
                         sb-ext:double-float-positive-infinity sb-ext:double-float-negative-infinity
                         (writer-nan)
                         (map 'string #'code-char '(0)) (map 'string #'code-char '(97 0 98))
                         (map 'string #'code-char '(#xd800)) (map 'string #'code-char '(#xdbff))
                         (map 'string #'code-char '(#xdc00)) (map 'string #'code-char '(#xdfff))
                         (map 'string #'code-char '(#xd83d #xde00))
                         (make-array 2 :adjustable t :initial-element 1)
                         (make-array 2 :fill-pointer 1 :initial-element 1)
                         (make-array 2 :element-type '(unsigned-byte 8) :initial-element 1)
                         (make-hash-table) #'car (make-string-output-stream)
                         (vector nil) (vector 1 (vector 2 '(3))) (vector 1.5f0)
                         (vector (vector (vector "x" (map 'string #'code-char '(0)))))
                         (vector sb-ext:double-float-positive-infinity)))
      (is eq :not-a-transport-value (writer-reason value)))))

(define-test the-empty-list-is-never-written-as-null-false-or-an-empty-array
  (is eq :not-a-transport-value (writer-reason '()))
  (is eq :not-a-transport-value (writer-reason nil))
  (is eq :not-a-transport-value (writer-reason (vector '()))))

(define-test a-name-that-is-not-text-the-wire-allows-cannot-reach-the-writer
  ;; JSON-OBJECT refuses such a name, so the writer's own check of names is a
  ;; second line that no object can reach.
  (fail (json-object (map 'string #'code-char '(97 0)) 1) 'type-error)
  (fail (json-object (map 'string #'code-char '(#xd800)) 1) 'type-error)
  (is eq :written (writer-reason (json-object (map 'string #'code-char '(#x1f600 #xe9)) 1))))

(define-test a-refusal-is-a-json-unwritable-and-nothing-else
  (dolist (value (list nil 'sym 1.5f0 (vector nil) (writer-deep 65 :array)))
    (let ((condition (handler-case (progn (write-json value) nil)
                       (error (condition) condition))))
      (is eq 'json-unwritable (type-of condition))
      (true (member (json-unwritable-reason condition) '(:not-a-transport-value :too-deep))))))

(define-test no-refusal-quotes-the-value
  (let ((marker "SECRET-MARKER-xyzzy"))
    (dolist (value (list (format nil "~A~C" marker (code-char 0))
                         (vector 1 (format nil "~A~C" marker (code-char #xd800)))
                         (vector (json-object "k" (json-array)) (format nil "~A~C" marker (code-char 0)))
                         (list marker)
                         (intern marker :keyword)
                         (vector (vector (format nil "~A~C" marker (code-char 0))))))
      (let ((condition (handler-case (progn (write-json value) nil)
                         (json-unwritable (condition) condition))))
        (is eq 'json-unwritable (type-of condition))
        (dolist (text (list (princ-to-string condition) (prin1-to-string condition)
                            (with-output-to-string (stream) (describe condition stream))))
          (false (search "SECRET" text))
          (false (search "xyzzy" text)))))
    (let ((deep (writer-deep 66 :array)))
      (is string= "The value cannot be written as JSON (too-deep)."
          (handler-case (progn (write-json deep) "")
            (json-unwritable (condition) (princ-to-string condition)))))
    (is string= "The value cannot be written as JSON (not-a-transport-value)."
        (handler-case (progn (write-json nil) "")
          (json-unwritable (condition) (princ-to-string condition))))))

;;; Depth

(define-test sixty-four-levels-are-written-and-sixty-five-refused
  (dolist (kind '(:array :mixed))
    (is eq :written (writer-reason (writer-deep 64 kind)))
    (is eq :too-deep (writer-reason (writer-deep 65 kind)))
    (is eq :written (writer-reason (writer-deep 63 kind)))
    (is eq :too-deep (writer-reason (writer-deep 66 kind))))
  (is eq :written (writer-reason (writer-deep 64 :object)))
  (is eq :written (writer-reason (writer-deep 63 :object)))
  (is eq :too-deep (writer-reason (writer-deep 65 :object))))

(define-test everything-written-at-the-limit-is-read-back
  (dolist (kind '(:array :object :mixed))
    (let ((value (writer-deep 64 kind)))
      (true (writer-same? value (writer-round-trip value))))))

(define-test a-scalar-is-depth-zero-and-an-empty-container-depth-one
  (is eq :written (writer-reason 1))
  (is eq :written (writer-reason (vector)))
  (is eq :written (writer-reason (json-object)))
  (is string= "[[]]" (write-json (writer-deep 2 :array))))

(define-test a-very-deep-or-self-containing-value-is-too-deep-without-exhausting-the-stack
  (is eq :too-deep (writer-bounded-reason 5 (do ((level 0 (1+ level))
                                                 (value (vector) (vector value)))
                                                ((>= level 200000) value))))
  (let ((self (make-array 1)))
    (setf (aref self 0) self)
    (is eq :too-deep (writer-bounded-reason 5 self)))
  (is eq :too-deep (writer-bounded-reason 5 (writer-deep 100000 :mixed))))

(define-test a-cycle-through-an-object-is-too-deep-and-ends
  (let* ((inside (vector 1))
         (object (json-object "k" inside)))
    (setf (svref inside 0) object)
    (is eq :too-deep (writer-bounded-reason 5 object))
    (is eq :too-deep (writer-bounded-reason 5 inside))
    (false (json-value? object))
    (false (json-value? inside))))

(define-test a-cycle-that-also-holds-a-bad-value-is-not-a-transport-value
  (let ((self (vector 1 nil)))
    (setf (svref self 0) self)
    (is eq :not-a-transport-value (writer-bounded-reason 5 self))))

(define-test a-shared-value-is-refused-quickly-when-it-is-too-deep-or-when-a-sibling-is
  ;; 2 ** 63 paths: walking them one by one would not end.
  (is eq :too-deep (writer-bounded-reason 2 (values-shared-levels 70)))
  (is eq :too-deep (writer-bounded-reason 2 (vector (values-shared-levels 62) (writer-deep 65 :array))))
  (is eq :not-a-transport-value (writer-bounded-reason 2 (vector (values-shared-levels 62) nil))))

(define-test a-fault-other-than-depth-gives-not-a-transport-value-even-when-the-value-is-too-deep
  (is eq :not-a-transport-value (writer-bounded-reason 2 (vector (writer-deep 70 :array) nil)))
  (is eq :not-a-transport-value (writer-bounded-reason 2 (vector nil (writer-deep 70 :array))))
  (is eq :too-deep (writer-bounded-reason 2 (vector (writer-deep 70 :array) 1 "x")))
  (is eq :not-a-transport-value
      (writer-bounded-reason 2 (vector (writer-deep 70 :array) (vector 1.5d0 (map 'string #'code-char '(0)))))))

(define-test deep-siblings-do-not-add-up-in-the-writer
  (is eq :written (writer-reason (make-array 200 :initial-element (writer-deep 63 :array))))
  (is eq :too-deep (writer-reason (vector (writer-deep 64 :array) (writer-deep 1 :array)))))

;;; Round trip

(define-test random-transport-values-read-back-as-themselves
  (let ((tally (make-hash-table :test 'equal)))
    (true (check-property
           "write then parse gives the same value"
           (gen-integer 0 (expt 2 48))
           (lambda (seed)
             (let* ((source (konbini.lib.test-support:make-random-source seed))
                    (kinds (make-hash-table :test 'equal))
                    (value (values-random-value source 5 kinds)))
               (maphash (lambda (kind count) (incf (gethash kind tally 0) count)) kinds)
               (writer-same? value (writer-round-trip value))))
           :cases 600))
    (dolist (kind '(:object :array :empty-object :empty-array :true :false :null :zero :integer
                    :bignum :integer-edge :double :ascii-string :non-ascii-string :empty-string))
      (true (plusp (gethash kind tally 0))))))

(define-test every-double-whose-bits-are-random-reads-back-as-itself
  (let ((tried 0) (negative 0) (denormal 0) (large 0))
    (true (check-property
           "write then parse gives the same double"
           (gen-tuple (gen-integer 0 (1- (expt 2 32))) (gen-integer 0 (1- (expt 2 32))))
           (lambda (halves)
             (destructuring-bind (high low) halves
               (if (= #x7ff (ldb (byte 11 20) high))
                   t
                   (let ((double (sb-kernel:make-double-float
                                  (if (logbitp 31 high) (- high (expt 2 32)) high) low)))
                     (incf tried)
                     (when (minusp (float-sign double)) (incf negative))
                     (when (zerop (ldb (byte 11 20) high)) (incf denormal))
                     (when (> (ldb (byte 11 20) high) 1500) (incf large))
                     (eql double (writer-round-trip double))))))
           :cases 3000))
    (true (> tried 2900))
    (true (> negative 1000))
    (true (> large 100))
    (true (> denormal 0))))

(define-test every-integer-reads-back-as-itself
  (true (check-property
         "integers round trip"
         (gen-tuple (gen-integer 0 98) (gen-integer -1 1) (gen-integer 0 (expt 10 6)))
         (lambda (parts)
           (destructuring-bind (power sign extra) parts
             (let ((integer (* (if (zerop sign) 1 sign) (+ extra (expt 10 power)))))
               (and (eql integer (writer-round-trip integer))
                    (string= (write-json integer) (format nil "~D" integer)))))))))

(define-test random-text-reads-back-as-itself
  (true (check-property
         "strings round trip"
         (gen-text 40)
         (lambda (text)
           (string= text (writer-round-trip text))))))

(define-test a-name-and-its-order-survive-a-round-trip
  (let* ((object (json-object "zulu" 1 "alpha" 2 "Mike" 3 "" 4 (string (code-char #xe9)) 5))
         (back (writer-round-trip object)))
    (is equal '("zulu" "alpha" "Mike" "" "é") (mapcar #'car (json-object-members back)))
    (true (writer-same? object back))))

(define-test no-condition-but-json-unwritable-leaves-the-writer-for-odd-values
  (let ((outcomes (make-hash-table :test 'equal)))
    (true (check-property
           "random values are written or refused with json-unwritable"
           (gen-integer 0 (expt 2 48))
           (lambda (seed)
             (let* ((source (konbini.lib.test-support:make-random-source seed))
                    (value (values-random-value source 3 (make-hash-table :test 'equal)))
                    (odd (konbini.lib.test-support:draw-choice
                          source (list nil t 'sym 1.5f0 1/2 '(1) (writer-nan)
                                       (map 'string #'code-char '(0)) :other)))
                    (candidate (case (konbini.lib.test-support:draw-below source 3)
                                 (0 value)
                                 (1 (vector value odd))
                                 (t (vector odd)))))
               (let ((outcome (writer-reason candidate)))
                 (incf (gethash outcome outcomes 0))
                 (member outcome '(:written :not-a-transport-value)))))
           :cases 300))
    (true (plusp (gethash :written outcomes 0)))
    (true (plusp (gethash :not-a-transport-value outcomes 0)))))

;;; JSON-VALUE? agrees with the writer

(define-test json-value?-walks-into-objects-and-sees-a-later-change-to-an-array
  (let* ((inner (vector 1 2))
         (object (json-object "k" (vector (json-object "j" inner)))))
    (true (json-value? object))
    (is eq :written (writer-reason object))
    (setf (svref inner 0) nil)
    (false (json-value? object))
    (is eq :not-a-transport-value (writer-reason object))
    (setf (svref inner 0) (map 'string #'code-char '(97 #xd800)))
    (false (json-value? object))
    (is eq :not-a-transport-value (writer-reason object))
    (setf (svref inner 0) :null)
    (true (json-value? object))))

(define-test json-value?-counts-depth-as-the-parser-does
  (dolist (kind '(:array :mixed))
    (true (json-value? (writer-deep 1 kind)))
    (true (json-value? (writer-deep 64 kind)))
    (false (json-value? (writer-deep 65 kind)))
    (false (json-value? (writer-deep 66 kind))))
  (true (json-value? (writer-deep 64 :object)))
  (false (json-value? (writer-deep 65 :object)))
  (true (json-value? (vector (writer-deep 63 :array))))
  (false (json-value? (vector (writer-deep 64 :array))))
  (true (json-value? (json-object "k" (writer-deep 63 :array))))
  (false (json-value? (json-object "k" (writer-deep 64 :array)))
         "A value that a JSON-OBJECT holds is checked as a root, so an object can be one level too deep.")
  (true (json-value? (values-shared-levels 64))))

(define-test json-value?-sees-a-self-containing-vector
  (let ((self (make-array 2 :initial-element 1)))
    (setf (svref self 1) self)
    (false (json-value? self))
    (false (json-value? (vector self)))))

(defparameter *writer-odd-values*
  (list nil t 'sym 1.5f0 1/2 :other (sb-kernel:make-double-float #x7ff80000 1)
        (map 'string #'code-char '(97 0)) (map 'string #'code-char '(#xd800)))
  "Values that are no transport value.")

(defun writer-first-vector (value)
  "A vector of at least one element inside VALUE, or NIL."
  (cond ((and (simple-vector-p value) (plusp (length value))) value)
        ((simple-vector-p value) nil)
        ((json-object? value)
         (some (lambda (member) (writer-first-vector (cdr member))) (json-object-members value)))
        (t nil)))

(defun writer-wrapped (value count)
  "VALUE inside COUNT vectors."
  (do ((level 0 (1+ level))
       (wrapped value (vector wrapped)))
      ((>= level count) wrapped)))

(defun writer-candidate (source)
  "A value drawn from SOURCE, some of them damaged: a bad element, a depth
near the limit, both. It is fresh, so it may be changed."
  (flet ((draw (limit) (konbini.lib.test-support:draw-below source limit)))
    (let ((value (values-random-value source 4 (make-hash-table :test 'equal)))
          (odd (konbini.lib.test-support:draw-choice source *writer-odd-values*)))
      (ecase (draw 5)
        (0 value)
        (1 (vector value odd))
        (2 (writer-wrapped value (+ 55 (draw 15))))
        (3 (let ((inner (writer-first-vector value)))
             (cond (inner (setf (svref inner 0) odd) value)
                   (t (vector value odd)))))
        (4 (writer-wrapped (vector odd) (+ 55 (draw 15))))))))

(define-test json-value?-is-true-exactly-when-the-writer-writes
  (let ((outcomes (make-hash-table :test 'equal)))
    (true (check-property
           "json-value? agrees with write-json"
           (gen-integer 0 (expt 2 48))
           (lambda (seed)
             (let* ((candidate (writer-candidate (konbini.lib.test-support:make-random-source seed)))
                    (valid? (json-value? candidate))
                    (reason (writer-reason candidate)))
               (incf (gethash (list valid? reason) outcomes 0))
               (eq valid? (eq reason :written))))
           :cases 600))
    (true (plusp (gethash '(t :written) outcomes 0)))
    (true (plusp (gethash '(nil :too-deep) outcomes 0)))
    (true (plusp (gethash '(nil :not-a-transport-value) outcomes 0)))))


;;; Printer settings do not change the text

(defparameter *writer-printer-settings*
  (list (lambda (thunk) (let ((*print-base* 16)) (funcall thunk)))
        (lambda (thunk) (let ((*print-radix* t)) (funcall thunk)))
        (lambda (thunk) (let ((*print-readably* t)) (funcall thunk)))
        (lambda (thunk) (let ((*print-readably* nil)) (funcall thunk)))
        (lambda (thunk) (let ((*read-default-float-format* 'double-float)) (funcall thunk)))
        (lambda (thunk) (let ((*read-default-float-format* 'single-float)) (funcall thunk)))
        (lambda (thunk) (let ((*print-pretty* t)) (funcall thunk)))
        (lambda (thunk) (let ((*print-escape* nil)) (funcall thunk)))
        (lambda (thunk) (let ((*print-base* 2) (*print-radix* t) (*print-pretty* t) (*print-escape* nil)
                              (*read-default-float-format* 'double-float))
                          (funcall thunk))))
  "Each takes a thunk and calls it with some printer variables changed.")

(define-test the-text-does-not-depend-on-the-printer-settings
  (let ((values (list 0 -5 42 255 12345678901234567890123 (- (expt 2 70))
                      0d0 -0d0 1.5d0 0.1d0 1d21 1d-7 1d100 123456789.123456789d0 5d-324
                      most-positive-double-float most-negative-double-float
                      "" "abc" "a\"b\\c" (map 'string #'code-char '(1 31 8 9 10 12 13 127 #xe9 #x1f600))
                      :true :false :null
                      (json-object "a" 255 "b" (json-array 1.5d0 "x" :null))))
        (checked 0))
    (dolist (value values)
      (let ((plain (write-json value)))
        (dolist (setting *writer-printer-settings*)
          (incf checked)
          (is string= plain (funcall setting (lambda () (write-json value)))))))
    (is = (* (length values) (length *writer-printer-settings*)) checked)
    (is string= "255" (let ((*print-base* 16) (*print-radix* t)) (write-json 255)))
    (is string= "1.5" (let ((*read-default-float-format* 'single-float)) (write-json 1.5d0)))))

(define-test a-json-unwritable-made-without-a-reason-still-reports
  (is string= "The value cannot be written as JSON (unspecified)."
      (princ-to-string (make-condition 'json-unwritable)))
  (is eq :unspecified (json-unwritable-reason (make-condition 'json-unwritable))))
