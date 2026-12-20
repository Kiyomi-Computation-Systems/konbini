(in-package #:konbini.lib.test-support)

;;;; The property-test harness: a splitmix64 random source, generators
;;;; (plain functions of the source), a delta-debugging shrinker and
;;;; CHECK-PROPERTY. Ported from tests/property.lisp in the sibling project
;;;; techo.tui.

;;; The random source

(defconstant +mask-64+ #xFFFFFFFFFFFFFFFF
  "2^64 - 1: LOGAND with it reduces an integer modulo 2^64.")

(defstruct (random-source (:constructor %make-random-source (state))
                          (:copier nil))
  "A splitmix64 stream. Its one slot, STATE, is mutable, which is the point
of the type: each draw advances it. A source is used by one thread at a
time."
  (state 0 :type (unsigned-byte 64)))

(defun make-random-source (seed)
  "A source seeded with SEED, an integer, taken modulo 2^64."
  (check-type seed integer)
  (%make-random-source (logand seed +mask-64+)))

(defun random-source-next! (source)
  "Advance SOURCE and return its next splitmix64 output, an integer from 0
below 2^64 (Vigna's reference splitmix64.c, with uint64_t arithmetic done
modulo 2^64)."
  (check-type source random-source)
  (let* ((state (logand (+ (random-source-state source) #x9E3779B97F4A7C15) +mask-64+))
         (first-mix (logand (* (logxor state (ash state -30)) #xBF58476D1CE4E5B9)
                            +mask-64+))
         (second-mix (logand (* (logxor first-mix (ash first-mix -27)) #x94D049BB133111EB)
                             +mask-64+)))
    (setf (random-source-state source) state)
    (logxor second-mix (ash second-mix -31))))

(defun draw-below (source n)
  "An integer in [0, N) from SOURCE, uniform: an output from the last,
partial run of N values below 2^64 is rejected and drawn again."
  (check-type source random-source)
  (check-type n (integer 1 18446744073709551616))
  (let ((limit (- (ash 1 64) (mod (ash 1 64) n))))
    (nlet next ()
      (let ((output (random-source-next! source)))
        (if (< output limit)
            (mod output n)
            (next))))))

(defun draw-between (source low high)
  "An integer in [LOW, HIGH], both ends included, from SOURCE."
  (check-type low integer)
  (check-type high integer)
  (+ low (draw-below source (1+ (- high low)))))

(defun draw-choice (source sequence)
  "One element of SEQUENCE, a non-empty sequence, chosen uniformly. Pass a
vector when drawing many times: a list is walked on every draw."
  (check-type sequence sequence)
  (elt sequence (draw-below source (length sequence))))

(defun draw-weighted (source choices)
  "The value of one of CHOICES, a non-empty list of (WEIGHT . VALUE) with
positive integer weights, chosen in proportion to its weight."
  (check-type choices cons)
  (let ((pick (draw-below source (reduce #'+ choices :key #'car))))
    (nlet next ((remaining choices) (before 0))
      (ematch remaining
        ((list* (cons weight value) more)
         (if (or (endp more) (< pick (+ before weight)))
             value
             (next more (+ before weight))))))))

(defun draw-boolean (source)
  "T or NIL, equally likely."
  (= 1 (draw-below source 2)))

;;; Generators: functions of one argument, the source.

(defun gen-integer (low high)
  "A generator of integers in [LOW, HIGH]."
  (check-type low integer)
  (check-type high integer)
  (lambda (source) (draw-between source low high)))

(defun gen-choice (sequence)
  "A generator of one element of SEQUENCE, a non-empty sequence."
  (check-type sequence sequence)
  (let ((choices (coerce sequence 'simple-vector)))
    (lambda (source) (draw-choice source choices))))

(defun call-times (count generator source)
  "The list of COUNT values of GENERATOR drawn from SOURCE, in draw order."
  (check-type count (integer 0))
  (check-type generator function)
  (nlet next ((remaining count) (drawn '()))
    (if (zerop remaining)
        (nreverse drawn)
        (next (1- remaining) (cons (funcall generator source) drawn)))))

(defun gen-list (element-generator max-length)
  "A generator of lists of 0 to MAX-LENGTH elements of ELEMENT-GENERATOR."
  (check-type element-generator function)
  (check-type max-length (integer 0))
  (lambda (source)
    (call-times (draw-between source 0 max-length) element-generator source)))

(defstruct (tuple (:constructor make-tuple (items)) (:copier nil))
  "A fixed-shape product of values, the output of GEN-TUPLE. A distinct type
so the shrinker never mistakes it for a list whose items can be dropped."
  (items '() :read-only t :type list))

(defun gen-tuple (&rest generators)
  "A generator of tuples with one value from each of GENERATORS, in order.
CHECK-PROPERTY hands a predicate the tuple's items as one list."
  (mapc (lambda (generator) (check-type generator function)) generators)
  (lambda (source)
    (make-tuple (mapcar (lambda (generator) (funcall generator source)) generators))))

(defun code-range (low high)
  "The string of the characters with codes LOW through HIGH."
  (map 'string #'code-char (iota (1+ (- high low)) :start low)))

(defparameter *text-alphabets*
  (list (cons 40 "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789")
        (cons 12 (string #\Space))
        (cons 5 (string #\Newline))
        (cons 2 (string #\Return))
        (cons 8 "!\"#$%&'()*+,-./:;<=>?@[\\]^_`{|}~")
        (cons 8 (remove-if (lambda (character) (member (char-code character) '(#xD7 #xF7)))
                           (code-range #xC0 #xFF)))
        (cons 6 (map 'string #'code-char '(#x65E5 #x672C #x8A9E)))
        (cons 2 (string (code-char #x301)))
        (cons 2 (string (code-char #x1F4D3)))
        (cons 2 (string #\Tab))
        (cons 1 (string (code-char #x1F)))
        (cons 1 (string (code-char #x2028)))
        (cons 1 (string (code-char #xFEFF)))
        (cons 1 (string (code-char #xFFFD))))
  "The (WEIGHT . CHARACTERS) alphabets GEN-TEXT mixes, each a string. U+0000
and the surrogates are in none. Never modified.")

(defun gen-text (max-length)
  "A generator of strings of 0 to MAX-LENGTH characters from a weighted mix
of ASCII, whitespace, punctuation, Latin-1, CJK, a combining mark and an
astral emoji, Tab, U+001F, U+2028, U+FEFF and U+FFFD. Never U+0000 or a
surrogate."
  (check-type max-length (integer 0))
  (lambda (source)
    (coerce (call-times (draw-between source 0 max-length)
                        (lambda (source)
                          (draw-choice source (draw-weighted source *text-alphabets*)))
                        source)
            'string)))

(defun gen-uuid ()
  "A generator of lower-case UUID strings, 8-4-4-4-12, version nibble 7 and
variant nibble 8, 9, a or b."
  (lambda (source)
    (flet ((hex (count) (format nil "~(~V,'0x~)" count (draw-below source (expt 16 count)))))
      (format nil "~A-~A-7~A-~(~x~)~A-~A"
              (hex 8) (hex 4) (hex 3) (+ 8 (draw-below source 4)) (hex 3) (hex 12)))))

;;; Shrinking

(defun without-run (items start size)
  "A fresh vector of ITEMS, a vector, without the SIZE items from START, or
as many as there are."
  (concatenate 'simple-vector
               (subseq items 0 start)
               (subseq items (min (length items) (+ start size)))))

(defun shrink-list (items still-fails? &optional (budget 2000))
  "A sublist of ITEMS, a failing input, for which STILL-FAILS?, a function
of a list, is still true. Delta debugging: runs start at half the items and
halve after each pass; a run whose removal still fails is dropped; passes
of single items repeat until one removes nothing. Within BUDGET calls of
STILL-FAILS?, the result is 1-minimal: no single item can be removed."
  (check-type items list)
  (check-type still-fails? function)
  (check-type budget integer)
  (let ((all (coerce items 'simple-vector)))
    (nlet next ((kept all)
                (size (ceiling (length all) 2))
                (start 0)
                (progress? nil)
                (budget budget))
      (cond ((or (<= size 0) (<= budget 0))
             (coerce kept 'list))
            ((>= start (length kept))
             (next kept (if (and progress? (= size 1)) 1 (floor size 2)) 0 nil budget))
            (t
             (let ((candidate (without-run kept start size)))
               (if (funcall still-fails? (coerce candidate 'list))
                   (next candidate size start t (1- budget))
                   (next kept size (+ start size) progress? (1- budget)))))))))

(defun shrink-text (string still-fails?)
  "A subsequence of STRING for which STILL-FAILS?, a function of a string,
is still true, by SHRINK-LIST on its characters."
  (check-type string string)
  (check-type still-fails? function)
  (coerce (shrink-list (coerce string 'list)
                       (lambda (characters) (funcall still-fails? (coerce characters 'string))))
          'string))

(defun shrink-integer (value still-fails?)
  "VALUE, shrunk toward 0: 0 if it fails; otherwise a binary search between
0 and VALUE. For a predicate monotone in magnitude the result fails and the
integer one nearer 0 does not; for any other, the result still fails."
  (check-type value integer)
  (check-type still-fails? function)
  (let ((sign (if (minusp value) -1 1)))
    (if (funcall still-fails? 0)
        0
        (nlet next ((passing 0) (failing (abs value)))
          (if (<= (- failing passing) 1)
              (* sign failing)
              (let ((middle (floor (+ passing failing) 2)))
                (if (funcall still-fails? (* sign middle))
                    (next passing middle)
                    (next middle failing))))))))

(defun %with-item (items index item)
  "A fresh copy of ITEMS, a vector, with ITEM at INDEX."
  (let ((copy (copy-seq items)))
    (setf (svref copy index) item)
    copy))

(defgeneric shrink-value (value still-fails?)
  (:documentation "A smaller VALUE for which STILL-FAILS? is still true;
VALUE itself when it cannot shrink. Other systems may add methods for their
own types.")
  (:method (value still-fails?)
    "Anything else is returned unchanged."
    (declare (ignore still-fails?))
    value)
  (:method ((value tuple) still-fails?)
    "A tuple shrinks element by element, the others held fixed; its number
of items never changes."
    (let ((all (coerce (tuple-items value) 'simple-vector)))
      (nlet next ((index 0) (current all))
        (if (>= index (length current))
            (make-tuple (coerce current 'list))
            (let ((shrunk (shrink-value
                           (svref current index)
                           (lambda (item)
                             (funcall still-fails?
                                      (make-tuple
                                       (coerce (%with-item current index item) 'list)))))))
              (next (1+ index) (%with-item current index shrunk)))))))
  (:method ((value list) still-fails?)
    "A list shrinks by SHRINK-LIST."
    (shrink-list value still-fails?))
  (:method ((value string) still-fails?)
    "A string shrinks by SHRINK-TEXT."
    (shrink-text value still-fails?))
  (:method ((value integer) still-fails?)
    "An integer shrinks by SHRINK-INTEGER."
    (shrink-integer value still-fails?)))

;;; Properties

(defun parse-seed (string)
  "The integer STRING spells, when STRING is a non-empty run of decimal
digits; otherwise NIL."
  (and (stringp string)
       (plusp (length string))
       (every #'digit-char-p string)
       (parse-integer string)))

(defun default-seed (getenv)
  "The seed in KONBINI_PROPERTY_SEED as GETENV, a function of a variable
name, reports it, or 1. The variable is read by test code only and is not an
application configuration key."
  (check-type getenv function)
  (or (parse-seed (funcall getenv "KONBINI_PROPERTY_SEED")) 1))

(defstruct (property-failure (:copier nil))
  "A failed property: its NAME, the SEED, the 1-based CASE-NUMBER, the INPUT
as generated, the SHRUNK input and DETAIL, the report of the condition the
predicate signalled, or NIL when it returned NIL."
  (name nil :read-only t)
  (seed 0 :read-only t :type integer)
  (case-number 0 :read-only t :type integer)
  (input nil :read-only t)
  (shrunk nil :read-only t)
  (detail nil :read-only t :type (or null string)))

(defgeneric case-value (input)
  (:documentation "What a predicate and a failure report see of INPUT.")
  (:method (input) input)
  (:method ((input tuple))
    "A tuple is seen as the list of its items."
    (tuple-items input)))

(defun property-input (generator seed case-number)
  "The input of case CASE-NUMBER (1-based) when GENERATOR runs from SEED, as
the predicate sees it. Replays a failure CHECK-PROPERTY reported."
  (check-type generator function)
  (check-type seed integer)
  (check-type case-number (integer 1))
  (let ((source (make-random-source seed)))
    (nlet next ((remaining case-number) (latest nil))
      (if (zerop remaining)
          (case-value latest)
          (next (1- remaining) (funcall generator source))))))

(defun case-outcome (predicate input)
  "Two values. First, the kind of PREDICATE's failure on INPUT: NIL when it
passes, :RETURNED-NIL when it returns NIL, or the type of the ERROR it
signalled. Second, the printed report of that error, or NIL."
  (handler-case (values (if (funcall predicate (case-value input)) nil :returned-nil) nil)
    (error (condition) (values (type-of condition) (princ-to-string condition)))))

(defun report-failure! (failure)
  "Print a block naming FAILURE's property, seed, case and shrunk input to
*ERROR-OUTPUT*."
  (format *error-output*
          "~&Property ~S failed.~%  seed: ~D  case: ~D~%  shrunk input: ~S~@[~%  error: ~A~]~%"
          (property-failure-name failure) (property-failure-seed failure)
          (property-failure-case-number failure) (property-failure-shrunk failure)
          (property-failure-detail failure)))

(defun check-property (name generator predicate
                       &key (cases 100) (seed (default-seed #'uiop:getenv)))
  "Draw CASES inputs from GENERATOR with a source seeded with SEED and call
PREDICATE on each; a case fails when PREDICATE returns NIL or signals an
ERROR. Return T when all pass. Otherwise return NIL and a PROPERTY-FAILURE,
and print the seed, case number and shrunk input to *ERROR-OUTPUT* so the
run can be replayed.

SEED defaults to 1, or to KONBINI_PROPERTY_SEED when that is set; it is read
when CHECK-PROPERTY is called."
  (check-type generator function)
  (check-type predicate function)
  (check-type seed integer)
  (check-type cases (integer 1))
  (let ((source (make-random-source seed)))
    (nlet next ((case-number 1))
      (if (> case-number cases)
          t
          (let ((input (funcall generator source)))
            (multiple-value-bind (kind detail) (case-outcome predicate input)
              (if (null kind)
                  (next (1+ case-number))
                  (let ((failure (make-property-failure
                                  :name name :seed seed :case-number case-number
                                  :input (case-value input) :detail detail
                                  :shrunk (case-value
                                           (shrink-value
                                            input
                                            (lambda (value)
                                              (equal kind (case-outcome predicate value))))))))
                    (report-failure! failure)
                    (values nil failure)))))))))
