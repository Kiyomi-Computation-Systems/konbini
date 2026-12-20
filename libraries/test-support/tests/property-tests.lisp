(in-package #:konbini.lib.test-support.tests)

;;; Tests of the property-test harness in src/property.lisp, ported with it
;;; from the sibling project techo.tui. Everything here draws from fixed
;;; seeds, so every run is the same run.

(defun draws (seed count n)
  "The list of COUNT draws below N from a source made from SEED."
  (let ((source (make-random-source seed)))
    (map 'list (lambda (ignored) (declare (ignore ignored)) (draw-below source n))
         (make-list count))))

(define-test random-same-seed-same-draws
  (is equal (draws 42 200 1000) (draws 42 200 1000)))

(define-test random-different-seeds-differ
  (false (equal (draws 1 50 1000000) (draws 2 50 1000000))))

(define-test random-splitmix64-reference-values
  (let ((source (make-random-source 0)))
    (is = #xE220A8397B1DCDAF (random-source-next! source))
    (is = #x6E789E6AA1B965F4 (random-source-next! source))
    (is = #x06C45D188009454F (random-source-next! source))))

(define-test random-draw-below-range-and-coverage
  (let ((source (make-random-source 7)))
    (let ((values (map 'list (lambda (ignored) (declare (ignore ignored))
                       (draw-below source 6))
                       (make-list 10000))))
      (true (every (lambda (v) (<= 0 v 5)) values))
      (is = 6 (length (remove-duplicates values))))))

(define-test random-draw-below-rejects-the-partial-run
  ;; For N = 3 * 2^62, the outputs from N up to 2^64 are a partial run: taken
  ;; modulo N they would all land below 2^62, and a third of the range would
  ;; be drawn half the time. With them rejected it is drawn a third of the
  ;; time.
  (let* ((source (make-random-source 17))
         (n (* 3 (expt 2 62)))
         (low (count-if (lambda (value) (< value (expt 2 62)))
                        (map 'list (lambda (ignored) (declare (ignore ignored))
                                     (draw-below source n))
                             (make-list 3000)))))
    (true (< 900 low 1100))))

(define-test random-draw-between-includes-both-ends
  (let* ((source (make-random-source 9))
         (values (map 'list (lambda (ignored) (declare (ignore ignored))
                       (draw-between source -2 2))
                      (make-list 2000))))
    (true (every (lambda (v) (<= -2 v 2)) values))
    (is equal '(-2 -1 0 1 2) (sort (remove-duplicates values) #'<))))

(define-test random-draw-choice-weighted-boolean
  (let* ((source (make-random-source 3))
         (picks (map 'list (lambda (ignored) (declare (ignore ignored))
                      (draw-weighted source '((1 . :rare) (99 . :common) (5 . :some))))
                     (make-list 2000)))
         (booleans (map 'list (lambda (ignored) (declare (ignore ignored))
                         (draw-boolean source))
                        (make-list 200))))
    (true (subsetp (remove-duplicates picks) '(:rare :common :some)))
    (true (> (count :common picks) (count :some picks)))
    (true (member t booleans))
    (true (member nil booleans))
    (is eql #\b (draw-choice source "b"))
    (true (find (draw-choice source '(1 2 3)) '(1 2 3)))))

(define-test gen-tuple-refuses-what-is-not-a-generator
  (fail (gen-tuple (gen-integer 0 1) 5) 'type-error))

(define-test generators-integer-list-tuple-choice
  (let ((source (make-random-source 11)))
    (true (<= 3 (funcall (gen-integer 3 9) source) 9))
    (true (member (funcall (gen-choice '(a b c)) source) '(a b c)))
    (true (<= (length (funcall (gen-list (gen-integer 0 1) 4) source)) 4))
    (is equal '(5 #\z)
        (property-input (gen-tuple (gen-integer 5 5) (gen-choice "z")) 11 1))))

(define-test generator-text
  (let* ((source (make-random-source 5))
         (texts (map 'list (lambda (ignored) (declare (ignore ignored))
                      (funcall (gen-text 30) source))
                     (make-list 2000)))
         (chars (mappend (lambda (text) (coerce text 'list)) texts)))
    (true (every (lambda (text) (<= (length text) 30)) texts))
    (true (notany (lambda (c) (= 0 (char-code c))) chars))
    (true (some (lambda (c) (> (char-code c) 127)) chars))
    (true (some (lambda (c) (> (char-code c) #xFFFF)) chars))
    (true (some (lambda (c) (char= c #\Newline)) chars))
    (true (some (lambda (c) (= (char-code c) #x301)) chars))))

(defun uuid-shape? (string)
  "True when STRING has the lower-case 8-4-4-4-12 hex shape, version 7."
  (and (= 36 (length string))
       (every (lambda (c index)
                (if (member index '(8 13 18 23))
                    (char= c #\-)
                    (digit-char-p c 16)))
              string (iota 36))
       (char= #\7 (char string 14))
       (find (char string 19) "89ab")
       (string= string (string-downcase string))))

(define-test generator-uuid
  (let ((source (make-random-source 13)))
    (map nil (lambda (ignored)
               (declare (ignore ignored))
               (true (uuid-shape? (funcall (gen-uuid) source))))
         (make-list 200))))

(define-test shrink-list-two-needles
  (let* ((items (append (make-list 60 :initial-element 1) '(7)
                        (make-list 80 :initial-element 2) '(13)
                        (make-list 58 :initial-element 3)))
         (fails? (lambda (list) (and (member 7 list) (member 13 (member 7 list)) t))))
    (is = 200 (length items))
    (is equal '(7 13) (shrink-list items fails?))))

(define-test shrink-list-respects-budget
  ;; Nothing can be removed, so every run of every size is tried: far more
  ;; than ten calls unless the budget stops it.
  (flet ((calls-within (budget)
           (let ((calls 0))
             (shrink-list (make-list 100 :initial-element 1)
                          (lambda (list) (declare (ignore list)) (incf calls) nil)
                          budget)
             calls)))
    (is = 10 (calls-within 10))
    (true (< 100 (calls-within 2000)))))

(define-test shrink-text-single-character
  (is string= "x"
      (shrink-text (concatenate 'string (make-string 100 :initial-element #\a) "x"
                                (make-string 100 :initial-element #\b))
                   (lambda (s) (and (find #\x s) t)))))

(define-test shrink-integer-boundary
  (let ((fails? (lambda (n) (>= n 10))))
    (is = 10 (shrink-value 100000 fails?))
    (is = 10 (shrink-value 10 fails?))
    (is = 0 (shrink-value 77 (lambda (n) (declare (ignore n)) t)))
    (is = -10 (shrink-value -5000 (lambda (n) (<= n -10))))))

(define-test shrink-value-dispatch
  (is equal '(1) (shrink-value '(5 1 5) (lambda (l) (member 1 l))))
  (is string= "q" (shrink-value "aqa" (lambda (s) (find #\q s))))
  (is eq :thing (shrink-value :thing (lambda (v) (declare (ignore v)) t))))

(define-test seed-parsing
  (is eql 12 (parse-seed "12"))
  (false (parse-seed "1x"))
  (false (parse-seed ""))
  (false (parse-seed "-3"))
  (false (parse-seed nil)))

(defun environment-with-seed (value)
  "An environment lookup in which KONBINI_PROPERTY_SEED is VALUE and every
other name is unset."
  (lambda (name)
    (and (string= name "KONBINI_PROPERTY_SEED") value)))

(define-test default-seed-reads-konbini-property-seed
  (is eql 1 (default-seed (environment-with-seed nil)))
  (is eql 99 (default-seed (environment-with-seed "99")))
  (is eql 1 (default-seed (environment-with-seed "not a number")))
  ;; No other variable is consulted.
  (is eql 1 (default-seed (lambda (name)
                            (and (string/= name "KONBINI_PROPERTY_SEED") "7")))))

(define-test check-property-default-seed-is-fixed
  ;; With no :SEED, two runs draw the same inputs: the seed does not come
  ;; from the clock or from RANDOM.
  (flet ((inputs ()
           (let ((seen '()))
             (check-property "collect" (gen-integer 0 1000000)
                             (lambda (n) (push n seen) t) :cases 10)
             seen)))
    (is equal (inputs) (inputs))
    ;; And it is the documented default, not merely the same twice.
    (is equal (inputs)
        (let ((seen '()))
          (check-property "collect" (gen-integer 0 1000000)
                          (lambda (n) (push n seen) t)
                          :cases 10 :seed (default-seed #'uiop:getenv))
          seen))))

(define-test check-property-passes
  (multiple-value-bind (ok failure)
      (check-property "lists are short" (gen-list (gen-integer 0 9) 4)
                      (lambda (l) (< (length l) 5)))
    (true ok)
    (false failure)))

(define-test check-property-failure-replays-and-shrinks
  (let* ((generator (gen-list (gen-integer 0 9) 20))
         (output (make-string-output-stream)))
    (multiple-value-bind (ok failure)
        (let ((*error-output* output))
          (check-property "short lists" generator
                          (lambda (l) (< (length l) 5))
                          :seed 2024))
      (false ok)
      (true (typep failure 'property-failure))
      (is string= "short lists" (property-failure-name failure))
      (is = 2024 (property-failure-seed failure))
      (is equal (property-failure-input failure)
          (property-input generator 2024 (property-failure-case-number failure)))
      (is = 5 (length (property-failure-shrunk failure)))
      (false (property-failure-detail failure))
      (let ((report (get-output-stream-string output)))
        (true (search "2024" report))
        (true (search "short lists" report))
        (true (search (format nil "~S" (property-failure-shrunk failure)) report))))))

(define-test check-property-error-is-failure
  (let ((output (make-string-output-stream)))
    (multiple-value-bind (ok failure)
        (let ((*error-output* output))
          (check-property "boom" (gen-integer 0 3)
                          (lambda (n) (declare (ignore n))
                            (error "kaboom ~D" 7))
                          :cases 5 :seed 77))
      (false ok)
      (true (search "kaboom 7" (property-failure-detail failure)))
      (is = 1 (property-failure-case-number failure))
      (true (search "77" (get-output-stream-string output))))))

(define-test check-property-same-seed-same-inputs
  (let ((seen-a '()) (seen-b '()))
    (check-property "a" (gen-text 8) (lambda (s) (push s seen-a) t) :cases 20 :seed 5)
    (check-property "b" (gen-text 8) (lambda (s) (push s seen-b) t) :cases 20 :seed 5)
    (is equal seen-a seen-b)))

;;; Tuples, failure kinds, case counts, replay, 1-minimality, text coverage

(define-test shrink-tuple-keeps-shape-and-minimises-each-element
  (let ((output (make-string-output-stream)))
    (multiple-value-bind (ok failure)
        (let ((*error-output* output))
          (check-property "integer under 50" (gen-tuple (gen-text 10) (gen-integer 0 100))
                          (lambda (case)
                            (destructuring-bind (text n) case
                              (declare (ignore text))
                              (< n 50)))
                          :cases 200 :seed 3))
      (false ok)
      (is equal '("" 50) (property-failure-shrunk failure)))))

(define-test shrink-only-accepts-the-same-kind-of-failure
  (let ((output (make-string-output-stream)))
    (multiple-value-bind (ok failure)
        (let ((*error-output* output))
          (check-property "type-error on empty, NIL when long"
                          (gen-list (gen-integer 0 9) 20)
                          (lambda (list)
                            (cond ((endp list) (error 'type-error :datum list :expected-type 'cons))
                                  ((> (length list) 4) nil)
                                  (t t)))
                          :cases 200 :seed 8))
      (false ok)
      (is = 5 (length (property-failure-shrunk failure))))))

(define-test check-property-cases-must-be-positive
  (fail (check-property "zero" (gen-integer 0 1) (lambda (n) (declare (ignore n)) t) :cases 0)
      'type-error)
  (fail (check-property "negative" (gen-integer 0 1) (lambda (n) (declare (ignore n)) t) :cases -3)
      'type-error))

(define-test check-property-calls-predicate-exactly-cases-times
  (map nil (lambda (cases)
             (let ((calls 0))
               (true (check-property "count" (gen-integer 0 9)
                                     (lambda (n) (declare (ignore n)) (incf calls) t)
                                     :cases cases :seed 4))
               (is = cases calls)))
       '(1 37)))

(define-test check-property-replays-a-late-failure
  (let* ((generator (gen-integer 0 99))
         (seed 12)
         (values (coerce (call-times 30 generator (make-random-source seed)) 'vector))
         (late (nlet next ((index 5))
                 (if (find (aref values index) values :end index)
                     (next (1+ index))
                     index)))
         (target (aref values late))
         (output (make-string-output-stream)))
    (true (>= late 5))
    (multiple-value-bind (ok failure)
        (let ((*error-output* output))
          (check-property "not target" generator (lambda (n) (/= n target)) :seed seed))
      (false ok)
      (is = (1+ late) (property-failure-case-number failure))
      (is = target (property-failure-input failure))
      (is = target (property-input generator seed (property-failure-case-number failure))))))

(define-test shrink-list-is-one-minimal-after-repeated-passes
  (let ((output (make-string-output-stream)))
    (multiple-value-bind (ok failure)
        (let ((*error-output* output))
          (check-property "three evens" (lambda (source) (declare (ignore source))
                                          (iota 64))
                          (lambda (list) (< (count-if #'evenp list) 3))
                          :cases 1))
      (false ok)
      (is = 3 (length (property-failure-shrunk failure)))
      (true (every #'evenp (property-failure-shrunk failure))))))

(define-test generator-text-control-and-special-characters
  (let* ((source (make-random-source 21))
         (chars (mappend (lambda (ignored) (declare (ignore ignored))
                           (coerce (funcall (gen-text 40) source) 'list))
                         (make-list 5000))))
    (map nil (lambda (code)
               (true (find code chars :key #'char-code) "missing ~X" code))
         '(9 #x1F #x2028 #xFEFF #xFFFD))
    (false (find-if (lambda (c) (<= #xD800 (char-code c) #xDFFF)) chars))
    (false (find 0 chars :key #'char-code))))

(define-test shrink-list-needs-a-second-single-item-pass
  ;; A non-monotone predicate: removing 1, 2 and 3 in one left-to-right
  ;; pass of single items is blocked until 3 has gone and then 2, so the
  ;; empty list is reached only by repeating the single-item pass.
  (let ((failing '(() (0) (0 1) (0 1 2 3))))
    (is equal '() (shrink-list '(0 1 2 3)
                               (lambda (list) (and (member list failing :test #'equal) t))))))
