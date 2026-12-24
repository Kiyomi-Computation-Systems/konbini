(in-package #:konbini.lib.uuidv7.tests)

(defparameter *largest-milliseconds* (1- (expt 2 48))
  "The largest count of milliseconds a UUIDv7 holds.")

(defun octets (&rest values)
  "A fresh octet vector of VALUES."
  (make-array (length values) :element-type '(unsigned-byte 8) :initial-contents values))

(defun all-octets (value)
  "Ten octets, each VALUE."
  (make-array 10 :element-type '(unsigned-byte 8) :initial-element value))

(defun with-bit-flipped (octets index)
  "A copy of OCTETS with bit INDEX flipped; bit 0 is the high bit of the
first octet."
  (let ((copy (copy-seq octets)))
    (multiple-value-bind (octet bit) (floor index 8)
      (setf (aref copy octet) (logxor (aref copy octet) (ash 1 (- 7 bit)))))
    copy))

(defun differing-positions (a b)
  "The positions at which the strings A and B, of one length, differ."
  (let ((positions '()))
    (dotimes (index (length a) (nreverse positions))
      (when (char/= (char a index) (char b index)) (push index positions)))))

(defparameter *ignored-bits* '(0 1 2 3 16 17)
  "The bits of the ten random octets that MAKE-UUIDV7 does not use.")

;;; MAKE-UUIDV7

(define-test a-zero-clock-and-all-ones-give-the-version-and-variant-bits
  (is string= "00000000-0000-7fff-bfff-ffffffffffff" (make-uuidv7 0 (all-octets 255))))

(define-test a-zero-clock-and-all-zeros-give-only-the-version-and-variant-bits
  (is string= "00000000-0000-7000-8000-000000000000" (make-uuidv7 0 (all-octets 0))))

(define-test the-example-of-the-record-is-made-from-its-parts
  ;; ADR 0003, "Resource identifiers".
  (is string= "01993d50-c5e7-7fd0-8eb1-5cf5ce52e6c7"
      (make-uuidv7 #x01993d50c5e7
                   (octets #x0f #xd0 #x0e #xb1 #x5c #xf5 #xce #x52 #xe6 #xc7))))

(define-test the-largest-clock-fills-the-first-twelve-digits
  (is string= "ffffffff-ffff-7000-8000-000000000000"
      (make-uuidv7 *largest-milliseconds* (all-octets 0)))
  (is string= "00000000-0001-7000-8000-000000000000" (make-uuidv7 1 (all-octets 0)))
  (is string= "00000001-0000-7000-8000-000000000000" (make-uuidv7 #x10000 (all-octets 0))))

(define-test the-result-is-a-fresh-base-string-and-the-octets-are-untouched
  (let* ((given (all-octets 255))
         (first (make-uuidv7 0 given))
         (second (make-uuidv7 0 given)))
    (true (typep first '(simple-base-string 36)))
    (false (eq first second))
    (is equalp (all-octets 255) given)))

(define-test make-uuidv7-refuses-a-clock-or-octets-of-the-wrong-type
  (fail (make-uuidv7 -1 (all-octets 0)) 'type-error)
  (fail (make-uuidv7 (expt 2 48) (all-octets 0)) 'type-error)
  (fail (make-uuidv7 1.5 (all-octets 0)) 'type-error)
  (fail (make-uuidv7 nil (all-octets 0)) 'type-error)
  (fail (make-uuidv7 0 (octets 1 2 3 4 5 6 7 8 9)) 'type-error)
  (fail (make-uuidv7 0 (octets 1 2 3 4 5 6 7 8 9 10 11)) 'type-error)
  (fail (make-uuidv7 0 (list 1 2 3 4 5 6 7 8 9 10)) 'type-error)
  (fail (make-uuidv7 0 (vector 1 2 3 4 5 6 7 8 9 256)) 'type-error)
  (fail (make-uuidv7 0 (vector 256 2 3 4 5 6 7 8 9 10)) 'type-error)
  (fail (make-uuidv7 0 (vector -1 2 3 4 5 6 7 8 9 10)) 'type-error)
  (fail (make-uuidv7 0 "0123456789") 'type-error)
  (fail (make-uuidv7 0 nil) 'type-error)
  ;; A general vector of octets is octets.
  (is string= "00000000-0000-7000-8000-000000000000"
      (make-uuidv7 0 (vector 0 0 0 0 0 0 0 0 0 0))))

(define-test every-used-random-bit-decides-one-digit-and-the-others-none
  ;; ADR 0015, "Randomness and encoding": the random bits of a UUIDv7 come
  ;; from the source the caller read. Each of the 74 used bits changes
  ;; exactly one digit after the clock, each a different bit of a digit, and
  ;; the 6 ignored bits change nothing.
  (dolist (base (list (all-octets 0) (all-octets 255) (all-octets #xa5)))
    (let ((plain (make-uuidv7 #x01993d50c5e7 base))
          (seen (make-hash-table :test 'equal)))
      (dotimes (index 80)
        (let* ((flipped (make-uuidv7 #x01993d50c5e7 (with-bit-flipped base index)))
               (positions (differing-positions plain flipped)))
          (if (member index *ignored-bits*)
              (is equal '() positions)
              (progn
                (is = 1 (length positions))
                (true (> (first positions) 14))
                (setf (gethash (list (first positions)
                                     (logxor (digit-char-p (char plain (first positions)) 16)
                                             (digit-char-p (char flipped (first positions)) 16)))
                               seen)
                      t)))))
      (is = 74 (hash-table-count seen)))))

(define-test a-later-clock-sorts-after-an-earlier-one-whatever-the-random-bits
  (true (check-property
         "uuidv7 strings order by clock"
         (gen-tuple (gen-integer 0 (1- *largest-milliseconds*))
                    (gen-integer 1 1000)
                    (gen-integer 0 255) (gen-integer 0 255))
         (lambda (items)
           (destructuring-bind (milliseconds step early-fill late-fill) items
             (let ((later (min *largest-milliseconds* (+ milliseconds step))))
               (string< (make-uuidv7 milliseconds (all-octets early-fill))
                        (make-uuidv7 later (all-octets late-fill)))))))))

;;; UUIDV7?

(defparameter *not-canonical*
  (list ""
        "01993d50-c5e7-7fd0-8eb1-5cf5ce52e6c"       ; 35 characters
        "01993d50-c5e7-7fd0-8eb1-5cf5ce52e6c70"     ; 37
        " 01993d50-c5e7-7fd0-8eb1-5cf5ce52e6c7"
        "01993d50-c5e7-7fd0-8eb1-5cf5ce52e6c7 "
        "01993D50-C5E7-7FD0-8EB1-5CF5CE52E6C7"      ; uppercase
        "01993d50-c5e7-7fd0-8eb1-5cf5ce52e6C7"      ; one uppercase letter
        "01993d50-c5e7-4fd0-8eb1-5cf5ce52e6c7"      ; version 4
        "01993d50-c5e7-8fd0-8eb1-5cf5ce52e6c7"      ; version 8
        "01993d50-c5e7-7fd0-7eb1-5cf5ce52e6c7"      ; variant 0
        "01993d50-c5e7-7fd0-ceb1-5cf5ce52e6c7"      ; variant 110
        "01993d50-c5e7-7fd0-feb1-5cf5ce52e6c7"
        "01993d50c5e77fd08eb15cf5ce52e6c7"          ; no hyphens
        "01993d50c5e77fd08eb15cf5ce52e6c7----"      ; hyphens moved to the end
        "01993d50-c5e77-fd0-8eb1-5cf5ce52e6c7"      ; a hyphen one place late
        "01993d50-c5e7-7fd0-8eb1-5cf5-e52e6c7"      ; a hyphen where a digit belongs
        "01993d50_c5e7_7fd0_8eb1_5cf5ce52e6c7"
        ;; A digit where each hyphen belongs, one at a time.
        "01993d500c5e7-7fd0-8eb1-5cf5ce52e6c7"
        "01993d50-c5e707fd0-8eb1-5cf5ce52e6c7"
        "01993d50-c5e7-7fd008eb1-5cf5ce52e6c7"
        "01993d50-c5e7-7fd0-8eb105cf5ce52e6c7"
        ;; The canonical text in storage, with a fill pointer one short.
        (make-array 36 :element-type 'character :fill-pointer 35
                       :initial-contents "01993d50-c5e7-7fd0-8eb1-5cf5ce52e6c7")
        "01993d50-c5e7-7fd0-8eb1-5cf5ce52e6g7"      ; g
        "01993d50-c5e7-7fd0-8eb1-5cf5ce52e6:7"      ; the character after 9
        "01993d50-c5e7-7fd0-8eb1-5cf5ce52e6/7"      ; the character before 0
        "01993d50-c5e7-7fd0-8eb1-5cf5ce52e6`7"      ; the character before a
        "{01993d50-c5e7-7fd0-8eb1-5cf5ce52e6c}"
        (format nil "01993d50-c5e7-7fd0-8eb1-5cf5ce52e6c~C" (code-char 0))
        (format nil "01993d50-c5e7-7fd0-8eb1-5cf5ce52e6c~C" (code-char 10))
        ;; Digits outside ASCII: fullwidth one, Arabic-Indic one, and a
        ;; fullwidth seven as the version.
        (format nil "0~C993d50-c5e7-7fd0-8eb1-5cf5ce52e6c7" (code-char #xff11))
        (format nil "0~C993d50-c5e7-7fd0-8eb1-5cf5ce52e6c7" (code-char #x0661))
        (format nil "01993d50-c5e7-~Cfd0-8eb1-5cf5ce52e6c7" (code-char #xff17))
        (format nil "01993d50-c5e7-7fd0-~Ceb1-5cf5ce52e6c7" (code-char #xff18))
        ;; A fullwidth letter a, and the Unicode hyphen.
        (format nil "01993d50-c5e7-7fd0-8eb1-5cf5ce52e6~C7" (code-char #xff41))
        (format nil "01993d50~Cc5e7-7fd0-8eb1-5cf5ce52e6c7" (code-char #x2010)))
  "Strings that are not canonical UUIDv7 strings.")

(define-test uuidv7?-accepts-the-canonical-form
  (true (uuidv7? "01993d50-c5e7-7fd0-8eb1-5cf5ce52e6c7"))
  (true (uuidv7? "00000000-0000-7000-8000-000000000000"))
  (true (uuidv7? "ffffffff-ffff-7fff-bfff-ffffffffffff"))
  (true (uuidv7? "01993d50-c5e7-7fd0-9eb1-5cf5ce52e6c7"))
  (true (uuidv7? "01993d50-c5e7-7fd0-aeb1-5cf5ce52e6c7"))
  (is eq t (uuidv7? "01993d50-c5e7-7fd0-beb1-5cf5ce52e6c7"))
  ;; A string that is not a simple string, with the same characters.
  (true (uuidv7? (make-array 36 :element-type 'character :adjustable t
                                :initial-contents "01993d50-c5e7-7fd0-8eb1-5cf5ce52e6c7")))
  (true (check-property "uuidv7? accepts generated identifiers" (gen-uuid) #'uuidv7?)))

(define-test uuidv7?-refuses-everything-else-and-never-signals
  (dolist (text *not-canonical*)
    (false (uuidv7? text) "~S" text))
  (dolist (object (list nil t 7 :keyword 'symbol #\7 (all-octets 0)
                        '("01993d50-c5e7-7fd0-8eb1-5cf5ce52e6c7")
                        #p"01993d50-c5e7-7fd0-8eb1-5cf5ce52e6c7"))
    (false (uuidv7? object) "~S" object)))

(define-test changing-any-one-character-to-an-uppercase-letter-is-refused
  (let ((text "abcdefab-cdef-7abc-abcd-efabcdefabcd"))
    (true (uuidv7? text))
    (dotimes (index 36)
      (when (alpha-char-p (char text index))
        (let ((changed (copy-seq text)))
          (setf (char changed index) (char-upcase (char text index)))
          (false (uuidv7? changed) "~S" changed))))))

;;; PARSE-UUIDV7

(define-test parse-uuidv7-gives-the-clock-and-the-random-octets
  (multiple-value-bind (milliseconds random) (parse-uuidv7 "01993d50-c5e7-7fd0-8eb1-5cf5ce52e6c7")
    (is = #x01993d50c5e7 milliseconds)
    (is equalp (octets #x0f #xd0 #x0e #xb1 #x5c #xf5 #xce #x52 #xe6 #xc7) random)
    (true (typep random '(simple-array (unsigned-byte 8) (10)))))
  (multiple-value-bind (milliseconds random) (parse-uuidv7 "ffffffff-ffff-7fff-bfff-ffffffffffff")
    (is = *largest-milliseconds* milliseconds)
    (is equalp (octets #x0f #xff #x3f #xff #xff #xff #xff #xff #xff #xff) random))
  ;; Each call gives a vector of its own.
  (let ((first (nth-value 1 (parse-uuidv7 "ffffffff-ffff-7fff-bfff-ffffffffffff")))
        (second (nth-value 1 (parse-uuidv7 "00000000-0000-7000-8000-000000000000"))))
    (false (eq first second))
    (is equalp (octets #x0f #xff #x3f #xff #xff #xff #xff #xff #xff #xff) first))
  ;; A string that is not a simple string is parsed like any other.
  (is = #x01993d50c5e7
      (parse-uuidv7 (make-array 36 :element-type 'character :adjustable t
                                   :initial-contents "01993d50-c5e7-7fd0-8eb1-5cf5ce52e6c7"))))

(define-test the-report-of-a-malformed-string-quotes-at-most-its-first-characters
  ;; The string comes from a request: its report is bounded and holds no
  ;; raw control character.
  (flet ((report (text)
           (handler-case (parse-uuidv7 text)
             (uuidv7-malformed (condition) (princ-to-string condition)))))
    (let ((long (report (make-string 100000 :initial-element #\x))))
      (true (< (length long) 120))
      (true (search (make-string 40 :initial-element #\x) long))
      (false (search (make-string 41 :initial-element #\x) long)))
    (false (find #\Newline (report (format nil "a~%b"))))
    (false (find (code-char 27) (report (format nil "a~Cb" (code-char 27)))))
    (true (search "not a canonical UUIDv7" (report "short")))
    (true (search "short" (report "short")))))

(define-test parse-uuidv7-refuses-what-the-predicate-refuses
  (dolist (text *not-canonical*)
    (handler-case (progn (parse-uuidv7 text) (true nil "~S was parsed" text))
      (uuidv7-malformed (condition)
        (is string= text (uuidv7-malformed-text condition))
        (true (search "not a canonical UUIDv7" (princ-to-string condition))))))
  (fail (parse-uuidv7 nil) 'type-error)
  (fail (parse-uuidv7 7) 'type-error)
  (fail (parse-uuidv7 'symbol) 'type-error))

(define-test making-and-parsing-are-inverse
  (true (check-property
         "parse-uuidv7 undoes make-uuidv7"
         (apply #'gen-tuple (gen-integer 0 *largest-milliseconds*)
                (make-list 10 :initial-element (gen-integer 0 255)))
         (lambda (items)
           (destructuring-bind (milliseconds &rest values) items
             (let* ((given (apply #'octets values))
                    (used (let ((copy (copy-seq given)))
                            (setf (aref copy 0) (logand #x0f (aref copy 0))
                                  (aref copy 2) (logand #x3f (aref copy 2)))
                            copy))
                    (text (make-uuidv7 milliseconds given)))
               (multiple-value-bind (parsed-milliseconds parsed-octets) (parse-uuidv7 text)
                 (and (uuidv7? text)
                      (= milliseconds parsed-milliseconds)
                      (equalp used parsed-octets)
                      (string= text (make-uuidv7 parsed-milliseconds parsed-octets)))))))))
  (true (check-property
         "make-uuidv7 undoes parse-uuidv7"
         (gen-uuid)
         (lambda (text)
           (string= text (multiple-value-call #'make-uuidv7 (parse-uuidv7 text)))))))
