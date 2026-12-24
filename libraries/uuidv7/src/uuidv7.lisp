(in-package #:konbini.lib.uuidv7)

(defconstant +uuidv7-random-octet-count+ 10
  "The number of random octets MAKE-UUIDV7 takes.")

(defun %quotable (text)
  "At most the first 40 characters of TEXT, each that is not a graphic
character replaced by a question mark."
  (substitute-if-not #\? #'graphic-char-p (subseq text 0 (min 40 (length text)))))

(define-condition uuidv7-malformed (error)
  ((text :initarg :text :reader uuidv7-malformed-text
         :documentation "The string that is not a canonical UUIDv7."))
  (:report (lambda (condition stream)
             (format stream "A string that starts ~S is not a canonical UUIDv7 string."
                     (%quotable (uuidv7-malformed-text condition)))))
  (:documentation "A string given to PARSE-UUIDV7 is not a canonical UUIDv7.
The string may come from a request: the report quotes at most its first 40
characters and no control character."))

(defun %random-octets? (object)
  "True when OBJECT is a vector of +UUIDV7-RANDOM-OCTET-COUNT+ octets."
  (and (vectorp object)
       (= +uuidv7-random-octet-count+ (length object))
       (every (lambda (element) (typep element '(unsigned-byte 8))) object)))

(defun %octets-integer (octets start end)
  "The big-endian number in OCTETS from START up to END."
  (reduce (lambda (number octet) (logior (ash number 8) octet))
          octets :start start :end end :initial-value 0))

(defun %hyphen-position? (position)
  "True when POSITION holds a hyphen in the canonical form."
  (or (= position 8) (= position 13) (= position 18) (= position 23)))

(defun %canonical-string (number)
  "The canonical 36 characters of NUMBER, an integer of at most 128 bits, as
a fresh simple base string."
  (let ((text (make-string 36 :element-type 'base-char)))
    ;; DO steps its variables together: SHIFT's step reads the POSITION just
    ;; written, not the next one.
    (do ((position 0 (1+ position))
         (shift 124 (if (%hyphen-position? position) shift (- shift 4))))
        ((= position 36) text)
      (setf (schar text position)
            (if (%hyphen-position? position)
                #\-
                (schar "0123456789abcdef" (ldb (byte 4 shift) number)))))))

(defun make-uuidv7 (unix-milliseconds random-octets)
  "The canonical UUIDv7 string for UNIX-MILLISECONDS and RANDOM-OCTETS, a
fresh (SIMPLE-BASE-STRING 36).

- UNIX-MILLISECONDS is an integer from 0 to 2^48 - 1, the milliseconds since
  the Unix epoch. RANDOM-OCTETS is a vector of +UUIDV7-RANDOM-OCTET-COUNT+
  octets, which the caller read from the operating system's random source.
  Anything else is a TYPE-ERROR.
- Of the 80 bits given, 74 are used. The low 12 bits of the first two
  octets, read as a big-endian number, follow the version; the low 62 bits
  of the other eight follow the variant. The high 4 bits of the first octet
  and the high 2 bits of the third are ignored.
- RANDOM-OCTETS is not changed. Pure."
  (check-type unix-milliseconds (unsigned-byte 48))
  (check-type random-octets (and vector (satisfies %random-octets?)))
  (%canonical-string
   (logior (ash unix-milliseconds 80)
           (ash 7 76)
           (ash (ldb (byte 12 0) (%octets-integer random-octets 0 2)) 64)
           (ash 2 62)
           (ldb (byte 62 0) (%octets-integer random-octets 2 10)))))

(defun %digit-value (character)
  "The value of CHARACTER as a lowercase ASCII hexadecimal digit, or NIL. A
digit of another script is no digit here: DIGIT-CHAR-P would accept it."
  (cond ((char<= #\0 character #\9) (- (char-code character) (char-code #\0)))
        ((char<= #\a character #\f) (+ 10 (- (char-code character) (char-code #\a))))))

(defun %canonical-number (text)
  "The 128-bit number that TEXT, a string, spells in the canonical form, or
NIL when TEXT is not 36 characters of lowercase hexadecimal digits with a
hyphen at each of the four hyphen positions."
  (labels ((next (position number)
             (cond ((= position 36) number)
                   ((%hyphen-position? position)
                    (and (char= #\- (char text position))
                         (next (1+ position) number)))
                   (t (let ((value (%digit-value (char text position))))
                        (and value
                             (next (1+ position) (logior (ash number 4) value))))))))
    (and (= 36 (length text))
         (next 0 0))))

(defun %uuidv7-number (object)
  "The 128-bit number of OBJECT when it is a canonical UUIDv7 string, or NIL."
  (let ((number (and (stringp object) (%canonical-number object))))
    (and number
         (= 7 (ldb (byte 4 76) number))
         (= 2 (ldb (byte 2 62) number))
         number)))

(defun uuidv7? (object)
  "True when OBJECT is a canonical UUIDv7 string: a string of exactly 36
characters, a hyphen at positions 8, 13, 18 and 23, each other character one
of 0 to 9 and a to f, the character at position 14 a 7, and the character at
position 19 one of 8, 9, a and b. An uppercase letter, a digit outside ASCII
and any other object are refused. Never signals. Pure."
  (and (%uuidv7-number object) t))

(defun parse-uuidv7 (text)
  "The parts of TEXT, a canonical UUIDv7 string, as two values: the
milliseconds since the Unix epoch, and a fresh vector of
+UUIDV7-RANDOM-OCTET-COUNT+ octets with the bits MAKE-UUIDV7 ignores at
zero. MAKE-UUIDV7 of the two values gives a string equal to TEXT.

TEXT must be a string, or it is a TYPE-ERROR. A string that UUIDV7? refuses
is UUIDV7-MALFORMED with the string. Pure."
  (check-type text string)
  (let ((number (%uuidv7-number text)))
    (unless number
      (error 'uuidv7-malformed :text text))
    (let ((octets (make-array +uuidv7-random-octet-count+
                              :element-type '(unsigned-byte 8))))
      (setf (aref octets 0) (ldb (byte 4 72) number)
            (aref octets 1) (ldb (byte 8 64) number)
            (aref octets 2) (ldb (byte 6 56) number))
      (dotimes (offset 7)
        (setf (aref octets (+ 3 offset)) (ldb (byte 8 (- 48 (* 8 offset))) number)))
      (values (ldb (byte 48 80) number) octets))))
