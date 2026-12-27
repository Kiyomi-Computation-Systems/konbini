(in-package #:konbini.lib.openapi)

;;;; The canonical form of a transport value, the JSON Canonicalization
;;;; Scheme of RFC 8785, and its digest (ADR 0008, "Composition and boot
;;;; contract", step 7; Phase 2 plan, decision 21). KONBINI.LIB.JSON's writer
;;;; keeps the order it is given and writes doubles its own way, so it is not
;;;; this form.

(defconstant +%exact-integer-limit+ (expt 2 53)
  "The greatest magnitude of an integer the canonical form writes. RFC 8785
writes every number as the IEEE 754 double it is, and beyond this a double
does not hold each integer, so the integer would be written as another.")

(defun %unwritable (reason)
  (error 'canonical-unwritable :reason reason))

(defun %write-canonical-string! (string stream)
  "Writes STRING to STREAM as ECMAScript's JSON.stringify does (RFC 8785,
section 3.2.2.2): the two-character escapes where they exist, \\u00xx in
lower case for the other controls, and every other character as itself."
  (write-char #\" stream)
  (dotimes (index (length string))
    (let* ((character (char string index))
           (code (char-code character)))
      (cond ((char= character #\") (write-string "\\\"" stream))
            ((char= character #\\) (write-string "\\\\" stream))
            ((< code 32)
             (case code
               (8 (write-string "\\b" stream))
               (9 (write-string "\\t" stream))
               (10 (write-string "\\n" stream))
               (12 (write-string "\\f" stream))
               (13 (write-string "\\r" stream))
               (t (format stream "\\u00~(~2,'0x~)" code))))
            (t (write-char character stream)))))
  (write-char #\" stream))

(defun %exact-parts (double)
  "Three values for DOUBLE, a finite double above zero: the integers M and E
with DOUBLE equal to M times two to E, by the bits of IEEE 754, and true when
the double below is half as far from DOUBLE as the double above."
  (let* ((high (sb-kernel:double-float-high-bits double))
         (low (sb-kernel:double-float-low-bits double))
         (biased (ldb (byte 11 20) high))
         (fraction (logior (ash (ldb (byte 20 0) high) 32) low)))
    (if (zerop biased)
        (values fraction -1074 nil)
        (values (+ fraction (ash 1 52)) (- biased 1075) (and (zerop fraction) (> biased 1))))))

(defun %decimal-exponent (value)
  "The integer N with 10^(N-1) <= VALUE < 10^N, for VALUE, a rational above
zero."
  (nlet next ((n (ceiling (- (integer-length (numerator value))
                             (integer-length (denominator value)))
                          (log 10 2))))
    (cond ((>= value (expt 10 n)) (next (1+ n)))
          ((< value (expt 10 (1- n))) (next (1- n)))
          (t n))))

(defun %decimal-parts (double)
  "Two values, for DOUBLE, a finite double above zero: the digits that
ECMA-262 writes for it, with no trailing zero, and the exponent N such that
DOUBLE is read from 0.DIGITS times ten to N. They are the fewest digits that
read back as DOUBLE; of those, the nearest to it; of two as near, the even
one (RFC 8785, section 3.2.2.3). The arithmetic is exact, on rationals: a
decimal reads back as DOUBLE when it lies between the midpoints to the two
neighbouring doubles, the midpoints included when M is even."
  (multiple-value-bind (m e narrow?) (%exact-parts double)
    (let* ((value (* m (expt 2 e)))
           (above (expt 2 (1- e)))
           (lower (- value (if narrow? (/ above 2) above)))
           (upper (+ value above))
           (n (%decimal-exponent value)))
      (flet ((reads-back? (decimal)
               (if (evenp m)
                   (<= lower decimal upper)
                   (< lower decimal upper))))
        (nlet next ((count 1))
          (let* ((unit (expt 10 (- n count)))
                 (scaled (/ value unit))
                 (found (remove-if-not (lambda (digits) (reads-back? (* digits unit)))
                                       (list (floor scaled) (ceiling scaled)))))
            (if (null found)
                (next (1+ count))
                (let* ((best (reduce (lambda (left right)
                                       (let ((l (abs (- left scaled)))
                                             (r (abs (- right scaled))))
                                         (cond ((< l r) left)
                                               ((< r l) right)
                                               ((evenp left) left)
                                               (t right))))
                                     found))
                       (text (format nil "~D" best)))
                  (values (string-right-trim "0" text)
                          (+ (- n count) (length text)))))))))))

(defun %write-canonical-double! (double stream)
  "Writes DOUBLE as ECMAScript's Number::toString does (RFC 8785, section
3.2.2.3; ECMA-262, section 6.1.6.1.20)."
  (cond ((zerop double) (write-char #\0 stream))
        (t
         (when (minusp double)
           (write-char #\- stream))
         (multiple-value-bind (digits n) (%decimal-parts (abs double))
           (let ((k (length digits)))
             (flet ((zeros (count) (make-string count :initial-element #\0)))
               (cond ((<= k n 21)
                      (write-string digits stream)
                      (write-string (zeros (- n k)) stream))
                     ((< 0 n 22)
                      (write-string digits stream :end n)
                      (write-char #\. stream)
                      (write-string digits stream :start n))
                     ((< -6 n 1)
                      (write-string "0." stream)
                      (write-string (zeros (- n)) stream)
                      (write-string digits stream))
                     (t
                      (write-string digits stream :end 1)
                      (when (> k 1)
                        (write-char #\. stream)
                        (write-string digits stream :start 1))
                      (format stream "e~[-~;+~]~D"
                              (if (plusp (1- n)) 1 0)
                              (abs (1- n)))))))))))

(defun %code-units (name)
  "The UTF-16 code units of NAME, whose order is that of RFC 8785, section
3.2.3. They are computed: SBCL's UTF-16 encoder signals an error for a
noncharacter, which is a member name like any other."
  (let ((units (make-array (* 2 (length name)) :element-type '(unsigned-byte 16)))
        (count 0))
    (flet ((add! (unit)
             (setf (aref units count) unit)
             (incf count)))
      (dotimes (index (length name))
        (let ((code (char-code (char name index))))
          (if (< code #x10000)
              (add! code)
              (let ((offset (- code #x10000)))
                (add! (+ #xD800 (ash offset -10)))
                (add! (+ #xDC00 (ldb (byte 10 0) offset))))))))
    (subseq units 0 count)))

(defun %units< (left right)
  (let ((mismatch (mismatch left right)))
    (and mismatch
         (< mismatch (length right))
         (or (= mismatch (length left))
             (< (aref left mismatch) (aref right mismatch))))))

(defun %sorted-members (object)
  "The members of OBJECT in the order of their names' UTF-16 code units."
  (mapcar #'cdr
          (sort (mapcar (lambda (member) (cons (%code-units (car member)) member))
                        (json-object-members object))
                #'%units< :key #'car)))

(defun %write-canonical! (value stream)
  "Writes VALUE, a transport value, which bounds its depth."
  (cond ((json-object? value)
         (write-char #\{ stream)
         (let ((members (%sorted-members value)))
           (do ((tail members (rest tail)))
               ((endp tail))
             (unless (eq tail members)
               (write-char #\, stream))
             (%write-canonical-string! (car (first tail)) stream)
             (write-char #\: stream)
             (%write-canonical! (cdr (first tail)) stream)))
         (write-char #\} stream))
        ((json-array? value)
         (write-char #\[ stream)
         (dotimes (index (length value))
           (when (plusp index)
             (write-char #\, stream))
           (%write-canonical! (svref value index) stream))
         (write-char #\] stream))
        (t
         (etypecase value
           (string (%write-canonical-string! value stream))
           (integer
            (unless (<= (abs value) +%exact-integer-limit+)
              (%unwritable :number-out-of-range))
            (format stream "~D" value))
           (double-float (%write-canonical-double! value stream))
           (symbol (write-string (ecase value (:true "true") (:false "false") (:null "null"))
                                 stream))))))

(defun canonical-json (value)
  "A fresh string holding the canonical form of VALUE, a konbini.lib.json
value (RFC 8785): no white space, object members ordered by the UTF-16 code
units of their names, numbers as ECMAScript writes them, and strings escaped
as JSON.stringify escapes them. VALUE is not changed.

Signals CANONICAL-UNWRITABLE with reason :NOT-A-TRANSPORT-VALUE when VALUE is
none by JSON-VALUE?, and with reason :NUMBER-OUT-OF-RANGE for an integer
beyond 2^53 in magnitude, which RFC 8785 would write as another number."
  (unless (json-value? value)
    (%unwritable :not-a-transport-value))
  (with-output-to-string (stream)
    (%write-canonical! value stream)))

(defun canonical-digest (value)
  "The digest of VALUE: \"sha256:\" and the 64 lower-case hexadecimal digits
of the SHA-256 of the UTF-8 octets of CANONICAL-JSON of VALUE (Phase 2 plan,
decision 21). Signals what CANONICAL-JSON signals."
  (let ((octets (sb-ext:string-to-octets (canonical-json value) :external-format :utf-8)))
    (concatenate 'string "sha256:"
                 (ironclad:byte-array-to-hex-string
                  (ironclad:digest-sequence :sha256 octets)))))
