(in-package #:konbini.lib.json)

;;;; The writer.

(define-condition json-unwritable (error)
  ((reason :initarg :reason :initform :unspecified :reader json-unwritable-reason
           :documentation "One of :NOT-A-TRANSPORT-VALUE and :TOO-DEEP; :UNSPECIFIED
for a condition made without one."))
  (:documentation "A value given to WRITE-JSON is not a transport value. It
carries the reason and nothing of the value, which may hold a secret.")
  (:report (lambda (condition stream)
             (format stream "The value cannot be written as JSON (~(~A~))."
                     (json-unwritable-reason condition)))))

(defun %unwritable (reason)
  "Signals JSON-UNWRITABLE with REASON."
  (error 'json-unwritable :reason reason))

(defun %write-string-literal! (string stream)
  "Writes the string STRING to STREAM as a JSON string, or refuses it when it
holds a NUL or a surrogate code point."
  (write-char #\" stream)
  (dotimes (index (length string))
    (let* ((character (char string index))
           (code (char-code character)))
      (cond ((or (zerop code) (<= #xD800 code #xDFFF))
             (%unwritable :not-a-transport-value))
            ((char= character #\") (write-string "\\\"" stream))
            ((char= character #\\) (write-string "\\\\" stream))
            ((< code 32)
             (case code
               (8 (write-string "\\b" stream))
               (9 (write-string "\\t" stream))
               (10 (write-string "\\n" stream))
               (12 (write-string "\\f" stream))
               (13 (write-string "\\r" stream))
               (t (format stream "\\u~(~4,'0x~)" code))))
            (t (write-char character stream)))))
  (write-char #\" stream))

(defun %write-double! (double stream)
  "Writes DOUBLE to STREAM as a JSON number, or refuses an infinity or a NaN.
Jzon's writer prints the shortest text that reads back as the same double."
  (when (or (sb-ext:float-nan-p double) (sb-ext:float-infinity-p double))
    (%unwritable :not-a-transport-value))
  (write-string (com.inuoe.jzon:stringify double) stream))

(defun %write-value! (value depth stream)
  "Writes VALUE to STREAM, DEPTH being the number of containers around it.
The recursion is as deep as the containers, which +JSON-MAX-DEPTH+ bounds."
  (flet ((open-container ()
           (when (>= depth +json-max-depth+)
             (%unwritable :too-deep))))
    (typecase value
      (json-object
       (open-container)
       (write-char #\{ stream)
       (let ((members (%json-object-members value)))
         (do ((tail members (rest tail)))
             ((endp tail))
           (unless (eq tail members) (write-char #\, stream))
           (%write-string-literal! (car (first tail)) stream)
           (write-char #\: stream)
           (%write-value! (cdr (first tail)) (1+ depth) stream)))
       (write-char #\} stream))
      (simple-vector
       (open-container)
       (write-char #\[ stream)
       (dotimes (index (length value))
         (when (plusp index) (write-char #\, stream))
         (%write-value! (svref value index) (1+ depth) stream))
       (write-char #\] stream))
      (string (%write-string-literal! value stream))
      (integer (format stream "~D" value))
      (double-float (%write-double! value stream))
      (t (case value
           (:true (write-string "true" stream))
           (:false (write-string "false" stream))
           (:null (write-string "null" stream))
           (t (%unwritable :not-a-transport-value)))))))

(defun write-json (value)
  "A fresh string holding VALUE, a transport value, as one JSON document
with no white space outside strings. VALUE is not changed.

  - An object is written with its members in the object's order. The empty
    object is {} and the empty array is [].
  - :TRUE, :FALSE and :NULL are true, false and null.
  - An integer is written in decimal digits, whatever its size.
  - A double-float is written so that PARSE-JSON reads the same double
    back, with no d0 and no trailing exponent marker of Lisp: 1.5d0 is 1.5,
    0.1d0 is 0.1, 1d21 is a JSON number.
  - A string is written in double quotes; the quote, the backslash and
    every character below #x20 are escaped. Other characters are written
    as themselves.

The value is checked before anything is written, with the walk that
JSON-VALUE? makes, so a value that JSON-VALUE? refuses is never written and
JSON-VALUE? is true of a value exactly when this function writes it.

Signals JSON-UNWRITABLE with reason :NOT-A-TRANSPORT-VALUE when VALUE, or
anything inside it, is not a transport value by JSON-VALUE?: NIL, T, a
list, a symbol, an infinity or a NaN, a single-float, a ratio, a string
that holds a NUL or a surrogate code point, or a member name that does. So
\(write-json '()) is an error and never null, false or []. A value nested
deeper than +JSON-MAX-DEPTH+, or one that contains itself, signals
JSON-UNWRITABLE with reason :TOO-DEEP, so that everything this function
writes PARSE-JSON can read; when such a value also holds something that is
no transport value the reason is :NOT-A-TRANSPORT-VALUE, so :TOO-DEEP means
that depth or a cycle is the only fault. Neither a cycle nor a value of 2 ** 64
paths over 64 levels nor a very deep one uses unbounded time or stack to be
refused. A value that is within the limit and has very many paths is
written in full, and that takes as long as its text is long. No other
condition leaves this function.

For every transport value V within the depth limit,
\(parse-json (utf-8 octets of (write-json V))) is a value equal to V:
objects with the same names and values in the same order, arrays
element by element, strings by STRING=, numbers by EQL, keywords by EQ."
  (ecase (%scan-value value nil)
    (:ok (with-output-to-string (stream)
           (%write-value! value 0 stream)))
    (:too-deep (%unwritable :too-deep))
    (:bad (%unwritable :not-a-transport-value))))
