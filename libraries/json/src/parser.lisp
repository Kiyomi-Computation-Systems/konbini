(in-package #:konbini.lib.json)

;;;; The strict parser (ADR 0003, "JSON parser behavior"; Phase 2 plan,
;;;; decision 6). It reads Jzon's streaming events (MAKE-PARSER, PARSE-NEXT)
;;;; and never calls JZON:PARSE, which keeps the last of two equal members.

(define-condition json-malformed (error)
  ((reason :initarg :reason :initform :unspecified :reader json-malformed-reason
           :documentation "One of :EMPTY, :INVALID-UTF-8, :SYNTAX,
:DUPLICATE-MEMBER, :TOO-DEEP, :FORBIDDEN-CHARACTER and
:NUMBER-OUT-OF-RANGE; :UNSPECIFIED for a condition made without
one."))
  (:documentation "The octets given to PARSE-JSON are not a document this
parser accepts. It carries the reason and nothing of the input: a request
body may hold a secret, so neither the condition nor its report quotes the
input, a member name, or the message of the condition Jzon signalled.")
  (:report (lambda (condition stream)
             (format stream "The JSON document is malformed (~(~A~))."
                     (json-malformed-reason condition)))))

(defun %refuse (reason)
  "Signals JSON-MALFORMED with REASON."
  (error 'json-malformed :reason reason))

(defun %decode-utf-8 (octets)
  "The string of OCTETS, a vector of (unsigned-byte 8) holding UTF-8, or a
refusal with reason :INVALID-UTF-8. SBCL's :UTF-8 external format signals a
subtype of SB-INT:CHARACTER-DECODING-ERROR for every malformed sequence and
never substitutes a replacement character."
  (handler-case
      (sb-ext:octets-to-string (coerce octets '(simple-array (unsigned-byte 8) (*)))
                               :external-format :utf-8)
    (sb-int:character-decoding-error () (%refuse :invalid-utf-8))))

(defun %json-whitespace? (character)
  "True when CHARACTER is white space in RFC 8259: space, tab, line feed or
carriage return."
  (member character '(#\Space #\Tab #\Newline #\Return)))

(defconstant +%max-number-digits+ 100
  "The most ASCII digits a number may have before its exponent, integer and
fraction together, leading zeros counted. Jzon reads a long run of digits in
time that grows with the square of its length; no field of the wire needs
more than a double's 17 significant digits.")

(defconstant +%max-exponent-digits+ 5
  "The most digits an exponent may have after its sign and leading zeros.
Jzon takes time in proportion to the value of the exponent (1e9999999 takes
minutes), so the value is bounded by bounding the digits: 99999 at most.")

(defun %hex-digit-value (character)
  "The value of CHARACTER as an ASCII hexadecimal digit (0-9, a-f, A-F), or
NIL. A digit of another script is none: DIGIT-CHAR-P would accept it, and so
does Jzon."
  (let ((code (char-code character)))
    (cond ((<= 48 code 57) (- code 48))
          ((<= 97 code 102) (- code 87))
          ((<= 65 code 70) (- code 55))
          (t nil))))

(defun %hex-quad (text start)
  "The number written by the four ASCII hexadecimal digits of TEXT that start
at START, or NIL when TEXT has no such four characters there."
  (let ((end (+ start 4)))
    (labels ((digits (index value)
               (if (= index end)
                   value
                   (let ((digit (%hex-digit-value (schar text index))))
                     (and digit (digits (1+ index) (+ (* 16 value) digit)))))))
      (and (<= end (length text))
           (digits start 0)))))

(defun %number-char? (character)
  "True when CHARACTER can be part of the text of a number: an ASCII digit,
a sign, a point, or the letter e in either case."
  (or (char<= #\0 character #\9) (find character "+-.eE")))

(defun %token-end (text start)
  "The index after the longest run of number characters that starts at START
in TEXT."
  (or (position-if-not #'%number-char? text :start start) (length text)))

(defun %digit-count (text start end)
  "The number of ASCII digits of TEXT from START to END."
  (count-if (lambda (character) (char<= #\0 character #\9)) text :start start :end end))

(defun %check-number (text start end)
  "Refuse, with reason :NUMBER-OUT-OF-RANGE, the number characters of TEXT
from START to END when they hold more than +%MAX-NUMBER-DIGITS+ digits
before their first e or E, or when the digits after the first e or E, once
the sign and the leading zeros are skipped, are more than
+%MAX-EXPONENT-DIGITS+. The value is not looked at: 0e100000 is refused as
1e100000 is."
  (let* ((exponent (position-if (lambda (character) (find character "eE")) text
                                :start start :end end))
         (mantissa-end (or exponent end)))
    (when (> (%digit-count text start mantissa-end) +%max-number-digits+)
      (%refuse :number-out-of-range))
    (when exponent
      (let* ((sign-end (if (and (< (1+ exponent) end) (find (schar text (1+ exponent)) "+-"))
                           (+ exponent 2)
                           (1+ exponent)))
             (first-significant (or (position #\0 text :start sign-end :end end :test #'char/=)
                                    end)))
        (when (> (%digit-count text first-significant end) +%max-exponent-digits+)
          (%refuse :number-out-of-range))))))

(defun %apply-replacements (text replacements)
  "TEXT with each of REPLACEMENTS, a list of (START END . STRING) in order of
START, standing for the characters of TEXT from START to END."
  (with-output-to-string (out)
    (labels ((copy (from replacements)
               (if (endp replacements)
                   (write-string text out :start from)
                   (destructuring-bind (start end . string) (first replacements)
                     (write-string text out :start from :end start)
                     (write-string string out)
                     (copy end (rest replacements))))))
      (copy 0 replacements))))

(defun %screen-escape (text index)
  "What the \\u escape that starts at INDEX in TEXT, inside a string, is: two
values, the index at which to go on and the character that replaces the
twelve characters of a pair of escapes (or NIL when nothing is replaced).
Refuses with :SYNTAX when the four characters after \\u are not ASCII
hexadecimal digits, and with :FORBIDDEN-CHARACTER for NUL and for a surrogate
that is not half of a well-formed pair."
  (let ((code (or (%hex-quad text (+ index 2)) (%refuse :syntax))))
    (cond ((zerop code) (%refuse :forbidden-character))
          ((<= #xDC00 code #xDFFF) (%refuse :forbidden-character))
          ((<= #xD800 code #xDBFF)
           (let ((next (+ index 6)))
             (if (and (< (1+ next) (length text))
                      (char= (schar text next) #\\)
                      (char= (schar text (1+ next)) #\u))
                 (let ((low (or (%hex-quad text (+ next 2)) (%refuse :syntax))))
                   (if (<= #xDC00 low #xDFFF)
                       (values (+ index 12)
                               (code-char (+ #x10000 (ash (- code #xD800) 10) (- low #xDC00))))
                       (%refuse :forbidden-character)))
                 (%refuse :forbidden-character))))
          (t (values (+ index 6) nil)))))

(defun %screen (text)
  "TEXT, or a copy of it, made safe to give to Jzon: one walk that tracks
whether it is inside a string, and refuses as it goes.

Inside a string, each \\u escape is looked at by %SCREEN-ESCAPE: Jzon would
accept digits of other scripts in it, and joins a pair of escapes wrongly
\(\\ud840\\udc00 is U+10000 for it and not U+20000), so each well-formed pair
is replaced here by its one character. Any other escape is skipped with the
character after its backslash, which Jzon judges.

Outside a string, each number is looked at by %CHECK-NUMBER. Everything
else is copied as it is."
  (let ((length (length text)))
    (labels ((scan (index in-string? joins)
               (if (>= index length)
                   (if (endp joins) text (%apply-replacements text (reverse joins)))
                   (let ((character (schar text index)))
                     (cond (in-string?
                            (cond ((char= character #\") (scan (1+ index) nil joins))
                                  ((and (char= character #\\) (< (1+ index) length)
                                        (char= (schar text (1+ index)) #\u))
                                   (multiple-value-bind (next joined) (%screen-escape text index)
                                     (scan next t (if joined (cons (list* index next (string joined)) joins) joins))))
                                  ((char= character #\\) (scan (+ index 2) t joins))
                                  (t (scan (1+ index) t joins))))
                           ((char= character #\") (scan (1+ index) t joins))
                           ((or (char<= #\0 character #\9) (char= character #\-))
                            (let ((end (%token-end text index)))
                              (%check-number text index end)
                              (scan end nil joins)))
                           (t (scan (1+ index) nil joins)))))))
      (scan 0 nil '()))))

(defun %guarded (thunk)
  "The values of THUNK, which calls Jzon, with the conditions Jzon signals for
a bad document turned into refusals: JSON-ERROR is :SYNTAX, whatever its
message, which is never read (the screening pass has refused every NUL and
surrogate, so Jzon has no complaint of that kind left), and ARITHMETIC-ERROR
is :NUMBER-OUT-OF-RANGE, as a second line behind the masked traps of
%PARSE-TEXT."
  (handler-case (funcall thunk)
    (com.inuoe.jzon:json-error () (%refuse :syntax))
    (arithmetic-error () (%refuse :number-out-of-range))))

(defun %check-text (string)
  "STRING, or a refusal with reason :FORBIDDEN-CHARACTER when it holds a NUL
or a surrogate code point."
  (if (%clean-string? string)
      string
      (%refuse :forbidden-character)))

(defun %transport-scalar (value)
  "The transport value of VALUE, a scalar as Jzon's streaming parser gives it."
  (typecase value
    (string (%check-text value))
    (integer value)
    (double-float (if (or (sb-ext:float-nan-p value) (sb-ext:float-infinity-p value))
                      (%refuse :number-out-of-range)
                      value))
    (t (cond ((eq value t) :true)
             ((null value) :false)
             ((eq value 'null) :null)
             (t (%refuse :syntax))))))

(defun %attach (value stack)
  "The stack that STACK becomes when VALUE is complete. A frame is (KIND KEY
ITEMS): KIND is :TOP, :ARRAY or :OBJECT, KEY the name waiting for its value
in an object, and ITEMS the finished elements or (name . value) members,
latest first; the :TOP frame holds the document once it is complete."
  (destructuring-bind (kind key items) (first stack)
    (ecase kind
      (:top (if items
                (%refuse :syntax)
                (list (list :top nil (list value)))))
      (:array (cons (list :array nil (cons value items)) (rest stack)))
      (:object (cons (list :object nil (acons key value items)) (rest stack))))))

(defun %close-container (kind stack)
  "Two values: the array or object that the top frame of STACK, which must be
of KIND, completes, and the stack without that frame."
  (destructuring-bind (frame-kind key items) (first stack)
    (declare (ignore key))
    (unless (eq frame-kind kind)
      (%refuse :syntax))
    (ecase kind
      (:array (values (coerce (nreverse items) 'simple-vector) (rest stack)))
      (:object (multiple-value-bind (object duplicate?) (%build-json-object (nreverse items))
                 (when duplicate?
                   (%refuse :duplicate-member))
                 (values object (rest stack)))))))

(defun %read-document (parser)
  "The transport value of the document PARSER reads. It follows Jzon's events
with its own stack, so its depth of recursion does not depend on the input."
  (labels ((next (stack depth)
             (multiple-value-bind (event value)
                 (%guarded (lambda () (com.inuoe.jzon:parse-next parser)))
               (case event
                 ((nil) (finish stack))
                 (:begin-array (open-container :array stack depth))
                 (:begin-object (open-container :object stack depth))
                 (:object-key
                  (destructuring-bind (kind key items) (first stack)
                    (declare (ignore key))
                    (unless (eq kind :object)
                      (%refuse :syntax))
                    (next (cons (list :object (%fresh-name (%check-text value)) items) (rest stack))
                          depth)))
                 (:value (next (%attach (%transport-scalar value) stack) depth))
                 (:end-array (close-and-attach :array stack depth))
                 (:end-object (close-and-attach :object stack depth))
                 (t (%refuse :syntax)))))
           (open-container (kind stack depth)
             (if (>= depth +json-max-depth+)
                 (%refuse :too-deep)
                 (next (cons (list kind nil '()) stack) (1+ depth))))
           (close-and-attach (kind stack depth)
             (multiple-value-bind (container remaining) (%close-container kind stack)
               (next (%attach container remaining) (1- depth))))
           (finish (stack)
             (destructuring-bind (kind key items) (first stack)
               (declare (ignore key))
               (if (and (eq kind :top) (endp (rest stack)) items)
                   (first items)
                   (%refuse :syntax)))))
    (next (list (list :top nil '())) 0)))

(defun %parse-text (text)
  "The transport value of the document TEXT, which has been screened and is
not blank. Jzon runs with the floating-point traps masked, so that an
overflow is an infinity on every machine, which is refused (arm64 runs with
no trap enabled, x86-64 with several); an underflow Jzon signals itself,
whatever the traps. It runs with no pool of member names, which a client
could fill."
  (sb-int:with-float-traps-masked (:overflow :underflow :inexact :invalid :divide-by-zero)
    (let ((parser (%guarded (lambda ()
                              (com.inuoe.jzon:make-parser text :max-string-length nil :key-fn nil)))))
      (unwind-protect (%read-document parser)
        (com.inuoe.jzon:close-parser parser)))))

(defun parse-json (octets)
  "The transport value of the JSON document in OCTETS, a vector of
\(unsigned-byte 8) holding UTF-8. OCTETS is not changed. OCTETS that are no
such vector are a TYPE-ERROR (by CHECK-TYPE).

Every refusal signals JSON-MALFORMED with one of these reasons, and no
other condition leaves this function for any octets at all:

  :EMPTY                no octets, or white space only.
  :INVALID-UTF-8        the octets are not well-formed UTF-8: a wrong
                        continuation octet, a truncated or overlong
                        sequence, an encoded surrogate, an octet that
                        cannot start a sequence, or a code point above
                        #x10FFFF. A byte-order mark is not accepted
                        either; it is reported as :SYNTAX.
  :SYNTAX               anything RFC 8259 does not allow: content after
                        the value, a comment, a trailing comma, a leading
                        zero or plus sign, NaN or Infinity, a raw control
                        character in a string, a bad escape, and input
                        that ends early. A \\u escape whose four characters
                        are not ASCII hexadecimal digits is :SYNTAX (a digit
                        of another script is no digit), also after a high
                        surrogate. Every complaint of Jzon is :SYNTAX; its
                        message is never read.
  :DUPLICATE-MEMBER     two members of one object have the same name after
                        escapes are decoded, so {\"a\":1,\"\\u0061\":2} is
                        refused. Members of different objects may share a
                        name. Duplicate detection does not depend on a hash
                        function of the names.
  :TOO-DEEP             nesting deeper than +JSON-MAX-DEPTH+.
  :FORBIDDEN-CHARACTER  a string or a member name holds a NUL (written
                        \\u0000) or a surrogate code point that is not
                        half of a well-formed pair (written \\ud800 or
                        \\udc00 alone, a high one followed by anything but
                        \\u and a low one, a low one first). A well-formed
                        pair, \\ud83d\\ude00, is one character and is
                        accepted.
  :NUMBER-OUT-OF-RANGE  a number with more than 100 ASCII digits before
                        its exponent (integer and fraction together,
                        leading zeros counted: 100 digits are accepted,
                        101 are not); a number whose exponent has more
                        than 5 digits after its sign and leading zeros,
                        whatever its value, so 0e100000 is refused as
                        1e100000 is and 0e99999 is read; and a number that
                        overflows a double-float: 1e999, -1e999 and 1e400.
                        These limits keep a request from costing Jzon
                        minutes (a long run of digits takes it time
                        quadratic in its length, an exponent takes it
                        time in proportion to its value). A number too
                        small for the least denormal is refused too:
                        1e-999, -1e-999; 5e-324 is that denormal.

When a document is wrong in several ways, which reason is given is not
promised, except that octets that are not UTF-8 are always :INVALID-UTF-8.
The text is looked at from its start by one pass before Jzon sees it, so a
fault found by that pass (a NUL or surrogate escape, a bad \\u escape, a
number beyond the limits above) is reported even when the document is also
too deep or malformed elsewhere.

What comes back:

  an object     a JSON-OBJECT with the members in document order.
  an array      a fresh simple vector.
  a string      a fresh string.
  a name        a fresh string for every member of every object: two
                objects never share a name string.
  a number      an integer of any size up to 100 digits when the text has
                no fraction and no exponent (12345678901234567890123 is
                that integer); otherwise a double-float (1e2 is 100.0d0,
                1.0 is the double 1.0d0 and not an integer, and -0 is
                -0.0d0, as Jzon reads it). A caller that wants an integer
                checks INTEGERP. A number of more than 19 significant digits
                may be rounded to a neighbouring double: Jzon does not
                promise better than one unit in the last place.
  true, false, null   :TRUE, :FALSE, :NULL.

The result does not depend on the caller's floating-point traps. The stack
depth used does not grow with the length of the input, only with its
nesting, which +JSON-MAX-DEPTH+ bounds; so 100,000 opening brackets are
refused as :TOO-DEEP and not by exhausting the stack. Duplicate detection
does not cost the square of an object's member count. Jzon's own limit on
string length is switched off (:MAX-STRING-LENGTH NIL). The report of the
TYPE-ERROR for OCTETS of the wrong type prints them: never show or log it
where they could hold a secret."
  (check-type octets (vector (unsigned-byte 8)))
  (sb-int:with-float-traps-masked (:overflow :underflow :inexact :invalid :divide-by-zero)
    (let ((text (%screen (%decode-utf-8 octets))))
      (if (every #'%json-whitespace? text)
          (%refuse :empty)
          (%parse-text text)))))
