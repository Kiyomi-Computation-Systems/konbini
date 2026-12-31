(in-package #:konbini.lib.config)

;;;; Values: the environment name of a key, the parsers of the declared
;;;; types, secret references and secret handles. See the docstrings
;;;; for the contract.

(alexandria:define-constant +redacted+ "<redacted>"
  :test #'string=
  :documentation "What a report prints in place of a secret or sensitive value.")

;;; Character and text helpers. Letters and digits are ASCII only: a key, an
;;; environment name and every number the library accepts is ASCII.

(defun ascii-digit? (character)
  "True when CHARACTER is 0 to 9."
  (char<= #\0 character #\9))

(defun ascii-letter? (character)
  "True when CHARACTER is a letter of the ASCII alphabet."
  (or (char<= #\a character #\z) (char<= #\A character #\Z)))

(defun ascii-alphanumeric? (character)
  "True when CHARACTER is an ASCII letter or digit."
  (or (ascii-letter? character) (ascii-digit? character)))

(defun control-character? (character)
  "True when CHARACTER is in the C0 range, is DEL, or is in the C1 range."
  (let ((code (char-code character)))
    (or (< code 32) (<= 127 code 159))))

(defun whitespace? (character)
  "True when CHARACTER is a space, a control whitespace character or a
Unicode space separator."
  (let ((code (char-code character)))
    (or (<= 9 code 13) (= code 32) (= code #x85) (= code #xA0) (= code #x1680)
        (<= #x2000 code #x200A) (= code #x2028) (= code #x2029) (= code #x202F)
        (= code #x205F) (= code #x3000))))

(defun fresh-value (value)
  "VALUE, or a fresh copy of it when it is a string: the configuration never
shares a string with the code that reads or supplies it."
  (if (stringp value) (copy-seq value) value))

(defun split-on (character text)
  "The list of the pieces of TEXT between each CHARACTER, empty pieces
included: \"a::b\" split on #\\: gives (\"a\" \"\" \"b\"), \"\" gives (\"\")."
  (nlet next ((start 0) (pieces '()))
    (let ((at (position character text :start start)))
      (if at
          (next (1+ at) (cons (subseq text start at) pieces))
          (nreverse (cons (subseq text start) pieces))))))

(defun names< (left right)
  "True when the list of strings LEFT sorts before RIGHT, element by
element; a proper prefix sorts first."
  (nlet next ((left left) (right right))
    (cond ((endp right) nil)
          ((endp left) t)
          ((string< (first left) (first right)) t)
          ((string< (first right) (first left)) nil)
          (t (next (rest left) (rest right))))))

(defun environment-name (key)
  "The canonical environment variable of KEY, a dotted key: KONBINI_ and the
key in upper case with every character that is not a letter or a digit
replaced by an underscore. application.listener.port gives
KONBINI_APPLICATION_LISTENER_PORT."
  (check-type key string)
  (with-output-to-string (out)
    (write-string "KONBINI_" out)
    (map nil (lambda (character)
               (write-char (if (ascii-alphanumeric? character)
                               (char-upcase character)
                               #\_)
                           out))
         key)))

(defun parse-integer-text (text minimum maximum)
  "TEXT as a canonical decimal integer in [MINIMUM, MAXIMUM]: two values, the
integer and true, or NIL and NIL. -0 is not canonical and is malformed."
  (let* ((negative? (and (plusp (length text)) (char= #\- (char text 0))))
         (digits (if negative? (subseq text 1) text))
         (well-formed? (and (plusp (length digits))
                            (every #'ascii-digit? digits)
                            (or (= 1 (length digits)) (char/= #\0 (char digits 0)))
                            (not (and negative? (string= digits "0")))))
         (number (and well-formed?
                      (* (if negative? -1 1) (parse-integer digits)))))
    (if (and number (<= minimum number maximum))
        (values number t)
        (values nil nil))))

(defun absolute-pathname? (text)
  "True when TEXT is an absolute path as :ABSOLUTE-PATHNAME defines it."
  (and (plusp (length text))
       (char= #\/ (char text 0))
       (not (whitespace? (char text (1- (length text)))))
       (notany #'control-character? text)
       (notany (lambda (segment) (member segment '("" "." "..") :test #'string=))
               (split-on #\/ (subseq text 1)))))

(defun ipv4-address? (text)
  "True when TEXT is four decimal numbers 0 to 255, no leading zeros."
  (let ((groups (split-on #\. text)))
    (and (= 4 (length groups))
         (every (lambda (group)
                  (and (<= 1 (length group) 3)
                       (every #'ascii-digit? group)
                       (or (= 1 (length group)) (char/= #\0 (char group 0)))
                       (<= (parse-integer group) 255)))
                groups))))

(defun hex-group? (text)
  "True when TEXT is one to four hexadecimal digits."
  (and (<= 1 (length text) 4)
       (every (lambda (character) (digit-char-p character 16)) text)
       (every (lambda (character) (< (char-code character) 128)) text)))

(defun ipv6-address? (text)
  "True when TEXT is an IPv6 address: eight groups of one to four hex
digits, or fewer than eight around one :: that stands for one or more zero
groups. No embedded IPv4 and no zone."
  (let ((gap (search "::" text)))
    (if gap
        (flet ((side-groups (side)
                 (if (string= side "") '() (split-on #\: side))))
          ;; A second :: leaves an empty group on one side, which HEX-GROUP? refuses.
          (let ((left (side-groups (subseq text 0 gap)))
                (right (side-groups (subseq text (+ gap 2)))))
            (and (<= (+ (length left) (length right)) 7)
                 (every #'hex-group? left)
                 (every #'hex-group? right))))
        (let ((groups (split-on #\: text)))
          (and (= 8 (length groups)) (every #'hex-group? groups))))))

(defun parse-config-value (type text)
  "TEXT, the value of an environment variable, parsed as TYPE. Return two
values: the parsed value, and true when TEXT is well formed. A malformed
TEXT gives NIL and NIL. Nothing is trimmed: leading or trailing whitespace
is malformed for every type but :STRING, and the empty string is malformed
for every type. A string value is a fresh copy of TEXT, never TEXT itself.

TYPE is one of:
- (:INTEGER MIN MAX): an optional minus sign and decimal digits, no plus
  sign, no leading zero other than the number 0 itself, and MIN <= n <=
  MAX; the value is the integer;
- :BOOLEAN: exactly true or false; the value is :TRUE or :FALSE, so that a
  parsed false is not confused with no value;
- :STRING: any non-empty text without a control character; the value is
  the text;
- :ABSOLUTE-PATHNAME: text that begins with a slash, has no empty, . or ..
  segment after it, does not end in a slash, and has no control character;
  the value is the text;
- :IP-ADDRESS: an IPv4 address as four decimal numbers 0 to 255 without
  leading zeros, or an IPv6 address in the usual text form (eight groups of
  one to four hex digits, at most one :: standing for one or more zero
  groups, no embedded IPv4, no zone); the value is the text;
- :SECRET-REFERENCE: a well-formed secret reference; the value is the
  SECRET-REFERENCE that PARSE-SECRET-REFERENCE returns;
- (:ENUMERATION CHOICE...): exactly one of the listed strings, compared
  with case; the value is the text."
  (check-type text string)
  (ematch type
    ((list :integer minimum maximum) (parse-integer-text text minimum maximum))
    (:boolean (cond ((string= text "true") (values :true t))
                    ((string= text "false") (values :false t))
                    (t (values nil nil))))
    (:string (if (and (plusp (length text)) (notany #'control-character? text))
                 (values (copy-seq text) t)
                 (values nil nil)))
    (:absolute-pathname (if (absolute-pathname? text)
                            (values (copy-seq text) t)
                            (values nil nil)))
    (:ip-address (if (or (ipv4-address? text) (ipv6-address? text))
                     (values (copy-seq text) t)
                     (values nil nil)))
    (:secret-reference (let ((reference (parse-secret-reference text)))
                         (if reference (values reference t) (values nil nil))))
    ((list* :enumeration choices) (if (find text choices :test #'string=)
                                      (values (copy-seq text) t)
                                      (values nil nil)))))

(alexandria:define-constant +default-secret-max-octets+ 4096
  :documentation "The greatest number of octets a secret may have when its
declaration states no other (CD-43).")

(defstruct (secret-reference (:copier nil) (:constructor %make-secret-reference))
  "A parsed secret reference (ADR 0009): its SCHEME, :ENV or :FILE, and its
PAYLOAD, the variable name or the absolute path; and MAX-OCTETS, the greatest
number of octets a resolver may read for it. ASSEMBLE-CONFIGURATION gives the
resolver a reference that carries the limit of the declaration. A reference
is not a secret, but it is never printed: the print form shows the scheme
only."
  (scheme nil :read-only t :type (member :env :file))
  (payload "" :read-only t :type string)
  (max-octets +default-secret-max-octets+ :read-only t :type (integer 1)))

(defun limited-reference (reference max-octets)
  "A SECRET-REFERENCE like REFERENCE with the limit MAX-OCTETS."
  (%make-secret-reference :scheme (secret-reference-scheme reference)
                          :payload (secret-reference-payload reference)
                          :max-octets max-octets))

(defun parse-secret-reference (text)
  "The SECRET-REFERENCE that TEXT spells, or NIL when TEXT is not one. The
two forms are env:NAME, where NAME is a letter or underscore followed by
letters, digits and underscores, and file:/absolute/path, where the path is
well formed as :ABSOLUTE-PATHNAME is. An empty, relative, unknown-scheme or
whitespace-padded reference is not one."
  (check-type text string)
  (flet ((after-scheme? (scheme)
           (and (> (length text) (length scheme))
                (string= scheme text :end2 (length scheme))
                (subseq text (length scheme)))))
    (let ((variable (after-scheme? "env:"))
          (path (after-scheme? "file:")))
      (cond ((and variable
                  (or (ascii-letter? (char variable 0)) (char= #\_ (char variable 0)))
                  (every (lambda (character)
                           (or (ascii-alphanumeric? character) (char= #\_ character)))
                         variable))
             (%make-secret-reference :scheme :env :payload variable))
            ((and path (absolute-pathname? path))
             (%make-secret-reference :scheme :file :payload path))
            (t nil)))))

(defmethod print-object ((reference secret-reference) stream)
  "Print the scheme only, whatever the printer settings."
  (format stream "#<SECRET-REFERENCE ~(~A~)>" (secret-reference-scheme reference))
  reference)

(defmethod describe-object ((reference secret-reference) stream)
  "Describe the scheme only."
  (format stream "~&A secret reference, scheme ~(~A~).~%" (secret-reference-scheme reference)))

(defstruct (secret-handle (:copier nil) (:constructor %make-secret-handle))
  "Resolved secret material. It prints as #<SECRET-HANDLE>, whatever the
printer settings, and holds the secret where neither PRINT, DESCRIBE nor a
structure accessor shows it. Only REVEAL-SECRET returns it."
  (reader nil :read-only t :type function))

(defun make-secret-handle (secret)
  "A SECRET-HANDLE for SECRET, a string."
  (check-type secret string)
  (let ((held (copy-seq secret)))
    (%make-secret-handle :reader (lambda () held))))

(defmethod print-object ((handle secret-handle) stream)
  "Print #<SECRET-HANDLE>, whatever the printer settings."
  (write-string "#<SECRET-HANDLE>" stream)
  handle)

(defmethod describe-object ((handle secret-handle) stream)
  "Describe the handle without its secret."
  (format stream "~&#<SECRET-HANDLE>~%"))

(defun reveal-secret (handle)
  "A fresh copy of the secret string that HANDLE holds. Call it only where
the secret is used."
  (check-type handle secret-handle)
  (copy-seq (funcall (secret-handle-reader handle))))

;;; Secret keys

(defun secret-key-text? (text)
  "True when TEXT is 64 lowercase hexadecimal digits: the 32 octets of a
secret key."
  (and (stringp text)
       (= 64 (length text))
       (every (lambda (character) (find character "0123456789abcdef")) text)))

(defun secret-key-octets (text)
  "The 32 octets of TEXT, which satisfies SECRET-KEY-TEXT?. Signal
SECRET-KEY-MALFORMED, which does not hold TEXT, when it does not."
  (unless (secret-key-text? text)
    (error 'secret-key-malformed))
  (let ((octets (make-array 32 :element-type '(unsigned-byte 8))))
    (dotimes (index 32 octets)
      (setf (aref octets index)
            (parse-integer text :start (* 2 index) :end (+ 2 (* 2 index)) :radix 16)))))
