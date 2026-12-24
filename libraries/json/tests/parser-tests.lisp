(in-package #:konbini.lib.json.tests)

(defun parser-octets (text)
  "The UTF-8 octets of TEXT."
  (sb-ext:string-to-octets text :external-format :utf-8))

(defun parser-refusal (octets)
  "The reason PARSE-JSON refuses OCTETS with, or :ACCEPTED."
  (handler-case (progn (parse-json octets) :accepted)
    (json-malformed (condition) (json-malformed-reason condition))))

(defun parser-timed-refusal (seconds octets)
  "PARSER-REFUSAL of OCTETS, or :TIMED-OUT when it takes more than SECONDS. A
deadline is a named outcome here because PARACHUTE:FAIL counts a timeout as
the condition it expects."
  (values-bounded seconds (lambda () (parser-refusal octets))))

(defun parser-join-parts (parts)
  "The octets of the list PARTS, each a string or a list of octets."
  (let ((all (mapcan (lambda (part)
                       (coerce (if (stringp part) (parser-octets part) part) 'list))
                     parts)))
    (make-array (length all) :element-type '(unsigned-byte 8) :initial-contents all)))

(defun parser-bytes (&rest octets)
  "A fresh simple octet vector of OCTETS."
  (make-array (length octets) :element-type '(unsigned-byte 8) :initial-contents octets))

(defun parser-join (&rest parts)
  "The octets of PARTS, each a string or a list of octets, in order."
  (parser-join-parts parts))

(defun parser-plain (value)
  "VALUE as plain lists, so that EQUAL can compare it: (:object (name . plain)
...), (:array plain ...), and a scalar as itself."
  (cond ((json-object? value)
         (list* :object (mapcar (lambda (member) (cons (car member) (parser-plain (cdr member))))
                                (json-object-members value))))
        ((json-array? value) (list* :array (map 'list #'parser-plain value)))
        (t value)))

(defun parser-parsed (text)
  "The plain form of the value in the document TEXT."
  (parser-plain (parse-json (parser-octets text))))

(defun parser-condition (octets)
  "The JSON-MALFORMED condition PARSE-JSON signals for OCTETS, or NIL."
  (handler-case (progn (parse-json octets) nil)
    (json-malformed (condition) condition)))

(defun parser-nested (depth kind)
  "The text of DEPTH nested containers of KIND (:array, :object or :mixed),
the innermost empty."
  (labels ((open-of (level)
             (if (or (eq kind :array) (and (eq kind :mixed) (oddp level))) "[" "{\"a\":"))
           (close-of (level)
             (if (or (eq kind :array) (and (eq kind :mixed) (oddp level))) "]" "}"))
           (build (level)
             (if (> level depth)
                 ""
                 (if (= level depth)
                     (if (string= (open-of level) "[") "[]" "{}")
                     (concatenate 'string (open-of level) (build (1+ level))
                                  (close-of level))))))
    (build 1)))

(define-test two-equal-members-of-one-object-are-malformed
  ;; The plan's first failing contract for this library. JZON:PARSE keeps
  ;; the second member and reports nothing.
  (is eq :duplicate-member (parser-refusal (parser-octets "{\"a\":1,\"a\":2}"))))

;;; What comes back

(define-test the-scalars-come-back-as-transport-values
  (is eq :true (parse-json (parser-octets "true")))
  (is eq :false (parse-json (parser-octets "false")))
  (is eq :null (parse-json (parser-octets "null")))
  (is eql 0 (parse-json (parser-octets "0")))
  (is eql 42 (parse-json (parser-octets "42")))
  (is eql -7 (parse-json (parser-octets "-7")))
  (is eql 12345678901234567890123 (parse-json (parser-octets "12345678901234567890123")))
  (is eql -12345678901234567890123 (parse-json (parser-octets "-12345678901234567890123")))
  (is eql 1.5d0 (parse-json (parser-octets "1.5")))
  (is eql 0.1d0 (parse-json (parser-octets "0.1")))
  (is eql 100.0d0 (parse-json (parser-octets "1e2")))
  (is eql 100.0d0 (parse-json (parser-octets "1E+2")))
  (is eql 0.01d0 (parse-json (parser-octets "1e-2")))
  (is eql 1.0d0 (parse-json (parser-octets "1.0")))
  (is eql -0.0d0 (parse-json (parser-octets "-0")))
  (is eql -0.0d0 (parse-json (parser-octets "-0.0")))
  (is eql 0.0d0 (parse-json (parser-octets "0.0")))
  (is eql 1d21 (parse-json (parser-octets "1e21")))
  (is eql most-positive-double-float (parse-json (parser-octets "1.7976931348623157e308")))
  (is eql least-positive-double-float (parse-json (parser-octets "5e-324")))
  (is string= "" (parse-json (parser-octets "\"\"")))
  (is string= "abc" (parse-json (parser-octets "\"abc\""))))

(define-test the-escapes-of-a-string-are-decoded
  (is string= (format nil "A~C~C\"\\/~C~C~C~C" #\Newline #\Tab #\Backspace #\Page #\Return
                      (code-char #xe9))
      (parse-json (parser-octets "\"\\u0041\\n\\t\\\"\\\\\\/\\b\\f\\r\\u00E9\"")))
  (is string= (string (code-char #x1f600))
      (parse-json (parser-octets "\"\\ud83d\\ude00\"")))
  (is string= (string (code-char #x1f600))
      (parse-json (parser-octets "\"\\uD83D\\uDE00\"")))
  (is string= (map 'string #'code-char '(#x10ffff))
      (parse-json (parser-octets "\"\\udbff\\udfff\"")))
  (is string= (map 'string #'code-char '(#x10000 #x20000 #x10fc00 #x103ff #x1f600 #x10401 #x2f800))
      (parse-json (parser-octets (concatenate 'string "\"\\ud800\\udc00\\ud840\\udc00"
                                              "\\udbff\\udc00\\ud800\\udfff\\ud83d\\ude00"
                                              "\\ud801\\udc01\\uD87E\\uDC00\""))))
  (is string= (map 'string #'code-char '(#xd7ff #xe000 #xffff))
      (parse-json (parser-octets "\"\\ud7ff\\ue000\\uffff\"")))
  (is string= (string (code-char 1)) (parse-json (parser-octets "\"\\u0001\""))))

;; Jzon reads \ud840\udc00 as U+10000 and not U+20000: it joins a pair with
;; LOGIOR where it should add. PARSE-JSON must not pass the bug on.
(defun parser-pair-text (code mode)
  "The text of a one-element array holding the astral CODE as a pair of
escapes: MODE 0 writes the hexadecimal digits in lower case, 1 in upper case,
2 in alternating case."
  (let* ((offset (- code #x10000))
         (digits (format nil "~(~4,'0x~)~(~4,'0x~)" (+ #xd800 (ash offset -10))
                         (+ #xdc00 (logand offset #x3ff)))))
    (format nil "[\"\\u~A\\u~A\"]"
            (parser-case-of (subseq digits 0 4) mode 0) (parser-case-of (subseq digits 4) mode 1))))

(defun parser-case-of (digits mode start)
  "DIGITS in lower case for MODE 0, upper case for MODE 1, and for MODE 2
alternating, the digit at an even position counted from START in upper case."
  (let ((index (1- start)))
    (map 'string (lambda (character)
                   (incf index)
                   (case mode
                     (0 (char-downcase character))
                     (1 (char-upcase character))
                     (t (if (evenp index) (char-upcase character) (char-downcase character)))))
         digits)))

;; Jzon reads \ud840\udc00 as U+10000 and not U+20000: it joins a pair with
;; LOGIOR where it should add. PARSE-JSON must not pass the bug on.
(define-test an-escaped-pair-is-the-character-whatever-its-plane
  (let ((modes (make-array 3 :initial-element 0)))
    (true (check-property
           "every astral code point written as a pair of escapes reads back as itself"
           (gen-tuple (gen-integer #x10000 #x10ffff) (gen-integer 0 2))
           (lambda (case-and-mode)
             (destructuring-bind (code mode) case-and-mode
               (incf (svref modes mode))
               (string= (string (code-char code))
                        (aref (parse-json (parser-octets (parser-pair-text code mode))) 0))))
           :cases 3000))
    (true (every #'plusp modes))
    (dolist (code '(#x10000 #x10001 #x103ff #x10400 #x1f600 #x1ffff #x20000 #x2f800 #xe0000 #xfffff
                    #x100000 #x10fc00 #x10ffff))
      (dotimes (mode 3)
        (is string= (string (code-char code))
            (aref (parse-json (parser-octets (parser-pair-text code mode))) 0))))))

(define-test a-backslash-before-the-text-of-a-pair-is-not-an-escape-of-it
  (is equal '(:array "\\ud83d\\ude00") (parser-parsed "[\"\\\\ud83d\\\\ude00\"]"))
  (is eq :forbidden-character (parser-refusal (parser-octets "[\"\\\\ud83d\\ude00\"]")))
  (is equal '(:array "\\" "😀") (parser-parsed "[\"\\\\\",\"\\ud83d\\ude00\"]"))
  (is equal '(:array "\\\"") (parser-parsed "[\"\\\\\\\"\"]"))
  (is eq :forbidden-character (parser-refusal (parser-octets "[\"\\ud83d\\u0041\\ude00\"]")))
  (is equal '(:object ("😀" . 1)) (parser-parsed "{\"\\ud83d\\ude00\":1}")))

(define-test non-ascii-text-comes-back-as-the-characters
  (is string= (map 'string #'code-char '(#xe9 #x65e5 #x672c #x1f600 #xfffd #xfeff #x2028 #x7f #xffff))
      (parse-json (parser-join "\"" '(#xc3 #xa9 #xe6 #x97 #xa5 #xe6 #x9c #xac #xf0 #x9f #x98 #x80
                                      #xef #xbf #xbd #xef #xbb #xbf #xe2 #x80 #xa8 #x7f
                                      #xef #xbf #xbf)
                               "\""))))

(define-test the-edges-of-each-utf-8-length-are-read
  (dolist (code '(1 #x1f #x20 #x7e #x7f #x80 #x7ff #x800 #xd7ff #xe000 #xfffd #xffff
                  #x10000 #x1f600 #x10ffff))
    (unless (or (< code #x20) (= code 34) (= code 92))
      (let ((text (string (code-char code))))
        (is string= text (parse-json (parser-join "\"" text "\"")))))))

(define-test whitespace-around-and-inside-a-document-is-skipped
  (is equal '(:array 1 2 (:object ("a" . :null)))
      (parser-parsed (format nil " ~C~C[ 1 ,~C2 , {~C\"a\" : null } ]~C~C~C " #\Tab #\Newline
                             #\Return #\Newline #\Space #\Tab #\Return)))
  (is equal 7 (parser-parsed (format nil "~C~C 7 ~C~C" #\Newline #\Tab #\Return #\Space))))

(define-test containers-come-back-with-their-members-in-document-order
  (is equal '(:object ("zulu" . 1) ("alpha" . 2) ("mike" . 3))
      (parser-parsed "{\"zulu\":1,\"alpha\":2,\"mike\":3}"))
  (is equal '(:object ("b" . (:array 3 2 1)) ("a" . (:object ("y" . :true) ("x" . :false))))
      (parser-parsed "{\"b\":[3,2,1],\"a\":{\"y\":true,\"x\":false}}"))
  (is equal '(:array (:object) (:array) (:object ("" . "")) "" 0)
      (parser-parsed "[{},[],{\"\":\"\"},\"\",0]"))
  (let ((object (parse-json (parser-octets "{\"id\":7,\"gone\":null}"))))
    (true (json-object? object))
    (is equal '(7 t) (multiple-value-list (json-object-get object "id")))
    (is equal '(:null t) (multiple-value-list (json-object-get object "gone")))
    (is equal '(nil nil) (multiple-value-list (json-object-get object "missing")))))

(define-test an-array-comes-back-as-a-fresh-simple-vector
  (let ((first (parse-json (parser-octets "[1,[2],\"x\"]")))
        (second (parse-json (parser-octets "[1,[2],\"x\"]"))))
    (true (typep first 'simple-vector))
    (true (typep (aref first 1) 'simple-vector))
    (false (eq first second))
    (is equalp first second))
  (true (typep (parse-json (parser-octets "[]")) 'simple-vector)))

(define-test two-objects-may-share-member-names
  (is equal '(:array (:object ("a" . 1)) (:object ("a" . 2)))
      (parser-parsed "[{\"a\":1},{\"a\":2}]"))
  (is equal '(:object ("a" . (:object ("a" . (:object ("a" . 1))))))
      (parser-parsed "{\"a\":{\"a\":{\"a\":1}}}"))
  (is equal '(:object ("a" . 1) ("A" . 2))
      (parser-parsed "{\"a\":1,\"A\":2}"))
  (is equal 2 (length (rest (parser-parsed
                             (format nil "{\"~C\":1,\"e~C\":2}" (code-char #xe9) (code-char #x301)))))))

(define-test every-value-that-the-parser-returns-is-a-transport-value
  (dolist (text '("1" "\"x\"" "[1,{\"a\":[null,true]}]" "{\"a\":1.5e3}" "[[],{}]"))
    (true (json-value? (parse-json (parser-octets text))))))

;;; Refusals

(defparameter *parser-refusals*
  `((:empty . ("" " " ,(format nil " ~C~C~C " #\Tab #\Newline #\Return)))
    (:syntax . ("[1,]" "{\"a\":1,}" "[,1]" "[1,,2]" "{,}" "{\"a\":1 \"b\":2}" "[1 2]" "{} x" "1 2"
                "[1]]" "{}}" "]" "}" ":" "," "[1]," "[" "{" "[1" "[1," "{\"a\"" "{\"a\":" "{\"a\":1"
                "{\"a\":1," "\"abc" "\"abc\\" "tru" "nul" "fals" "True" "NULL" "'a'" "{a:1}" "{1:1}"
                "{\"a\" 1}" "{\"a\":}" "[1] // x" "// c" "/* c */ 1" "# c" "01" "[01]" "-01" "+1" "[+1]"
                "NaN" "[NaN]" "Infinity" "-Infinity" "[-Infinity]" "0x10" "1_000" "[.5]" "[1.]" "1.e2" "[1e]"
                "[1e+]" "[--1]" "-" "1.5.5" "1e5e5" "\"\\x\"" "\"\\u12\"" "\"\\uZZZZ\"" "\"\\u12G4\""
                "\"\\\"" "\"\\'\"" "[\"\\ud83d\\uZZZZ\"]"
                ,(format nil "[\"a~Cb\"]" #\Tab) ,(format nil "[\"a~Cb\"]" #\Newline)
                ,(format nil "[\"a~Cb\"]" (code-char 1)) ,(format nil "[\"a~Cb\"]" (code-char #x1f))
                ,(format nil "{\"a~Cb\":1}" #\Newline) ,(format nil "[1,~C2]" (code-char 11))
                ,(format nil "[1,~C2]" #\Page) ,(format nil "~C[1]" (code-char #xa0))
                ,(format nil "~C[1]" (code-char #xfeff)) ,(format nil "[1]~C" (code-char #x2028))
                ,(format nil "[~C]" (code-char #x0663)) ,(format nil "~C" (code-char 0))
                ,(format nil "[1]~C" (code-char 0)) ,(format nil "[~C1]" (code-char 0))
                ,(string #\Page) ,(format nil " ~C " (code-char 11)) ,(string (code-char #xa0))
                ,(string (code-char #x2003)) ,(format nil "~C~C" #\Space (code-char #xfeff))
                "\"\\u0041" "[\"a\" \"b\"]" "{\"a\":1}{\"a\":1}" "[1]true" "truefalse" "nullnull"
                "{\"a\":1,\"b\"}" "[\"a\":1]" "{\"a\",1}" "{\"a\":1:2}"))
    (:duplicate-member . ("{\"a\":1,\"a\":2}" "{\"a\":1,\"\\u0061\":2}" "{\"\\u0061\":1,\"a\":2}"
                          "{\"a\":1,\"b\":2,\"a\":3}" "{\"a\":1,\"a\":1}" "{\"a\":1,\"a\":1,\"a\":1}"
                          "{\"x\":{\"a\":1,\"a\":2}}" "[{\"a\":1},{\"b\":1,\"b\":1}]"
                          "{\"a\":{},\"a\":{}}" "{\"\":1,\"\":2}"
                          "{\"a\\n\":1,\"a\\u000a\":2}"
                          ,(format nil "{\"~C\":1,\"\\u00e9\":2}" (code-char #xe9))
                          "{\"\\ud83d\\ude00\":1,\"\\uD83D\\uDE00\":2}"
                          "{\"a\":1,\"b\":2,\"c\":3,\"d\":4,\"e\":5,\"f\":6,\"g\":7,\"h\":8,\"i\":9,\"a\":10}"))
    (:forbidden-character . ("[\"\\u0000\"]" "\"\\u0000\"" "[\"a\\u0000b\"]" "{\"\\u0000\":1}"
                             "{\"a\\u0000\":1}" "[\"\\ud800\"]" "[\"\\udbff\"]" "[\"\\udc00\"]"
                             "[\"\\udfff\"]" "[\"\\ud800\\ud800\"]" "[\"\\ud800\\u0041\"]"
                             "[\"\\ud800a\"]" "[\"\\ud800\\ue000\"]" "[\"\\udc00\\ud800\"]"
                             "[\"\\ud83d\\ude00\\ud83d\"]" "[\"\\ude00\\ud83d\\ude00\"]"
                             "[\"\\ud83d\\ude00\\ude00\"]" "{\"\\ud800\":1}" "{\"\\udc00\":1}"
                             "{\"k\":\"\\ud800\"}" "{\"k\":{\"j\":[\"x\\u0000\"]}}"))
    (:number-out-of-range . ("1e999" "-1e999" "[1e999]" "[-1e999]"
                             "1E+999" "1e400" "1.5e309" "[1e999,1]" "{\"a\":1e999}"
                             "1e999999999999" "-1e999999999999" "1e-999999999999" "1e99999999999999999999"
                             "[1e100000]" "[1e-100000]" "1e123456789"
                             "0e100000" "-0.0E+0100000" "0.000e-123456" "[0e100000]")))
  "Each reason and the documents PARSE-JSON must refuse with it.")

(define-test every-listed-document-is-refused-with-its-reason
  (dolist (entry *parser-refusals*)
    (dolist (text (rest entry))
      (is eq (first entry) (parser-refusal (parser-octets text))))))

(define-test a-refusal-is-a-json-malformed-and-nothing-else
  (dolist (entry *parser-refusals*)
    (dolist (text (rest entry))
      (let ((condition (handler-case (progn (parse-json (parser-octets text)) nil)
                         (error (condition) condition))))
        (is eq 'json-malformed (type-of condition))
        (is eq (first entry) (json-malformed-reason condition))))))

(define-test a-huge-exponent-is-refused-quickly
  (dolist (text '("1e999999999999" "[1e99999999]" "1e-99999999" "{\"a\":1E+9999999}"
                  "0e99999999" "0.000001e99999999" "0e100000" "-0.0E+0100000" "0.000e-123456"))
    (is eq :number-out-of-range (parser-timed-refusal 2 (parser-octets text)))))

;; The screening pass reads the text outside strings only.
(define-test exponent-like-text-inside-a-string-is-only-text
  (is equal '(:array "1e99999999" "x e99999999" "say \"e99999999")
      (parser-parsed "[\"1e99999999\",\"x e99999999\",\"say \\\"e99999999\"]"))
  (is equal '(:object ("e99999999" . "E+99999999") ("k" . 1))
      (parser-parsed "{\"e99999999\":\"E+99999999\",\"k\":1}"))
  (is equal '(:object ("e999999999" . "1e999999999"))
      (parser-parsed "{\"e999999999\":\"1e999999999\"}"))
  (is equal '(:array "back\\" 1) (parser-parsed "[\"back\\\\\",1]")))

;; Each of these is read right only when the pass knows that an escaped quote
;; does not end a string; a pass that gets it wrong hands Jzon the exponent,
;; which takes minutes. The deadline turns that into a failure.
(define-test a-string-that-ends-in-an-escaped-quote-or-backslash-is-skipped-right
  (is eq :number-out-of-range (parser-timed-refusal 2 (parser-octets "[\"back\\\\\",1e99999999]")))
  (is eq :number-out-of-range (parser-timed-refusal 2 (parser-octets "[\"a\\\"b\",1e99999999]")))
  (is eq :number-out-of-range (parser-timed-refusal 2 (parser-octets "[\"a\\\"\",12345678e99999999]")))
  (is eq :number-out-of-range (parser-timed-refusal 2 (parser-octets "[\"\\\\\\\"\",1e999999]")))
  (is equal '(:array "x\"" 1)
      (values-bounded 2 (lambda () (parser-parsed "[\"x\\\"\",1]"))))
  (is equal '(:array "x\"1e99999999" 1)
      (values-bounded 2 (lambda () (parser-parsed "[\"x\\\"1e99999999\",1]")))))

(define-test a-number-of-more-than-a-hundred-digits-is-refused-without-the-time-jzon-would-take
  (is eq :number-out-of-range
      (parser-timed-refusal 2 (parser-octets (make-string 300000 :initial-element #\7))))
  (is eq :number-out-of-range
      (parser-timed-refusal 2 (parser-octets (concatenate 'string "0." (make-string 300000 :initial-element #\7)))))
  (is eq :number-out-of-range
      (parser-timed-refusal 2 (parser-octets (concatenate 'string "[1," (make-string 300000 :initial-element #\7) "]"))))
  (is eq :number-out-of-range
      (parser-timed-refusal 2 (parser-octets (concatenate 'string "-" (make-string 300000 :initial-element #\7)))))
  (is eq :number-out-of-range
      (parser-timed-refusal 2 (parser-octets (concatenate 'string "{\"a\":1." (make-string 300000 :initial-element #\7)
                                                           "e5}")))))

(defun parser-digits (count)
  "A string of COUNT digits, none of them zero first."
  (let ((digits (make-string count :initial-element #\9)))
    (setf (char digits 0) #\1)
    digits))

(define-test a-number-is-refused-at-a-hundred-and-one-digits-and-not-before
  (let ((hundred (parser-digits 100)))
    (is eql (parse-integer hundred) (parse-json (parser-octets hundred)))
    (is eql (- (parse-integer hundred)) (parse-json (parser-octets (concatenate 'string "-" hundred))))
    (is eq :number-out-of-range (parser-refusal (parser-octets (parser-digits 101))))
    (is eq :number-out-of-range (parser-refusal (parser-octets (concatenate 'string "-" (parser-digits 101)))))
    (is eq :number-out-of-range
        (parser-refusal (parser-octets (concatenate 'string "[" (parser-digits 101) "]"))))
    (is eq :accepted (parser-refusal (parser-octets (concatenate 'string "0." (parser-digits 99)))))
    (is eq :number-out-of-range
        (parser-refusal (parser-octets (concatenate 'string "0." (parser-digits 100)))))
    (is eq :accepted (parser-refusal (parser-octets (concatenate 'string "-0." (parser-digits 99)))))
    (is eq :number-out-of-range
        (parser-refusal (parser-octets (concatenate 'string "-0." (parser-digits 100)))))
    (is eq :accepted (parser-refusal (parser-octets (concatenate 'string (parser-digits 60) "." (parser-digits 40)))))
    (is eq :number-out-of-range
        (parser-refusal (parser-octets (concatenate 'string (parser-digits 60) "." (parser-digits 41)))))
    (is eq :accepted (parser-refusal (parser-octets (concatenate 'string (parser-digits 100) "e5"))))
    (is eq :number-out-of-range
        (parser-refusal (parser-octets (concatenate 'string (parser-digits 101) "e5"))))
    (is eq :number-out-of-range
        (parser-refusal (parser-octets (concatenate 'string (parser-digits 101) "E-5"))))
    (is eq :number-out-of-range
        (parser-refusal (parser-octets (concatenate 'string "0000" (parser-digits 98)))))
    (is eq :syntax (parser-refusal (parser-octets (concatenate 'string "0" (parser-digits 98)))))
    (is eq :accepted (parser-refusal (parser-octets (concatenate 'string "1e" (make-string 100 :initial-element #\0)
                                                                 "5"))))
    (is eq :accepted
        (parser-refusal (parser-octets (format nil "{\"~A\":\"~A\"}" (parser-digits 300) (parser-digits 300)))))))

(define-test a-number-is-refused-when-its-exponent-has-more-than-five-digits-whatever-its-value
  (dolist (text '("0e100000" "-0.0E+0100000" "0.000e-123456" "1e100000" "1E-100000" "[0e999999]" "0e+000100000"))
    (is eq :number-out-of-range (parser-refusal (parser-octets text))))
  (is eql 0.0d0 (parse-json (parser-octets "0e99999")))
  (is eql 100000.0d0 (parse-json (parser-octets "1e+00000000005")))
  (is eql 0.0d0 (parse-json (parser-octets "0e-00000099999")))
  (is eql 0.0d0 (parse-json (parser-octets "0.000e-0")))
  (is eql 0.0d0 (parse-json (parser-octets "0E+0")))
  (is eql 0.0d0 (parse-json (parser-octets "0e000000000000000000000"))))

(define-test a-token-that-is-not-a-number-is-never-read-as-one
  (dolist (text '("true123456" "[false,1]E999999" "{\"k\":true}e000000123456" "tsurrogate"
                  "[fsurrogate]" "nullsurrogate" "{\"a\":tsurrogate}" "[null]e999999999" "[1]e5"
                  "nulle99999999" "truee99999999" "[true,false]e999999"))
    (is eq :syntax (parser-timed-refusal 2 (parser-octets text)))))

(define-test numbers-at-the-edge-of-the-format-are-accepted
  (is eql 1.7976931348623157d308 (parse-json (parser-octets "1.7976931348623157e308")))
  (is eql least-positive-double-float (parse-json (parser-octets "4.9406564584124654e-324")))
  (is eql 2.2250738585072014d-308 (parse-json (parser-octets "2.2250738585072014e-308")))
  (is eql 0.0d0 (parse-json (parser-octets "0e0")))
  (is eql 0.0d0 (parse-json (parser-octets "0e-5")))
  (is eql 1d99 (parse-json (parser-octets "1e99")))
  (is eql 1d-99 (parse-json (parser-octets "1e-99")))
  (is eql 1d-99 (parse-json (parser-octets "1.0e-99")))
  ;; Five significant exponent digits are fine; leading zeros do not count.
  (is eql 0.0d0 (parse-json (parser-octets "0e99999")))
  (is eql 0.0d0 (parse-json (parser-octets "0e-99999")))
  (is eql 100000.0d0 (parse-json (parser-octets "1e0000000005")))
  (is eql 100.0d0 (parse-json (parser-octets "1e+000000002")))
  (is eql 0.01d0 (parse-json (parser-octets "1e-0000000002"))))

(define-test the-text-of-a-string-or-name-that-is-fine-is-never-a-forbidden-character
  (is equal '(:array "😀" "\\u0000" "a")
      (parser-parsed "[\"😀\",\"\\\\u0000\",\"\\u0061\"]"))
  (is equal '(:object ("😀" . 1)) (parser-parsed "{\"\\ud83d\\ude00\":1}")))

;;; Escapes of a string

(defun parser-unicode-text (&rest codes)
  "The text of a one-element array holding a string of the characters with
CODES, written raw."
  (format nil "[\"~A\"]" (map 'string #'code-char codes)))

(define-test a-unicode-escape-needs-four-ascii-hexadecimal-digits
  ;; Jzon reads the digits with DIGIT-CHAR-P, which accepts digits of other scripts.
  (dolist (text (list (format nil "\"\\u~C~C~C~C\"" (code-char #xff10) (code-char #xff10)
                              (code-char #xff14) (code-char #xff11))
                      (format nil "\"\\u0~C22\"" (code-char #x06f4))
                      (format nil "\"\\uD~C40\\uDC00\"" (code-char #xff18))
                      (format nil "\"\\ud840\\u~C~C~C~C\"" (code-char #x0660) (code-char #x0660)
                              (code-char #x0660) (code-char #x0660))
                      (format nil "{\"\\u00~C1\":1}" (code-char #x0967))
                      (format nil "\"\\u004~C\"" (code-char #xff21))
                      "\"\\u004\"" "\"\\u 041\"" "\"\\u-041\"" "\"\\u+041\"" "\"\\u00 1\""
                      "\"\\u" "\"\\u0" "\"\\u004" "\"\\u004g\"" "\"\\ud83d\\ude0\"" "\"\\ud83d\\u"
                      "\"\\ud83d\\ude0g\"" "\"\\ud83d\\uZZZZ\"" "\"\\ud83d\\u12\""))
    (is eq :syntax (parser-refusal (parser-octets text))))
  (is string= "A" (parse-json (parser-octets "\"\\u0041\"")))
  (is string= "A" (parse-json (parser-octets "\"\\u0041\"")))
  (is string= (map 'string #'code-char '(#xabcd #xABCD #xaBcD))
      (parse-json (parser-octets "\"\\uabcd\\uABCD\\uaBcD\""))))

(defparameter *parser-surrogate-refusals*
  '("[\"\\ud800\"]" "[\"\\udbff\"]" "[\"\\udc00\"]" "[\"\\udfff\"]"
    "\"\\udc00abc\"" "\"\\ud800abc\"" "\"abc\\udc00\"" "\"abc\\ud800\"" "\"abc\\ud800 \""
    "\"\\\\\\ud83d\"" "\"\\\\\\udc00\"" "\"\\\\\\\\\\ud83d\"" "\"x\\\\\\ud83d\\ude00\\udc00\""
    "{\"\\ud800\":1}" "{\"a\\udc00\":1}" "{\"\\udc00\\ud800\":1}" "{\"\\ud83d\\ud83d\":1}"
    "[\"\\ud800\\ud800\"]" "[\"\\ud800\\udbff\"]" "[\"\\udbff\\ud800\"]"
    "[\"\\ud800\\n\"]" "[\"\\ud800\\\\\"]" "[\"\\ud800\\\"\"]" "[\"\\ud83d\\/\"]"
    "[\"\\ud800\\u0041\"]" "[\"\\ud800\\ue000\"]" "[\"\\ud800\\u0000\"]" "[\"\\ud800\\ud7ff\"]"
    "[\"\\ud800\\uffff\"]" "[\"\\ud83d\\ude00\\ud83d\"]" "[\"\\ude00\\ud83d\\ude00\"]"
    "[\"\\ud83d\\ude00\\ude00\"]" "[\"\\udc00\\ud800\"]" "[\"\\udc00\\ude00\"]" "[\"\\ude00\\ud83d\"]"
    "[\"\\ud83d\\ud83d\\ude00\"]" "[\"\\ud83d\\ude00\\ud83d\\ud83d\"]"
    "{\"k\":[\"\\udfff\"]}" "[{\"\\ud800\":1}]")
  "Documents with a surrogate escape that is not half of a well-formed pair.")

(define-test every-lone-or-mis-paired-surrogate-escape-is-a-forbidden-character
  (dolist (text *parser-surrogate-refusals*)
    (is eq :forbidden-character (parser-refusal (parser-octets text)))))

(define-test an-escaped-surrogate-pair-is-accepted-wherever-a-string-stands
  (is equal '(:array "😀") (parser-parsed "[\"\\ud83d\\ude00\"]"))
  (is equal '(:object ("😀x" . "y😀")) (parser-parsed "{\"\\ud83d\\ude00x\":\"y\\uD83D\\uDE00\"}"))
  (is equal '(:array "😀😀" "a😀b") (parser-parsed "[\"\\ud83d\\ude00\\ud83d\\ude00\",\"a\\ud83d\\ude00b\"]"))
  (is equal '(:array "\\😀") (parser-parsed "[\"\\\\\\ud83d\\ude00\"]"))
  (is equal '(:array "\\ud83d\\ude00" "😀") (parser-parsed "[\"\\\\ud83d\\\\ude00\",\"\\ud83d\\ude00\"]")))

(define-test a-raw-surrogate-code-point-cannot-be-in-the-octets-and-a-lone-escape-is-the-only-way
  (is eq :invalid-utf-8 (parser-refusal (parser-bytes 34 #xed #xa0 #x80 34)))
  (is eq :forbidden-character (parser-refusal (parser-octets "\"\\ud800\""))))

(define-test the-text-after-a-refused-escape-does-not-matter
  ;; The screening pass stops at the first fault, so a later bad number or bad
  ;; escape does not change the reason.
  (is eq :forbidden-character (parser-refusal (parser-octets "[\"\\u0000\",1e99999999]")))
  (is eq :forbidden-character (parser-refusal (parser-octets "[\"\\ud800\",\"\\uZZZZ\"]")))
  (is eq :syntax (parser-refusal (parser-octets "[\"\\uZZZZ\",\"\\u0000\"]")))
  (is eq :number-out-of-range (parser-refusal (parser-octets "[1e99999999,\"\\u0000\"]"))))

;;; Floating point

(defun parser-float-results ()
  "The results of the floating-point cases, as a list that does not change
with the machine."
  (list (parser-refusal (parser-octets "1e-999"))
        (parser-refusal (parser-octets "-1e-999"))
        (parse-json (parser-octets "5e-324"))
        (parse-json (parser-octets "-5e-324"))
        (parser-refusal (parser-octets "1e-400"))
        (parser-refusal (parser-octets "0.1e-324"))
        (parse-json (parser-octets "2.2250738585072014e-308"))
        (parse-json (parser-octets "1.7976931348623157e308"))
        (parser-refusal (parser-octets "1e999"))
        (parser-refusal (parser-octets "-1e999"))
        (parser-refusal (parser-octets "1e400"))
        (parser-refusal (parser-octets "[1e309]"))
        (parser-refusal (parser-octets "1.7976931348623159e308"))
        (parse-json (parser-octets "0.1"))
        (parse-json (parser-octets "1e2"))))

(defparameter *parser-float-expected*
  (list :number-out-of-range :number-out-of-range
        least-positive-double-float least-negative-double-float
        :number-out-of-range :number-out-of-range
        2.2250738585072014d-308 most-positive-double-float
        :number-out-of-range :number-out-of-range :number-out-of-range :number-out-of-range
        :number-out-of-range 0.1d0 100d0)
  "What PARSER-FLOAT-RESULTS answers.")

(define-test a-number-no-double-float-can-hold-is-refused-and-a-denormal-is-read
  (is equal *parser-float-expected* (parser-float-results))
  (is eql least-positive-double-float (parse-json (parser-octets "5e-324")))
  (let ((denormal (parse-json (parser-octets "1e-310"))))
    (true (typep denormal 'double-float))
    (true (< 0 denormal least-positive-normalized-double-float)))
  ;; A zero is a zero whatever its exponent, within the five digits.
  (is equal '(:array 1.5d0 -0d0)
      (parser-plain (parse-json (parser-octets "[1.5,-0.000e-99999]"))))
  (dolist (text '("1e999" "-1e999" "1e400" "[1e999]" "{\"a\":-1e400}"
                  "1e-999" "-1e-999" "[1e-400]" "{\"a\":0.1e-324}"))
    (is eq :number-out-of-range (parser-refusal (parser-octets text)))))

(defun parser-with-traps (enabled thunk)
  "The value of THUNK with the floating-point traps ENABLED, exactly those,
and the caller's modes restored afterwards."
  (let ((saved (sb-int:get-floating-point-modes)))
    (unwind-protect
         (progn (sb-int:set-floating-point-modes :traps enabled)
                (funcall thunk))
      (apply #'sb-int:set-floating-point-modes saved))))

(define-test the-result-does-not-depend-on-the-floating-point-traps-of-the-caller
  (let ((default (parser-float-results)))
    (is equal *parser-float-expected* default)
    (is equal default (sb-int:with-float-traps-masked (:overflow :underflow :inexact :invalid :divide-by-zero)
                        (parser-float-results)))
    (is equal default (parser-with-traps '(:overflow :underflow :invalid :divide-by-zero)
                                         #'parser-float-results))
    (is equal default (parser-with-traps '(:overflow :invalid) #'parser-float-results))
    (is equal default (parser-with-traps '(:underflow) #'parser-float-results))
    (is equal default (parser-with-traps '() #'parser-float-results))
    ;; Jzon rounds a denormal with an operation that is inexact: a caller that
    ;; traps it would see the condition if the parser did not mask it.
    (is equal default (parser-with-traps '(:inexact) #'parser-float-results))
    (is equal default (parser-with-traps '(:inexact :underflow :overflow :invalid :divide-by-zero)
                                         #'parser-float-results))))

;;; Names

(define-test member-names-are-not-shared-between-objects
  ;; Jzon pools keys in an EQUAL hash table that a client can flood.
  (let* ((value (parse-json (parser-octets "[{\"same\":1},{\"same\":2},{\"same\":3}]")))
         (names (map 'list (lambda (object) (car (first (json-object-members object)))) value)))
    (is equal '("same" "same" "same") names)
    (false (eq (first names) (second names)))
    (false (eq (second names) (third names)))))

(define-test a-json-malformed-made-without-a-reason-still-reports
  (is string= "The JSON document is malformed (unspecified)."
      (princ-to-string (make-condition 'json-malformed)))
  (is eq :unspecified (json-malformed-reason (make-condition 'json-malformed))))

;;; UTF-8

(defparameter *parser-bad-utf-8*
  (list (list #xc3 #x28) (list #xc0 #xaf) (list #xc0 #x80) (list #xc1 #xbf)
        (list #xe0 #x80 #xaf) (list #xe0 #x9f #xbf) (list #xf0 #x80 #x80 #xaf)
        (list #xf0 #x8f #xbf #xbf) (list #xed #xa0 #x80) (list #xed #xaf #xbf)
        (list #xed #xb0 #x80) (list #xed #xbf #xbf) (list #xed #xa0 #x80 #xed #xb0 #x80)
        (list #xe2 #x82) (list #xe2 #x82 #x22) (list #xf0 #x9f #x98) (list #xf0 #x9f)
        (list #xc3) (list #xf4 #x90 #x80 #x80) (list #xf7 #xbf #xbf #xbf) (list #xf5 #x80 #x80 #x80)
        (list #xf8 #x88 #x80 #x80 #x80) (list #xfc #x84 #x80 #x80 #x80 #x80)
        (list #xff) (list #xfe) (list #xfe #xff) (list #x80) (list #xbf) (list #x80 #x80)
        (list #xc3 #xc3) (list #xe2 #x28 #xa1) (list #xe2 #x82 #x28) (list #xf0 #x28 #x8c #xbc)
        (list #xf0 #x90 #x28 #xbc) (list #xf0 #x28 #x8c #x28) (list #xc2 #x41))
  "Octet sequences that are not well-formed UTF-8.")

(define-test every-malformed-utf-8-sequence-is-refused-wherever-it-stands
  (dolist (bad *parser-bad-utf-8*)
    (is eq :invalid-utf-8 (parser-refusal (parser-join "[\"" bad "\"]")))
    (is eq :invalid-utf-8 (parser-refusal (parser-join "{\"" bad "\":1}")))
    (is eq :invalid-utf-8 (parser-refusal (parser-join "[1," bad "]")))
    (is eq :invalid-utf-8 (parser-refusal (parser-join bad)))
    (is eq :invalid-utf-8 (parser-refusal (parser-join "[1]" bad)))
    (is eq :invalid-utf-8 (parser-refusal (parser-join "\"" bad)))
    (is eq :invalid-utf-8 (parser-refusal (parser-join "[1,," bad)))
    (is eq :invalid-utf-8 (parser-refusal (parser-join "{\"a\":1,\"a\":2}" bad)))
    (is eq :invalid-utf-8 (parser-refusal (parser-join "[\"\\u0000\"" bad)))))

(define-test no-replacement-character-is-ever-substituted
  (dolist (bad *parser-bad-utf-8*)
    (is eq :invalid-utf-8 (parser-refusal (parser-join "\"x" bad "y\""))))
  (is string= (string (code-char #xfffd))
      (parse-json (parser-join "\"" '(#xef #xbf #xbd) "\""))))

(define-test a-byte-order-mark-is-a-syntax-error-and-not-ignored
  (is eq :syntax (parser-refusal (parser-bytes #xef #xbb #xbf 91 93)))
  (is eq :syntax (parser-refusal (parser-bytes #xef #xbb #xbf)))
  (is eq :syntax (parser-refusal (parser-bytes 32 #xef #xbb #xbf 91 93)))
  (is equal '(:array (:array)) (parser-plain (parse-json (parser-bytes 91 91 93 93))))
  (is string= (string (code-char #xfeff))
      (parse-json (parser-bytes 34 #xef #xbb #xbf 34))))

(define-test the-reason-for-a-document-wrong-in-two-ways-is-utf-8-when-the-octets-are-not
  (is eq :invalid-utf-8 (parser-refusal (parser-join "{\"a\":1,\"a\":2,]" '(#xff))))
  (is eq :invalid-utf-8 (parser-refusal (parser-join (parser-nested 100 :array) '(#xc0 #xaf))))
  (is eq :invalid-utf-8 (parser-refusal (parser-join "[1e999," '(#x80)))))

;;; Depth

(define-test the-depth-limit-is-sixty-four
  (is = 64 +json-max-depth+))

(define-test sixty-four-levels-are-accepted-and-sixty-five-refused
  (dolist (kind '(:array :object :mixed))
    (is eq :accepted (parser-refusal (parser-octets (parser-nested 64 kind))))
    (is eq :too-deep (parser-refusal (parser-octets (parser-nested 65 kind))))
    (is eq :accepted (parser-refusal (parser-octets (parser-nested 63 kind))))
    (is eq :too-deep (parser-refusal (parser-octets (parser-nested 66 kind))))))

(define-test the-depth-of-a-scalar-is-zero-and-of-an-empty-container-one
  (is eq :accepted (parser-refusal (parser-octets "1")))
  (is eq :accepted (parser-refusal (parser-octets "[]")))
  (is eq :accepted (parser-refusal (parser-octets "{}")))
  (is eq :accepted (parser-refusal (parser-octets (parser-nested 1 :array))))
  (is equal '(:array (:array)) (parser-plain (parse-json (parser-octets (parser-nested 2 :array))))))

(define-test deep-siblings-do-not-add-up
  ;; Depth is nesting, not the count of containers.
  (let ((many (format nil "[~{~A~^,~}]"
                      (make-list 200 :initial-element (parser-nested 63 :array)))))
    (is eq :accepted (parser-refusal (parser-octets many))))
  (is eq :too-deep
      (parser-refusal (parser-octets (format nil "[~A,~A]" (parser-nested 64 :array)
                                             (parser-nested 63 :array)))))
  (is eq :too-deep
      (parser-refusal (parser-octets (format nil "{\"a\":~A,\"b\":[~A]}" (parser-nested 10 :array)
                                             (parser-nested 63 :array))))))

(define-test the-sixty-fifth-opening-bracket-is-refused-without-reading-further
  ;; Nothing after it is read: not the end of the input, not bad UTF-8.
  (is eq :too-deep (parser-refusal (parser-octets (make-string 65 :initial-element #\[))))
  (is eq :too-deep (parser-refusal (parser-octets (format nil "~A}" (make-string 65 :initial-element #\[)))))
  (is eq :too-deep (parser-refusal (parser-join (make-string 65 :initial-element #\[) '(#x20 #x2c #x5d))))
  (is eq :too-deep (parser-refusal (parser-octets (parser-nested 65 :object))))
  (is eq :too-deep
      (parser-refusal (parser-octets (format nil "~A\"\\\\\"" (make-string 65 :initial-element #\[))))))

(define-test a-hundred-thousand-brackets-are-too-deep-and-do-not-exhaust-the-stack
  (let ((opening (make-string 100000 :initial-element #\[)))
    (is eq :too-deep (parser-timed-refusal 5 (parser-octets opening)))
    (is eq :too-deep (parser-timed-refusal 5 (parser-octets (concatenate 'string opening
                                                                          (make-string 100000 :initial-element #\])))))
    (is eq :syntax (parser-timed-refusal 5 (parser-octets (make-string 100000 :initial-element #\{))))
    (is eq :too-deep
        (parser-timed-refusal 5 (parser-octets
                                 (with-output-to-string (stream)
                                   (dotimes (index 100000) (write-string "{\"a\":" stream))))))))

;;; Duplicate members and many members

(define-test an-object-of-many-members-is-read-in-a-short-time
  (let* ((size 30000)
         (text (with-output-to-string (stream)
                 (write-char #\{ stream)
                 (dotimes (index size)
                   (format stream "~:[~;,~]\"member-~D\":~D" (plusp index) index index))
                 (write-char #\} stream)))
         (start (get-internal-real-time))
         (object (parse-json (parser-octets text))))
    (is = size (json-object-count object))
    (is equal '(29999 t) (multiple-value-list (json-object-get object "member-29999")))
    (is equal '("member-0" "member-1" "member-2")
        (subseq (mapcar #'car (json-object-members object)) 0 3))
    (is eq :duplicate-member
        (parser-refusal (parser-octets (format nil "~A,\"member-7\":0}"
                                               (subseq text 0 (1- (length text)))))))
    (true (< (/ (- (get-internal-real-time) start) internal-time-units-per-second) 10))))

(define-test an-array-of-many-elements-is-read-without-deep-recursion
  (let ((array (parse-json (parser-octets
                            (with-output-to-string (stream)
                              (write-char #\[ stream)
                              (dotimes (index 500000)
                                (write-string (if (zerop index) "0" ",0") stream))
                              (write-char #\] stream))))))
    (is = 500000 (length array))
    (is eql 0 (aref array 499999))))

(define-test a-string-or-name-of-more-than-a-million-characters-is-accepted
  (let ((long (make-string 1100000 :initial-element #\a)))
    (let ((value (parse-json (parser-octets (format nil "[\"~A\"]" long)))))
      (is = 1100000 (length (aref value 0)))
      (true (string= long (aref value 0))))
    (let* ((object (parse-json (parser-octets (format nil "{\"~A\":1}" long))))
           (members (json-object-members object)))
      (is = 1 (length members))
      (is = 1100000 (length (car (first members))))
      (is equal '(1 t) (multiple-value-list (json-object-get object long))))))

;;; No input in a report

(defparameter *parser-marker* "SECRET-MARKER-xyzzy"
  "A string that appears in each document of the report tests.")

(define-test no-refusal-quotes-the-input
  (dolist (entry (list
                  (cons :syntax (parser-octets (format nil "{\"~A\":[1,}" *parser-marker*)))
                  (cons :syntax (parser-octets (format nil "[\"~A\" x]" *parser-marker*)))
                  (cons :syntax (parser-octets (format nil "[\"~A\\x\"]" *parser-marker*)))
                  (cons :duplicate-member
                        (parser-octets (format nil "{\"~A\":1,\"~A\":2}" *parser-marker* *parser-marker*)))
                  (cons :duplicate-member
                        (parser-octets (format nil "{\"k\":\"~A\",\"k\":\"~A\"}" *parser-marker* *parser-marker*)))
                  (cons :forbidden-character
                        (parser-octets (format nil "[\"~A\\u0000\"]" *parser-marker*)))
                  (cons :forbidden-character
                        (parser-octets (format nil "{\"~A\\ud800\":1}" *parser-marker*)))
                  (cons :forbidden-character
                        (parser-octets (format nil "[\"~A\\ud800 x\"]" *parser-marker*)))
                  (cons :number-out-of-range
                        (parser-octets (format nil "{\"~A\":1e999}" *parser-marker*)))
                  (cons :too-deep
                        (parser-octets (format nil "~A\"~A\"" (make-string 70 :initial-element #\[)
                                               *parser-marker*)))
                  (cons :invalid-utf-8 (parser-join "{\"" *parser-marker* "\":\"" '(#xff) "\"}"))
                  (cons :empty (parser-octets "  "))))
    (let ((condition (parser-condition (rest entry))))
      (is eq 'json-malformed (type-of condition))
      (is eq (first entry) (json-malformed-reason condition))
      (dolist (text (list (princ-to-string condition) (prin1-to-string condition)
                          (format nil "~S" condition) (format nil "~A" condition)
                          (with-output-to-string (stream) (describe condition stream))))
        (false (search "SECRET" text))
        (false (search "xyzzy" text))
        (false (search "MARKER" text))))))

(define-test the-report-of-a-refusal-names-only-its-reason
  (is string= "The JSON document is malformed (duplicate-member)."
      (princ-to-string (parser-condition (parser-octets "{\"a\":1,\"a\":2}"))))
  (is string= "The JSON document is malformed (empty)."
      (princ-to-string (parser-condition (parser-octets "")))))

;;; The argument

(define-test octets-of-another-type-are-a-type-error
  (fail (parse-json nil) 'type-error)
  (fail (parse-json '(91 93)) 'type-error)
  (fail (parse-json "[]") 'type-error)
  (fail (parse-json 5) 'type-error)
  (fail (parse-json :octets) 'type-error)
  (fail (parse-json (vector 91 93)) 'type-error)
  (fail (parse-json (make-array 2 :element-type '(unsigned-byte 16) :initial-contents '(91 93)))
        'type-error)
  (fail (parse-json (make-array 2 :element-type '(signed-byte 8) :initial-contents '(91 93)))
        'type-error)
  (fail (parse-json (make-array 2 :element-type 'bit :initial-element 1)) 'type-error)
  (fail (parse-json (make-array '(2 2) :element-type '(unsigned-byte 8) :initial-element 91))
        'type-error))

(define-test any-vector-of-octets-is-read-and-is-not-changed
  (let* ((text "{\"a\":[1,\"é\"]}")
         (plain (parser-octets text))
         (adjustable (make-array (length plain) :element-type '(unsigned-byte 8) :adjustable t
                                                :initial-contents plain))
         (padded (make-array (+ 6 (length plain)) :element-type '(unsigned-byte 8) :fill-pointer (length plain)
                                                  :initial-element 120))
         (store (make-array (+ 4 (length plain)) :element-type '(unsigned-byte 8) :initial-element 32))
         (displaced (make-array (length plain) :element-type '(unsigned-byte 8)
                                               :displaced-to store :displaced-index-offset 2))
         (expected '(:object ("a" . (:array 1 "é")))))
    (replace padded plain)
    (replace store plain :start1 2)
    (dolist (octets (list plain adjustable padded displaced
                          (make-array (length plain) :element-type '(unsigned-byte 8)
                                                     :initial-contents plain :adjustable t
                                                     :fill-pointer t)))
      (let ((before (copy-seq octets)))
        (is equal expected (parser-plain (parse-json octets)))
        (is equalp before octets)))
    (is = 6 (- (array-total-size padded) (length padded)))))

(define-test only-the-active-part-of-a-vector-with-a-fill-pointer-counts
  (let ((octets (make-array 12 :element-type '(unsigned-byte 8) :fill-pointer 3)))
    (replace octets (parser-octets "[1]garbage!!"))
    (is equal '(:array 1) (parser-plain (parse-json octets)))
    (setf (fill-pointer octets) 4)
    (is eq :syntax (parser-refusal octets))
    (setf (fill-pointer octets) 0)
    (is eq :empty (parser-refusal octets))
    (setf (fill-pointer octets) 2)
    (is eq :syntax (parser-refusal octets))))

(define-test the-octets-after-a-displaced-start-are-the-document
  (let* ((store (parser-octets "garbage[1,2]"))
         (displaced (make-array 5 :element-type '(unsigned-byte 8) :displaced-to store
                                  :displaced-index-offset 6)))
    (is equal '(:array 1 2) (parser-plain (parse-json (parser-bytes 91 49 44 50 93))))
    (is eq :syntax (parser-refusal displaced))
    (is equal "e[1,2" (map 'string #'code-char displaced))))

;;; Properties

(defun parser-document (seed)
  "The octets of a document, and its value, drawn from SEED: the value is a
random transport value, and the octets are what WRITE-JSON makes of it."
  (let* ((source (konbini.lib.test-support:make-random-source seed))
         (tally (make-hash-table :test 'equal))
         (value (values-random-value source 4 tally)))
    (values (parser-octets (write-json value)) value tally)))

(defun parser-random-octets (source)
  "Random octets: a mix of JSON-looking tokens and raw bytes."
  (let ((tokens (vector "[" "]" "{" "}" "," ":" "\"" "\\" "\\u" "ud800" "\\ud83d" "e" "E" "-" "+" "."
                        "0" "1" "9" "true" "null" "false" "\"a\"" " " "/" "*" "x" "\\u0000" "1e999"
                        "00"))
        (parts '()))
    (dotimes (index (konbini.lib.test-support:draw-below source 30))
      (push (if (zerop (konbini.lib.test-support:draw-below source 3))
                (list (konbini.lib.test-support:draw-below source 256))
                (parser-octets (konbini.lib.test-support:draw-choice source tokens)))
            parts))
    (parser-join-parts (nreverse parts))))

(defun parser-mutation (octets source)
  "A copy of OCTETS changed in one random way."
  (flet ((draw (limit) (konbini.lib.test-support:draw-below source limit)))
    (let* ((size (length octets))
           (at (if (zerop size) 0 (draw size)))
           (byte (draw 256)))
      (case (draw 7)
        (0 (let ((copy (copy-seq octets)))
             (unless (zerop size) (setf (aref copy at) byte))
             copy))
        (1 (parser-join (subseq octets 0 at) (list byte) (subseq octets at)))
        (2 (parser-join (subseq octets 0 at) (subseq octets (min size (1+ at)))))
        (3 (subseq octets 0 at))
        (4 (parser-join (subseq octets 0 at) (subseq octets (min size (+ at (draw 5)))
                                                     size)
                        (subseq octets at (min size (+ at (draw 8))))))
        (5 (parser-join (subseq octets 0 at)
                        (aref #("\\u0000" "\\ud800" "\\udc00" "1e999" "\\u0061" "\\ud83d\\ude00" "\"")
                              (draw 7))
                        (subseq octets at)))
        (t (let ((copy (copy-seq octets)))
             (unless (zerop size) (setf (aref copy at) (aref #(0 34 92 91 93 123 125 44 58 255 192 128 237)
                                                             (draw 13))))
             copy))))))

(defun parser-outcome (octets)
  "What PARSE-JSON does with OCTETS: :VALUE for a transport value, the
reason for a JSON-MALFORMED, and :OTHER for anything else, including a value
that is no transport value. Any other condition is not caught here, so that
the property reports it."
  (handler-case (if (json-value? (parse-json octets)) :value :other)
    (json-malformed (condition) (json-malformed-reason condition))))

(define-test parse-json-signals-nothing-but-json-malformed-for-random-octets
  (let ((outcomes (make-hash-table :test 'equal)))
    (true (check-property
           "random octets are a value or json-malformed"
           (gen-integer 0 (expt 2 48))
           (lambda (seed)
             (let ((outcome (parser-outcome
                             (parser-random-octets (konbini.lib.test-support:make-random-source seed)))))
               (incf (gethash outcome outcomes 0))
               (not (eq outcome :other))))
           :cases 600))
    (true (plusp (gethash :value outcomes 0)))
    (true (plusp (gethash :syntax outcomes 0)))
    (true (plusp (gethash :invalid-utf-8 outcomes 0)))
    (true (plusp (gethash :empty outcomes 0)))
    (false (gethash :other outcomes))))

(define-test parse-json-signals-nothing-but-json-malformed-for-mutated-documents
  (let ((outcomes (make-hash-table :test 'equal)))
    (true (check-property
           "mutated documents are a value or json-malformed"
           (gen-integer 0 (expt 2 48))
           (lambda (seed)
             (let* ((source (konbini.lib.test-support:make-random-source (+ seed 7)))
                    (octets (parser-document seed))
                    (outcome (parser-outcome (parser-mutation octets source))))
               (incf (gethash outcome outcomes 0))
               (not (eq outcome :other))))
           :cases 800))
    (true (plusp (gethash :value outcomes 0)))
    (true (plusp (gethash :syntax outcomes 0)))
    (true (plusp (gethash :invalid-utf-8 outcomes 0)))
    (false (gethash :other outcomes))))

(define-test documents-written-from-random-values-read-back-as-those-values
  (let ((tally (make-hash-table :test 'equal)))
    (true (check-property
           "a written document parses to its value"
           (gen-integer 0 (expt 2 48))
           (lambda (seed)
             (multiple-value-bind (octets value kinds) (parser-document seed)
               (maphash (lambda (kind count) (incf (gethash kind tally 0) count)) kinds)
               (equal (parser-plain value) (parser-plain (parse-json octets)))))
           :cases 300))
    (dolist (kind '(:object :array :empty-object :empty-array :true :false :null :integer :bignum
                    :double :ascii-string :non-ascii-string :empty-string))
      (true (plusp (gethash kind tally 0))))))
