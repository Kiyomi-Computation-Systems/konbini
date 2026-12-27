(in-package #:konbini.lib.openapi.tests)

;;;; The strict source reader (ADR 0008, "Source layout and fragment
;;;; profile"; Phase 2 plan, WP16).

(defun source-plain (value)
  "VALUE as plain lists, so that EQUAL can compare it."
  (cond ((json-object? value)
         (list* :object (mapcar (lambda (member) (cons (car member) (source-plain (cdr member))))
                                (json-object-members value))))
        ((json-array? value) (list* :array (map 'list #'source-plain value)))
        (t value)))

(defun source-read (text)
  "The plain form of the value READ-SOURCE gives for TEXT, a string or octets."
  (source-plain (read-source text)))

(defun source-refusal (text)
  "(REASON LINE COLUMN) of the refusal of TEXT, or :ACCEPTED."
  (handler-case (progn (read-source text) :accepted)
    (source-refused (condition)
      (list (source-refused-reason condition)
            (source-refused-line condition)
            (source-refused-column condition)))))

(defun source-reason (text)
  "The reason TEXT is refused with, or :ACCEPTED."
  (let ((refusal (source-refusal text)))
    (if (consp refusal) (first refusal) refusal)))

(defun source-octets (&rest parts)
  "The octets of PARTS, each a string or an octet."
  (coerce (mapcan (lambda (part)
                    (if (stringp part)
                        (coerce (sb-ext:string-to-octets part :external-format :utf-8) 'list)
                        (list part)))
                  parts)
          '(vector (unsigned-byte 8))))

(defun source-lines (&rest lines)
  "LINES, each ended with a line feed, as one string."
  (format nil "~{~A~%~}" lines))

(defun source-scalar (text)
  "The value READ-SOURCE gives the member v of the source \"v: TEXT\"."
  (nth-value 0 (json-object-get (read-source (concatenate 'string "v: " text)) "v")))

;;; The checks the plan and ADR 0008 name, each with its position.

(define-test a-source-with-two-equal-members-is-refused
  (is equal '(:duplicate-key 2 1) (source-refusal (source-lines "a: 1" "a: 2")))
  (is equal '(:duplicate-key 3 1) (source-refusal (source-lines "a: 1" "b: 2" "a: 3")))
  (is equal '(:duplicate-key 2 1) (source-refusal (source-lines "a: 1" "\"a\": 2")))
  (is equal '(:duplicate-key 2 1) (source-refusal (source-lines "'a': 1" "a: 2")))
  (is equal '(:duplicate-key 1 8) (source-refusal "{a: 1, a: 2}"))
  (is eq :duplicate-key (source-reason (source-lines "x:" "  y: 1" "  y: 2")))
  (is eq :accepted (source-reason (source-lines "A: 1" "a: 2")))
  (is eq :accepted (source-reason (source-lines "x: {a: 1}" "y: {a: 1}"))))

(define-test an-anchor-is-refused
  (is equal '(:anchor 1 4) (source-refusal "a: &x 1"))
  (is equal '(:anchor 1 4) (source-refusal "a: &x [1]"))
  (is equal '(:anchor 1 4) (source-refusal "a: &x {b: 1}"))
  (is equal '(:anchor 1 1) (source-refusal "&x a: 1")))

(define-test an-anchor-on-the-second-key-of-a-mapping-is-refused
  (is equal '(:anchor 2 1) (source-refusal (source-lines "a: 1" "&x b: 2"))))

(define-test an-alias-is-refused
  (is equal '(:alias 1 4) (source-refusal "a: *x"))
  (is equal '(:alias 2 3) (source-refusal (source-lines "a:" "- *x")))
  (is eq :alias (source-reason "{*x : 1}")))

(define-test a-tag-is-refused
  (dolist (text '("a: !!str 1" "a: !custom x" "a: !<tag:yaml.org,2002:str> x" "a: ! x"
                  "a: !!seq [1]" "a: !!map {}" "a: !x" "a: !!binary aGk="))
    (is eq :tag (source-reason text) "~A" text))
  (is equal '(:tag 1 4) (source-refusal "a: !!str 1"))
  (is equal '(:tag 2 1) (source-refusal (source-lines "a: 1" "!!str b: 2")))
  (is equal '(:tag 1 1) (source-refusal "!!map {a: 1}")))

(define-test a-plain-merge-key-is-refused-and-a-quoted-one-is-an-ordinary-key
  (is equal '(:merge-key 2 1) (source-refusal (source-lines "a: 1" "<<: {b: 1}")))
  (is eq :merge-key (source-reason "x: {<<: 1}"))
  (is equal '(:object ("<<" . 1)) (source-read "\"<<\": 1"))
  (is equal '(:object ("<<" . 1)) (source-read "'<<': 1"))
  (is equal '(:object ("v" . "<<")) (source-read "v: <<")))

(define-test a-second-document-is-refused
  (is equal '(:second-document 2 1) (source-refusal (source-lines "a: 1" "---" "b: 2")))
  (is equal '(:second-document 2 1) (source-refusal (source-lines "a: 1" "---")))
  (is equal '(:second-document 3 1) (source-refusal (source-lines "a: 1" "..." "---" "b: 2")))
  ;; libyaml wants a --- to begin the next document
  (is equal '(:syntax 3 1) (source-refusal (source-lines "a: 1" "..." "b: 2")))
  (is eq :accepted (source-reason (source-lines "a: 1" "...")))
  (is eq :accepted (source-reason (source-lines "---" "a: 1"))))

(define-test a-directive-is-refused
  (is equal '(:directive 1 1) (source-refusal (source-lines "%YAML 1.1" "---" "a: 1")))
  (is equal '(:directive 1 1)
      (source-refusal (source-lines "%TAG !e! tag:example.org,2000:" "---" "a: 1"))))

(define-test a-key-that-is-not-a-scalar-is-refused
  (is equal '(:key-not-scalar 1 3) (source-refusal (source-lines "? [a]" ": 1")))
  (is equal '(:key-not-scalar 1 2) (source-refusal "{{a: 1}: 2}"))
  (is equal '(:key-not-scalar 2 3) (source-refusal (source-lines "a: 1" "? {b: 1}" ": 2"))))

(define-test a-key-that-reads-as-no-string-is-refused
  ;; ADR 0008: response status keys are quoted strings, and the values are
  ;; those of JSON, where a name is a string.
  (is equal '(:key-not-a-string 1 1) (source-refusal "200: x"))
  (dolist (text '("true: 1" "false: 1" "null: 1" "1.5: 1" "-3: 1" "{200: 1}"))
    (is eq :key-not-a-string (source-reason text) "~A" text))
  (is equal '(:object ("200" . "x")) (source-read "\"200\": x"))
  (dolist (key '("yes" "012" "True" "~" "default"))
    (is equal (list :object (cons key 1)) (source-read (format nil "~A: 1" key)) "~A" key)))

(define-test a-source-with-no-document-is-refused
  (is equal '(:empty 1 1) (source-refusal ""))
  (dolist (text (list "   " (source-lines "# only a comment") (string #\Newline)))
    (is eq :empty (source-reason text) "~S" text))
  (is eq :syntax (source-reason "...")))

(define-test a-root-that-is-no-mapping-is-refused
  (is equal '(:root-not-mapping 1 1) (source-refusal "1"))
  (dolist (text '("[a]" "- a" "---" "\"a\"" "true" "--- |
  x"))
    (is eq :root-not-mapping (source-reason text) "~S" text)))

(define-test nesting-deeper-than-the-cap-is-refused
  (is = 64 +source-max-depth+)
  (flet ((nested (depth)
           (concatenate 'string "a: " (make-string (1- depth) :initial-element #\[)
                        (make-string (1- depth) :initial-element #\])))
         (maps (depth)
           (with-output-to-string (out)
             (dotimes (i depth) (write-string "{a: " out))
             (write-string "1" out)
             (dotimes (i depth) (write-string "}" out)))))
    (is eq :accepted (source-reason (nested 64)))
    (is equal '(:too-deep 1 67) (source-refusal (nested 65)))
    (is eq :accepted (source-reason (maps 64)))
    (is equal '(:too-deep 1 257) (source-refusal (maps 65)))
    ;; many containers beside each other are no deeper than one of them
    (is eq :accepted (source-reason (format nil "a: [~{~A~^, ~}]" (make-list 200 :initial-element "[]"))))
    (is eq :accepted (source-reason (format nil "a: [~{~A~^, ~}]" (make-list 200 :initial-element "{}"))))
    (is eq :accepted (source-reason (format nil "~{k~D: {a: [1]}~%~}"
                                            (let ((keys '()))
                                              (dotimes (index 200 keys)
                                                (push index keys))))))
    ;; a value far beyond the cap costs no more than the cap
    (is eq :too-deep
        (source-reason (concatenate 'string "a: " (make-string 100000 :initial-element #\[))))))

(define-test a-source-longer-than-the-cap-is-refused
  (is = 1048576 +source-max-octets+)
  (flet ((sized (octets)
           (let ((text (make-string octets :initial-element #\x)))
             (replace text "a: 1 #")
             text)))
    (is eq :accepted (source-reason (sized +source-max-octets+)))
    (is equal '(:too-long 1 1) (source-refusal (sized (1+ +source-max-octets+))))
    (is eq :too-long (source-reason (source-octets (sized (1+ +source-max-octets+)))))
    ;; the cap counts octets, not characters
    (is eq :too-long
        (source-reason (concatenate 'string "a: 1 #"
                                    (make-string (floor +source-max-octets+ 2)
                                                 :initial-element (code-char #xE9)))))))

(define-test invalid-utf-8-is-refused
  (is equal '(:invalid-utf-8 1 4) (source-refusal (source-octets "a: " #xFF)))
  (is equal '(:invalid-utf-8 2 4) (source-refusal (source-octets "a: 1" 10 "b: " #x80)))
  (is equal '(:invalid-utf-8 1 6) (source-refusal (source-octets "a: " #xC3 #xA9 " " #xC0 #xAF)))
  (dolist (bad '((#xC0 #xAF) (#xED #xA0 #x80) (#xE2 #x82) (#xF4 #x90 #x80 #x80) (#x80)))
    (is eq :invalid-utf-8 (source-reason (apply #'source-octets "a: " bad)) "~S" bad))
  (is eq :invalid-utf-8 (source-reason (format nil "a: ~C" (code-char #xD800))))
  (is equal '(:object ("a" . 1)) (source-read (source-octets "a: 1"))))

(define-test a-source-that-is-neither-a-string-nor-octets-is-a-type-error
  (fail (read-source 1) type-error)
  (fail (read-source #(97 58 49)) type-error))

(define-test a-scalar-comes-through-whole-and-a-nul-is-refused
  ;; libyaml gives a scalar with a length; a C string would end it at the NUL.
  (is eq :forbidden-character (source-reason "a: \"a\\0b\""))
  (is eq :forbidden-character (source-reason "\"a\\0b\": 1"))
  (is equal (format nil "a~Cb~Cc" (code-char 1) (code-char 127)) (source-scalar "\"a\\x01b\\x7fc\""))
  (is equal (format nil "~C" (code-char #x2028)) (source-scalar "\"\\L\"")))

(define-test an-empty-plain-value-is-refused
  (is equal '(:empty-value 1 3) (source-refusal "a:"))
  (is equal '(:empty-value 1 3) (source-refusal (source-lines "a:" "b: 1")))
  (is equal '(:root-not-mapping 1 1) (source-refusal "- "))
  (is equal '(:empty-value 1 5) (source-refusal "{a: }"))
  (is equal '(:syntax 1 5) (source-refusal "a: [- ]"))
  (is equal '(:empty-value 2 1) (source-refusal "? a"))
  (is equal '(:syntax 1 2) (source-refusal "{: 1}"))
  (is equal '(:syntax 1 1) (source-refusal ": 1"))
  (is equal '(:empty-value 2 4) (source-refusal (source-lines "a:" "  -")))
  (is equal '(:object ("a" . "")) (source-read "a: ''"))
  (is equal '(:object ("a" . "")) (source-read "a: \"\""))
  (is equal '(:object ("a" . "")) (source-read (source-lines "a: |-"))))

(define-test an-empty-plain-key-is-refused
  (is equal '(:empty-value 1 2) (source-refusal (source-lines "? " ": 1")))
  (is equal '(:object ("" . 1)) (source-read "'': 1")))

(define-test a-tag-on-a-quoted-or-block-scalar-is-refused
  (dolist (text (list "a: ! \"x\"" "a: !!str \"x\"" "a: !!str 'x'" (source-lines "a: !!str |" " x")
                      (source-lines "a: ! >" " x") "! \"a\": 1"))
    (is eq :tag (source-reason text) "~S" text)))

;;; Scalars

(define-test only-jsons-spellings-are-not-strings
  (is eq :true (source-scalar "true"))
  (is eq :false (source-scalar "false"))
  (is eq :null (source-scalar "null"))
  (is eql 0 (source-scalar "0"))
  (is eql 12 (source-scalar "12"))
  (is eql -7 (source-scalar "-7"))
  (is eql 12345678901234567890123 (source-scalar "12345678901234567890123"))
  (is eql 1.5d0 (source-scalar "1.5"))
  (is eql 100d0 (source-scalar "1e2"))
  (is eql 100d0 (source-scalar "1E+2"))
  (is eql -0.25d0 (source-scalar "-2.5e-1"))
  (is eql (parse-json (source-octets "-0")) (source-scalar "-0"))
  (dolist (text '("yes" "no" "on" "off" "y" "~" "012" "0x10" "0o7" "0b1" ".inf" "-.inf" ".nan"
                  "1_000" "+1" ".5" "5." "True" "False" "NULL" "Null" "TRUE" "2026-12-26"
                  "1,000" "-x" "--1" "01" "-01" "1e" "1.e1" "e1" "- 1x" "nul" "truex" "1 2"
                  "１２" "0.1.2"))
    (unless (char= #\- (char text 0))
      (is equal text (source-scalar text) "~A" text)))
  (is equal "-x" (source-scalar "-x"))
  (is equal "--1" (source-scalar "--1"))
  (is equal "-01" (source-scalar "-01")))

(define-test a-quoted-or-block-scalar-is-a-string
  (is equal "true" (source-scalar "'true'"))
  (is equal "null" (source-scalar "\"null\""))
  (is equal "1" (source-scalar "\"1\""))
  (is equal (format nil "1~%") (source-scalar (format nil "|~%  1~%")))
  (is equal "true" (source-scalar (format nil ">-~%  true"))))

(define-test a-number-obeys-the-limits-of-the-json-parser
  (is eql (parse-json (source-octets (make-string 100 :initial-element #\9)))
      (source-scalar (make-string 100 :initial-element #\9)))
  (is equal '(:number-out-of-range 1 4)
      (source-refusal (concatenate 'string "v: " (make-string 101 :initial-element #\9))))
  (is eq :number-out-of-range (source-reason "v: 1e999"))
  (is eq :number-out-of-range (source-reason "v: 1e-999"))
  (is eq :number-out-of-range (source-reason "v: 0e100000")))

;;; Styles

(define-test block-and-flow-styles-read-alike
  (is equal '(:object ("a" . (:array 1 2 (:object ("b" . "c")))) ("d" . (:object ("e" . :null))))
      (source-read (source-lines "a:" "  - 1" "  - 2" "  - b: c" "d:" "  e: null")))
  (is equal '(:object ("a" . (:array 1 2 (:object ("b" . "c")))) ("d" . (:object ("e" . :null))))
      (source-read "{a: [1, 2, {b: c}], d: {e: null}}"))
  (is equal '(:object) (source-read "{}"))
  (is equal '(:object ("a" . (:array)) ("b" . (:object))) (source-read "{a: [], b: {}}")))

(define-test member-order-is-kept
  (is equal '(:object ("z" . 1) ("a" . 2) ("m" . 3)) (source-read "{z: 1, a: 2, m: 3}")))

(define-test block-scalars-and-chomping
  (flet ((value (&rest lines) (source-scalar (format nil "~{~A~^~%~}" lines))))
    (is equal (format nil "x~%y~%") (value "|" "  x" "  y" ""))
    (is equal (format nil "x~%y") (value "|-" "  x" "  y" ""))
    (is equal (format nil "x~%y~%~%") (value "|+" "  x" "  y" "" ""))
    (is equal (format nil "x y~%") (value ">" "  x" "  y" ""))
    (is equal "x y" (value ">-" "  x" "  y" ""))
    (is equal (format nil "x~%y~%") (value ">" "  x" "" "  y" ""))))

(define-test multi-line-scalars-fold
  (is equal "a b c" (source-scalar (format nil "a~%  b~%  c")))
  (is equal "a b" (source-scalar (format nil "\"a~%  b\"")))
  (is equal "a b" (source-scalar (format nil "'a~%  b'")))
  (is equal (format nil "a~%b") (source-scalar (format nil "a~%~%  b"))))

(define-test comments-line-ends-marks-and-tabs
  (is equal '(:object ("a" . 1) ("b" . 2))
      (source-read (source-lines "# head" "a: 1 # trailing" "# mid" "b: 2")))
  (is equal '(:object ("a" . 1) ("b" . 2))
      (source-read (format nil "a: 1~C~%b: 2~C~%" #\Return #\Return)))
  (is equal '(:object ("é" . "日本語 📓")) (source-read "é: 日本語 📓"))
  (is equal '(:object ("a" . 1)) (source-read (format nil "a:~C1" #\Tab)))
  (is eq :syntax (source-reason (source-lines "a:" (format nil "~Cb: 1" #\Tab)))))

(define-test a-long-flat-document-reads-in-a-bounded-stack
  (let ((value (read-source (format nil "a: [~{~D~^,~}]~%b: {~{k~D: 1~^,~}}"
                                    (make-list 100000 :initial-element 1)
                                    (let ((keys '()))
                                      (dotimes (index 20000 keys)
                                        (push index keys)))))))
    (is = 100000 (length (nth-value 0 (json-object-get value "a"))))
    (is = 20000 (length (json-object-members (nth-value 0 (json-object-get value "b")))))))

;;; Byte order marks

(define-test a-byte-order-mark-begins-a-source-of-any-style
  (let ((block (source-lines "a: 1" "b: 2" "c:" "  - 3" "d:" "  e: 4"))
        (value '(:object ("a" . 1) ("b" . 2) ("c" . (:array 3)) ("d" . (:object ("e" . 4))))))
    (is equal value (handler-case (source-read (format nil "~C~A" (code-char #xFEFF) block))
                      (source-refused (condition) (source-refused-reason condition))))
    (is equal value (handler-case (source-read (source-octets #xEF #xBB #xBF block))
                      (source-refused (condition) (source-refused-reason condition)))))
  (is equal '(:object ("a" . 1)) (source-read (format nil "~C{a: 1}" (code-char #xFEFF)))))

(define-test positions-and-excerpts-leave-the-byte-order-mark-out
  (let ((mark (string (code-char #xFEFF))))
    (is equal '(:syntax 1 4) (source-refusal (format nil "~Aa: ~C" mark (code-char 7))))
    (is equal '(:syntax 2 4) (source-refusal (format nil "~Aa: 1~%b: ~C" mark (code-char 7))))
    (is equal '(:anchor 1 4) (source-refusal (format nil "~Aa: &x 1" mark)))
    (true (search "Near: \"&x 1\""
                  (handler-case (read-source (format nil "~Aa: &x 1" mark))
                    (source-refused (condition) (source-refused-message condition)))))))

(define-test only-utf-8-is-read
  (flet ((encoded (format mark)
           (coerce (append mark (coerce (sb-ext:string-to-octets "a: 1" :external-format format) 'list))
                   '(vector (unsigned-byte 8)))))
    (is eq :invalid-utf-8 (source-reason (encoded :utf-16le '(#xFF #xFE))))
    (is eq :invalid-utf-8 (source-reason (encoded :utf-16be '(#xFE #xFF))))
    (is eq :invalid-utf-8 (source-reason (encoded :utf-32le '(#xFF #xFE 0 0))))
    (is eq :invalid-utf-8 (source-reason (encoded :utf-32be '(0 0 #xFE #xFF))))
    ;; without a mark the NULs are UTF-8, and libyaml refuses them
    (dolist (format '(:utf-16le :utf-16be :utf-32le :utf-32be))
      (is eq :syntax (source-reason (encoded format '())) "~A" format))))

;;; Positions, excerpts and messages

(define-test a-cr-lf-is-one-line-break
  (let ((crlf (coerce '(#\Return #\Linefeed) 'string)))
    (is equal '(:syntax 3 4) (source-refusal (format nil "a: 1~Ab: 2~Ac: ~C" crlf crlf (code-char 7))))
    (is equal '(:invalid-utf-8 3 4)
        (source-refusal (source-octets "a: 1" 13 10 "b: 2" 13 10 "c: " #xFF)))
    (true (search "Near: \"&x 1\""
                  (handler-case (read-source (format nil "a: 1~Ab: 2~Ac: &x 1~A" crlf crlf crlf))
                    (source-refused (condition) (source-refused-message condition)))))))

(define-test the-excerpt-begins-at-the-column
  (let ((message (handler-case (read-source (source-lines "a: 1" "abcdef: &x 1"))
                   (source-refused (condition) (source-refused-message condition)))))
    (true (search "Near: \"&x 1\"" message))
    (false (search "abcdef" message))))

(define-test a-syntax-refusal-says-what-libyaml-says
  (true (search "(libyaml: did not find expected"
                (handler-case (read-source "a: [1}")
                  (source-refused (condition) (source-refused-message condition))))))

;;; Malformed input

(defparameter *source-malformed*
  (list "{" "}" "[" "]" "{a: 1" "[1, 2" "a: \"x" "a: 'x" (source-lines "a: |" " x" "y") "a: b: c"
        (source-lines "a: 1" "b") (source-lines "a: 1" " b: 2") (source-lines "- a" "b: 1")
        "a: [1}" "a: {1]" (string #\Tab) (source-lines "a:" (format nil "~C- 1" #\Tab))
        "@: 1" "`: 1" "a: @x" (source-lines "%FOO bar" "---" "a: 1") (source-lines "%YAML 1.1" "a: 1")
        "a: \"\\q\"" "a: \"\\x4\"" "a: \"\\ud800\"" "a: \"\\U00110000\""
        (source-lines "? a" "? b" ": c" "  - d") ",a: 1" "{a: 1,, b: 2}" "a: ]" "a: }" "- - - ]"
        "a: 'it''s" (source-lines "a:" " - 1" "- 2") (source-lines "{a}: 1" "b")
        (format nil "a: ~C" (code-char 1)) (format nil "a: ~C" (code-char 7))
        (format nil "a: ~C" (code-char 0)) (format nil "a: ~C" (code-char #x7F))
        (format nil "a: ~C" (code-char #x9F)) (format nil "a: ~C" (code-char #xFFFF)))
  "Sources libyaml or the reader refuses. Never modified.")

(define-test every-malformed-source-is-refused-and-nothing-else-is-signalled
  (true (<= 30 (length *source-malformed*)))
  (dolist (text *source-malformed*)
    (let ((outcome (handler-case (progn (read-source text) :accepted)
                     (source-refused (condition)
                       (true (plusp (source-refused-line condition)))
                       (true (plusp (source-refused-column condition)))
                       :refused)
                     (error (condition) (type-of condition)))))
      (is eq :refused outcome "~S" text))))

(define-test a-control-character-has-a-position
  (is equal '(:syntax 2 4) (source-refusal (format nil "a: 1~%b: ~C" (code-char 7))))
  (is equal '(:syntax 1 5) (source-refusal (format nil "é: é~C" (code-char 127)))))

(define-test the-message-shows-a-short-excerpt-only
  (let* ((long (format nil "a: 1~%a: ~A" (make-string 5000 :initial-element #\s)))
         (condition (handler-case (read-source long)
                      (source-refused (condition) condition)))
         (report (princ-to-string condition)))
    (true (< (length report) 250))
    (false (search (make-string 60 :initial-element #\s) report))
    (true (search "line 2" report))
    (true (search "column 1" report))
    (true (search (source-refused-message condition) report))))

;;; Properties

(defun source-gen-value (source depth)
  "A transport value from SOURCE, nested at most DEPTH deeper. Its strings
and names hold none of the characters and lengths that a JSON text and YAML
read differently, which have tests of their own."
  (flet ((text ()
           (remove-if (lambda (character)
                        (let ((code (char-code character)))
                          (or (<= #x7F code #x9F) (member code '(#x2028 #x2029 #xFFFE #xFFFF)))))
                      (funcall (gen-text 12) source))))
    (ecase (draw-choice source (if (plusp depth)
                                   #(:object :array :string :integer :double :literal)
                                   #(:string :integer :double :literal)))
      (:object (let ((names (make-hash-table :test 'equal)))
                 (json-object-from-alist
                  (source-gen-members source depth (draw-below source 5) names #'text))))
      (:array (json-array-from-list
               (mapcar (lambda (i) (declare (ignore i)) (source-gen-value source (1- depth)))
                       (make-list (draw-below source 5)))))
      (:string (text))
      (:integer (- (draw-below source 2000001) 1000000))
      (:double (* (- (draw-below source 2000001) 1000000)
                  (expt 10d0 (- (draw-below source 40) 20))))
      (:literal (draw-choice source #(:true :false :null))))))

(defun source-gen-members (source depth count names text)
  "COUNT or fewer (name . value) members with distinct names."
  (if (zerop count)
      '()
      (let ((name (funcall text)))
        (if (gethash name names)
            (source-gen-members source depth (1- count) names text)
            (progn
              (setf (gethash name names) t)
              (acons name (source-gen-value source (1- depth))
                     (source-gen-members source depth (1- count) names text)))))))

(defun source-gen-string (source)
  "A string from SOURCE of up to 12 of the characters that a JSON text and
YAML might read differently."
  (let ((pool (vector #\Space #\Space #\Space #\a #\b #\Tab #\Linefeed #\Return (code-char #x85)
                      (code-char #x2028) (code-char #x2029) (code-char #xFEFF) (code-char #x7F)
                      (code-char #x9F) (code-char #xA0) (code-char #xFFFE) (code-char #x1F600)
                      #\" #\\ #\/ #\: #\# #\- #\< #\[ #\{ #\& #\* #\! #\| #\> #\% #\' #\?
                      #\, (code-char 1) (code-char #xE9))))
    (coerce (mapcar (lambda (ignored) (declare (ignore ignored)) (draw-choice source pool))
                    (make-list (draw-below source 13)))
            'string)))

(define-test a-string-write-json-writes-reads-back-equal-or-is-refused
  (true (check-property
         "read-source of write-json of awkward strings"
         (lambda (source)
           (json-object-from-alist
            (list (cons (source-gen-string source)
                        (json-array (source-gen-string source) (source-gen-string source))))))
         (lambda (value)
           (handler-case (json-equal? value (read-source (write-json value)))
             (source-refused () t)))
         :cases 20000)))

(define-test what-write-json-writes-reads-back-equal
  (true (check-property
         "read-source of write-json"
         (lambda (source)
           (json-object-from-alist
            (source-gen-members source 4 (draw-below source 6)
                               (make-hash-table :test 'equal)
                               (lambda () (format nil "m~D" (draw-below source 1000))))))
         (lambda (value)
           (json-equal? value (read-source (write-json value))))
         )))

;;; Where a JSON text and this reader part. A JSON text is YAML flow syntax
;;; except as these say. Each is a refusal: none reads as another value.

(defun source-json (text)
  "What PARSE-JSON makes of TEXT, in plain form."
  (source-plain (parse-json (source-octets text))))

(define-test a-surrogate-pair-escape-is-refused-though-json-allows-it
  (let ((text "{\"a\":\"\\ud83d\\ude00\"}"))
    (is equal (list :object (cons "a" (string (code-char #x1F600)))) (source-json text))
    (is eq :syntax (source-reason text))))

(define-test a-raw-next-line-or-separator-is-refused-wherever-it-stands
  ;; YAML 1.1 ends a line at U+0085, U+2028 and U+2029: libyaml would fold one
  ;; to a space or a line feed, or drop the spaces beside it.
  (dolist (code '(#x85 #x2028 #x2029))
    (let ((c (code-char code)))
      (flet ((refused (position control &rest arguments)
               (is equal (cons :raw-line-break position)
                   (source-refusal (apply #'format nil control arguments))
                   "U+~X ~S" code control)))
        (refused '(1 7) "{\"a\":\"~Cy\"}" (code-char code))
        (refused '(1 8) "{\"a\":\"x~Cy\"}" c)
        (refused '(1 9) "{\"a\":\"x ~C y\"}" c)
        (refused '(1 4) "{\"x~Cy\":1}" c)
        (refused '(1 5) "a: x~Cy" c)
        (refused '(1 5) "a: 1~Cb: 2" c)
        (refused '(2 4) "a: |~%  x~Cy~%" c)
        (refused '(1 8) "a: 1 # ~C" c)
        (refused '(2 3) "a: 1~%# ~C~%" c)
        (refused '(1 1) "~Ca: 1" c))
      (is eq :raw-line-break (source-reason (source-octets (format nil "a: ~C" c))))
      (true (search "line 1, column 4"
                    (handler-case (read-source (format nil "a: ~C" c))
                      (source-refused (condition) (princ-to-string condition))))))))

(define-test an-escape-may-write-a-next-line-or-separator
  (check-escapes '(("\\N" #x85) ("\\x85" #x85) ("\\u0085" #x85) ("\\L" #x2028)
                       ("\\u2028" #x2028) ("\\P" #x2029) ("\\u2029" #x2029))))

(defun check-escapes (cases)
  (dolist (case cases)
    (is equal (format nil "x ~C y" (code-char (second case)))
        (source-scalar (format nil "\"x ~A y\"" (first case)))
        "~A" (first case))))

(define-test controls-that-json-takes-raw-are-refused
  (dolist (code '(#x7F #x80 #x9F #xFFFE #xFFFF))
    (let ((text (format nil "{\"a\":\"~C\"}" (code-char code))))
      (is equal (list :object (cons "a" (string (code-char code)))) (source-json text))
      (is eq :syntax (source-reason text) "~X" code))))

(define-test a-json-layout-yaml-does-not-take-is-refused
  (let ((colon-on-the-next-line (format nil "{\"a\"~%:1}"))
        (tab-first (format nil "~C{\"a\":1}" #\Tab))
        (key-of (lambda (length)
                  (format nil "{\"~A\":1}" (make-string length :initial-element #\k)))))
    (dolist (text (list colon-on-the-next-line tab-first (funcall key-of 1023)))
      (true (source-json text))
      (false (eq :accepted (source-reason text)) "~A" (subseq text 0 (min 20 (length text)))))
    ;; a key may take 1024 characters with its quotes
    (is eq :accepted (source-reason (funcall key-of 1022))))
  (is equal '(:object ("a" . 1)) (source-read (format nil "{~%~C\"a\": 1~%}" #\Tab))))

;;; Foreign memory

(defun source-process-pages ()
  "The pages of this process's address space, from /proc/self/statm."
  (with-open-file (in "/proc/self/statm")
    (read in)))

(defun source-refuse-repeatedly (count)
  "Refuses COUNT sources, each on another path through the reader, each
holding scalars of 10 KiB."
  (let* ((big (make-string 10000 :initial-element #\s))
         (sources (vector (format nil "a: ~A~%a: 1" big)
                          (format nil "~A: 1~%b: &x 1" big)
                          (format nil "a: ~A~%b: *x" big)
                          (format nil "a: ~A~%b: [" big)
                          (format nil "a: ~A~%b: !t 1" big)
                          (format nil "a: ~A~%---~%b: 1" big)
                          (format nil "a: ~A~%b:" big)
                          (format nil "[~A]" big))))
    (dotimes (index count)
      (when (eq :accepted (source-reason (svref sources (mod index (length sources)))))
        (error "A source that should be refused was accepted.")))))

(define-test refusals-leave-no-foreign-memory-behind
  (source-refuse-repeatedly 500)
  (sb-ext:gc :full t)
  (let ((before (source-process-pages)))
    (source-refuse-repeatedly 10000)
    (sb-ext:gc :full t)
    (let ((growth (- (source-process-pages) before)))
      (format t "~&address space grew ~D pages~%" growth)
      (true (< growth 500) "the address space grew ~D pages" growth))))
