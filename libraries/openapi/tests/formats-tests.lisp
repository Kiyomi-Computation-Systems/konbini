(in-package #:konbini.lib.openapi.tests)

;;;; The formats and the patterns the evaluator asks of a string.

;;; Formats

(defun formats-text (&rest parts)
  "PARTS, strings and code points, as one string."
  (format nil "~{~A~}" (mapcar (lambda (part)
                                 (if (integerp part) (code-char part) part))
                               parts)))

(defun formats-holding (name texts)
  "The members of TEXTS that hold to the format NAME."
  (remove-if-not (lambda (text) (konbini.lib.openapi::format-holds? name text))
                 texts))

(define-test formats-uuid-holds
  (let ((good '("01940b6e-7b1a-7c3e-9f00-0123456789ab"
                "00000000-0000-7000-8000-000000000000")))
    (is equal good (formats-holding "uuid" good)))
  (is equal '()
      (formats-holding
       "uuid"
       (list "01940B6E-7B1A-7C3E-9F00-0123456789AB"  ; upper case
             "01940b6e-7b1a-4c3e-9f00-0123456789ab"  ; version 4
             "01940b6e-7b1a-7c3e-cf00-0123456789ab"  ; variant
             "01940b6e7b1a7c3e9f000123456789ab"
             (formats-text "01940b6e-7b1a-7c3e-9f00-0123456789ab" 10)
             ""))))

(define-test formats-date-time-holds
  (let ((good '("2026-12-27T13:14:15.123Z" "1970-01-01T00:00:00.000Z"
                "2024-02-29T23:59:59.999Z" "0000-01-01T00:00:00.000Z"
                "9999-12-31T23:59:59.999Z")))
    (is equal good (formats-holding "date-time" good)))
  (is equal '()
      (formats-holding
       "date-time"
       (list "2026-12-27T13:14:15.12Z"
             "2026-12-27T13:14:15.1234Z"
             "2026-12-27T13:14:15Z"
             "2026-12-27T13:14:15.123+00:00"
             "2026-12-27T13:14:15.123-00:00"
             "2026-12-27t13:14:15.123Z"
             "2026-12-27T13:14:15.123z"
             "2026-12-27 13:14:15.123Z"
             "2026-12-31T23:59:60.000Z"  ; a leap second is refused
             "2023-02-29T00:00:00.000Z"
             "2026-12-27T24:00:00.000Z"
             "2026-12-27"
             (formats-text "2026-12-27T13:14:15.123Z" 10)
             ""))))

(define-test formats-date-holds
  (let ((good '("2024-02-29" "2000-02-29" "0001-01-01" "9999-12-31" "2026-12-27")))
    (is equal good (formats-holding "date" good)))
  (is equal '()
      (formats-holding
       "date"
       (list "2023-02-29" "1900-02-29" "2023-13-01" "2023-00-10" "2023-01-00"
             "2023-04-31" "0000-01-01" "2023-1-01" "2023-01-1" "23-01-01"
             (formats-text "202" #x663 "-01-01")
             "2023-01-01Z" "2023-01-01T00:00:00.000Z" " 2023-01-01"
             (formats-text "2023-01-01" 10)
             "2023/01/01" "-001-01-01" ""))))

(define-test formats-noted-formats-always-hold
  (dolist (name '("uri-reference" "email" "media-range"))
    (dolist (text (list "" "not one" (formats-text 10) "a@b"))
      (true (konbini.lib.openapi::format-holds? name text) "~A holds ~S" name text))))

(define-test formats-an-unknown-format-is-the-callers-error
  (fail (konbini.lib.openapi::format-holds? "uri" "x") 'type-error)
  (fail (konbini.lib.openapi::format-holds? "UUID" "x") 'type-error))

(define-test formats-the-lists-are-whole
  (is equal '("uuid" "date-time" "date") konbini.lib.openapi::*checked-formats*)
  (is equal '("uri-reference" "email" "media-range")
      konbini.lib.openapi::*noted-formats*))

(define-test formats-allowed-by-profile
  (let ((checked '("uuid" "date-time" "date"))
        (noted '("uri-reference" "email" "media-range"))
        (others '("uri" "int64" "time" "hostname" "" "UUID" "Date-Time" "Email")))
    (flet ((allowed (profile)
             (remove-if-not (lambda (name)
                              (konbini.lib.openapi::format-allowed? name profile))
                            (append checked noted others))))
      (is equal checked (allowed :fragment))
      (is equal (append checked noted) (allowed :official))))
  (fail (konbini.lib.openapi::format-allowed? "uuid" :other) 'type-error))

;;; Patterns

(defun formats-match (pattern text)
  "T or NIL as the matcher of PATTERN answers for TEXT, or :REFUSED."
  (let ((matcher (konbini.lib.openapi::compile-pattern pattern)))
    (if matcher
        (and (funcall matcher text) t)
        :refused)))

(defun formats-check-pattern (pattern matching others)
  "Assert that PATTERN matches each of MATCHING and none of OTHERS."
  (dolist (text matching)
    (is eq t (formats-match pattern text) "~S matches ~S" pattern text))
  (dolist (text others)
    (is eq nil (formats-match pattern text) "~S does not match ~S" pattern text)))

(define-test formats-the-official-patterns
  (formats-check-pattern "^x-" '("x-" "x-rate") '("X-rate" "ax-" "x" ""))
  (formats-check-pattern "^/" '("/" "/a/b") '("a/" ""))
  (formats-check-pattern "^3\\.1\\.\\d+(-.+)?$"
                         '("3.1.0" "3.1.12" "3.1.0-rc0")
                         (list "3.1" "3.1." "3.0.1" "3x1x0" "3.1.0-" "3.1.0rc"
                               (formats-text "3.1.0" 10)
                               (formats-text "3.1." #x661)))
  (formats-check-pattern "^[1-5](?:[0-9]{2}|XX)$"
                         '("200" "5XX" "404")
                         '("600" "2X" "2000" "20" "2xx" "default"))
  (formats-check-pattern "^[Bb][Ee][Aa][Rr][Ee][Rr]$"
                         '("bearer" "Bearer" "BEARER")
                         '("basic" "bearers" "a bearer"))
  (formats-check-pattern "^[a-zA-Z0-9._-]+$"
                         '("a" "Page.v2_x-1")
                         (list "" "a b" "a/b" "a\\b" (formats-text "a" 10)))
  (formats-check-pattern
   "^(?:schemas|responses|parameters|examples|requestBodies|headers|securitySchemes|links|callbacks|pathItems)$"
   '("schemas" "responses" "parameters" "examples" "requestBodies" "headers"
     "securitySchemes" "links" "callbacks" "pathItems")
   '("schema" "xschemas" "schemasx" "paths" "")))

(define-test formats-pattern-searches
  (formats-check-pattern "b" '("abc" "b") '("ac" ""))
  (formats-check-pattern "" (list "" "a" (formats-text 10)) '()))

(define-test formats-pattern-anchors-are-string-anchors
  (formats-check-pattern "^[a-z]+$" '("abc")
                         (list (formats-text "abc" 10) (formats-text 10 "abc")
                               (formats-text "1" 10 "abc") (formats-text "abc" 10 "1")))
  (formats-check-pattern "a$|b" (list "a" (formats-text "b" 10)) (list (formats-text "a" 10))))

(define-test formats-pattern-dot-and-digit
  (formats-check-pattern "^.$" (list "a" " " (formats-text 9) (formats-text #x1F4D3))
                         (list (formats-text 10) (formats-text 13)
                               (formats-text #x2028) (formats-text #x2029) "" "ab"))
  (formats-check-pattern "^.$" (list (formats-text #x85)) '())
  (formats-check-pattern "\\d" '("0" "a9")
                         (list "a" (formats-text #x661) (formats-text #xFF11)))
  (formats-check-pattern "[\\d]" '("5") (list "d" "\\" (formats-text #x661)))
  (formats-check-pattern "^[^\\d]$" (list "d" (formats-text #x661) (formats-text 10)) '("5")))

(define-test formats-pattern-classes
  (formats-check-pattern "^[^a-c]$" (list "d" "-" "^" (formats-text 10)) '("a" "b" "c" ""))
  (formats-check-pattern "^[-a]+$" '("-a-") '("b"))
  (formats-check-pattern "^[a-]+$" '("-a-") '("b"))
  (formats-check-pattern "^[\\d-]+$" '("1-2") '("a"))
  (formats-check-pattern "^[a-c-e]+$" '("abc-e") '("d"))
  (formats-check-pattern "^[--0]+$" '("-./0") '("1" ","))
  (formats-check-pattern "^[a^]+$" '("a^") '("b"))
  (formats-check-pattern "^[^^]$" '("a") '("^"))
  (formats-check-pattern "[a-a]" '("a" "xa") '("b" "-"))
  (formats-check-pattern "^[[]$" '("[") '("]" "a"))
  (formats-check-pattern "^[$.*(){}|?+]+$" '("$.*(){}|?+") '("a" "\\"))
  ;; ECMA-262: a ] straight after [ or [^ ends the class. [] matches
  ;; nothing and [^] any character.
  (formats-check-pattern "[]" '() (list "" "a" "]"))
  (formats-check-pattern "^[^]$" (list "a" "]" (formats-text 10)) '("" "ab"))
  (formats-check-pattern "^[\\]^]+$" '("]^") '("\\" "a"))
  (formats-check-pattern "^[\\^a]+$" '("^a") '("\\" "b")))

(define-test formats-pattern-escapes
  (formats-check-pattern "^\\\\$" '("\\") '("\\\\" ""))
  (formats-check-pattern "^[\\\\]$" '("\\") '("]"))
  (formats-check-pattern "^\\.$" '(".") '("a"))
  (formats-check-pattern "^[\\.]$" '(".") '("a" "\\"))
  (formats-check-pattern "^\\-$" '("-") '("\\-"))
  (formats-check-pattern "^\\_$" '("_") '("\\_" ""))
  (formats-check-pattern "^\\@$" '("@") '("a"))
  (formats-check-pattern "^[a\\-z]+$" '("a-z") '("b" "\\"))
  (formats-check-pattern "^\\^\\$\\*\\+\\?\\(\\)\\[\\]\\{\\}\\|\\/$" '("^$*+?()[]{}|/") '("")))

(define-test formats-pattern-groups-and-counts
  (formats-check-pattern "^(ab|c)d$" '("abd" "cd") '("ad" "abcd"))
  (formats-check-pattern "^(?:ab)+$" '("ab" "abab") '("" "aba"))
  (formats-check-pattern "^a|b$" '("ax" "xb") '("xa" "bx"))
  (formats-check-pattern "^(|a)$" '("" "a") '("b"))
  (formats-check-pattern "^()$" '("") '("a"))
  (formats-check-pattern "^a*$" '("" "aaa") '("b"))
  (formats-check-pattern "^a+$" '("a" "aaa") '(""))
  (formats-check-pattern "^a?$" '("" "a") '("aa"))
  (formats-check-pattern "^a{2}$" '("aa") '("a" "aaa"))
  (formats-check-pattern "^a{2,}$" '("aa" "aaaa") '("a"))
  (formats-check-pattern "^a{1,2}$" '("a" "aa") '("" "aaa"))
  (formats-check-pattern "^a{0}$" '("") '("a"))
  (formats-check-pattern "^a*?b+?c??d{1,2}?e{1,}?$" '("bde" "aabbcddee") '("ade" "bddde"))
  ;; A count of a count backtracks without bound on some strings. It is
  ;; allowed: the patterns are the project's own documents, never a caller's.
  (formats-check-pattern "^(a+)+$" '("aaaa") '("aaab"))
  (formats-check-pattern "^(a*)*b$" '("b" "aab") '("aa")))

(defun formats-refused (patterns)
  "The members of PATTERNS that COMPILE-PATTERN answers NIL for."
  (remove-if #'konbini.lib.openapi::compile-pattern patterns))

(define-test formats-pattern-outside-the-subset
  (let ((patterns (list "\\w" "\\W" "\\s" "\\S" "\\b" "\\B" "\\D" "\\1" "\\0"
                        "\\p{L}" "\\P{L}" "\\x41" "\\u0041" "\\n" "\\t" "\\cA" "\\k<a>"
                        (formats-text "\\" #xE9) (formats-text "\\" #x661)
                        "[\\w]" "[\\b]" "[\\D]" "[\\n]" "[\\1]"
                        "(?=a)" "(?!a)" "(?<=a)" "(?<!a)" "(?i)a" "(?i:a)" "(?<name>a)"
                        "(?>a)" "(?#c)" "(?"
                        "a*+" "a++" "a?+" "a{1}+" "a{1,}+" "a{1,2}+")))
    (is equal patterns (formats-refused patterns))))

(define-test formats-pattern-that-does-not-compile
  (let ((patterns (list "(" ")" "a)" "(a" "((a)" "[" "[a" "[^" "a[" "]" "a]" "[]a]" "[^]a]"
                        "*" "+" "?" "*a" "(*a)" "a|*" "{1}" "a**" "a+*" "a*??" "a{1}{2}"
                        "^*" "$+" "^{2}"
                        "{" "}" "a{" "a}" "a{}" "a{,2}" "a{1" "a{1," "a{1,2" "a{x}" "a{ 1}"
                        "a{1, 2}" "a{-1}" (formats-text "a{" #x661 "}")
                        "a{3,2}" "a{3,0}" "a{99999999999999999999999}" "a{4611686018427387903}"
                        "(a{100000}){100000}" "((a{2000,}){2000}){2000}"
                        "[z-a]" "[z-a]{0}" "[\\d-z]" "[a-\\d]" "[a-"
                        "\\" "a\\" "[\\" "[a\\")))
    (is equal patterns (formats-refused patterns))))

(defun formats-run (length)
  "LENGTH letters a."
  (make-string length :initial-element #\a))

(defun formats-compiling (pattern seconds)
  ":REFUSED or :COMPILED as COMPILE-PATTERN answers for PATTERN, or
:TIMED-OUT when it has not answered in SECONDS."
  (handler-case (sb-ext:with-timeout seconds
                  (if (konbini.lib.openapi::compile-pattern pattern)
                      :compiled
                      :refused))
    (sb-ext:timeout () :timed-out)))

(defun formats-class (members)
  "A class of MEMBERS members, each the letter a."
  (format nil "[~A]" (formats-run members)))

(define-test formats-pattern-a-class-counts-its-members
  ;; cl-ppcre copies a class for every written-out copy of it. While a class
  ;; was one node whatever it held, ([...2,000,000 members...]*){100} used up
  ;; a 3 GB heap and ended the process.
  (is eq :refused (formats-compiling (format nil "~A{100}" (formats-class 5000)) 5))
  (is eq :refused (formats-compiling (format nil "(~A*){100}" (formats-class 5000)) 5))
  (is eq :refused (formats-compiling (formats-class 10000) 5))
  (is eq :compiled (formats-compiling (formats-class 9999) 5))
  (is eq :compiled (formats-compiling (format nil "~A{99}" (formats-class 100)) 5))
  (is eq :refused (formats-compiling (format nil "~A{100}" (formats-class 100)) 5)))

(define-test formats-pattern-a-long-number-is-not-read
  (let ((digits (make-string 1000000 :initial-element #\9)))
    (dolist (pattern (list (format nil "a{~A}" digits)
                           (format nil "a{1,~A}" digits)))
      (is eq :refused (formats-compiling pattern 2)))))

(defun formats-stars (depth)
  "The letter a under DEPTH stars, each around a group."
  (if (zerop depth)
      "a"
      (format nil "(~A)*" (formats-stars (1- depth)))))

(define-test formats-pattern-the-limits-the-docstring-names
  (is equal '("a{0,3334}" "a{10000}" "a{10001}")
      (formats-refused '("a{0,3333}" "a{0,3334}" "a{9999}" "a{10000}" "a{10001}")))
  (is eq :compiled (formats-compiling (formats-stars 13) 5))
  (is eq :refused (formats-compiling (formats-stars 14) 5)))

(define-test formats-pattern-count-limit
  ;; Counts are written out, so their size is bounded.
  (formats-check-pattern "^a{4000}$" (list (formats-run 4000)) (list (formats-run 3999)
                                                                    (formats-run 4001)))
  (formats-check-pattern "^.{0,3000}$" (list "" (formats-run 3000)) (list (formats-run 3001)))
  (formats-check-pattern "^(a{50}){50}$" (list (formats-run 2500)) (list (formats-run 2450)))
  (let ((patterns (list "a{10001}" "a{0,10001}" "a{10001,}" "(a{101}){100}"
                        "(x|a{101}){100}" "((a{30}){30}){30}" "(a{6000}|a{6000})"
                        "(a{6000}a{6000})"
                        (format nil "(~{~A~})*" (make-list 200 :initial-element "a?")))))
    (is equal patterns (formats-refused patterns))))

;; cl-ppcre, given these counts as they are written, answers the first three
;; wrongly and exhausts the stack on the rest.
(define-test formats-pattern-nested-repetitions
  (formats-check-pattern "^(?:(?:(?:(b|ba)){0,2}?a){0,1}b){0,2}?a$" '() '("bababaaba"))
  (formats-check-pattern "^(?:(?:((?:b){0,2}a|b(?:b){0,2}?a)){0,2}a){0,2}?b$"
                         '() '("baabaaabaab"))
  (formats-check-pattern "^((?:b){0,1}b|b(?:(?:(?:b){0,2}?a){0,2}?a){0,2}?a)$"
                         '() '("babaaaaaaa"))
  (formats-check-pattern "(?:(?:a*)*a){2}" '("aa") '("a"))
  (formats-check-pattern "(?:(?:a?)*a){2}" '("aa") '("a"))
  (formats-check-pattern "(?:(?:a|)*a){2}" '("aa") '("a"))
  (formats-check-pattern "(?:(?:a*)+a){2}" '("aa") '("a"))
  (formats-check-pattern "(?:(?:a*){0,2}a){2}" '("aa") '("a"))
  (formats-check-pattern "(?:(?:(?:\\-){0,}?)*a){2}" '("a--a") '("a--b"))
  ;; The same under a *, which is not written out. Each inner body matches
  ;; the empty string by another route.
  (dolist (body '("(?:a?)*" "(?:(?:a|)a?)*" "(?:(?:b?|c)d?)*" "(?:(?:^)?b?)*"
                  "(?:(?:^)*)*" "(?:(?:^|b)*)*" "(?:(?:b*c*)*d?)*" "(?:b{0,2}c{0,2})*"
                  "(?:(?:$|b)c?)*"
                  "(?:(?:a?|b?)(?:c?|d?))*"))
    (formats-check-pattern (format nil "^(?:~Aa)*$" body) '("" "a" "aa") '("e" "ae"))))

(defun formats-nested (depth)
  "DEPTH groups, one inside another, around the letter a."
  (format nil "~A~A~A" (make-string depth :initial-element #\()
          "a" (make-string depth :initial-element #\))))

(define-test formats-pattern-group-depth
  (formats-check-pattern (formats-nested 100) '("a") '("b"))
  (dolist (depth '(101 1000000))
    (is eq :refused (formats-match (formats-nested depth) "a") "depth ~D" depth)))

;; What a repetition takes when its body can match the empty string.
(define-test formats-pattern-repeated-bodies-that-can-be-empty
  (formats-check-pattern "^(?:(?:$|b*)a?)*$" '("" "aa" "bab") '("c"))
  (formats-check-pattern "^(a?b?)*$" '("" "a" "b" "abab" "bbaa") '("c" "abc"))
  (formats-check-pattern "^(a?b?c?){2}$" '("" "c" "abcabc" "cc") '("cba" "d"))
  (formats-check-pattern "^(^|a)*$" '("" "aa") '("b"))
  (formats-check-pattern "^(?:^a?)*$" '("" "a") '("aa"))
  (formats-check-pattern "^x(?:^a?)*y$" '("xy") '("xay"))
  (formats-check-pattern "^(?:a?$)*$" '("" "a") '("aa"))
  (formats-check-pattern "^(?:(?:^|a)b?)*$" '("" "b" "a" "abab" "bab") '("bb" "c"))
  (formats-check-pattern "^(?:a*|b*)*$" '("" "abba") '("abc"))
  (formats-check-pattern "^(?:(?:a*b*)?)+$" '("" "abab") '("c"))
  (formats-check-pattern "^(?:(?:a?){2})*$" '("" "aaa") '("b")))

;;; The subset against a matcher written here: random expressions of it, as
;;; trees, written out as pattern text and run both ways.

(defparameter *formats-atoms*
  (vector (list "a" (lambda (c) (char= c #\a)))
          (list "b" (lambda (c) (char= c #\b)))
          (list "." (lambda (c) (not (member (char-code c) '(10 13 #x2028 #x2029)))))
          (list "\\d" (lambda (c) (char= c #\1)))
          (list "\\-" (lambda (c) (char= c #\-)))
          (list "[ab]" (lambda (c) (find c "ab")))
          (list "[^a]" (lambda (c) (char/= c #\a)))
          (list "[^\\d-]" (lambda (c) (not (find c "1-"))))))

(defun formats-draw-tree (source depth)
  "A random expression: (:ATOM TEXT TEST), (:START), (:END), (:SEQ X Y),
(:ALT X Y) or (:COUNT X MIN MAX SUFFIX)."
  (ecase (draw-below source (if (zerop depth) 3 8))
    ((0 1) (cons :atom (draw-choice source *formats-atoms*)))
    (2 (list (draw-choice source #(:start :end))))
    ((3 4) (list :seq (formats-draw-tree source (1- depth))
                 (formats-draw-tree source (1- depth))))
    (5 (list :alt (formats-draw-tree source (1- depth))
             (formats-draw-tree source (1- depth))))
    ((6 7)
     (let ((min (draw-below source 3))
           (extra (draw-below source 3))
           (inner (formats-draw-tree source (1- depth))))
       (destructuring-bind (low high suffix)
           (draw-choice source (vector (list 0 nil "*") (list 1 nil "+") (list 0 1 "?")
                                       (list min min (format nil "{~D}" min))
                                       (list min nil (format nil "{~D,}" min))
                                       (list min (+ min extra)
                                             (format nil "{~D,~D}" min (+ min extra)))))
         (list :count inner low high
               (if (zerop (draw-below source 2)) suffix (format nil "~A?" suffix))))))))

(defun formats-write-tree (tree)
  (ecase (first tree)
    (:atom (second tree))
    (:start "^")
    (:end "$")
    (:seq (format nil "~A~A" (formats-write-tree (second tree))
                  (formats-write-tree (third tree))))
    (:alt (format nil "(~A|~A)" (formats-write-tree (second tree))
                  (formats-write-tree (third tree))))
    (:count (format nil "(?:~A)~A" (formats-write-tree (second tree)) (fifth tree)))))

(defun formats-walk (tree text position next)
  "True when TREE matches TEXT from POSITION and NEXT, a function of the
position after it, is true."
  (ecase (first tree)
    (:atom (and (< position (length text))
                (funcall (third tree) (char text position))
                (funcall next (1+ position))))
    (:start (and (= position 0) (funcall next position)))
    (:end (and (= position (length text)) (funcall next position)))
    (:seq (formats-walk (second tree) text position
                        (lambda (after) (formats-walk (third tree) text after next))))
    (:alt (or (formats-walk (second tree) text position next)
              (formats-walk (third tree) text position next)))
    (:count
     (destructuring-bind (inner min max suffix) (rest tree)
       (declare (ignore suffix))
       (labels ((again (count position)
                  (or (and (or (null max) (< count max))
                           (formats-walk inner text position
                                         (lambda (after)
                                           ;; An empty round past the
                                           ;; minimum adds nothing.
                                           (and (or (< count min) (> after position))
                                                (again (1+ count) after)))))
                      (and (>= count min) (funcall next position)))))
         (again 0 position))))))

(defun formats-positions (length)
  "The integers 0 to LENGTH."
  (let ((positions '()))
    (dotimes (index (1+ length) (nreverse positions))
      (push index positions))))

(defun formats-search (tree text)
  (and (some (lambda (start) (formats-walk tree text start (constantly t)))
             (formats-positions (length text)))
       t))

(defun formats-characters (source count)
  (let ((characters '()))
    (dotimes (index count characters)
      (push (draw-choice source (vector #\a #\a #\b #\1 #\- #\Newline)) characters))))

(defun formats-gen-case ()
  (lambda (source)
    (let* ((tree (formats-draw-tree source 4))
           (text (coerce (formats-characters source (draw-below source 7)) 'string)))
      (vector tree (formats-write-tree tree) text))))

(define-test formats-pattern-agrees-with-a-reference-matcher
  (true (check-property
         "formats-pattern-agrees"
         (formats-gen-case)
         (lambda (input)
           (eq (formats-match (svref input 1) (svref input 2))
               (formats-search (svref input 0) (svref input 2))))
         :cases 3000)))
