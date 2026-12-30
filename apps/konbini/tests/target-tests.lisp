(in-package #:konbini.app.tests)

;;;; What the boundary reads of a request, as pure functions (target.lisp; ADR
;;;; 0003, "Canonical path grammar", "Query parameter names and values" and
;;;; "Request identifier").

(defun tg-parse (target)
  (multiple-value-list (konbini.app:parse-request-target target)))

(define-test target-table
  (let ((refused '(nil nil)))
    (dolist (row (list
                  ;; strict UTF-8: the ranges of the second octet
                  (list "/%E0%9F%BF" refused)
                  (list "/%E0%A0%80" (list (format nil "/~C" (code-char #x800)) '()))
                  (list "/%F0%8F%BF%BF" refused)
                  (list "/%F0%90%80%80" (list (format nil "/~C" (code-char #x10000)) '()))
                  (list "/%DF%BF" (list (format nil "/~C" (code-char #x7FF)) '()))
                  (list "/%F3%A0%80%81" (list (format nil "/~C" (code-char #xE0001)) '()))
                  ;; an escape may not run past its piece
                  (list "/?a=%4&b=1" refused)
                  (list "/?a%4=1" refused)
                  (list "/?a=%&41=1" refused)
                  (list "/%4?1" refused)
                  (list "/?a+b=1" (list "/" '(("a b" . "1"))))
                  (list "https://h/health" (list "/health" '()))
                  (list "HTTP://h/health" (list "/health" '()))
                  (list "http://h" (list "/" '()))
                  (list "http://h?x=/health" (list "/" '(("x" . "/health"))))))
      (is equal (second row) (tg-parse (first row)) (first row)))))

(defun tg-encode (text)
  "TEXT with every octet of its UTF-8 percent-encoded."
  (format nil "~{%~2,'0X~}"
          (coerce (sb-ext:string-to-octets text :external-format :utf-8) 'list)))

(defun tg-control? (character)
  (let ((code (char-code character)))
    (or (< code 32) (<= 127 code 159))))

(define-test target-property-an-encoded-text-is-decoded-once-or-refused
  "Any text, every octet escaped: it comes back as it was, unless it holds a
control character, or in the path a slash."
  (true (check-property
         "decode" (konbini.lib.test-support:gen-text 12)
         (lambda (text)
           (let ((encoded (tg-encode text))
                 (control? (some #'tg-control? text)))
             (and (equal (tg-parse (concatenate 'string "/" encoded))
                         (if (or control? (find #\/ text))
                             '(nil nil)
                             (list (concatenate 'string "/" text) '())))
                  (equal (tg-parse (concatenate 'string "/?k=" encoded))
                         (if control?
                             '(nil nil)
                             (list "/" (list (cons "k" text))))))))
         :cases 300)))

(define-test target-header-value-joins-the-lines-of-a-name
  (is equal "1,2" (konbini.app::header-value '(("x-a" . "1") ("x-b" . "0") ("x-a" . "2")) "x-a"))
  (is eq nil (konbini.app::header-value '(("x-a" . "1")) "x-c")))

(define-test target-client-request-id-is-letters-digits-and-three-marks
  (dolist (good (list "a" "z" "A" "Z" "0" "9" "." "_" "-" (make-string 64 :initial-element #\a)))
    (true (konbini.app:client-request-id? good) good))
  (dolist (bad (list "@" "/" ":" "[" "`" "{" "a b" "" (make-string 65 :initial-element #\a) nil))
    (false (konbini.app:client-request-id? bad) "~S" bad)))

(define-test target-declared-length-has-at-most-twenty-digits
  (flet ((of (text) (multiple-value-list
                     (konbini.app:declared-length (list (cons "content-length" text))))))
    (is equal '(99999999999999999999 t) (of (make-string 20 :initial-element #\9)))
    (is equal '(nil nil) (of (make-string 21 :initial-element #\9)))
    (is equal '(nil nil) (of (make-string 21 :initial-element #\0)))))

(define-test target-host-form
  (dolist (row '((nil :plain) ("" :plain) ("h" :plain) ("h:80" :plain) ("127.0.0.1:8080" :plain)
                 ("h:" :plain) ("[::1]" :bracketed) ("[::1]:8080" :bracketed)
                 ("[2001:db8::a:1]:" :bracketed) ("[::ffff:127.0.0.1]" :bracketed)
                 ("a:b:c" :malformed) ("::1" :malformed) ("h:x" :malformed)
                 ("[::1" :malformed) ("::1]" :malformed) ("[::1]x" :malformed)
                 ("[::1]:8x" :malformed) ("[abc]" :malformed) ("[::g]" :malformed)
                 ("[]:80" :malformed) ("x[::1]" :malformed)))
    (is eq (second row) (konbini.app::host-form (first row)) "~S" (first row))))

(define-test target-the-query-string-is-the-query-as-it-was-sent
  (dolist (row '(("/a" nil) ("/a?" "") ("/a?x=1&y=%41+b" "x=1&y=%41+b") ("/?a?b" "a?b")
                 ("http://h/a?b=/c" "b=/c") ("http://h?x=1" "x=1") ("http://h" nil)))
    (is equal (second row) (konbini.app:request-query-string (first row)) "~A" (first row))))

(define-test target-exported-functions-check-their-arguments
  (fail (konbini.app:request-query-string nil) type-error)
  (fail (konbini.app:handler-response '(200 () "") "non-json") type-error)
  (fail (konbini.app:problem-response "problem") type-error)
  (fail (konbini.app:declared-length :headers) type-error)
  (fail (konbini.app:handle-arrival! :application '()) type-error)
  (fail (konbini.app:handle-arrival! (dp-application) :arrival) type-error))
