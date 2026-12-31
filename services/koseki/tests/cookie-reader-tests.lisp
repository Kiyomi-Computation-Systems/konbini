(in-package #:konbini.service.koseki.tests)

;;;; Reading the session cookie.

(define-test the-one-session-cookie-is-found-among-others-and-two-are-none
  ;; WATCHED: take the first of two
  (is equal "abc" (presented-session-text "__Host-konbini_session=abc"))
  (is equal "abc" (presented-session-text "a=1; __Host-konbini_session=abc; b=2"))
  (is equal nil (presented-session-text nil))
  (is equal nil (presented-session-text "x__Host-konbini_session=abc; __host-konbini_session=abc"))
  (is equal nil
      (presented-session-text "__Host-konbini_session=abc; __Host-konbini_session=abc")))

(define-test two-session-cookies-are-none-whatever-their-values
  ;; WATCHED: compare the two values, or take the last
  (dolist (header '("__Host-konbini_session=abc; __Host-konbini_session=def"
                    "__Host-konbini_session=; __Host-konbini_session=def"
                    "__Host-konbini_session=abc;__Host-konbini_session="
                    "__Host-konbini_session=abc; a=1; __Host-konbini_session=abc; b=2"
                    "__Host-konbini_session=a; __Host-konbini_session=b; __Host-konbini_session=c"))
    (is equal nil (presented-session-text header) header)))

(define-test a-cookie-pair-is-read-leniently-and-its-value-is-not-judged
  ;; WATCHED: drop the trimming; drop the tab; end a value at a space or a comma; take quotes off
  (is equal "abc" (presented-session-text " 	__Host-konbini_session=abc 	"))
  (is equal "abc" (presented-session-text "a=1;	__Host-konbini_session=abc ;b=2;"))
  (is equal "a b" (presented-session-text "__Host-konbini_session=a b; c=d"))
  (is equal "\"abc\"" (presented-session-text "__Host-konbini_session=\"abc\""))
  (is equal "a=b=" (presented-session-text "__Host-konbini_session=a=b="))
  (is equal " abc" (presented-session-text "__Host-konbini_session= abc"))
  (is equal "" (presented-session-text "__Host-konbini_session="))
  ;; two Cookie lines, joined by a comma, are one value and no second cookie
  (is equal "abc, __Host-konbini_session=def"
      (presented-session-text "__Host-konbini_session=abc, __Host-konbini_session=def")))

(define-test a-pair-that-is-not-the-session-cookie-is-passed-over
  ;; WATCHED: match the name by its beginning, without its case, or in a pair without "="
  (dolist (header '("" ";" ";;;" "=" "=abc" "__Host-konbini_session" "__Host-konbini_session abc"
                    "__Host-konbini_session2=abc" "__Host-konbini_sessio=abc"
                    "__HOST-KONBINI_SESSION=abc" "__Host-konbini_session =abc"
                    "a=__Host-konbini_session=abc" "konbini_session=abc"))
    (is equal nil (presented-session-text header) header))
  ;; a malformed pair takes nothing from the good one
  (is equal "abc"
      (presented-session-text "__Host-konbini_session; =; junk; __Host-konbini_session=abc")))

(define-test a-cookie-header-of-any-length-and-content-is-read-without-a-signal
  ;; WATCHED: recurse outside the tail position
  (is equal nil (presented-session-text (make-string 1000000 :initial-element #\;)))
  (is equal "abc"
      (presented-session-text
       (concatenate 'string (make-string 1000000 :initial-element #\;) "__Host-konbini_session=abc")))
  (is equal ""
      (presented-session-text
       (concatenate 'string "__Host-konbini_session=" (make-string 1000000 :initial-element #\a))))
  (dolist (character (list (code-char 0) (code-char #xD800) (code-char #x10FFFF) #\Newline))
    (is equal (format nil "a~Cb" character)
        (presented-session-text (format nil "__Host-konbini_session=a~Cb" character)))))

(define-test a-cookie-header-that-is-no-string-is-a-type-error-that-does-not-hold-it
  ;; WATCHED: CHECK-TYPE in place of %REQUIRE-UNPRINTED
  (dolist (value (list (vector "canary") (list "canary") 'canary 7))
    (credential-refusal-is-silent "a header" (lambda () (presented-session-text value)))))

(define-test a-value-longer-than-any-credential-is-not-copied
  ;; WATCHED: copy the value first
  (let ((longest (length (credential-text (redaction-credential)))))
    (flet ((read-of (length)
             (presented-session-text
              (format nil "__Host-konbini_session=~A" (make-string length :initial-element #\a)))))
      (is = longest (length (read-of longest)))
      ;; sent and no credential: the empty text, not NIL, which would say none was sent
      (is equal "" (read-of (1+ longest)))
      (is equal "" (read-of 1000000)))))
