(in-package #:konbini.service.koseki.tests)

;;;; The session cookie.

(define-test the-session-cookie-has-every-attribute-and-no-domain
  (is equal "__Host-konbini_session=abc_-9; Path=/; Secure; HttpOnly; SameSite=Lax; Max-Age=300"
      (session-cookie "abc_-9" 300))
  (is equal "__Host-konbini_session=; Path=/; Secure; HttpOnly; SameSite=Lax; Max-Age=0"
      (cleared-session-cookie)))

(define-test a-text-that-could-add-an-attribute-is-refused-and-not-shown
  (dolist (text (list "" "canary; Domain=example.org" "canary=1" "canary 1" "canary,1"
                      (format nil "canary~%Set-Cookie: a=b") (format nil "canary~C" (code-char 233))
                      (vector "canary")))
    (credential-refusal-is-silent "a text" (lambda () (session-cookie text 300))))
  (dolist (max-age (list 0 -1 1.5 "canary" nil))
    (credential-refusal-is-silent "a lifetime" (lambda () (session-cookie "abc" max-age))))
  ;; a swapped pair shows neither
  (credential-refusal-is-silent "swapped" (lambda () (session-cookie 300 "canary"))))
