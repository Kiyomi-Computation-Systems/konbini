(in-package #:konbini.service.koseki.tests)

;;;; The CSRF token.

(define-test a-csrf-token-is-good-for-its-own-session-only
  (flet ((session (octet)
           (make-credential :session *credential-id* (credential-secret-of octet))))
    (let ((token (csrf-token (session 1))))
      (true (csrf-token-matches? (session 1) token))
      (false (csrf-token-matches? (session 2) token))
      (false (csrf-token-matches? (session 1) nil)))))

;;; Owner question 5.3, the recommended option A: the literal token. Another answer changes
;;; CSRF-TOKEN and this group.

(define-test the-csrf-token-is-the-pinned-one
  (is string= "eCT3E2KbNPH_2olpWl8uMMcXnYKwxHKEPI7fweba3bE"
      (csrf-token (make-credential :session *credential-id* (credential-counting-secret)))))

;;; The comparison

(define-test only-the-whole-token-matches-and-in-constant-time
  (let* ((credential (verifier-credential :session))
         (token (csrf-token credential)))
    (dolist (text (list "" (subseq token 1) (concatenate 'string token "A")
                        (format nil "~A, ~A" token token)
                        (concatenate 'string (subseq token 1) (string (code-char 233)))
                        (concatenate 'string (subseq token 0 42) "F")
                        (make-string 1000000 :initial-element #\a)
                        (vector token)))
      (false (csrf-token-matches? credential text)))
    (is = 1 (verifier-calls 'ironclad:constant-time-equal
                            (lambda () (csrf-token-matches? credential token))))))

(define-test a-csrf-token-is-of-a-session-only
  (dolist (kind '(:api-token :setup-token))
    (let ((other (verifier-credential kind)))
      (credential-refusal-is-silent "a token" (lambda () (csrf-token other)))
      (credential-refusal-is-silent "a token" (lambda () (csrf-token-matches? other "x")))))
  (credential-refusal-is-silent "a text" (lambda () (csrf-token *credential-canary*))))
