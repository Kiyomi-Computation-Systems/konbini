(in-package #:konbini.service.koseki.tests)

;;;; The canaries of Koseki's secrets, and the search of its log. The search itself, and what it does
;;;; not find, is konbini.lib.test-support/canary, which the application's tests use too.

;;; The identifier is public; the derived canaries need one.
(defparameter *canary-credential-id* "0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c05")

(defun koseki-canaries ()
  "The canaries of the secrets a test supplies, then those of the texts Koseki derives from
them and puts on the wire: the three credential texts and the session's CSRF token. A test
that issues a credential of its own gives its text where it is. A secret has 32 octets
(ADR 0004: 256 bits). Each supplied value has a + in its Base64, so that it differs from its
Base64url."
  (flet ((value (name)
           (subseq (concatenate 'string "canary~~~" name "~~~~~~~~~~~~~~~~~~~~~~~") 0 32)))
    (flet ((credential (kind name)
             (make-credential kind *canary-credential-id* (utf-8 (value name)))))
      (let ((session (credential :session "session-secret")))
        (append
         (list (make-canary "password" "canary~~~password~~~"))
         (mapcar (lambda (name) (make-canary name (value name)))
                 '("session-secret" "api-token-secret" "setup-token-secret"
                   "session-verifier-key" "token-verifier-key"))
         (list (make-canary "session-text" (credential-text session))
               (make-canary "api-token-text"
                            (credential-text (credential :api-token "api-token-secret")))
               (make-canary "setup-token-text"
                            (credential-text (credential :setup-token "setup-token-secret")))
               (make-canary "csrf-token" (csrf-token session))))))))

(defun search-log (search recorder)
  "The findings in the lines of the events of RECORDER."
  (alexandria:mappend (lambda (event)
                        (search-content search (format nil "log event ~A" (event-code event))
                                        (encode-event event)))
                      (recorded-events recorder)))
