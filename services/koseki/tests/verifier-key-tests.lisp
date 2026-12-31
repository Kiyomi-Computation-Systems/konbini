(in-package #:konbini.service.koseki.tests)

;;;; The verifiers.

(defun verifier-test-keys ()
  (flet ((key (label octet) (make-verifier-key label (credential-secret-of octet))))
    (make-verifier-keys :session (key "s1" 1) :token (key "t2" 2) :previous-token (key "t1" 3))))

(define-test a-setup-token-and-an-api-token-of-one-secret-have-different-verifiers
  ;; the same identifier too: with another one the test could not see the label dropped
  (let ((keys (verifier-test-keys)))
    (flet ((verifier (kind)
             (multiple-value-list
              (make-verifier keys (make-credential kind *credential-id*
                                                   (credential-secret-of 7))))))
      (destructuring-bind (api-verifier api-label) (verifier :api-token)
        (destructuring-bind (setup-verifier setup-label) (verifier :setup-token)
          (is equal '("t2" "t2") (list api-label setup-label))
          (is = 32 (length api-verifier))
          (false (equalp api-verifier setup-verifier)))))))

;;; Owner question 5.2, the recommended option A: the literal digests. Another answer changes
;;; %VERIFIER-OCTETS and this group.

(defun verifier-hex (octets)
  (format nil "~(~{~2,'0x~}~)" (coerce octets 'list)))

(defun verifier-key-of (label octet)
  (make-verifier-key label (credential-secret-of octet)))

(defun verifier-credential (kind)
  (make-credential kind *credential-id* (credential-counting-secret)))

(define-test each-verifier-is-the-pinned-digest
  (let ((keys (make-verifier-keys :session (verifier-key-of "s1" #x11)
                                  :token (verifier-key-of "t1" #x22))))
    (is string= "1e5ade28c189ffdb50c057b583ce9b2e75f93acf0e31a09bfa7060e63138752a"
        (verifier-hex (make-verifier keys (verifier-credential :session)))))
  (let ((keys (make-verifier-keys :session (verifier-key-of "s1" #x22)
                                  :token (verifier-key-of "t1" #x11))))
    (is string= "187ae1e97b1873898126deb0613a825ee7d6ea3ddea97dc868fd5a721ad30d03"
        (verifier-hex (make-verifier keys (verifier-credential :api-token))))
    (is string= "fdaf316e4c943a04ba32f4599315aa6b8cb9bb148dcf4e5e48f02a7a935bfd51"
        (verifier-hex (make-verifier keys (verifier-credential :setup-token))))))

;;; The generations and the comparison

(define-test a-verifier-matches-under-the-named-generation-only
  (let* ((old (make-verifier-keys :session (verifier-key-of "s1" 1)
                                  :token (verifier-key-of "t1" 3)))
         (now (verifier-test-keys))
         (credential (verifier-credential :api-token))
         (stored (make-verifier old credential))
         (fresh (make-verifier now credential)))
    (true (verifier-matches? now credential "t1" stored))
    (true (verifier-matches? now credential "t2" fresh))
    ;; the previous key is not tried when another generation is named, nor the current one
    (false (verifier-matches? now credential "t2" stored))
    (false (verifier-matches? now credential "t1" fresh))
    (false (verifier-matches? now credential "t0" fresh))
    (false (verifier-matches? now credential nil fresh))
    (false (verifier-matches? now credential "t2" nil))
    (false (verifier-matches? now credential nil nil))))

(define-test another-secret-identifier-or-kind-does-not-match
  (let* ((keys (verifier-test-keys))
         (credential (verifier-credential :api-token))
         (stored (make-verifier keys credential)))
    (flet ((matches? (kind id secret)
             (verifier-matches? keys (make-credential kind id secret) "t2" stored)))
      (true (matches? :api-token *credential-id* (credential-counting-secret)))
      (false (matches? :api-token *credential-id* (credential-secret-of 9)))
      (false (matches? :api-token "0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c06"
                       (credential-counting-secret)))
      (false (matches? :setup-token *credential-id* (credential-counting-secret))))))

(defun verifier-calls (name function)
  "The number of calls of the function NAME while FUNCTION runs."
  (let ((calls 0))
    (sb-int:encapsulate name 'verifier-count
                        (lambda (next &rest arguments)
                          (incf calls)
                          (apply next arguments)))
    (unwind-protect (funcall function)
      (sb-int:unencapsulate name 'verifier-count))
    calls))

(define-test every-answer-takes-one-hmac-and-one-constant-time-comparison
  (let* ((keys (verifier-test-keys))
         (credential (verifier-credential :api-token))
         (stored (make-verifier keys credential)))
    (dolist (case (list (list "t2" stored) (list "t1" stored) (list "t0" stored) (list nil nil)))
      (destructuring-bind (generation verifier) case
        (flet ((ask () (verifier-matches? keys credential generation verifier)))
          (is = 1 (verifier-calls 'ironclad:constant-time-equal #'ask))
          (is = 1 (verifier-calls 'ironclad:make-mac #'ask)))))))

;;; The keys

(define-test each-kind-accepts-the-current-generation-first
  (let ((keys (verifier-test-keys)))
    (is equal '("s1") (accepted-generations keys :session))
    (is equal '("t2" "t1") (accepted-generations keys :api-token))
    (is equal '("t2" "t1") (accepted-generations keys :setup-token))))

(defun verifier-refusal (&rest arguments)
  "The reason and names with which MAKE-VERIFIER-KEYS refuses ARGUMENTS, or NIL."
  (handler-case (progn (apply #'make-verifier-keys arguments) nil)
    (verifier-keys-invalid (condition)
      (list (verifier-keys-invalid-reason condition) (verifier-keys-invalid-names condition)))))

(define-test keys-that-cannot-be-used-together-are-refused
  (let ((s1 (verifier-key-of "s1" 1))
        (t1 (verifier-key-of "t1" 2)))
    (is equal nil (verifier-refusal :session s1 :token t1))
    ;; a session's and a token's generation may share a label
    (is equal nil (verifier-refusal :session s1 :token (verifier-key-of "s1" 2)))
    (is equal '(:same-label ("session" "previous-session"))
        (verifier-refusal :session s1 :previous-session (verifier-key-of "s1" 5) :token t1))
    (is equal '(:same-label ("token" "previous-token"))
        (verifier-refusal :session s1 :token t1 :previous-token (verifier-key-of "t1" 5)))
    (is equal '(:same-key ("session" "token"))
        (verifier-refusal :session s1 :token (verifier-key-of "t1" 1)))
    (is equal '(:same-key ("previous-session" "previous-token"))
        (verifier-refusal :session s1 :previous-session (verifier-key-of "s0" 7)
                          :token t1 :previous-token (verifier-key-of "t0" 7)))))

(define-test a-key-holds-a-copy-and-a-label-of-the-allowed-form
  (let* ((octets (credential-secret-of 1))
         (keys (make-verifier-keys :session (make-verifier-key "s1" octets)
                                   :token (verifier-key-of "t1" 2)))
         (credential (verifier-credential :session))
         (stored (make-verifier keys credential)))
    (fill octets 0)
    (true (equalp stored (make-verifier keys credential))))
  (dolist (label (list "a" "2026-12" (make-string 32 :initial-element #\a)))
    (true (make-verifier-key label (credential-secret-of 1))))
  (dolist (label (list "" "A" "a b" "a_b" (make-string 33 :initial-element #\a)
                       (string (code-char 233))))
    (credential-refusal-is-silent
     "a label" (lambda () (make-verifier-key label (credential-secret-of 1))))))

(define-test a-key-and-a-refused-argument-are-not-shown
  (let ((key (verifier-key-of "s1" 7))
        (keys (verifier-test-keys)))
    (dolist (shown (list (prin1-to-string key) (prin1-to-string keys)
                         (with-output-to-string (out) (describe key out))))
      (false (search "7 7 7" shown))))
  (credential-refusal-is-silent
   "a text as octets" (lambda () (make-verifier-key "s1" *credential-canary*)))
  (credential-refusal-is-silent
   "octets as label" (lambda () (make-verifier-key *credential-canary* *credential-canary*)))
  (credential-refusal-is-silent
   "a text as a key" (lambda () (make-verifier-keys :session *credential-canary*
                                                    :token (verifier-key-of "t1" 2))))
  (credential-refusal-is-silent
   "no credential" (lambda () (make-verifier (verifier-test-keys) *credential-canary*)))
  (credential-refusal-is-silent
   "a text as verifier" (lambda () (verifier-matches? (verifier-test-keys)
                                                      (verifier-credential :session)
                                                      "s1" *credential-canary*))))
