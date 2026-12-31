(in-package #:konbini.service.koseki.tests)

;;;; When a session is good. The numbers are the model's. The helpers are prefixed SESSION-RULE-.

(define-test a-session-ends-at-its-idle-and-at-its-absolute-lifetime-and-not-before
  ;; WATCHED: the idle comparison off by one (the plan's first watched failure of WP23)
  (flet ((good? (now) (and (session-effective? 1000 5000 now 9000 2000) t)))
    (is eq t (good? 6999))
    (is eq nil (good? 7000)))
  (flet ((good? (now) (and (session-effective? 1000 9500 now 9000 2000) t)))
    (is eq t (good? 9999))
    (is eq nil (good? 10000))))

(define-test a-clock-set-back-does-not-end-a-session
  (true (session-effective? 1000 5000 999 9000 2000))
  (true (session-effective? 1000 5000 0 9000 2000))
  (false (touch-due? 5000 4999))
  (false (touch-due? 5000 0)))

(define-test a-touch-is-due-after-more-than-sixty-seconds
  (false (touch-due? 5000 5000))
  (false (touch-due? 5000 65000))
  (true (touch-due? 5000 65001)))

(define-test the-cookie-lives-for-what-remains-of-the-absolute-lifetime
  (is eql 300 (remaining-session-seconds 5000 5000 300000))
  (is eql 299 (remaining-session-seconds 5000 5001 300000))
  (is eql 299 (remaining-session-seconds 5000 6000 300000))
  (is eql 1 (remaining-session-seconds 5000 304000 300000))
  ;; never less than SESSION-COOKIE takes
  (is eql 1 (remaining-session-seconds 5000 304001 300000))
  (is eql 1 (remaining-session-seconds 5000 305000 300000))
  (is eql 1 (remaining-session-seconds 5000 999999 300000)))

(defparameter *session-rule-good*
  '(:verified? t :revoked? nil :account-active? t :effective? t :touch-due? nil :csrf-passes? t)
  "The facts of a session that passes and needs no write.")

(defun session-rule-judge (&rest facts)
  "JUDGE-SESSION of FACTS and, for every other fact, *SESSION-RULE-GOOD*."
  (apply #'judge-session (append facts *session-rule-good*)))

(define-test each-fact-of-a-session-is-judged-in-its-place
  (session-rule-each
   '((:pass)
     (:pass-and-touch :touch-due? t)
     (:refuse :verified? nil)
     (:refuse :revoked? t)
     (:revoke :effective? nil)
     (:refuse :account-active? nil)
     (:forbid :csrf-passes? nil)
     ;; the order: a wrong verifier revokes nothing, and learns nothing of the account
     (:refuse :verified? nil :effective? nil)
     (:refuse :verified? nil :csrf-passes? nil)
     (:refuse :revoked? t :effective? nil)
     (:refuse :revoked? t :csrf-passes? nil)
     ;; an expired session is revoked whatever its account and whatever the token
     (:revoke :effective? nil :account-active? nil)
     (:revoke :effective? nil :csrf-passes? nil)
     (:revoke :effective? nil :touch-due? t)
     (:refuse :account-active? nil :csrf-passes? nil)
     (:refuse :account-active? nil :touch-due? t)
     ;; decision 23: a refusal touches nothing
     (:forbid :csrf-passes? nil :touch-due? t))
   (lambda (expected facts) (is eq expected (apply #'session-rule-judge facts) "~S" facts))))

(defun session-rule-each (cases function)
  (dolist (case cases) (funcall function (first case) (rest case))))

(define-test a-fact-left-out-is-an-error-and-no-verdict
  (dolist (fact '(:verified? :revoked? :account-active? :effective? :touch-due? :csrf-passes?))
    (let ((facts (alexandria:remove-from-plist *session-rule-good* fact)))
      (is eq :signalled (handler-case (apply #'judge-session facts)
                          (error () :signalled))
          "~S was left out" fact))))
