(in-package #:konbini.service.koseki.tests)

;;;; Which half of the authenticator answers a request. The helpers are prefixed BEARER-.

(define-test a-bearer-is-read-from-its-header-and-from-nothing-else
  ;; RFC 9110, 11.4: the scheme in any case, one space or more
  (let ((long (make-string 92 :initial-element #\a)))
    (is equal '("x" "x" "x" "x y" "x,Bearer y" "")
        (mapcar #'presented-bearer-text
                (list "Bearer x" "bEARER x" "Bearer    x" "Bearer x y" "Bearer x,Bearer y"
                      (concatenate 'string "Bearer " long "a"))))
    (is equal long (presented-bearer-text (concatenate 'string "Bearer " long)))
    (is equal '(nil nil nil nil nil nil nil nil)
        (mapcar #'presented-bearer-text
                (list "" "Bearer" "Bearer " "Bearer   " "Bearerx y" "Basic YTpi" " Bearer x"
                      (format nil "Bearer~Cx" #\Tab)))))
  (credential-refusal-is-silent "a header" (lambda () (presented-bearer-text '("canary")))))

(defun bearer-header (credential)
  (concatenate 'string "Bearer " (credential-text credential)))

(defun bearer-answered (function answer)
  "What FUNCTION answers, with ANSWER, a function of the credential, in the place of TOKEN-ANSWER,
and the credentials that it was given."
  (let ((given '()))
    (sb-int:encapsulate 'token-answer 'bearer-answered
                        (lambda (next service credential request-id)
                          (declare (ignore next service))
                          (is equal +store-request-id+ request-id)
                          (push credential given)
                          (funcall answer credential)))
    (unwind-protect (values (funcall function) given)
      (sb-int:unencapsulate 'token-answer 'bearer-answered))))

(defun bearer-context ()
  (fixture-request-context :subject-id +store-other-subject+))

(define-test an-api-token-is-answered-by-its-own-half-and-the-cookie-is-not-looked-at
  ;; Decision 23; ADR 0004. WATCHED: the cookie tried after a token that was refused; the credential
  ;; kept
  (call-with-authentication
   (lambda (service connection credential recorder path)
     (declare (ignore connection path))
     (let ((token (store-token-credential :api-token))
           (cookie (authentication-cookie (credential-text credential))))
       (flet ((ask (answer)
                (bearer-answered
                 (lambda ()
                   (authentication-of service :authorization (bearer-header token) :cookie cookie
                                              :method :post))
                 answer)))
         ;; no CSRF token is asked of it, and its private value says that there is no session
         ;; WATCHED: no private value at all
         (multiple-value-bind (answer given)
             (ask (lambda (credential)
                    (is equal (credential-text token) (credential-text credential))
                    (values :pass (bearer-context))))
           (is equal (list :pass +store-other-subject+ (list :session-id nil)) answer)
           (is = 1 (length given))
           (dolist (one given) (true (redaction-wiped? (lambda () (credential-text one))))))
         (is equal '() (authentication-events recorder))
         (multiple-value-bind (answer given) (ask (constantly :refuse))
           (is equal '(:refuse "unauthorized") answer)
           (dolist (one given) (true (redaction-wiped? (lambda () (credential-text one))))))
         (is equal (list (list :info "authentication_refused"
                               (cons "request_id" +store-request-id+)))
             (authentication-events recorder)))))))

(define-test no-other-bearer-reaches-the-half-of-the-tokens
  (call-with-authentication
   (lambda (service connection credential recorder path)
     (declare (ignore connection recorder path))
     (let ((good (bearer-header (store-token-credential :api-token)))
           (cookie (authentication-cookie (credential-text credential))))
       (dolist (header (list (bearer-header credential)
                             (bearer-header (store-token-credential :setup-token))
                             (concatenate 'string good " ") (concatenate 'string good "," good)
                             (concatenate 'string "Basic" (subseq good 6)) (subseq good 7) ""
                             "Bearer"))
         (multiple-value-bind (answer given)
             (bearer-answered (lambda ()
                                (authentication-of service :authorization header :cookie cookie))
                              (constantly :refuse))
           (is equal '(:refuse "unauthorized") answer)
           (is equal '() given)))))))
