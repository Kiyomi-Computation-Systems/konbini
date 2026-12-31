(in-package #:konbini.service.koseki.tests)

;;;; The representation Session.

(define-test a-session-is-shown-by-its-metadata-and-its-csrf-token-only-when-given
  ;; WATCHED: write "csrf_token" as null when it is not given
  (let ((session (make-session :id *canary-credential-id* :subject +store-subject+ :generation "s2"
                               :issued-at +store-now+ :last-used-at (+ 1000 +store-now+))))
    (flet ((text (value)
             (let ((written (write-json value)))
               (if (stringp written)
                   written
                   (sb-ext:octets-to-string written :external-format :utf-8)))))
      (let ((shown (format nil "{\"id\":\"~A\",\"created_at\":\"2026-09-13T14:25:31.482Z\",\"last_used_at\":\"2026-09-13T14:25:32.482Z\",\"key_generation\":\"s2\""
                           *canary-credential-id*)))
        (is equal (concatenate 'string shown "}") (text (session-body session)))
        (is equal (concatenate 'string shown ",\"csrf_token\":\"abc\"}")
            (text (session-body session :csrf-token "abc")))))))

(define-test a-session-body-takes-its-times-and-names-from-the-session-alone
  ;; WATCHED: swap the two times; write the subject or a permission; leave a member out
  (let* ((session (make-session :id "canary-id" :subject "canary-subject"
                                :permissions '(:canary-permission) :generation "s9"
                                :issued-at 0 :last-used-at 60001))
         (body (session-body session :csrf-token "")))
    (is equal '(("id" . "canary-id") ("created_at" . "1970-01-01T00:00:00.000Z")
                ("last_used_at" . "1970-01-01T00:01:00.001Z") ("key_generation" . "s9")
                ("csrf_token" . ""))
        (konbini.lib.json:json-object-members body))))

(define-test a-session-body-refuses-a-wrong-argument-without-showing-it
  ;; WATCHED: leave either argument to JSON-OBJECT-FROM-ALIST, whose report prints it
  (let ((session (make-session :id "i" :subject "s" :generation "g")))
    (dolist (token (list (vector "canary") (list "canary") 'canary 7
                         (format nil "canary~C" (code-char 0))
                         (format nil "canary~C" (code-char #xD800))))
      (credential-refusal-is-silent "a token"
                                    (lambda () (session-body session :csrf-token token))))
    (dolist (value (list "canary" nil (vector "canary")))
      (credential-refusal-is-silent "a session" (lambda () (session-body value))))))
