(in-package #:konbini.lib.idempotency.tests)

;;;; The stored response as a value.

(define-test a-stored-response-keeps-its-four-parts
  (let* ((headers (list :location "/a" :etag "\"v1\""))
         (body (octets-of "{}"))
         (response (make-stored-response 201 headers :media-type "application/json" :body body)))
    (setf (second headers) "/b" (aref body 0) 0)
    (is = 201 (stored-response-status response))
    (is equal '(:location "/a" :etag "\"v1\"") (stored-response-headers response))
    (is equal "application/json" (stored-response-media-type response))
    (is equalp (octets-of "{}") (stored-response-body response)))
  (let ((response (make-stored-response 204 '())))
    (is equal '(204 () nil nil)
        (list (stored-response-status response) (stored-response-headers response)
              (stored-response-media-type response) (stored-response-body response)))))

(define-test a-response-below-the-librarys-floor-is-not-stored
  (flet ((check (member status headers &rest rest)
           (is eq member
               (invalid-member (lambda () (apply #'make-stored-response status headers rest)))
               "~S ~S ~S" status headers rest)))
    (dolist (status '(nil 199 600 "200" 200.0)) (check :status status '()))
    (dolist (status '(200 204 409 599)) (check nil status '()))
    (dolist (headers (list 5 '(:etag) '("etag" "a") '(:|etag| "a") '(:etag "") '(:etag nil)
                           '(:etag "a" :etag "b") '(:e_tag "a") '(:|| "a") '(:etag . 5)
                           (list :etag (format nil "a~%b")) (list :etag (string (code-char 13)))
                           (list :etag (string (code-char 256))) (list :etag (string (code-char 127)))
                           ;; a secret, the listener's own, and the media type's place
                           '(:set-cookie "a") '(:content-length "2")
                           '(:transfer-encoding "chunked") '(:connection "close")
                           '(:server "a") '(:date "a") '(:content-type "application/json")))
      (check :headers 200 headers))
    (check nil 200 (list :x-1 (format nil "a: b~Cé" #\Tab)))
    ;; a status without content has none
    (dolist (status '(204 205 304))
      (check nil status '(:etag "a"))
      (check :body status '() :media-type "text/plain")
      (check :body status '() :media-type "text/plain" :body (octets-of))
      (check :body status '() :media-type "text/plain" :body (octets-of "a")))
    ;; the two come together
    (check :media-type 200 '() :body (octets-of "a"))
    (check :body 200 '() :media-type "text/plain")
    (check :body 200 '() :media-type "text/plain" :body "text")
    (check :media-type 200 '() :media-type "" :body (octets-of "a"))
    (check :media-type 200 '() :media-type 5 :body (octets-of "a"))
    (check nil 200 '() :media-type "text/plain" :body (octets-of))))
