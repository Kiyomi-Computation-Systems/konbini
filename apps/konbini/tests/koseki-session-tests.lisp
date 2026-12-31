(in-package #:konbini.app.tests)

;;;; A session of Koseki on another service's protected operation (WP23). The helpers are prefixed
;;;; KSS-.

(define-test a-session-cookie-arrives-on-a-real-listener-as-one-line-unchanged
  ;; "Shown first by a test" (the plan, WP23). It needs nothing of WP23 and passes already
  (ks-call-with-application
   (lambda (application port events path)
     (declare (ignore application events path))
     (multiple-value-bind (status headers) (au-send port :get "/api/v1/vault/cookie")
       (is eql 200 status)
       (is equal (list (konbini.service.koseki.http:session-cookie "abc_-9" 300))
           (mapcar #'cdr (remove "set-cookie" headers :key #'car :test-not #'string=)))))))

(define-test a-protected-operation-sees-exactly-the-subject-of-the-session
  ;; The starting test of WP23
  (ks-call-with-application
   (lambda (application port events path)
     (let ((cookie (ks-cookie-header (ks-add-session! application path))))
       (is eql 401 (au-send port :get "/api/v1/vault/caller"))
       (is equal '() (bz-events-of events "request_failed"))
       (multiple-value-bind (status headers body)
           (au-send port :get "/api/v1/vault/caller" cookie)
         (declare (ignore headers))
         (is eql 200 status)
         (is equal (format nil "{\"subject_id\":\"~A\",\"admin\":false}" +ks-subject+) body))))))

(defun kss-execute! (path statement &rest parameters)
  "Run STATEMENT on the database at PATH."
  (let ((connection (konbini.lib.sqlite:open-connection! path :worker)))
    (unwind-protect (apply #'konbini.lib.sqlite:execute! connection statement parameters)
      (konbini.lib.sqlite:close-connection! connection))))

(defun kss-answer (port method target &rest headers)
  "The status, the text of the body with the request's identifier replaced, and the identifier."
  (multiple-value-bind (status headers body) (apply #'au-send port method target headers)
    (let ((id (cdr (assoc "x-request-id" headers :test #'string=))))
      (list status (kss-without body id) id))))

(defun kss-without (body id)
  "BODY with \"ID\" in each place where it holds ID, the identifier of its request."
  (with-output-to-string (out)
    (serapeum:nlet next ((start 0))
      (let ((found (search id body :start2 start)))
        (write-string body out :start start :end found)
        (when found
          (write-string "ID" out)
          (next (+ found (length id))))))))

(defun kss-call-counting (function)
  "Call FUNCTION with a function of no arguments that answers how often VAULT's handler has run."
  (let ((calls (list 0)))
    (sb-int:encapsulate 'ks-caller 'kss-count
                        (lambda (next &rest arguments)
                          (sb-ext:atomic-incf (car calls))
                          (apply next arguments)))
    (unwind-protect (funcall function (lambda () (car calls)))
      (sb-int:unencapsulate 'ks-caller 'kss-count))))

(defun kss-another-text (kind octet &optional (id +ks-session+))
  "The text of a credential of KIND that Koseki did not issue."
  (konbini.service.koseki:credential-text
   (konbini.service.koseki:make-credential
    kind id (make-array 32 :element-type '(unsigned-byte 8) :initial-element octet))))

(defun kss-cookie (text)
  (cons "Cookie" (concatenate 'string "__Host-konbini_session=" text)))

(define-test every-refused-session-is-one-401-before-any-handler-runs
  ;; ADR 0004 AC 1 and AC 3
  (kss-call-counting
   (lambda (calls)
     (ks-call-with-application
      (lambda (application port events path)
        (let* ((credential (ks-add-session! application path))
               (good (ks-cookie-header credential))
               (now (funcall (konbini.app::application-runtime-wall-clock application)))
               (none (kss-answer port :get "/api/v1/vault/caller")))
          (is eql 401 (first none))
          (flet ((refused! (what &rest headers)
                   (let ((answer (apply #'kss-answer port :get "/api/v1/vault/caller" headers)))
                     (is equal (subseq none 0 2) (subseq answer 0 2) "~A" what)
                     (is equal (third answer)
                         (kss-last-refused events) "~A: its event" what))))
            (refused! "malformed" (kss-cookie "abc"))
            (refused! "another secret" (kss-cookie (kss-another-text :session 8)))
            (refused! "no such session"
                      (kss-cookie (kss-another-text :session 9 +ks-subject+)))
            (refused! "another kind" (kss-cookie (kss-another-text :api-token 9)))
            (refused! "a bearer beside it" good (cons "Authorization" "Bearer x"))
            ;; each stands alone: the row is made good before the next
            (dolist (change '("UPDATE sessions SET generation = 's0'"
                              "UPDATE sessions SET revoked_at_ms = 1"
                              "UPDATE sessions SET issued_at_ms = 1"
                              "UPDATE sessions SET last_used_at_ms = 1"
                              "UPDATE accounts SET state = 'disabled'"
                              "UPDATE accounts SET state = 'deletion-pending'"))
              (kss-execute! path change)
              (refused! change good)
              (kss-execute! path "UPDATE accounts SET state = 'active'")
              (kss-execute! path "UPDATE sessions SET generation = 's1', revoked_at_ms = NULL, issued_at_ms = ?, last_used_at_ms = ?" now now))
            (is eql 0 (funcall calls))
            (is eql 200 (first (kss-answer port :get "/api/v1/vault/caller" good)))
            (is eql 1 (funcall calls)))))))))

(defun kss-last-refused (events)
  "The request identifier of the last event authentication_refused, which holds nothing else."
  (let ((event (car (last (bz-events-of events "authentication_refused")))))
    (kss-event-id event)))

(defun kss-event-id (event)
  "The identifier in EVENT when it holds nothing beside it but the service's name, which the
application adds; else EVENT."
  (let ((fields (cddr event)))
    (if (equal '("service" "koseki" "request_id") (butlast fields))
        (car (last fields))
        event)))

(define-test an-unsafe-request-needs-the-csrf-token-of-its-session-and-the-origin
  ;; ADR 0004 AC 5
  (kss-call-counting
   (lambda (calls)
     (ks-call-with-application
      (lambda (application port events path)
        (declare (ignore events))
        (let* ((credential (ks-add-session! application path))
               (good (ks-cookie-header credential))
               (token (cons "X-CSRF-Token" (konbini.service.koseki:csrf-token credential)))
               (origin (cons "Origin" +st-origin+)))
          (flet ((status (&rest headers)
                   (first (apply #'kss-answer port :post "/api/v1/vault/mark" headers))))
            (is eql 403 (status good origin))
            (is eql 403 (status good origin (cons "X-CSRF-Token" "another")))
            (is eql 403 (status good token (cons "Origin" "https://evil.example")))
            (is eql 403 (status good token))
            ;; who has no session is told nothing of the token
            (is eql 401 (status origin token))
            (is eql 0 (funcall calls))
            (is eql 200 (status good token origin))
            (is eql 1 (funcall calls))
            ;; a safe request needs neither
            (is eql 200 (first (kss-answer port :get "/api/v1/vault/caller" good))))))))))

(defun kss-shorten! (application)
  "BZ-SHORTEN! for Koseki, whose pool has one connection here."
  (bz-shorten-pool! (konbini.service.koseki:koseki-pool (spine-service application "koseki"))))

(define-test a-session-that-cannot-be-touched-is-503-and-reaches-no-handler
  ;; SES-02; MD-LIF-22
  (kss-call-counting
   (lambda (calls)
     (ks-call-with-application
      (lambda (application port events path)
        (declare (ignore events))
        (let ((good (ks-cookie-header (ks-add-session! application path))))
          (flet ((status () (first (kss-answer port :get "/api/v1/vault/caller" good))))
            (kss-shorten! application)
            ;; another writer holds the database: no touch is due, so none is missed
            (bz-call-holding-write! path (lambda () (is eql 200 (status))))
            (is eql 1 (funcall calls))
            (kss-execute! path "UPDATE sessions SET last_used_at_ms = last_used_at_ms - 61000")
            (bz-call-holding-write! path (lambda () (is eql 503 (status))))
            (is eql 1 (funcall calls))
            (is eql 200 (status))
            (is eql 2 (funcall calls)))))
      '(("koseki.database.pool-size" . "1"))))))

(define-test an-administrator-is-one-and-a-failed-session-is-counted-by-no-budget
  ;; ADR 0004 AC 9; SES-06: "never rate-limited"
  (ks-call-with-application
   (lambda (application port events path)
     (declare (ignore events))
     (let ((good (ks-cookie-header (ks-add-session! application path))))
       (kss-execute! path "INSERT INTO account_permissions VALUES (?, 'admin')" +ks-subject+)
       (dotimes (index 12)
         (is eql 401 (first (kss-answer port :get "/api/v1/vault/caller"
                                        (kss-cookie (kss-another-text :session 8))))))
       (is equal (list 200 (format nil "{\"subject_id\":\"~A\",\"admin\":true}" +ks-subject+))
           (subseq (kss-answer port :get "/api/v1/vault/caller" good) 0 2))))
   '(("koseki.auth.max-failures-per-client" . "10")
     ("koseki.auth.max-failures-per-login-and-client" . "3"))))

(define-test no-answer-and-no-event-holds-a-secret-of-the-session
  (ks-call-with-application
   (lambda (application port events path)
     (let* ((credential (ks-add-session! application path))
            (good (ks-cookie-header credential))
            (text (konbini.service.koseki:credential-text credential))
            (token (konbini.service.koseki:csrf-token credential))
            (answers
              (list (multiple-value-list (au-send port :get "/api/v1/vault/caller" good))
                    (multiple-value-list (au-send port :post "/api/v1/vault/mark" good
                                                  (cons "X-CSRF-Token" token)))
                    (multiple-value-list (au-send port :get "/api/v1/vault/caller"
                                                  (cons "Authorization"
                                                        (concatenate 'string "Bearer " text))))
                    (multiple-value-list (au-send port :get "/api/v1/vault/caller"
                                                  (kss-cookie (concatenate 'string text "x")))))))
       (is equal '(200 403 401 401) (mapcar #'first answers))
       (dolist (secret (list text (subseq text (- (length text) 43)) token))
         (false (st-holds? answers secret))
         (false (st-holds? (funcall events) secret)))))))
