(in-package #:konbini.service.fake-koseki.tests)

(defmacro with-client ((client &key (signed-in? t)) &body body)
  (let ((directory (gensym "DIRECTORY"))
        (service (gensym "SERVICE")))
    `(with-temporary-directory (,directory)
       (with-started-service (,service (migrated-database ,directory))
         (let ((,client (make-test-client ,service)))
           (setf (client-signed-in? ,client) ,signed-in?)
           ,@body)))))

(define-test the-manifest-declares-its-operations
  (let* ((data (konbini.service.fake-koseki.http:fake-koseki-manifest))
         (operations (getf data :operations)))
    (is equal '((:get "/status" "accounts.getStatus" (:authentication :none))
                (:get "/session" "accounts.getSession"
                 (:authentication :required :principal :session))
                (:get "/audit" "accounts.getAudit" (:authentication :required))
                (:put "/subjects/{subject_id}/state" "accounts.replaceState"
                 (:authentication :required :validator :required :body :json
                  :token-refused-when (((:member-equals "state" "active"))
                                       ((:own-subject "subject_id")))))
                (:post "/sessions" "accounts.createSession"
                 (:authentication :none :body :json :budget :after-parse))
                (:delete "/subjects/{subject_id}/administrator" "accounts.removeAdministrator"
                 (:authentication :required)))
        (mapcar (lambda (operation)
                  (list (getf operation :method) (getf operation :template)
                        (getf operation :operation-id) (getf operation :request)))
                operations))
    (is equal '(:public (:authentication) (:permission :admin) (:authentication) :public
                 (:authentication))
        (mapcar (lambda (operation) (getf operation :policy)) operations))
    (dolist (operation operations)
      (is eq :normal (getf operation :kind)))
    (konbini.lib.http:read-route-manifest data)
    (false (eq data (konbini.service.fake-koseki.http:fake-koseki-manifest)))))

(define-test the-status-answers-the-count
  (with-client (client :signed-in? nil)
    (multiple-value-bind (status headers body) (request! client :get "/status")
      (declare (ignore headers))
      (is = 200 status)
      (is equal "{\"account_count\":0}" (write-json body)))))

(define-test the-session-answers-a-signed-in-subject
  (with-client (client)
    (multiple-value-bind (status headers body) (request! client :get "/session")
      (declare (ignore headers))
      (is = 200 status)
      (is equal "{\"authenticated\":true}" (write-json body)))))

(define-test the-audit-answers-a-signed-in-subject
  ;; the policy is the application's to hold: these stages have no principal
  (with-client (client)
    (multiple-value-bind (status headers body) (request! client :get "/audit")
      (declare (ignore headers))
      (is = 200 status)
      (is equal "{\"entry_count\":0}" (write-json body)))))

(define-test the-session-refuses-without-a-subject
  (with-client (client :signed-in? nil)
    (is equal '(:refused "unauthorized")
        (subseq (multiple-value-list (request! client :get "/session")) 0 2))))

(defun answer-of (values)
  "The status, or the code of the refusal, of VALUES, a list of what REQUEST!
answers."
  (if (eq :refused (first values)) (second values) (first values)))

(define-test the-state-is-refused-to-a-token-by-what-it-asks
  (with-client (client)
    (flet ((put-state (kind subject body &rest headers)
             (setf (client-kind client) kind)
             (answer-of (multiple-value-list
                         (request! client :put (format nil "/subjects/~A/state" subject)
                                   :body body :headers headers))))
           (other () "00000000-0000-7000-8000-0000000000aa"))
      (let ((tag '("if-match" . "\"t\""))
            (active "{\"state\":\"active\"}")
            (disabled "{\"state\":\"disabled\"}"))
        (is equal "forbidden" (put-state :api-token (other) active))
        (is equal "forbidden" (put-state :api-token (other) active tag))
        (is equal "forbidden" (put-state :api-token +fixture-subject-id+ disabled tag))
        (is equal "precondition_required" (put-state :api-token (other) disabled))
        (is equal 200 (put-state :api-token (other) disabled tag))
        (is equal "validation_error" (put-state :api-token (other) "{\"state\":\"x\"}" tag))
        (is equal 200 (put-state :session +fixture-subject-id+ active tag))))))

(define-test a-member-the-body-does-not-take-is-named
  (with-client (client)
    (flet ((issues (method path body &rest headers)
             (destructuring-bind (outcome code issues)
                 (multiple-value-list
                  (request! client method path :body body :headers headers))
               (list outcome code
                     (mapcar (lambda (issue)
                               (list (konbini.lib.http:issue-code issue)
                                     (konbini.lib.http:issue-pointer issue)))
                             issues))))
           (path () "/subjects/00000000-0000-7000-8000-0000000000aa/state"))
      (is equal '(:refused "validation_error" (("unknown_member" "/x")))
          (issues :put (path) "{\"state\":\"disabled\",\"x\":1}" '("if-match" . "\"t\"")))
      (is equal '(:refused "validation_error" (("unknown_member" "/x") ("invalid_body" nil)))
          (issues :put (path) "{\"state\":\"asleep\",\"x\":1}" '("if-match" . "\"t\"")))
      (is equal '(:refused "validation_error" (("unknown_member" "/x")))
          (issues :post "/sessions"
                  "{\"login_name\":\"ada\",\"password\":\"open sesame\",\"x\":1}"))
      ;; no login name to count is refused before the validation
      (is equal '(:refused "malformed_request" ())
          (issues :post "/sessions" "{\"password\":\"no\",\"x\":1}")))))

(define-test the-sign-in-is-held-to-its-budget
  (with-client (client :signed-in? nil)
    (flet ((sign-in (body)
             (answer-of (multiple-value-list (request! client :post "/sessions" :body body)))))
      (let ((good "{\"login_name\":\"ada\",\"password\":\"open sesame\"}")
            (wrong "{\"login_name\":\"ada\",\"password\":\"no\"}"))
        ;; what counts nothing: a success, a body without a key, one that is
        ;; invalid otherwise
        (dotimes (index 4)
          (is equal 200 (sign-in good))
          (is equal "malformed_request" (sign-in "{\"password\":\"no\"}"))
          (is equal "validation_error" (sign-in "{\"login_name\":\"ada\"}")))
        (dotimes (index 3)
          (is equal "unauthorized" (sign-in wrong)))
        ;; spent: before the validation, and for the right password too
        (is equal "rate_limited" (sign-in wrong))
        (is equal "rate_limited" (sign-in good))
        (is equal "rate_limited" (sign-in "{\"login_name\":\"ada\"}"))
        ;; another login name has its own
        (is equal "unauthorized"
            (sign-in "{\"login_name\":\"bob\",\"password\":\"no\"}"))))))

(define-test the-end-of-an-administrator-is-a-204-with-a-tag-or-the-services-own-problem
  (with-client (client)
    (flet ((end (id)
             (multiple-value-list
              (request! client :delete (format nil "/subjects/~A/administrator" id)))))
      (destructuring-bind (status headers body) (end "00000000-0000-7000-8000-0000000000aa")
        (is = 204 status)
        (true (getf headers :etag))
        (is eq nil body))
      (let ((id konbini.service.fake-koseki.http:*sole-administrator-id*))
        (is equal (list :refused "last_admin" '() (list (cons "administrator_id" id)))
            (end id))))))

(define-test the-authenticator-is-made-of-a-fake-koseki-only
  (fail (konbini.service.fake-koseki.http:fake-koseki-authenticator nil) type-error)
  (fail (konbini.service.fake-koseki.http:fake-koseki-authenticator "fake-koseki") type-error))

(define-test the-document-asks-nothing-of-a-request
  (is equal '() (declared-parameters :get "/status"))
  (false (%member-of (composed-document) "paths" (concatenate 'string *mount* "/status")
                     "get" "requestBody"))
  (is equal '() (declared-parameters :get "/audit"))
  (is equal '() (declared-parameters :get "/session"))
  (false (%member-of (composed-document) "paths" (concatenate 'string *mount* "/session")
                     "get" "requestBody")))

(define-test the-administrative-manifest-declares-its-operations
  (let ((operations (getf (konbini.service.fake-koseki.http:fake-koseki-administration-manifest)
                          :operations)))
    (is equal '((:get "/session" "accounts.getAdministratorSession" :administration
                 (:permission :admin) (:authentication :required :principal :session))
                (:delete "/subjects/{subject_id}" "accounts.deleteSubject" :administration
                 (:permission :admin) (:authentication :required)))
        (mapcar (lambda (operation)
                  (list (getf operation :method) (getf operation :template)
                        (getf operation :operation-id) (getf operation :kind)
                        (getf operation :policy) (getf operation :request)))
                operations))))

(define-test the-administrative-operations-answer-as-documented
  (with-client (client)
    (let ((*mount* *group-mount*)
          (id konbini.service.fake-koseki.http:*sole-administrator-id*))
      (is = 200 (request! client :get "/session"))
      (is = 204 (request! client :delete "/subjects/00000000-0000-7000-8000-0000000000aa"))
      (is equal (list :refused "last_admin" '() (list (cons "administrator_id" id)))
          (multiple-value-list
           (request! client :delete (concatenate 'string "/subjects/" id)))))))
