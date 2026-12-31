(in-package #:konbini.service.koseki.tests)

;;;; The secrets of WP28 to WP30 through the stages of their operations (the verification plan,
;;;; "Secret-canary evidence (Koseki)"): each is in the one answer that issues it and in no other
;;;; answer, no event and no column or file of the database. The requests are those of
;;;; idempotency-conformance-tests.lisp. The helpers are prefixed ISSUED-.

(defun issued-send (world operation-id key target parameters body)
  "The status, the headers and the text of the body, or the code of the refusal and the text of the
credential that it describes, of one request of the administrator +STORE-SUBJECT+."
  (destructuring-bind (outcome first &rest more)
      (let ((credential nil))
        (append
         (conforming-send (world-service world) operation-id +store-subject+ key
                          (list target parameters body (constantly nil))
                          (lambda (gate)
                            (lambda (&rest arguments)
                              (multiple-value-bind (judgement value) (apply gate arguments)
                                (when (typep value 'konbini.lib.http:refusal)
                                  (setf credential
                                        (write-json (json-object-from-alist
                                                     (konbini.lib.http:refusal-members value)))))
                                (values judgement value)))))
         (list credential)))
    (if (eq :refused outcome)
        (list first '() (first more))
        (list first (first more) (map 'string #'code-char (second more))))))

(define-test no-secret-of-an-issued-credential-is-anywhere-but-in-its-answer
  ;; FL-KOS-SECRET-01, PST-06, TOK-08; ADR 0012 AC 5 and AC 9. WATCHED: the secret in the metadata of a
  ;; setup token; the text of a new token in an event
  (with-sign-in-world (world)
    (world-account! world :permissions '("admin"))
    (store-account! (world-connection world) :subject +store-other-subject+ :login-name "ren")
    (store-session! (world-connection world) (koseki-verifier-keys (world-service world))
                    (store-credential (conforming-session +store-subject+)))
    (let ((canaries '())
          (answers '()))
      (labels ((send (operation-id key target &optional parameters body)
                 (issued-send world operation-id key target parameters body))
               (issue (operation-id target &optional parameters body)
                 ;; the answer that shows the secret is not searched, but for its headers; the retry is
                 (destructuring-bind (status headers text) (send operation-id "one" target
                                                                 parameters body)
                   (is eql 201 status "~A" operation-id)
                   (let* ((object (parse-json (utf-8 text)))
                          (token (json-object-get object "token")))
                     (push (make-canary (format nil "~A text" operation-id) token) canaries)
                     (push (make-canary (format nil "~A secret" operation-id)
                                        (konbini.lib.http.base64url:base64url-octets
                                         (subseq token (- (length token) 43))))
                           canaries)
                     (push (list operation-id (list status headers "")) answers)
                     (let ((again (send operation-id "one" target parameters body)))
                       (is equal +conforming-secret+ (first again) "~A" operation-id)
                       (push (list operation-id (cons 409 (rest again))) answers))
                     (values (json-object-get object "id") token)))))
        (multiple-value-bind (id setup-text)
            (issue "accounts.createPasswordSetup"
                   (format nil "/api/v1/admin/accounts/subjects/~A/password-setups"
                           +store-other-subject+)
                   (list (cons "subject_id" +store-other-subject+)))
          (declare (ignore id))
          (true (redemption-attempt! world setup-text *redemption-new-password*))
          (false (redemption-attempt! world setup-text *redemption-new-password*))
          (let* ((id (issue "accounts.createApiToken" "/api/v1/accounts/api-tokens" '()
                            "{\"label\":\"laptop\",\"permissions\":[\"admin\"]}"))
                 (target (format nil "/api/v1/accounts/api-tokens/~A/rotation" id))
                 (parameters (list (cons "token_id" id))))
            (issue "accounts.rotateApiToken" target parameters)
            ;; a rotation of what was rotated, with a key of its own
            (is equal "conflict"
                (first (send "accounts.rotateApiToken" "two" target parameters))))
          (let ((search (make-canary-search
                         (list* (make-canary "new-password" *redemption-new-password*)
                                (append canaries (koseki-canaries)))
                         :request-bodies (list (redemption-body setup-text
                                                                *redemption-new-password*)))))
            (is = 6 (length answers))
            (dolist (answer answers)
              (is equal '() (search-answer search (first answer) (second answer))))
            (is = 1 (length (world-events world)))
            (is equal '() (search-log search (world-recorder world)))
            (is = 3 (query-value (world-connection world)
                                 "SELECT count(*) FROM idempotency_records"))
            (close-connection! (world-connection world))
            (true (store-log-held? (world-path world)))
            (is equal '() (search-database search (world-path world)))))))))
