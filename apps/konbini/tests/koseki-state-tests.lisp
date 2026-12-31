(in-package #:konbini.app.tests)

;;;; Disabling and enabling an account over HTTP (WP30), and an administrator's hand on its sessions
;;;; and API tokens: services/koseki/src/http/subject-routes.lisp. The helpers are prefixed KSD-;
;;;; those with KS-, KSS-, KSI- and KSU- are of koseki-support.lisp, koseki-session-tests.lisp,
;;;; koseki-sign-in-tests.lisp and koseki-setup-token-tests.lisp.

(defun ksd-put-state (port headers state &optional (subject +ksi-ren+))
  "The status of a PUT of STATE with the entity tag that the account has now."
  (let ((target (format nil "/api/v1/admin/accounts/subjects/~A" subject)))
    (multiple-value-bind (status answered) (ks-request port :get target :headers headers)
      (is eql 200 status)
      (values (ks-request port :put (concatenate 'string target "/state")
                          :headers (cons (cons "If-Match" (ksi-header answered "etag")) headers)
                          :body (format nil "{\"state\":\"~A\"}" state))))))

(defun ksd-redeem (port text)
  "The status of a redemption of the setup token TEXT."
  (values (ks-request port :post "/api/v1/accounts/password-setups/redemption"
                      :body (format nil "{\"token\":\"~A\",\"new_password\":\"~A\"}" text *ks-password*))))

(define-test nothing-from-before-a-disablement-works-after-the-account-is-enabled
  ;; The starting test of WP30. FL-KOS-LIFE-01: "a test that stops after the disabled-state
  ;; rejection cannot detect resurrection"; ADR 0012 AC 1 and AC 2; ADR 0014 AC 4. WATCHED:
  ;; each of the three revocations left out in turn
  (ksu-call
   (lambda (application port path admin)
     (kss-execute! path "INSERT INTO password_credentials (subject, phc, version) VALUES (?, ?, 1)"
                   +ksi-ren+ (ksi-hash application))
     (let ((session (ks-session-headers port "ren"))
           (token (ks-add-api-token! application path :subject +ksi-ren+)))
       (flet ((caller (headers)
                (values (ks-request port :get "/api/v1/vault/caller" :headers headers)))
              (setup-text ()
                (multiple-value-bind (status headers body) (ksu-issue port (ks-keyed "a" admin))
                  (declare (ignore headers))
                  (is eql 201 status)
                  (if (eql 201 status) (ksi-member body "token") "none"))))
         (let ((setup (setup-text)))
           (is eql 200 (caller session))
           (is eql 200 (caller token))
           (is eql 200 (ksd-put-state port admin "disabled"))
           (is eql 401 (caller session))
           (is eql 401 (caller token))
           (is eql 200 (ksd-put-state port admin "active"))
           (is eql 401 (caller session))
           (is eql 401 (caller token))
           (is eql 401 (ksd-redeem port setup)))
         ;; and what is made afterwards is good
         (is eql 200 (caller (ks-session-headers port "ren")))
         (is eql 200 (caller (ks-add-api-token! application path :subject +ksi-ren+ :id +ksi-yui+)))
         (multiple-value-bind (status headers body) (ksu-issue port (ks-keyed "b" admin))
           (declare (ignore headers))
           (is eql 201 status)
           (when (eql 201 status)
             (is eql 204 (ksd-redeem port (ksi-member body "token"))))))))))

(defun ksd-state-of (subject)
  "The path of the state of SUBJECT."
  (concatenate 'string (ksa-subject subject) "/state"))

(defun ksd-tag (port headers subject)
  "The entity tag that SUBJECT has now, for the administrator of HEADERS."
  (nth-value 1 (ksa-get port (ksa-subject subject) headers)))

(defun ksd-put (port headers subject tag body)
  "The status, the headers and the body of a PUT of the state, with no If-Match when TAG is NIL."
  (ks-request port :put (ksd-state-of subject)
              :headers (if tag (cons (cons "If-Match" tag) headers) headers)
              :body body))

(defun ksd-code (port headers subject tag body)
  "The status of a PUT of the state and the code of its Problem, if any."
  (multiple-value-call #'ksa-code (ksd-put port headers subject tag body)))

(defun ksd-stored (path)
  "Every row that an operation of this file may write."
  (mapcar (lambda (table) (ks-rows path (format nil "SELECT * FROM ~A ORDER BY 1, 2" table)))
          '("accounts" "account_permissions" "password_credentials" "sessions" "api_tokens"
            "password_setup_tokens" "audit_events" "idempotency_records")))

(defun ksd-kinds (path)
  "(KIND SUBJECT RESOURCE ACTOR) of the audit events, but for the sign-ins, in the order appended."
  (ks-rows path "SELECT kind, subject, resource, actor FROM audit_events WHERE kind <> 'session_issued' ORDER BY rowid"))

(defun ksd-number (number)
  "The identifier NUMBER of a row of these tests, in the order of the numbers."
  (format nil "0199d0c5-7a10-7c3e-9f11-~12,'0D" number))

(defun ksd-session! (application path subject number &key (age 0) revoked-at)
  "The row of a session of SUBJECT that nobody can present, issued AGE milliseconds ago."
  (let ((time (- (funcall (konbini.app::application-runtime-wall-clock application)) age)))
    (kss-execute! path "INSERT INTO sessions (id, subject, verifier, generation, issued_at_ms, last_used_at_ms, revoked_at_ms) VALUES (?, ?, zeroblob(32), 's1', ?, ?, ?)"
                  (ksd-number number) subject time time revoked-at)))

(defparameter *ksd-disabled* "{\"state\":\"disabled\"}")
(defparameter *ksd-active* "{\"state\":\"active\"}")

(define-test a-request-for-a-state-is-refused-by-the-first-reason
  ;; ADR 0014 AC 16 and AC 17; the state model, KAC-05 and KAC-06. WATCHED: the state judged before
  ;; the entity tag; IF-MATCH? not asked; a deletion-pending account enabled
  (ksa-call
   (lambda (application port events path)
     (declare (ignore application events))
     (ksa-administrator! path +ks-subject+ "hana")
     (ksi-add-account! path +ksi-ren+ "ren" :state "disabled")
     (ksi-add-account! path +ksi-aki+ "aki" :state "deletion-pending")
     ;; Mio is an administrator without a password: she acts, and is not counted
     (ksa-administrator! path +ksi-yui+ "mio" :phc nil)
     (let ((admin (list (cons "Cookie" (st-cookie +ksi-yui+ :admin? t)) (ct-origin)))
           (stale "\"stale\"")
           (before (ksd-stored path)))
       (flet ((answer (subject tag body) (ksd-code port admin subject tag body))
              (tag (subject) (ksd-tag port admin subject)))
         (is equal '(428 "precondition_required") (answer +ks-nobody+ nil "{}"))
         (is equal '(422 "validation_error") (answer +ks-nobody+ stale "{}"))
         (is equal '(422 "validation_error")
             (answer (string-upcase +ksi-ren+) stale *ksd-active*))
         (dolist (body (list *ksd-active* *ksd-disabled*))
           (is equal '(404 "not_found") (answer +ks-nobody+ stale body))
           (dolist (subject (list +ks-subject+ +ksi-ren+ +ksi-aki+))
             (is equal '(412 "precondition_failed") (answer subject stale body)))
           (is equal '(409 "conflict") (answer +ksi-aki+ (tag +ksi-aki+) body)))
         (is equal '(409 "last_admin") (answer +ks-subject+ (tag +ks-subject+) *ksd-disabled*))
         ;; the state it has: the same entity tag, and nothing written
         (dolist (row (list (list +ks-subject+ *ksd-active*) (list +ksi-ren+ *ksd-disabled*)))
           (let ((tag (tag (first row))))
             (multiple-value-bind (status headers body)
                 (ksd-put port admin (first row) tag (second row))
               (is eql 200 status)
               (is equal tag (ksi-header headers "etag"))
               (is equal nil (ksi-header headers "set-cookie"))
               (is equal body (nth-value 2 (ksa-get port (ksa-subject (first row)) admin))))))
         (is equalp before (ksd-stored path))
         ;; what is not counted is disabled without the guard, and Mio is the one who asks
         (is equal '(200) (answer +ksi-yui+ (tag +ksi-yui+) *ksd-disabled*)))))))

(define-test the-state-is-answered-with-the-account-and-its-new-entity-tag
  ;; WATCHED: the account as it was before; the subject taken for the actor
  (ksa-call
   (lambda (application port events path)
     (declare (ignore application events))
     (ksa-administrator! path +ks-subject+ "hana")
     (ksi-add-account! path +ksi-ren+ "ren" :phc "a hash")
     (let ((admin (list (cons "Cookie" (st-cookie +ks-subject+ :admin? t)) (ct-origin))))
       (dolist (row (list (list *ksd-disabled* "disabled" 2) (list *ksd-active* "active" 3)))
         (destructuring-bind (sent word revision) row
           (let ((tag (ksd-tag port admin +ksi-ren+)))
             (multiple-value-bind (status headers body) (ksd-put port admin +ksi-ren+ tag sent)
               (is eql 200 status)
               (is equal "private, no-store" (ksi-header headers "cache-control"))
               (is equal word (ksi-member body "state"))
               (false (equal tag (ksi-header headers "etag")))
               (multiple-value-bind (status now-tag shown)
                   (ksa-get port (ksa-subject +ksi-ren+) admin)
                 (is eql 200 status)
                 (is equal now-tag (ksi-header headers "etag"))
                 (is equal shown body))
               (is equal (list (list revision))
                   (ks-rows path "SELECT revision FROM accounts WHERE login_name = 'ren'"))
               (is equal (list (list (ksi-header headers "x-request-id")))
                   (last (ks-rows path "SELECT request_id FROM audit_events ORDER BY rowid")))))))
       (is equal (list (list "account_disabled" +ksi-ren+ nil +ks-subject+)
                       (list "account_enabled" +ksi-ren+ nil +ks-subject+))
           (ksd-kinds path))
       (is equal '(("a hash"))
           (ks-rows path (format nil "SELECT phc FROM password_credentials WHERE subject = '~A'"
                                 +ksi-ren+)))))))

(defun ksd-second-administrator! (path)
  "Ren holds admin and has Hana's password."
  (kss-execute! path "INSERT INTO account_permissions VALUES (?, 'admin')" +ksi-ren+)
  (kss-execute! path "INSERT INTO password_credentials (subject, phc, version) SELECT ?, phc, 1 FROM password_credentials"
                +ksi-ren+))

(define-test an-administrator-who-disables-their-own-account-is-signed-out
  ;; ADR 0014 AC 49; the plan's choice 2. WATCHED: the cookie left; the cookie cleared for
  ;; another's account too
  (ksu-call
   (lambda (application port path hana)
     (declare (ignore application))
     (ksd-second-administrator! path)
     (let ((ren (ks-session-headers port "ren")))
       (flet ((put (headers subject body)
                (multiple-value-bind (status answered)
                    (ksd-put port headers subject (ksd-tag port headers subject) body)
                  (list status (ksi-header answered "set-cookie")))))
         (is equal (list 200 (konbini.service.koseki.http:cleared-session-cookie))
             (put hana +ks-subject+ *ksd-disabled*))
         (is eql 401 (ksa-get port +ksa-me+ hana))
         ;; Ren is the last one now
         (is equal '(409 "last_admin")
             (ksd-code port ren +ksi-ren+ (ksd-tag port ren +ksi-ren+) *ksd-disabled*))
         (is eql 200 (ksa-get port +ksa-me+ ren))
         (is equal '(200 nil) (put ren +ks-subject+ *ksd-active*))
         (is eql 401 (ksa-get port +ksa-me+ hana))
         (is eql 200 (ksa-get port +ksa-me+ (ks-session-headers port "hana")))
         (is equal '(200 nil) (put ren +ks-subject+ *ksd-disabled*)))))))

;;; What a token may not do

(define-test an-administrators-token-touches-neither-its-owner-nor-an-ended-account
  ;; ADR 0014 AC 14, 15, 16 and 42, with a real bearer: 403 whatever else is wrong and also when
  ;; nothing would change. WATCHED: either rule for the state left out of the manifest
  (ksu-call
   (lambda (application port path hana)
     (let* ((token (ks-add-api-token! application path :id +ksi-yui+ :permissions '("admin")))
            (mine (ks-add-api-token! application path :id +ksi-aki+ :octet 8))
            (own (ksa-subject +ks-subject+))
            (other (ksa-subject +ksi-ren+)))
       (ksd-second-administrator! path)
       (ksd-session! application path +ks-subject+ 1)
       (ksd-session! application path +ksi-ren+ 2)
       (ks-add-api-token! application path :subject +ksi-ren+ :id +ks-nobody+ :octet 9)
       (let ((before (ksd-stored path)))
         (flet ((deleted (target)
                  (multiple-value-call #'ksa-code
                    (ks-request port :delete target :headers token)))
                (put (subject tag body) (ksd-code port token subject tag body)))
           (dolist (tag (list nil "\"stale\"" (ksd-tag port token +ks-subject+)))
             ;; its own account, whatever it asks
             (dolist (body (list *ksd-disabled* *ksd-active* "{}" "{\"state\":7}"))
               (is equal '(403 "forbidden") (put +ks-subject+ tag body) "~A ~A" tag body))
             ;; nobody is enabled, not one that is active or not there
             (dolist (subject (list +ksi-ren+ +ks-session+))
               (is equal '(403 "forbidden") (put subject tag *ksd-active*))))
           (dolist (target (list (format nil "~A/sessions/~A" own (ksd-number 1))
                                 (format nil "~A/sessions/x" own)
                                 (format nil "~A/api-tokens/~A" own +ksi-aki+)
                                 (format nil "~A/api-tokens/~A" own +ks-session+)))
             (is equal '(403 "forbidden") (deleted target) "~A" target))
           ;; the touch of the token's last use is no change of theirs
           (kss-execute! path "UPDATE api_tokens SET last_used_at_ms = NULL")
           (is equalp before (ksd-stored path))
           ;; without admin it does none of it
           (dolist (request (list (list :get (concatenate 'string other "/sessions"))
                                  (list :get (concatenate 'string other "/api-tokens"))
                                  (list :delete (format nil "~A/sessions/~A" other (ksd-number 2)))
                                  (list :delete (format nil "~A/api-tokens/~A" other +ks-nobody+))))
             (is equal '(403 "forbidden")
                 (multiple-value-call #'ksa-code
                   (apply #'ks-request port (append request (list :headers mine))))
                 "~S" request))
           ;; what it can still do to another, and what a session does to its own
           (is eql 200 (ks-request port :get (concatenate 'string own "/sessions") :headers token))
           (is eql 200 (ks-request port :get (concatenate 'string own "/api-tokens")
                                   :headers token))
           (is equal '(204) (deleted (format nil "~A/sessions/~A" other (ksd-number 2))))
           (is equal '(204) (deleted (format nil "~A/api-tokens/~A" other +ks-nobody+)))
           (is equal '(200) (put +ksi-ren+ (ksd-tag port token +ksi-ren+) *ksd-disabled*))
           (is equal (list (list "session_revoked" +ksi-ren+ (ksd-number 2) +ks-subject+)
                           (list "api_token_revoked" +ksi-ren+ +ks-nobody+ +ks-subject+)
                           (list "account_disabled" +ksi-ren+ nil +ks-subject+))
               (ksd-kinds path))
           (is eql 204 (ks-request port :delete (format nil "~A/api-tokens/~A" own +ksi-yui+)
                                   :headers hana))
           (is eql 401 (ksa-get port +ksa-me+ token))))))))

;;; Two requests at once

(define-test of-two-administrators-that-disable-each-other-one-stays
  ;; ADR 0014 AC 55. WATCHED: no guard
  (ksa-call
   (lambda (application port events path)
     (declare (ignore application events))
     (ksa-administrator! path +ks-subject+ "hana")
     (ksa-administrator! path +ksi-ren+ "ren")
     (flet ((disablement (actor subject)
              (let* ((headers (ks-token-headers actor :admin? t))
                     (tag (ksd-tag port headers subject)))
                (lambda () (ksd-code port headers subject tag *ksd-disabled*)))))
       (is equal '((200) (409 "last_admin"))
           (sort (ksa-at-once (disablement +ks-subject+ +ksi-ren+)
                              (disablement +ksi-ren+ +ks-subject+))
                 #'< :key #'first))
       (is = 1 (ksi-query path "SELECT count(*) FROM accounts WHERE state = 'active'"))
       (is = 1 (ksi-count path "audit_events"))))))

(define-test a-disablement-that-meets-a-redemption-leaves-no-way-in
  ;; ADR 0012 AC 1 and AC 2; ADR 0014 AC 4: the two in either order and at once, by the operations
  ;; themselves. WATCHED: nothing read again at the redemption's commit; the sessions left
  ;; alive by the disablement
  (labels ((sign-in (port)
             (values (ks-request port :post "/api/v1/accounts/sessions"
                                 :body (format nil "{\"login_name\":\"ren\",\"password\":\"~A\"}"
                                               *ks-password*))))
           (shut-out! (port path)
             (is equal "disabled"
                 (ksi-query path "SELECT state FROM accounts WHERE login_name = 'ren'"))
             (is = 0 (ksi-query path "SELECT count(*) FROM sessions s JOIN accounts a ON a.subject = s.subject WHERE a.login_name = 'ren' AND s.revoked_at_ms IS NULL"))
             (is eql 401 (sign-in port)))
           (meeting (function)
             ;; FUNCTION gets the port, the path, one redemption and one disablement
             (ksu-call
              (lambda (application port path admin)
                (declare (ignore application))
                (let ((text (ksu-text port admin))
                      (tag (ksd-tag port admin +ksi-ren+)))
                  (funcall function port path
                           (lambda () (ksd-redeem port text))
                           (lambda ()
                             (values (ksd-put port admin +ksi-ren+ tag
                                              "{\"state\":\"disabled\"}"))))
                  (shut-out! port path)
                  ;; enabling restores the password, if there is one, and nothing issued before
                  (is eql 200 (ksd-put-state port admin "active"))
                  (is eql 401 (ksd-redeem port text)))))))
    ;; the disablement commits while the redemption hashes
    (meeting (lambda (port path redeem disable)
               (declare (ignore port))
               (let ((disabled nil))
                 (is eql 401 (kso-call-before 'konbini.lib.sqlite:call-with-write-transaction
                                              (lambda () (setf disabled (funcall disable)))
                                              redeem))
                 (is eql 200 disabled))
               (is = 0 (ksi-query path "SELECT count(*) FROM password_credentials WHERE subject <> (SELECT subject FROM accounts WHERE login_name = 'hana')"))))
    ;; the redemption commits, and signs in, while the disablement is on its way
    (meeting (lambda (port path redeem disable)
               (let ((session nil)
                     (before nil))
                 (is eql 200 (kso-call-before
                              'konbini.lib.sqlite:call-with-write-transaction
                              (lambda ()
                                (let ((redeemed (funcall redeem)))
                                  (setf session (ks-session-headers port "ren")
                                        before (list redeemed
                                                     (ks-request port :get "/api/v1/vault/caller"
                                                                 :headers session)))))
                              disable))
                 (is equal '(204 200) before)
                 (is = 1 (ksi-query path "SELECT count(*) FROM sessions s JOIN accounts a ON a.subject = s.subject WHERE a.login_name = 'ren'"))
                 (is eql 401 (ks-request port :get "/api/v1/vault/caller" :headers session)))))
    ;; and at once: whichever comes first
    (meeting (lambda (port path redeem disable)
               (declare (ignore port path))
               (destructuring-bind (redeemed disabled) (ksa-at-once redeem disable)
                 (is eql 200 disabled)
                 (true (member redeemed '(204 401)) "~S" redeemed))))))

(define-test of-two-changes-of-the-state-with-one-tag-one-succeeds
  ;; ADR 0012 AC 6. WATCHED: IF-MATCH? not asked; the revision left as it was
  (ksa-call
   (lambda (application port events path)
     (declare (ignore application events))
     (ksa-administrator! path +ks-subject+ "hana")
     (ksi-add-account! path +ksi-ren+ "ren")
     (let* ((headers (ks-token-headers +ks-subject+ :admin? t))
            (tag (ksd-tag port headers +ksi-ren+)))
       (flet ((put () (ksd-code port headers +ksi-ren+ tag *ksd-disabled*)))
         (is equal '((200) (412 "precondition_failed"))
             (sort (ksa-at-once #'put #'put) #'< :key #'first)))
       (is = 2 (ksi-query path "SELECT revision FROM accounts WHERE login_name = 'ren'"))
       (is = 1 (ksi-count path "audit_events"))))))

;;; The lists

(defun ksd-page (port headers target)
  "The items on the page TARGET and its next cursor, NIL at the end; or the status and code."
  (multiple-value-bind (status answered body) (ks-request port :get target :headers headers)
    (if (eql 200 status)
        (let ((next (konbini.lib.json:json-object-get (ksi-member body "page") "next_cursor")))
          (is equal nil (ksi-header answered "etag"))
          (values (coerce (ksi-member body "items") 'list) (if (eq :null next) nil next)))
        (ksa-code status answered body))))

(defun ksd-ids (items)
  (mapcar (lambda (item) (konbini.lib.json:json-object-get item "id")) items))

(defun ksd-names (item)
  (mapcar #'car (konbini.lib.json:json-object-members item)))

(define-test an-administrator-reads-what-is-good-of-one-account-page-by-page
  ;; The owner's answers 1A and 4A; ADR 0014 AC 56. WATCHED: the subject of the path left out of
  ;; the cursor's scope; the administrator's own shown; an absent account answered with a page; the
  ;; scope of the account of the path and not of the administrator who asks (ADR 0003: "Cursors
  ;; cannot be reused across subjects, operations, filters, or sorts")
  (ksu-call
   (lambda (application port path hana)
     (ksa-administrator! path +ksi-yui+ "yui" :phc (ksi-hash application))
     (dolist (number '(1 2 3))
       (ksd-session! application path +ksi-ren+ number)
       (ks-add-api-token! application path :subject +ksi-ren+ :id (ksd-number number)
                                           :octet number))
     ;; one of each was revoked, and one has expired
     (ksd-session! application path +ksi-ren+ 4 :revoked-at 1)
     (ksd-session! application path +ksi-ren+ 5 :age 90000000000)
     (ks-add-api-token! application path :subject +ksi-ren+ :id (ksd-number 4) :octet 4
                                         :revoked-at 1)
     (ks-add-api-token! application path :subject +ksi-ren+ :id (ksd-number 5) :octet 5)
     (ks-add-api-token! application path :id (ksd-number 6) :octet 6)
     (kss-execute! path "UPDATE api_tokens SET issued_at_ms = 1, expires_at_ms = 2 WHERE id = ?"
                   (ksd-number 5))
     (dolist (row (let ((yui (ks-session-headers port "yui")))
                    (list (list "/sessions" yui "id" "created_at" "last_used_at" "key_generation")
                          (list "/api-tokens" yui "id" "label" "permissions" "created_at"
                                "last_used_at" "expires_at" "key_generation" "state"))))
       (destructuring-bind (list yui &rest names) row
         (flet ((page (subject query)
                  (ksd-page port hana (concatenate 'string (ksa-subject subject) list query))))
           (let ((all (mapcar #'ksd-number '(3 2 1))))
             (multiple-value-bind (items cursor) (page +ksi-ren+ "")
               (is equal all (ksd-ids items) "~A" list)
               (is eq nil cursor)
               (dolist (item items) (is equal names (ksd-names item) "~A" list)))
             (multiple-value-bind (items cursor) (page +ksi-ren+ "?limit=2")
               (is equal (subseq all 0 2) (ksd-ids items))
               (true cursor)
               (multiple-value-bind (items end)
                   (page +ksi-ren+ (format nil "?limit=2&cursor=~A" cursor))
                 (is equal (subseq all 2) (ksd-ids items))
                 (is eq nil end))
               ;; nor is it good for another administrator, who reads the same list
               (let ((target (concatenate 'string (ksa-subject +ksi-ren+) list)))
                 (is equal all (ksd-ids (ksd-page port yui target)) "~A" list)
                 (is equal '(422 "invalid_cursor")
                     (ksd-page port yui (format nil "~A?cursor=~A" target cursor))
                     "~A" list))
               ;; a cursor is good for one account's list alone
               (is equal '(422 "invalid_cursor")
                   (page +ks-subject+ (format nil "?cursor=~A" cursor)))
               (dolist (other '("/sessions" "/api-tokens"))
                 (unless (string= other list)
                   (is equal '(422 "invalid_cursor")
                       (ksd-page port hana (format nil "~A~A?cursor=~A" (ksa-subject +ksi-ren+)
                                                   other cursor)))))
               (is equal '(422 "invalid_cursor")
                   (ksd-page port hana (format nil "/api/v1/accounts~A?cursor=~A" list cursor)))))
           (is = 1 (length (page +ks-subject+ "")) "Hana's own")
           (is equal '(404 "not_found") (page +ks-nobody+ ""))
           (is equal '(422 "validation_error") (page "x" ""))
           (is equal '(422 "validation_error") (page +ksi-ren+ "?limit=0"))
           ;; both faults at once
           (is equal '("invalid_identifier" "out_of_range")
               (sort (map 'list (lambda (issue) (konbini.lib.json:json-object-get issue "code"))
                          (ksi-member (nth-value 2 (ks-request
                                                    port :get
                                                    (format nil "~A~A?limit=0" (ksa-subject "x")
                                                            list)
                                                    :headers hana))
                                      "errors"))
                     #'string<)))))
     ;; a disabled account is there, and has nothing that is good
     (is eql 200 (ksd-put-state port hana "disabled"))
     (dolist (list '("/sessions" "/api-tokens"))
       (is equal '(() nil)
           (multiple-value-list
            (ksd-page port hana (concatenate 'string (ksa-subject +ksi-ren+) list))))))))

;;; The revocations

(define-test an-administrator-ends-one-session-or-token-of-the-account-that-the-path-names
  ;; SES-04 and TOK-04. WATCHED: the administrator taken for the subject; the cookie cleared for a
  ;; session that is not the request's
  (ksu-call
   (lambda (application port path hana)
     (ksd-session! application path +ksi-ren+ 1)
     (ks-add-api-token! application path :subject +ksi-ren+ :id (ksd-number 1))
     (dolist (row '(("sessions" "session_revoked") ("api-tokens" "api_token_revoked")))
       (destructuring-bind (what kind) row
         (flet ((end (subject id)
                  (multiple-value-bind (status headers body)
                      (ks-request port :delete (format nil "~A/~A/~A" (ksa-subject subject) what id)
                                  :headers hana)
                    (is equal nil (ksi-header headers "set-cookie") "~A" what)
                    (ksa-code status headers body)))
                (ended ()
                  (ksi-query path (format nil "SELECT revoked_at_ms FROM ~A WHERE id = '~A'"
                                          (substitute #\_ #\- what) (ksd-number 1)))))
           ;; Hana's path does not reach Ren's
           (dolist (target (list (list +ks-subject+ (ksd-number 1)) (list +ksi-ren+ (ksd-number 9))
                                 (list +ks-nobody+ (ksd-number 1))))
             (is equal '(404 "not_found") (apply #'end target) "~A ~S" what target))
           (is eq nil (ended))
           (is equal '(422 "validation_error") (end +ksi-ren+ "x"))
           (is equal '(422 "validation_error") (end "x" (ksd-number 1)))
           (is equal '(204) (end +ksi-ren+ (ksd-number 1)))
           (let ((time (ended)))
             (true (integerp time))
             ;; it has ended already: the same answer, and nothing more written
             (is equal '(204) (end +ksi-ren+ (ksd-number 1)))
             (is eql time (ended)))
           (is equal (list (list kind +ksi-ren+ (ksd-number 1) +ks-subject+))
               (remove kind (ksd-kinds path) :key #'first :test-not #'string=))))))))

(define-test an-administrator-who-ends-the-session-of-the-request-is-signed-out
  ;; ADR 0014 AC 49. WATCHED: the cookie left
  (ksu-call
   (lambda (application port path hana)
     (declare (ignore application path))
     (let ((id (kso-id-of port hana)))
       (flet ((end (subject headers)
                (multiple-value-bind (status answered)
                    (ks-request port :delete
                                (format nil "~A/sessions/~A" (ksa-subject subject) id)
                                :headers headers)
                  (list status (ksi-header answered "set-cookie")))))
         ;; the identifier is the request's own, and the account another
         (is equal '(404 nil) (end +ksi-ren+ hana))
         (is equal (list 204 (konbini.service.koseki.http:cleared-session-cookie))
             (end +ks-subject+ hana))
         (is equal '(401 nil) (end +ks-subject+ hana)))))))

(define-test both-identifiers-of-a-path-are-judged-at-once
  ;; WATCHED: the second not judged beside the first
  (ksa-call
   (lambda (application port events path)
     (declare (ignore application events path))
     (dolist (row '(("sessions" "session_id") ("api-tokens" "token_id")))
       (multiple-value-bind (status headers body)
           (ks-request port :delete (format nil "~A/~A/y" (ksa-subject "x") (first row))
                       :headers (ks-token-headers +ks-subject+ :admin? t))
         (declare (ignore headers))
         (is eql 422 status)
         (is equal (sort (list "subject_id" (second row)) #'string<)
             (sort (map 'list (lambda (issue)
                                (konbini.lib.json:json-object-get issue "parameter"))
                        (ksi-member body "errors"))
                   #'string<)))))))

;;; When the database will not

(define-test a-disablement-that-cannot-be-written-ends-nothing
  ;; ADR 0012 AC 1 and AC 5 over HTTP. WATCHED: a failing audit insert passed over
  (ksu-call
   (lambda (application port path hana)
     (ksd-session! application path +ksi-ren+ 1)
     (ks-add-api-token! application path :subject +ksi-ren+ :id (ksd-number 1))
     (let ((before (ksd-stored path)))
       (dolist (table '("audit_events" "api_tokens" "sessions"))
         (kss-execute! path (format nil "CREATE TRIGGER no_row BEFORE ~A ON ~A BEGIN SELECT RAISE(ABORT, 'no'); END"
                                    (if (string= "audit_events" table) "INSERT"
                                        "UPDATE OF revoked_at_ms")
                                    table))
         (is eql 500 (ksd-put-state port hana "disabled") "~A" table)
         (kss-execute! path "DROP TRIGGER no_row")
         (is equalp before (ksd-stored path) "~A" table))
       (is eql 200 (ksd-put-state port hana "disabled"))))))

;;; Secrets

(define-test no-answer-event-or-column-of-the-administration-holds-a-secret
  ;; ADR 0014 AC 56: "No administration response contains a password, PHC string, raw bearer,
  ;; verifier". WATCHED: a verifier copied into the account; the request's CSRF token shown by a
  ;; list
  (ksi-call
   (lambda (application port events path hasher)
     (kss-execute! path "INSERT INTO account_permissions VALUES (?, 'admin')" +ks-subject+)
     (ksi-add-account! path +ksi-ren+ "ren" :phc (ksi-hash application))
     (let* ((hana (ks-session-headers port "hana"))
            (ren (ks-session-headers port "ren"))
            (bearer (cdr (first (ks-add-api-token! application path :subject +ksi-ren+
                                                                    :id (ksd-number 1)))))
            (own (ksa-subject +ks-subject+))
            (other (ksa-subject +ksi-ren+))
            (session (kso-id-of port ren))
            (answers
              (list* (multiple-value-list
                      (ksc-post port (ks-keyed "one" hana) (ksc-body "yui")))
                     (multiple-value-list
                      (ksd-put port hana +ks-subject+ (ksd-tag port hana +ks-subject+)
                               *ksd-disabled*))
                     (mapcar (lambda (request)
                               (multiple-value-list
                                (apply #'ks-request port (append request (list :headers hana)))))
                             (list (list :get (concatenate 'string other "/sessions"))
                                   (list :get (concatenate 'string other "/api-tokens"))
                                   (list :get (concatenate 'string own "/sessions"))
                                   (list :delete (format nil "~A/sessions/~A" own session))
                                   (list :delete (format nil "~A/sessions/~A" other session))
                                   (list :delete (format nil "~A/api-tokens/~A" other
                                                         (ksd-number 1)))))))
            (disabled (multiple-value-list
                       (ksd-put port hana +ksi-ren+ (ksd-tag port hana +ksi-ren+)
                                *ksd-disabled*)))
            (all (cons disabled answers)))
       (is equal '(200 201 409 200 200 200 404 204 204) (mapcar #'first all))
       (flet ((secret (text) (subseq text (- (length text) 43))))
         (let ((secrets (list *ks-password* (secret (cdr (first hana))) (secret (cdr (first ren)))
                              (secret bearer) (cdr (second hana)) (cdr (second ren)))))
           (dolist (secret (append secrets (ksc-verifiers path)
                                   (alexandria:hash-table-keys (ksi-hasher-hashes hasher))))
             (false (st-holds? all secret))
             (false (st-holds? (funcall events) secret)))
           (dolist (secret secrets)
             (false (ks-database-holds? path secret)))))))))

;;; The document

(defun ksd-operations ()
  "(METHOD TARGET OPERATION-ID BODY) of each operation of subject-routes.lisp."
  (flet ((below (text) (concatenate 'string (ksa-subject +ksi-ren+) text)))
    (list (list :post +ksc-subjects+ "accounts.createSubject" (ksc-body "yui"))
          (list :put (below "/state") "accounts.replaceSubjectState" *ksd-disabled*)
          (list :get (below "/sessions") "accounts.listSubjectSessions")
          (list :delete (below (format nil "/sessions/~A" +ks-nobody+))
                "accounts.deleteSubjectSession")
          (list :get (below "/api-tokens") "accounts.listSubjectApiTokens")
          (list :delete (below (format nil "/api-tokens/~A" +ks-nobody+))
                "accounts.deleteSubjectApiToken"))))

(defun ksd-answers! (recorder application port path)
  "What the handlers answer, and what is refused of a body alone. Hana is the only administrator who
can sign in; Ren has a session and a token, and Aki waits for a deletion."
  (ksi-add-account! path +ksi-aki+ "aki" :state "deletion-pending")
  (ksd-session! application path +ksi-ren+ 1)
  (ks-add-api-token! application path :subject +ksi-ren+ :id (ksd-number 1))
  (let ((hana (ks-session-headers port "hana")))
    (labels ((check! (status method target id &key body headers)
               (ct-check! recorder port method target status id
                          :body body
                          :headers (append headers (and body (ct-post-headers)) hana)))
             (create! (status body)
               (check! status :post +ksc-subjects+ "accounts.createSubject"
                       :body body :headers (list (cons "Idempotency-Key" "one"))))
             (put! (status subject body &optional (tag (ksd-tag port hana subject)))
               (check! status :put (ksd-state-of subject) "accounts.replaceSubjectState"
                       :body body :headers (and tag (list (cons "If-Match" tag)))))
             (each! (status subject)
               (dolist (row '((:get "/sessions" "accounts.listSubjectSessions")
                              (:get "/api-tokens" "accounts.listSubjectApiTokens")
                              (:delete "/sessions/" "accounts.deleteSubjectSession")
                              (:delete "/api-tokens/" "accounts.deleteSubjectApiToken")))
                 (destructuring-bind (method below id) row
                   (check! (if (and (eql 200 status) (eq :delete method)) 204 status)
                           method
                           (concatenate 'string (ksa-subject subject) below
                                        (if (eq :delete method) (ksd-number 1) ""))
                           id)))))
      (create! 400 "{")
      (create! 422 "{}")
      (create! 201 (ksc-body "yui"))
      ;; the first answer again, and the key for another request
      (create! 201 (ksc-body "yui"))
      (create! 409 (ksc-body "mio"))
      (check! 409 :post +ksc-subjects+ "accounts.createSubject" :body (ksc-body "yui"))
      (ct-check! recorder port :post +ksc-subjects+ 415 "accounts.createSubject"
                 :headers (cons (cons "Content-Type" "text/plain") hana) :body "hello")
      (each! 200 +ksi-ren+)
      (each! 404 +ks-nobody+)
      (put! 428 +ksi-ren+ *ksd-disabled* nil)
      (put! 400 +ksi-ren+ "{" "\"stale\"")
      (put! 422 +ksi-ren+ "{\"state\":\"deletion_pending\"}" "\"stale\"")
      (put! 412 +ksi-ren+ *ksd-disabled* "\"stale\"")
      (put! 404 +ks-nobody+ *ksd-disabled* "\"stale\"")
      (put! 409 +ksi-aki+ *ksd-active*)
      (put! 409 +ks-subject+ *ksd-disabled*)
      (put! 200 +ksi-ren+ *ksd-disabled*)
      (ct-check! recorder port :put (ksd-state-of +ksi-ren+) 415 "accounts.replaceSubjectState"
                 :headers (list* (cons "Content-Type" "text/plain") (cons "If-Match" "\"stale\"")
                                 hana)
                 :body "hello")
      ;; the two answers that clear the cookie
      (put! 200 +ksi-ren+ *ksd-active*)
      (ksd-second-administrator! path)
      (put! 200 +ks-subject+ *ksd-disabled*)
      (setf hana (ks-session-headers port "ren"))
      (check! 204 :delete (format nil "~A/sessions/~A" (ksa-subject +ksi-ren+)
                                  (kso-id-of port hana))
              "accounts.deleteSubjectSession"))))

(define-test every-documented-answer-of-the-administration-of-accounts-is-given-and-no-other
  ;; ADR 0008, "coverage gate": 72 entries. WATCHED: IF-MATCH? not asked; an absent account
  ;; answered with a page
  (let ((recorder nil)
        (operations (ksd-operations))
        (pointers '("/paths/~1api~1v1~1admin~1accounts~1subjects/post"
                    "/paths/~1api~1v1~1admin~1accounts~1subjects~1{subject_id}~1state/"
                    "/paths/~1api~1v1~1admin~1accounts~1subjects~1{subject_id}~1sessions/"
                    "/paths/~1api~1v1~1admin~1accounts~1subjects~1{subject_id}~1sessions~1"
                    "/paths/~1api~1v1~1admin~1accounts~1subjects~1{subject_id}~1api-tokens/"
                    "/paths/~1api~1v1~1admin~1accounts~1subjects~1{subject_id}~1api-tokens~1")))
    (flet ((call (function pairs)
             (ksi-call (lambda (application port events path hasher)
                         (declare (ignore events hasher))
                         (kss-execute! path "INSERT INTO account_permissions VALUES (?, 'admin')"
                                       +ks-subject+)
                         (ksi-add-account! path +ksi-ren+ "ren")
                         (funcall function application port path))
                       pairs))
           (tagged (headers) (cons (cons "If-Match" "\"stale\"") headers)))
      (call (lambda (application port path)
              (setf recorder (make-ct-recorder :document (ct-document port)))
              (is = 72 (length (ks-ledger-findings recorder pointers)))
              (ksd-answers! recorder application port path))
            '())
      ;; the one connection of the pool is taken for the 503
      (call (lambda (application port path)
              (declare (ignore path))
              (kso-refusals! recorder application port operations
                             (tagged (ks-session-headers port "hana"))))
            (remove "application.rate-limit.requests-per-minute" *kso-pairs*
                    :key #'car :test #'string=))
      (call (lambda (application port path)
              (declare (ignore application path))
              (kso-rate-limited! recorder port operations
                                 (tagged (ks-session-headers port "hana"))))
            *kso-pairs*))
    (kso-insecure! recorder operations)
    (is equal '() (ks-ledger-findings recorder pointers))
    (is equal '() (ct-recorder-leaks recorder))))
