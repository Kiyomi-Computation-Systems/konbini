(in-package #:konbini.service.koseki.tests)

;;;; The store of API tokens (TOK-01 to TOK-06). The helpers are prefixed TOKEN-.

(define-test every-api-token-of-an-account-without-a-revocation-is-revoked
  ;; TOK-05. WATCHED: the time of the revoked one overwritten; the expired one left; every subject's
  (with-database (path)
    (with-connection (connection path)
      (let ((keys (store-keys)))
        (store-account! connection)
        (store-account! connection :subject +store-other-subject+ :login-name "ren")
        (flet ((store! (number &rest options)
                 (apply #'store-api-token! connection keys
                        (store-token-credential :api-token (invariant-uuid number)) options)))
          (store! 1 :permissions '("admin"))
          (store! 2 :issued-at 1 :expires-at 2)
          (store! 3 :revoked-at 6)
          (store! 4 :subject +store-other-subject+))
        (flet ((revoke! (now)
                 (with-write-transaction (connection)
                   (revoke-api-tokens! connection +store-subject+ now))))
          (is = 2 (revoke! 9))
          (is = 0 (revoke! 10)))
        (is equal '((9) (9) (6) (nil))
            (query-rows connection "SELECT revoked_at_ms FROM api_tokens ORDER BY id"))
        (is = 1 (query-value connection "SELECT count(*) FROM api_token_permissions"))
        (is equal '() (store-audit-rows connection))
        (fail (revoke-api-tokens! connection +store-subject+ 9) 'type-error)
        (credential-refusal-is-silent
         "a subject" (lambda ()
                       (with-write-transaction (connection)
                         (revoke-api-tokens! connection "canary" 9))))))))

(defun token-create! (connection keys number
                      &key (maximum 2) (permissions '()) label expires-at (now +store-now+)
                        (session (invariant-uuid 1)) (subject +store-subject+)
                        (credential (store-token-credential :api-token (invariant-uuid number))))
  "CREATE-API-TOKEN! of the token NUMBER in a transaction of its own, for the session SESSION."
  (with-write-transaction (connection)
    (create-api-token! connection credential
                       :keys keys :session-id session :subject subject :label label
                       :permissions permissions :expires-at expires-at :maximum maximum
                       :event-id (invariant-uuid (+ 100 number)) :request-id +store-request-id+
                       :now now :absolute-ms 90000000 :idle-ms 90000000)))

(define-test two-creations-at-one-below-the-limit-give-one-token
  ;; ADR 0014 AC 13 and "The count is read in the transaction that inserts".
  ;; Both creations stand before their transactions; the second is let through whole, then the
  ;; first. WATCHED: the limit not asked; the revoked counted, which refuses both creations. (The
  ;; count read before the transaction is watched over HTTP, in koseki-api-token-tests.lisp)
  (with-database (path)
    (with-connection (connection path)
      (with-connection (other path)
        (let ((keys (store-keys)))
          (store-account! connection)
          (store-session! connection keys (store-credential (invariant-uuid 1)))
          (flet ((store! (number &rest options)
                   (apply #'store-api-token! connection keys
                          (store-token-credential :api-token (invariant-uuid number)) options)))
            (store! 2)
            (store! 3 :revoked-at 5)
            (store! 4 :issued-at 1 :expires-at +store-now+))
          (is eq :limit-reached
              (sessions-interposed
               (lambda ()
                 (is equal (invariant-uuid 5) (api-token-id (token-create! other keys 5))))
               (lambda () (token-create! connection keys 6))))
          (is equal (list (list (invariant-uuid 5)))
              (query-rows connection "SELECT id FROM api_tokens WHERE id > ?" (invariant-uuid 4)))
          (is equal (list (list "api_token_issued" "succeeded" +store-subject+ (invariant-uuid 5)
                                +store-subject+ +store-request-id+ +store-now+))
              (store-audit-rows connection)))))))

;;; What the tests below are made of

(defun token-rows (connection)
  "ACCOUNT-STORE-ROWS and every row of the two tables of API tokens."
  (append (account-store-rows connection)
          (list (query-rows connection "SELECT * FROM api_tokens ORDER BY id")
                (query-rows connection "SELECT * FROM api_token_permissions ORDER BY 1, 2"))))

(defun token-slots (token)
  "Every slot of TOKEN, an API-TOKEN, as a list, or TOKEN itself when it is none: (ID SUBJECT LABEL
PERMISSIONS ISSUED-AT LAST-USED-AT EXPIRES-AT GENERATION REVOKED-AT)."
  (if (typep token 'api-token)
      (list (api-token-id token) (api-token-subject token) (api-token-label token)
            (api-token-permissions token) (api-token-issued-at token)
            (api-token-last-used-at token) (api-token-expires-at token)
            (api-token-generation token) (api-token-revoked-at token))
      token))

(defun token-keys (&key previous? (label "t2") (octet 3))
  "Verifier keys whose token generation is LABEL, with t1 before it when PREVIOUS?."
  (apply #'make-verifier-keys :session (verifier-key-of "s2" 2)
                              :token (verifier-key-of label octet)
                              (and previous? (list :previous-token (verifier-key-of "t1" 4)))))

(defun token-old-keys ()
  "Keys whose current token generation is the previous one of (TOKEN-KEYS :PREVIOUS? T)."
  (token-keys :label "t1" :octet 4))

(defmacro with-token-accounts ((connection keys) &body body)
  "BODY as in WITH-OPERATION-ACCOUNTS, where each of the two accounts has a session: Hana's is
\(INVARIANT-UUID 1) and Ren's (INVARIANT-UUID 2)."
  `(with-operation-accounts (,connection ,keys)
     (operation-add! ,connection ,keys 1)
     (operation-add! ,connection ,keys 2 :subject +store-other-subject+)
     ,@body))

(defun token-add! (connection keys number &rest options)
  "The row of the token NUMBER, with OPTIONS of STORE-API-TOKEN!. Its identifier."
  (let ((credential (store-token-credential :api-token (invariant-uuid number))))
    (apply #'store-api-token! connection keys credential options)
    (credential-id credential)))

(defun token-rotate! (connection keys old number
                      &key (now +store-now+) (session (invariant-uuid 1))
                        (subject +store-subject+)
                        (credential (store-token-credential :api-token (invariant-uuid number))))
  "ROTATE-API-TOKEN! of the token OLD into the token NUMBER in a transaction of its own."
  (with-write-transaction (connection)
    (rotate-api-token! connection credential
                       :id (invariant-uuid old) :keys keys :session-id session :subject subject
                       :event-id (invariant-uuid (+ 100 number)) :request-id +store-request-id+
                       :now now :absolute-ms 90000000 :idle-ms 90000000)))

(defun token-revoke! (connection number &key (subject +store-subject+) (actor subject)
                                          (now +store-now+))
  "REVOKE-API-TOKEN! of the token NUMBER in a transaction of its own."
  (with-write-transaction (connection)
    (revoke-api-token! connection (invariant-uuid number) subject
                       :actor actor :event-id (invariant-uuid (+ 300 number))
                       :request-id +store-request-id+ :now now)))

(defun token-whole-or-nothing! (connection statements function)
  "Assert that FUNCTION, a transition of STATEMENTS writes, leaves nothing when any of them fails or
the commit does."
  (let ((before (token-rows connection)))
    (flet ((undone! (failing what)
             (fail (funcall failing function) 'operation-aborted)
             (is equalp before (token-rows connection) "~A" what)))
      (dotimes (after statements)
        (undone! (lambda (next) (sign-in-aborting 'execute! next :after after)) after))
      (undone! #'sign-in-uncommitted "the commit"))
    ;; and STATEMENTS is all of them
    (is = statements (verifier-calls 'execute! function))
    (false (equalp before (token-rows connection)))))

;;; TOK-01

(define-test a-created-token-is-stored-with-its-grant-and-says-so-once
  ;; TOK-01; ADR 0012 AC 5. WATCHED: a duplicate permission inserted twice; the last use set;
  ;; the label into the event; the expiry left out
  (with-token-accounts (connection keys)
    (let* ((credential (store-token-credential :api-token (invariant-uuid 5)))
           (expected (list (invariant-uuid 5) +store-subject+ "laptop" '(:admin) +store-now+ nil
                           (+ 9 +store-now+) "t2" nil)))
      (is equal expected
          (token-slots (token-create! connection keys 5 :label "laptop"
                                                        :permissions '(:admin :admin)
                                                        :expires-at (+ 9 +store-now+))))
      (is equal expected
          (token-slots (find-api-token connection (invariant-uuid 5) +store-subject+)))
      (is equalp (list (list (make-verifier keys credential)))
          (query-rows connection "SELECT verifier FROM api_tokens"))
      (is equal (list (list (invariant-uuid 5) "admin"))
          (query-rows connection "SELECT token, permission FROM api_token_permissions"))
      (is equal (list (list "api_token_issued" "succeeded" +store-subject+ (invariant-uuid 5)
                            +store-subject+ +store-request-id+ +store-now+))
          (store-audit-rows connection))
      ;; no label and no permission, and a label that another token has
      (is equal (list (invariant-uuid 6) +store-subject+ nil '() +store-now+ nil nil "t2" nil)
          (token-slots (token-create! connection keys 6)))
      (is equal "laptop"
          (api-token-label (token-create! connection keys 7 :label "laptop" :maximum 3)))
      (is eq :pass (authenticate-api-token! connection credential
                                            :keys keys :now +store-now+)))))

(define-test a-creation-is-refused-by-the-first-reason-and-writes-nothing
  ;; MD-KOS-11; TOK-01's guards. Each case has every fault of those after it too. WATCHED: each
  ;; guard left out. WATCHED: two of them exchanged; the permissions of another account taken
  (flet ((outcome (&rest changes)
           (with-token-accounts (connection keys)
             (token-add! connection keys 3)
             (dolist (change changes)
               (when (stringp change) (execute! connection change)))
             (let ((before (token-rows connection))
                   (answer (token-create! connection keys 5 :permissions '(:admin) :maximum 1
                                                            :expires-at +store-now+)))
               (is equalp before (token-rows connection))
               answer))))
    (let ((demoted (format nil "DELETE FROM account_permissions WHERE subject = '~A'"
                           +store-subject+)))
      (dolist (change '("DELETE FROM sessions"
                        "UPDATE sessions SET subject = '0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c02'"
                        "UPDATE sessions SET revoked_at_ms = 1"
                        "UPDATE sessions SET issued_at_ms = 1"
                        "UPDATE sessions SET last_used_at_ms = 1"
                        "UPDATE accounts SET state = 'disabled'"
                        "UPDATE accounts SET state = 'deletion-pending'"))
        (is eq :unauthorized (outcome change demoted) "~A" change))
      ;; Ren holds it, which is nothing to Hana
      (is eq :permission-not-held
          (outcome demoted (format nil "INSERT INTO account_permissions VALUES ('~A', 'admin')"
                                   +store-other-subject+))))
    (is eq :expiry-not-in-future (outcome)))
  (with-token-accounts (connection keys)
    (token-add! connection keys 3)
    (is eq :limit-reached (token-create! connection keys 5 :maximum 1))
    (is eq :limit-reached (token-create! connection keys 5 :maximum 1 :permissions '(:admin)
                                                           :expires-at (1+ +store-now+)))
    (is equal '() (store-audit-rows connection))))

(define-test an-expiry-is-in-the-future-or-there-is-none
  ;; ADR 0014 AC 11. WATCHED: < for <= at the creation. WATCHED: a default expiry
  (with-token-accounts (connection keys)
    (is eq :expiry-not-in-future (token-create! connection keys 5 :expires-at +store-now+))
    (is eq :expiry-not-in-future (token-create! connection keys 5 :expires-at 1))
    (is eq :expiry-not-in-future (token-create! connection keys 5 :expires-at -1))
    (is equal (1+ +store-now+)
        (api-token-expires-at (token-create! connection keys 5 :expires-at (1+ +store-now+))))
    (is equal nil (api-token-expires-at (token-create! connection keys 6)))
    (flet ((ask (number now)
             (values (authenticate-api-token!
                      connection (store-token-credential :api-token (invariant-uuid number))
                      :keys keys :now now))))
      (is eq :pass (ask 5 +store-now+))
      (is eq :refuse (ask 5 (1+ +store-now+)))
      ;; the last instant that the wire can say
      (is eq :pass (ask 6 253402300799999)))))

(define-test the-limit-counts-the-live-tokens-of-one-account
  ;; ADR 0014 AC 13. WATCHED: the expired counted; > for >=. WATCHED: the
  ;; revoked counted; every account's
  (with-token-accounts (connection keys)
    (token-add! connection keys 10 :revoked-at 5)
    (token-add! connection keys 11 :issued-at 1 :expires-at +store-now+)
    (token-add! connection keys 12 :subject +store-other-subject+)
    ;; expires a moment later, and so is counted
    (token-add! connection keys 13 :issued-at 1 :expires-at (1+ +store-now+))
    (is eq :limit-reached (token-create! connection keys 20 :maximum 1))
    (is equal (invariant-uuid 20) (api-token-id (token-create! connection keys 20 :maximum 2)))
    (is eq :limit-reached (token-create! connection keys 21 :maximum 2))
    ;; one has expired, and there is room
    (is equal (invariant-uuid 21)
        (api-token-id (token-create! connection keys 21 :maximum 2 :now (1+ +store-now+))))))

(define-test a-creation-is-whole-or-leaves-nothing
  ;; ADR 0012 AC 5: the event, the row and the grant
  (with-token-accounts (connection keys)
    (token-whole-or-nothing! connection 3
                             (lambda ()
                               (token-create! connection keys 5 :permissions '(:admin))))))

;;; TOK-03

(define-test a-rotation-carries-over-what-the-token-was-made-with
  ;; TOK-03; ADR 0014 AC 12; ADR 0012 AC 8. WATCHED: the grant cut to what the account holds; the old
  ;; one left good; the event about it. WATCHED: the expiry, the label or the last use not as
  ;; said
  (with-token-accounts (connection keys)
    (let ((keys (token-keys :previous? t))
          (now (+ 7 +store-now+))
          (old (store-token-credential :api-token (invariant-uuid 5)))
          (new (store-token-credential :api-token (invariant-uuid 6))))
      ;; made under the generation before the current one
      (store-api-token! connection (token-old-keys) old
                        :label "laptop" :permissions '("admin") :issued-at 5 :last-used-at 6
                        :expires-at (1+ now))
      (token-add! connection keys 7)
      ;; what the account lost since stays in the stored grant
      (execute! connection "DELETE FROM account_permissions")
      (is equal (list (invariant-uuid 6) +store-subject+ "laptop" '(:admin) now nil (1+ now) "t2"
                      nil)
          (token-slots (token-rotate! connection keys 5 6 :now now)))
      (is equal (list (invariant-uuid 6) +store-subject+ "laptop" '(:admin) now nil (1+ now) "t2"
                      nil)
          (token-slots (find-api-token connection (invariant-uuid 6) +store-subject+)))
      ;; the old one keeps the rest of its row
      (is equal (list (invariant-uuid 5) +store-subject+ "laptop" '(:admin) 5 6 (1+ now) "t1" now)
          (token-slots (find-api-token connection (invariant-uuid 5) +store-subject+)))
      (is equal (list +store-now+ nil nil nil) (store-api-token-times connection (invariant-uuid 7)))
      ;; the choice is %ROTATION-EVENT-RESOURCE's: the new token
      (is equal (list (list "api_token_rotated" "succeeded" +store-subject+ (invariant-uuid 6)
                            +store-subject+ +store-request-id+ now))
          (store-audit-rows connection))
      (flet ((ask (credential)
               (multiple-value-list
                (authenticate-api-token! connection credential :keys keys :now now))))
        (is equal '(:refuse) (ask old))
        (destructuring-bind (outcome token) (ask new)
          (is eq :pass outcome)
          (is equal '() (api-token-permissions token)))
        ;; it works again when the permission returns
        (execute! connection "INSERT INTO account_permissions VALUES (?, 'admin')" +store-subject+)
        (is equal '(:admin) (api-token-permissions (second (ask new))))))))

(define-test a-rotation-asks-the-one-function-which-token-its-event-names
  ;; as a session's: the choice is made in one place
  (with-token-accounts (connection keys)
    (token-add! connection keys 5)
    (sb-int:encapsulate 'konbini.service.koseki::%rotation-event-resource 'token-resource
                        (lambda (next replaced new)
                          (declare (ignore next new))
                          replaced))
    (unwind-protect (token-rotate! connection keys 5 6)
      (sb-int:unencapsulate 'konbini.service.koseki::%rotation-event-resource 'token-resource))
    (is equal (invariant-uuid 5) (fourth (first (store-audit-rows connection))))))

(define-test a-rotation-is-refused-by-the-first-reason-and-writes-nothing
  ;; TOK-03; MD-KOS-11; ADR 0004 AC 2. WATCHED: any guard left out; a foreign token told from
  ;; an absent one; the token looked at before the session
  (flet ((outcome (number &rest changes)
           (with-token-accounts (connection keys)
             (token-add! connection keys 5)
             (token-add! connection keys 6 :revoked-at 7)
             (token-add! connection keys 7 :issued-at 1 :expires-at +store-now+)
             (token-add! connection keys 8 :subject +store-other-subject+)
             (dolist (change changes) (execute! connection change))
             (let ((before (token-rows connection))
                   (answer (token-rotate! connection keys number 20)))
               (is equalp before (token-rows connection))
               answer))))
    (dolist (change '("DELETE FROM sessions" "UPDATE sessions SET revoked_at_ms = 1"
                      "UPDATE sessions SET issued_at_ms = 1"
                      "UPDATE sessions SET last_used_at_ms = 1"
                      "UPDATE accounts SET state = 'disabled'"
                      "UPDATE accounts SET state = 'deletion-pending'"))
      (is eq :unauthorized (outcome 5 change) "~A" change)
      (is eq :unauthorized (outcome 9 change) "~A" change))
    (is eq :not-effective (outcome 6))
    (is eq :not-effective (outcome 7))
    (is eq :not-found (outcome 8))
    (is eq :not-found (outcome 9))))

(define-test a-rotation-of-a-token-is-whole-or-leaves-nothing
  ;; ADR 0012 AC 8: the event, the row, its grant and the revocation
  (with-token-accounts (connection keys)
    (token-add! connection keys 5 :permissions '("admin"))
    (token-whole-or-nothing! connection 4 (lambda () (token-rotate! connection keys 5 6)))))

(define-test two-rotations-of-one-token-leave-one-live-token
  ;; each stands before its transaction; the second finds the token revoked in its own
  (with-token-accounts (connection keys)
    (token-add! connection keys 5)
    (is eq :not-effective
        (sessions-interposed (lambda ()
                               (is equal (invariant-uuid 6)
                                   (api-token-id (token-rotate! connection keys 5 6))))
                             (lambda () (token-rotate! connection keys 5 7))))
    (is equal (list (invariant-uuid 6)) (token-listed connection))
    (is = 1 (length (store-audit-rows connection)))))

(define-test a-token-that-is-rotated-and-revoked-at-once-leaves-what-the-order-says
  ;; WATCHED: a rotation that does not ask whether the token is live
  (flet ((left-after (first second)
           (with-token-accounts (connection keys)
             (token-add! connection keys 5)
             (flet ((run (what)
                      (ecase what
                        (:rotate (let ((answer (token-rotate! connection keys 5 6)))
                                   (if (keywordp answer) answer :rotated)))
                        (:revoke (token-revoke! connection 5)))))
               (let* ((inner nil)
                      (outer (sessions-interposed (lambda () (setf inner (run first)))
                                                  (lambda () (run second)))))
                 (list inner outer (token-listed connection)))))))
    (is equal (list :rotated :unchanged (list (invariant-uuid 6))) (left-after :rotate :revoke))
    (is equal (list :revoked :not-effective '()) (left-after :revoke :rotate))))

(define-test a-creation-and-a-rotation-at-once-do-not-pass-the-limit
  ;; ADR 0014 AC 12 and AC 13: a rotation is good at the limit and makes no room
  (dolist (order '((:rotate :create) (:create :rotate)))
    (with-token-accounts (connection keys)
      (token-add! connection keys 5)
      (token-add! connection keys 6)
      (flet ((run (what)
               (ecase what
                 (:rotate (token-rotate! connection keys 5 7))
                 (:create (token-create! connection keys 8 :maximum 2)))))
        (let* ((inner nil)
               (outer (sessions-interposed (lambda () (setf inner (run (first order))))
                                           (lambda () (run (second order)))))
               (answers (pairlis order (list inner outer))))
          (is eq :limit-reached (cdr (assoc :create answers)))
          (is equal (invariant-uuid 7) (api-token-id (cdr (assoc :rotate answers))))
          (is equal (mapcar #'invariant-uuid '(7 6)) (token-listed connection)))))))

;;; TOK-04

(define-test a-token-is-revoked-once-and-what-has-ended-is-not-written
  ;; TOK-04. WATCHED: an expired one revoked; a foreign one revoked. WATCHED: a revoked one given
  ;; a new time; the actor taken for the subject
  (with-token-accounts (connection keys)
    (token-add! connection keys 5)
    (token-add! connection keys 6 :revoked-at 7)
    (token-add! connection keys 7 :issued-at 1 :expires-at +store-now+)
    (token-add! connection keys 8 :subject +store-other-subject+)
    (let ((before (token-rows connection)))
      (is eq :unchanged (token-revoke! connection 6))
      (is eq :unchanged (token-revoke! connection 7))
      (is eq :not-found (token-revoke! connection 8))
      (is eq :not-found (token-revoke! connection 9))
      (is equalp before (token-rows connection)))
    ;; by an administrator: the subject is the token's, the actor is not
    (is eq :revoked (token-revoke! connection 5 :actor +store-other-subject+
                                                :now (1+ +store-now+)))
    (is eq :unchanged (token-revoke! connection 5 :now (+ 2 +store-now+)))
    (is equal (list (list (1+ +store-now+)) '(7) '(nil) '(nil))
        (query-rows connection "SELECT revoked_at_ms FROM api_tokens ORDER BY id"))
    (is equal (list (list "api_token_revoked" "succeeded" +store-subject+ (invariant-uuid 5)
                          +store-other-subject+ +store-request-id+ (1+ +store-now+)))
        (store-audit-rows connection))))

(define-test the-revocation-of-a-token-and-its-event-are-one
  (with-token-accounts (connection keys)
    (token-add! connection keys 5)
    (token-whole-or-nothing! connection 2 (lambda () (token-revoke! connection 5)))))

;;; Reading

(defun token-listed (connection &rest options &key (limit 100) (now +store-now+)
                                                &allow-other-keys)
  "The identifiers LIST-API-TOKENS answers for +STORE-SUBJECT+."
  (mapcar #'api-token-id
          (apply #'list-api-tokens connection +store-subject+
                 (append options (list :limit limit :now now)))))

(define-test a-list-shows-the-live-tokens-of-one-subject-newest-first
  ;; the owner's answers 1A and 4A. WATCHED: expiry left out of the statement. WATCHED: the
  ;; order ascending; revocation or the subject left out; <= for < at the expiry
  (with-token-accounts (connection keys)
    ;; inserted out of order, and the one that was used last is not the newest
    (token-add! connection keys 7 :label "seven" :permissions '("admin") :last-used-at 9
                                  :expires-at (1+ +store-now+))
    (token-add! connection keys 5 :last-used-at +store-now+)
    (token-add! connection keys 6 :permissions '("admin"))
    (token-add! connection keys 8 :revoked-at 1)
    (token-add! connection keys 9 :issued-at 1 :expires-at +store-now+)
    (token-add! connection keys 10 :subject +store-other-subject+)
    (token-add! connection keys 11)
    (let ((before (token-rows connection)))
      (is equal (mapcar #'invariant-uuid '(11 7 6 5)) (token-listed connection))
      (is equal (list (invariant-uuid 7) +store-subject+ "seven" '(:admin) +store-now+ 9
                      (1+ +store-now+) "t2" nil)
          (token-slots (second (list-api-tokens connection +store-subject+ :limit 2
                                                                           :now +store-now+))))
      (is equal '(() (:admin) (:admin) ())
          (mapcar #'api-token-permissions
                  (list-api-tokens connection +store-subject+ :limit 9 :now +store-now+)))
      (is equalp before (token-rows connection)))
    ;; a page is full whatever has ended between its tokens
    (is equal (mapcar #'invariant-uuid '(11 7 6)) (token-listed connection :limit 3))
    (is equal (mapcar #'invariant-uuid '(6 5))
        (token-listed connection :limit 2 :after (invariant-uuid 7)))
    (is equal '() (token-listed connection :after (invariant-uuid 5)))
    (is equal (mapcar #'invariant-uuid '(11 6 5)) (token-listed connection :now (1+ +store-now+)))))

(define-test a-token-is-found-by-its-own-subject-alone-an-ended-one-too
  ;; ADR 0004 AC 2; the owner's answer 4A. WATCHED: the subject left out. WATCHED: the live ones
  ;; alone
  (with-token-accounts (connection keys)
    (token-add! connection keys 5 :revoked-at 7 :permissions '("admin"))
    (token-add! connection keys 6 :issued-at 1 :expires-at 2)
    (flet ((found (number &optional (subject +store-subject+))
             (token-slots (find-api-token connection (invariant-uuid number) subject))))
      (is equal (list (invariant-uuid 5) +store-subject+ nil '(:admin) +store-now+ nil nil "t2" 7)
          (found 5))
      (is equal (list (invariant-uuid 6) +store-subject+ nil '() 1 nil 2 "t2" nil) (found 6))
      (is equal nil (found 5 +store-other-subject+))
      (is equal nil (found 7)))))

(define-test a-stored-permission-outside-the-vocabulary-is-an-error-wherever-it-is-read
  ;; WATCHED: the unknown one dropped; the token touched before it is looked at
  (with-token-accounts (connection keys)
    (let ((credential (store-token-credential :api-token (invariant-uuid 5))))
      (flet ((ask () (authenticate-api-token! connection credential :keys keys :now +store-now+)))
        (store-api-token! connection keys credential :permissions '("admin" "canary~~~"))
        (let ((before (token-rows connection)))
          (dolist (function (list #'ask
                                  (lambda ()
                                    (find-api-token connection (invariant-uuid 5) +store-subject+))
                                  (lambda () (token-listed connection))
                                  (lambda () (token-rotate! connection keys 5 6))))
            (credential-refusal-is-silent "an unknown permission" function)
            (is equalp before (token-rows connection))))
        ;; and in the account's own
        (execute! connection "DELETE FROM api_token_permissions")
        (execute! connection "INSERT INTO account_permissions VALUES (?, 'canary~~~')"
                  +store-subject+)
        (credential-refusal-is-silent "an unknown permission of the account" #'ask)
        (credential-refusal-is-silent "the same at a creation"
                                      (lambda () (token-create! connection keys 6)))))))

(define-test the-statements-on-tokens-find-their-rows-by-an-index-and-sort-none
  ;; WATCHED: the limit of the list outside the join, where it counts permissions (with one
  ;; permission in the vocabulary no list can show it). WATCHED: `? IS NULL OR id < ?` in the
  ;; statement; the list ordered by its issue time
  (with-database (path)
    (with-connection (connection path)
      (flet ((plan (function) (plan-of path function)))
        (dolist (after (list nil +store-event-id+))
          (is equal '("CO-ROUTINE t"
                      "SEARCH api_tokens USING INDEX api_tokens_by_subject (subject=? AND id<?)"
                      "SCAN t"
                      "SEARCH p USING COVERING INDEX sqlite_autoindex_api_token_permissions_1 (token=?) LEFT-JOIN")
              (plan (lambda () (token-listed connection :after after)))))
        (is equal '("SEARCH t USING INDEX api_tokens_by_subject (subject=? AND id=?)"
                    "SEARCH p USING COVERING INDEX sqlite_autoindex_api_token_permissions_1 (token=?) LEFT-JOIN")
            (plan (lambda ()
                    (find-api-token connection +store-event-id+ +store-subject+))))
        (is equal '("SEARCH t USING INDEX sqlite_autoindex_api_tokens_1 (id=?)"
                    "SEARCH a USING INDEX sqlite_autoindex_accounts_1 (subject=?)"
                    "SEARCH g USING COVERING INDEX sqlite_autoindex_api_token_permissions_1 (token=?) LEFT-JOIN"
                    "SEARCH p USING COVERING INDEX sqlite_autoindex_account_permissions_1 (subject=?) LEFT-JOIN")
            (plan (lambda ()
                    (authenticate-api-token! connection (store-token-credential :api-token)
                                             :keys (store-keys) :now 1))))))))

;;; What is refused, and what is shown

(define-test a-transition-of-a-token-needs-a-write-transaction
  ;; Each also with what it would refuse: there it writes nothing that would ask for itself.
  ;; WATCHED: the check left out of any of the three
  (with-token-accounts (connection keys)
    (token-add! connection keys 5)
    (let ((credential (store-token-credential :api-token (invariant-uuid 6)))
          (before (token-rows connection)))
      (flet ((refused! (function)
               (fail (funcall function) 'type-error)
               (fail (with-read-transaction (connection) (funcall function)) 'type-error)
               (is equalp before (token-rows connection))))
        (dolist (session '(1 9))
          (refused! (lambda ()
                      (create-api-token! connection credential
                                         :keys keys :session-id (invariant-uuid session)
                                         :subject +store-subject+ :permissions '() :maximum 9
                                         :event-id +store-event-id+ :now +store-now+
                                         :absolute-ms 90000000 :idle-ms 90000000)))
          (refused! (lambda ()
                      (rotate-api-token! connection credential
                                         :id (invariant-uuid 5) :keys keys
                                         :session-id (invariant-uuid session)
                                         :subject +store-subject+
                                         :event-id +store-event-id+ :now +store-now+
                                         :absolute-ms 90000000 :idle-ms 90000000))))
        (dolist (number '(5 9))
          (refused! (lambda ()
                      (revoke-api-token! connection (invariant-uuid number) +store-subject+
                                         :actor +store-subject+ :event-id +store-event-id+
                                         :now +store-now+))))))))

(define-test the-store-of-tokens-shows-no-argument-in-the-wrong-place
  ;; an identifier's place, or a label's, may hold a credential's text
  (with-token-accounts (connection keys)
    (token-add! connection keys 5)
    (let ((credential (store-token-credential :api-token (invariant-uuid 6)))
          (session (store-credential (invariant-uuid 6)))
          (id (invariant-uuid 5))
          (before (token-rows connection)))
      (flet ((created (credential &rest options)
               (with-write-transaction (connection)
                 (apply #'create-api-token! connection credential
                        (append options
                                (list :keys keys :session-id (invariant-uuid 1)
                                      :subject +store-subject+ :permissions '() :maximum 9
                                      :event-id +store-event-id+ :request-id +store-request-id+
                                      :now +store-now+ :absolute-ms 90000000
                                      :idle-ms 90000000)))))
             (rotated (credential &rest options)
               (with-write-transaction (connection)
                 (apply #'rotate-api-token! connection credential
                        (append options
                                (list :id id :keys keys :session-id (invariant-uuid 1)
                                      :subject +store-subject+ :event-id +store-event-id+
                                      :request-id +store-request-id+ :now +store-now+
                                      :absolute-ms 90000000 :idle-ms 90000000)))))
             (revoked (id subject &rest options)
               (with-write-transaction (connection)
                 (apply #'revoke-api-token! connection id subject
                        (append options
                                (list :actor +store-subject+ :event-id +store-event-id+
                                      :request-id +store-request-id+ :now +store-now+)))))
             (listed (connection subject &rest options)
               (apply #'list-api-tokens connection subject
                      (append options (list :limit 1 :now 1))))
             (asked (connection credential &rest options)
               (apply #'authenticate-api-token! connection credential
                      (append options (list :keys keys :now 1)))))
        (redaction-each
          (created m) (created session) (created credential :keys m)
          (created credential :session-id m) (created credential :subject m)
          (created credential :label w) (created credential :permissions m)
          (created credential :permissions w) (created credential :expires-at m)
          (created credential :maximum m) (created credential :event-id m)
          (created credential :request-id m) (created credential :now m)
          (create-api-token! m credential)
          (rotated m) (rotated session) (rotated credential :id m) (rotated credential :keys m)
          (rotated credential :session-id m) (rotated credential :subject m)
          (rotated credential :event-id m) (rotated credential :request-id m)
          (rotated credential :now m) (rotate-api-token! m credential)
          (revoke-api-token! m id +store-subject+) (revoked m +store-subject+) (revoked id m)
          (revoked id +store-subject+ :actor m) (revoked id +store-subject+ :event-id m)
          (revoked id +store-subject+ :request-id m) (revoked id +store-subject+ :now m)
          (find-api-token m id +store-subject+) (find-api-token connection m +store-subject+)
          (find-api-token connection id m)
          (listed m +store-subject+) (listed connection m)
          (listed connection +store-subject+ :after m)
          (listed connection +store-subject+ :limit m) (listed connection +store-subject+ :now m)
          (asked m credential) (asked connection m) (asked connection session)
          (asked connection credential :keys m) (asked connection credential :now m))
        (is equalp before (token-rows connection))))))

(define-test a-token-prints-its-identifier-and-not-its-label
  (let ((token (make-api-token :id (invariant-uuid 5) :label "canary" :permissions '(:admin))))
    (is equal (format nil "#<API-TOKEN ~A>" (invariant-uuid 5)) (prin1-to-string token))
    (false (search "canary" (with-output-to-string (out) (describe token out))))))

(define-test nothing-the-transitions-of-a-token-store-holds-its-secret
  ;; ADR 0012 AC 5 and the verification plan, "Secret-canary evidence (Koseki)"
  (with-database (path)
    (with-connection (keeper path)
      (query-rows keeper "SELECT subject FROM accounts")
      (with-connection (connection path)
        (let ((keys (store-keys))
              (made (store-token-credential :api-token (invariant-uuid 5)))
              (rotated (make-credential :api-token (invariant-uuid 6)
                                        (credential-counting-secret))))
          (store-account! connection :permissions '("admin"))
          (store-session! connection keys (make-credential :session (invariant-uuid 1)
                                                           (credential-secret-of 9)))
          (is equal (invariant-uuid 5)
              (api-token-id (token-create! connection keys 5 :credential made :label "laptop"
                                                             :permissions '(:admin))))
          (is eq :pass (authenticate-api-token! connection made :keys keys :now +store-now+))
          (is equal (invariant-uuid 6)
              (api-token-id (token-rotate! connection keys 5 6 :credential rotated)))
          (is eq :revoked (token-revoke! connection 6))
          (close-connection! connection)
          (true (store-log-held? path))
          (is equal '()
              (search-database
               (make-canary-search (list* (make-canary "made-text" (credential-text made))
                                          (make-canary "new-text" (credential-text rotated))
                                          (make-canary "new-secret" (credential-counting-secret))
                                          (koseki-canaries)))
               path)))))))
