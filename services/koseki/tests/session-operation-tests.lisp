(in-package #:konbini.service.koseki.tests)

;;;; What is done to a session once it stands (SES-03, SES-04, SES-05). The helpers are prefixed
;;;; OPERATION-; WITH-SESSIONS and SESSIONS-ASK are of session-store-tests.lisp.

(defun operation-rotate! (connection keys from to after)
  "ROTATE-SESSION! of the session of the credential FROM into that of TO, AFTER milliseconds after
+STORE-NOW+."
  (with-write-transaction (connection)
    (rotate-session! connection to
                     :keys keys :session-id (credential-id from) :subject +store-subject+
                     :event-id (operation-event-id after) :request-id +store-request-id+
                     :now (+ +store-now+ after)
                     :absolute-ms +sessions-absolute-ms+ :idle-ms +sessions-idle-ms+)))

(defun operation-event-id (number)
  "The identifier NUMBER of an event of these tests."
  (invariant-uuid (+ 500 number)))

(define-test a-chain-of-rotations-ends-at-the-absolute-lifetime-of-the-sign-in
  ;; The starting test of WP25; ADR 0014 AC 43: "has the issue time of the session it replaced, and
  ;; is refused once the absolute lifetime has passed since the sign-in".
  ;; WATCH IT FAIL: (a) rotation sets the issue time from the clock. The other deliberate defects of
  ;; the package are named in password-change-tests.lisp
  (with-sessions (connection keys credential)
    (let* ((step (floor +sessions-idle-ms+ 2))
           (last
             ;; eight rotations, each half an idle lifetime after the one before; a ninth would come
             ;; at the very end of the absolute lifetime
             (nlet next ((turn 1) (current credential))
               (if (= turn 9)
                   current
                   (let ((new (store-credential (invariant-uuid turn))))
                     (true (operation-rotate! connection keys current new (* turn step))
                           "rotation ~D" turn)
                     (is eq :refuse (sessions-ask connection keys current (* turn step)))
                     (is eq :pass (sessions-ask connection keys new (* turn step)))
                     (next (1+ turn) new))))))
      (is eq :pass (sessions-ask connection keys last (1- +sessions-absolute-ms+)))
      (false (operation-rotate! connection keys last (store-credential (invariant-uuid 99))
                                +sessions-absolute-ms+)
             "a session at its end is not rotated")
      (is eq :refuse (sessions-ask connection keys last +sessions-absolute-ms+)))))

;;; The list and the one session

(defun operation-add! (connection keys number &rest options &key subject issued-at last-used-at
                                                              revoked-at)
  "The session NUMBER, with OPTIONS of STORE-SESSION!. Its identifier."
  (declare (ignore subject issued-at last-used-at revoked-at))
  (let ((credential (store-credential (invariant-uuid number))))
    (apply #'store-session! connection keys credential options)
    (credential-id credential)))

(defun operation-listed (connection &rest options &key (limit 100) (now +store-now+)
                                                    &allow-other-keys)
  "The identifiers LIST-SESSIONS answers for +STORE-SUBJECT+."
  (mapcar #'session-id
          (apply #'list-sessions connection +store-subject+
                 (append options (list :limit limit :now now
                                       :absolute-ms +sessions-absolute-ms+
                                       :idle-ms +sessions-idle-ms+)))))

(defun operation-found? (connection id &key (subject +store-subject+) (now +store-now+))
  "True when FIND-LIVE-SESSION finds ID, which is then the session it answers."
  (let ((session (find-live-session connection id subject
                                    :now now :absolute-ms +sessions-absolute-ms+
                                    :idle-ms +sessions-idle-ms+)))
    (when session
      (is equal (list id subject '()) (list (session-id session) (session-subject session)
                                            (session-permissions session))))
    (and session t)))

(defmacro with-operation-accounts ((connection keys) &body body)
  "BODY with CONNECTION to a new database of two accounts, the first an administrator, and KEYS."
  (alexandria:with-gensyms (path)
    `(with-database (,path)
       (with-connection (,connection ,path)
         (let ((,keys (store-keys)))
           (store-account! ,connection :permissions '("admin"))
           (store-account! ,connection :subject +store-other-subject+ :login-name "ren")
           ,@body)))))

(define-test a-list-shows-the-live-sessions-of-one-subject-newest-first
  ;; the owner's answers 1A and 4A. WATCH IT FAIL: the order ascending; revocation, either
  ;; lifetime or the subject left out of the statement; `<=` for `<` at the end of a lifetime
  (with-operation-accounts (connection keys)
    (let ((idle-end (- +store-now+ +sessions-idle-ms+))
          (absolute-end (- +store-now+ +sessions-absolute-ms+)))
      ;; inserted out of order, and the one that was used last is not the newest
      (operation-add! connection keys 3)
      (operation-add! connection keys 1 :last-used-at (+ 5 +store-now+))
      (operation-add! connection keys 2)
      (operation-add! connection keys 4 :revoked-at 1)
      ;; at the very end of a lifetime, and one millisecond before it
      (operation-add! connection keys 5 :issued-at idle-end)
      (operation-add! connection keys 6 :issued-at (1+ idle-end))
      (operation-add! connection keys 7 :issued-at absolute-end :last-used-at +store-now+)
      (operation-add! connection keys 8 :issued-at (1+ absolute-end) :last-used-at +store-now+)
      (operation-add! connection keys 9 :subject +store-other-subject+)
      (let ((before (account-store-rows connection)))
        (is equal (mapcar #'invariant-uuid '(8 6 3 2 1)) (operation-listed connection))
        ;; an expired session is left to SES-10
        (is equalp before (account-store-rows connection)))
      ;; a page is full whatever has ended between its sessions
      (is equal (mapcar #'invariant-uuid '(8 6 3)) (operation-listed connection :limit 3))
      (is equal (mapcar #'invariant-uuid '(3 2))
          (operation-listed connection :limit 2 :after (invariant-uuid 6)))
      (is equal '() (operation-listed connection :after (invariant-uuid 1)))
      ;; the one session agrees with the list
      (is equal '(8 6 3 2 1)
          (remove-if-not (lambda (number) (operation-found? connection (invariant-uuid number)))
                         '(9 8 7 6 5 4 3 2 1))))))

(define-test a-listed-session-is-as-stored-and-without-permissions
  (with-operation-accounts (connection keys)
    (operation-add! connection keys 1 :issued-at (- +store-now+ 9) :last-used-at (- +store-now+ 2))
    (let ((session (first (list-sessions connection +store-subject+
                                         :limit 1 :now +store-now+
                                         :absolute-ms +sessions-absolute-ms+
                                         :idle-ms +sessions-idle-ms+))))
      (is equal (list (invariant-uuid 1) +store-subject+ '() "s2" (- +store-now+ 9)
                      (- +store-now+ 2))
          (list (session-id session) (session-subject session) (session-permissions session)
                (session-generation session) (session-issued-at session)
                (session-last-used-at session))))))

(define-test a-session-is-found-by-its-own-subject-alone
  ;; ADR 0004 AC 2. WATCH IT FAIL: the subject left out of the statement
  (with-operation-accounts (connection keys)
    (let ((id (operation-add! connection keys 1)))
      (true (operation-found? connection id))
      (false (operation-found? connection id :subject +store-other-subject+))
      (false (operation-found? connection (invariant-uuid 2))))))

;;; SES-03

(define-test a-rotation-stores-the-new-session-ends-the-old-and-says-so-once
  ;; SES-03; ADR 0012 AC 5 and AC 8. WATCH IT FAIL: the old session left active; the event about
  ;; the old one; the last use copied; the permissions left out
  (with-operation-accounts (connection keys)
    (let ((old (store-credential))
          (new (store-credential (invariant-uuid 1))))
      (store-session! connection keys old
                      :issued-at (- +store-now+ 70) :last-used-at (- +store-now+ 60))
      (operation-add! connection keys 2)
      (let ((session (operation-rotate! connection keys old new 10))
            (now (+ 10 +store-now+)))
        (is equal (list (invariant-uuid 1) +store-subject+ '(:admin) "s2" (- +store-now+ 70) now)
            (list (session-id session) (session-subject session) (session-permissions session)
                  (session-generation session) (session-issued-at session)
                  (session-last-used-at session)))
        (is equal (list (- +store-now+ 70) now nil)
            (store-session-times connection (invariant-uuid 1)))
        ;; the old one keeps its own times
        (is equal (list (- +store-now+ 70) (- +store-now+ 60) now) (store-session-times connection))
        (is equal (list +store-now+ +store-now+ nil)
            (store-session-times connection (invariant-uuid 2)))
        (is equalp (list (list +store-subject+ "s2" (make-verifier keys new)))
            (query-rows connection "SELECT subject, generation, verifier FROM sessions WHERE id = ?"
                        (invariant-uuid 1)))
        ;; the choice is %ROTATION-EVENT-RESOURCE's: the new session
        (is equal (list (list "session_rotated" "succeeded" +store-subject+ (invariant-uuid 1)
                              +store-subject+ +store-request-id+ now))
            (store-audit-rows connection))
        (is eq :refuse (sessions-ask connection keys old 10))
        (is eq :pass (sessions-ask connection keys new 10))))))

(define-test a-session-that-is-gone-is-not-rotated-and-nothing-is-written
  ;; WATCH IT FAIL: any one of the guards left out
  (dolist (change '("SELECT 1"
                    "DELETE FROM sessions"
                    "UPDATE sessions SET subject = '0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c02'"
                    "UPDATE sessions SET revoked_at_ms = 1"
                    "UPDATE sessions SET issued_at_ms = 1"
                    "UPDATE sessions SET last_used_at_ms = 1"
                    "UPDATE accounts SET state = 'disabled'"
                    "UPDATE accounts SET state = 'deletion-pending'"))
    (with-operation-accounts (connection keys)
      (let ((old (store-credential)))
        (store-session! connection keys old)
        (if (string= "SELECT 1" change) (query-rows connection change) (execute! connection change))
        (let ((before (account-store-rows connection))
              (session (operation-rotate! connection keys old
                                          (store-credential (invariant-uuid 1)) 0)))
          (if (string= "SELECT 1" change)
              (true session)
              (progn (is eq nil session "~A" change)
                     (is equalp before (account-store-rows connection) "~A" change))))))))

(define-test a-rotation-is-whole-or-leaves-nothing
  ;; ADR 0012 AC 8: "atomically". A failure in the place of each of its three statements, and after
  ;; the last. WATCH IT FAIL: the revocation in a transaction of its own
  (with-operation-accounts (connection keys)
    (let ((old (store-credential)))
      (store-session! connection keys old)
      (let ((before (account-store-rows connection)))
        (flet ((undone! (failing what)
                 (fail (funcall failing
                                (lambda ()
                                  (operation-rotate! connection keys old
                                                     (store-credential (invariant-uuid 1)) 0)))
                     'operation-aborted)
                 (is equalp before (account-store-rows connection) "~A" what)))
          (dolist (statements '(0 1 2))
            (undone! (lambda (next) (sign-in-aborting 'execute! next :after statements)) statements))
          (undone! #'sign-in-uncommitted "the commit")))
      (true (operation-rotate! connection keys old (store-credential (invariant-uuid 1)) 0)))))

(define-test two-rotations-of-one-session-leave-one-live-session
  ;; the second finds the session revoked, in its own transaction
  (with-operation-accounts (connection keys)
    (let ((old (store-credential)))
      (store-session! connection keys old)
      (flet ((rotate! (number)
               (operation-rotate! connection keys old (store-credential (invariant-uuid number))
                                  number)))
        (is eq nil (sessions-interposed (lambda () (true (rotate! 1))) (lambda () (rotate! 2)))))
      (is equal (list (invariant-uuid 1)) (operation-listed connection))
      (is = 1 (length (store-audit-rows connection))))))

;;; SES-04

(defun operation-revoke! (connection id &key (subject +store-subject+) (actor subject) (after 0))
  (with-write-transaction (connection)
    (revoke-session! connection id subject
                     :actor actor :event-id (operation-event-id after)
                     :request-id +store-request-id+ :now (+ +store-now+ after)
                     :absolute-ms +sessions-absolute-ms+ :idle-ms +sessions-idle-ms+)))

(define-test a-session-is-revoked-once-and-what-has-ended-is-not-written
  ;; SES-04. WATCH IT FAIL: a revoked session given a new time; an expired one revoked; a foreign
  ;; one told from an absent one, or revoked
  (with-operation-accounts (connection keys)
    (let ((live (operation-add! connection keys 1))
          (revoked (operation-add! connection keys 2 :revoked-at 7))
          (idle (operation-add! connection keys 3
                                :issued-at (- +store-now+ +sessions-idle-ms+)))
          (old (operation-add! connection keys 4
                               :issued-at (- +store-now+ +sessions-absolute-ms+)
                               :last-used-at +store-now+))
          (foreign (operation-add! connection keys 5 :subject +store-other-subject+))
          (before (account-store-rows connection)))
      (is eq :unchanged (operation-revoke! connection revoked))
      (is eq :unchanged (operation-revoke! connection idle))
      (is eq :unchanged (operation-revoke! connection old))
      (is eq :not-found (operation-revoke! connection foreign))
      (is eq :not-found (operation-revoke! connection (invariant-uuid 6)))
      (is equalp before (account-store-rows connection))
      ;; by an administrator: the subject is the session's, the actor is not
      (is eq :revoked (operation-revoke! connection live :actor +store-other-subject+ :after 1))
      (is eq :unchanged (operation-revoke! connection live :after 2))
      (is equal (list +store-now+ +store-now+ (1+ +store-now+))
          (store-session-times connection live))
      (is equal (list nil 7 nil nil nil)
          (mapcar (lambda (id) (third (store-session-times connection id)))
                  (list foreign revoked idle old (invariant-uuid 6))))
      (is equal (list (list "session_revoked" "succeeded" +store-subject+ live
                            +store-other-subject+ +store-request-id+ (1+ +store-now+)))
          (store-audit-rows connection)))))

(define-test a-revocation-and-its-event-are-one
  ;; ADR 0012 AC 5
  (with-operation-accounts (connection keys)
    (let* ((id (operation-add! connection keys 1))
           (before (account-store-rows connection)))
      (dolist (statements '(0 1))
        (fail (sign-in-aborting 'execute! (lambda () (operation-revoke! connection id))
                                :after statements)
            'operation-aborted)
        (is equalp before (account-store-rows connection))))))

(define-test a-rotation-and-a-revocation-never-leave-two-live-sessions
  ;; in both orders, the one inside the other's request and before its transaction
  (flet ((left-after (first second)
           (with-operation-accounts (connection keys)
             (let ((old (store-credential)))
               (store-session! connection keys old)
               (flet ((run (what)
                        (ecase what
                          (:rotate (and (operation-rotate! connection keys old
                                                           (store-credential (invariant-uuid 1)) 1)
                                        t))
                          (:revoke (operation-revoke! connection (credential-id old) :after 2)))))
                 (let* ((inner nil)
                        (outer (sessions-interposed (lambda () (setf inner (run first)))
                                                    (lambda () (run second)))))
                   (list inner outer (operation-listed connection :now (+ 2 +store-now+)))))))))
    (is equal (list t :unchanged (list (invariant-uuid 1))) (left-after :rotate :revoke))
    (is equal (list :revoked nil '()) (left-after :revoke :rotate))))

;;; SES-05

(define-test every-session-of-a-subject-is-revoked-and-counted-without-an-event
  ;; WATCH IT FAIL: the time of a revoked session written again; the expired left; every subject's
  (with-operation-accounts (connection keys)
    (operation-add! connection keys 1)
    (operation-add! connection keys 2 :issued-at 1)
    (operation-add! connection keys 3 :revoked-at 7)
    (operation-add! connection keys 4 :subject +store-other-subject+)
    (flet ((revoke! ()
             (with-write-transaction (connection)
               (revoke-sessions! connection +store-subject+ (+ 5 +store-now+)))))
      (is eql 2 (revoke!))
      (is equal (list (+ 5 +store-now+) (+ 5 +store-now+) 7 nil)
          (mapcar (lambda (number)
                    (third (store-session-times connection (invariant-uuid number))))
                  '(1 2 3 4)))
      (is eql 0 (revoke!))
      (is equal '() (store-audit-rows connection)))))

;;; What is refused

(define-test a-transition-of-a-session-needs-a-write-transaction
  ;; WATCH IT FAIL: the check left out: the statements would commit one by one
  (with-operation-accounts (connection keys)
    (let* ((old (store-credential))
           (id (credential-id old))
           (new (store-credential (invariant-uuid 1))))
      (store-session! connection keys old)
      (let ((before (account-store-rows connection)))
        (flet ((refused! (function)
                 (fail (funcall function) 'type-error)
                 (fail (with-read-transaction (connection) (funcall function)) 'type-error)
                 (is equalp before (account-store-rows connection))))
          (refused! (lambda ()
                      (rotate-session! connection new
                                       :keys keys :session-id id :subject +store-subject+
                                       :event-id +store-event-id+ :request-id +store-request-id+
                                       :now +store-now+ :absolute-ms +sessions-absolute-ms+
                                       :idle-ms +sessions-idle-ms+)))
          (refused! (lambda ()
                      (revoke-session! connection id +store-subject+
                                       :actor +store-subject+ :event-id +store-event-id+
                                       :request-id +store-request-id+ :now +store-now+
                                       :absolute-ms +sessions-absolute-ms+
                                       :idle-ms +sessions-idle-ms+)))
          (refused! (lambda () (revoke-sessions! connection +store-subject+ +store-now+))))))))

(define-test the-operations-on-sessions-show-no-argument-in-the-wrong-place
  ;; an identifier's place may hold a credential's text
  (with-operation-accounts (connection keys)
    (let ((credential (store-credential (invariant-uuid 1)))
          (old (store-credential)))
      (store-session! connection keys old)
      (flet ((listed (connection subject &rest options)
               (apply #'list-sessions connection subject
                      (append options (list :limit 1 :now 1 :absolute-ms 1 :idle-ms 1))))
             (found (connection id subject &rest options)
               (apply #'find-live-session connection id subject
                      (append options (list :now 1 :absolute-ms 1 :idle-ms 1))))
             (rotated (credential &rest options)
               (with-write-transaction (connection)
                 (apply #'rotate-session! connection credential
                        (append options
                                (list :keys keys :session-id (credential-id old)
                                      :subject +store-subject+ :event-id +store-event-id+
                                      :request-id +store-request-id+ :now +store-now+
                                      :absolute-ms +sessions-absolute-ms+
                                      :idle-ms +sessions-idle-ms+)))))
             (revoked (id subject &rest options)
               (with-write-transaction (connection)
                 (apply #'revoke-session! connection id subject
                        (append options
                                (list :actor +store-subject+ :event-id +store-event-id+
                                      :request-id +store-request-id+ :now +store-now+
                                      :absolute-ms +sessions-absolute-ms+
                                      :idle-ms +sessions-idle-ms+))))))
        (let ((id (credential-id old)))
          (redaction-each
            (listed m +store-subject+) (listed connection m)
            (listed connection +store-subject+ :after m)
            (listed connection +store-subject+ :limit m) (listed connection +store-subject+ :now m)
            (listed connection +store-subject+ :absolute-ms m)
            (listed connection +store-subject+ :idle-ms m)
            (found m id +store-subject+) (found connection m +store-subject+)
            (found connection id m) (found connection id +store-subject+ :now m)
            (rotated m)
            (rotated (make-credential :api-token (invariant-uuid 1) (credential-counting-secret)))
            (rotated credential :keys m) (rotated credential :session-id m)
            (rotated credential :subject m) (rotated credential :event-id m)
            (rotated credential :request-id m) (rotated credential :now m)
            (rotate-session! m credential) (revoke-session! m id +store-subject+)
            (revoked m +store-subject+) (revoked id m) (revoked id +store-subject+ :actor m)
            (revoked id +store-subject+ :event-id m) (revoked id +store-subject+ :request-id m)
            (revoked id +store-subject+ :now m)
            (revoke-sessions! m +store-subject+ 1)
            (with-write-transaction (connection) (revoke-sessions! connection m 1))
            (with-write-transaction (connection)
              (revoke-sessions! connection +store-subject+ m)))
          ;; none of them has left anything
          (is equal (list +store-now+ +store-now+ nil) (store-session-times connection))
          (is equal '() (store-audit-rows connection)))))))

(define-test nothing-a-rotation-or-a-revocation-stores-holds-a-secret
  ;; ADR 0012 AC 5 and the verification plan, "Secret-canary evidence (Koseki)"
  (with-database (path)
    (with-connection (keeper path)
      (query-rows keeper "SELECT subject FROM accounts")
      (with-connection (connection path)
        (let ((keys (store-keys))
              (old (store-credential))
              (new (make-credential :session (invariant-uuid 1) (credential-counting-secret))))
          (store-account! connection)
          (store-session! connection keys old)
          (true (operation-rotate! connection keys old new 1))
          (is eq :revoked (operation-revoke! connection (invariant-uuid 1) :after 2))
          (close-connection! connection)
          (true (store-log-held? path))
          (is equal '()
              (search-database
               (make-canary-search (list* (make-canary "new-text" (credential-text new))
                                          (make-canary "new-secret" (credential-counting-secret))
                                          (make-canary "new-csrf" (csrf-token new))
                                          (koseki-canaries)))
               path)))))))

(define-test the-statement-of-a-list-finds-its-rows-in-order-by-an-index
  ;; WATCH IT FAIL: two statements, or one with `? IS NULL OR id < ?`
  (with-database (path)
    (with-connection (connection path)
      (dolist (after (list nil +store-event-id+))
        (is equal '("SEARCH sessions USING INDEX sessions_by_subject (subject=? AND id<?)")
            (plan-of path (lambda ()
                            (list-sessions connection +store-subject+
                                           :after after :limit 2 :now 1
                                           :absolute-ms 2 :idle-ms 2))))))))

(define-test a-principal-without-a-session-has-presented-none
  ;; WATCH IT FAIL: the comparison by STRING=, which compares with the name of NIL
  (false (presented-session? "NIL" '()))
  (true (presented-session? (invariant-uuid 1) (list :session-id (invariant-uuid 1))))
  (false (presented-session? (invariant-uuid 1) (list :session-id (invariant-uuid 2)))))
