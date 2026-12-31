(in-package #:konbini.app.tests)

;;;; Reading and replacing accounts over HTTP (WP26): services/koseki/src/http/account-routes.lisp.
;;;; The helpers are prefixed KSA-; those with KS-, KSS- and KSI- are of koseki-support.lisp,
;;;; koseki-session-tests.lisp and koseki-sign-in-tests.lisp.

(define-test the-entity-tag-of-an-account-is-good-under-both-paths-and-once
  ;; ADR 0003 on strong tags, 304 and 412; ADR 0012 AC 6: "at most one success".
  ;; WATCH IT FAIL: the path or the capability put into the entity tag; (b) IF-MATCH? asked before
  ;; the transaction, which OF-TWO-PATCHES-WITH-ONE-TAG-ONE-SUCCEEDS holds
  (ks-call-with-application
   (lambda (application port events path)
     (declare (ignore application events))
     (ksi-add-account! path +ks-subject+ "hana")
     (let ((token (ks-token-headers +ks-subject+ :admin? t))
           (subject (concatenate 'string "/api/v1/admin/accounts/subjects/" +ks-subject+)))
       (multiple-value-bind (status headers) (ks-request port :get subject :headers token)
         (is eql 200 status)
         (let ((tag (or (ksi-header headers "etag") "\"none\"")))
           (flet ((patch (name)
                    (values (ks-request port :patch "/api/v1/accounts/me"
                                        :headers (cons (cons "If-Match" tag) token)
                                        :body (format nil "{\"display_name\":\"~A\"}" name)
                                        :media-type "application/merge-patch+json"))))
             (is eql 304 (ks-request port :get "/api/v1/accounts/me"
                                     :headers (cons (cons "If-None-Match" tag) token)))
             (is eql 200 (patch "Hana S."))
             (is eql 412 (patch "Hana T.")))))
       (is equal "Hana S." (ksi-query path "SELECT display_name FROM accounts"))))
   nil #'st-authenticate))

(alexandria:define-constant +ksa-me+ "/api/v1/accounts/me" :test #'string=)
(alexandria:define-constant +ksa-subjects+ "/api/v1/admin/accounts/subjects" :test #'string=)
(alexandria:define-constant +ksa-patch+ "application/merge-patch+json" :test #'string=)

(defun ksa-subject (subject)
  "The path of SUBJECT for an administrator."
  (concatenate 'string +ksa-subjects+ "/" subject))

(defun ksa-call (function &optional pairs)
  "KS-CALL-WITH-APPLICATION for tokens, with a KSI-HASHER in the place of libargon2."
  (let ((hasher (make-ksi-hasher)))
    (sb-int:encapsulate 'konbini.service.koseki:open-argon2! 'ksa-hashing
                        (lambda (open) (declare (ignore open)) (ksi-argon2 hasher)))
    (unwind-protect (ks-call-with-application function pairs #'st-authenticate)
      (sb-int:unencapsulate 'konbini.service.koseki:open-argon2! 'ksa-hashing))))

(defun ksa-administrator! (path subject login-name &key (state "active") (phc "a hash"))
  "An account that holds admin, with a password unless PHC is NIL."
  (ksi-add-account! path subject login-name :state state :phc phc)
  (kss-execute! path "INSERT INTO account_permissions VALUES (?, 'admin')" subject))

(defun ksa-stored (path)
  "Every row that a replacement may write."
  (mapcar (lambda (table) (ks-rows path (format nil "SELECT * FROM ~A ORDER BY 1, 2" table)))
          '("accounts" "account_permissions" "audit_events")))

(defun ksa-get (port target headers)
  "The status, the entity tag and the body of a GET."
  (multiple-value-bind (status answered body) (ks-request port :get target :headers headers)
    (values status (ksi-header answered "etag") body)))

(defun ksa-patch (port target headers tag body)
  "The status, the headers and the body of a PATCH with TAG, or with no If-Match when it is NIL."
  (ks-request port :patch target
              :headers (if tag (cons (cons "If-Match" tag) headers) headers)
              :body body :media-type +ksa-patch+))

(defun ksa-code (status headers body)
  "STATUS and the code of the Problem in BODY, when it is one."
  (declare (ignore headers))
  (if (>= status 400) (list status (ksi-member body "code")) (list status)))

(define-test an-account-is-one-representation-for-its-owner-and-for-an-administrator
  ;; ADR 0014, "Public API". WATCHED: the state written as it is stored; the tag of one path made
  ;; otherwise than that of the other
  (ksa-call
   (lambda (application port events path)
     (declare (ignore application events))
     (ksi-add-account! path +ks-subject+ "hana" :phc "a hash")
     (kss-execute! path "UPDATE accounts SET display_name = 'Hana S.', updated_at_ms = 1500, revision = 3")
     (ksa-administrator! path +ksi-ren+ "ren")
     (let ((shown (format nil "{\"id\":\"~A\",\"login_name\":\"hana\",\"display_name\":\"Hana S.\",\"permissions\":[],\"state\":\"active\",\"created_at\":\"1970-01-01T00:00:00.001Z\",\"updated_at\":\"1970-01-01T00:00:01.500Z\"}"
                          +ks-subject+))
           (admin (ks-token-headers +ksi-ren+ :admin? t)))
       (multiple-value-bind (status own-tag body)
           (ksa-get port +ksa-me+ (ks-token-headers +ks-subject+))
         (is eql 200 status)
         (is equal shown body)
         (multiple-value-bind (status tag body) (ksa-get port (ksa-subject +ks-subject+) admin)
           (is eql 200 status)
           (is equal shown body)
           (is equal own-tag tag)))
       ;; an administrator reads an account in any state
       (dolist (row '(("disabled" "disabled") ("deletion-pending" "deletion_pending")))
         (kss-execute! path "UPDATE accounts SET state = ? WHERE login_name = 'hana'" (first row))
         (multiple-value-bind (status tag body) (ksa-get port (ksa-subject +ks-subject+) admin)
           (declare (ignore tag))
           (is eql 200 status)
           (is equal (second row) (ksi-member body "state"))))
       (is eql 404 (ksa-get port (ksa-subject +ksi-yui+) admin))))))

(define-test an-owner-whose-account-has-ended-is-unauthorized-before-anything-else
  ;; The docstring of UPDATE-OWN-ACCOUNT-STAGES: "before any other answer".
  ;; WATCHED: 412 for a stale tag first; 404 for an account that is gone
  (ksa-call
   (lambda (application port events path)
     (declare (ignore application events))
     (ksi-add-account! path +ks-subject+ "hana")
     (let* ((token (ks-token-headers +ks-subject+))
            (tag (nth-value 1 (ksa-get port +ksa-me+ token))))
       (flet ((check! (headers)
                (is eql 401 (ksa-get port +ksa-me+ headers))
                (dolist (tag (list tag "\"stale\""))
                  (is equal '(401 "unauthorized")
                      (multiple-value-call #'ksa-code
                        (ksa-patch port +ksa-me+ headers tag "{\"display_name\":\"X\"}"))))))
         (check! (ks-token-headers +ksi-yui+))
         (dolist (state '("disabled" "deletion-pending"))
           (kss-execute! path "UPDATE accounts SET state = ?" state)
           (let ((before (ksa-stored path)))
             (check! token)
             (is equal before (ksa-stored path)))))))))

(define-test an-owner-changes-the-display-name-alone-and-a-no-op-leaves-the-tag
  ;; KAC-03, KAC-04; ADR 0012 AC 6. WATCHED: the members of the administration's patch allowed
  ;; under /me; a new revision for a patch that changes nothing; the subject of the event and its
  ;; actor left out
  (ksa-call
   (lambda (application port events path)
     (declare (ignore application events))
     (ksi-add-account! path +ks-subject+ "hana")
     (let* ((token (cons (cons "Idempotency-Key" "one") (ks-token-headers +ks-subject+)))
            (tag (nth-value 1 (ksa-get port +ksa-me+ token)))
            (before (ksa-stored path)))
       (dolist (body '("{}" "{\"display_name\":\"hana\"}"))
         (multiple-value-bind (status headers) (ksa-patch port +ksa-me+ token tag body)
           (is eql 200 status)
           (is equal tag (ksi-header headers "etag"))))
       (dolist (name '("login_name" "permissions" "state" "id"))
         (is equal '(422 "validation_error")
             (multiple-value-call #'ksa-code
               (ksa-patch port +ksa-me+ token tag (format nil "{\"~A\":\"hana\"}" name)))))
       (is equal before (ksa-stored path))
       (multiple-value-bind (status headers body)
           (ksa-patch port +ksa-me+ token tag "{\"display_name\":\"Hana S.\"}")
         (is eql 200 status)
         (is equal "Hana S." (ksi-member body "display_name"))
         (false (equal tag (ksi-header headers "etag")))
         ;; the answer is the account as a GET shows it
         (multiple-value-bind (status now-tag now-body) (ksa-get port +ksa-me+ token)
           (is eql 200 status)
           (is equal now-tag (ksi-header headers "etag"))
           (is equal now-body body))
         (is equal (list (list "account_changed" "succeeded" +ks-subject+ nil +ks-subject+
                               (ksi-header headers "x-request-id")))
             (ks-rows path "SELECT kind, outcome, subject, resource, actor, request_id FROM audit_events")))
       (is = 0 (ksi-count path "idempotency_records"))))))

(define-test a-patch-of-an-administrator-is-refused-by-the-first-reason
  ;; ADR 0014, AC 16: 403 before 428, 422, 404, 412 and last_admin; the state model for the rest.
  ;; WATCHED: the claim after the guard; 412 before 404; the path judged after the account is read
  (ksa-call
   (lambda (application port events path)
     (declare (ignore application events))
     (ksa-administrator! path +ks-subject+ "hana")
     (ksi-add-account! path +ksi-ren+ "ren" :state "disabled")
     (ksi-add-account! path +ksi-aki+ "aki" :state "deletion-pending")
     ;; Mio is an administrator without a password: she acts, and is not counted
     (ksa-administrator! path +ksi-yui+ "mio" :phc nil)
     (let ((admin (ks-token-headers +ksi-yui+ :admin? t))
           (before (ksa-stored path)))
       (flet ((tag (subject) (nth-value 1 (ksa-get port (ksa-subject subject) admin)))
              (answer (subject tag body)
                (multiple-value-call #'ksa-code
                  (ksa-patch port (ksa-subject subject) admin tag body))))
         (let ((nobody +ks-nobody+)
               (stale "\"stale\"")
               (wrong "{\"login_name\":null}")
               (name "{\"display_name\":\"X\"}"))
           (is equal '(428 "precondition_required") (answer nobody nil wrong))
           (is equal '(422 "validation_error") (answer nobody stale wrong))
           (is equal '(422 "validation_error") (answer (string-upcase +ks-subject+) stale name))
           (is equal '(404 "not_found") (answer nobody stale name))
           (is equal '(412 "precondition_failed") (answer +ksi-aki+ stale name))
           (is equal '(409 "conflict") (answer +ksi-aki+ (tag +ksi-aki+) name))
           (is equal '(409 "conflict") (answer +ksi-aki+ (tag +ksi-aki+) "{}"))
           (is equal '(200) (answer +ks-subject+ (tag +ks-subject+) "{\"login_name\":\"HANA\"}"))
           ;; the claim is judged before the guard, and the guard counts no one without a password
           (is equal '(409 "conflict") (answer +ks-subject+ (tag +ks-subject+)
                                               "{\"login_name\":\"ren\",\"permissions\":[]}"))
           (is equal '(409 "last_admin") (answer +ks-subject+ (tag +ks-subject+)
                                                 "{\"permissions\":[]}")))
         (is equal before (ksa-stored path)))))))

(define-test what-a-token-may-not-ask-is-403-whatever-else-is-wrong
  ;; ADR 0014 AC 14, 15, 16 and 42; "Session-only operations" of the state model.
  ;; WATCHED: a rule left out of the manifest; a look-alike taken for the name it resembles
  (ksa-call
   (lambda (application port events path)
     (declare (ignore application events))
     (ksa-administrator! path +ks-subject+ "hana")
     (ksi-add-account! path +ksi-ren+ "ren")
     (let ((token (ks-token-headers +ks-subject+ :admin? t))
           (session (list (cons "Cookie" (st-cookie +ks-subject+ :admin? t)) (ct-origin)))
           (nobody +ks-nobody+)
           (before (ksa-stored path)))
       (flet ((answer (headers subject tag body)
                (multiple-value-call #'ksa-code
                  (ksa-patch port (ksa-subject subject) headers tag body)))
              (tag (subject) (nth-value 1 (ksa-get port (ksa-subject subject) token))))
         (dolist (row (list (list +ksi-ren+ "{\"permissions\":[\"admin\"]}")
                            (list nobody "{\"permissions\":[\"admin\"],\"login_name\":7}")
                            (list +ks-subject+ "{\"login_name\":\"ren\"}")
                            (list +ks-subject+ "{\"permissions\":[]}")))
           (dolist (tag (list nil "\"stale\""))
             (is equal '(403 "forbidden") (answer token (first row) tag (second row)) "~S" row)))
         (dolist (row (list (list +ksi-ren+ "{\"permissions\":\"admin\"}")
                            (list +ksi-ren+ "{\"permissions\":[[\"admin\"]]}")
                            (list +ksi-ren+ "{\"Permissions\":[\"admin\"]}")
                            (list (remove #\- +ks-subject+) "{\"login_name\":\"x\"}")
                            (list (concatenate 'string "%20" +ks-subject+)
                                  "{\"permissions\":[]}")))
           (is equal '(422 "validation_error") (answer token (first row) "\"stale\"" (second row))
               "~S" row))
         ;; the rules take another case of the identifier for the subject's own
         (is equal '(403 "forbidden") (answer token (string-upcase +ks-subject+) "\"stale\""
                                              "{\"permissions\":[]}"))
         (is equal before (ksa-stored path))
         ;; what a token may do, and the same requests of a session
         (is equal '(200) (answer token +ks-subject+ (tag +ks-subject+)
                                  "{\"display_name\":\"H\"}"))
         (is equal '(200) (answer token +ksi-ren+ (tag +ksi-ren+)
                                  "{\"login_name\":\"Rin\",\"permissions\":[]}"))
         (is equal '(200) (answer session +ksi-ren+ (tag +ksi-ren+)
                                  "{\"permissions\":[\"admin\"]}"))
         (is equal '(409 "conflict") (answer session +ks-subject+ (tag +ks-subject+)
                                             "{\"login_name\":\"RIN\",\"permissions\":[]}"))
         ;; Rin holds admin now and has no password, so Hana is the last who can sign in
         (is equal '(409 "last_admin") (answer session +ks-subject+ (tag +ks-subject+)
                                               "{\"permissions\":[]}")))
       (is equal '(("hana" "H" 2) ("rin" "ren" 3))
           (ks-rows path "SELECT login_name, display_name, revision FROM accounts ORDER BY subject"))
       ;; each change has one event, whose actor is the administrator
       (is equal (list (list +ks-subject+ +ks-subject+) (list +ksi-ren+ +ks-subject+)
                       (list +ksi-ren+ +ks-subject+))
           (ks-rows path "SELECT subject, actor FROM audit_events ORDER BY rowid"))))))

(define-test an-identifier-that-is-none-is-refused-beside-what-is-wrong-in-the-body
  ;; WATCHED: the issues of the body lost beside that of the path; the path of a GET not judged
  (ksa-call
   (lambda (application port events path)
     (declare (ignore application events path))
     (let ((admin (ks-token-headers +ks-subject+ :admin? t)))
       (flet ((issues (method &optional body)
                (multiple-value-bind (status headers text)
                    (ks-request port method (ksa-subject "x")
                                :headers (cons (cons "If-Match" "\"stale\"") admin)
                                :body body :media-type +ksa-patch+)
                  (declare (ignore headers))
                  (is eql 422 status)
                  (map 'list (lambda (issue)
                               (list (konbini.lib.json:json-object-get issue "location")
                                     (konbini.lib.json:json-object-get issue "code")))
                       (ksi-member text "errors")))))
         (is equal '(("path" "invalid_identifier")) (issues :get))
         (is equal '(("path" "invalid_identifier")) (issues :patch "{}"))
         (is equal '(("body" "not_a_string") ("path" "invalid_identifier"))
             (issues :patch "{\"display_name\":null}")))))))

;;; Two requests at once

(defun ksa-at-once (first second)
  "The values, as a list, of FIRST and SECOND, functions called on two threads, whose write
transactions begin only when both requests have come so far."
  (let ((entered (list 0))
        (gates (vector (sb-thread:make-semaphore) (sb-thread:make-semaphore)))
        (met (list 0)))
    (sb-int:encapsulate 'konbini.lib.sqlite:call-with-write-transaction 'ksa-barrier
                        (lambda (next &rest arguments)
                          (let ((index (sb-ext:atomic-incf (car entered))))
                            (when (< index 2)
                              (sb-thread:signal-semaphore (svref gates (- 1 index)))
                              (when (ksi-reached? (svref gates index))
                                (sb-ext:atomic-incf (car met)))))
                          (apply next arguments)))
    (unwind-protect
         (let ((threads (mapcar (lambda (function) (dp-safe-thread function "patch at once"))
                                (list first second))))
           (prog1 (mapcar #'sb-thread:join-thread threads)
             (is = 2 (car met) "both requests reached their transaction")))
      (sb-int:unencapsulate 'konbini.lib.sqlite:call-with-write-transaction 'ksa-barrier))))

(define-test of-two-patches-with-one-tag-one-succeeds
  ;; ADR 0012 AC 6: "at most one success". WATCHED: (b) IF-MATCH? asked before the transaction
  (ksa-call
   (lambda (application port events path)
     (declare (ignore application events))
     (ksi-add-account! path +ks-subject+ "hana")
     (ksa-administrator! path +ksi-ren+ "ren")
     (let* ((own (ks-token-headers +ks-subject+))
            (admin (ks-token-headers +ksi-ren+ :admin? t)))
       (dolist (row (list (list +ksa-me+ own +ksa-me+ own)
                          (list +ksa-me+ own (ksa-subject +ks-subject+) admin)
                          (list (ksa-subject +ks-subject+) admin
                                (ksa-subject +ks-subject+) admin)))
         (let ((revision (ksi-query path "SELECT revision FROM accounts WHERE login_name = 'hana'"))
               (events (ksi-count path "audit_events"))
               (tag (nth-value 1 (ksa-get port +ksa-me+ own))))
           (flet ((patch (target headers name)
                    (lambda ()
                      (multiple-value-call #'ksa-code
                        (ksa-patch port target headers tag
                                   (format nil "{\"display_name\":\"~A ~D\"}" name revision))))))
             (let ((answers (ksa-at-once (patch (first row) (second row) "one")
                                         (patch (third row) (fourth row) "two"))))
               (is equal '((200) (412 "precondition_failed")) (sort (copy-list answers) #'< :key #'first))
               (is equal (list (format nil "~A ~D" (if (equal '(200) (first answers)) "one" "two")
                                       revision)
                               (1+ revision))
                   (first (ks-rows path "SELECT display_name, revision FROM accounts WHERE login_name = 'hana'")))
               (is = (1+ events) (ksi-count path "audit_events"))))))))))

(define-test of-two-administrators-that-demote-each-other-one-stays
  ;; ADR 0014 AC 55: "including when two such requests race".
  ;; WATCHED: the others counted before the transaction
  (ksa-call
   (lambda (application port events path)
     (declare (ignore application events))
     (ksa-administrator! path +ks-subject+ "hana")
     (ksa-administrator! path +ksi-ren+ "ren")
     (flet ((demotion (actor subject)
              (let* ((headers (ks-token-headers actor :admin? t))
                     (tag (nth-value 1 (ksa-get port (ksa-subject subject) headers))))
                (lambda ()
                  (multiple-value-call #'ksa-code
                    (ksa-patch port (ksa-subject subject) headers tag "{\"permissions\":[]}"))))))
       (is equal '((200) (409 "last_admin"))
           (sort (ksa-at-once (demotion +ks-subject+ +ksi-ren+) (demotion +ksi-ren+ +ks-subject+))
                 #'< :key #'first))
       (is = 1 (ksi-count path "account_permissions"))
       (is = 1 (ksi-count path "audit_events"))))))

(define-test of-two-accounts-that-ask-for-one-free-name-one-has-it
  ;; WATCHED: the name looked for before the transaction, which ends in a 500
  (ksa-call
   (lambda (application port events path)
     (declare (ignore application events))
     (ksi-add-account! path +ks-subject+ "hana")
     (ksi-add-account! path +ksi-ren+ "ren")
     (let ((admin (ks-token-headers +ksi-yui+ :admin? t)))
       (flet ((renaming (subject)
                (let ((tag (nth-value 1 (ksa-get port (ksa-subject subject) admin))))
                  (lambda ()
                    (multiple-value-call #'ksa-code
                      (ksa-patch port (ksa-subject subject) admin tag
                                 "{\"login_name\":\"Sora\"}"))))))
         (is equal '((200) (409 "conflict"))
             (sort (ksa-at-once (renaming +ks-subject+) (renaming +ksi-ren+)) #'< :key #'first))
         (is = 1 (ksi-query path "SELECT count(*) FROM accounts WHERE login_name = 'sora'")))))))

;;; The list

(defun ksa-number (number)
  "The subject NUMBER, in the order of the numbers."
  (format nil "0199d0c5-7a10-7c3e-9f10-~12,'0D" number))

(defun ksa-page (port query headers)
  "The login names on the page of QUERY and its next cursor, NIL at the end; or the status and code."
  (multiple-value-bind (status answered body)
      (ks-request port :get (concatenate 'string +ksa-subjects+ query) :headers headers)
    (if (eql 200 status)
        (let ((next (konbini.lib.json:json-object-get (ksi-member body "page") "next_cursor")))
          (values (map 'list (lambda (item) (konbini.lib.json:json-object-get item "login_name"))
                       (ksi-member body "items"))
                  (if (eq :null next) nil next)))
        (ksa-code status answered body))))

(define-test the-pages-of-the-accounts-hold-each-once-while-accounts-come-and-go
  ;; ADR 0003, "Cursor pagination"; the owner's answer 1A.
  ;; WATCHED: an offset in the place of the position; the item that is not shown taken for shown
  (ksa-call
   (lambda (application port events path)
     (declare (ignore application events))
     (let ((admin (ks-token-headers +ks-subject+ :admin? t)))
       (flet ((page (query &rest arguments)
                (ksa-page port (apply #'format nil query arguments) admin)))
         (is equal '(() nil) (multiple-value-list (page "")))
         (dolist (number '(1 2 3 4 5))
           (ksi-add-account! path (ksa-number number) (format nil "n~D" number)))
         ;; the limit's edges
         (is equal '(("n5" "n4" "n3" "n2" "n1") nil) (multiple-value-list (page "")))
         (is equal '(("n5" "n4" "n3" "n2" "n1") nil) (multiple-value-list (page "?limit=5")))
         (is equal '(("n5" "n4" "n3" "n2" "n1") nil) (multiple-value-list (page "?limit=100")))
         (dolist (limit '("0" "101" "-1" "x" ""))
           (is equal '(422 "validation_error") (page "?limit=~A" limit) "~A" limit))
         (multiple-value-bind (names cursor) (page "?limit=1")
           (is equal '("n5") names)
           (true cursor))
         (multiple-value-bind (names cursor) (page "?limit=2")
           (is equal '("n5" "n4") names)
           ;; two newer accounts come, and the one the cursor stands on goes, and one to come: what
           ;; comes and goes before the cursor must not balance, or an offset would pass
           (ksi-add-account! path (ksa-number 6) "n6")
           (ksi-add-account! path (ksa-number 7) "n7")
           (kss-execute! path "DELETE FROM accounts WHERE login_name IN ('n4', 'n2')")
           (is equal '(("n3" "n1") nil)
               (multiple-value-list (page "?limit=2&cursor=~A" cursor)))
           (is equal '("n7" "n6" "n5" "n3" "n1") (page ""))
           ;; a cursor is good for this list, this administrator and these filters
           (is equal '(422 "invalid_cursor") (page "?limit=2&state=active&cursor=~A" cursor))
           (is equal '(422 "invalid_cursor") (page "?limit=2&login_name=n1&cursor=~A" cursor))
           (is equal '(422 "invalid_cursor")
               (ksa-page port (format nil "?limit=2&cursor=~A" cursor)
                         (ks-token-headers +ksi-ren+ :admin? t)))
           (is equal '(422 "invalid_cursor") (page "?cursor=x"))))))))

(define-test a-filter-of-the-accounts-is-normalized-and-an-unknown-one-refused
  ;; WATCHED: the login name compared as it was sent; the state deleted refused, or taken for none
  (ksa-call
   (lambda (application port events path)
     (declare (ignore application events))
     (mapc (lambda (number state)
             (ksi-add-account! path (ksa-number number) (format nil "n~D" number) :state state))
           '(1 2 3 4 5) '("active" "disabled" "deletion-pending" "active" "active"))
     (let ((admin (ks-token-headers +ks-subject+ :admin? t)))
       (flet ((page (query &rest arguments)
                (ksa-page port (apply #'format nil query arguments) admin))
              (issues (query)
                (map 'list (lambda (issue)
                             (list (konbini.lib.json:json-object-get issue "code")
                                   (konbini.lib.json:json-object-get issue "parameter")))
                     (ksi-member (nth-value 2 (ks-request
                                               port :get (concatenate 'string +ksa-subjects+ query)
                                               :headers admin))
                                 "errors"))))
         (is equal '("n5" "n4" "n1") (page "?state=active"))
         (is equal '("n2") (page "?state=disabled"))
         (is equal '("n3") (page "?state=deletion_pending"))
         (is equal '(() nil) (multiple-value-list (page "?state=deleted")))
         (is equal '("n4") (page "?login_name=N4"))
         (is equal '() (page "?login_name=n"))
         (is equal '() (page "?login_name=n4&state=disabled"))
         ;; the cursor holds the filter, and is good beside the same one
         (multiple-value-bind (names cursor) (page "?limit=2&state=active")
           (is equal '("n5" "n4") names)
           (is equal '(("n1") nil)
               (multiple-value-list (page "?limit=2&state=active&cursor=~A" cursor)))
           (is equal '(422 "invalid_cursor") (page "?limit=2&cursor=~A" cursor))
           (is equal '(422 "invalid_cursor") (page "?limit=2&state=deleted&cursor=~A" cursor)))
         (dolist (row '(("?state=deletion-pending" ("unknown_state" "state"))
                        ("?state=Active" ("unknown_state" "state"))
                        ("?state=" ("unknown_state" "state"))
                        ("?login_name=" ("invalid_login_name" "login_name"))
                        ("?login_name=a%20b" ("invalid_login_name" "login_name"))
                        ("?state=active&state=active" ("repeated_parameter" "state"))
                        ("?login_name=n1&login_name=n1" ("repeated_parameter" "login_name"))
                        ("?state=x&login_name=&limit=0" ("invalid_login_name" "login_name")
                         ("out_of_range" "limit") ("unknown_state" "state"))))
           (is equal (sort (copy-list (rest row)) #'string< :key #'first)
               (sort (issues (first row)) #'string< :key #'first) "~A" (first row))))))))

;;; Secrets

(defun ksa-columns (path)
  "(TABLE . ROWS) of every table of the database at PATH."
  (mapcar (lambda (row)
            (cons (first row) (ks-rows path (format nil "SELECT * FROM ~A" (first row)))))
          (ks-rows path "SELECT name FROM sqlite_schema WHERE type = 'table'")))

(define-test no-answer-event-or-column-of-these-operations-holds-a-secret
  ;; ADR 0014 AC 56; with Koseki's own authenticator, so that a session is what asks.
  ;; WATCHED: the hash put into the representation; the cookie into the event of a refusal
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application))
     (kss-execute! path "INSERT INTO account_permissions VALUES (?, 'admin')" +ks-subject+)
     (let* ((session (ks-session-headers port "hana"))
            (cookie (cdr (first session)))
            (text (subseq cookie (1+ (position #\= cookie))))
            (own (ksa-subject +ks-subject+))
            (tag (nth-value 1 (ksa-get port +ksa-me+ session)))
            (answers
              (list (multiple-value-list (ks-request port :get +ksa-me+ :headers session))
                    (multiple-value-list (ks-request port :get own :headers session))
                    (multiple-value-list (ks-request port :get +ksa-subjects+ :headers session))
                    (multiple-value-list
                     (ksa-patch port +ksa-me+ session tag "{\"display_name\":\"Hana S.\"}"))
                    (multiple-value-list (ksa-patch port own session tag "{\"permissions\":[]}"))
                    (multiple-value-list (ksa-patch port own session tag "{\"password\":\"x\"}"))
                    ;; a session without its token: the authenticator's refusal
                    (multiple-value-list
                     (ksa-patch port +ksa-me+ (remove "X-CSRF-Token" session
                                                      :key #'car :test #'string=)
                                tag "{}"))
                    (let ((tag (nth-value 1 (ksa-get port +ksa-me+ session))))
                      (multiple-value-list
                       (ksa-patch port own session tag "{\"permissions\":[]}"))))))
       (is equal '(200 200 200 200 412 422 403 409) (mapcar #'first answers))
       (let ((hashes (alexandria:hash-table-keys (ksi-hasher-hashes hasher)))
             (secrets (list *ks-password* text (subseq text (- (length text) 43))
                            (cdr (assoc "X-CSRF-Token" session :test #'string=)))))
         (dolist (secret (append secrets hashes))
           (false (st-holds? answers secret))
           (false (st-holds? (funcall events) secret)))
         ;; the hash has one place, and no other secret has any
         (let ((columns (ksa-columns path)))
           (is = 1 (ksi-query path "SELECT count(*) FROM audit_events WHERE kind = 'account_changed'"))
           (dolist (secret secrets) (false (st-holds? columns secret)))
           (dolist (hash hashes)
             (false (st-holds? (remove "password_credentials" columns
                                       :key #'car :test #'string=)
                               hash)))))))))

;;; The document

(defun ksa-operations ()
  "(METHOD TARGET OPERATION-ID) of each operation of WP26."
  (list (list :get +ksa-me+ "accounts.getOwnAccount")
        (list :patch +ksa-me+ "accounts.updateOwnAccount")
        (list :get +ksa-subjects+ "accounts.listSubjects")
        (list :get (ksa-subject +ks-subject+) "accounts.getSubject")
        (list :patch (ksa-subject +ks-subject+) "accounts.updateSubject")))

(defun ksa-request-of (method &optional id)
  "The headers and the body of a request that only a stale entity tag is wrong with."
  (declare (ignore id))
  (let ((token (ks-token-headers +ks-subject+ :admin? t)))
    (if (eq :patch method)
        (values (list* (cons "Content-Type" +ksa-patch+) (cons "If-Match" "\"stale\"") token) "{}")
        (values token nil))))

(defun ksa-refusals! (recorder port)
  "What is refused of every operation before its handler, but the budget of requests."
  (dolist (entry (ksa-operations))
    (destructuring-bind (method target id) entry
      (multiple-value-bind (headers body) (ksa-request-of method)
        (flet ((check! (status target headers body)
                 (ct-check! recorder port method target status id :headers headers :body body)))
          (check! 400 (concatenate 'string target "?a=%zz") headers body)
          (check! 422 (concatenate 'string target "?colour=red") headers body)
          (check! 401 target (remove "Authorization" headers :key #'car :test #'string=) body)
          (check! 406 target (cons (cons "Accept" "text/html") headers) body)
          (check! 413 target (append headers (list (cons "Content-Length" "99999999"))) nil)
          ;; arranged, as in the suite of the full profile
          (check! 500 target (append headers (list (cons +ct-server-status-header+ "1"))) body)
          (when (eq :patch method)
            (check! 400 target headers "{")
            (check! 412 target headers body)
            (check! 415 target (cons (cons "Content-Type" "text/plain") (rest headers)) "hello")
            (check! 422 target headers "{\"display_name\":null}")
            (check! 428 target (remove "If-Match" headers :key #'car :test #'string=) body))
          (when (alexandria:starts-with-subseq +ksa-subjects+ target)
            (check! 403 target
                    (cons (first (ks-token-headers +ks-subject+))
                          (remove "Authorization" headers :key #'car :test #'string=))
                    body)))))))

(defun ksa-answers! (recorder port)
  "What the handlers answer. Hana is the only administrator who can sign in, and Ren holds a name."
  (let ((token (ks-token-headers +ks-subject+ :admin? t))
        (own (ksa-subject +ks-subject+))
        (nobody (ksa-subject +ksi-yui+)))
    (labels ((get! (status target id &rest headers)
               (ksi-header (ct-check! recorder port :get target status id
                                      :headers (append headers token))
                           "etag"))
             (patch! (status target id tag body &optional (headers token))
               (ksi-header (ct-check! recorder port :patch target status id
                                      :headers (list* (cons "Content-Type" +ksa-patch+)
                                                      (cons "If-Match" tag) headers)
                                      :body body)
                           "etag")))
      (get! 200 +ksa-subjects+ "accounts.listSubjects")
      (get! 200 (concatenate 'string +ksa-subjects+ "?limit=1&state=active&login_name=hana")
            "accounts.listSubjects")
      (let* ((tag (get! 200 +ksa-me+ "accounts.getOwnAccount"))
             (known (cons "If-None-Match" tag)))
        (is equal tag (get! 200 own "accounts.getSubject"))
        (is equal tag (get! 304 +ksa-me+ "accounts.getOwnAccount" known))
        (is equal tag (get! 304 own "accounts.getSubject" known))
        (get! 404 nobody "accounts.getSubject")
        (patch! 404 nobody "accounts.updateSubject" tag "{}")
        (let ((tag (patch! 200 +ksa-me+ "accounts.updateOwnAccount" tag
                           "{\"display_name\":\"Hana S.\"}"))
              (session (list (cons "Cookie" (st-cookie +ks-subject+ :admin? t)) (ct-origin))))
          (patch! 409 own "accounts.updateSubject" tag "{\"login_name\":\"ren\"}" session)
          (patch! 409 own "accounts.updateSubject" tag "{\"permissions\":[]}" session)
          (patch! 200 own "accounts.updateSubject" tag
                  "{\"login_name\":\"hana2\",\"permissions\":[\"admin\"]}" session))))))

(defun ksa-spent! (recorder port)
  "The 429 of each operation, once its subject has spent the requests of a minute."
  (kso-at-one-instant
   (lambda ()
     (dolist (entry (ksa-operations))
       (destructuring-bind (method target id) entry
         (multiple-value-bind (headers body) (ksa-request-of method)
           (true (serapeum:nlet next ((sent 0))
                   (multiple-value-bind (status answered findings)
                       (ct-send! recorder port method target :headers headers :body body)
                     (is equal id answered)
                     (is equal '() (ct-findings-text findings))
                     (cond ((eql 429 status) t)
                           ((< sent 80) (next (1+ sent)))
                           (t nil))))
                 "no 429 of ~A" id)))))))

(define-test every-documented-answer-on-accounts-is-given-and-no-other
  ;; ADR 0008, "coverage gate": 61 pairs of a status and a media type, and the code last_admin.
  ;; WATCHED: a status left out here
  (let ((recorder nil)
        (pointers '("/paths/~1api~1v1~1accounts~1me/get" "/paths/~1api~1v1~1accounts~1me/patch"
                    "/paths/~1api~1v1~1admin~1accounts~1subjects/get"
                    "/paths/~1api~1v1~1admin~1accounts~1subjects~1{subject_id}/")))
    (ksa-call
     (lambda (application port events path)
       (declare (ignore application events))
       (setf recorder (make-ct-recorder :document (ct-document port)))
       (is = 62 (length (ks-ledger-findings recorder pointers)))
       (ksa-administrator! path +ks-subject+ "hana")
       (ksi-add-account! path +ksi-ren+ "ren")
       (ksa-refusals! recorder port)
       (ksa-answers! recorder port)))
    (ksa-call
     (lambda (application port events path)
       (declare (ignore events))
       (ksa-administrator! path +ks-subject+ "hana")
       ;; the one connection of the pool is taken
       (konbini.lib.sqlite:with-pooled-connection
           (connection (konbini.service.koseki:koseki-pool (spine-service application "koseki")))
         (true connection)
         (dolist (entry (ksa-operations))
           (destructuring-bind (method target id) entry
             (multiple-value-bind (headers body) (ksa-request-of method)
               (ct-check! recorder port method target 503 id :headers headers :body body)))))
       (ksa-spent! recorder port))
     '(("koseki.database.pool-size" . "1")
       ("koseki.database.checkout-timeout-ms" . "100")
       ("koseki.database.readiness-timeout-ms" . "100")
       ("application.rate-limit.requests-per-minute" . "60")))
    (ksa-call
     (lambda (application port events path)
       (declare (ignore application events path))
       (ct-insecure! recorder port (ksa-operations) #'ksa-request-of))
     '(("application.transport.allow-insecure" . "false")))
    (is equal '() (ks-ledger-findings recorder pointers))
    (is equal '() (ct-recorder-leaks recorder))))

(define-test a-database-that-another-writer-holds-is-503-and-changes-nothing
  ;; WATCHED: the condition handled in the route
  (ksa-call
   (lambda (application port events path)
     (declare (ignore events))
     (ksi-add-account! path +ks-subject+ "hana")
     (kss-shorten! application)
     (let* ((token (ks-token-headers +ks-subject+))
            (tag (nth-value 1 (ksa-get port +ksa-me+ token)))
            (before (ksa-stored path)))
       (flet ((patch ()
                (multiple-value-call #'ksa-code
                  (ksa-patch port +ksa-me+ token tag "{\"display_name\":\"Hana S.\"}"))))
         (bz-call-holding-write! path (lambda ()
                                        (is equal '(503 "service_unavailable") (patch))
                                        ;; a read waits for no writer
                                        (is eql 200 (ksa-get port +ksa-me+ token))))
         (kss-execute! path "CREATE TRIGGER no_row BEFORE INSERT ON audit_events BEGIN SELECT RAISE(ABORT, 'no'); END")
         (is equal '(500 "internal_error") (patch))
         (is equal before (ksa-stored path))
         (kss-execute! path "DROP TRIGGER no_row")
         (is equal '(200) (patch)))))
   '(("koseki.database.pool-size" . "1"))))

(define-test if-match-on-an-account-takes-the-strong-tag-of-that-account-alone
  ;; ADR 0003, "Validators". WATCH IT FAIL: the tag searched for in the header; the header compared
  ;; whole with the tag; the validator not required
  (ksa-call
   (lambda (application port events path)
     (declare (ignore application events))
     (ksa-administrator! path +ks-subject+ "hana")
     (ksi-add-account! path +ksi-ren+ "ren")
     (let ((token (ks-token-headers +ks-subject+ :admin? t)))
       (dolist (target (list +ksa-me+ (ksa-subject +ks-subject+)))
         (let* ((tag (nth-value 1 (ksa-get port target token)))
                (other (nth-value 1 (ksa-get port (ksa-subject +ksi-ren+) token)))
                (before (ksa-stored path)))
           (flet ((patch (if-match body)
                    (multiple-value-call #'ksa-code
                      (ksa-patch port target token if-match body))))
             (dolist (if-match (list "*" (concatenate 'string "W/" tag)
                                     (string-trim "\"" tag) other))
               (is equal '(412 "precondition_failed")
                   (patch if-match "{\"display_name\":\"Not Hana\"}")
                   "~A ~A" target if-match))
             (is equal '(428 "precondition_required")
                 (patch nil "{\"display_name\":\"Not Hana\"}") "~A" target)
             (is equal before (ksa-stored path))
             (is equal '(200) (patch (format nil "\"a\", ~A, \"b\"" tag)
                                     (format nil "{\"display_name\":\"Hana ~D\"}"
                                             (length target)))
                 "~A" target))))))))
