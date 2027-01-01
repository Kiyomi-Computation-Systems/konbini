(in-package #:konbini.service.koseki.tests)

;;;; The deletions of the administration without the application (WP34, WP35):
;;;; src/http/deletion-routes.lisp. The answers over HTTP are in the application's
;;;; koseki-deletion-tests.lisp.

(defun deletion-route-answer (world factory operation-path input keyed)
  "The answer of the handler of the stages that FACTORY makes, for an administrator's session."
  (let ((stages (funcall factory (world-service world)
                         (list :url-builder
                               (lambda (path)
                                 (concatenate 'string "/api/v1/admin/accounts" path))))))
    (funcall (konbini.lib.http::operation-stages-%handler stages)
             (fixture-request-context :subject-id +store-other-subject+ :principal-kind :session
                                      :permissions '(:admin))
             (list :method :post :path operation-path :request-id +store-request-id+)
             input keyed)))

(define-test a-deleted-subject-is-answered-with-its-old-operation-and-its-key-is-kept
  ;; KAC-10; ADR 0014, "Repeated deletion"; the plan, 2.9: the record is about nobody, since there is no
  ;; account row to refer to. WATCHED: ABOUT given for a deleted subject, which the foreign
  ;; key refuses
  (with-sign-in-world (world)
    (let ((connection (world-connection world)))
      (store-account! connection :subject +store-other-subject+ :login-name "ada"
                                 :permissions '("admin"))
      (deletion-add! connection :state "completed" :participants '())
      (execute! connection "INSERT INTO tombstones (subject, operation, deleted_at_ms) VALUES (?, ?, 5)"
                +store-subject+ +deletion-id+)
      (destructuring-bind (status headers body)
          (deletion-route-answer world #'request-deletion-stages "/x" +store-subject+
                                 (keyed-request-of "one" :subject +store-other-subject+))
        (is eql 202 status)
        (is equal (concatenate 'string "/api/v1/admin/accounts/deletion-operations/" +deletion-id+)
            (getf headers :location))
        (is equal +deletion-id+ (json-object-get body "operation_id")))
      (is = 1 (query-value connection "SELECT count(*) FROM idempotency_records"))
      (is = 0 (query-value connection "SELECT count(*) FROM idempotency_record_subjects")))))

;;; One request through the validator, the gate and the handler. The helpers are prefixed
;;; DELETION-ROUTE-

(alexandria:define-constant +deletion-route-mount+ "/api/v1/admin/accounts" :test #'string=)

(defun deletion-route-ask (world factory path parameters &key (method :post) (key nil) query
                                                            (subject +store-other-subject+))
  "What the stages that FACTORY makes answer to a request of the administrator SUBJECT: (STATUS HEADERS BODY),
or the code of a refusal and its issues' codes. PARAMETERS are those of the PATH, and KEY the
Idempotency-Key or NIL."
  (let* ((stages (funcall factory (world-service world)
                          (list :url-builder (lambda (path)
                                               (concatenate 'string +deletion-route-mount+ path))
                                :cursor-key (page-key)
                                :wall-clock (constantly +store-now+))))
         (context (fixture-request-context :subject-id subject :principal-kind :session
                                           :permissions '(:admin)))
         (request (list :method method :path (concatenate 'string +deletion-route-mount+ path)
                        :path-parameters parameters :query query :query-string nil
                        :request-id +store-request-id+)))
    (flet ((shown (answer)
             (if (typep answer 'konbini.lib.http:refusal)
                 (cons (konbini.lib.http:refusal-code answer)
                       (mapcar #'konbini.lib.http:issue-code
                               (konbini.lib.http:refusal-issues answer)))
                 answer)))
      (multiple-value-bind (outcome input)
          (funcall (konbini.lib.http::operation-stages-%validate stages) context request nil)
        (if (eq :refuse outcome)
            (shown input)
            (let ((gate (konbini.lib.http::operation-stages-%idempotency-gate stages))
                  (handler (konbini.lib.http::operation-stages-%handler stages)))
              (if gate
                  (multiple-value-bind (outcome value)
                      (if key
                          (funcall gate context request input (utf-8 "") key)
                          (values :pass nil))
                    (shown (if (eq :pass outcome)
                               (funcall handler context request input value)
                               value)))
                  (shown (funcall handler context request input)))))))))

(defun deletion-route-request (world &key (target +store-subject+) key
                                       (subject +store-other-subject+))
  (deletion-route-ask world #'request-deletion-stages (format nil "/subjects/~A/deletion" target)
                      (list (cons "subject_id" target)) :key key :subject subject))

(defun deletion-route-resume (world &key (operation +deletion-id+) key)
  (deletion-route-ask world #'resume-deletion-stages
                      (format nil "/deletion-operations/~A/resumption" operation)
                      (list (cons "operation_id" operation)) :key key))

(defun deletion-route-operation-of (answer)
  "The identifier in ANSWER, a 202 whose Location names the same."
  (destructuring-bind (status headers body) answer
    (let ((id (json-object-get body "operation_id")))
      (is eql 202 status)
      (is equal (format nil "~A/deletion-operations/~A" +deletion-route-mount+ id)
          (getf headers :location))
      id)))

(defmacro with-deletion-route-world ((world connection) &body body)
  "BODY with a WORLD in which Ada, +STORE-OTHER-SUBJECT+, and Hana, +STORE-SUBJECT+, are administrators with
a password, and a CONNECTION of its own."
  `(with-sign-in-world (,world)
     (let ((,connection (world-connection ,world)))
       (world-account! ,world :permissions '("admin"))
       (world-account! ,world :subject +store-other-subject+ :login-name "ada"
                              :permissions '("admin"))
       ,@body)))

(defun deletion-route-records (connection)
  "(KEY ABOUT) of each idempotency record."
  (query-rows connection
              "SELECT r.idempotency_key, s.about_subject FROM idempotency_records r LEFT JOIN idempotency_record_subjects s ON s.subject = r.subject AND s.method = r.method AND s.path = r.path AND s.operation = r.operation AND s.idempotency_key = r.idempotency_key ORDER BY r.rowid"))

;;; Asking

(define-test a-keyed-request-makes-one-operation-and-keeps-its-first-answer
  ;; KAC-07; ADR 0003; IDM-02 needs the row about the account. WATCHED: ABOUT left out; the cookie
  ;; cleared for another's account. THE DEFECTS TO PLANT: nothing stored; the participants left out
  (with-deletion-route-world (world connection)
    (setf (slot-value (world-service world) 'konbini.service.koseki::deletion-participants)
          +deletion-build+)
    (let* ((answer (deletion-route-request world :key "one"))
           (id (deletion-route-operation-of answer)))
      (false (getf (second answer) :set-cookie))
      (is equal (list (list "one" +store-subject+)) (deletion-route-records connection))
      (is equal (list (list id +store-subject+ "administrator"))
          (query-rows connection "SELECT id, subject, requested_by FROM deletion_operations"))
      (is = 2 (length (deletion-participant-rows connection id)))
      (is equal (list (list "deletion_requested" "succeeded" +store-subject+ id
                            +store-other-subject+ +store-request-id+ +store-now+))
          (store-audit-rows connection))
      (let ((before (admission-rows connection)))
        ;; the same again, whatever the operation has become
        (is equal id (deletion-route-operation-of (deletion-route-request world :key "one")))
        (is equalp before (admission-rows connection)))
      ;; another key and no key are told of it, and the first of them leaves a record about it too
      (is equal id (deletion-route-operation-of (deletion-route-request world :key "two")))
      (is equal id (deletion-route-operation-of (deletion-route-request world)))
      (is equal (list (list "one" +store-subject+) (list "two" +store-subject+))
          (deletion-route-records connection))
      (is = 1 (length (store-audit-rows connection))))))

(define-test a-refused-request-for-a-deletion-leaves-no-record
  (with-deletion-route-world (world connection)
    (is equal '("not_found") (deletion-route-request world :target (invariant-uuid 99) :key "one"))
    (is equal '("validation_error" "invalid_identifier")
        (deletion-route-request world :target "no-identifier" :key "one"))
    (execute! connection "DELETE FROM account_permissions WHERE subject = ?" +store-other-subject+)
    (is equal '("last_admin") (deletion-route-request world :key "one"))
    (is equal '() (deletion-route-records connection))
    (is equal '() (store-audit-rows connection))
    (is equal '(("active") ("active")) (query-rows connection "SELECT state FROM accounts"))))

(define-test an-administrator-who-deletes-themself-is-signed-out-and-the-stored-answer-is-not
  ;; The plan, 2.9. WATCHED: the cookie left. THE DEFECT TO PLANT: the Set-Cookie stored
  (with-deletion-route-world (world connection)
    (let ((answer (deletion-route-request world :target +store-other-subject+ :key "one")))
      (deletion-route-operation-of answer)
      (is equal (cleared-session-cookie) (getf (second answer) :set-cookie)))
    (is equal (list (list "one" +store-other-subject+)) (deletion-route-records connection))
    (let ((again (deletion-route-request world :target +store-other-subject+ :key "one")))
      (deletion-route-operation-of again)
      (false (getf (second again) :set-cookie)))))

(define-test a-keyed-request-whose-record-cannot-be-stored-deletes-nobody
  ;; THE DEFECT TO PLANT: the record stored in a transaction of its own
  (with-deletion-route-world (world connection)
    (let ((before (admission-rows connection)))
      (dolist (table '("idempotency_records" "idempotency_record_subjects"))
        (execute! connection (format nil "CREATE TRIGGER no_write BEFORE INSERT ON ~A BEGIN SELECT RAISE(ABORT, 'no'); END"
                                     table))
        (fail (deletion-route-request world :key "one") 'konbini.lib.sqlite:database-error)
        (execute! connection "DROP TRIGGER no_write")
        (is equalp before (admission-rows connection) "~A" table)))))

(define-test a-retry-after-the-finalization-is-the-same-202
  ;; KAC-10; the docstring of REQUEST-DELETION-STAGES. The finalization is made here by the test's
  ;; own SQL: the record goes with the account
  (with-deletion-route-world (world connection)
    (let ((id (deletion-route-operation-of (deletion-route-request world :key "one"))))
      (dolist (statement '("DELETE FROM idempotency_record_subjects" "DELETE FROM idempotency_records"
                           "DELETE FROM password_credentials WHERE subject = ?"
                           "DELETE FROM accounts WHERE subject = ?"
                           "UPDATE deletion_operations SET state = 'completed', next_due_ms = NULL, completed_at_ms = 9 WHERE subject = ?"
                           "INSERT INTO tombstones (subject, operation, deleted_at_ms) SELECT subject, id, 9 FROM deletion_operations WHERE subject = ?"))
        (apply #'execute! connection statement (and (find #\? statement) (list +store-subject+))))
      (dotimes (index 2)
        (is equal id (deletion-route-operation-of (deletion-route-request world :key "one"))))
      (is equal (list (list "one" nil)) (deletion-route-records connection))
      (is = 1 (length (store-audit-rows connection))))))

(define-test two-keyed-requests-at-once-get-one-answer
  ;; both have passed the gate before either writes: the second look finds the record of the first
  (with-deletion-route-world (world connection)
    (flet ((ask () (deletion-route-operation-of (deletion-route-request world :key "one"))))
      (let ((answers (admission-at-once #'ask #'ask)))
        (is equal (first answers) (second answers))
        (is equal (list (first answers))
            (query-rows connection "SELECT id FROM deletion_operations"))
        (is = 1 (length (deletion-route-records connection)))
        (is = 1 (length (store-audit-rows connection)))))))

;;; Reading

(defun deletion-route-list (world &rest query)
  "The identifiers of a page and its next cursor, or what was refused. QUERY is (NAME . VALUE)s."
  (let ((answer (deletion-route-ask world #'list-deletion-operations-stages "/deletion-operations"
                                    '() :method :get :query query)))
    (if (eql 200 (first answer))
        (list (map 'list (lambda (item) (parse-integer (json-object-get item "id") :start 24))
                   (json-object-get (third answer) "items"))
              (json-object-get (json-object-get (third answer) "page") "next_cursor"))
        answer)))

(define-test the-operations-are-paged-and-a-cursor-is-good-for-its-own-state
  ;; WATCHED: the state left out of the scope. THE DEFECTS TO PLANT: the limit asked for without the
  ;; one more; the state not given to the store
  (with-sign-in-world (world)
    (operation-add-many! (world-connection world))
    (is equal '((5 4 3 2 1) :null) (deletion-route-list world))
    (is equal '((5 4 3 2 1) :null) (deletion-route-list world '("limit" . "5")))
    (is equal '((4 2) :null) (deletion-route-list world '("state" . "blocked")))
    (is equal '(() :null) (deletion-route-list world '("state" . "completed")))
    (destructuring-bind (shown cursor) (deletion-route-list world '("limit" . "2"))
      (is equal '(5 4) shown)
      (is equal '(3 2) (first (deletion-route-list world '("limit" . "2") (cons "cursor" cursor))))
      (is equal '("invalid_cursor")
          (deletion-route-list world '("state" . "blocked") (cons "cursor" cursor))))
    (destructuring-bind (shown cursor)
        (deletion-route-list world '("limit" . "1") '("state" . "blocked"))
      (is equal '(4) shown)
      (is equal '((2) :null)
          (deletion-route-list world '("state" . "blocked") (cons "cursor" cursor)))
      (dolist (other '((("state" . "pending")) ()))
        (is equal '("invalid_cursor")
            (apply #'deletion-route-list world (cons "cursor" cursor) other))))
    (dolist (state '("" "BLOCKED" "deletion_pending" "canary"))
      (is equal '("validation_error" "unknown_state")
          (deletion-route-list world (cons "state" state)) "~A" state))
    (is equal '("validation_error" "repeated_parameter")
        (deletion-route-list world '("state" . "blocked") '("state" . "blocked")))
    (is = 2 (length (rest (deletion-route-list world '("state" . "x") '("limit" . "0")))))))

(defun deletion-route-read (world id)
  (deletion-route-ask world #'deletion-operation-stages (format nil "/deletion-operations/~A" id)
                      (list (cons "operation_id" id)) :method :get))

(define-test an-operation-is-read-in-any-state-without-an-entity-tag
  ;; ADR 0014, "That identifier can always be read". THE DEFECT TO PLANT: an ETag
  (dolist (state '("pending" "retry" "blocked" "completed"))
    (with-sign-in-world (world)
      (deletion-add! (world-connection world) :state state)
      (destructuring-bind (status headers body) (deletion-route-read world +deletion-id+)
        (is eql 200 status)
        (is equal '() headers)
        (is equal state (json-object-get body "state"))
        (is equal +store-subject+ (json-object-get body "subject_id")))
      (is equal '("not_found") (deletion-route-read world +store-subject+))
      (is equal '("validation_error" "invalid_identifier")
          (deletion-route-read world (string-upcase +deletion-id+))))))

;;; Resuming

(define-test a-keyed-resumption-is-about-the-account-and-is-answered-alike-whatever-follows
  ;; DEL-06; ADR 0014 AC 41. THE DEFECTS TO PLANT: the record about the administrator; nothing
  ;; stored: the retry is then a conflict
  (with-deletion-route-world (world connection)
    (execute! connection "UPDATE accounts SET state = 'deletion-pending' WHERE subject = ?"
              +store-subject+)
    (deletion-add! connection :state "blocked")
    (is equal +deletion-id+ (deletion-route-operation-of (deletion-route-resume world :key "one")))
    (is equal "pending" (first (deletion-row connection)))
    (is equal (list (list "one" +store-subject+)) (deletion-route-records connection))
    (is equal (list (list "deletion_resumed" "succeeded" +store-subject+ +deletion-id+
                          +store-other-subject+ +store-request-id+ +store-now+))
        (store-audit-rows connection))
    ;; blocked again since: the retry of the first request resumes nothing
    (dolist (state '("pending" "blocked"))
      (when (string= "blocked" state)
        (execute! connection "UPDATE deletion_operations SET state = 'blocked', reason = 'x', next_due_ms = NULL"))
      (let ((before (admission-rows connection)))
        (is equal +deletion-id+
            (deletion-route-operation-of (deletion-route-resume world :key "one")) "~A" state)
        (is equalp before (admission-rows connection) "~A" state)))))

(define-test a-refused-resumption-leaves-no-record
  (with-deletion-route-world (world connection)
    (deletion-add! connection)
    (is equal '("conflict") (deletion-route-resume world :key "one"))
    (is equal '("not_found") (deletion-route-resume world :operation (invariant-uuid 99) :key "one"))
    (is equal '("validation_error" "invalid_identifier")
        (deletion-route-resume world :operation "x" :key "one"))
    (is equal '() (deletion-route-records connection))
    (is equal '() (store-audit-rows connection))))

(define-test of-two-resumptions-at-once-one-resumes
  (with-deletion-route-world (world connection)
    (execute! connection "UPDATE accounts SET state = 'deletion-pending' WHERE subject = ?"
              +store-subject+)
    (deletion-add! connection :state "blocked")
    (flet ((ask (key)
             (lambda ()
               (values (first (deletion-route-resume world :key key))))))
      (let ((answers (admission-at-once (ask "one") (ask "two"))))
        (true (member '(202) answers :test #'equal))
        (true (member '("conflict") answers :test #'equal))))
    (is = 1 (length (store-audit-rows connection)))
    (is = 1 (length (deletion-route-records connection)))))

(define-test no-answer-log-line-or-row-of-an-administrator-s-deletion-holds-a-secret-or-a-name
  ;; THE DEFECT TO PLANT: the login name in the stored answer
  (with-deletion-route-world (world connection)
    (execute! connection "UPDATE accounts SET login_name = 'canary~~~login-name', display_name = 'canary~~~display-name' WHERE subject = ?"
              +store-subject+)
    (let ((search (make-canary-search (list* (make-canary "login-name" "canary~~~login-name")
                                             (make-canary "display-name" "canary~~~display-name")
                                             (koseki-canaries))))
          (answers '()))
      (flet ((ask! (answer) (push answer answers) answer))
        (let ((id (deletion-route-operation-of (ask! (deletion-route-request world :key "one")))))
          (execute! connection "UPDATE deletion_operations SET state = 'blocked', reason = 'database_unavailable', next_due_ms = NULL")
          (ask! (deletion-route-resume world :operation id :key "two"))
          (ask! (deletion-route-read world id))
          (ask! (deletion-route-ask world #'list-deletion-operations-stages "/deletion-operations"
                                    '() :method :get))))
      (dolist (answer answers)
        (destructuring-bind (status headers body) answer
          (is equal '() (search-answer search "deletion" (list status headers (write-json body))))))
      (is equal '() (search-log search (world-recorder world)))
      (false (search "canary" (prin1-to-string (admission-rows connection :without '("accounts"))))))))
