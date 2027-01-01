(in-package #:konbini.service.koseki.tests)

;;;; The transaction of a keyed operation (ADR 0003; decision 26). The helpers are prefixed KEYED-;
;;;; the effect of the operation in these tests is an account.

(defun keyed-request-of (key &key (subject +store-subject+) (body "{}"))
  (make-keyed-request (make-record-name :subject subject :method "POST" :path "/x"
                                        :operation "x.make" :key key)
                      :body (utf-8 body) :query nil))

(defmacro with-keyed-world ((world) &body body)
  "WITH-SIGN-IN-WORLD with an account of hana, the caller of KEYED-REQUEST-OF."
  `(with-sign-in-world (,world)
     (store-account! (world-connection ,world))
     ,@body))

(defun keyed-response ()
  (make-stored-response 201 '() :media-type "application/json" :body (utf-8 "{\"a\":1}")))

(defun keyed-run (world keyed &key (now +store-now+) (login-name "ren")
                                (subject +store-other-subject+) (answer :made)
                                (stored (keyed-response)) (about subject) effect)
  "One keyed operation: it makes the account SUBJECT when ANSWER is :MADE, then calls EFFECT, if
any."
  (multiple-value-list
   (call-with-keyed-transaction
    (world-service world) keyed now
    (lambda (connection)
      (when (eq :made answer)
        (store-account! connection :subject subject :login-name login-name))
      (when effect (funcall effect connection))
      (values answer stored about)))))

(defun keyed-left (world)
  "The accounts but the caller's, the keys of the records, and the rows about them."
  (let ((connection (world-connection world)))
    (list (alexandria:mappend #'identity
                              (query-rows connection "SELECT login_name FROM accounts WHERE login_name <> 'hana' ORDER BY 1"))
          (query-rows connection "SELECT idempotency_key, stored_at_ms FROM idempotency_records ORDER BY 1")
          (query-rows connection "SELECT about_subject, subject, method, path, operation, idempotency_key, stored_at_ms FROM idempotency_record_subjects ORDER BY idempotency_key"))))

(define-test a-keyed-operation-runs-once-and-its-record-names-the-account-it-is-about
  ;; WATCHED: the row about it left out; its SUBJECT and ABOUT_SUBJECT exchanged; the second look
  ;; left out, which makes the second account
  (with-keyed-world (world)
    (let ((left (list '("ren") (list (list "one" +store-now+))
                      (list (list +store-other-subject+ +store-subject+ "POST" "/x" "x.make" "one"
                                  +store-now+)))))
      (is equal '(:made nil) (keyed-run world (keyed-request-of "one")))
      (is equal left (keyed-left world))
      ;; the same request again, and another with its key: nothing runs
      (destructuring-bind (found stored)
          (keyed-run world (keyed-request-of "one") :login-name "yui" :subject +store-event-id+)
        (is eq :replay found)
        (is eql 201 (stored-response-status stored))
        (is equalp (utf-8 "{\"a\":1}") (stored-response-body stored)))
      (is equal '(:idempotency-key-reused nil)
          (keyed-run world (keyed-request-of "one" :body "[]") :login-name "yui"
                                                               :subject +store-event-id+))
      (is equal left (keyed-left world))
      ;; the look of the gate says the same
      (flet ((look (keyed)
               (values (look-up-keyed-request (world-service world) keyed +store-now+))))
        (is eq :replay (look (keyed-request-of "one")))
        (is eq :idempotency-key-reused (look (keyed-request-of "one" :body "[]")))
        (is eq :first-use (look (keyed-request-of "two")))))))

(define-test a-refusal-and-a-request-without-a-key-leave-no-record
  ;; WATCHED: a record stored for a refusal; the row about the account stored without its record
  (with-keyed-world (world)
    (is equal '(:refused nil)
        (keyed-run world (keyed-request-of "one") :answer :refused :stored nil))
    (is equal '(() () ()) (keyed-left world))
    (is equal '(:made nil) (keyed-run world nil))
    (is equal '(("ren") () ()) (keyed-left world))
    ;; a record about nobody but its caller
    (is equal '(:made nil) (keyed-run world (keyed-request-of "one") :login-name "yui" :about nil
                                                                     :subject +store-event-id+))
    (is equal (list '("ren" "yui") (list (list "one" +store-now+)) '()) (keyed-left world))))

(define-test the-effect-the-record-and-the-row-about-it-commit-together-or-not-at-all
  ;; WATCHED: the condition of the record, and that of the row about it, handled there
  (with-keyed-world (world)
    (let ((connection (world-connection world)))
      (flet ((refused! (table)
               (execute! connection
                         (format nil "CREATE TRIGGER no_row BEFORE INSERT ON ~A BEGIN SELECT RAISE(ABORT, 'no'); END"
                                 table))
               (fail (keyed-run world (keyed-request-of "one")) 'konbini.lib.sqlite:database-error)
               (is equal '(() () ()) (keyed-left world) "~A" table)
               (execute! connection "DROP TRIGGER no_row")))
        (refused! "idempotency_records")
        (refused! "idempotency_record_subjects"))
      (fail (keyed-run world (keyed-request-of "one")
                       :effect (lambda (connection) (execute! connection "INSERT INTO nowhere VALUES (1)")))
          'konbini.lib.sqlite:database-error)
      (is equal '(() () ()) (keyed-left world)))))

(define-test a-key-used-again-after-its-record-expired-is-about-the-new-account
  ;; WATCHED: INSERT without OR REPLACE
  (with-keyed-world (world)
    (let ((later (+ +store-now+ 86400000)))
      (keyed-run world (keyed-request-of "one"))
      (is equal '(:made nil) (keyed-run world (keyed-request-of "one") :now later :login-name "yui"
                                                                       :subject +store-event-id+))
      (is equal (list '("ren" "yui") (list (list "one" later))
                      (list (list +store-event-id+ +store-subject+ "POST" "/x" "x.make" "one"
                                  later)))
          (keyed-left world)))))

(define-test of-two-first-uses-of-one-key-at-once-the-second-is-a-replay
  (with-keyed-world (world)
    (is eq :replay
        (first (sessions-interposed
                (lambda () (is equal '(:made nil) (keyed-run world (keyed-request-of "one"))))
                (lambda () (keyed-run world (keyed-request-of "one") :login-name "yui"
                                                                     :subject +store-event-id+)))))
    (is equal '("ren") (first (keyed-left world)))))

(define-test a-caller-whose-account-is-gone-leaves-no-record
  ;; The plan, 2.8; ADR 0012, "Finalization": the finalization removed the records of the subject, and a
  ;; request that was on its way since before then stores no new one. The effect stands, and an account in
  ;; any other state keeps its record. WATCHED: the look for the account left out
  (with-keyed-world (world)
    (execute! (world-connection world) "UPDATE accounts SET state = 'deletion-pending'")
    (is equal '(:made nil) (keyed-run world (keyed-request-of "one")))
    (is = 1 (length (second (keyed-left world))))
    (is equal '(:made nil)
        (keyed-run world (keyed-request-of "two" :subject (invariant-uuid 9))
                   :login-name "yui" :subject +store-event-id+))
    (destructuring-bind (names records abouts) (keyed-left world)
      (is equal '("ren" "yui") names)
      (is equal (list (list "one" +store-now+)) records)
      (is = 1 (length abouts)))))

(define-test a-keyed-transaction-shows-no-argument-in-the-wrong-place
  (with-sign-in-world (world)
    (let ((service (world-service world)))
      (credential-refusal-is-silent
       "a request" (lambda () (call-with-keyed-transaction service "canary" 1 #'identity)))
      (credential-refusal-is-silent
       "a time" (lambda () (call-with-keyed-transaction service nil "canary" #'identity)))
      (credential-refusal-is-silent
       "a function" (lambda () (call-with-keyed-transaction service nil 1 "canary"))))))
