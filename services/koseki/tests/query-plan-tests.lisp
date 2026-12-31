(in-package #:konbini.service.koseki.tests)

;;;; That a request finds its rows by an index, whatever the tables hold. The statements are those
;;;; that production sends, taken from it as it runs, and SQLite says how it would run each. The
;;;; library refuses EXPLAIN, so the question goes through the binding. Helpers are prefixed PLAN-.

(defun plan-statements (function)
  "The texts that FUNCTION gives to QUERY-ROWS, QUERY-VALUE and EXECUTE!, in order, each once."
  (let ((names '(query-rows query-value execute!))
        (statements '()))
    (dolist (name names)
      (sb-int:encapsulate name 'plan-statement
                          (lambda (next connection statement &rest parameters)
                            (pushnew statement statements :test #'string=)
                            (apply next connection statement parameters))))
    (unwind-protect (funcall function)
      (dolist (name names) (sb-int:unencapsulate name 'plan-statement)))
    (nreverse statements)))

(defun plan-steps (path statement)
  "How SQLite would run STATEMENT on the database at PATH: the text of each step of its plan."
  (sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :inexact)
    (sqlite:with-open-database (database path)
      (mapcar #'fourth
              (sqlite:execute-to-list database
                                      (concatenate 'string "EXPLAIN QUERY PLAN " statement))))))

(defun plan-of (path function)
  "The steps of every statement of FUNCTION, in order."
  (alexandria:mappend (lambda (statement) (plan-steps path statement))
                      (plan-statements function)))

(define-test a-request-looks-up-its-rows-by-an-index
  ;; WATCHED: the login name compared after lower(); the session looked for by its subject's rows
  (with-database (path)
    (with-connection (connection path)
      (let ((keys (store-keys))
            (credential (store-credential))
            (session '("SEARCH s USING INDEX sqlite_autoindex_sessions_1 (id=?)"
                       "SEARCH a USING INDEX sqlite_autoindex_accounts_1 (subject=?)"
                       "SEARCH p USING COVERING INDEX sqlite_autoindex_account_permissions_1 (subject=?) LEFT-JOIN"))
            (touched '("SEARCH sessions USING INDEX sqlite_autoindex_sessions_1 (id=?)")))
        (store-account! connection :permissions '("admin") :phc (history-phc 1))
        (flet ((authenticate! (now)
                 (lambda ()
                   (authenticate-session! connection credential :keys keys :now now
                                                                :absolute-ms 90000000
                                                                :idle-ms 90000000
                                                                :csrf-passes? t))))
          ;; the permissions of a subject; the two inserts have no plan
          (is equal '("SEARCH account_permissions USING COVERING INDEX sqlite_autoindex_account_permissions_1 (subject=?)")
              (plan-of path (lambda ()
                              (with-write-transaction (connection)
                                (issue-session! connection credential
                                                :keys keys :subject +store-subject+
                                                :event-id +store-event-id+ :now 0)))))
          ;; a session by its identifier: read, touched, revoked
          (is equal session (plan-of path (authenticate! 1)))
          (is equal (append session touched) (plan-of path (authenticate! 60001)))
          (is equal (append session touched) (plan-of path (authenticate! 99999999))))
        ;; an account by its login name, and what a sign-in asks of it afterwards
        (is equal '("SEARCH accounts USING INDEX sqlite_autoindex_accounts_2 (login_name=?)"
                    "SEARCH password_credentials USING INDEX sqlite_autoindex_password_credentials_1 (subject=?) LEFT-JOIN")
            (plan-of path (lambda () (find-sign-in-candidate connection "hana"))))
        (let ((candidate (find-sign-in-candidate connection "hana")))
          (true (every (lambda (step) (eql 0 (search "SEARCH " step)))
                       (plan-of path (lambda ()
                                       (with-write-transaction (connection)
                                         (replace-password-hash! connection candidate
                                                                 (history-phc 2)
                                                                 :event-id +store-request-id+
                                                                 :now 0)))))))
        (is equal '("SEARCH accounts USING COVERING INDEX sqlite_autoindex_accounts_2 (login_name=?)")
            (plan-of path (lambda () (account-store-provision! connection))))))))

(define-test a-list-of-one-subject-is-read-newest-first-without-sorting
  ;; the owner, 2026-12-31: every list is newest first by its identifier alone. The list of sessions
  ;; is checked in session-operation-tests.lisp; that of the audit events comes with WP32, and its
  ;; statement then takes the place of these two
  ;; WATCHED: the index on (subject, time, id), as it was at first
  (with-database (path)
    (is equal '("SEARCH audit_events USING INDEX audit_events_by_subject (subject=? AND id<?)")
        (plan-steps path "SELECT * FROM audit_events WHERE subject = ? AND id < ? ORDER BY id DESC LIMIT ?"))
    (is equal '("SEARCH audit_events USING INDEX audit_events_by_subject (subject=?)")
        (plan-steps path "SELECT * FROM audit_events WHERE subject = ? ORDER BY id DESC LIMIT ?"))))

(define-test the-retention-purge-finds-old-events-by-their-time
  ;; ADR 0014, "Audit access and retention": the one reader of AUDIT_EVENTS_BY_TIME, which WP32
  ;; builds. WATCHED: the index left out
  (with-database (path)
    (is equal '("SEARCH audit_events USING COVERING INDEX audit_events_by_time (occurred_at_ms<?)")
        (plan-steps path "SELECT id FROM audit_events WHERE occurred_at_ms < ? ORDER BY occurred_at_ms, id LIMIT ?"))))

(define-test a-setup-token-and-a-change-of-the-state-find-their-rows-by-an-index
  ;; one step looks at every row of a table: the count of the other administrators, which a
  ;; disablement asks for, reads the permissions, a row for each administrator. WATCHED: the
  ;; setup tokens of a subject looked for by their time of issue
  (with-database (path)
    (with-connection (connection path)
      (let ((keys (store-keys)))
        (store-account! connection :phc (history-phc 1))
        (dolist (function (list (lambda () (setup-issue! connection keys))
                                (lambda ()
                                  (setup-redeem! connection
                                                 (setup-candidate-of connection keys :number 2)
                                                 :event-id (invariant-uuid 7)))
                                (lambda ()
                                  (state-put! connection :disabled :event-id (invariant-uuid 8)))))
          (let ((steps (plan-of path function)))
            (true (< 2 (length steps)))
            (is equal '()
                (remove-if (lambda (step)
                             (or (string= "SCAN account_permissions" step)
                                 (alexandria:starts-with-subseq "SEARCH " step)))
                           steps))))))))
