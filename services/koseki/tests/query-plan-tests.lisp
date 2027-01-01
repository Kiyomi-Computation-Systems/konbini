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
  ;; is checked in session-operation-tests.lisp; this is that of the audit events
  ;; WATCHED: the index on (subject, time, id), as it was at first
  (with-database (path)
    (with-connection (connection path)
      (flet ((is-planned (expected &rest arguments)
               (is equal expected
                   (plan-of path (lambda ()
                                   (apply #'list-audit-events connection :limit 9 arguments)))
                   "~S" arguments)))
        (let ((all "SCAN audit_events USING INDEX sqlite_autoindex_audit_events_1")
              (subject "SEARCH audit_events USING INDEX audit_events_by_subject (subject=?)")
              (next "SEARCH audit_events USING INDEX audit_events_by_subject (subject=? AND id<?)"))
          (is-planned (list subject) :subject +store-subject+)
          (is-planned (list next) :subject +store-subject+ :after +store-event-id+)
          (is-planned (list next) :subject +store-subject+ :after +store-event-id+ :from 1 :until 2
                                  :kind :session-issued)
          (is-planned (list all))
          (is-planned '("SEARCH audit_events USING INDEX sqlite_autoindex_audit_events_1 (id<?)")
                      :after +store-event-id+)
          ;; a filter of the kind or of one end of the time: newest first, and what does not fit is
          ;; passed over
          (is-planned (list all) :kind :session-issued)
          (is-planned (list all) :from 1)
          (is-planned (list all) :until 1)
          ;; with both ends the events between them are found, and then sorted
          (is-planned '("SEARCH audit_events USING INDEX audit_events_by_time (occurred_at_ms>? AND occurred_at_ms<?)"
                        "USE TEMP B-TREE FOR ORDER BY")
                      :from 1 :until 2))))))

(define-test a-maintenance-run-finds-old-events-and-records-by-their-time
  ;; ADR 0014, "Audit access and retention". The credentials are found by a look at every row, once a
  ;; run: "a run scans for due rows". WATCHED: the index left out
  (with-database (path)
    (with-connection (connection path)
      (flet ((steps (step)
               (plan-of path (lambda () (maintenance-batch! connection step +store-now+)))))
        (true (member "SEARCH audit_events USING COVERING INDEX audit_events_by_time (occurred_at_ms<?)"
                      (steps :audit-events) :test #'string=))
        (is equal '() (remove-if-not (lambda (step) (search "TEMP B-TREE" step))
                                     (alexandria:mappend #'steps +maintenance-steps+)))
        (is equal '() (remove "SCAN CONSTANT ROW"
                              (remove-if-not (lambda (step) (eql 0 (search "SCAN" step)))
                                             (append (steps :audit-events)
                                                     (steps :idempotency-records)))
                              :test #'string=))))))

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

(define-test the-worker-of-the-deletions-reads-open-work-by-an-index
  ;; Completed operations stay for ever, and it looks each second. The two partial indexes hold open work
  ;; only. WATCHED: the two states named in the statement of the claim too: SQLite read by the index
  ;; of the states
  (with-database (path)
    (with-connection (connection path)
      ;; a look that finds nothing: first for what has expired, then for what is due and what is leased
      ;; both ends of each by the index: what is over, and what a wrong clock put far ahead
      (is equal '("MULTI-INDEX OR"
                  "INDEX 1"
                  "SEARCH deletion_operations USING INDEX deletion_operations_expiring (lease_expires_at_ms<?)"
                  "INDEX 2"
                  "SEARCH deletion_operations USING INDEX deletion_operations_expiring (lease_expires_at_ms>?)"
                  "USE TEMP B-TREE FOR ORDER BY")
          (plan-of path (lambda () (leased-recover! connection +store-now+))))
      (is equal '("MULTI-INDEX OR"
                  "INDEX 1"
                  "SEARCH o USING INDEX deletion_operations_due (next_due_ms<?)"
                  "INDEX 2"
                  "SEARCH o USING INDEX deletion_operations_due (next_due_ms>?)"
                  "SEARCH a USING INDEX sqlite_autoindex_accounts_1 (subject=?)"
                  "USE TEMP B-TREE FOR ORDER BY"
                  "SEARCH deletion_operations USING INDEX deletion_operations_expiring (lease_expires_at_ms>?)")
          (plan-of path (lambda () (leased-claim! connection +store-now+))))
      ;; and every step of one that it finds
      (store-account! connection :state "deletion-pending")
      (deletion-add! connection)
      (let ((steps (plan-of path (lambda ()
                                   (leased-claim! connection +store-now+
                                                  :build '("archives" "reader" "weather"))
                                   (leased-acknowledge! connection +store-now+)
                                   (leased-fail! connection +store-now+)))))
        (is equal '() (remove-if-not (lambda (step)
                                       (and (search "SCAN deletion_" step)
                                            (not (search "USING INDEX" step))))
                                     steps))))))

(define-test the-operations-of-a-list-are-read-by-an-index-without-sorting-them
  ;; GET /deletion-operations, with a state and without one. WATCHED: the order by the time of making
  (with-database (path)
    (with-connection (connection path)
      (flet ((inner (&rest arguments)
               ;; the plan of the page itself, before its participants are joined
               (remove-if-not (lambda (step) (search " deletion_operations " step))
                              (plan-of path (lambda ()
                                              (apply #'list-deletion-operations connection :limit 9
                                                     arguments))))))
        (is equal '("SCAN deletion_operations USING INDEX sqlite_autoindex_deletion_operations_1") (inner))
        (is equal '("SEARCH deletion_operations USING INDEX sqlite_autoindex_deletion_operations_1 (id<?)")
            (inner :after +deletion-id+))
        (is equal '("SEARCH deletion_operations USING INDEX deletion_operations_by_state (state=?)")
            (inner :state :blocked))
        (is equal '("SEARCH deletion_operations USING INDEX deletion_operations_by_state (state=? AND id<?)")
            (inner :state :blocked :after +deletion-id+))))))
