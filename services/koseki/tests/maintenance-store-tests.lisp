(in-package #:konbini.service.koseki.tests)

;;;; The batches of a maintenance run against a database. The helpers are prefixed MAINTENANCE-.

(defconstant +maintenance-day-ms+ 86400000)

(defun maintenance-batch! (connection step now &key (limit 500))
  "RUN-MAINTENANCE-BATCH! of STEP at NOW in a transaction of its own, with a retention of 30 days."
  (with-write-transaction (connection)
    (run-maintenance-batch! connection step :now now :retention-days 30
                                            :absolute-ms +sessions-absolute-ms+
                                            :idle-ms +sessions-idle-ms+ :limit limit)))

(define-test a-session-that-expired-unseen-is-revoked-and-goes-one-period-after-that
  ;; SES-10, then SES-07. WATCHED: the floor counted from the time of issue
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection)
      (store-session! connection (store-keys) (store-credential))
      (let* ((seen (+ +store-now+ (* 400 +maintenance-day-ms+)))
             (cut (+ seen (* 30 +maintenance-day-ms+))))
        (is = 1 (maintenance-batch! connection :expired-sessions seen))
        (is equal (list +store-now+ +store-now+ seen) (store-session-times connection))
        ;; exactly the period stays
        (is = 0 (maintenance-batch! connection :sessions cut))
        (is = 1 (maintenance-batch! connection :sessions (1+ cut)))
        (is eq nil (store-session-times connection))))))

(define-test the-grant-of-a-token-goes-with-it
  ;; TOK-07. WATCHED: the tokens deleted first, which the foreign key refuses
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection)
      (store-api-token! connection (store-keys) (store-token-credential :api-token)
                        :permissions '("admin") :revoked-at +store-now+)
      (is = 1 (maintenance-batch! connection :api-tokens
                                  (+ +store-now+ (* 31 +maintenance-day-ms+))))
      (is equal '((0 0))
          (query-rows connection "SELECT (SELECT count(*) FROM api_tokens), (SELECT count(*) FROM api_token_permissions)")))))

(define-test the-two-tables-of-idempotency-records-are-emptied-in-one-batch
  ;; IDM-01; decision 26. At every commit a row about a subject names a record.
  ;; WATCHED: the rows about a subject left. That both go in one transaction is for
  ;; A-BATCH-THAT-FAILS-MIDWAY-CHANGES-NOTHING
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection)
      (execute! connection
                "INSERT INTO idempotency_records VALUES (?, 'POST', '/a', 'op', 'k', zeroblob(32), ?, 201, '[]', NULL, NULL)"
                +store-subject+ +store-now+)
      (execute! connection
                "INSERT INTO idempotency_record_subjects VALUES (?, ?, 'POST', '/a', 'op', 'k', ?)"
                +store-subject+ +store-subject+ +store-now+)
      (is = 1 (maintenance-batch! connection :idempotency-records
                                  (+ +store-now+ +idempotency-window-ms+)))
      (is equal '((0 0))
          (query-rows connection "SELECT (SELECT count(*) FROM idempotency_records), (SELECT count(*) FROM idempotency_record_subjects)")))))

;;; The guards, to the millisecond

(defun maintenance-ago (now days &optional (more 0))
  "The time DAYS and MORE milliseconds before NOW."
  (- now (* days +maintenance-day-ms+) more))

(defun maintenance-event! (connection number occurred-at)
  "The event NUMBER of the time OCCURRED-AT, by the test's own SQL."
  (execute! connection
            "INSERT INTO audit_events VALUES (?, 'account_changed', 'succeeded', ?, NULL, ?, NULL, ?)"
            (invariant-uuid number) +store-subject+ +store-subject+ occurred-at))

(defun maintenance-ids (connection table)
  "The numbers of the identifiers in TABLE, as INVARIANT-UUID made them, in order."
  (mapcar (lambda (row) (parse-integer (first row) :start 24))
          (query-rows connection (format nil "SELECT id FROM ~A ORDER BY id" table))))

(define-test an-event-goes-once-it-is-older-than-the-period-the-oldest-first
  ;; AUD-02; ADR 0014 AC 53. WATCHED: <= in the place of <; the newest first
  (with-database (path)
    (with-connection (connection path)
      (let ((now +store-now+))
        (maintenance-event! connection 1 (maintenance-ago now 30 1))
        (maintenance-event! connection 2 (maintenance-ago now 30))
        (maintenance-event! connection 3 (maintenance-ago now 30 5))
        (maintenance-event! connection 4 (maintenance-ago now 30 3))
        (maintenance-event! connection 5 now)
        (is = 2 (maintenance-batch! connection :audit-events now :limit 2))
        (is equal '(1 2 5) (maintenance-ids connection "audit_events"))
        (is = 1 (maintenance-batch! connection :audit-events now :limit 2))
        (is = 0 (maintenance-batch! connection :audit-events now :limit 2))
        (is equal '(2 5) (maintenance-ids connection "audit_events"))))))

(define-test an-expired-session-is-revoked-at-either-end-of-its-lifetimes
  ;; SES-10, and the comparisons of SESSION-EFFECTIVE?. WATCHED: one lifetime not asked;
  ;; < in the place of <=; a revoked session revoked again
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection)
      (let ((now +store-now+)
            (keys (store-keys)))
        (flet ((session! (number issued-at last-used-at &optional revoked-at)
                 (store-session! connection keys (store-credential (invariant-uuid number))
                                 :issued-at issued-at :last-used-at last-used-at
                                 :revoked-at revoked-at))
               (revoked-at (number)
                 (third (store-session-times connection (invariant-uuid number)))))
          (session! 1 (- now +sessions-absolute-ms+) now)
          (session! 2 (- now +sessions-absolute-ms+ -1) now)
          (session! 3 (- now +sessions-idle-ms+) (- now +sessions-idle-ms+))
          (session! 4 (- now +sessions-idle-ms+) (- now +sessions-idle-ms+ -1))
          (session! 5 1 1 7)
          ;; a clock set back: issued later than now
          (session! 6 (+ now 9) (+ now 9))
          (is = 1 (maintenance-batch! connection :expired-sessions now :limit 1))
          (is = 1 (maintenance-batch! connection :expired-sessions now))
          (is = 0 (maintenance-batch! connection :expired-sessions now))
          (is equal (list now nil now nil 7 nil) (mapcar #'revoked-at '(1 2 3 4 5 6)))
          ;; what the statement judged is what the rule says
          (dolist (row (query-rows connection
                                   "SELECT issued_at_ms, last_used_at_ms, revoked_at_ms FROM sessions WHERE id <> ?"
                                   (invariant-uuid 5)))
            (is eq (null (third row))
                (session-effective? (first row) (second row) now +sessions-absolute-ms+
                                    +sessions-idle-ms+))))))))

(define-test an-expired-token-is-revoked-and-one-without-an-expiry-never
  ;; TOK-10. WATCHED: < in the place of <=
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection)
      (let ((now +store-now+)
            (keys (store-keys)))
        (flet ((token! (number expires-at &optional revoked-at)
                 (store-api-token! connection keys
                                   (store-token-credential :api-token (invariant-uuid number))
                                   :issued-at 1 :expires-at expires-at :revoked-at revoked-at))
               (revoked-at (number)
                 (fourth (store-api-token-times connection (invariant-uuid number)))))
          (token! 1 now)
          (token! 2 (1+ now))
          (token! 3 nil)
          (token! 4 5 7)
          (token! 5 2)
          (is = 1 (maintenance-batch! connection :expired-api-tokens now :limit 1))
          (is = 1 (maintenance-batch! connection :expired-api-tokens now))
          (is = 0 (maintenance-batch! connection :expired-api-tokens now))
          (is equal (list now nil nil 7 now) (mapcar #'revoked-at '(1 2 3 4 5))))))))

(define-test a-setup-token-goes-one-period-after-the-earliest-of-its-ends
  ;; PST-05. WATCHED: the consumption or the revocation not
  ;; asked; <= in the place of <
  (with-database (path)
    (with-connection (connection path)
      (let* ((now +store-now+)
             (keys (store-keys))
             (floor (maintenance-ago now 30))
             (old (1- floor)))
        (flet ((token! (number expires-at &rest ends)
                 ;; an account each: one holds one active token at most, an expired one included
                 (let ((subject (invariant-uuid (+ 100 number))))
                   (store-account! connection :subject subject :login-name subject)
                   (apply #'store-setup-token! connection keys
                          (store-token-credential :setup-token (invariant-uuid number))
                          :subject subject :issued-at 1 :expires-at expires-at ends))))
          (token! 1 old)
          (token! 2 floor)
          (token! 3 now :consumed-at old)
          (token! 4 now :consumed-at floor)
          (token! 5 now :revoked-at old)
          (token! 6 now :revoked-at floor)
          ;; expired long ago and revoked now: ineffective since the expiry
          (token! 7 old :revoked-at now)
          ;; good
          (token! 8 (1+ now))
          (is = 3 (maintenance-batch! connection :setup-tokens now :limit 3))
          (is = 1 (maintenance-batch! connection :setup-tokens now :limit 3))
          (is equal '(2 4 6 8) (maintenance-ids connection "password_setup_tokens")))))))

(define-test the-row-of-a-session-waits-for-its-revocation-whatever-its-age
  ;; SES-07: the floor counts from the revocation. WATCHED: an expired session that no
  ;; run has revoked removed too
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection)
      (let ((now +store-now+))
        (flet ((session! (number revoked-at)
                 (store-session! connection (store-keys) (store-credential (invariant-uuid number))
                                 :issued-at 1 :revoked-at revoked-at)))
          (session! 1 (maintenance-ago now 30 1))
          (session! 2 (maintenance-ago now 30))
          (session! 3 nil)
          (session! 4 (maintenance-ago now 30 2))
          (is = 1 (maintenance-batch! connection :sessions now :limit 1))
          (is = 1 (maintenance-batch! connection :sessions now :limit 1))
          (is = 0 (maintenance-batch! connection :sessions now :limit 1))
          (is equal '(2 3) (maintenance-ids connection "sessions")))))))

(define-test a-token-goes-one-period-after-the-earliest-of-its-ends-with-its-own-grant-alone
  ;; TOK-07, in batches. WATCHED: the expiry not asked; the grants of every token removed
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection)
      (let* ((now +store-now+)
             (old (maintenance-ago now 30 1)))
        (flet ((token! (number &rest ends)
                 (apply #'store-api-token! connection (store-keys)
                        (store-token-credential :api-token (invariant-uuid number))
                        :issued-at 1 :permissions '("admin") ends)))
          ;; inserted so that the order of the rows is not that of the identifiers
          (token! 5 :expires-at old :revoked-at now)
          (token! 3 :revoked-at old :expires-at (1+ now))
          (token! 1 :revoked-at old)
          (token! 2 :revoked-at (1+ old))
          (token! 4 :expires-at (1+ old))
          (token! 6)
          (token! 7 :expires-at (1+ now))
          (flet ((granted ()
                   (mapcar (lambda (row) (parse-integer (first row) :start 24))
                           (query-rows connection
                                       "SELECT token FROM api_token_permissions ORDER BY token"))))
            (is = 2 (maintenance-batch! connection :api-tokens now :limit 2))
            (is equal '(2 4 5 6 7) (maintenance-ids connection "api_tokens"))
            (is equal '(2 4 5 6 7) (granted))
            (is = 1 (maintenance-batch! connection :api-tokens now :limit 2))
            (is equal '(2 4 6 7) (maintenance-ids connection "api_tokens"))
            (is equal '(2 4 6 7) (granted))))))))

;;; The idempotency records

(defun maintenance-record! (connection key stored-at &key about)
  "The keyed record KEY of STORED-AT and, with ABOUT, the row that says which account it is about."
  (execute! connection
            "INSERT INTO idempotency_records VALUES (?, 'POST', '/a', 'op', ?, zeroblob(32), ?, 201, '[]', NULL, NULL)"
            +store-subject+ key stored-at)
  (when about
    (execute! connection
              "INSERT INTO idempotency_record_subjects VALUES (?, ?, 'POST', '/a', 'op', ?, ?)"
              about +store-subject+ key stored-at)))

(defun maintenance-keys (connection)
  "The keys in the library's table and those in Koseki's own."
  (mapcar (lambda (table)
            (mapcar #'first
                    (query-rows connection
                                (format nil "SELECT idempotency_key FROM ~A ORDER BY 1" table))))
          '("idempotency_records" "idempotency_record_subjects")))

(define-test a-record-and-the-row-about-it-go-together-at-24-hours-and-in-every-batch
  ;; IDM-01; ADR 0014, "24 hours old or older". WATCHED: another cut-off for the second table; its
  ;; rows chosen by their age alone
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection)
      (store-account! connection :subject +store-other-subject+ :login-name "ren")
      (let* ((now +store-now+)
             (old (- now +idempotency-window-ms+)))
        ;; all of one time, so that no order but the statement's own says which go
        (dolist (key '("e" "a" "d" "b" "c"))
          (maintenance-record! connection key old
                               :about (and (string/= key "d") +store-other-subject+)))
        (maintenance-record! connection "young" (1+ old) :about +store-other-subject+)
        (dolist (left '(4 2 1))
          (is = (if (= left 1) 1 2)
              (maintenance-batch! connection :idempotency-records now :limit 2))
          (destructuring-bind (records subjects) (maintenance-keys connection)
            (is = left (length records))
            ;; each record that is left has its row, and each row its record
            (is equal (remove "d" records :test #'string=) subjects))
          (is equal '() (remove :warning (invariant-findings connection) :key #'finding-severity)))
        (is equal '(("young") ("young")) (maintenance-keys connection))
        (is = 0 (maintenance-batch! connection :idempotency-records now))))))

(define-test the-row-about-a-newer-record-of-the-same-name-stays
  ;; a key used again after its window. WATCHED: rows chosen by the names of the records
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection)
      (maintenance-record! connection "k" +store-now+ :about +store-subject+)
      (is = 0 (maintenance-batch! connection :idempotency-records
                                  (+ +store-now+ +idempotency-window-ms+ -1)))
      (is equal '(("k") ("k")) (maintenance-keys connection))
      ;; a row of an older record of that name, which nothing leaves behind today
      (execute! connection "UPDATE idempotency_records SET stored_at_ms = stored_at_ms + 5")
      (is = 0 (maintenance-batch! connection :idempotency-records
                                  (+ +store-now+ +idempotency-window-ms+)))
      (is equal '(("k") ()) (maintenance-keys connection)))))

;;; A whole run

(defun maintenance-run! (connection now &key (limit 500))
  "Every step at NOW until it finds nothing: the counts, in the order of the steps. :ENDLESS for a
step that still finds something in its hundredth batch."
  (mapcar (lambda (step)
            (nlet again ((total 0) (batches 1))
              (let ((count (maintenance-batch! connection step now :limit limit)))
                (cond ((zerop count) total)
                      ((= 100 batches) :endless)
                      (t (again (+ total count) (1+ batches)))))))
          +maintenance-steps+))

(defun maintenance-tables (connection)
  "(TABLE . ROWS) of every table."
  (mapcar (lambda (row)
            (cons (first row)
                  (query-rows connection (format nil "SELECT * FROM ~A ORDER BY 1, 2" (first row)))))
          (query-rows connection
                      "SELECT name FROM sqlite_schema WHERE type = 'table' ORDER BY name")))

(defun maintenance-world! (connection now)
  "An account with something of each kind: what is good at NOW and what is due then."
  (let ((keys (store-keys))
        (old (maintenance-ago now 31)))
    (store-account! connection :permissions '("admin") :phc (history-phc 1))
    (store-account! connection :subject +store-other-subject+ :login-name "ren" :state "disabled")
    (execute! connection "INSERT INTO verifier_key_generations VALUES ('session', 's1', zeroblob(32), 1)")
    ;; good, and as old as may be
    (store-session! connection keys (store-credential (invariant-uuid 1))
                    :issued-at (- now +sessions-absolute-ms+ -1) :last-used-at now)
    (store-api-token! connection keys (store-token-credential :api-token (invariant-uuid 2))
                      :issued-at 1 :permissions '("admin"))
    (store-setup-token! connection keys (store-token-credential :setup-token (invariant-uuid 3))
                        :issued-at 1 :expires-at (1+ now))
    (maintenance-event! connection 4 (maintenance-ago now 30))
    (maintenance-record! connection "young" (- now 5) :about +store-other-subject+)
    ;; due
    ;; at the end of the lifetime that the tests configure, and well inside the default one
    (store-session! connection keys (store-credential (invariant-uuid 11))
                    :issued-at (- now +sessions-absolute-ms+) :last-used-at now)
    (store-session! connection keys (store-credential (invariant-uuid 12))
                    :issued-at 1 :revoked-at old)
    (store-api-token! connection keys (store-token-credential :api-token (invariant-uuid 13))
                      :issued-at 1 :expires-at (1- now))
    (store-api-token! connection keys (store-token-credential :api-token (invariant-uuid 14))
                      :issued-at 1 :expires-at 2 :permissions '("admin"))
    (store-setup-token! connection keys (store-token-credential :setup-token (invariant-uuid 15))
                        ;; the issue of the good one revoked it, long after it had expired
                        :issued-at 1 :expires-at 2 :revoked-at (1- now))
    (maintenance-event! connection 16 old)
    (maintenance-record! connection "old" old :about +store-other-subject+)))

(define-test a-run-removes-what-is-due-and-nothing-else-and-repeated-it-changes-nothing
  ;; ADR 0014 AC 54, "removes nothing else, and removes nothing more when repeated"; no event for any
  ;; step (SES-10 and TOK-10, "No audit event is appended"). WATCHED: an event appended; a good
  ;; session, an account or a key generation touched
  (with-database (path)
    (with-connection (connection path)
      (let ((now +store-now+))
        (maintenance-world! connection now)
        (let ((before (maintenance-tables connection)))
          ;; 14 expired long ago: revoked and removed in one run
          (is equal '(1 1 2 1 1 1 1) (maintenance-run! connection now))
          (let ((after (maintenance-tables connection)))
            (flet ((rows (tables table) (cdr (assoc table tables :test #'string=))))
              (dolist (entry before)
                (unless (member (first entry)
                                '("sessions" "api_tokens" "api_token_permissions" "audit_events"
                                  "password_setup_tokens" "idempotency_records"
                                  "idempotency_record_subjects")
                                :test #'string=)
                  (is equalp (rest entry) (rows after (first entry)) "~A" (first entry))))
              (is equal '(1 11) (maintenance-ids connection "sessions"))
              (is equal '(2 13) (maintenance-ids connection "api_tokens"))
              (is equal '(3) (maintenance-ids connection "password_setup_tokens"))
              (is equal '(4) (maintenance-ids connection "audit_events"))
              (is equal '(("young") ("young")) (maintenance-keys connection))
              ;; what stays and was good is as it was
              (dolist (table '("sessions" "api_tokens" "password_setup_tokens"))
                (is equalp (first (rows before table)) (first (rows after table)) "~A" table)))
            (let ((contents (file-contents path)))
              (is equal '(0 0 0 0 0 0 0) (maintenance-run! connection now))
              (is equalp after (maintenance-tables connection))
              ;; a run that finds nothing writes nothing, not even to the log
              (is equalp contents (file-contents path)))))))))

(define-test a-batch-that-fails-midway-changes-nothing
  ;; the two steps of two statements. WATCHED: each statement in a transaction of its own
  (dolist (step '(:api-tokens :idempotency-records))
    (with-database (path)
      (with-connection (connection path)
        (maintenance-world! connection +store-now+)
        (let ((before (maintenance-tables connection))
              (deletes 0))
          (sb-int:encapsulate 'execute! 'maintenance-failing
                              (lambda (next connection statement &rest parameters)
                                (when (and (eql 0 (search "DELETE" statement))
                                           (= 2 (incf deletes)))
                                  (error 'database-statement-failed))
                                (apply next connection statement parameters)))
          (unwind-protect
               (fail (maintenance-batch! connection step +store-now+) 'database-statement-failed)
            (sb-int:unencapsulate 'execute! 'maintenance-failing))
          (is = 2 deletes)
          (is equalp before (maintenance-tables connection) "~A" step)
          (is = 1 (maintenance-batch! connection step +store-now+)))))))

(define-test a-batch-is-refused-outside-a-write-transaction-and-for-another-step
  ;; WATCHED: the transaction not asked for
  (with-database (path)
    (with-connection (connection path)
      (maintenance-world! connection +store-now+)
      (let ((before (maintenance-tables connection)))
        (flet ((batch! (step &key (now +store-now+) (days 30) (limit 5))
                 (run-maintenance-batch! connection step :now now :retention-days days
                                                         :absolute-ms +sessions-absolute-ms+
                                                         :idle-ms +sessions-idle-ms+
                                                         :limit limit)))
          (dolist (step +maintenance-steps+)
            (fail (batch! step) 'type-error))
          (with-write-transaction (connection)
            (fail (batch! :accounts) 'type-error)
            (fail (batch! :sessions :now nil) 'type-error)
            (fail (batch! :sessions :days 0) 'type-error)
            (fail (batch! :sessions :limit 0) 'type-error)))
        (is equalp before (maintenance-tables connection))))))

;;; Beside an authentication

(defun maintenance-authenticate! (connection now absolute-ms)
  "What AUTHENTICATE-SESSION! says of the session of STORE-CREDENTIAL."
  (values (authenticate-session! connection (store-credential)
                                 :keys (store-keys) :now now :absolute-ms absolute-ms
                                 :idle-ms absolute-ms :csrf-passes? t)))

(define-test a-session-that-a-run-saw-expired-is-refused-after-the-lifetime-is-raised
  ;; ADR 0014 AC 39; ADR 0012 AC 3. The reverse too: one that nobody saw is good again.
  ;; WATCHED: the run does not revoke
  (dolist (seen? '(t nil))
    (with-database (path)
      (with-connection (connection path)
        (store-account! connection)
        (store-session! connection (store-keys) (store-credential))
        (let ((now (+ +store-now+ +sessions-absolute-ms+)))
          (when seen?
            (is = 1 (maintenance-batch! connection :expired-sessions now)))
          (is eq (if seen? :refuse :pass)
              (maintenance-authenticate! connection now (* 2 +sessions-absolute-ms+))))))))

(define-test a-run-and-an-authentication-that-see-one-expired-session-revoke-it-once
  ;; the state model, "SES-10 at authentication versus SES-10 in a maintenance run". The run commits
  ;; between the look of the authentication and its write; then the other way round.
  ;; WATCHED: the row revoked again, at the later time
  (with-database (path)
    (with-connection (connection path)
      (with-connection (other path)
        (store-account! connection)
        (store-session! connection (store-keys) (store-credential))
        (let ((now (+ +store-now+ +sessions-absolute-ms+))
              (counts '()))
          (sb-int:encapsulate 'konbini.service.koseki::%revoke-expired-session! 'maintenance-between
                              (lambda (next &rest arguments)
                                (push (maintenance-batch! other :expired-sessions now) counts)
                                (apply next arguments)))
          (unwind-protect
               (is eq :refuse (maintenance-authenticate! connection (+ now 5)
                                                         +sessions-absolute-ms+))
            (sb-int:unencapsulate 'konbini.service.koseki::%revoke-expired-session!
                                  'maintenance-between))
          (is equal '(1) counts)
          (is = now (third (store-session-times connection)))
          (is = 0 (maintenance-batch! other :expired-sessions (+ now 9)))
          (is = now (third (store-session-times connection))))))))
