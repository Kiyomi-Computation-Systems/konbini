(in-package #:konbini.service.koseki.tests)

;;;; Races of the state model that no earlier test held (WP41). The helpers are prefixed EXIT-RACE-.
;;;;
;;;; A race here is two operations on two connections to one file, in an order that the test forces:
;;;; the later one has done all that it does before its write transaction and stands at the door of it
;;;; while the earlier one runs and commits (SESSIONS-INTERPOSED). What the later one believes from
;;;; before is then out of date. And at every statement of the earlier one a third connection tries to
;;;; write and is refused, and the earlier one is one transaction, so there is no place inside it where
;;;; the other could have come between. No time is measured and no second thread has a part in it.

(defun exit-race-entered? (connection)
  "True when CONNECTION, whose busy timeout is a millisecond, gets the write lock."
  (handler-case (with-write-transaction (connection) t)
    (database-busy () nil)))

(defun exit-race-closed! (path transactions function)
  "The first value of FUNCTION, which makes TRANSACTIONS write transactions on the database at PATH and no
statement outside them: after each statement another connection is refused the lock."
  (with-connection (other path :probe)
    (konbini.lib.sqlite:set-connection-busy-timeout! other 1)
    (let ((thread sb-thread:*current-thread*)
          (entered '())
          (begun 0))
      (labels ((mine? ()
                 ;; the workers of a started service look at the database too
                 (eq thread sb-thread:*current-thread*))
               (trying (next &rest arguments)
                 (multiple-value-prog1 (apply next arguments)
                   (when (mine?) (push (exit-race-entered? other) entered))))
               (counting (next connection body)
                 (when (and (mine?)
                            (not (eq other connection))
                            (not (konbini.lib.sqlite:connection-in-write-transaction? connection)))
                   (incf begun))
                 (funcall next connection body))
               (around (wrappers)
                 (if (endp wrappers)
                     (values (funcall function))
                     (destructuring-bind (name wrapper) (first wrappers)
                       (worker-call-encapsulated name 'exit-race wrapper
                                                 (lambda () (around (rest wrappers))))))))
        (let ((answer (around (list (list 'execute! #'trying)
                                    (list 'query-rows #'trying)
                                    (list 'konbini.lib.sqlite:call-with-write-transaction
                                          #'counting)))))
          (is equal '(nil) (remove-duplicates entered)
              "there was no statement, or one where another writer could enter")
          (is = transactions begun)
          answer)))))

(defun exit-race-sound! (path)
  "Assert that the database at PATH, as it is committed, holds the invariants of the service."
  (with-connection (connection path)
    (is equal '() (mapcar #'finding-name
                          (with-read-transaction (connection) (invariant-findings connection))))))

(defun exit-race! (path earlier later &key (transactions 1))
  "The first values of EARLIER and of LATER, functions of no arguments, as a list. LATER stands before its
write transaction while EARLIER runs, which makes TRANSACTIONS of its own. The invariants hold after each."
  (let* ((first nil)
         (second (sessions-interposed (lambda ()
                                        (setf first (exit-race-closed! path transactions earlier))
                                        (exit-race-sound! path))
                                      later)))
    (exit-race-sound! path)
    (list first second)))

(defun exit-race-batch! (path connection step &optional (now +store-now+))
  "One transaction of STEP at NOW as the maintenance worker makes it, on CONNECTION to PATH: how many rows."
  (konbini.service.koseki::%maintenance-batch! (service-of (slice-for path)) connection step now))

(defun exit-race-administrator! (world)
  "An administrator in WORLD, without whom no instance is sound."
  (store-account! (world-connection world) :subject (invariant-uuid 90) :login-name "ada"
                                           :permissions '("admin") :phc (history-phc 1)))

;;; The cleanup beside the finalization of a deletion

(defun exit-race-arrange! (connection)
  "Ada, and Hana whose deletion is leased and may be finalized, as FINALIZATION-PERSON! makes them. What
ended did so at 5, long past the retention: one session, API token and setup token of Ada's, and both of
each of Hana's. Of the records, two of Ada's about nobody else, one of Ada's about Hana and two of Hana's
are old; the others are of +STORE-NOW+. Two events are old."
  (finalization-person! connection +finalization-ada+ "ada" "Ada" (history-phc 1) "laptop" 100 "active")
  (finalization-person! connection +store-subject+ "hana" "Hana" (history-phc 2) "phone" 200
                        "deletion-pending")
  ;; what the admission of her deletion did
  (execute! connection "DELETE FROM account_permissions WHERE subject = ?" +store-subject+)
  (dolist (table '("sessions" "api_tokens" "password_setup_tokens"))
    (execute! connection (format nil "UPDATE ~A SET revoked_at_ms = 5 WHERE subject = ?" table)
              +store-subject+))
  (dolist (record (list (list +finalization-ada+ "old-a" nil)
                        (list +finalization-ada+ "old-a-a" +finalization-ada+)
                        (list +finalization-ada+ "old-a-h" +store-subject+)
                        (list +store-subject+ "old-h" nil)
                        (list +store-subject+ "old-h-h" +store-subject+)
                        (list +finalization-ada+ "a" nil)
                        (list +finalization-ada+ "a-h" +store-subject+)
                        (list +store-subject+ "h-a" +finalization-ada+)))
    (destructuring-bind (caller key about) record
      (finalization-record! connection caller key "/x" "{}" about)))
  (dolist (table '("idempotency_records" "idempotency_record_subjects"))
    (execute! connection
              (format nil "UPDATE ~A SET stored_at_ms = ? WHERE idempotency_key LIKE 'old-%'" table)
              (- +store-now+ +idempotency-window-ms+)))
  (maintenance-event! connection 300 1)
  (maintenance-event! connection 301 2)
  ;; the two changes that the events tell of, and the admission
  (execute! connection "UPDATE accounts SET revision = 4 WHERE subject = ?" +store-subject+)
  (deletion-add! connection :participants +finalization-settled+)
  (deletion-lease! connection))

(defun exit-race-of-cleanup! (step cleanup-first?)
  "Two values: what a batch of STEP and the finalization of Hana's deletion answered, as (ROWS OUTCOME), the
batch first when CLEANUP-FIRST?; and every row of every table afterwards."
  (with-database (path)
    (with-connection (one path)
      (with-connection (two path)
        (exit-race-arrange! one)
        (flet ((clean () (exit-race-batch! path one step))
               (finalize () (finalization! two)))
          (let ((answers (if cleanup-first?
                             (exit-race! path #'clean #'finalize)
                             (reverse (exit-race! path #'finalize #'clean)))))
            ;; what has gone is gone: each again finds nothing
            (is = 0 (clean))
            (is eq :stale-lease (finalize))
            (values answers (finalization-database path one))))))))

(defun exit-race-rows (database table)
  "The rows of TABLE in DATABASE, a value of FINALIZATION-DATABASE."
  (rest (assoc table database :test #'string=)))

(defun exit-race-cleanup-commutes! (step first second)
  "Assert that a batch of STEP removes FIRST rows before the finalization and SECOND after it, and that the
two orders leave one and the same database. That database."
  (multiple-value-bind (answers database) (exit-race-of-cleanup! step t)
    (is equal (list first :completed) answers "~A first" step)
    (multiple-value-bind (answers other) (exit-race-of-cleanup! step nil)
      (is equal (list second :completed) answers "~A second" step)
      (is equalp database other "~A" step))
    database))

(define-test a-cleanup-and-a-finalization-of-one-ended-setup-token-commute
  ;; PST-05 by the maintenance and by KAC-08; the state model, "Maintenance cleanup versus deletion
  ;; finalization". The batch that is second finds Ada's token alone, and counts it alone.
  ;; WATCHED: the batch's identifiers read before its transaction, and counted; a finalization that takes
  ;; no setup token left for a failure
  (let ((database (exit-race-cleanup-commutes! :setup-tokens 3 1)))
    (is equal (list (invariant-uuid 104))
        (mapcar #'first (exit-race-rows database "password_setup_tokens")))))

(define-test every-other-cleanup-and-a-finalization-commute
  ;; The same race for SES-07 and SES-09, TOK-07 and TOK-09, IDM-01 and IDM-02. AUD-02 removes two old
  ;; events of Hana's and never the one that the finalization appends. No cleanup knows a password, so for
  ;; PWD-06 the race is that of every step: Hana's goes and Ada's stays.
  ;; WATCHED: the grants and the tokens removed in two transactions; the records and the rows about them in
  ;; two; the sessions' identifiers read before the transaction, and counted
  (dolist (row (list (list :sessions 3 1 "sessions" (list (invariant-uuid 100)))
                     (list :api-tokens 3 1 "api_tokens" (list (invariant-uuid 102)))
                     (list :audit-events 2 2 "audit_events" (list +store-event-id+))
                     (list :idempotency-records 5 2 "idempotency_records" nil)))
    (destructuring-bind (step first second table left) row
      (let ((database (exit-race-cleanup-commutes! step first second)))
        (if left
            (is equal left (mapcar #'first (exit-race-rows database table)) "~A" step)
            ;; the one young record that is neither Hana's nor about her
            (is equal (list (list +finalization-ada+ "a"))
                (mapcar (lambda (record) (list (first record) (fifth record)))
                        (exit-race-rows database table))))
        (is equal (list +finalization-ada+)
            (mapcar #'first (exit-race-rows database "password_credentials")) "~A" step)))))

;;; The purge of events beside an append

(define-test an-event-that-is-appended-beside-a-purge-stays
  ;; AUD-02; the state model, "Audit purge versus append". In the last round every event is old, and the
  ;; purge stands at its door while another one (a stalled worker and its replacement) takes them all and
  ;; the append gets the place in the table of one that went.
  ;; WATCHED: the rows to remove, and then those to keep, read before the transaction of the purge
  (flet ((left-after (young order)
           (with-database (path)
             (with-connection (one path)
               (with-connection (two path)
                 (maintenance-event! one 1 5)
                 (maintenance-event! one 2 6)
                 (when young (maintenance-event! one 3 (1- +store-now+)))
                 (flet ((purge () (exit-race-batch! path one :audit-events))
                        (append! ()
                          (with-write-transaction (two)
                            (append-audit-event! two :id (invariant-uuid 9) :kind :account-changed
                                                     :subject +store-subject+
                                                     :actor +store-subject+ :now +store-now+))
                          :appended))
                   (let ((answers
                           (ecase order
                             (:purge-first (exit-race! path #'purge #'append!))
                             (:append-first (exit-race! path #'append! #'purge))
                             (:both-first
                              (exit-race! path
                                          (lambda ()
                                            (list (exit-race-batch! path two :audit-events)
                                                  (append!)))
                                          #'purge :transactions 2)))))
                     (list answers (maintenance-ids one "audit_events")))))))))
    (is equal '((2 :appended) (3 9)) (left-after t :purge-first))
    (is equal '((:appended 2) (3 9)) (left-after t :append-first))
    (is equal '(((2 :appended) 0) (9)) (left-after nil :both-first))))

;;; The cleanup of records beside a replay

(define-test no-order-of-a-cleanup-and-a-replay-at-24-hours-replays-too-late-or-loses-a-good-record
  ;; IDM-01; the state model, "IDM-01 versus a replay of the same record", and its invariant 28. The
  ;; request and the cleanup have each read their clock, one millisecond before the end of the window (-1)
  ;; or at it (0). A request at 0 replaces the record, in its place in the table. One at -1 that comes after
  ;; a cleanup at 0 finds none, and runs.
  ;; WATCHED: the cleanup's rows read before its transaction, which loses the new record; the second look of
  ;; the request made before its transaction, which replays what is gone; the age not asked by the look
  (let ((edge (+ +store-now+ +idempotency-window-ms+)))
    (dolist (row '(;; request, cleanup, which is first: the answer, the rows removed, the record left
                   (-1 -1 :request :replay 0 :old) (-1 -1 :cleanup :replay 0 :old)
                   (-1 0 :request :replay 1 nil) (-1 0 :cleanup :made 1 -1)
                   (0 -1 :request :made 0 0) (0 -1 :cleanup :made 0 0)
                   (0 0 :request :made 0 0) (0 0 :cleanup :made 1 0)))
      (destructuring-bind (request-at cleanup-at first answer removed left) row
        (with-keyed-world (world)
          (exit-race-administrator! world)
          (let ((path (world-path world)))
            (is equal '(:made nil) (keyed-run world (keyed-request-of "one")))
            (flet ((ask ()
                     (first (keyed-run world (keyed-request-of "one") :now (+ edge request-at)
                                                                      :login-name "yui"
                                                                      :subject +store-event-id+)))
                   (clean ()
                     (exit-race-batch! path (world-connection world) :idempotency-records
                                       (+ edge cleanup-at))))
              (is equal (list answer removed)
                  (if (eq :request first)
                      (exit-race! path #'ask #'clean)
                      (reverse (exit-race! path #'clean #'ask)))
                  "~S" row)
              (destructuring-bind (names records abouts) (keyed-left world)
                (is equal (if (eq :made answer) '("ada" "ren" "yui") '("ada" "ren")) names "~S" row)
                (is equal (case left
                            ((nil) '())
                            (:old (list (list "one" +store-now+)))
                            (t (list (list "one" (+ edge left)))))
                    records "~S" row)
                ;; the row about the account goes and stays with its record
                (is equal (mapcar #'second records) (mapcar #'seventh abouts) "~S" row)))))))))

(define-test the-gate-beside-a-cleanup-that-is-not-committed-judges-by-the-age-alone
  ;; The first look of a request, which takes no lock, inside the transaction of the cleanup of IDM-01: the
  ;; record is still there to be read, and replays only inside the window.
  ;; WATCHED: the age not asked by the look
  (with-keyed-world (world)
    (let ((edge (+ +store-now+ +idempotency-window-ms+))
          (connection (world-connection world)))
      (keyed-run world (keyed-request-of "one"))
      (flet ((looks ()
               (mapcar (lambda (now)
                         (values (look-up-keyed-request (world-service world) (keyed-request-of "one")
                                                        now)))
                       (list (1- edge) edge))))
        (with-write-transaction (connection)
          (is = 1 (exit-race-batch! (world-path world) connection :idempotency-records edge))
          (is equal '(:replay :first-use) (looks)))
        (is equal '(:first-use :first-use) (looks))))))

;;; The end of an account beside a new API token

(define-test an-api-token-that-is-stored-before-its-account-ends-is-revoked-with-it
  ;; TOK-05 in KAC-05, KAC-07, KAC-09 and KAC-11, in the order that the other tests leave out: the end has
  ;; read its clock and stands before its transaction, and the token that is then stored is a millisecond
  ;; younger than the end. Once by TOK-01 and once by TOK-03.
  ;; WATCHED: only the tokens revoked that are not younger than the end
  (dolist (making '(:create :rotate))
    (dolist (ending '(:disable :request :own :readmit))
      (with-sign-in-world (world)
        (exit-race-administrator! world)
        (world-account! world)
        (change-sessions-of-hana! world)
        (let* ((connection (world-connection world))
               (service (world-service world))
               (keys (koseki-verifier-keys service))
               (later (1+ +store-now+)))
          (token-add! connection keys 5)
          (with-connection (other (world-path world))
            (flet ((make ()
                     (let ((token (ecase making
                                    (:create (token-create! other keys 6 :maximum 3 :now later))
                                    (:rotate (token-rotate! other keys 5 6 :now later)))))
                       (if (keywordp token) token (api-token-id token))))
                   (end ()
                     (ecase ending
                       (:disable (state-put! connection :disabled))
                       (:request (first (admission-request! connection)))
                       (:own (first (own-deletion-attempt! world)))
                       (:readmit (readmit-account-deletion! service connection
                                                            :subject +store-subject+))))
                   (presented ()
                     (values (authenticate-api-token!
                              connection (store-token-credential :api-token (invariant-uuid 6))
                              :keys keys :now later))))
              (is equal (list (invariant-uuid 6)
                              (ecase ending
                                (:disable :disabled)
                                ((:request :own) :accepted)
                                (:readmit :readmitted)))
                  (exit-race! (world-path world) #'make #'end) "~A ~A" making ending)
              (is = +store-now+ (fourth (store-api-token-times connection (invariant-uuid 6)))
                  "~A ~A" making ending)
              (is eq :refuse (presented) "~A ~A" making ending)
              ;; not for the state of the account alone
              (when (eq :disable ending)
                (is eq :enabled (state-put! connection :active :event-id (invariant-uuid 400)))
                (is eq :refuse (presented) "~A, enabled again" making)))))))))
