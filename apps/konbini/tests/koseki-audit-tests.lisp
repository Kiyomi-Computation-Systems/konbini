(in-package #:konbini.app.tests)

;;;; GET /audit-events of the administration over HTTP (WP32). The helpers are prefixed KSE-.

(alexandria:define-constant +kse-events+ "/api/v1/admin/accounts/audit-events" :test #'string=)

(define-test the-audit-events-are-for-an-administrator-alone
  ;; ADR 0014, "Audit access and retention". A plain account is refused for its own events too.
  ;; WATCHED: the policy (:authentication), which the route table refuses
  ;; at the start, with that rule taken away too
  (ksu-call
   (lambda (application port path admin)
     (let ((plain (ks-add-api-token! application path :subject +ksi-ren+)))
       (flet ((status (headers &optional (query ""))
                (values (ks-request port :get (concatenate 'string +kse-events+ query)
                                    :headers headers))))
         (is eql 401 (status '()))
         (is eql 403 (status plain))
         (is eql 403 (status plain (format nil "?subject_id=~A" +ksi-ren+)))
         (is eql 200 (status admin)))))))

;;; What the other tests here are made of

(alexandria:define-constant +kse-day+ 1700000000000
  :documentation "2023-11-14T22:13:20.000Z, about which the events of these tests were made.")

(defun kse-number (number)
  "The identifier NUMBER of these tests."
  (format nil "0199d0c5-7a10-7c3e-9f10-~12,'0D" number))

(defun kse-add! (path number &key (kind "session_issued") (subject +ks-subject+) resource
                               (actor subject) (after 0))
  "The event NUMBER, AFTER milliseconds past +KSE-DAY+."
  (kss-execute! path "INSERT INTO audit_events VALUES (?, ?, 'succeeded', ?, ?, ?, NULL, ?)"
                (kse-number number) kind subject resource actor (+ +kse-day+ after)))

(defun kse-call (function)
  "KSA-CALL, with Hana's token of an administrator. The retention is ten years, and the first run of
the maintenance has ended before FUNCTION is called with the port, the path, the reader of the events
of the log and the headers."
  (ksa-call
   (lambda (application port events path)
     (declare (ignore application))
     (kse-await-maintenance! events)
     (funcall function port path events (ks-token-headers +ks-subject+ :admin? t)))
   '(("koseki.audit.retention-days" . "3650"))))

(defun kse-await-maintenance! (events)
  "Wait for the end of a run, a state, or fail after a minute."
  (true (serapeum:nlet again ((tries 12000))
          (cond ((bz-events-of events "maintenance_completed") t)
                ((zerop tries) nil)
                (t (sleep 0.005) (again (1- tries)))))
        "no maintenance run ended"))

(defun kse-page (port query headers)
  "Two values: the numbers of the events of the page that QUERY asks for and its next cursor or NIL;
or, of a refusal, the list of the status and the code."
  (multiple-value-bind (status answered body)
      (ks-request port :get (concatenate 'string +kse-events+ query) :headers headers)
    (if (eql 200 status)
        (let ((next (konbini.lib.json:json-object-get (ksi-member body "page") "next_cursor")))
          (values (map 'list (lambda (item)
                               (parse-integer (konbini.lib.json:json-object-get item "id")
                                              :start 24))
                       (ksi-member body "items"))
                  (if (eq :null next) nil next)))
        (ksa-code status answered body))))

(define-test an-api-token-reads-the-audit-events-when-its-grant-and-its-owner-have-admin
  ;; ADR 0014's table: the operation asks for no session. With Koseki's own authenticator.
  ;; WATCHED: :PRINCIPAL :SESSION in the manifest and in the document
  (ksu-call
   (lambda (application port path admin)
     (declare (ignore admin))
     (flet ((status (&rest token)
              (values (ks-request port :get +kse-events+
                                  :headers (apply #'ks-add-api-token! application path token)))))
       (is eql 200 (status :id (kse-number 1) :permissions '("admin")))
       ;; an administrator's token without the grant, and the grant without the membership
       (is eql 403 (status :id (kse-number 2)))
       (is eql 403 (status :id (kse-number 3) :subject +ksi-ren+ :permissions '("admin")))))))

(define-test an-event-is-answered-as-it-was-stored-and-reading-leaves-none
  ;; the plan's question 1, answer A. WATCHED: the time of the request shown;
  ;; an event left by the reading
  (kse-call
   (lambda (port path events admin)
     (declare (ignore events))
     (kse-add! path 1 :kind "account_disabled" :subject +ksi-ren+ :actor +ks-subject+ :after 42)
     (dotimes (time 2)
       (multiple-value-bind (status headers body)
           (ks-request port :get +kse-events+ :headers admin)
         (is eql 200 status)
         (is equal "private, no-store" (ksi-header headers "cache-control"))
         (is equal (format nil "{\"items\":[{\"id\":\"~A\",\"kind\":\"account_disabled\",\"outcome\":\"succeeded\",\"subject_id\":\"~A\",\"resource_id\":null,\"actor_id\":\"~A\",\"request_id\":null,\"created_at\":\"2023-11-14T22:13:20.042Z\"}],\"page\":{\"limit\":50,\"next_cursor\":null}}"
                           (kse-number 1) +ksi-ren+ +ks-subject+)
             body))))))

(define-test the-filters-of-the-audit-events-are-read-and-an-unknown-one-is-refused
  ;; the owner's answer 2A: both ends are included, to the millisecond. WATCHED: the two ends
  ;; exchanged; the issues dropped
  (kse-call
   (lambda (port path events admin)
     (declare (ignore events))
     (kse-add! path 1)
     (kse-add! path 2 :kind "account_changed" :after 1)
     (kse-add! path 3 :kind "account_changed" :subject +ksi-ren+ :actor +ks-subject+ :after 2)
     (kse-add! path 4 :subject +ksi-ren+ :after 3)
     (flet ((page (query) (kse-page port query admin))
            (issues (query)
              (map 'list (lambda (issue)
                           (list (konbini.lib.json:json-object-get issue "code")
                                 (konbini.lib.json:json-object-get issue "parameter")))
                   (ksi-member (nth-value 2 (ks-request port :get
                                                        (concatenate 'string +kse-events+ query)
                                                        :headers admin))
                               "errors"))))
       (dolist (row `(("" 4 3 2 1)
                      (,(format nil "?subject_id=~A" +ksi-ren+) 4 3)
                      (,(format nil "?subject_id=~A" +ks-subject+) 2 1)
                      (,(format nil "?subject_id=~A" +ks-nobody+))
                      ("?kind=account_changed" 3 2)
                      ("?kind=account_enabled")
                      ("?created_after=2023-11-14T22:13:20.001Z" 4 3 2)
                      ("?created_before=2023-11-14T22:13:20.001Z" 2 1)
                      ("?created_after=2023-11-14T22:13:20.001Z&created_before=2023-11-14T22:13:20.002Z"
                       3 2)
                      ;; one instant, by another offset
                      ("?created_after=2023-11-15T07:13:20.003%2B09:00" 4)
                      ("?created_after=2023-11-14T22:13:21Z&created_before=2023-11-14T22:13:20Z")
                      (,(format nil "?subject_id=~A&kind=account_changed&created_after=2023-11-14T22:13:20Z"
                                +ks-subject+)
                       2)))
         (is equal (rest row) (page (first row)) "~A" (first row)))
       (dolist (row `(("?subject_id=x" ("invalid_identifier" "subject_id"))
                      ("?subject_id=" ("invalid_identifier" "subject_id"))
                      (,(format nil "?subject_id=~A" (string-upcase +ksi-ren+))
                       ("invalid_identifier" "subject_id"))
                      ("?kind=Account_changed" ("unknown_kind" "kind"))
                      ("?kind=" ("unknown_kind" "kind"))
                      ("?kind=deletion-requested" ("unknown_kind" "kind"))
                      ("?created_after=2023-11-14" ("invalid_timestamp" "created_after"))
                      ("?created_after=2023-11-14T22:13:20" ("invalid_timestamp" "created_after"))
                      ("?created_before=1700000000000" ("invalid_timestamp" "created_before"))
                      ("?created_before=" ("invalid_timestamp" "created_before"))
                      ("?kind=account_changed&kind=account_changed" ("repeated_parameter" "kind"))
                      ("?created_after=2023-11-14T22:13:20Z&created_after=x"
                       ("repeated_parameter" "created_after"))
                      ("?subject_id=x&kind=x&created_after=x&created_before=x&limit=0"
                       ("invalid_identifier" "subject_id") ("invalid_timestamp" "created_after")
                       ("invalid_timestamp" "created_before") ("out_of_range" "limit")
                       ("unknown_kind" "kind"))
                      ("?actor_id=x" ("unknown_parameter" "actor_id"))))
         (flet ((in-order (issues)
                  (sort (copy-list issues) #'string<
                        :key (lambda (issue) (format nil "~{~A ~}" issue)))))
           (is equal (in-order (rest row)) (in-order (issues (first row))) "~A" (first row))))))))

(define-test the-pages-of-the-audit-events-hold-each-once-while-events-come-and-are-purged
  ;; ADR 0003, "Cursor pagination". The purge goes by the time and the list by the identifier, so what
  ;; goes is on both sides of the cursor. WATCHED: the row after the page not asked
  ;; for
  (kse-call
   (lambda (port path events admin)
     (declare (ignore events))
     (dolist (row '((1 5) (2 0) (3 5) (4 0) (5 5) (6 0)))
       (kse-add! path (first row) :after (second row)))
     (multiple-value-bind (numbers cursor) (kse-page port "?limit=3" admin)
       (is equal '(6 5 4) numbers)
       (kse-add! path 7 :after 5)
       (let ((connection (konbini.lib.sqlite:open-connection! path :worker)))
         (unwind-protect
              (is = 3 (konbini.lib.sqlite:with-write-transaction (connection)
                        (konbini.service.koseki:run-maintenance-batch!
                         connection :audit-events
                         :now (+ +kse-day+ 1 (* 30 86400000)) :retention-days 30
                         :absolute-ms 1 :idle-ms 1 :limit 500)))
           (konbini.lib.sqlite:close-connection! connection)))
       ;; 4, on which the cursor stands, is gone, and so are 2 and 6
       (is equal '((3 1) nil)
           (multiple-value-list (kse-page port (format nil "?limit=3&cursor=~A" cursor) admin)))
       (is equal '(7 5 3 1) (kse-page port "" admin))
       (is equal '((7 5 3 1) nil) (multiple-value-list (kse-page port "?limit=4" admin)))))))

(define-test a-cursor-of-the-audit-events-is-good-for-its-administrator-and-its-filters-alone
  ;; ADR 0003: a cursor "cannot be reused across subjects". WATCHED: the filters left out of the
  ;; scope; one subject for every administrator; the operation of the subjects' list for the audit's
  (kse-call
   (lambda (port path events admin)
     (declare (ignore events))
     (dolist (number '(1 2 3)) (kse-add! path number))
     (ksa-administrator! path +ksi-ren+ "ren")
     ;; a second account, so that the first page of the subjects has a next one
     (ksi-add-account! path (ksa-number 1) "n1")
     (let ((refused '(422 "invalid_cursor"))
           (ren (ks-token-headers +ksi-ren+ :admin? t))
           (time "2023-11-14T22:13:20Z"))
       (flet ((page (query &optional (headers admin)) (kse-page port query headers))
              (cursor-of (query) (nth-value 1 (kse-page port query admin))))
         (let ((cursor (cursor-of "?limit=1")))
           (is equal '(2) (page (format nil "?limit=1&cursor=~A" cursor)))
           (is equal refused (page (format nil "?limit=1&cursor=~A" cursor) ren))
           (dolist (filter (list (format nil "subject_id=~A" +ks-subject+) "kind=session_issued"
                                 (format nil "created_after=~A" time)
                                 (format nil "created_before=~A" time)))
             (is equal refused (page (format nil "?limit=1&~A&cursor=~A" filter cursor)) "~A" filter)
             ;; and that of the filter is good beside it alone
             (let ((filtered (cursor-of (format nil "?limit=1&~A" filter))))
               (is equal '(2) (page (format nil "?limit=1&~A&cursor=~A" filter filtered)) "~A" filter)
               (is equal refused (page (format nil "?limit=1&cursor=~A" filtered)) "~A" filter)))
           ;; another list's cursor, and this one for another list
           (let ((subjects (nth-value 1 (ksa-page port "?limit=1" admin))))
             (true subjects "the subjects have no next page")
             (is equal refused (page (format nil "?limit=1&cursor=~A" subjects)))
             (is equal refused
                 (ksa-page port (format nil "?limit=1&cursor=~A" cursor) admin)))
           ;; each character changed in turn
           (dotimes (index (length cursor))
             (let ((changed (copy-seq cursor)))
               (setf (char changed index) (if (char= #\A (char changed index)) #\B #\A))
               (is equal refused (page (format nil "?limit=1&cursor=~A" changed)) "~D" index)))
           (is equal refused (page (format nil "?limit=1&cursor=~A"
                                           (subseq cursor 0 (1- (length cursor))))))
           (is equal refused (page "?cursor=x")))
         ;; one instant is one filter, however it was written
         (let ((cursor (cursor-of "?limit=1&created_after=2023-11-15T07:13:20%2B09:00")))
           (is equal '(2) (page (format nil "?limit=1&created_after=~A&cursor=~A" time cursor)))))))))

(define-test an-audit-event-is-changed-by-no-request
  ;; ADR 0014 AC 53
  (kse-call
   (lambda (port path events admin)
     (declare (ignore events))
     (kse-add! path 1)
     (let ((before (ks-rows path "SELECT * FROM audit_events"))
           (one (format nil "~A/~A" +kse-events+ (kse-number 1))))
       (dolist (method '(:post :put :patch :delete))
         (is eql 405 (values (ks-request port method +kse-events+ :headers admin)) "~A" method)
         (is eql 404 (values (ks-request port method one :headers admin)) "~A of one" method))
       (is eql 404 (values (ks-request port :get one :headers admin)))
       (is equal before (ks-rows path "SELECT * FROM audit_events"))))))

(define-test no-name-and-no-secret-is-in-the-audit-events-or-in-the-event-of-a-run
  ;; AUD-01, "An event never holds a login name"; ADR 0014 AC 56. Real events: a sign-in, a changed
  ;; account and a setup token. WATCHED: the login name in the body
  (ksi-call
   (lambda (application port events path hasher)
     (declare (ignore application))
     (kss-execute! path "INSERT INTO account_permissions VALUES (?, 'admin')" +ks-subject+)
     (ksi-add-account! path +ksi-ren+ "renren")
     (let* ((session (ks-session-headers port "hana"))
            (cookie (cdr (first session)))
            (setup (ksu-text port session))
            (own (ksa-subject +ksi-ren+))
            (tag (nth-value 1 (ksa-get port own session))))
       (is eql 200 (values (ksa-patch port own session tag "{\"display_name\":\"Ren of Uji\"}")))
       (kse-await-maintenance! events)
       (multiple-value-bind (status headers body)
           (ks-request port :get +kse-events+ :headers session)
         (is eql 200 status)
         (is equal '("account_changed" "session_issued" "setup_token_issued")
             (sort (remove "verifier_key_changed"
                           (map 'list (lambda (item)
                                        (konbini.lib.json:json-object-get item "kind"))
                                (ksi-member body "items"))
                           :test #'string=)
                   #'string<))
         (dolist (secret (list* *ks-password* (subseq cookie (1+ (position #\= cookie))) setup
                                (subseq setup (- (length setup) 43))
                                (cdr (assoc "X-CSRF-Token" session :test #'string=))
                                "hana" "Hana" "renren" "Ren of Uji"
                                (alexandria:hash-table-keys (ksi-hasher-hashes hasher))))
           (false (st-holds? (list headers body) secret))
           (false (st-holds? (bz-events-of events "maintenance_completed") secret))))))))

;;; The document

(defun kse-operations () (list (list :get +kse-events+ "accounts.listAuditEvents")))

(defun kse-request-of (method &optional id)
  "The headers of a good request."
  (declare (ignore method id))
  (values (ks-token-headers +ks-subject+ :admin? t) nil))

(define-test every-documented-answer-of-the-audit-events-is-given-and-no-other
  ;; ADR 0008, "coverage gate": 11 pairs of a status and a media type.
  ;; WATCHED: a status left out here
  (let ((recorder nil)
        (token (kse-request-of :get))
        (pointers '("/paths/~1api~1v1~1admin~1accounts~1audit-events/get")))
    (flet ((check! (port status query headers &optional expect)
             (ct-check! recorder port :get (concatenate 'string +kse-events+ query) status
                        "accounts.listAuditEvents" :headers headers :expect-request expect)))
      (kse-call
       (lambda (port path events admin)
         (declare (ignore events))
         (setf recorder (make-ct-recorder :document (ct-document port)))
         ;; an empty ledger lacks every pair
         (is = 11 (length (ks-ledger-findings recorder pointers)))
         (ct-large-heads! recorder port pointers)
         (is equal token admin)
         ;; an event with each identifier, and one with none
         (kse-add! path 1 :resource (kse-number 9))
         (kse-add! path 2 :kind "verifier_key_changed" :subject nil)
         (check! port 200 "" token)
         (check! port 200 (format nil "?limit=1&subject_id=~A&kind=session_issued&created_after=2023-11-14T22:13:20.000Z&created_before=2023-11-14T22:13:20.000Z"
                                  +ks-subject+)
                 token)
         (check! port 400 "?a=%zz" token)
         (check! port 401 "" '())
         (check! port 403 "" (ks-token-headers +ks-subject+))
         (check! port 406 "" (cons (cons "Accept" "text/html") token))
         (check! port 413 "" (append token (list (cons "Content-Length" "99999999"))))
         (check! port 422 "?colour=red" token)
         (check! port 422 "?kind=x&limit=0" token)
         ;; no schema can say which cursor is good
         (check! port 422 "?cursor=x" token :unjudged)
         ;; arranged, as in the suite of the full profile
         (check! port 500 "" (append token (list (cons +ct-server-status-header+ "1"))))))
      (ksa-call
       (lambda (application port events path)
         (declare (ignore events path))
         ;; the one connection of the pool is taken
         (konbini.lib.sqlite:with-pooled-connection
             (connection (konbini.service.koseki:koseki-pool (spine-service application "koseki")))
           (true connection)
           (check! port 503 "" token))
         (kso-at-one-instant
          (lambda ()
            (true (serapeum:nlet next ((sent 0))
                    (multiple-value-bind (status answered findings)
                        (ct-send! recorder port :get +kse-events+ :headers token)
                      (is equal "accounts.listAuditEvents" answered)
                      (is equal '() (ct-findings-text findings))
                      (cond ((eql 429 status) t)
                            ((< sent 80) (next (1+ sent)))
                            (t nil))))
                  "no 429"))))
       '(("koseki.database.pool-size" . "1")
         ("koseki.database.checkout-timeout-ms" . "100")
         ("koseki.database.readiness-timeout-ms" . "100")
         ("application.rate-limit.requests-per-minute" . "60")))
      (ksa-call
       (lambda (application port events path)
         (declare (ignore application events path))
         (ct-insecure! recorder port (kse-operations) #'kse-request-of))
       '(("application.transport.allow-insecure" . "false")))
      (is equal '() (ks-ledger-findings recorder pointers))
      (is equal '() (ct-recorder-leaks recorder)))))
