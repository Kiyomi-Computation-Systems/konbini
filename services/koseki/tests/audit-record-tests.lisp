(in-package #:konbini.service.koseki.tests)

;;;; Reading the audit events. The helpers are prefixed RECORD-.

(defun record-add! (connection number occurred-at &key (kind "session_issued") (subject 90) (actor 91))
  "The event NUMBER of OCCURRED-AT, by the test's own SQL. SUBJECT and ACTOR are numbers."
  (execute! connection
            "INSERT INTO audit_events VALUES (?, ?, 'succeeded', ?, NULL, ?, NULL, ?)"
            (invariant-uuid number) kind (invariant-uuid subject) (invariant-uuid actor)
            occurred-at))

(define-test the-events-are-read-newest-first-by-their-identifier
  ;; The owner's answer 1A: the times say another order, as after a clock was set back.
  ;; WATCHED: ordered by time
  (with-database (path)
    (with-connection (connection path)
      (record-add! connection 2 50)
      (record-add! connection 1 90)
      (record-add! connection 3 10)
      (is equal (mapcar #'invariant-uuid '(3 2 1))
          (mapcar #'audit-event-id (list-audit-events connection :limit 10))))))

(defun record-numbers (connection &rest arguments)
  "The numbers of the events that LIST-AUDIT-EVENTS answers for ARGUMENTS."
  (mapcar (lambda (event) (parse-integer (audit-event-id event) :start 24))
          (apply #'list-audit-events connection (append arguments (list :limit 100)))))

(define-test an-event-is-read-whole-and-what-it-lacks-is-nil
  ;; THE DEFECT TO PLANT: two columns exchanged
  (with-database (path)
    (with-connection (connection path)
      (is equal '() (list-audit-events connection :limit 1))
      (with-write-transaction (connection)
        (append-audit-event! connection :id (invariant-uuid 1) :kind :session-issued
                                        :subject (invariant-uuid 2) :resource (invariant-uuid 3)
                                        :actor (invariant-uuid 4) :request-id (invariant-uuid 5)
                                        :now 77)
        (append-audit-event! connection :id (invariant-uuid 6) :kind :verifier-key-changed :now 78))
      (is equal (list (list (invariant-uuid 6) :verifier-key-changed "succeeded" nil nil nil nil 78)
                      (list (invariant-uuid 1) :session-issued "succeeded" (invariant-uuid 2)
                            (invariant-uuid 3) (invariant-uuid 4) (invariant-uuid 5) 77))
          (mapcar (lambda (event)
                    (list (audit-event-id event) (audit-event-kind event)
                          (audit-event-outcome event) (audit-event-subject event)
                          (audit-event-resource event) (audit-event-actor event)
                          (audit-event-request-id event) (audit-event-created-at event)))
                  (list-audit-events connection :limit 9))))))

(define-test each-filter-of-the-events-is-asked-and-both-ends-of-a-time-are-included
  ;; the owner's answer 2A. WATCHED: < in the place of <=, at either end; the actor taken
  ;; for the subject; the position of the cursor not asked
  (with-database (path)
    (with-connection (connection path)
      (record-add! connection 1 100)
      (record-add! connection 2 101 :subject 91)
      (record-add! connection 3 102 :kind "account_changed")
      (record-add! connection 4 103 :kind "account_changed" :subject 91 :actor 90)
      (record-add! connection 5 104)
      (flet ((is-found (expected &rest arguments)
               (is equal expected (apply #'record-numbers connection arguments) "~S" arguments)))
        (is-found '(5 4 3 2 1))
        ;; 90 acted in 4, and 4 is about 91
        (is-found '(5 3 1) :subject (invariant-uuid 90))
        (is-found '(4 2) :subject (invariant-uuid 91))
        (is-found '() :subject (invariant-uuid 92))
        (is-found '(4 3) :kind :account-changed)
        (is-found '() :kind :account-enabled)
        (is-found '(5 4 3) :from 102)
        (is-found '(3 2 1) :until 102)
        (is-found '(3) :from 102 :until 102)
        (is-found '(4 3 2) :from 101 :until 103)
        (is-found '() :from 103 :until 102)
        (is-found '(2 1) :after (invariant-uuid 3))
        (is-found '() :after (invariant-uuid 1))
        (is-found '(3) :after (invariant-uuid 5) :subject (invariant-uuid 90)
                       :kind :account-changed :from 102 :until 104)
        (is-found '() :after (invariant-uuid 3) :subject (invariant-uuid 90)
                      :kind :account-changed :from 102 :until 104))
      (is equal (list (invariant-uuid 5) (invariant-uuid 4))
          (mapcar #'audit-event-id (list-audit-events connection :limit 2))))))

(define-test a-stored-kind-that-no-code-knows-is-an-error-that-does-not-show-it
  ;; WATCHED: the stored text not judged
  (with-database (path)
    (with-connection (connection path)
      (record-add! connection 1 1 :kind "canary-kind")
      (redaction-silent "a stored kind" (lambda () (list-audit-events connection :limit 1))))))

(define-test an-argument-of-the-list-of-another-type-is-refused-and-not-shown
  (with-database (path)
    (with-connection (connection path)
      (dolist (arguments '((:after "canary") (:subject "canary") (:kind "canary") (:kind :canary)
                           (:from "canary") (:until "canary") (:limit 0) (:limit "canary")))
        (redaction-silent (first arguments)
                          (lambda ()
                            (apply #'list-audit-events connection
                                   (append arguments (list :limit 1)))))))))
