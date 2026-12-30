(in-package #:konbini.lib.idempotency.tests)

;;;; The records on a real database file (ADR 0003, "Idempotency and retries").
;;;; Times are Unix milliseconds.

(defconstant +records-day+ 86400000)
(defconstant +records-then+ 1767225600000)

(define-test a-record-of-exactly-24-hours-is-ignored-and-one-a-moment-younger-replays
  (is = +records-day+ +idempotency-window-ms+)
  (with-connections (connection)
    (let ((keyed (keyed-of)) (other (keyed-of :body "{\"a\":1}")))
      (is equal '(:first-use nil) (look connection keyed +records-then+))
      (store! connection keyed +records-then+)
      (dolist (row `((0 (:replay "first") (:idempotency-key-reused nil))
                     (,(1- +records-day+) (:replay "first") (:idempotency-key-reused nil))
                     (,+records-day+ (:first-use nil) (:first-use nil))
                     (,(1+ +records-day+) (:first-use nil) (:first-use nil))
                     ;; the clock was set back: the age is less than 24 hours
                     (-1000 (:replay "first") (:idempotency-key-reused nil))))
        (destructuring-bind (age same different) row
          (let ((now (+ +records-then+ age)))
            (is equal same (look connection keyed now) "~D" age)
            (is equal different (look connection other now) "~D" age)
            ;; the look inside the transaction judges the same
            (with-write-transaction (connection)
              (is eq (first same) (values (recheck-request connection keyed now)) "~D" age)
              (is eq (first different) (values (recheck-request connection other now)))))))
      ;; looking changed nothing
      (is = 1 (record-count connection)))))

(define-test a-new-record-replaces-the-expired-one-with-its-key
  (with-connections (connection)
    (let ((now (+ +records-then+ +records-day+)))
      (store! connection (keyed-of) +records-then+ "old")
      ;; one with another key, and one for each other part with the same key
      (dolist (override '((:key "key-2") (:subject "s-2") (:method :put) (:path "/other")
                          (:operation "o")))
        (store! connection (keyed-of :name (apply #'name-of override)) +records-then+ "other"))
      ;; another request under the same key: the expired digest is gone too
      (let ((new (keyed-of :body "{\"new\":1}")))
        (store! connection new now "new")
        (is equal '(:replay "new") (look connection new now))
        (is equal '(:idempotency-key-reused nil) (look connection (keyed-of) now)))
      ;; and no other expired record went with it
      (is = 6 (record-count connection)))))

(define-test a-store-over-a-record-inside-the-window-is-refused
  (with-connections (connection)
    (store! connection (keyed-of) +records-then+)
    (is eq 'record-already-stored
        (signalled (lambda ()
                     (with-write-transaction (connection)
                       (execute! connection "INSERT INTO things (label) VALUES ('twice')")
                       (store-response! connection (keyed-of)
                                        (+ +records-then+ (1- +records-day+))
                                        (response-of "second"))))))
    ;; the effects went back with it
    (is = 0 (query-value connection "SELECT count(*) FROM things"))
    (is equal '(:replay "first") (look connection (keyed-of) +records-then+))))

(define-test every-write-and-the-second-look-need-a-write-transaction
  (with-connections (connection)
    (store! connection (keyed-of) +records-then+)
    (let ((calls (list (lambda () (store-response! connection (keyed-of :name (name-of :key "k"))
                                                   +records-then+ (response-of "x")))
                       (lambda () (recheck-request connection (keyed-of) +records-then+))
                       (lambda () (remove-expired-records!
                                   connection (+ +records-then+ +records-day+) 10))
                       (lambda () (delete-subject-records! connection "s-1"))
                       (lambda () (delete-record! connection (name-of))))))
      (dolist (call calls)
        (is eq 'write-transaction-required (signalled call))
        (is eq 'write-transaction-required
            (signalled (lambda () (with-read-transaction (connection) (funcall call)))))
        (is = 1 (record-count connection)))
      ;; and in one they do not signal it
      (dolist (call calls)
        (is eq nil (signalled (lambda () (with-write-transaction (connection) (funcall call)))))))))

(define-test the-first-look-works-in-a-read-transaction-and-in-a-write-transaction
  ;; Tenki's place form looks in its first, short read
  (with-connections (connection)
    (store! connection (keyed-of) +records-then+)
    (is equal '(:replay "first")
        (with-read-transaction (connection) (look connection (keyed-of) +records-then+)))
    (is equal '(:replay "first")
        (with-write-transaction (connection) (look connection (keyed-of) +records-then+)))))

(define-test a-response-comes-back-as-it-was-stored
  (with-connections (connection)
    (dolist (response (list (make-stored-response 204 (list :etag "\"v2\"" :x-kind "a: b, c"))
                            (make-stored-response 204 '())
                            (make-stored-response 200 '() :media-type "text/plain" :body (octets-of))
                            ;; what Koseki stores for a secret, which is not what it sent
                            (make-stored-response 409 (list :cache-control "no-store")
                                                  :media-type "application/problem+json"
                                                  :body (octets-of "{\"token_id\":\"t\"}"))
                            (make-stored-response 200 (list :x-note (format nil "é~C:" #\Tab))
                                                  :media-type "application/octet-stream"
                                                  :body (octets-of 0 255 10 13))))
      (with-write-transaction (connection)
        (delete-subject-records! connection "s-1")
        (store-response! connection (keyed-of) +records-then+ response))
      (multiple-value-bind (outcome found)
          (look-up-request connection (keyed-of) +records-then+)
        (is eq :replay outcome)
        (is eql (stored-response-status response) (stored-response-status found))
        ;; the names are the keywords a handler gives
        (is equal (stored-response-headers response) (stored-response-headers found))
        (is equal (stored-response-media-type response) (stored-response-media-type found))
        (is equalp (stored-response-body response) (stored-response-body found))
        (is eq (null (stored-response-body response)) (null (stored-response-body found)))))))

(define-test the-scope-of-a-key-is-all-of-its-five-parts
  (with-connections (connection)
    (store! connection (keyed-of) +records-then+)
    (dolist (override '((:subject "s-2") (:method :put) (:path "/api/v1/things/")
                        (:path "/API/v1/things") (:operation "things.other") (:key "KEY-1")))
      (let ((keyed (keyed-of :name (apply #'name-of override))))
        (is equal '(:first-use nil) (look connection keyed +records-then+) "~S" override)
        (store! connection keyed +records-then+ "its own")
        (is equal '(:replay "its own") (look connection keyed +records-then+) "~S" override)))
    (is equal '(:replay "first") (look connection (keyed-of) +records-then+))))

(define-test every-part-of-the-request-is-in-the-comparison
  (with-connections (connection)
    (let ((parts '(:body "{\"a\":1,\"b\":2}" :query "x=1" :validator "\"v1\"")))
      (store! connection (apply #'keyed-of parts) +records-then+)
      (is equal '(:replay "first") (look connection (apply #'keyed-of parts) +records-then+))
      ;; the same members in another order are another request (MD-LIF-109)
      (dolist (change '((:body "{\"b\":2,\"a\":1}") (:query "x=2") (:query nil)
                        (:validator "\"v2\"") (:validator nil)))
        (is equal '(:idempotency-key-reused nil)
            (look connection (apply #'keyed-of (append change parts)) +records-then+)
            "~S" change)))))

;;; Two connections

(define-test of-two-first-uses-that-both-passed-the-gate-the-second-replays
  (with-connections (one two)
    (let ((keyed (keyed-of)) (different (keyed-of :body "{\"other\":1}")))
      (flet ((operate (connection keyed text)
               ;; an operation as ADR 0018 has it: the look, the effect, the store
               (with-write-transaction (connection)
                 (multiple-value-bind (outcome) (recheck-request connection keyed +records-then+)
                   (when (eq :first-use outcome)
                     (execute! connection "INSERT INTO things (label) VALUES (?)" text)
                     (store-response! connection keyed +records-then+ (response-of text)))
                   outcome))))
        ;; all three are at the gate before any commits
        (is equal '(:first-use nil) (look one keyed +records-then+))
        (is equal '(:first-use nil) (look two keyed +records-then+))
        (is equal '(:first-use nil) (look two different +records-then+))
        (is eq :first-use (operate two keyed "winner"))
        (is eq :replay (operate one keyed "loser"))
        (is eq :idempotency-key-reused (operate one different "loser"))
        (is equal '(("winner")) (query-rows one "SELECT label FROM things"))
        (is = 1 (record-count one))
        (is equal '(:replay "winner") (look one keyed +records-then+))))))

(define-test a-second-first-use-cannot-enter-while-the-first-is-open-and-then-finds-its-record
  ;; one thread and no clock: the second does not wait out its busy timeout, so the
  ;; refusal itself shows that it tried while the first held its transaction
  ;; (the role of a probe is the one whose timeout may be lowered)
  (with-connections (one (two :probe))
    (set-connection-busy-timeout! two 1)
    (let ((keyed (keyed-of)) (entered? nil))
      (flet ((second-use ()
               (handler-case
                   (with-write-transaction (two)
                     (setf entered? t)
                     (values (recheck-request two keyed +records-then+)))
                 (database-busy () :busy))))
        (with-write-transaction (one)
          (is eq :first-use (values (recheck-request one keyed +records-then+)))
          (is eq :busy (second-use))
          (store-response! one keyed +records-then+ (response-of "first"))
          ;; written and not committed: the gate does not see it, and nobody enters
          (is equal '(:first-use nil) (look two keyed +records-then+))
          (is eq :busy (second-use))
          (false entered?))
        (is eq :replay (second-use))
        (true entered?)))))

(define-test a-record-goes-back-with-its-transaction
  (with-connections (connection)
    (handler-case
        (with-write-transaction (connection)
          (store-response! connection (keyed-of) +records-then+ (response-of "x"))
          (is eq :replay (values (recheck-request connection (keyed-of) +records-then+)))
          (error 'record-already-stored))
      (record-already-stored () nil))
    (is equal '(:first-use nil) (look connection (keyed-of) +records-then+))))

;;; Removal

(defun keys-left (connection)
  (mapcar #'first (query-rows connection "SELECT idempotency_key FROM idempotency_records ORDER BY 1")))

(define-test the-cleanup-is-bounded-counts-and-keeps-what-is-inside-the-window
  (with-connections (connection)
    (let ((now (+ +records-then+ +records-day+)))
      ;; a to e expired, a the youngest of them (exactly 24 hours); f a moment younger
      (dolist (row '(("a" 0) ("b" -1) ("c" -2) ("d" -3) ("e" -4) ("f" 1)))
        (destructuring-bind (key offset) row
          (store! connection
                  (keyed-of :name (name-of :key key :subject (format nil "s-~A" key)))
                  (+ +records-then+ offset))))
      (flet ((clean (limit)
               (with-write-transaction (connection)
                 (remove-expired-records! connection now limit))))
        (is = 2 (clean 2))
        ;; the oldest go first, whoever's they are
        (is equal '("a" "b" "c" "f") (keys-left connection))
        (is = 3 (clean 3))
        (is equal '("f") (keys-left connection))
        (is = 0 (clean 3))
        (is equal '("f") (keys-left connection))
        (is = 0 (clean (1- (expt 2 63))))
        (dolist (limit (list 0 -1 nil 1.5 (expt 2 63) (expt 2 80)))
          (fail (clean limit) type-error))))))

(define-test the-delete-of-a-subject-leaves-every-other
  (with-connections (connection)
    (dolist (row '(("s-1" "a" 0) ("s-1" "b" -86400000) ("s-10" "c" 0) ("S-1" "d" 0)))
      (destructuring-bind (subject key offset) row
        (store! connection (keyed-of :name (name-of :subject subject :key key))
                (+ +records-then+ offset))))
    (flet ((purge (subject)
             (with-write-transaction (connection)
               (delete-subject-records! connection subject))))
      ;; whatever their age (IDM-02)
      (is = 2 (purge "s-1"))
      (is equal '("c" "d") (keys-left connection))
      (is = 0 (purge "s-1"))
      (is eq :subject (invalid-member (lambda () (purge ""))))
      (is eq :subject (invalid-member (lambda () (purge nil)))))))

(define-test the-delete-of-a-subject-takes-its-text-as-it-is
  (with-connections (connection)
    (let ((plain '("a" "ab" "b")) (patterns '("*" "a*" "?" "[a]" "%" "_" "a%")))
      (dolist (subject (append plain patterns))
        (store! connection (keyed-of :name (name-of :subject subject)) +records-then+))
      (dolist (subject patterns)
        (is = 1 (with-write-transaction (connection)
                  (delete-subject-records! connection subject))
            "~A" subject)
        (false (member subject (record-subjects connection) :test #'equal) "~A" subject))
      (is equal plain (record-subjects connection)))))

(define-test the-subjects-that-hold-a-record-are-listed-once-in-order
  (with-connections (connection)
    (is equal '() (record-subjects connection))
    (dolist (row '(("s-2" "a" 0) ("s-1" "a" 0) ("s-2" "b" 0) ("s-1" "b" 0) ("s-1" "c" 0)
                   ;; expired long before any clock that runs this test
                   ("s-0" "a" -1767225600000)))
      (destructuring-bind (subject key offset) row
        (store! connection (keyed-of :name (name-of :subject subject :key key))
                (+ +records-then+ offset))))
    (let ((all '("s-0" "s-1" "s-2")))
      (is equal all (record-subjects connection))
      (is equal all (with-read-transaction (connection) (record-subjects connection)))
      (is equal all (with-write-transaction (connection) (record-subjects connection))))
    (is = 6 (record-count connection))
    (is eq :connection (invalid-member (lambda () (record-subjects nil))))))

(define-test the-delete-of-one-record-leaves-every-other
  (with-connections (connection)
    (let ((overrides '((:subject "s-2") (:method :put) (:path "/other") (:operation "o")
                       (:key "key-2"))))
      (store! connection (keyed-of) +records-then+)
      (dolist (override overrides)
        (store! connection (keyed-of :name (apply #'name-of override)) +records-then+))
      (flet ((drop (name)
               (with-write-transaction (connection) (delete-record! connection name))))
        (is eq t (drop (name-of)))
        (is = (length overrides) (record-count connection))
        (is eq nil (drop (name-of)))
        (is equal '(:first-use nil) (look connection (keyed-of) +records-then+))
        (dolist (override overrides)
          (is equal '(:replay "first")
              (look connection (keyed-of :name (apply #'name-of override)) +records-then+)
              "~S" override))))))

(define-test the-exported-functions-check-their-arguments
  (with-connections (connection)
    (with-write-transaction (connection)
      (fail (look-up-request connection (keyed-of) 0.5) type-error)
      (fail (recheck-request connection (keyed-of) nil) type-error)
      (fail (store-response! connection (keyed-of) nil (response-of "x")) type-error)
      (fail (remove-expired-records! connection nil 1) type-error))))

(define-test a-value-in-the-place-of-the-connection-is-in-no-report
  ;; as exchanged arguments put it there
  (with-connections (connection)
    (with-write-transaction (connection)
      (dolist (call (list (lambda () (look-up-request "SECRETKEY" connection 0))
                          (lambda () (recheck-request "SECRETKEY" connection 0))
                          (lambda () (store-response! "SECRETKEY" connection 0 (response-of "x")))
                          (lambda () (record-subjects "SECRETKEY"))
                          (lambda () (remove-expired-records! "SECRETKEY" 0 connection))
                          (lambda () (delete-subject-records! "SECRETKEY" connection))
                          (lambda () (delete-record! "SECRETKEY" connection))))
        (is eq :connection (invalid-member call))
        (let ((report (report-of call)))
          (true (plusp (length report)))
          (false (search "SECRETKEY" report)))))))

(define-test a-wrong-value-is-named-and-its-text-is-in-no-report
  (with-connections (connection)
    (with-write-transaction (connection)
      (let ((octets (octets-of "SECRETKEY")))
        (dolist (secret (list "SECRETKEY" octets))
          (dolist (row (list (list :name (lambda () (make-keyed-request secret :body octets)))
                             (list :key (lambda () (name-of :key (list secret))))
                             (list :body (lambda () (make-keyed-request (name-of) :body "SECRETKEY")))
                             (list :body (lambda ()
                                           (make-stored-response 200 '() :media-type "a/b"
                                                                         :body "SECRETKEY")))
                             (list :request (lambda () (look-up-request connection secret 0)))
                             (list :request (lambda () (recheck-request connection secret 0)))
                             (list :request (lambda ()
                                              (store-response! connection secret 0
                                                               (response-of "x"))))
                             (list :response (lambda ()
                                               (store-response! connection (keyed-of) 0 secret)))
                             (list :subject (lambda ()
                                              (delete-subject-records! connection (list secret))))
                             (list :name (lambda () (delete-record! connection secret)))))
            (destructuring-bind (member call) row
              (is eq member (invalid-member call))
              (let ((report (report-of call)))
                (true (plusp (length report)))
                (false (search "SECRETKEY" report) "~A" member)
                ;; the octets of its first two letters, as a vector prints them
                (false (search "83 69" report) "~A" member)))))))))
