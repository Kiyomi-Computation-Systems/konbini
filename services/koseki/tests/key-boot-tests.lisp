(in-package #:konbini.service.koseki.tests)

;;;; The boots of KEY-01 to KEY-04 on one database, through PREFLIGHT-SERVICE! and START-SERVICE!. The
;;;; helpers are prefixed BOOT-.

(defparameter *boot-keys*
  '(("s1" . #\1) ("s2" . #\5) ("s3" . #\3) ("t1" . #\a) ("t2" . #\b) ("t3" . #\c))
  "Each label of these tests and the digit that its key has 64 times. Not 2: the octet of two of them
is a quotation mark, which a canary may not hold.")

(defun boot-secret (label digit)
  "The handle of the key of LABEL: 64 times DIGIT, or its digit of *BOOT-KEYS* when that is NIL."
  (secret (make-string 64 :initial-element
                       (or digit (cdr (assoc label *boot-keys* :test #'string=))))))

(defun boot-settings (purpose generations)
  "The settings of PURPOSE, \"session\" or \"token\", for GENERATIONS: one label or two, the current
one first, each a text or (LABEL . DIGIT)."
  (alexandria:mappend
   (lambda (generation end)
     (destructuring-bind (label . digit) (alexandria:ensure-cons generation)
       (list (cons (format nil "~A-verifier-~Akey-label" purpose end) label)
             (cons (format nil "~A-verifier-~Akey-ref" purpose end) (boot-secret label digit)))))
   generations '("" "previous-")))

(defun boot-service (path &key (session '("s1")) (token '("t1")) (now +store-now+)
                            (recorder (make-log-recorder)))
  "A service on PATH at the time NOW that accepts the generations SESSION and TOKEN, as BOOT-SETTINGS
takes them, and logs to RECORDER."
  (service-of (slice-for path :settings (append (boot-settings "session" session)
                                                (boot-settings "token" token)))
              :wall-clock (constantly now) :log-event (recorder-function recorder)))

(defun boot-events (recorder)
  "(CODE LEVEL . FIELDS) of each event of RECORDER about the verifier keys. The accounts of these tests
have no administrator, of which a start warns too."
  (mapcar (lambda (event) (list* (event-code event) (event-level event) (event-fields event)))
          (remove "no_active_admin" (recorded-events recorder)
                  :key #'event-code :test #'string=)))

(defun boot! (path &rest options)
  "Preflight BOOT-SERVICE of PATH and OPTIONS and, when that is not refused, start and stop it. Two
values: :STARTED, or the lost uses as GENERATION-FACTS; and BOOT-EVENTS."
  (let* ((recorder (make-log-recorder))
         (service (apply #'boot-service path :recorder recorder options)))
    (values (handler-case (progn (preflight-service! service (open-context))
                                 (with-started-service (started ledger service) :started))
              (verifier-generation-in-use (condition)
                (mapcar #'generation-facts (verifier-generation-in-use-uses condition))))
            (boot-events recorder))))

(defun boot-rows (path)
  "(PURPOSE GENERATION ACCEPTED-AT) of each stored generation."
  (with-connection (connection path)
    (query-rows connection "SELECT purpose, generation, accepted_at_ms FROM verifier_key_generations ORDER BY purpose, generation")))

(defun boot-audited (path)
  "Every audit event, as STORE-AUDIT-ROWS gives them."
  (with-connection (connection path) (store-audit-rows connection)))

(defun boot-changed (purpose added removed)
  "The event of a change, as BOOT-EVENTS gives it."
  `("verifier_generations_changed" :info ("purpose" . ,purpose) ("added" . ,added)
                                   ("removed" . ,removed)))

(defun boot-audit-row (now)
  "The audit event of a change at NOW: about nobody, by nobody (the owner's answer 7C)."
  (list "verifier_key_changed" "succeeded" nil nil nil nil now))

;;; The refusal

(define-test a-token-key-that-a-setup-token-depends-on-cannot-be-dropped
  ;; KEY-04, premature; ADR 0012 AC 51.
  ;; WATCHED: the setup tokens left out of the count; a lost generation not refused
  (with-database (path)
    (is eq :started (boot! path :token '("t2")))
    (with-connection (connection path)
      (store-account! connection)
      (store-setup-token! connection (store-keys) (store-token-credential :setup-token)))
    (let* ((service (boot-service path :token '("t3")))
           (condition (handler-case (progn (preflight-service! service (open-context)) nil)
                        (verifier-generation-in-use (condition) condition))))
      (true condition "the start was not refused")
      (is equal '((:token "t2" 0 0 1))
          (and condition
               (mapcar #'generation-facts (verifier-generation-in-use-uses condition))))
      ;; the keys that could accept it again, of the lost purpose alone
      (is equal '("koseki.token-verifier-key-label" "koseki.token-verifier-previous-key-ref"
                  "koseki.token-verifier-previous-key-label")
          (and condition (verifier-generation-in-use-names condition))))))

(defun boot-check-kind (kind)
  "Every boot of the state model's matrix on one database, with an artifact of KIND, :SESSION,
:API-TOKEN or :SETUP-TOKEN, under the first generation of its key."
  (destructuring-bind (purpose first second third)
      (if (eq :session kind) '(:session "s1" "s2" "s3") '(:token "t1" "t2" "t3"))
    (let* ((word (if (eq :session kind) "session" "token"))
           (table (ecase kind
                    (:session "sessions")
                    (:api-token "api_tokens")
                    (:setup-token "password_setup_tokens")))
           (use (list (list purpose first (if (eq :session kind) 1 0) (if (eq :api-token kind) 1 0)
                            (if (eq :setup-token kind) 1 0))))
           (now +store-now+))
      (with-database (path)
        (labels ((at (step) (+ now step))
                 (boot-at! (step &rest labels)
                   (multiple-value-list (boot! path purpose labels :now (at step))))
                 (rows () (remove word (boot-rows path) :key #'first :test-not #'string=))
                 (refused? (step &rest labels)
                   (let ((rows (boot-rows path))
                         (audited (boot-audited path)))
                     (destructuring-bind (outcome events) (apply #'boot-at! step labels)
                       (is equal use outcome "~A ~S" kind labels)
                       (is equal '("verifier_generation_in_use") (mapcar #'first events)))
                     (is equal rows (boot-rows path) "a refused preflight wrote")
                     (is equal audited (boot-audited path) "a refused preflight wrote"))))
          ;; KEY-01
          (is equal (list :started (list (boot-changed "session" "s1" "")
                                         (boot-changed "token" "t1" "")))
              (boot-at! 0 first))
          (with-connection (connection path)
            (store-account! connection)
            (generation-plant! connection kind 1 first))
          ;; an ordinary restart
          (is equal '(:started ()) (boot-at! 1 first))
          (is equal (list (list word first (at 0))) (rows))
          (is equal '() (boot-audited path) "the first generations are no change")
          ;; a new current key without the old one as previous
          (refused? 2 second)
          ;; KEY-02
          (is equal (list :started (list (boot-changed word second ""))) (boot-at! 3 second first))
          (is equal (list (list word first (at 0)) (list word second (at 3))) (rows))
          (is equal (list (boot-audit-row (at 3))) (boot-audited path))
          (is equal '(:started ()) (boot-at! 4 second first))
          ;; the rotation taken back: both are still accepted
          (is equal '(:started ()) (boot-at! 5 first second))
          ;; a retirement and a second rotation, while the artifact stands
          (refused? 6 second)
          (refused? 7 third second)
          ;; KEY-03, KEY-02: it stands no more
          (with-connection (connection path)
            (execute! connection (format nil "UPDATE ~A SET revoked_at_ms = 5" table)))
          (is equal (list :started (list (boot-changed word third first)))
              (boot-at! 8 third second))
          (is equal (list (list word second (at 3)) (list word third (at 8))) (rows))
          (is equal (list :started (list (boot-changed word "" second))) (boot-at! 9 third))
          (is equal (list (list word third (at 8))) (rows))
          (is equal (mapcar #'boot-audit-row (list (at 3) (at 8) (at 9))) (boot-audited path)))))))

(define-test the-boots-of-the-session-key-on-one-database
  ;; WATCHED: a lost generation not refused; an audit event for the first generations; the rows that
  ;; stay rewritten; the removed row kept
  (boot-check-kind :session))

(define-test the-boots-of-the-token-key-on-one-database
  (boot-check-kind :api-token)
  (boot-check-kind :setup-token))

(define-test an-expired-artifact-lets-its-generation-go-and-one-without-an-expiry-never-does
  ;; the lifetimes are the configured ones: 30 days, 7 days idle.
  ;; WATCHED: the two lifetimes in the wrong order
  (with-database (path)
    (let* ((day 86400000)
           (century (* 100 366 day)))
      (boot! path)
      (with-connection (connection path)
        (store-account! connection)
        (generation-plant! connection :session 1 "s1" :last-used-at (+ +store-now+ (* 24 day)))
        (generation-plant! connection :setup-token 2 "t1"))
      (is equal '((:session "s1" 1 0 0))
          (boot! path :session '("s2") :now (+ +store-now+ (* 30 day) -1)))
      (is equal '((:token "t1" 0 0 1)) (boot! path :token '("t2") :now (+ +store-now+ day -1)))
      (is eq :started (boot! path :session '("s2") :token '("t2") :now (+ +store-now+ (* 30 day))))
      (with-connection (connection path)
        (generation-plant! connection :api-token 3 "t2"))
      (is equal '((:token "t2" 0 1 0)) (boot! path :session '("s2") :token '("t3")
                                                   :now (+ +store-now+ century))))))

(define-test each-lost-generation-is-one-event-with-its-counts-and-the-keys-to-set
  ;; the state model, KEY-04: "names safe configuration keys, the generation label, and the count of
  ;; dependent artifacts by kind". WATCHED: the first lost generation alone
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection)
      (dolist (artifact '((:session 1 "s9") (:session 2 "s9") (:api-token 3 "t9")
                          (:setup-token 4 "t9") (:api-token 5 "t9") (:api-token 6 "t8")))
        (apply #'generation-plant! connection artifact)))
    (flet ((event (purpose generation sessions api-tokens setup-tokens)
             `("verifier_generation_in_use" :error
               ("purpose" . ,purpose) ("generation" . ,generation) ("sessions" . ,sessions)
               ("api_tokens" . ,api-tokens) ("setup_tokens" . ,setup-tokens)
               ("keys" . ,(format nil "koseki.~A-verifier-key-label,koseki.~:*~A-verifier-previous-key-ref,koseki.~:*~A-verifier-previous-key-label"
                                  purpose)))))
      (multiple-value-bind (lost events) (boot! path)
        (is equal '((:session "s9" 2 0 0) (:token "t8" 0 1 0) (:token "t9" 0 2 1)) lost)
        (is equal (list (event "session" "s9" 2 0 0) (event "token" "t8" 0 1 0)
                        (event "token" "t9" 0 2 1))
            events)))))

(define-test a-damaged-label-is-refused-and-not-shown
  ;; a row that no code wrote. WATCHED: the label logged as it stands
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection)
      (generation-plant! connection :session 1 "Canary label"))
    (let* ((recorder (make-log-recorder))
           (service (boot-service path :recorder recorder))
           (condition (handler-case (progn (preflight-service! service (open-context)) nil)
                        (verifier-generation-in-use (condition) condition))))
      (is equal '("invalid")
          (mapcar (lambda (event) (cdr (assoc "generation" (event-fields event) :test #'string=)))
                  (recorded-events recorder)))
      (false (search "canary" (format nil "~A ~:*~S" condition) :test #'char-equal)))
    ;; and one that was accepted, by its row, and is accepted no more
    (with-connection (connection path)
      (execute! connection "DELETE FROM sessions")
      (execute! connection "INSERT INTO verifier_key_generations VALUES ('session', 'Canary label', zeroblob(32), 1)"))
    (is equal (list (boot-changed "session" "s1" "invalid") (boot-changed "token" "t1" ""))
        (nth-value 1 (boot! path)))
    (is equal '("s1" "t1") (mapcar #'second (boot-rows path)))))

;;; The refusal of keys that do not go together

(define-test each-refusal-of-the-keys-is-one-event-that-names-the-configuration-keys
  ;; ADR 0004: "names the configuration keys"; the application says preflight_failed and no more.
  ;; WATCHED: the event left out
  (dolist (row `(("incomplete_previous" "koseki.session-verifier-previous-key-ref"
                  (("session-verifier-previous-key-label" . "s1")))
                 ("incomplete_previous" "koseki.token-verifier-previous-key-label"
                  (("token-verifier-previous-key-ref" . ,(boot-secret "t1" nil))))
                 ("same_label" "koseki.token-verifier-key-label,koseki.token-verifier-previous-key-label"
                  ,(boot-settings "token" '("t1" ("t1" . #\d))))
                 ("same_key" "koseki.session-verifier-key-ref,koseki.token-verifier-key-ref"
                  ,(append (boot-settings "session" '("s1")) (boot-settings "token" '(("t1" . #\1)))))))
    (destructuring-bind (reason keys settings) row
      (with-database (path)
        (let ((recorder (make-log-recorder)))
          (fail (preflight-service! (service-of (slice-for path :settings settings)
                                                :log-event (recorder-function recorder))
                                    (open-context))
              'verifier-keys-invalid)
          (is equal `(("verifier_keys_refused" :error ("reason" . ,reason) ("keys" . ,keys)))
              (boot-events recorder)))))))

;;; What a start writes

(defun boot-call-counting-writes (function)
  "Call FUNCTION and return how many write transactions were begun meanwhile."
  (let ((count (list 0)))
    (sb-int:encapsulate 'konbini.lib.sqlite:call-with-write-transaction 'boot-writes
                        (lambda (next &rest arguments)
                          (sb-ext:atomic-incf (car count))
                          (apply next arguments)))
    (unwind-protect (funcall function)
      (sb-int:unencapsulate 'konbini.lib.sqlite:call-with-write-transaction 'boot-writes))
    (car count)))

(define-test an-ordinary-restart-writes-nothing-about-the-keys
  ;; "an ordinary restart changes nothing" (the state model).
  ;; WATCHED: the write transaction opened first
  (with-database (path)
    (let ((expected `(("session" "s1" ,+store-now+) ("token" "t1" ,+store-now+))))
      (is = 1 (boot-call-counting-writes (lambda () (boot! path))))
      (is equal expected (boot-rows path))
      (is = 0 (boot-call-counting-writes (lambda () (boot! path :now (1+ +store-now+)))))
      (is equal expected (boot-rows path)))))

(define-test a-key-replaced-under-its-label-warns-once-for-each-change
  ;; The owner's answer 8A. The start goes on, though a session depends on the label.
  ;; WATCHED: the digest not compared; the new digest not stored
  (with-database (path)
    (boot! path)
    (with-connection (connection path)
      (store-account! connection)
      (generation-plant! connection :session 1 "s1"))
    (let ((expected (list :started
                          (list (boot-changed "session" "" "")
                                '("verifier_key_replaced" :warn ("purpose" . "session")
                                  ("generation" . "s1"))))))
      (flet ((boot-with (step key)
               (multiple-value-list (boot! path :session (list key) :now (+ +store-now+ step)))))
        (is equal expected (boot-with 1 '("s1" . #\4)))
        (is equal `(("session" "s1" ,(+ +store-now+ 1)) ("token" "t1" ,+store-now+))
            (boot-rows path))
        (is equal '(:started ()) (boot-with 2 '("s1" . #\4)))
        ;; the old key put back
        (is equal expected (boot-with 3 "s1"))
        (is equal '(:started ()) (boot-with 4 "s1")))
      (is equal (mapcar #'boot-audit-row (list (+ +store-now+ 1) (+ +store-now+ 3)))
          (boot-audited path)))))

(define-test a-change-of-both-purposes-is-two-events
  ;; WATCHED: one audit event for a start
  (with-database (path)
    (boot! path)
    (is equal (list (boot-changed "session" "s2" "s1") (boot-changed "token" "t2" "t1"))
        (nth-value 1 (boot! path :session '("s2") :token '("t2") :now 7)))
    (is equal (list (boot-audit-row 7) (boot-audit-row 7)) (boot-audited path))
    (is equal '() (remove "no-active-admin" (verify-invariants path)
                          :key #'finding-name :test #'string=))))

(define-test a-change-that-cannot-be-audited-is-not-made-and-not-logged
  ;; WATCHED: the event in a transaction of its own
  (with-database (path)
    (boot! path)
    (let ((rows (boot-rows path))
          (recorder (make-log-recorder))
          (ledger (make-handle-ledger)))
      (sb-int:encapsulate 'append-audit-event! 'boot-audit
                          (lambda (next &rest arguments)
                            (declare (ignore next arguments))
                            (error 'operation-aborted)))
      (let ((service (boot-service path :session '("s2") :recorder recorder)))
        (unwind-protect (fail (start! service (open-context) ledger) 'operation-aborted)
          (sb-int:unencapsulate 'append-audit-event! 'boot-audit))
        (stop-and-release! service ledger))
      (is equal rows (boot-rows path))
      (is equal '() (boot-events recorder))
      (is equal '() (boot-audited path)))))

(define-test the-log-follows-the-commit
  ;; WATCHED: the log inside the transaction
  (with-database (path)
    (let ((seen '()))
      (with-started-service
          (service ledger
                   (service-of (slice-for path)
                               :log-event (lambda (event)
                                            (push (list (event-code event)
                                                        (length (boot-rows path)))
                                                  seen)))))
      (is equal '(("verifier_generations_changed" 2) ("verifier_generations_changed" 2)) seen))))

;;; Secrets

(define-test no-key-is-in-a-column-an-event-or-a-condition
  ;; ADR 0004, and the state model's "never secret references". The keys are the canaries of
  ;; SLICE-FOR, and *BOOT-KEYS* in both their forms.
  ;; WATCHED: a plain SHA-256 of the key as its digest
  (let ((search (make-canary-search
                 (append (koseki-canaries)
                         (mapcar (lambda (entry)
                                   (make-canary (car entry)
                                                (make-string 64 :initial-element (cdr entry))))
                                 *boot-keys*)
                         (mapcar (lambda (entry)
                                   (make-canary (car entry)
                                                (credential-secret-of
                                                 (* 17 (digit-char-p (cdr entry) 16)))))
                                 *boot-keys*))))
        (recorder (make-log-recorder)))
    (with-database (path)
      (flet ((start-on (service)
               (preflight-service! service (open-context))
               (with-started-service (started ledger service)
                 (is equal '() (search-database search path)))))
        (start-on (service-of (slice-for path) :log-event (recorder-function recorder)))
        (start-on (boot-service path :session '("s2" "s1") :token '("t2" "t1") :recorder recorder))
        (start-on (boot-service path :session '("s2" "s1") :token '(("t2" . #\c) "t1")
                                     ;; another time: the entropy of each service is the same, and so
                                     ;; the identifiers of its events would be
                                     :now (1+ +store-now+) :recorder recorder)))
      (with-connection (connection path)
        (store-account! connection)
        (generation-plant! connection :session 1 "s1"))
      (let ((condition (handler-case
                           (progn (preflight-service! (boot-service path :session '("s3")
                                                                         :recorder recorder)
                                                      (open-context))
                                  nil)
                         (verifier-generation-in-use (condition) condition))))
        (true condition)
        (is equal '() (search-condition search condition)))
      (is equal '() (search-database search path))
      (is equal '("verifier_generation_in_use" "verifier_generations_changed" "verifier_key_replaced")
          (sort (remove-duplicates (mapcar #'first (boot-events recorder)) :test #'string=)
                #'string<))
      (is equal '() (search-log search recorder)))))
