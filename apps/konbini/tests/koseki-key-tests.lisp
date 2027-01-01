(in-package #:konbini.app.tests)

;;;; The verifier-key generations at the start of the application (WP31; ADR 0012 AC 51), and the
;;;; operator command audit from the command line to its exit status (WP27; the verification plan,
;;;; "Read-only durable invariant verifier"). No test here makes a real hash. The helpers are prefixed
;;;; KSK-.

(defmacro with-ksk-secrets ((&rest secrets) &body body)
  "BODY while the references of the configuration resolve to SECRETS, (NAME . TEXT) forms, too."
  `(let ((*ks-secrets* (append (list ,@secrets) *ks-secrets*))) ,@body))

(defun ksk-call-with-directory (function)
  "CALL-WITH-SPINE-DIRECTORY with the one name that the tests of Koseki have in turn."
  (call-with-spine-directory function *ks-directory-name*))

(defun ksk-start (directory &optional pairs)
  "Start an application of KS-PROFILE on Koseki's migrated database in DIRECTORY, with PAIRS of the
configuration, and stop it. Four values: the state after the start, what it reported as its failures,
whether its port was still free, and its events about the verifier keys, (LEVEL CODE . FIELDS)."
  (multiple-value-bind (on-event events) (bz-events-recorder)
    (let* ((port (hc-free-port))
           (application (make-application (ks-profile) (ks-configuration directory port pairs)
                                          :listen-function (ct-listen-function)
                                          :on-event on-event))
           (state (start-application! application))
           (free? (ls-refused? port)))
      (stop-application! application)
      (values state (final-report-failures (application-final-report application)) free?
              (remove-if-not (lambda (event) (search "verifier" (second event)))
                             (funcall events))))))

(defun ksk-migrate! (directory)
  (ctf-migrate! directory "koseki" (konbini.service.koseki:koseki-registry)))

(define-test a-start-that-would-lose-a-needed-key-is-refused-before-the-port-opens
  ;; KEY-04, premature. A setup token of the generation t9 depends on a key that the configuration
  ;; does not have. ADR 0012 AC 51: "without binding the listener or disclosing a secret reference".
  ;; WATCHED: the check moved to START-SERVICE!, which reports start_failed
  (ksk-call-with-directory
   (lambda (directory)
     (let ((path (ksk-migrate! directory))
           (now (* 1000 (- (get-universal-time) 2208988800))))
       (kss-execute! path "INSERT INTO accounts VALUES (?, 'hana', 'Hana', 'active', 1, 1, 1)"
                     +ks-subject+)
       (kss-execute! path
                     "INSERT INTO password_setup_tokens (id, subject, verifier, generation, issued_at_ms, expires_at_ms) VALUES (?, ?, zeroblob(32), 't9', ?, ?)"
                     +ks-session+ +ks-subject+ now (+ now 86400000))
       (kc-without-hashing
         (is equal '(:stopped (("koseki" . "preflight_failed")) t
                     ((:error "verifier_generation_in_use" "service" "koseki" "purpose" "token"
                       "generation" "t9" "sessions" 0 "api_tokens" 0 "setup_tokens" 1
                       "keys" "koseki.token-verifier-key-label,koseki.token-verifier-previous-key-ref,koseki.token-verifier-previous-key-label")))
             (multiple-value-list (ksk-start directory)))
         (is equal '() (ks-rows path "SELECT * FROM verifier_key_generations"))
         ;; what the event asks for
         (with-ksk-secrets ((cons "KS_OLD_KEY" (make-string 64 :initial-element #\c)))
           (multiple-value-bind (state failures)
               (ksk-start directory '(("koseki.token-verifier-previous-key-ref" . "env:KS_OLD_KEY")
                                      ("koseki.token-verifier-previous-key-label" . "t9")))
             (is eq :running state)
             (is equal '() failures))))))))

(define-test a-start-with-keys-that-do-not-go-together-names-the-configuration-keys
  ;; ADR 0004. The final report says preflight_failed alone, so the event is all that an operator has.
  ;; WATCHED: the event left out
  (ksk-call-with-directory
   (lambda (directory)
     (ksk-migrate! directory)
     (with-ksk-secrets ((cons "KS_COPY" (make-string 64 :initial-element #\a)))
       (dolist (row '(("incomplete_previous" "koseki.session-verifier-previous-key-ref"
                       ("koseki.session-verifier-previous-key-label" . "s0"))
                      ("same_label" "koseki.token-verifier-key-label,koseki.token-verifier-previous-key-label"
                       ("koseki.token-verifier-previous-key-label" . "t1")
                       ("koseki.token-verifier-previous-key-ref" . "env:KS_COPY"))
                      ;; another reference to the octets of the session key
                      ("same_key" "koseki.session-verifier-key-ref,koseki.token-verifier-previous-key-ref"
                       ("koseki.token-verifier-previous-key-label" . "t0")
                       ("koseki.token-verifier-previous-key-ref" . "env:KS_COPY"))))
         (destructuring-bind (reason keys . pairs) row
           (is equal `(:stopped (("koseki" . "preflight_failed")) t
                       ((:error "verifier_keys_refused" "service" "koseki" "reason" ,reason
                         "keys" ,keys)))
               (multiple-value-list (ksk-start directory pairs)) "~A" reason)))))))

(defun ksk-add-old-token! (path)
  "Put an account and an API token of the generation t0, whose key is 32 times the octet 204, into the
database at PATH, and return the headers of a request that presents it."
  (flet ((key (label octet)
           (konbini.service.koseki:make-verifier-key
            label (make-array 32 :element-type '(unsigned-byte 8) :initial-element octet))))
    (let ((credential (konbini.service.koseki:make-credential
                       :api-token +ks-session+
                       (make-array 32 :element-type '(unsigned-byte 8) :initial-element 7))))
      (multiple-value-bind (verifier generation)
          (konbini.service.koseki:make-verifier
           (konbini.service.koseki:make-verifier-keys :session (key "s0" 1) :token (key "t0" 204))
           credential)
        (kss-execute! path "INSERT INTO accounts VALUES (?, 'hana', 'Hana', 'active', 1, 1, 1)"
                      +ks-subject+)
        (kss-execute! path
                      "INSERT INTO api_tokens (id, subject, verifier, generation, issued_at_ms) VALUES (?, ?, ?, ?, 1)"
                      +ks-session+ +ks-subject+ verifier generation))
      (ks-bearer-headers (konbini.service.koseki:credential-text credential)))))

(define-test a-token-outlives-a-rotation-and-not-a-key-replaced-under-its-label
  ;; KEY-02, and what the warning of the owner's answer 8A is about: the token was issued under t0,
  ;; which is now the previous generation.
  ;; WATCHED: the previous generation not accepted
  (kc-without-hashing
    (ksk-call-with-directory
     (lambda (directory)
       (let* ((path (ksk-migrate! directory))
              (headers (ksk-add-old-token! path)))
         (flet ((answer (digit)
                  "The status of a request, and the warnings of the start."
                  (multiple-value-bind (on-event events) (bz-events-recorder)
                    (with-ksk-secrets ((cons "KS_OLD_KEY" (make-string 64 :initial-element digit)))
                      (ct-call-with-served-application
                       (ks-profile)
                       (lambda (port)
                         (ks-configuration
                          directory port
                          '(("koseki.token-verifier-previous-key-ref" . "env:KS_OLD_KEY")
                            ("koseki.token-verifier-previous-key-label" . "t0"))))
                       (lambda (application port)
                         (declare (ignore application))
                         (list (values (apply #'au-send port :get "/api/v1/vault/caller" headers))
                               (bz-events-of events "verifier_key_replaced")))
                       :authenticator nil :on-event on-event)))))
           (is equal '(200 ()) (answer #\c))
           (is equal '(401 ((:warn "verifier_key_replaced" "service" "koseki" "purpose" "token"
                             "generation" "t0")))
               (answer #\d))))))))

;; API tokens may have no expiry, so waiting does not help the operator: the way out is this one
(define-test a-key-that-a-token-without-an-expiry-needs-is-let-go-once-the-token-is-revoked
  ;; KEY-04. An administrator revokes the token while the key is configured once more. WATCHED: a
  ;; token without an expiry not counted; a revoked one still counted
  (kc-without-hashing
    (ksk-call-with-directory
     (lambda (directory)
       (let ((path (ksk-migrate! directory)))
         (ksk-add-old-token! path)
         (is equal '(:stopped (("koseki" . "preflight_failed")) t
                     ((:error "verifier_generation_in_use" "service" "koseki" "purpose" "token"
                       "generation" "t0" "sessions" 0 "api_tokens" 1 "setup_tokens" 0
                       "keys" "koseki.token-verifier-key-label,koseki.token-verifier-previous-key-ref,koseki.token-verifier-previous-key-label")))
             (multiple-value-list (ksk-start directory)))
         (with-ksk-secrets ((cons "KS_OLD_KEY" (make-string 64 :initial-element #\c)))
           (ct-call-with-served-application
            (ks-profile)
            (lambda (port)
              (ks-configuration directory port
                                '(("koseki.token-verifier-previous-key-ref" . "env:KS_OLD_KEY")
                                  ("koseki.token-verifier-previous-key-label" . "t0"))))
            (lambda (application port)
              (declare (ignore application))
              (is eql 204 (ks-request port :delete
                                      (format nil "~A/api-tokens/~A" (ksa-subject +ks-subject+)
                                              +ks-session+)
                                      :headers (ks-token-headers +ksi-ren+ :admin? t))))))
         (multiple-value-bind (state failures) (ksk-start directory)
           (is eq :running state)
           (is equal '() failures)))))))

;;; audit

(defun ksk-audit (directory &rest options)
  "SC-RUN of audit with OPTIONS. It takes no lock: taking one fails the test."
  (sc-run (cons "audit" options) (kc-entries directory)
          :factory #'ks-profile :lock-function #'op-no-lock))

(defun ksk-shown (lines)
  "LINES, JSON events, each without its time."
  (mapcar (lambda (line) (subseq line (or (search "\"level\":" line) 0))) lines))

(defun ksk-summary (violations warnings)
  (format nil "\"level\":\"info\",\"event\":\"audit_completed\",\"service\":\"koseki\",\"checks\":~D,\"violations\":~D,\"warnings\":~D}"
          (length konbini.service.koseki:*koseki-invariants*) violations warnings))

(defun ksk-failure (reason)
  "The last line of a refused audit. REASON is the text from the reason to the end."
  (format nil "\"level\":\"error\",\"event\":\"command_failed\",\"command\":\"audit\",\"service\":\"koseki\",\"reason\":~A}"
          reason))

(defparameter *ksk-warning*
  "\"level\":\"warn\",\"event\":\"invariant_warning\",\"service\":\"koseki\",\"invariant\":\"no-active-admin\",\"count\":1}")

(defun ksk-plant-violation! (path)
  "An audit event of a kind that nobody knows: the column has no CHECK on its words."
  (kss-execute! path "INSERT INTO audit_events VALUES (?, 'canary-kind', 'succeeded', ?, NULL, NULL, NULL, 1)"
                +ks-session+ +ks-subject+))

(defparameter *ksk-violation*
  (format nil "\"level\":\"error\",\"event\":\"invariant_violated\",\"service\":\"koseki\",\"invariant\":\"event-kind-known\",\"count\":1,\"subjects\":\"~A\"}"
          +ks-session+))

(define-test audit-ends-with-0-without-a-violation-and-with-1-with-one
  ;; the plan's question 2, answer A. WATCHED: the summary logged before the checks
  (ksk-call-with-directory
   (lambda (directory)
     (let ((path (ksk-migrate! directory)))
       (flet ((audit ()
                (multiple-value-bind (status lines err) (ksk-audit directory)
                  (is equal "" err)
                  (kc-check-silent (format nil "~{~A~}" lines))
                  (list status (ksk-shown lines)))))
         (is equal (list 0 (list (ksk-summary 0 0))) (audit))
         (kss-execute! path "INSERT INTO accounts VALUES (?, 'hana', 'Canary', 'active', 1, 1, 1)"
                       +ks-subject+)
         (is equal (list 0 (list *ksk-warning* (ksk-summary 0 1))) (audit))
         (ksk-plant-violation! path)
         (let ((rows (kc-rows directory)))
           (is equal (list 1 (list *ksk-violation* *ksk-warning* (ksk-summary 1 1)
                                   (ksk-failure "\"invariants_violated\"")))
               (audit))
           (is equal rows (kc-rows directory))))))))

(define-test audit-of-a-database-that-cannot-be-judged-is-one-line-and-status-1
  ;; WATCHED: the command declared :writes? t, which takes the lock first
  (ksk-call-with-directory
   (lambda (directory)
     (let ((registry (konbini.service.koseki:koseki-registry)))
       (flet ((check (reason)
                (multiple-value-bind (status lines err) (ksk-audit directory)
                  (is = 1 status "~A" reason)
                  (is equal "" err "~A" reason)
                  (is equal (list (ksk-failure reason)) (ksk-shown lines))))
              (migrate! (migrations)
                (ctf-migrate! directory "koseki"
                              (konbini.lib.sqlite:make-registry "koseki" migrations))))
         (check "\"database_not_migrated\",\"detail\":\"fresh\"")
         (false (probe-file (kc-path directory)))
         (migrate! (butlast (konbini.lib.sqlite:registry-migrations registry)))
         (check "\"database_not_migrated\",\"detail\":\"pending\"")
         (let ((statements '("CREATE TABLE later (id TEXT) STRICT")))
           (migrate! (append (konbini.lib.sqlite:registry-migrations registry)
                             (list (konbini.lib.sqlite:make-migration
                                    "0011-later" statements
                                    (konbini.lib.sqlite:compute-migration-digest
                                     "0011-later" statements))))))
         (check "\"migration_history_mismatch\",\"detail\":\"unknown_id\""))))))

(defun ksk-damage-page! (path text)
  "Fill each page of the database at PATH that holds TEXT, but the first, with the octet 255."
  (let ((octets (copy-seq (op-octets path)))
        (wanted (sb-ext:string-to-octets text :external-format :ascii)))
    (serapeum:nlet next ((page 1))
      (let ((start (* 4096 page)))
        (when (< start (length octets))
          (when (search wanted octets :start2 start :end2 (+ start 4096))
            (fill octets 255 :start start :end (+ start 4096)))
          (next (1+ page)))))
    (op-write-octets! path octets)))

(define-test audit-of-a-damaged-database-ends-with-status-1-and-no-summary
  ;; WATCHED: a database error handled in the command
  (ksk-call-with-directory
   (lambda (directory)
     (let ((path (ksk-migrate! directory)))
       (kss-execute! path "INSERT INTO accounts VALUES (?, 'canary-login', 'Hana', 'active', 1, 1, 1)"
                     +ks-subject+)
       (flet ((check (reason)
                (multiple-value-bind (status lines err) (ksk-audit directory)
                  (is = 1 status)
                  (is equal "" err)
                  (is equal (list (ksk-failure reason)) (ksk-shown lines)))))
         ;; one page of the table of accounts: the file opens, and the history reads
         (ksk-damage-page! path "canary-login")
         (check "\"database_error\",\"condition\":\"DATABASE-STATEMENT-FAILED\"")
         (op-damage-main! path :header)
         (check "\"database_unavailable\",\"detail\":\"not_a_database\""))))))

(define-test audit-takes-no-option
  ;; WATCHED: an option in the specification
  (multiple-value-bind (status out err action) (sc-parse #'ks-profile "audit" "--repair")
    (is = 2 status)
    (is equal "" out)
    (true (plusp (length err)))
    (is eq nil action))
  ;; its line of the help has the name alone
  (true (search (format nil "~%  audit~%") (nth-value 1 (sc-parse #'ks-profile "--help")))))

(define-test audit-runs-beside-a-started-application-and-takes-no-lock
  ;; ADR 0005, "Operator command lock": a command that writes nothing needs none.
  ;; WATCHED: the command declared :writes? t
  (kc-without-hashing
    (ks-call-with-application
     (lambda (application port events path)
       (declare (ignore application events))
       (let ((directory (directory-namestring path)))
         (multiple-value-bind (status lines) (ksk-audit directory)
           (is = 0 status)
           (is equal (list (ksk-summary 0 0)) (ksk-shown lines)))
         ;; and while another connection holds the write lock
         (let ((writer (konbini.lib.sqlite:open-connection! path :worker)))
           (unwind-protect
                (konbini.lib.sqlite:with-write-transaction (writer)
                  (konbini.lib.sqlite:execute!
                   writer "INSERT INTO accounts VALUES (?, 'hana', 'Hana', 'active', 1, 1, 1)"
                   +ks-subject+)
                  (multiple-value-bind (status lines) (ksk-audit directory)
                    (is = 0 status)
                    ;; what is not committed is not seen
                    (is equal (list (ksk-summary 0 0)) (ksk-shown lines))))
             (konbini.lib.sqlite:close-connection! writer))))
       (is eql 200 (au-send port :get "/health/ready"))))))
