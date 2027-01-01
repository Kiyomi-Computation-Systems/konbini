(in-package #:konbini.service.koseki.tests)

;;;; An argument given in the wrong place may be a password or a credential's text, so no report
;;;; may hold it. The helpers of this file are prefixed REDACTION-.

(defparameter *redaction-marker* "canary~~~wrong-place")

(defun redaction-silent (what function)
  "FUNCTION signals a TYPE-ERROR, and neither its report nor its printed form holds the marker."
  (let ((condition (handler-case (progn (funcall function) nil)
                     (type-error (condition) condition))))
    (true condition "~A was not refused" what)
    (when condition
      (false (search "canary" (princ-to-string condition)) "~A shows it" what)
      (false (search "canary" (prin1-to-string condition)) "~A shows it" what))))

(declaim (notinline redaction-opaque))
(defun redaction-opaque (value)
  "VALUE, of a type the compiler cannot see, so that it does not refuse a wrong argument itself."
  value)

(defmacro redaction-each (&body forms)
  "Assert REDACTION-SILENT of each of FORMS, in which M is the marker and W the marker where a
string would be accepted."
  `(let ((m (redaction-opaque (copy-seq *redaction-marker*)))
         (w (redaction-opaque (list (copy-seq *redaction-marker*)))))
     (declare (ignorable m w))
     ,@(mapcar (lambda (form) `(redaction-silent ',form (lambda () ,form))) forms)))

(defun redaction-credential ()
  (make-credential :session *credential-id* (credential-counting-secret)))

(defun redaction-keys ()
  (make-verifier-keys
   :session (make-verifier-key "s1" (credential-secret-of 1))
   :token (make-verifier-key "t1" (credential-secret-of 2))))

(define-test no-credential-function-shows-an-argument-in-the-wrong-place
  (redaction-each
    (make-credential m *credential-id* (credential-counting-secret))
    (make-credential :session m (credential-counting-secret))
    (make-credential :session *credential-id* m)
    (credential-kind m)
    (credential-id m)
    (credential-text m)
    (parse-credential m m)
    (parse-credential :session w)
    (csrf-token m)
    (csrf-token-matches? m m)
    (make-verifier m (redaction-credential))
    (make-verifier (redaction-keys) m)
    (verifier-matches? m (redaction-credential) "s1" nil)
    (verifier-matches? (redaction-keys) m "s1" nil)
    (verifier-matches? (redaction-keys) (redaction-credential) "s1" m)
    (accepted-generations m :session)
    (accepted-generations (redaction-keys) m)))

(define-test call-with-hash-slot-shows-no-argument
  (let ((hasher (hashing-hasher (make-fake-argon2))))
    (redaction-each
      (call-with-hash-slot m (lambda (slot) slot))
      (call-with-hash-slot hasher m))))

(define-test make-password-hasher-shows-no-argument
  (let ((argon2 (fake-argon2-value (make-fake-argon2)))
        (random (make-fake-entropy 1)))
    (redaction-each
      (make-password-hasher m :random-octets random :slots 1 :wait-ms 100)
      (make-password-hasher argon2 :random-octets m :slots 1 :wait-ms 100)
      (make-password-hasher argon2 :random-octets random :slots m :wait-ms 100)
      (make-password-hasher argon2 :random-octets random :slots 1 :wait-ms m))))

(define-test entry-at-shows-no-argument
  (redaction-each (entry-at m 0 1) (entry-at nil m 1) (entry-at nil 0 m)))

(define-test entry-count-shows-no-argument
  (redaction-each (entry-count m)))

(define-test entry-retry-after-shows-no-argument
  (let ((entry (make-budget-entry 0 0 1)))
    (redaction-each (entry-retry-after m 0 1) (entry-retry-after entry m 1)
                    (entry-retry-after entry 0 m))))

(define-test take-unit-shows-no-argument
  (redaction-each (take-unit m 0) (take-unit nil m)))

(define-test settle-unit-shows-no-argument
  (redaction-each (settle-unit m :keep)))

(define-test make-attempt-budget-shows-no-argument
  (flet ((make (key value)
           (make-attempt-budget key value :clock (constantly 0) :pair-limit 1 :client-limit 1
                                          :window-ms 1 :max-entries 2)))
    (redaction-each (make :clock m) (make :pair-limit m) (make :client-limit m)
                    (make :window-ms m) (make :max-entries m))))

(define-test reserve-attempt-shows-no-argument
  (redaction-each (reserve-attempt! m "192.0.2.1")))

(define-test settle-attempt-shows-no-argument
  (let* ((budget (attempts-budget (make-fake-clock 0)))
         (ticket (reserve-attempt! budget "192.0.2.1")))
    (redaction-each (settle-attempt! m ticket :failed) (settle-attempt! budget m :failed))))

(define-test tracked-entry-count-shows-no-argument
  (redaction-each (tracked-entry-count m)))

(define-test koseki-declarations-shows-no-argument
  (redaction-each (koseki-declarations w)))

(define-test koseki-rules-shows-no-argument
  (redaction-each (koseki-rules w)))

(define-test configured-verifier-keys-shows-no-argument
  (redaction-each (configured-verifier-keys w '()) (configured-verifier-keys "koseki" m)))

(define-test make-koseki-service-shows-no-argument
  (flet ((make (key value)
           (make-koseki-service key value :name "koseki" :configuration '()
                                          :clock (constantly 0) :random-octets #'identity
                                          :wall-clock (constantly 0) :log-event #'identity
                                          :worker-settings '(:restart-max 1) :jitter (constantly 0)
                                          :report-worker-event #'list
                                          :claims-open? (constantly nil)
                                          :process-generation "generation-1"
                                          :deletion-participants '()
                                          :purge-participant #'list)))
    (redaction-each (make :name w) (make :configuration m) (make :clock m)
                    (make :random-octets m) (make :wall-clock m) (make :log-event m)
                    (make :worker-settings m) (make :jitter m) (make :report-worker-event m)
                    (make :claims-open? m) (make :process-generation m)
                    (make :deletion-participants m) (make :deletion-participants (list w 5))
                    (make :purge-participant m))))

(define-test nothing-of-a-sign-in-or-an-authentication-shows-an-argument-in-the-wrong-place
  ;; every exported function of WP22 to WP24 that a password, a hash or a credential can reach. What
  ;; each leaves unwritten besides is a test of its own file
  ;; WATCHED: CHECK-TYPE in place of %REQUIRE-UNPRINTED in one of them.
  (with-sign-in-world (world)
    (world-account! world)
    (let* ((service (world-service world))
           (connection (world-connection world))
           (keys (koseki-verifier-keys service))
           (credential (store-credential))
           (handle (secret *store-password*))
           (budget (koseki-attempt-budget service))
           (candidate (find-sign-in-candidate connection "hana")))
      (flet ((ticket () (reserve-attempt! budget "198.51.100.9" :login-name "hana")))
        (redaction-each
          (with-write-transaction (connection)
            (issue-session! connection m :keys keys :subject +store-subject+
                                         :event-id +store-event-id+ :now 1))
          (with-write-transaction (connection)
            (issue-session! connection credential :keys m :subject +store-subject+
                                                  :event-id +store-event-id+ :now 1))
          (with-write-transaction (connection)
            (issue-session! connection credential :keys keys :subject m
                                                  :event-id +store-event-id+ :now 1))
          (issue-session! m credential :keys keys :subject +store-subject+
                                       :event-id +store-event-id+ :now 1)
          (authenticate-session! m credential :keys keys :now 1 :absolute-ms 1 :idle-ms 1)
          (authenticate-session! connection m :keys keys :now 1 :absolute-ms 1 :idle-ms 1)
          (authenticate-session! connection credential :keys m :now 1 :absolute-ms 1 :idle-ms 1)
          (authenticate-session! connection credential :keys keys :now m :absolute-ms 1 :idle-ms 1)
          (sign-in! m (ticket) "hana" (make-password *store-password*) +store-request-id+)
          (sign-in! service m "hana" (make-password *store-password*) +store-request-id+)
          (sign-in! service (ticket) w (make-password *store-password*) +store-request-id+)
          (sign-in! service (ticket) "hana" m +store-request-id+)
          (sign-in! service (ticket) "hana" (make-password *store-password*) m)
          (create-admin! m connection :login-name "ren" :password-ref handle)
          (create-admin! service m :login-name "ren" :password-ref handle)
          (create-admin! service connection :login-name w :password-ref handle)
          (create-admin! service connection :login-name "ren" :password-ref m)
          (create-admin! service connection :login-name "ren" :password-ref handle :display-name w)
          (provision-account! m)
          (account-store-provision! connection :login-name w)
          (account-store-provision! connection :phc m)
          (find-sign-in-candidate connection w)
          (candidate-current? connection m)
          (active-administrator-check m)
          (with-write-transaction (connection)
            (replace-password-hash! connection m (history-phc 1) :event-id +store-event-id+ :now 1))
          (with-write-transaction (connection)
            (replace-password-hash! connection candidate m :event-id +store-event-id+ :now 1))
          (with-write-transaction (connection)
            (append-audit-event! connection :id +store-event-id+ :kind :session-issued
                                            :subject m :now 1))
          (presented-session-text w)
          (session-body m)
          (session-cookie w 1)
          (normalized-login-name w)
          (normalized-display-name w)
          (call-with-attempt m (ticket) #'identity)
          (call-with-attempt budget m #'identity)
          (call-with-attempt budget (ticket) m)
          (service-now m)
          (service-identifier m 1)
          (service-identifier service m)
          (session-lifetimes m)
          (log-service-event! m :info "a_code"))
        (is equal '(1 0 1 0 0) (mapcar #'length (account-store-rows connection)))))))

;;; Wiping

(defun redaction-wiped? (function)
  "True when FUNCTION signals WIPED-SECRET-USED."
  (handler-case (progn (funcall function) nil)
    (wiped-secret-used () t)))

(define-test a-wiped-password-is-zeros-and-is-never-used
  (let* ((fake (make-fake-argon2))
         (password (make-password "canary-canary-canary"))
         (blocklist (make-blocklist ""))
         (octets (konbini.service.koseki::password-%octets password)))
    (true (notevery #'zerop octets))
    (wipe-password! password)
    (wipe-password! password)
    (is = 20 (length octets))
    (true (every #'zerop octets))
    (true (redaction-wiped? (lambda () (password-problem password blocklist))))
    (with-hash-slot (slot (hashing-hasher fake))
      (true (redaction-wiped? (lambda () (hash-password slot password))))
      (true (redaction-wiped? (lambda () (verify-password slot *argon2-vector* password)))))
    ;; no hash of zeros
    (is equal '() (fake-argon2-calls fake))))

(define-test a-wiped-credential-is-zeros-and-is-never-used
  (let* ((credential (redaction-credential))
         (keys (redaction-keys))
         (octets (konbini.service.koseki::credential-%secret credential)))
    (wipe-credential! credential)
    (wipe-credential! credential)
    (is = 32 (length octets))
    (true (every #'zerop octets))
    (dolist (use (list (lambda () (credential-text credential))
                       (lambda () (make-verifier keys credential))
                       (lambda () (verifier-matches? keys credential "s1" nil))
                       (lambda () (csrf-token credential))
                       (lambda () (csrf-token-matches? credential nil))))
      (true (redaction-wiped? use)))
    ;; the public parts are not secrets
    (is eq :session (credential-kind credential))
    (is string= *credential-id* (credential-id credential))))

(define-test no-wipe-shows-its-argument
  (redaction-each (wipe-password! m) (wipe-credential! m)))

(define-test a-constructor-and-a-rule-show-no-argument-of-a-wrong-type
  ;; a stored hash can reach the candidate's. WATCHED: the slot's own check, which shows the value
  (redaction-each
    (make-sign-in-candidate :phc w)
    (remaining-session-seconds m 0 1)
    (remaining-session-seconds 0 m 1)
    (remaining-session-seconds 0 0 m)
    (attempt-settlement m)))
