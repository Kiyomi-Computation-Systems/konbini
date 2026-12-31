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
                                          :clock (constantly 0) :random-octets #'identity)))
    (redaction-each (make :name w) (make :configuration m) (make :clock m)
                    (make :random-octets m))))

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
