(in-package #:konbini.service.koseki)

(defun %require-unprinted (value type)
  "A TYPE-ERROR whose datum is :REDACTED unless VALUE is of TYPE. CHECK-TYPE is not used: an
argument could be a password, a credential or a stored hash, given in its place or in another's,
and the condition of CHECK-TYPE holds the value and its report prints it."
  (unless (typep value type)
    (error 'type-error :datum :redacted :expected-type type)))

(defun %require-write-transaction (connection)
  "A TYPE-ERROR unless CONNECTION is a connection in a write transaction."
  (%require-unprinted connection 'connection)
  (%require-unprinted connection
                      '(satisfies konbini.lib.sqlite:connection-in-write-transaction?)))

(define-condition koseki-not-built (error)
  ((name :initarg :name :reader koseki-not-built-name))
  (:report (lambda (condition stream)
             (format stream "~(~A~) is not built yet." (koseki-not-built-name condition))))
  (:documentation "A function of the skeleton of WP27, WP31 and WP32 was called before its builder
wrote it. The integrator removes this condition and %NOT-BUILT."))

(defun %not-built (name)
  "Signal KOSEKI-NOT-BUILT for the function NAME."
  (error 'koseki-not-built :name name))

(define-condition koseki-history-not-current (error)
  ((state :initarg :state :reader koseki-history-not-current-state))
  (:report (lambda (condition stream)
             (format stream "The migration history is ~(~A~), not current."
                     (koseki-history-not-current-state condition))))
  (:documentation "Preflight found a database whose migration history is readable but not
current, and serve never migrates (ADR 0005). STATE is what konbini.lib.sqlite judged,
:FRESH or :PENDING."))

(define-condition argon2-unavailable (error)
  ((reason :initarg :reason :reader argon2-unavailable-reason))
  (:report (lambda (condition stream)
             (format stream "libargon2 cannot be used (~(~A~))."
                     (argon2-unavailable-reason condition))))
  (:documentation "OPEN-ARGON2! found no usable libargon2. REASON is :NO-LIBRARY or
:NO-FUNCTION. It holds no path."))

(define-condition argon2-failed (error)
  ((code :initarg :code :reader argon2-failed-code))
  (:report (lambda (condition stream)
             (format stream "libargon2 failed with its code ~D." (argon2-failed-code condition))))
  (:documentation "libargon2 returned a code that is neither success nor a mismatch, such as
-22, a failed allocation: no verification result exists, and it is never a failed login (ADR
0015). It holds the code and nothing else."))

(define-condition password-hash-unacceptable (error)
  ()
  (:report "A stored password hash is not one of an accepted profile.")
  (:documentation "A stored PHC string whose PHC-STANDING is :UNACCEPTABLE was to be verified. It
never holds the string."))

(define-condition hash-capacity-unavailable (error)
  ()
  (:report "No hash slot was free in time.")
  (:documentation "The wait for a hash slot ended without one (koseki.auth.hash-wait-ms, ADR
0014): nothing was hashed. The caller answers 503 with Retry-After: 1 and refunds."))

(define-condition verifier-keys-invalid (error)
  ((reason :initarg :reason :reader verifier-keys-invalid-reason)
   (names :initarg :names :reader verifier-keys-invalid-names))
  (:report (lambda (condition stream)
             (format stream "The verifier keys are refused (~(~A~)): ~{~A~^, ~}."
                     (verifier-keys-invalid-reason condition)
                     (verifier-keys-invalid-names condition))))
  (:documentation "The verifier keys cannot be used together (KEY-04). REASON is one of
:INCOMPLETE-PREVIOUS (a previous key without its label, or a label without its key),
:SAME-LABEL (one purpose names its current and its previous generation alike) and :SAME-KEY
(two of the keys have the same octets). NAMES are configuration keys, or the initargs of
MAKE-VERIFIER-KEYS as lowercase texts. It holds no key and no reference."))

(define-condition verifier-generation-in-use (error)
  ((uses :initarg :uses :reader verifier-generation-in-use-uses)
   (names :initarg :names :reader verifier-generation-in-use-names))
  (:report (lambda (condition stream)
             (format stream "A verifier-key generation is still needed (~{~A~^, ~}): ~{~A~^, ~}."
                     (verifier-generation-in-use-uses condition)
                     (verifier-generation-in-use-names condition))))
  (:documentation "A generation that live sessions or tokens depend on is accepted no more (KEY-04,
premature). USES are the lost GENERATION-USEs and NAMES the configuration keys that could accept
them again. The report has the keys, the purposes and the counts, and no reference; each label is in
the event that Koseki logs before it signals."))

(define-condition wiped-secret-used (error)
  ()
  (:report "A password or a credential was used after it was wiped.")
  (:documentation "A PASSWORD or a CREDENTIAL whose secret octets WIPE-PASSWORD! or
WIPE-CREDENTIAL! has zeroed was to be used. Nothing was hashed or derived from the zeros."))

(define-condition attempt-budget-inconsistent (error)
  ()
  (:report "The table of the authentication budgets could not make room.")
  (:documentation "Making room for an entry took more steps than the table has entries to take
them on: a defect, which would otherwise loop under the budget's lock."))
