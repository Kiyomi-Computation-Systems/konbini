(in-package #:konbini.service.koseki)

;;;; The configuration keys Koseki owns beside its database keys (ADR 0009, ADR 0014, ADR 0004).
;;;; Pure: declarations, two rules, and the verifier keys of a slice. ADR 0004 names the two current
;;;; references. The owner decided the names of the other six keys that carry generations, and that a
;;;; current label is required, on 2026-12-31; %GENERATION-DECLARATIONS alone says both.

(defun %slice-value (slice key)
  "The value of KEY in SLICE, a list of (KEY . VALUE) pairs, which must hold it. The error
names the keys and no value."
  (let ((entry (assoc key slice :test #'string=)))
    (unless entry
      (error 'type-error :datum (mapcar #'car slice)
                         :expected-type `(cons (eql ,key) list)))
    (cdr entry)))

(defun %secret-of (handle)
  "The secret of HANDLE. Anything but a handle is a TYPE-ERROR that does not hold it: it may be
the secret itself."
  (%require-unprinted handle 'secret-handle)
  (reveal-secret handle))

;;; The declarations

(defun %declare (name suffix type &rest options)
  "The declaration of the key SUFFIX of the service NAME, which always applies."
  (apply #'make-declaration (concatenate 'string name "." suffix)
         :owner name :type type :applicable? (constantly t) options))

(defun %generation-declarations (name purpose)
  "The four declarations of the verifier keys of PURPOSE, \"session\" or \"token\"."
  (flet ((key (end &rest options)
           (apply #'%declare name (concatenate 'string purpose "-verifier-" end) options)))
    (list (key "key-ref" :secret-reference :secret-validator #'secret-key-text?)
          ;; required, with no default (the owner, 2026-12-31)
          (key "key-label" :string :validator #'%label?)
          (key "previous-key-ref" :secret-reference :secret-validator #'secret-key-text?
                                                    :optional? t)
          (key "previous-key-label" :string :validator #'%label? :optional? t))))

(defconstant +blocklist-maximum-octets+ 16777216
  "The greatest size of the blocklist, 16 MiB. The application's resolver reads no more, and a
larger one refuses the start by naming its key.")

(defun koseki-declarations (name)
  "The key declarations of Koseki, owned by NAME and keyed under it, a fresh list. The
application adds the four database keys itself. Every key always applies: Koseki is a required
service, since it authenticates, and cannot be disabled.

| Key | Type | Default |
| session-verifier-key-ref | secret reference, a key | required |
| session-verifier-key-label | generation label | required |
| session-verifier-previous-key-ref | secret reference, a key | optional |
| session-verifier-previous-key-label | generation label | optional |
| token-verifier-key-ref, -key-label, -previous-key-ref, -previous-key-label | the same four |
| password-blocklist-ref | secret reference, at most 16777216 octets | required |
| session.absolute-ttl-seconds | integer 300 to 7776000 | 2592000 |
| session.idle-ttl-seconds | integer 300 to 7776000 | 604800 |
| password-setup.ttl-seconds | integer 300 to 604800 | 86400 |
| api-tokens.max-per-subject | integer 1 to 100 | 25 |
| auth.max-failures-per-login-and-client | integer 3 to 100 | 10 |
| auth.max-failures-per-client | integer 10 to 10000 | 100 |
| auth.window-seconds | integer 60 to 86400 | 900 |
| auth.max-tracked-keys | integer 1000 to 1000000 | 100000 |
| auth.max-concurrent-hashes | integer 1 to 16 | 2 |
| auth.hash-wait-ms | integer 100 to 10000 | 2000 |
| maintenance.interval-hours | integer 1 to 168 | 24 |
| audit.retention-days | integer 30 to 3650 | 365 |
| deletion.lease-seconds | integer 60 to 3600 | 300 |
| deletion.retry-base-seconds | integer 1 to 3600 | 60 |
| deletion.max-attempts | integer 1 to 100 | 10 |

A key is exactly 64 lowercase hexadecimal digits (decided 2026-12-29), checked by the
SECRET-VALIDATOR of each of the four references with the library's predicate. A generation label
is 1 to 32 lowercase letters, digits and hyphens. maintenance.interval-hours and audit.retention-days
are ADR 0014's (\"Maintenance work\", \"Audit access and retention\"), and the three deletion.* keys ADR
0012's (\"Leases, retries, and blocking\"). The limits of deletion.lease-seconds keep a lease longer than
the deadline of one participant call, which is half of it."
  (%require-unprinted name 'string)
  (flet ((number (suffix minimum maximum default)
           (%declare name suffix (list :integer minimum maximum) :default default)))
    (append
     (%generation-declarations name "session")
     (%generation-declarations name "token")
     (list (%declare name "password-blocklist-ref" :secret-reference
                     :max-octets +blocklist-maximum-octets+
                     ;; a file of lines: MAKE-BLOCKLIST reads its ends by its own rules
                     :whitespace-kept? t)
           (number "session.absolute-ttl-seconds" 300 7776000 2592000)
           (number "session.idle-ttl-seconds" 300 7776000 604800)
           (number "password-setup.ttl-seconds" 300 604800 86400)
           (number "api-tokens.max-per-subject" 1 100 25)
           (number "auth.max-failures-per-login-and-client" 3 100 10)
           (number "auth.max-failures-per-client" 10 10000 100)
           (number "auth.window-seconds" 60 86400 900)
           (number "auth.max-tracked-keys" 1000 1000000 100000)
           (number "auth.max-concurrent-hashes" 1 16 2)
           (number "auth.hash-wait-ms" 100 10000 2000)
           (number "maintenance.interval-hours" 1 168 24)
           (number "audit.retention-days" 30 3650 365)
           (number "deletion.lease-seconds" 60 3600 300)
           (number "deletion.retry-base-seconds" 1 3600 60)
           (number "deletion.max-attempts" 1 100 10)))))

(defun koseki-rules (name)
  "The cross-key rules of KOSEKI-DECLARATIONS for NAME:

- session.idle-ttl-seconds is no greater than session.absolute-ttl-seconds (ADR 0014);
- session-verifier-key-ref and token-verifier-key-ref are distinct references (KEY-01), by
  payload, since the payload of a file: reference begins with a slash and no other does.

A rule sees references and never a secret, and is not judged when a key it names is unset: so
\"both or neither\" and \"no two keys alike\" are CONFIGURED-VERIFIER-KEYS's."
  (%require-unprinted name 'string)
  (flet ((rule (left right check)
           (make-rule (list (concatenate 'string name "." left)
                            (concatenate 'string name "." right))
                      check)))
    (list (rule "session.absolute-ttl-seconds" "session.idle-ttl-seconds" #'>=)
          (rule "session-verifier-key-ref" "token-verifier-key-ref"
                (lambda (session token)
                  (string/= (secret-reference-payload session)
                            (secret-reference-payload token)))))))

;;; The verifier keys

(defun %full-key (name purpose end)
  "The configuration key of the service NAME that ends in END, of the verifier keys of PURPOSE."
  (concatenate 'string name "." purpose "-verifier-" end))

(defun %verifier-key-of (slice reference-key label-key)
  "The VERIFIER-KEY whose secret and label SLICE holds under the two keys."
  (make-verifier-key (%slice-value slice label-key)
                     (secret-key-octets (%secret-of (%slice-value slice reference-key)))))

(defun %previous-verifier-key-of (name slice purpose)
  "The previous VERIFIER-KEY of PURPOSE, or NIL when neither of its keys is set."
  (let* ((reference-key (%full-key name purpose "previous-key-ref"))
         (label-key (%full-key name purpose "previous-key-label"))
         (missing (remove-if (lambda (key) (assoc key slice :test #'string=))
                             (list reference-key label-key))))
    (case (length missing)
      (0 (%verifier-key-of slice reference-key label-key))
      (1 (error 'verifier-keys-invalid :reason :incomplete-previous :names missing)))))

(defun %configuration-names (name condition)
  "The names of CONDITION, a VERIFIER-KEYS-INVALID, as configuration keys of the service NAME:
the labels for :SAME-LABEL and the references for :SAME-KEY."
  (let ((end (if (eq :same-label (verifier-keys-invalid-reason condition)) "key-label" "key-ref")))
    (mapcar (lambda (initarg)
              (cond ((string= "session" initarg) (%full-key name "session" end))
                    ((string= "token" initarg) (%full-key name "token" end))
                    ((string= "previous-session" initarg)
                     (%full-key name "session" (concatenate 'string "previous-" end)))
                    ((string= "previous-token" initarg)
                     (%full-key name "token" (concatenate 'string "previous-" end)))
                    ;; a configuration key already
                    (t initarg)))
            (verifier-keys-invalid-names condition))))

(defun configured-verifier-keys (name slice)
  "The VERIFIER-KEYS that SLICE, the configuration slice of the service NAME, gives: a list of
\(KEY . VALUE) pairs with a SECRET-HANDLE for each reference and no pair for an unset optional
key. Preflight calls it, so a bad pair refuses the start before anything runs (KEY-04), and the
start makes the value it keeps from the same slice.

Signals VERIFIER-KEYS-INVALID with the full configuration keys as names, for example
\"koseki.token-verifier-previous-key-label\": :INCOMPLETE-PREVIOUS here, with the key that is
missing, the other two reasons as MAKE-VERIFIER-KEYS finds them."
  (%require-unprinted name 'string)
  (%require-unprinted slice 'list)
  (handler-case
      (make-verifier-keys
       :session (%verifier-key-of slice (%full-key name "session" "key-ref")
                                  (%full-key name "session" "key-label"))
       :previous-session (%previous-verifier-key-of name slice "session")
       :token (%verifier-key-of slice (%full-key name "token" "key-ref")
                                (%full-key name "token" "key-label"))
       :previous-token (%previous-verifier-key-of name slice "token"))
    (verifier-keys-invalid (condition)
      (error 'verifier-keys-invalid
             :reason (verifier-keys-invalid-reason condition)
             :names (%configuration-names name condition)))))
