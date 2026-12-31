(in-package #:konbini.service.koseki)

;;;; When a session is good (ADR 0014, "Session lifetime"; the state model, SES-02, SES-06 and
;;;; SES-10). Pure: every time is Unix milliseconds and an argument.

(defconstant +touch-interval-ms+ 60000
  "How old a stored last-used time may be before an authentication must write it.")

(defun session-effective? (issued-at last-used-at now absolute-ms idle-ms)
  "True when NOW is before ISSUED-AT plus ABSOLUTE-MS and before LAST-USED-AT plus IDLE-MS. At
either sum itself the session has expired. A NOW before ISSUED-AT, a clock set back, is effective."
  (and (< now (+ issued-at absolute-ms))
       (< now (+ last-used-at idle-ms))))

(defun touch-due? (last-used-at now)
  "True when LAST-USED-AT is more than 60 seconds before NOW: 60000 ms is not, 60001 is. Fixed, not
a setting (ADR 0014)."
  (> (- now last-used-at) +touch-interval-ms+))

(defun remaining-session-seconds (issued-at now absolute-ms)
  "The cookie's Max-Age: the whole seconds from NOW until ISSUED-AT plus ABSOLUTE-MS, rounded down,
and at least 1, since SESSION-COOKIE takes no less. For a new session exactly the setting."
  (dolist (time (list issued-at now absolute-ms)) (%require-unprinted time 'integer))
  (max 1 (values (floor (- (+ issued-at absolute-ms) now) 1000))))

(defun judge-session (&key (verified? (alexandria:required-argument :verified?))
                        (revoked? (alexandria:required-argument :revoked?))
                        (account-active? (alexandria:required-argument :account-active?))
                        (effective? (alexandria:required-argument :effective?))
                        (touch-due? (alexandria:required-argument :touch-due?))
                        (csrf-passes? (alexandria:required-argument :csrf-passes?)))
  "What becomes of a presented session, from facts, the first that holds of:

  :REFUSE             not VERIFIED? (no row, a wrong verifier, a key not accepted), or REVOKED?
  :REVOKE             not EFFECTIVE?: refused, and SES-10 revokes the row
  :REFUSE             not ACCOUNT-ACTIVE?
  :FORBID             not CSRF-PASSES?: 403, and no touch (decision 23)
  :PASS-AND-TOUCH     TOUCH-DUE?
  :PASS

Each argument is a generalized boolean and has no default: one left out is an error."
  (cond ((or (not verified?) revoked?) :refuse)
        ((not effective?) :revoke)
        ((not account-active?) :refuse)
        ((not csrf-passes?) :forbid)
        (touch-due? :pass-and-touch)
        (t :pass)))
