(in-package #:konbini.service.koseki)

;;;; When an API token is good, and for what (ADR 0014, "API token lifetime and limits"; TOK-02,
;;;; TOK-06). Pure: every time is Unix milliseconds and an argument.

(defun api-token-live? (expires-at revoked-at now)
  "True when a token has no REVOKED-AT, and no EXPIRES-AT or one that NOW is before. At EXPIRES-AT
itself it has expired. The two times are integers or NIL."
  (and (null revoked-at)
       (or (null expires-at) (< now expires-at))))

(defun api-token-state (expires-at revoked-at now)
  "What a token is called: :ACTIVE, :EXPIRED or :REVOKED. THE ONE PLACE OF THIS CHOICE, which is
still open with the owner (question 1 of the batch's plan); the words of the wire follow it in
API-TOKEN-BODY.

  :REVOKED  REVOKED-AT is before EXPIRES-AT, or there is no EXPIRES-AT: somebody ended it
  :EXPIRED  else, NOW is at or after EXPIRES-AT. A revocation at the expiry or later still reads
            expired: it is the sweep of an expired token (TOK-10), or a bulk revocation that found
            it dead, and nobody ended a good one
  :ACTIVE   else

So a token's word changes once at most. :ACTIVE is said exactly when API-TOKEN-LIVE?, but for a
clock set back to before the expiry of a token that was swept."
  (cond ((and revoked-at (or (null expires-at) (< revoked-at expires-at))) :revoked)
        ((and expires-at (<= expires-at now)) :expired)
        (t :active)))

(defun effective-permissions (grant membership)
  "The permissions of a request that presents a token: those of GRANT, the token's fixed grant, that
are in MEMBERSHIP, the account's permissions now, in the order of GRANT. Lists of keywords."
  (remove-if-not (lambda (permission) (member permission membership)) grant))
