;;;; Declarations for .plans/characterization/koseki-account-state-model.org.
;;;; DECLARING.org explains the form. akaibu.lisp is the worked example.
;;;;
;;;; Koseki states guards under a heading per transition ("*** KAC-01: ..."),
;;;; so the guard text in the report comes from the "- Guard:" bullets.
;;;; The 66 live IDs: KAC 12, PWD 7, PST 6, SES 9 (SES-08 retired), TOK 10,
;;;; KEY 4, DEL 10, AUD 2, REC 5, IDM 1.

(in-package #:transition-tables)

;;; ------------------------------------------------------------------------
;;; Account

(define-machine "koseki/account"
  :file ".plans/characterization/koseki-account-state-model.org"
  :tables ("Account transition inventory")
  :series ("KAC")
  :states ("absent" "active" "disabled" "deletion-pending" "deleted")
  ;; "Absence is an input condition, not a persisted state", so "any" is the
  ;; four persisted states.
  :aliases (("any" "active" "disabled" "deletion-pending" "deleted"))
  :terminal ("deleted")
  ;; KAC-02 and KAC-10 have the target "unchanged": they read, they do not leave.
  :terminal-exits ("KAC-02" "KAC-10")
  :atoms ((authorized "authorization permits the request: the principal's role or ownership, and the session-only rules of stage 1")
          (revision-matches "the expected account revision matches")
          (differs "the replacement is semantically different from the stored representation")
          (login-claim-ok "every login claim the request needs is available (the canonical claim is unowned)")
          (request-valid "supplied profile and permission membership are valid")
          (idempotency-ok "the idempotency gate permits creation")
          (last-admin-ok "the last-administrator guard passes (true when it does not apply)")
          (snapshot-ok "the application port supplied a validated participant snapshot")
          (password-ok "the supplied current password verifies")
          (recheck-ok "the final transaction finds the account active, the password version unchanged and the authorizing session still active")
          (lease-valid "the current DEL-08 lease is valid")
          (finalization-ok "every snapshotted participant is acknowledged or recorded not-in-build, and no participant of the running build is unacknowledged")
          (receipt-found "reconciliation found a receipt for the subject, or purge-unknown-subjects found participant data for it"))
  :rows (("KAC-01" :when ((authorized t) (login-claim-ok t) (request-valid t) (idempotency-ok t))
                   :note "'administrator or the create-admin command' is folded into authorized.")
         ("KAC-02" :when ((authorized t))
                   :note "'any' is read as the four persisted states; the absent identifier case is the stated non-disclosure rule.")
         ("KAC-03" :event "replace subject"
                   :when ((authorized t) (revision-matches t) (differs t) (login-claim-ok t) (last-admin-ok t))
                   :note "KAC-03 and KAC-04 are one event: the replacement request, split on whether it changes anything.")
         ("KAC-04" :event "replace subject"
                   :when ((authorized t) (revision-matches t) (differs nil))
                   :note "'This also covers PUT /subjects/{id}/state naming the state the account already has' is not encoded on this row; it is a stated answer for disable and re-enable.")
         ("KAC-05" :when ((authorized t) (revision-matches t) (last-admin-ok t)))
         ("KAC-06" :when ((authorized t) (revision-matches t)))
         ("KAC-07" :event "administrator deletion request"
                   :when ((authorized t) (last-admin-ok t) (idempotency-ok t) (snapshot-ok t))
                   :note "KAC-07 and KAC-10 are one event, the administrator's POST .../deletion: KAC-10 is the same request on an account that is already deletion-pending or deleted.")
         ("KAC-08" :when ((lease-valid t) (finalization-ok t)))
         ("KAC-09" :when ((authorized t) (password-ok t) (recheck-ok t) (last-admin-ok t) (snapshot-ok t)))
         ("KAC-10" :event "administrator deletion request"
                   :when ((authorized t)))
         ("KAC-11" :when ((receipt-found t) (snapshot-ok t)))
         ("KAC-12" :when ((receipt-found t))
                   :note "'no account in any state and no tombstone' is the state absent: a tombstone is the state deleted."))
  :otherwise
  (;; Stage-1 authorization comes before lookup, revision and the last-administrator guard.
   (:events ("provision subject" "replace subject" "disable" "re-enable"
             "administrator deletion request" "owner requests own deletion")
    :when ((authorized nil)) :kind :stated :outcome "forbidden"
    :cite "The =403= therefore comes before a missing validator (=428=), request validation (=422=), lookup (=404=), the revision comparison (=412=), and the last-administrator guard (=409 last_admin=).")
   ;; Reads.
   (:events ("read or list subjects") :when ((authorized nil)) :kind :stated
    :outcome "account-not-found"
    :cite "an absent identifier, and any identifier a non-administrator does not own, receive =account-not-found=.")
   (:events ("read or list subjects") :states ("absent") :kind :stated
    :outcome "account-not-found"
    :cite "an absent identifier, and any identifier a non-administrator does not own, receive =account-not-found=.")
   ;; Provisioning.
   (:events ("provision subject") :states ("absent") :when ((login-claim-ok nil)) :kind :stated
    :outcome "login-name-conflict"
    :cite "One KAC-01 claims it; the other conflicts.")
   (:events ("provision subject") :states ("absent") :when ((request-valid nil)) :kind :stated
    :outcome "validation-failed"
    :cite-file ".plans/decisions/0018-shared-behavior-libraries-and-conformance-suites.org"
    :cite "Body parse and request validation | Request only, no stored state | =400 malformed_request=, =validation-failed=")
   (:events ("provision subject") :states ("absent") :when ((request-valid t) (idempotency-ok nil))
    :kind :stated :outcome "stored response, or idempotency-key-reused"
    :cite-file ".plans/decisions/0018-shared-behavior-libraries-and-conformance-suites.org"
    :cite "Idempotency gate (ADR 0003) | Before the operation | The stored response, or =idempotency-key-reused=")
   (:events ("replace subject" "disable" "re-enable" "administrator deletion request")
    :states ("absent") :when ((authorized t)) :kind :stated :outcome "not-found"
    :cite-file ".plans/decisions/0018-shared-behavior-libraries-and-conformance-suites.org"
    :cite "Lookup and visibility | In the transaction | =404 not_found=")
   (:events ("re-admit a deletion proved by a receipt") :states ("active" "disabled")
    :when ((receipt-found t) (snapshot-ok nil)) :kind :stated :outcome "reconciliation-failed"
    :cite "if any step cannot finish, the outcome is =reconciliation-failed(reason)=")
   (:events ("provision subject") :states ("active" "disabled" "deletion-pending" "deleted")
    :kind :not-applicable
    :why "provision subject makes a new subject with a new UUIDv7, which is absent before it; a login claimed by a live account is the login-claim-ok guard")
   ;; Replacement, disable, re-enable.
   (:events ("replace subject") :states ("deletion-pending" "deleted")
    :when ((authorized t) (revision-matches t)) :kind :stated
    :outcome "account-state-conflict"
    :cite "A deletion-pending or deleted target returns =account-state-conflict=.")
   (:events ("replace subject" "disable" "re-enable")
    :states ("active" "disabled" "deletion-pending" "deleted")
    :when ((revision-matches nil)) :kind :stated :outcome "revision-precondition-failed"
    :cite-file ".plans/decisions/0018-shared-behavior-libraries-and-conformance-suites.org"
    :cite "Stored-state authorization, then revision comparison (ADR 0003) | In the transaction | =403 forbidden=, =revision-precondition-failed=")
   (:events ("disable") :states ("disabled") :when ((authorized t) (revision-matches t))
    :kind :stated :outcome "unchanged"
    :cite "This also covers =PUT /subjects/{subject_id}/state= naming the state the account already has.")
   (:events ("re-enable") :states ("active") :when ((authorized t) (revision-matches t))
    :kind :stated :outcome "unchanged"
    :cite "This also covers =PUT /subjects/{subject_id}/state= naming the state the account already has.")
   ;; The last-administrator guard.
   (:events ("replace subject") :states ("active") :when ((last-admin-ok nil) (differs t))
    :kind :stated :outcome "last-admin"
    :cite "The transition is refused with =last-admin= (=409 last_admin=) when the target is a counted administrator")
   (:events ("disable" "administrator deletion request" "owner requests own deletion")
    :states ("active") :when ((last-admin-ok nil)) :kind :stated :outcome "last-admin"
    :cite "The transition is refused with =last-admin= (=409 last_admin=) when the target is a counted administrator")
   (:events ("replace subject") :states ("disabled") :when ((last-admin-ok nil) (differs t))
    :kind :not-applicable
    :why "a disabled account is never a counted administrator, so the guard passes for it")
   (:events ("administrator deletion request") :states ("disabled") :when ((last-admin-ok nil))
    :kind :not-applicable
    :why "a disabled account is never a counted administrator, so the guard passes for it")
   ;; Own deletion.
   (:events ("owner requests own deletion") :states ("active") :when ((password-ok nil))
    :kind :stated :outcome "current-password-rejected"
    :cite "a wrong current password returns =current-password-rejected=")
   (:events ("owner requests own deletion") :states ("deletion-pending") :kind :stated
    :outcome "authentication-failed"
    :cite "A retry after success carries a revoked session and gets =authentication-failed=.")
   (:events ("owner requests own deletion") :states ("absent" "disabled" "deleted")
    :kind :not-applicable
    :why "the principal is the owner and authenticates only while its account is active; a disabled, deleted or absent account has no effective bearer (invariant 2)")
   ;; Finalization.
   (:events ("finalize deletion") :states ("deletion-pending") :when ((lease-valid nil))
    :kind :stated :outcome "stale-lease"
    :cite "A stale deletion lease changes no checkpoint or account state")
   (:events ("finalize deletion") :states ("deletion-pending") :when ((finalization-ok nil))
    :kind :stated :outcome "deletion remains pending"
    :cite "DEL-08 fails closed; deletion remains pending.")
   (:events ("finalize deletion") :states ("absent" "active" "disabled" "deleted")
    :kind :not-applicable
    :why "KAC-08 runs under a DEL-08 lease, which DEL-02 gives only to the operation of a deletion-pending account")
   ;; Reconciliation.
   (:events ("re-admit a deletion proved by a receipt" "record a tombstone for an unknown subject with a receipt")
    :when ((receipt-found nil)) :kind :not-applicable
    :why "reconciliation and the operator command select subjects for which they found a receipt or data")
   (:events ("re-admit a deletion proved by a receipt") :states ("deletion-pending" "deleted")
    :kind :stated :outcome "no action"
    :cite "A receipt whose subject is =deletion-pending= or =deleted= in Koseki needs no action.")
   (:events ("re-admit a deletion proved by a receipt") :states ("absent") :kind :not-applicable
    :why "an absent subject with a receipt is REC-02 and KAC-12, not a re-admission")
   (:events ("record a tombstone for an unknown subject with a receipt")
    :states ("active" "disabled" "deletion-pending" "deleted") :kind :stated
    :outcome "nothing written"
    :cite "A subject that is known to Koseki in any state is never touched by the command.")))

;;; ------------------------------------------------------------------------
;;; Password

(define-machine "koseki/password"
  :file ".plans/characterization/koseki-account-state-model.org"
  :tables ("Password transition inventory")
  :series ("PWD")
  :states ("absent" "present")
  :atoms ((account-active "the account is active")
          (verified "the candidate verification matched")
          (version-current "the account and credential versions, and the PHC string, still match the values the hash or verification used")
          (sign-in "the command is a sign-in")
          (obsolete "the verified profile is accepted but obsolete")
          (policy-ok "the new password passed the password policy")
          (candidate-policy-ok "the candidate passes the ADR 0004 password policy")
          (authority-ok "the authority is create-admin with KAC-01, or a redeemed setup token (PST-02)")
          (redeeming "PST-02 is committing")
          (finalizing "KAC-08 is committing")
          (owner-session "the principal is a session principal owned by the subject")
          (session-active "the authorizing session is still active in the final transaction"))
  :rows (("PWD-01" :when ((authority-ok t) (account-active t) (policy-ok t) (version-current t))
                   :note "'no current password' is the state absent.")
         ("PWD-02" :event "verify password"
                   :when ((verified t) (account-active t) (version-current t) (obsolete nil))
                   :note "The clause (obsolete nil) comes from the event cell, 'verify current profile', not from the guard bullet; ADR 0004 says an accepted-profile login does not rehash.")
         ("PWD-03" :event "verify password"
                   :when ((verified t) (account-active t) (version-current t) (sign-in t) (obsolete t))
                   :note "PWD-02, PWD-03 and PWD-05 are one event: a verification of a candidate password.")
         ("PWD-04" :when ((redeeming t) (account-active t) (policy-ok t) (version-current t))
                   :note "'a password is present' is the state present.")
         ("PWD-05" :event "verify password"
                   :when (:or ((verified nil)) ((version-current nil)) ((account-active nil)) ((candidate-policy-ok nil)))
                   :note "'login name unknown, password absent' is the state absent. 'policy rejection' is encoded as candidate-policy-ok: ADR 0004 says 'Password verification rejects a blocked or too-short password and a wrong password'. It is a separate atom from policy-ok, which belongs to the events that set a password.")
         ("PWD-06" :when ((finalizing t)))
         ("PWD-07" :when ((owner-session t) (verified t) (policy-ok t) (account-active t)
                          (version-current t) (session-active t))))
  :otherwise
  (;; verify password
   (:events ("verify password") :states ("absent")
    :when ((verified t) (version-current t) (account-active t) (candidate-policy-ok t)) :kind :stated
    :outcome "PWD-05 failed verification"
    :cite "login name unknown, password absent, mismatch, policy rejection, stale candidate, or non-active account")
   ;; Policy, version and account failures of the events that set a password.
   (:events ("enroll password" "reset password by setup token")
    :when (:or ((policy-ok nil)) ((version-current nil)) ((account-active nil)))
    :kind :not-applicable
    :why "PWD-01 and PWD-04 run only inside a committing PST-02, whose guard already requires these conditions; their failures belong to PST-03")
   (:events ("self-service password change")
    :when (:or ((version-current nil)) ((account-active nil)))
    :kind :stated :outcome "PWD-05 failed verification"
    :cite "login name unknown, password absent, mismatch, policy rejection, stale candidate, or non-active account")
   (:events ("self-service password change") :when ((policy-ok nil)) :kind :stated
    :outcome "password-policy-rejected"
    :cite "a policy failure is =password-policy-rejected=")
   (:events ("self-service password change") :when ((verified nil)) :kind :stated
    :outcome "current-password-rejected"
    :cite "a wrong current password is PWD-05 with =current-password-rejected=")
   (:events ("self-service password change") :when ((session-active nil)) :kind :stated
    :outcome "authentication-failed"
    :cite "A retry after success carries a revoked session and gets =authentication-failed=.")
   (:events ("self-service password change") :when ((owner-session nil)) :kind :stated
    :outcome "forbidden"
    :cite "An API-token principal that sends one gets =forbidden= (=403 forbidden=).")
   (:events ("self-service password change") :states ("absent") :kind :not-applicable
    :why "a session exists only after a sign-in, which needs a password, and no transition removes a password from an account that stays active")
   ;; enroll or reset: which of the two PST-02 applies
   (:events ("enroll password") :states ("present") :kind :stated
    :outcome "PWD-04 applies instead"
    :cite "apply PWD-01 when no password exists or PWD-04 when one does")
   (:events ("reset password by setup token") :states ("absent") :kind :stated
    :outcome "PWD-01 applies instead"
    :cite "apply PWD-01 when no password exists or PWD-04 when one does")
   ;; Applied only by their callers.
   (:events ("enroll password") :when ((authority-ok nil)) :kind :not-applicable
    :why "PWD-01 is applied by create-admin and by PST-02 only; no other caller exists")
   (:events ("reset password by setup token") :when ((redeeming nil)) :kind :not-applicable
    :why "PWD-04 is applied by PST-02 only")
   (:events ("finalize account deletion") :when ((finalizing nil)) :kind :not-applicable
    :why "PWD-06 is applied by KAC-08 only")))

;;; ------------------------------------------------------------------------
;;; Password setup token

(define-machine "koseki/setup-token"
  :file ".plans/characterization/koseki-account-state-model.org"
  :tables ("Setup-token transition inventory")
  :series ("PST")
  ;; "expired" is not a persisted state: an active row whose expiry has passed.
  :states ("absent" "active" "consumed" "revoked")
  :aliases (("active and effective" "active")
            ("any" "absent" "active" "consumed" "revoked")
            ;; PST-05 removes setup-token rows "in any state" (KAC-08), while the
            ;; issuing administrator's idempotency record survives, so a replay
            ;; can name a token whose row is absent.
            ("existing issuance record" "absent" "active" "consumed" "revoked"))
  :atoms ((authorized "administrator with a session principal")
          (account-active "the target or redeeming account is active")
          (idempotency-ok "the idempotency gate permits creation (no identical key inside the window names a committed issuance)")
          (verifier-ok "the token is found, its verifier matches and its key generation is accepted")
          (expired "the token's expiry is at or before now")
          (policy-ok "the new password passed the password policy")
          (version-current "the PHC string was computed for the versions that are still current")
          (superseding "a newer PST-01 for the same subject, or KAC-05, KAC-07, KAC-09 or KAC-11, is committing")
          (floor-passed "the maintenance worker runs, the token is consumed, revoked or expired, and the row's retention floor has passed")
          (finalizing "KAC-08 is finalizing")
          (key-replay "an identical idempotency key already names a committed PST-01 inside the idempotency window"))
  :rows (("PST-01" :when ((authorized t) (account-active t) (idempotency-ok t)))
         ("PST-02" :event "redeem"
                   :when ((verifier-ok t) (expired nil) (account-active t) (policy-ok t) (version-current t)))
         ("PST-03" :event "redeem"
                   :when (:or ((verifier-ok nil)) ((expired t)) ((account-active nil)) ((policy-ok nil)))
                   :note "PST-03 is the failure of the redemption request. The guard lists consumed and revoked; those are states here, so a row for them has no clause to encode (see the stated answers). It does not list a stale PHC version.")
         ("PST-04" :when ((superseding t)))
         ("PST-05" :source ("active" "consumed" "revoked")
                   :when (:or ((floor-passed t)) ((finalizing t)))
                   :note "The Source cell has a semicolon the checker cannot split. 'expired' is an active row with an expiry that has passed. floor-passed folds 'consumed, revoked, or expired' and the retention floor.")
         ("PST-06" :when ((key-replay t))))
  :otherwise
  ((:events ("issue setup token") :states ("absent") :when ((authorized nil)) :kind :stated
    :outcome "forbidden"
    :cite "The =403= therefore comes before a missing validator (=428=), request validation (=422=), lookup (=404=), the revision comparison (=412=), and the last-administrator guard (=409 last_admin=).")
   (:events ("issue setup token") :states ("absent") :when ((account-active nil)) :kind :stated
    :outcome "account-state-conflict"
    :cite "A disabled, deletion-pending, or deleted target returns =account-state-conflict=.")
   (:events ("issue setup token") :states ("absent") :when ((idempotency-ok nil)) :kind :stated
    :outcome "PST-06 replay"
    :cite "an identical idempotency key already names a committed PST-01")
   (:events ("issue setup token") :states ("active" "consumed" "revoked") :kind :not-applicable
    :why "PST-01 creates a new token, which is absent before it")
   ;; Redemption of a row that is absent, consumed or revoked.
   (:events ("redeem") :states ("absent" "consumed" "revoked")
    :when ((verifier-ok t) (expired nil) (account-active t) (policy-ok t)) :kind :stated
    :outcome "generic failure"
    :cite "token absent, bad verifier, unaccepted key, expired, consumed, or revoked; account not active; or password rejected by policy")
   (:events ("supersede or account revocation") :states ("absent" "consumed" "revoked")
    :kind :not-applicable :why "the revocation selects the subject's active tokens only")
   (:events ("supersede or account revocation") :when ((superseding nil)) :kind :not-applicable
    :why "the transition is applied by the transitions that name it")
   (:events ("retention cleanup or finalize deletion") :states ("absent") :kind :not-applicable
    :why "cleanup removes a row that exists")
   (:events ("retention cleanup or finalize deletion") :when ((floor-passed nil) (finalizing nil))
    :kind :not-applicable
    :why "cleanup selects rows that are past their retention floor, and finalization selects the deleted subject's rows")
   (:events ("replay secret issuance") :when ((key-replay nil)) :kind :not-applicable
    :why "the transition is the replay of a committed issuance; without one the request is PST-01")))

;;; ------------------------------------------------------------------------
;;; Browser session

(define-machine "koseki/session"
  :file ".plans/characterization/koseki-account-state-model.org"
  :tables ("Session transition inventory")
  :series ("SES")
  :retired ("SES-08")
  ;; A removed row is absent. "expired" is an active row that is not effective.
  :states ("absent" "active" "revoked")
  :aliases (("active and effective" "active")
            ("active set" "active")
            ("expired" "active")
            ("any" "active" "revoked"))
  :atoms ((password-verified "PWD-02 or PWD-03 succeeds")
          (account-active "the account is active")
          (verifier-ok "the verifier matches the named accepted key")
          (effective "the session is active and effective under the pure rule: inside the absolute and the idle lifetime")
          (csrf-ok "the CSRF and origin policy passes when the request is unsafe")
          (session-principal "the principal is a session principal")
          (authorized "the owner with a session principal selects one of its own, or an administrator selects a session of the named subject (an API-token administrator only for another subject)")
          (trigger "KAC-05, KAC-07, KAC-09, KAC-11, PWD-04 or PWD-07 is committing")
          (floor-passed "the maintenance worker runs and the row's retention floor has passed")
          (finalizing "KAC-08 is committing")
          (observed "an authentication presented the session with a matching verifier, or the maintenance worker found it in a run"))
  :rows (("SES-01" :when ((password-verified t) (account-active t)))
         ("SES-02" :when ((verifier-ok t) (effective t) (account-active t) (csrf-ok t)))
         ("SES-03" :when ((session-principal t) (effective t) (account-active t)))
         ("SES-04" :when ((authorized t)))
         ("SES-05" :when ((trigger t)))
         ("SES-06" :event "authenticate"
                   :when (:or ((verifier-ok nil)) ((effective nil)) ((account-active nil)))
                   :note "SES-06 is the rejection of the authentication SES-02 accepts. The guard has no CSRF clause. 'revoked state' is the state revoked.")
         ("SES-07" :when ((floor-passed t)))
         ("SES-09" :when ((finalizing t)))
         ("SES-10" :when ((effective nil) (observed t))))
  :otherwise
  (;; SES-01
   (:events ("issue after login") :states ("absent")
    :when (:or ((password-verified nil)) ((account-active nil))) :kind :stated
    :outcome "authentication-failed"
    :cite "at sign-in, the generic =authentication-failed= without identifying the guard")
   (:events ("issue after login") :states ("active" "revoked") :kind :not-applicable
    :why "a sign-in creates a new session with a new UUIDv7, which is absent before it")
   ;; authenticate: a row that is absent or revoked
   (:events ("authenticate") :states ("absent" "revoked")
    :when ((verifier-ok t) (effective t) (account-active t)) :kind :stated
    :outcome "authentication-failed"
    :cite "absent record, bad verifier, unaccepted key, revoked state, expiry, or non-active account")
   ;; rotate
   (:events ("rotate") :when ((session-principal nil)) :kind :stated :outcome "forbidden"
    :cite "An API-token principal that sends one gets =forbidden= (=403 forbidden=).")
   (:events ("rotate") :states ("revoked") :kind :stated :outcome "authentication-failed"
    :cite "a retry carries the old, now revoked, session, so it gets =authentication-failed=")
   (:events ("rotate") :states ("absent") :kind :not-applicable
    :why "the request authenticates first (SES-02); an absent session is refused by SES-06 before the rotation runs")
   (:events ("rotate") :states ("active") :when (:or ((effective nil)) ((account-active nil)))
    :kind :not-applicable
    :why "a session that is not effective, or an account that is not active, is refused by authentication (SES-06) before the rotation runs")
   ;; revoke one
   (:events ("revoke one") :when ((authorized nil)) :kind :stated :outcome "forbidden or not-found"
    :cite "An administrator whose principal is an API token gets =forbidden= when the named subject is its own.")
   (:events ("revoke one") :states ("absent") :kind :stated :outcome "not-found"
    :cite "An absent or foreign identifier returns =not-found=.")
   (:events ("revoke one") :states ("revoked") :when ((authorized t)) :kind :stated :outcome "unchanged"
    :cite "An owned session that is already revoked or expired returns =unchanged= with no write.")
   (:events ("revoke one") :states ("active") :when ((effective nil)) :kind :stated
    :outcome "unchanged"
    :cite "An owned session that is already revoked or expired returns =unchanged= with no write.")
   ;; bulk account revocation
   (:events ("bulk account revocation") :states ("revoked") :kind :stated :outcome "unchanged"
    :cite "Already revoked or expired rows never become effective.")
   (:events ("bulk account revocation") :states ("absent") :kind :not-applicable
    :why "the revocation selects the subject's active sessions")
   (:events ("bulk account revocation") :when ((trigger nil)) :kind :not-applicable
    :why "the transition is applied by the transitions that name it")
   ;; retention cleanup, finalization, revocation on expiry
   (:events ("retention cleanup") :states ("absent" "active") :kind :not-applicable
    :why "cleanup selects revoked rows only")
   (:events ("retention cleanup") :when ((floor-passed nil)) :kind :not-applicable
    :why "cleanup selects rows whose retention floor has passed")
   (:events ("finalize account deletion") :states ("absent") :kind :not-applicable
    :why "finalization removes the rows the subject has")
   (:events ("finalize account deletion") :when ((finalizing nil)) :kind :not-applicable
    :why "SES-09 is applied by KAC-08 only")
   (:events ("revoke on observed expiry") :states ("absent" "revoked") :kind :not-applicable
    :why "the write is conditional on the row still being active")
   (:events ("revoke on observed expiry") :states ("active")
    :when (:or ((effective t)) ((observed nil))) :kind :not-applicable
    :why "the transition selects sessions that are expired and were observed by an authentication or a maintenance run")))

;;; ------------------------------------------------------------------------
;;; API token

(define-machine "koseki/token"
  :file ".plans/characterization/koseki-account-state-model.org"
  :tables ("Token transition inventory")
  :series ("TOK")
  :states ("absent" "active" "revoked")
  :aliases (("active and effective" "active")
            ("active set" "active")
            ("expired" "active")
            ("existing issuance record" "active" "revoked")
            ("any" "active" "revoked"))
  :atoms ((session-principal "the principal is a session principal")
          (owned "the token named in the request belongs to the principal's subject")
          (account-active "the account is active")
          (grant-ok "the requested grant is a subset of the creator's current membership")
          (request-valid "the label is valid, and expires_at, if supplied, is in the future")
          (below-limit "the subject's counted tokens number fewer than koseki.api-tokens.max-per-subject, read in the insert transaction")
          (idempotency-ok "the idempotency gate permits creation")
          (verifier-ok "the verifier matches the named accepted key")
          (effective "the token is active and not expired at now (it has no expires_at, or now is before it)")
          (permission-ok "the fixed grant intersected with current membership permits the operation")
          (authorized "the owner with a session principal selects one of its own, or an administrator selects a token of the named subject (an API-token administrator only for another subject)")
          (trigger "KAC-05, KAC-07, KAC-09 or KAC-11 is committing")
          (floor-passed "the maintenance worker runs and the row's retention floor has passed")
          (finalizing "KAC-08 is committing")
          (swept "the maintenance worker found the token in a run")
          (session-effective "the request authenticates: its session is still effective")
          (key-replay "an identical idempotency key already names a committed TOK-01 or TOK-03 inside the window"))
  :rows (("TOK-01" :when ((session-principal t) (account-active t) (grant-ok t) (request-valid t)
                          (idempotency-ok t) (below-limit t)))
         ("TOK-02" :event "authenticate"
                   :when ((verifier-ok t) (effective t) (account-active t) (permission-ok t)))
         ("TOK-03" :when ((session-principal t) (owned t) (effective t) (account-active t) (idempotency-ok t))
                   :note "The request supplies no grant, label or expiry.")
         ("TOK-04" :when ((authorized t)))
         ("TOK-05" :when ((trigger t)))
         ("TOK-06" :event "authenticate"
                   :when (:or ((verifier-ok nil)) ((effective nil)) ((account-active nil)) ((permission-ok nil)))
                   :note "TOK-06 is the rejection of the authentication TOK-02 accepts. 'revoked state' is the state revoked.")
         ("TOK-07" :when ((floor-passed t)))
         ("TOK-08" :when ((session-effective t) (key-replay t))
                   :note "One row for TOK-01 and TOK-03 replays. It is bound to its own event; the replay of each is a stated answer on the issue and the rotate event.")
         ("TOK-09" :when ((finalizing t)))
         ("TOK-10" :when ((effective nil) (swept t))))
  :otherwise
  (;; issue token
   (:events ("issue token") :states ("absent") :when ((session-principal nil)) :kind :stated
    :outcome "forbidden"
    :cite "An API-token principal that sends one gets =forbidden= (=403 forbidden=).")
   (:events ("issue token") :states ("absent") :when ((account-active nil)) :kind :stated
    :outcome "refused"
    :cite "Only an active account may create a session, token, or request context.")
   (:events ("issue token") :states ("absent") :when ((grant-ok nil)) :kind :stated
    :outcome "validation-failed"
    :cite "A grant that names a permission the creator lacks is =validation-failed=.")
   (:events ("issue token") :states ("absent") :when ((below-limit nil)) :kind :stated
    :outcome "api-token-limit-reached"
    :cite "At the limit the outcome is =api-token-limit-reached= and nothing is written.")
   (:events ("issue token" "rotate") :when ((idempotency-ok nil)) :kind :stated
    :outcome "TOK-08 replay"
    :cite "an identical idempotency key already names a committed TOK-01 or TOK-03")
   (:events ("issue token") :states ("active" "revoked") :kind :not-applicable
    :why "TOK-01 creates a new token, which is absent before it")
   ;; authenticate on a row that is absent or revoked
   (:events ("authenticate") :states ("absent" "revoked")
    :when ((verifier-ok t) (effective t) (account-active t) (permission-ok t)) :kind :stated
    :outcome "authentication-failed"
    :cite "absent record, bad verifier, unaccepted key, revoked state, expiry, non-active account, or insufficient effective permission")
   ;; rotate
   (:events ("rotate") :when ((session-principal nil)) :kind :stated :outcome "forbidden"
    :cite "An API-token principal that sends one gets =forbidden= (=403 forbidden=).")
   (:events ("rotate") :states ("revoked") :when ((owned t) (idempotency-ok t)) :kind :stated
    :outcome "token-not-effective"
    :cite "A token that is revoked or expired returns =token-not-effective=.")
   (:events ("rotate") :states ("active") :when ((owned t) (effective nil)) :kind :stated
    :outcome "token-not-effective"
    :cite "A token that is revoked or expired returns =token-not-effective=.")
   (:events ("rotate") :when ((session-principal t) (owned nil) (idempotency-ok t)) :kind :stated
    :outcome "not-found"
    :cite "token-not-effective | not-found | validation-failed | forbidden")
   (:events ("rotate") :states ("absent") :when ((session-principal t) (idempotency-ok t)) :kind :stated
    :outcome "not-found"
    :cite "token-not-effective | not-found | validation-failed | forbidden")
   (:events ("issue token") :states ("absent") :when ((request-valid nil)) :kind :stated
    :outcome "validation-failed"
    :cite-file ".plans/decisions/0018-shared-behavior-libraries-and-conformance-suites.org"
    :cite "Body parse and request validation | Request only, no stored state | =400 malformed_request=, =validation-failed=")
   (:events ("rotate") :states ("active") :when ((account-active nil)) :kind :not-applicable
    :why "an account that is not active has no effective bearer (invariant 2): the session is refused by authentication before the rotation runs")
   ;; revoke one
   (:events ("revoke one") :when ((authorized nil)) :kind :stated :outcome "forbidden or not-found"
    :cite "An administrator whose principal is an API token gets =forbidden= when the named subject is its own.")
   (:events ("revoke one") :states ("absent") :kind :stated :outcome "not-found"
    :cite "An absent or foreign identifier returns =not-found=.")
   (:events ("revoke one") :states ("revoked") :when ((authorized t)) :kind :stated :outcome "unchanged"
    :cite "An owned token that is already revoked or expired returns =unchanged= with no write.")
   (:events ("revoke one") :states ("active") :when ((effective nil)) :kind :stated
    :outcome "unchanged"
    :cite "An owned token that is already revoked or expired returns =unchanged= with no write.")
   ;; bulk, retention, finalization, sweep
   (:events ("bulk account revocation") :states ("absent" "revoked") :kind :not-applicable
    :why "the revocation selects the subject's active tokens")
   (:events ("bulk account revocation") :when ((trigger nil)) :kind :not-applicable
    :why "the transition is applied by the transitions that name it")
   (:events ("retention cleanup") :states ("absent") :kind :not-applicable
    :why "cleanup removes a row that exists")
   (:events ("retention cleanup") :when ((floor-passed nil)) :kind :not-applicable
    :why "cleanup selects rows whose retention floor has passed")
   (:events ("finalize account deletion") :states ("absent") :kind :not-applicable
    :why "finalization removes the rows the subject has")
   (:events ("finalize account deletion") :when ((finalizing nil)) :kind :not-applicable
    :why "TOK-09 is applied by KAC-08 only")
   (:events ("revoke on swept expiry") :states ("absent" "revoked") :kind :not-applicable
    :why "the write is conditional on the row still being active")
   (:events ("revoke on swept expiry") :states ("active")
    :when (:or ((effective t)) ((swept nil))) :kind :not-applicable
    :why "the transition selects expired tokens that the maintenance worker found")
   ;; replay secret issuance
   (:events ("replay secret issuance") :states ("absent") :kind :not-applicable
    :why "the committed issuance created the token; its row outlives the 24-hour window because the retention floor is at least 30 days")
   (:events ("replay secret issuance") :when (:or ((key-replay nil)) ((session-effective nil)))
    :kind :not-applicable
    :why "the transition is the replay of a committed issuance by a request that authenticates; otherwise the request is TOK-01 or TOK-03, or fails authentication")))

;;; ------------------------------------------------------------------------
;;; Verifier-key acceptance

(define-machine "koseki/key"
  :file ".plans/characterization/koseki-account-state-model.org"
  :tables ("Key transition inventory")
  :series ("KEY")
  :states ("none" "current" "current plus previous")
  :aliases (("any" "none" "current" "current plus previous"))
  :atoms ((config-valid "the supplied generations are valid: none missing, ambiguous, unknown, duplicate or prematurely retired")
          (change "what the supplied configuration does to the generations" :initial :rotate :retire :unchanged))
  :rows (("KEY-01" :event "boot with a supplied key configuration"
                   :when ((config-valid t) (change :initial)))
         ("KEY-02" :event "boot with a supplied key configuration"
                   :source ("current" "current plus previous")
                   :when ((config-valid t) (change :rotate))
                   :note "The Source cell 'current, optional previous' is one pair of states. 'allowed only when no artifact depends on the older generation' is a premature retirement, which KEY-04 rejects: it is in config-valid.")
         ("KEY-03" :event "boot with a supplied key configuration"
                   :when ((config-valid t) (change :retire))
                   :note "'only when no artifact depends on it' is in config-valid, as for KEY-02.")
         ("KEY-04" :event "boot with a supplied key configuration"
                   :when ((config-valid nil))))
  :otherwise
  ((:states ("none") :when ((config-valid t) (change :rotate :retire :unchanged))
    :kind :not-applicable
    :why "before the first accepted configuration no generation exists: the only change is the initial one")
   (:states ("current") :when ((config-valid t) (change :initial :retire)) :kind :not-applicable
    :why "a current generation exists and no previous one: the change cannot be initial and there is nothing to retire")
   (:states ("current plus previous") :when ((config-valid t) (change :initial)) :kind :not-applicable
    :why "generations exist: the change cannot be initial")))

;;; ------------------------------------------------------------------------
;;; Deletion work

(define-machine "koseki/deletion"
  :file ".plans/characterization/koseki-account-state-model.org"
  :tables ("Deletion transition inventory")
  :series ("DEL")
  :states ("absent" "pending" "leased" "retry" "blocked" "completed")
  :terminal ("completed")
  :atoms ((admitting "the guards of KAC-07, KAC-09 or KAC-11 hold (and no deletion operation exists for the subject: the state absent)")
          (claimable "the claim gate is open, the operation is due, the account is deletion-pending and the conditional claim succeeds")
          (lease-valid "the lease token is current and unexpired")
          (in-snapshot "the participant belongs to the snapshot")
          (unacknowledged "the participant is unacknowledged")
          (port-result "what the port or the worker reports for a participant call" :acknowledged :no-data :retryable :not-in-build)
          (count-after "the failure count the failure is charged to, after this failure, against koseki.deletion.max-attempts" :below :at-or-above)
          (authorized "an administrator requests the resumption")
          (idempotency-ok "the idempotency gate permits it")
          (expired "the stored lease expiry is at or before now")
          (token-same "the conditional write names the stored, expired token")
          (account-pending "the account remains deletion-pending")
          (finalization-ok "every snapshotted participant is acknowledged or recorded not-in-build, and no participant of the running build is unacknowledged")
          (drain "the worker's drain has requested cancellation")
          (in-call "the worker is inside a participant call"))
  :rows (("DEL-01" :when ((admitting t)))
         ("DEL-02" :when ((claimable t)))
         ("DEL-03" :event "port result"
                   :when ((lease-valid t) (in-snapshot t) (port-result :acknowledged :no-data))
                   :note "DEL-03, DEL-04, DEL-05 and DEL-10 are one event: the worker records what a participant call, or the port, answered. 'purged' and 'already-purged' are :acknowledged.")
         ("DEL-04" :event "port result"
                   :when ((lease-valid t) (port-result :retryable) (count-after :below))
                   :note "A failed DEL-08 attempt is the same transition with the finalization failure count; 'any other success without a receipt' is handled as a retryable failure. Both are folded into :retryable.")
         ("DEL-05" :event "port result"
                   :when ((lease-valid t) (in-snapshot t) (unacknowledged t) (port-result :not-in-build)))
         ("DEL-06" :when ((authorized t) (idempotency-ok t)))
         ("DEL-07" :when ((expired t) (token-same t) (account-pending t))
                   :note "The three cases (free, charged below the limit, charged at the limit) are in the rule section and not in the table: one row, three outcomes.")
         ("DEL-08" :when ((lease-valid t) (finalization-ok t)))
         ("DEL-09" :when ((lease-valid t) (drain t) (in-call nil)))
         ("DEL-10" :event "port result"
                   :when ((lease-valid t) (port-result :retryable) (count-after :at-or-above))))
  :never ((:when ((in-snapshot nil)) :why "the worker calls only the unsettled participants of the snapshot, so a port result never names a participant outside it"))
  :otherwise
  (;; DEL-01
   (:events ("deletion admitted") :states ("pending" "leased" "retry" "blocked" "completed")
    :kind :stated :outcome "KAC-10: the existing operation"
    :cite "One creates DEL-01; the other applies KAC-10 and returns the same operation.")
   (:events ("deletion admitted") :when ((admitting nil)) :kind :not-applicable
    :why "the transition is applied when a deletion request or re-admission is admitted")
   ;; DEL-02
   (:events ("worker claim") :when ((claimable nil)) :kind :not-applicable
    :why "the claim selects the operations that are due, with the gate open and the account deletion-pending; the others are unchanged")
   (:events ("worker claim") :states ("absent" "leased" "blocked" "completed") :kind :not-applicable
    :why "the claim selects operations in pending or retry only")
   ;; port result
   (:events ("port result") :states ("leased") :when ((lease-valid nil)) :kind :stated
    :outcome "stale-lease"
    :cite "Its late result is then =stale-lease=")
   (:events ("port result" "finalize all acknowledgements" "drain release")
    :states ("pending" "retry" "blocked" "completed") :kind :stated :outcome "stale-lease"
    :cite "A stale deletion lease changes no checkpoint or account state")
   (:events ("port result" "finalize all acknowledgements" "drain release" "recover expired lease")
    :states ("absent") :kind :not-applicable
    :why "no operation row exists, so there is no lease")
   (:events ("port result") :states ("leased")
    :when ((port-result :not-in-build) (unacknowledged nil)) :kind :stated
    :outcome "stays acknowledged"
    :cite "A participant that acknowledged and was later dropped from the build stays acknowledged.")
   ;; DEL-06
   (:events ("resume after intervention") :when ((authorized nil)) :kind :stated
    :outcome "forbidden"
    :cite-file ".plans/decisions/0018-shared-behavior-libraries-and-conformance-suites.org"
    :cite "Stage 1 makes every authorization decision that needs only the principal and the request: the permission the operation requires, the kind of principal it requires")
   (:events ("resume after intervention") :states ("absent") :when ((authorized t)) :kind :stated
    :outcome "operation-not-found"
    :cite-file ".plans/decisions/0018-shared-behavior-libraries-and-conformance-suites.org"
    :cite "Lookup and visibility | In the transaction | =404 not_found=")
   (:events ("resume after intervention") :states ("blocked" "pending" "leased" "retry" "completed")
    :when ((idempotency-ok nil))
    :kind :stated :outcome "the stored response (replay)"
    :cite "Replay: the idempotency rule applies")
   (:events ("resume after intervention") :states ("pending" "leased" "retry" "completed")
    :when ((idempotency-ok t)) :kind :stated :outcome "operation-not-blocked"
    :cite "An operation that is not blocked returns =operation-not-blocked= with no write.")
   ;; DEL-07
   (:events ("recover expired lease") :states ("pending" "retry" "blocked" "completed")
    :kind :not-applicable :why "only a leased operation has a lease to expire")
   (:events ("recover expired lease") :states ("leased")
    :when (:or ((expired nil)) ((token-same nil)) ((account-pending nil)))
    :kind :not-applicable
    :why "recovery selects expired leases of deletion-pending accounts and is conditional on the token it read; otherwise the row is unchanged")
   ;; DEL-08
   (:events ("finalize all acknowledgements") :states ("leased") :when ((lease-valid nil))
    :kind :stated :outcome "stale-lease"
    :cite "A stale deletion lease changes no checkpoint or account state")
   (:events ("finalize all acknowledgements") :states ("leased") :when ((finalization-ok nil))
    :kind :stated :outcome "deletion remains pending"
    :cite "DEL-08 fails closed; deletion remains pending.")
   ;; DEL-09
   (:events ("drain release") :states ("leased") :when ((lease-valid nil)) :kind :stated
    :outcome "stale-lease"
    :cite "or it is =stale-lease= and DEL-07 recovers after restart")
   (:events ("drain release") :states ("leased") :when ((drain nil)) :kind :stated
    :outcome "no release"
    :cite "DEL-09 applies only in drain.")
   (:events ("drain release") :states ("leased") :when ((in-call t)) :kind :stated
    :outcome "released after the call returns"
    :cite "When it returns, the worker records its result (DEL-03, DEL-04, or DEL-10) and then releases.")))

;;; ------------------------------------------------------------------------
;;; Audit events

(define-machine "koseki/audit"
  :file ".plans/characterization/koseki-account-state-model.org"
  :tables ("Audit event machine")
  :series ("AUD")
  :states ("absent" "present")
  :atoms ((appending "a transition that names an audit event is committing")
          (past-retention "the maintenance worker runs and the event's timestamp is older than koseki.audit.retention-days"))
  :rows (("AUD-01" :when ((appending t)))
         ("AUD-02" :when ((past-retention t))))
  :otherwise
  ((:events ("append event") :states ("present") :kind :not-applicable
    :why "an append inserts a new event, which is absent before it")
   (:events ("append event") :when ((appending nil)) :kind :not-applicable
    :why "an event is appended by the transitions that name one")
   (:events ("retention purge") :states ("absent") :kind :not-applicable
    :why "the purge deletes an event that exists")
   (:events ("retention purge") :when ((past-retention nil)) :kind :not-applicable
    :why "the purge selects events older than the retention period")))

;;; ------------------------------------------------------------------------
;;; Idempotency records

(define-machine "koseki/idempotency"
  :file ".plans/characterization/koseki-account-state-model.org"
  :tables ("Idempotency record machine")
  :series ("IDM")
  :states ("present")
  :aliases (("present and expired (ADR 0003)" "present"))
  :atoms ((record-expired "the record was stored 24 hours or more before now"))
  :rows (("IDM-01" :when ((record-expired t))
                   :note "'the Koseki maintenance worker runs' is the selector, not a clause."))
  :otherwise
  ((:when ((record-expired nil)) :kind :not-applicable
    :why "the maintenance pass selects expired records only")))

;;; ------------------------------------------------------------------------
;;; Reconciliation

;;; The table has no Source column: the machine has one state. Its five rows
;;; are findings about one subject in one participant database, read as one
;;; event, so that the checker can ask whether every combination of
;;; receipt, subject state and acknowledgement is a finding or is dealt with.
(define-machine "koseki/reconciliation"
  :file ".plans/characterization/koseki-account-state-model.org"
  :tables ("Tombstone authority and reconciliation")
  :series ("REC")
  :states ("*")
  :atoms ((receipt "a receipt for the subject exists in this participant database")
          (subject "the subject as Koseki knows it" :live :pending :deleted :unknown)
          (acknowledged "a deletion-pending operation records this participant as acknowledged")
          (data "this participant database holds data rows for the subject"))
  :rows (("REC-01" :event "reconcile a participant database"
                   :when ((receipt t) (subject :live))
                   :note "'live' is active or disabled. The Finding cells are read as conditions on (receipt, subject, acknowledged, data); the five rows are one event.")
         ("REC-02" :event "reconcile a participant database"
                   :when ((receipt t) (subject :unknown))
                   :note "'unknown' is no account in any state and no tombstone.")
         ("REC-03" :event "reconcile a participant database"
                   :when ((receipt nil) (subject :deleted))
                   :note "'deleted' is a Koseki tombstone.")
         ("REC-04" :event "reconcile a participant database"
                   :when ((receipt nil) (subject :pending) (acknowledged t)))
         ("REC-05" :event "reconcile a participant database"
                   :when ((data t) (subject :unknown))
                   :note "The Finding does not mention a receipt. The model orders the steps: 'REC-05 runs last, so it counts only subjects that no earlier step dealt with'."))
  :never ((:when ((receipt t) (data t)) :why "the fence: a participant writes no row for a subject that has a receipt, and holds at most one receipt per subject, so a receipt and data rows for one subject cannot coexist"))
  :otherwise
  ((:when ((receipt t) (subject :pending :deleted)) :kind :stated :outcome "no action"
    :cite "A receipt whose subject is =deletion-pending= or =deleted= in Koseki needs no action.")
   (:when ((receipt nil) (subject :pending) (acknowledged nil)) :kind :stated
    :outcome "no action"
    :cite "A deletion-pending operation with an unacknowledged participant needs none either: the deletion worker calls that participant.")
   (:when ((receipt nil) (subject :live)) :kind :not-applicable
    :why "a live account without a receipt is consistent: there is no finding to act on")
   (:when ((receipt nil) (subject :unknown) (data nil)) :kind :not-applicable
    :why "a subject Koseki does not know, with no receipt and no data in this database, is nothing to find")))
