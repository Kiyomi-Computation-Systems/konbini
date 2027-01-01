(in-package #:konbini.service.koseki)

;;;; The steps of the lease of a deletion operation (DEL-02 to DEL-05, DEL-07, DEL-09, DEL-10; ADR
;;;; 0012, "Leases, retries, and blocking"; ADR 0007, "Leased work"). Shell.
;;;;
;;;; konbini.lib.leases decides and has no table: two functions of this file turn a DELETION-OPERATION
;;;; into its LEASE and a LEASE back into columns, and each step calls the library's function by name:
;;;; CLAIM, CHECKPOINT, FAIL, RELEASE and RECOVER.
;;;;
;;;; CONNECTION is in the write transaction that reads, decides and writes, once and conditionally: any
;;;; other is a TYPE-ERROR (RECOVER-DELETIONS! alone opens its own). POLICY is that of DELETION-POLICY,
;;;; BUILD the identifiers of the running build, NOW Unix milliseconds. The four steps of the holder
;;;; answer :STALE-LEASE, with nothing written, unless TOKEN is that of the operation's lease and NOW is
;;;; before its expiry (decision 31 of the Phase 3 plan). A token is never logged, answered or put in a
;;;; condition.

(defun claim-deletion! (connection policy &key build token generation now claims-open?)
  "DEL-02: claim the operation that is next. Its identifier, or NIL when there is none to claim.

Among those that are pending or in retry, whose due time is NOW or before and whose account is
deletion-pending, the first by: process recoveries above 0, then due longest, then identifier. NIL too
while a lease of GENERATION that has not expired stands, and when CLAIMS-OPEN?, a function of no argument
that is asked last and inside this transaction, is false.

The operation is then leased with TOKEN, a new unguessable text, for GENERATION, the process generation,
until NOW and the lease's life; its attempts are one more, its reason is gone and its participants are
those of SNAPSHOT-AT-CLAIM. The process recoveries stay."
  (declare (ignore connection policy build token generation now claims-open?))
  (%not-built 'claim-deletion!))

(defun acknowledge-participant! (connection policy &key operation participant token now)
  "DEL-03: the participant PARTICIPANT of OPERATION has confirmed. :CHECKPOINTED or :STALE-LEASE. The
participant is acknowledged, settled at NOW, the lease runs from NOW again and the process recoveries are
0. For one that is acknowledged already its row stays as it was. No other participant changes."
  (declare (ignore connection policy operation participant token now))
  (%not-built 'acknowledge-participant!))

(defun record-not-in-build! (connection policy &key operation participant token now)
  "DEL-05: the running build does not contain PARTICIPANT of OPERATION. :CHECKPOINTED or :STALE-LEASE. The
participant is not_in_build, settled at NOW, and the process recoveries are 0. The lease is not renewed
and no failure is counted. One that is acknowledged stays acknowledged, and one that is not_in_build
stays as it was."
  (declare (ignore connection policy operation participant token now))
  (%not-built 'record-not-in-build!))

(defun fail-deletion! (connection policy &key operation build reason token now)
  "DEL-04 and DEL-10: what the holder tried has failed for REASON, a text that EVENT-CODE? takes. The
failure is charged to CHARGE-TARGET of the participants and BUILD, or to the finalization count. :RETRY
while that count is below the limit, due after the policy's pause; :BLOCKED at the limit or above it, also
when the limit was lowered; or :STALE-LEASE. REASON is stored, the lease is over, the process recoveries
are 0, and what has been acknowledged stays. The second value is the participant that was charged, or NIL
for the finalization."
  (declare (ignore connection policy operation build reason token now))
  (%not-built 'fail-deletion!))

(defun release-deletion! (connection policy &key operation token now)
  "DEL-09: the holder gives OPERATION back at a drain. :RELEASED or :STALE-LEASE. It is in retry, due at
NOW, without a reason; no failure is counted, the process recoveries stay and the attempt is not given
back."
  (declare (ignore connection policy operation token now))
  (%not-built 'release-deletion!))

(defun recover-deletions! (connection policy &key build generation now)
  "DEL-07 for every lease that has expired at NOW, on CONNECTION in no transaction: one read of the
expired ones first, so that a look at nothing takes no write lock; then one write transaction for each,
conditional on the token and the expiry that were read. A list of (ID OUTCOME PARTICIPANT), '() when
nothing had expired or another runner was first. OUTCOME is one of

  :FREE              the lease was of another generation than GENERATION and the process recoveries are
                     below the policy's limit: retry, due at NOW, one process recovery more, no failure
  :CHARGED-RETRY     any other expiry, with the count then below the limit: retry after the pause
  :CHARGED-TERMINAL  the same at the limit or above it: blocked, with the reason \"lease_expired\"

PARTICIPANT is the one that CHARGE-TARGET names, or NIL for the finalization count and for :FREE. It never
asks the claim gate. Both workers call it."
  (declare (ignore connection policy build generation now))
  (%not-built 'recover-deletions!))
