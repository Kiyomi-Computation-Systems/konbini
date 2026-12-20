;;;; Declarations for .plans/characterization/shimbun-feed-state-model.org.
;;;; DECLARING.org explains the form.

(in-package #:transition-tables)

;;; ------------------------------------------------------------------------
;;; Subscription

(define-machine "shimbun/subscription"
  :file ".plans/characterization/shimbun-feed-state-model.org"
  :tables ("Subscription transition table")
  :series ("SUB")
  :states ("absent" "enabled" "disabled" "removed")
  :terminal ("removed")
  :terminal-exits ("SUB-09")
  :atoms ((receipt "a deletion receipt exists for the subject (the fence)")
          (request-valid "valid anonymous URL and visibility")
          (categories-ok "every category the request names is the subject's")
          (owned "the request subject owns the subscription")
          (etag-matches "the presented ETag equals the ETag of the current revision, feed_url and fetch_status")
          (has-live "the subject has a live subscription to the source selected by the URL and visibility")
          (below-limit "the subject's live subscription count is below the limit")
          (toggles "the replacement changes the enabled state")
          (differs "the desired representation differs from the stored one")
          (write-guards "the tag, category or import request's own guards hold, fence included")
          (changes-subscription "the write changes this subscription's tags or category links"))
  :never ((:when ((toggles t) (differs nil))
           :why "a replacement that changes the enabled state is a different representation")
          (:when ((differs nil) (categories-ok nil))
           :why "an identical representation names only the categories the subscription already links, and the subject owns them"))
  :rows (("SUB-01" :when ((receipt nil) (request-valid t) (categories-ok t) (has-live nil)
                          (below-limit t))
                   :note "The fence guard comes from the sentence above the table: every request row except SUB-02 has it. The row's 'natural-key and subject/source claims succeed' is not an atom: a failed natural-key claim selects the existing source ('create/select source', and 'One shared source is selected'), and the subject/source claim cannot fail once has-live is nil in the same transaction.")
         ("SUB-02" :when ((owned t)))
         ("SUB-03" :event "replace-subscription"
                   :when ((receipt nil) (owned t) (categories-ok t) (etag-matches t)
                          (toggles nil) (differs t))
                   :note "Fence guard from the sentence above the table. 'without changing enabled state' is toggles=nil.")
         ("SUB-04" :event "replace-subscription"
                   :when ((receipt nil) (owned t) (etag-matches t) (toggles nil) (differs nil))
                   :note "Fence guard from the sentence above the table. The row has no category guard; see :never.")
         ("SUB-05" :event "replace-subscription"
                   :when ((receipt nil) (owned t) (categories-ok t) (etag-matches t) (toggles t))
                   :note "'disable through replacement' is the replacement event whose desired state differs. Fence guard from the sentence above the table.")
         ("SUB-06" :event "replace-subscription"
                   :when ((receipt nil) (owned t) (categories-ok t) (etag-matches t) (toggles t))
                   :note "'enable through replacement' is the replacement event whose desired state differs. Fence guard from the sentence above the table.")
         ("SUB-07" :when ((receipt nil) (owned t) (etag-matches t))
                   :note "Fence guard from the sentence above the table.")
         ("SUB-08" :when ((receipt nil) (request-valid t) (categories-ok t) (has-live t))
                   :note "Fence guard from the sentence above the table, which names SUB-08. Request validation and category lookup come first in the stage order: 'the fence's entry check, request validation (=validation-failed=), ... then lookup and visibility, which is =subscription-not-found= and, for a category the request names, =category-not-found=; ... then the row's own guards and effects (=existing-subscription=, ...)'.")
         ("SUB-09" :source ("enabled" "disabled" "removed") :when ()
                   :note "Source cell is 'any, including removed'; absent is not a row the subject has. The guard 'deletion transaction for the owning subject' is the event itself.")
         ("SUB-10" :when ((write-guards t) (changes-subscription t)))
         ("SUB-11" :when ((write-guards t) (changes-subscription t))))
  :otherwise
  ((:events ("subscribe-source" "replace-subscription" "unsubscribe-source")
    :when ((receipt t)) :kind :stated :outcome "subject-deleted"
    :cite "If a receipt exists the outcome is =subject-deleted=")
   (:events ("read-subscription" "replace-subscription" "unsubscribe-source")
    :states ("absent" "removed") :kind :stated :outcome "subscription-not-found"
    :cite "A foreign, removed, or random subscription has the same local =subscription-not-found= outcome.")
   (:events ("read-subscription" "replace-subscription" "unsubscribe-source")
    :states ("enabled" "disabled") :when ((owned nil)) :kind :stated
    :outcome "subscription-not-found"
    :cite "A foreign, removed, or random subscription has the same local =subscription-not-found= outcome.")
   (:events ("replace-subscription") :states ("enabled" "disabled")
    :when ((categories-ok nil)) :kind :stated :outcome "category-not-found"
    :cite "for a category the request names, =category-not-found=")
   (:events ("replace-subscription") :states ("enabled" "disabled")
    :when ((categories-ok t) (etag-matches nil)) :kind :stated
    :outcome "revision-precondition-failed"
    :cite "then the ETag comparison (=revision-precondition-failed=)")
   (:events ("unsubscribe-source") :states ("enabled" "disabled")
    :when ((etag-matches nil)) :kind :stated :outcome "revision-precondition-failed"
    :cite "then the ETag comparison (=revision-precondition-failed=)")
   (:events ("subscribe-source") :when ((request-valid nil))
    :kind :stated :outcome "validation-failed"
    :cite "request validation (=validation-failed=)")
   (:events ("subscribe-source") :when ((categories-ok nil))
    :kind :stated :outcome "category-not-found"
    :cite "otherwise =category-not-found=, and nothing is written")
   (:events ("subscribe-source") :states ("absent") :when ((below-limit nil))
    :kind :stated :outcome "subscription-limit-reached"
    :cite "=subscribe-source= returns =subscription-limit-reached= and writes nothing")
   (:events ("subscribe-source") :states ("absent") :when ((has-live t)) :kind :not-applicable
    :why "a live subscription to the selected source means the subscription is not absent; that case is SUB-08")
   (:events ("subscribe-source") :states ("enabled" "disabled") :when ((has-live nil))
    :kind :not-applicable
    :why "the subscription is the subject's live subscription to the selected source, so has-live is true")
   (:events ("subscribe-source") :states ("removed") :kind :stated
    :outcome "a new subscription relation (SUB-01); the removed row is unchanged"
    :cite "A later subscription to the same source creates a new UUIDv7 relation at revision 1")
   (:events ("subject purge (SD-01)") :states ("absent") :kind :not-applicable
    :why "SUB-09 runs once for each subscription the subject has; an absent subscription is not one")
   (:events ("organization tag rename, merge, or delete by the owning subject (ADR 0010, ADR 0017)"
             "category create, replacement, or deletion by the owning subject, or an OPML import that places an existing subscription in a category")
    :states ("absent") :kind :not-applicable
    :why "the effect is on a subscription the write changes; an absent one has no tags or categories")
   (:events ("organization tag rename, merge, or delete by the owning subject (ADR 0010, ADR 0017)"
             "category create, replacement, or deletion by the owning subject, or an OPML import that places an existing subscription in a category")
    :states ("removed") :kind :stated :outcome "no effect"
    :cite "SUB-10 and SUB-11 do not apply to a =removed= subscription")
   (:events ("organization tag rename, merge, or delete by the owning subject (ADR 0010, ADR 0017)"
             "category create, replacement, or deletion by the owning subject, or an OPML import that places an existing subscription in a category")
    :states ("enabled" "disabled")
    :when (:or ((write-guards nil)) ((changes-subscription nil))) :kind :not-applicable
    :why "the rows are the effect on a subscription that the write changes; a request whose guards fail writes nothing, and a subscription the write does not change is untouched")))

;;; ------------------------------------------------------------------------
;;; Source

(define-machine "shimbun/source"
  :file ".plans/characterization/shimbun-feed-state-model.org"
  :tables ("Source transition table")
  :series ("SRC")
  :states ("absent" "active" "deactivated(consecutive_fetch_failures)"
           "deactivated(upstream_gone)" "collecting")
  :aliases (("deactivated" "deactivated(consecutive_fetch_failures)" "deactivated(upstream_gone)"))
  :atoms ((claim-ok "the natural-key claim succeeds")
          (guards-hold "the current-work guards hold (the FW-04 or FW-12 guard for an expired lease); false is a stale source version, lost eligibility or invalidated work")
          (trigger "what the applied fetch result is" :success :retryable :gone :counted-expiry)
          (failure-count "the incremented failure count against the failure threshold" :below :at-or-above)
          (move-accepted "all hops permanent, accepted 200, target natural key unclaimed")
          (has-live "the source has a live subscription")
          (orphaned "orphaned-at is set")
          (period-elapsed "orphaned-at plus the orphan retention days is at or before now")
          (starred-unretained "some article of the source is both starred and not yet retained")
          (budget "the source's collectable rows against what this tick's collection budget has left" :more :fit))
  :never ((:when ((orphaned t) (has-live t))
           :why "orphaned-at is set only while the source has no live subscription"))
  :rows (("SRC-01" :when ((claim-ok t)))
         ("SRC-02" :event "apply-fetch-observation"
                   :when ((guards-hold t) (trigger :success))
                   :note "Merged with SRC-03, SRC-04, SRC-05, SRC-08, SRC-09: FW-03 and FW-06 apply exactly one of them to a fetch result. 'valid not-modified' and 'representation-applied' are one value.")
         ("SRC-03" :event "apply-fetch-observation"
                   :when ((guards-hold t) (trigger :retryable :counted-expiry) (failure-count :below)))
         ("SRC-04" :event "apply-fetch-observation" :source ("active" "deactivated(consecutive_fetch_failures)")
                   :when :undecided
                   :note "Source cell: 'active; for source-gone also deactivated(consecutive_fetch_failures)'. The retryable-at-threshold clause applies to active only, the source-gone clause to both. A row guard that differs by source state cannot be written as one formula, so it is not encoded.")
         ("SRC-05" :event "apply-fetch-observation"
                   :when ((guards-hold nil))
                   :note "'stale source version, lost eligibility, or invalidated work' is the failure of the current-work guards (FW-06, FW-09).")
         ("SRC-06" :when ((move-accepted t)))
         ("SRC-07" :when ((guards-hold t))
                   :note "'target key belongs to another source' is what the event name says.")
         ("SRC-08" :event "apply-fetch-observation"
                   :when ((guards-hold t) (trigger :success)))
         ("SRC-09" :event "apply-fetch-observation"
                   :when ((guards-hold t) (trigger :retryable :counted-expiry)))
         ("SRC-10" :when ((has-live nil)))
         ("SRC-11" :source ("active" "deactivated(consecutive_fetch_failures)" "deactivated(upstream_gone)")
                   :when ((orphaned t))
                   :note "The Source cell is 'active or deactivated, orphaned-at set' and does not split; 'the row still exists and is not collecting' is the state.")
         ("SRC-12" :source ("active" "deactivated(consecutive_fetch_failures)" "deactivated(upstream_gone)")
                   :when ((orphaned t) (has-live nil) (period-elapsed t) (starred-unretained nil))
                   :note "The Source cell is 'active or deactivated, orphaned-at set' and does not split.")
         ("SRC-13" :event "collection-batch" :when ((budget :more))
                   :note "Merged with SRC-14: the batch that does not finish the source and the one that does.")
         ("SRC-14" :event "collection-batch" :when ((budget :fit))))
  :otherwise
  ((:events ("new source selected by SUB-01") :states ("active" "deactivated(consecutive_fetch_failures)"
                                                        "deactivated(upstream_gone)" "collecting")
    :kind :not-applicable :why "SRC-01 creates a source; it is absent before it")
   (:events ("new source selected by SUB-01") :states ("absent") :when ((claim-ok nil))
    :kind :not-applicable
    :why "the event is a new source selected; where the claim fails SUB-01 selects an existing source (SRC-11) instead")
   (:events ("apply-fetch-observation" "accepted permanent redirect move" "redirect-target-conflict")
    :states ("absent") :kind :stated :outcome "discarded"
    :cite "subject purge deleted the source, or collection began and deleted the work (SRC-12), while the fetch was in transit. The worker discards the result and writes nothing (outcome =discarded=)")
   (:events ("apply-fetch-observation") :states ("collecting") :kind :stated
    :outcome "discarded; nothing written"
    :cite "a fetch result that arrives late finds no work row and is discarded (FW-11)")
   (:events ("apply-fetch-observation") :states ("deactivated(upstream_gone)")
    :when ((guards-hold t)) :kind :not-applicable
    :why "a source deactivated by source-gone is never fetched again, so no result of it arrives")
   (:events ("accepted permanent redirect move") :states ("deactivated(upstream_gone)" "collecting")
    :kind :not-applicable
    :why "a move arrives with a fetch result; an upstream-gone or collecting source has none")
   (:events ("accepted permanent redirect move") :states ("active" "deactivated(consecutive_fetch_failures)")
    :when ((move-accepted nil)) :kind :not-applicable
    :why "the event is an accepted move; a response that is not one is another event")
   (:events ("redirect-target-conflict") :states ("deactivated(upstream_gone)" "collecting")
    :kind :not-applicable
    :why "a conflict arrives with a fetch result; an upstream-gone or collecting source has none")
   (:events ("redirect-target-conflict") :states ("active" "deactivated(consecutive_fetch_failures)")
    :when ((guards-hold nil)) :kind :stated :outcome "discarded-not-eligible (SRC-05)"
    :cite "SRC-07 only accompanies one of them and adds no advance of its own")
   (:events ("last live subscription removed (SUB-07 or SUB-09)") :states ("absent")
    :kind :not-applicable :why "an absent source has no subscription to remove")
   (:events ("last live subscription removed (SUB-07 or SUB-09)") :states ("collecting")
    :kind :stated :outcome "cannot occur"
    :cite "SRC-10 and SRC-11 need a live subscription to remove or to create")
   (:events ("last live subscription removed (SUB-07 or SUB-09)")
    :states ("active" "deactivated(consecutive_fetch_failures)" "deactivated(upstream_gone)")
    :when ((has-live t)) :kind :not-applicable
    :why "the event is the removal of the last live subscription; while one remains, SRC-10 does not run")
   (:events ("SUB-01 selects an orphaned source") :states ("absent") :kind :not-applicable
    :why "SUB-01 selects an existing source")
   (:events ("SUB-01 selects an orphaned source") :states ("collecting") :kind :stated
    :outcome "a new source is created (SRC-01)"
    :cite "It holds no natural key, so a subscription to its URL creates a new source (SRC-01)")
   (:events ("SUB-01 selects an orphaned source")
    :states ("active" "deactivated(consecutive_fetch_failures)" "deactivated(upstream_gone)")
    :when ((orphaned nil)) :kind :not-applicable
    :why "the event is the selection of an orphaned source; a source that is not orphaned has nothing to clear")
   (:events ("orphan collection starts, a retention-run step") :states ("absent") :kind :not-applicable
    :why "the step marks a source that exists")
   (:events ("orphan collection starts, a retention-run step") :states ("collecting") :kind :not-applicable
    :why "the step selects sources not yet collecting; a collecting source is continued by SRC-13 and SRC-14")
   (:events ("orphan collection starts, a retention-run step")
    :states ("active" "deactivated(consecutive_fetch_failures)" "deactivated(upstream_gone)")
    :when (:or ((orphaned nil)) ((has-live t)) ((period-elapsed nil)) ((starred-unretained t)))
    :kind :not-applicable
    :why "the run step selects the sources whose guard holds and rechecks it; any other source is untouched")
   (:events ("collection-batch")
    :states ("absent" "active" "deactivated(consecutive_fetch_failures)" "deactivated(upstream_gone)")
    :kind :not-applicable :why "a batch continues a source that is collecting")))

;;; ------------------------------------------------------------------------
;;; Fetch work

(define-machine "shimbun/fetch-work"
  :file ".plans/characterization/shimbun-feed-state-model.org"
  :tables ("Fetch-work transition table")
  :series ("FW")
  :states ("absent" "pending" "leased" "leased-invalidated" "completed" "discarded" "cancelled")
  :aliases (("any" "pending" "leased" "leased-invalidated" "completed" "discarded" "cancelled"))
  :terminal ("completed" "discarded" "cancelled")
  :terminal-exits ("FW-10" "FW-11")
  :atoms ((fetch-due "fetch-due(source, now) holds")
          (gate-open "the claim gate is open")
          (scan-room "this tick's scan has created fewer than 100 work rows")
          (health-active "the source is active")
          (sub-enabled "the requesting subject's subscription is enabled")
          (no-active-work "the source has no active work")
          (due "eligible-at is at or before now")
          (permitted "fetch-permitted(source, now) holds")
          (no-invalidated "the source has no leased-invalidated work")
          (slot-free "fewer than the maximum concurrent fetches are in network I/O")
          (isolation-ok "ADR 0007's isolation of recovered work permits the claim")
          (claim-won "the conditional claim succeeds")
          (token-valid "the lease token is current and unexpired")
          (eligible "the work is not leased-invalidated, the source version equals the snapshot, and the source has an enabled subscription")
          (expired "the lease expiry has passed")
          (unrecoverable "the work is leased-invalidated, or the source has no enabled subscription, or its health is deactivated(upstream_gone)")
          (free "the expired lease is free (ADR 0007)")
          (health "the source's health" :active :dcf :dug)
          (count "the incremented failure count against the failure threshold" :below :at-or-above)
          (enabled-subs-remain "the source has an enabled subscription after the subscription transaction")
          (drain-requested "the application is shutting down and the service drain requested the holder's cancellation")
          (aged "the row became terminal more than the retention hours ago")
          (unreferenced "no remaining manual operation references the row"))
  :never ((:when ((unrecoverable nil) (health :dug))
           :why "a source whose health is deactivated(upstream_gone) is unrecoverable by definition"))
  :rows (("FW-01" :when ((fetch-due t) (gate-open t) (scan-room t)))
         ("FW-02" :when ((gate-open t) (due t) (permitted t) (no-invalidated t) (slot-free t)
                         (isolation-ok t) (claim-won t)))
         ("FW-03" :event "complete-fetch"
                  :when ((token-valid t) (eligible t))
                  :note "Merged with FW-06: both are the lease holder's completion. 'source version equals the snapshot; source has an enabled subscription' are folded with 'not leased-invalidated' into eligible, which is the negation of FW-06's own either/or.")
         ("FW-04" :event "recover-expired-lease"
                  :when ((expired t) (unrecoverable nil) (free nil) (health :active) (count :below))
                  :note "Merged with FW-09, FW-12, FW-13: 'Exactly one of FW-04, FW-09, FW-12, and FW-13 applies to an expired leased item.' The enabled-subscription clause is folded into unrecoverable.")
         ("FW-05" :when ((enabled-subs-remain nil)))
         ("FW-06" :event "complete-fetch"
                  :when ((token-valid t) (eligible nil)))
         ("FW-07" :when ((drain-requested t) (token-valid t)))
         ("FW-08" :when ((health-active t) (sub-enabled t) (no-active-work t)))
         ("FW-09" :event "recover-expired-lease" :source ("leased-invalidated" "leased")
                  :when ((expired t) (unrecoverable t))
                  :note "Leased-invalidated, or leased with no enabled subscription or upstream_gone, are one atom: the model gives them one row.")
         ("FW-10" :when ((aged t) (unreferenced t)))
         ("FW-11" :when :undecided
                  :note "The guard is one clause per cause (SD-01, SRC-12, SRC-13 and SRC-14), and SRC-12 needs a nonterminal row while SRC-13 and SRC-14 need a terminal one. The Source cell is 'any', so the guard depends on the state and is not encoded.")
         ("FW-12" :event "recover-expired-lease"
                  :when (:or ((expired t) (unrecoverable nil) (free nil) (health :active) (count :at-or-above))
                             ((expired t) (unrecoverable nil) (free nil) (health :dcf))))
         ("FW-13" :event "recover-expired-lease"
                  :when ((expired t) (unrecoverable nil) (free t) (health :active :dcf))))
  :otherwise
  ((:events ("due-source scan, at each scheduler tick") :states ("pending" "leased" "leased-invalidated" "completed" "discarded" "cancelled")
    :kind :not-applicable :why "the scan creates a new work row for a source; it does not address an existing one")
   (:events ("due-source scan, at each scheduler tick") :states ("absent") :when ((gate-open nil)) :kind :stated
    :outcome "no work created"
    :cite "Shimbun puts them behind the gate so that no work is created during shutdown")
   (:events ("due-source scan, at each scheduler tick") :states ("absent")
    :when (:or ((fetch-due nil)) ((scan-room nil))) :kind :not-applicable
    :why "the scan takes the due sources, in order, up to its row budget; a source it does not take gets no work")
   (:events ("scheduler claim") :states ("absent" "leased" "leased-invalidated" "completed" "discarded" "cancelled")
    :kind :not-applicable :why "the claim selects pending work")
   (:events ("scheduler claim") :states ("pending")
    :when (:or ((gate-open nil)) ((due nil)) ((permitted nil)) ((no-invalidated nil))
               ((slot-free nil)) ((isolation-ok nil)) ((claim-won nil)))
    :kind :not-applicable
    :why "the claim selects the pending work that meets its guard; other work stays pending")
   (:events ("complete-fetch") :states ("absent") :kind :stated :outcome "discarded"
    :cite "The worker discards the result and writes nothing (outcome =discarded=)")
   (:events ("complete-fetch") :states ("pending" "leased" "leased-invalidated" "completed" "discarded" "cancelled")
    :when ((token-valid nil)) :kind :stated :outcome "stale-lease"
    :cite "The token is no longer current: =stale-lease=, no transition")
   (:events ("complete-fetch") :states ("pending" "completed" "discarded" "cancelled") :kind :stated
    :outcome "stale-lease"
    :cite "The token is no longer current: =stale-lease=, no transition")
   (:events ("complete-fetch") :states ("leased-invalidated") :when ((eligible t)) :kind :not-applicable
    :why "leased-invalidated means the result can no longer be applied, so the work is never eligible")
   (:events ("recover-expired-lease") :states ("absent" "pending" "completed" "discarded" "cancelled")
    :kind :not-applicable :why "only a leased item holds a lease that can expire")
   (:events ("recover-expired-lease") :states ("leased" "leased-invalidated") :when ((expired nil))
    :kind :not-applicable :why "recovery selects expired leases")
   (:events ("recover-expired-lease") :states ("leased-invalidated") :when ((unrecoverable nil))
    :kind :not-applicable :why "leased-invalidated is itself the unrecoverable case of FW-09")
   (:events ("final enabled subscription lost (SUB-05, SUB-07, SUB-09)")
    :states ("absent" "completed" "discarded" "cancelled") :kind :not-applicable
    :why "the transition acts on active work; absent work and terminal work are not touched")
   (:events ("final enabled subscription lost (SUB-05, SUB-07, SUB-09)")
    :states ("pending" "leased") :when ((enabled-subs-remain t)) :kind :not-applicable
    :why "the event is the loss of the final enabled subscription")
   (:events ("final enabled subscription lost (SUB-05, SUB-07, SUB-09)")
    :states ("leased-invalidated") :kind :stated :outcome "no change"
    :cite "its exit needs the valid token (FW-06) or the expiry (FW-09)")
   (:events ("drain release") :states ("pending") :kind :stated :outcome "no change"
    :cite "=pending= work is not touched by drain")
   (:events ("drain release") :states ("cancelled") :kind :not-applicable
    :why "cancelled work was never leased, so it has no holder to release")
   (:events ("drain release") :states ("completed" "discarded") :kind :stated :outcome "stale-lease"
    :cite "The token is no longer current: =stale-lease=, no transition")
   (:events ("drain release") :states ("leased" "leased-invalidated") :when ((token-valid nil))
    :kind :stated :outcome "stale-lease"
    :cite "release-source-fetch -> released | stale-lease")
   (:events ("drain release") :states ("leased") :when ((drain-requested nil)) :kind :stated
    :outcome "no release; the lease is left to expire"
    :cite "This row applies only when the service's drain requested the cancellation.")
   (:events ("manual admission (MO-01)") :states ("pending" "leased" "leased-invalidated" "completed" "discarded" "cancelled")
    :kind :not-applicable :why "admission creates a new work row; it does not address an existing one")
   (:events ("manual admission (MO-01)") :states ("absent")
    :when (:or ((health-active nil)) ((sub-enabled nil)) ((no-active-work nil))) :kind :not-applicable
    :why "FW-08 runs once MO-01 is admitted; a refusal is MO-01's, and a source with active work is joined, not given new work")
   (:events ("housekeeping, a retention-run step") :states ("absent" "pending" "leased" "leased-invalidated")
    :kind :not-applicable :why "housekeeping takes terminal rows")
   (:events ("housekeeping, a retention-run step") :states ("completed" "discarded" "cancelled")
    :when (:or ((aged nil)) ((unreferenced nil))) :kind :not-applicable
    :why "the step takes the rows that meet its guard; others are kept")
   (:events ("subject purge of a private source (SD-01) or source collection (SRC-12, SRC-13, SRC-14)")
    :states ("absent") :kind :not-applicable :why "an absent row has nothing to delete")))

;;; ------------------------------------------------------------------------
;;; Manual operation

(define-machine "shimbun/manual-operation"
  :file ".plans/characterization/shimbun-feed-state-model.org"
  :tables ("Manual-operation transition table")
  :series ("MO")
  :states ("absent" "pending" "running" "completed" "failed" "cancelled")
  :aliases (("any" "pending" "running" "completed" "failed" "cancelled"))
  :terminal ("completed" "failed" "cancelled")
  :terminal-exits ("MO-07" "MO-08")
  :retired ("MO-05")
  :atoms ((receipt "a deletion receipt exists for the requesting subject (the fence)")
          (request-valid "the request is valid")
          (idem-permits "the idempotency gate permits")
          (owned "the subject owns the subscription")
          (sub-enabled "the subscription is enabled")
          (source-active "the source is active")
          (admission-open "scheduler admission is open")
          (work-leased "the referenced work is leased, or the operation was just attached to leased work")
          (outcome "how the attached work ends" :success :failure)
          (aged "the operation became terminal more than the retention hours ago"))
  :rows (("MO-01" :when ((receipt nil) (request-valid t) (idem-permits t) (owned t)
                         (sub-enabled t) (source-active t) (admission-open t)))
         ("MO-02" :when ((work-leased t)))
         ("MO-03" :event "attached work ends" :when ((outcome :success))
                  :note "Merged with MO-04: both are the end of the attached work. 'representation-applied or not-modified' is success.")
         ("MO-04" :event "attached work ends" :when ((outcome :failure))
                  :note "'any other observation, FW-12, or a defensive FW-06 or FW-09 discard' is failure.")
         ("MO-06" :when ()
                  :note "The guard 'same transaction as the subscription transition' is the event itself.")
         ("MO-07" :when ((aged t)))
         ("MO-08" :when ()
                  :note "The guard 'deletion transaction for the owning subject' is the event itself."))
  :otherwise
  ((:events ("request-manual-fetch") :when ((receipt t)) :kind :stated :outcome "subject-deleted"
    :cite "=subject-deleted=: the fence answers first")
   (:events ("request-manual-fetch") :states ("absent") :when ((request-valid nil)) :kind :stated
    :outcome "validation-failed"
    :cite "request-manual-fetch -> accepted(operation) | validation-failed | subscription-not-found")
   (:events ("request-manual-fetch") :states ("absent") :when ((idem-permits nil)) :kind :stated
    :outcome "idempotency-key-reused or the stored response"
    :cite "| subscription-disabled | source-deactivated | admission-closed | idempotency-key-reused | subject-deleted")
   (:events ("request-manual-fetch") :states ("absent") :when ((owned nil)) :kind :stated
    :outcome "subscription-not-found"
    :cite "owned subscription (otherwise =subscription-not-found=)")
   (:events ("request-manual-fetch") :states ("absent") :when ((sub-enabled nil)) :kind :stated
    :outcome "subscription-disabled"
    :cite "(otherwise =subscription-disabled=)")
   (:events ("request-manual-fetch") :states ("absent") :when ((source-active nil)) :kind :stated
    :outcome "source-deactivated"
    :cite "(otherwise =source-deactivated=)")
   (:events ("request-manual-fetch") :states ("absent") :when ((admission-open nil)) :kind :stated
    :outcome "admission-closed"
    :cite "(otherwise =admission-closed=)")
   (:events ("request-manual-fetch") :states ("pending" "running" "completed" "failed" "cancelled")
    :kind :not-applicable
    :why "every admitted request creates a new operation row, which is absent before it")
   (:events ("attached work is leased") :states ("absent") :kind :not-applicable
    :why "the event addresses an operation that must exist")
   (:events ("attached work is leased") :states ("pending") :when ((work-leased nil)) :kind :not-applicable
    :why "the event is the attached work entering leased")
   (:events ("attached work is leased") :states ("running") :kind :stated :outcome "no change"
    :cite "apply MO-02 to attached =pending= operations")
   (:events ("attached work is leased" "attached work ends"
             "the owning subject disables or removes the subscription (SUB-05, SUB-07)")
    :states ("completed" "failed" "cancelled") :kind :stated :outcome "no change"
    :cite "No transition leaves a terminal state")
   (:events ("attached work ends"
             "the owning subject disables or removes the subscription (SUB-05, SUB-07)")
    :states ("absent") :kind :not-applicable
    :why "the event addresses an operation that must exist")
   (:events ("housekeeping, a retention-run step") :states ("absent" "pending" "running")
    :kind :not-applicable :why "housekeeping takes terminal rows")
   (:events ("housekeeping, a retention-run step") :states ("completed" "failed" "cancelled")
    :when ((aged nil)) :kind :not-applicable
    :why "the step takes the rows that meet its guard; others are kept")
   (:events ("subject purge (SD-01)") :states ("absent") :kind :not-applicable
    :why "an absent operation has nothing to delete")))

;;; ------------------------------------------------------------------------
;;; Article

(define-machine "shimbun/article"
  :file ".plans/characterization/shimbun-feed-state-model.org"
  :tables ("Article transition table")
  :series ("ART")
  :states ("absent" "active" "active+verified-archive" "retained" "expired")
  :aliases (("any" "active" "active+verified-archive" "retained" "expired"))
  :atoms ((claim-ok "a canonical entry, a unique source-entry claim, and no marker for the key")
          (digest "the canonical digest of the incoming entry against the one the article or marker holds" :differs :equal)
          (archive-matches "the verified archive matches the current article revision and digest")
          (purge-recheck "the revision, digest and eligibility recheck succeeds")
          (starred "some subject has starred the article")
          (expiry-due "unreferenced-since plus the expiry days is at or before now")
          (batch-later "the source's latest accepted batch is later than the marker's last-seen-at")
          (period-elapsed "last-seen-at plus the expiry days is at or before now")
          (cause "what deletes the row" :purge :collection)
          (source-row-deleted "the owning source row is deleted in the same transaction"))
  :rows (("ART-01" :event "accepted source entry" :when ((claim-ok t))
                   :note "Merged with ART-02, ART-03, ART-06, ART-08, ART-09, ART-10: each is an accepted batch that lists an entry, told apart by the state and by whether the digest differs.")
         ("ART-02" :event "accepted source entry" :when ((digest :differs)))
         ("ART-03" :event "accepted source entry" :when ((digest :equal)))
         ("ART-04" :when ((archive-matches t)))
         ("ART-05" :when ((purge-recheck t)))
         ("ART-06" :event "accepted source entry" :when ((digest :differs)))
         ("ART-07" :when ((starred nil) (expiry-due t)))
         ("ART-08" :event "accepted source entry" :when ((digest :equal)))
         ("ART-09" :event "accepted source entry" :when ((digest :differs)))
         ("ART-10" :event "accepted source entry" :when ((digest :equal)))
         ("ART-11" :when ((batch-later t) (period-elapsed t)))
         ("ART-12" :when (:or ((cause :purge) (source-row-deleted t)) ((cause :collection) (starred nil)))
                   :note "'SD-01: the owning source row is deleted. A collection batch: ... no subject has starred the article' is one clause per cause. The negation of source-row-deleted is not covered: SD-01 also deletes detached retained articles that came from its private sources, which have no source row."))
  :otherwise
  ((:events ("accepted source entry") :states ("absent") :when ((claim-ok nil)) :kind :not-applicable
    :why "a failed unique claim means the article exists, and a marker for the key means the state is expired; neither is absent")
   (:events ("retention verification" "retention purge") :states ("absent") :kind :not-applicable
    :why "retention work addresses an article that exists")
   (:events ("retention verification") :states ("active") :when ((archive-matches nil)) :kind :stated
    :outcome "unchanged; the work takes RT-06, RT-07 or RT-10"
    :cite "active content/index remain unchanged")
   (:events ("retention verification") :states ("active+verified-archive") :kind :not-applicable
    :why "RT-01 starts work at checkpoint verified when the article is already active+verified-archive, and its guard allows at most one nonterminal work item per article, so RT-04 never runs for an article in this state")
   (:events ("retention verification" "retention purge") :states ("retained" "expired") :kind :stated
    :outcome "the work is discarded (RT-07)"
    :cite "the article no longer matches the pinned revision/digest, or =retention-eligible= no longer holds")
   (:events ("retention purge") :states ("active+verified-archive") :when ((purge-recheck nil)) :kind :stated
    :outcome "the work is discarded (RT-07); the article is unchanged"
    :cite "do not purge or replace current active state")
   (:events ("retention purge") :states ("active") :kind :stated
    :outcome "no purge"
    :cite "An unverified write is never sufficient to purge.")
   (:events ("archive expiry (run step RT-14)") :states ("absent" "active" "active+verified-archive" "expired")
    :kind :not-applicable :why "the step selects retained articles")
   (:events ("archive expiry (run step RT-14)") :states ("retained")
    :when (:or ((starred t)) ((expiry-due nil))) :kind :not-applicable
    :why "the step takes the retained articles that meet its guard and rechecks it; others are kept")
   (:events ("marker removal (run step RT-15)") :states ("absent" "active" "active+verified-archive" "retained")
    :kind :not-applicable :why "the step selects markers, which are the expired state")
   (:events ("marker removal (run step RT-15)") :states ("expired") :when ((batch-later nil)) :kind :stated
    :outcome "the marker stays"
    :cite "Elapsed time alone never removes a marker")
   (:events ("marker removal (run step RT-15)") :states ("expired")
    :when ((batch-later t) (period-elapsed nil)) :kind :not-applicable
    :why "the step takes the markers that meet both conditions; others are kept")
   (:events ("subject purge of a private source (SD-01) or a collection batch (SRC-13, SRC-14)")
    :states ("absent") :kind :not-applicable :why "an absent article has nothing to delete")
   (:events ("subject purge of a private source (SD-01) or a collection batch (SRC-13, SRC-14)")
    :states ("retained") :when ((cause :collection) (starred t)) :kind :stated
    :outcome "detached; stays retained"
    :cite "Detach each article that some subject has starred: it is =retained=, it stays")
   (:events ("subject purge of a private source (SD-01) or a collection batch (SRC-13, SRC-14)")
    :states ("active" "active+verified-archive") :when ((cause :collection) (starred t)) :kind :stated
    :outcome "cannot occur while collecting"
    :cite "no article of the source is both starred by some subject and not yet =retained=")
   (:events ("subject purge of a private source (SD-01) or a collection batch (SRC-13, SRC-14)")
    :states ("expired") :when ((cause :collection) (starred t)) :kind :stated
    :outcome "cannot occur: a marker has no star"
    :cite "It holds no title, content, or subject data.")))

;;; ------------------------------------------------------------------------
;;; Retention work

(define-machine "shimbun/retention-work"
  :file ".plans/characterization/shimbun-feed-state-model.org"
  :tables ("Retention transition table")
  :series ("RT")
  :states ("absent" "pending" "leased" "archive-written" "archive-verified" "retry"
           "completed" "discarded" "failed")
  :aliases (("no work row" "absent")
            ("any lease-held state" "leased" "archive-written" "archive-verified")
            ("any" "pending" "leased" "archive-written" "archive-verified" "retry"
                   "completed" "discarded" "failed"))
  :terminal ("completed" "discarded" "failed")
  :terminal-exits ("RT-12" "RT-13")
  :atoms ((trigger "what happens to the work item: a claim, a lease holder's step, an expired lease, a drain release"
                   :claim :step :expiry :drain)
          (gate-open "the claim gate is open")
          (due "for retry, next-at is at or before now")
          (none-leased "no retention work item is in a lease-held state")
          (isolation-ok "ADR 0007's isolation of recovered work permits the claim")
          (claim-won "the conditional claim succeeds")
          (token-valid "the lease token is valid")
          (step-ok "the step of the state succeeds (payload obtained, verification passes, purge commits)")
          (ineligible "the article no longer matches the pinned revision/digest, or retention-eligible no longer holds")
          (attempt "the attempt count against the maximum" :below :at-or-above)
          (lease-free "the expired lease is free (ADR 0007)")
          (drain-requested "the application is shutting down and the service drain requested the cancellation")
          (selectable "retention-eligible at the run's start time, no work recorded for this run, no nonterminal work of an earlier run, source not collecting")
          (aged "the row became terminal more than the retention hours ago")
          (run-terminal "the run that created the row is terminal")
          (guard-holds "the guard of the transition it applies (ART-07 or ART-11) or the idempotency record's expiry holds"))
  :rows (("RT-01" :when ((gate-open t) (selectable t)))
         ("RT-02" :event "retention-work-event"
                  :when ((trigger :claim) (gate-open t) (due t) (none-leased t) (isolation-ok t) (claim-won t) (ineligible nil))
                  :note "The (ineligible nil) clause is taken from RT-07's Guard cell ('in pending or retry the claim (RT-02) makes it instead of leasing'); it is not in this row's own cell. RT-02 to RT-11 and RT-16 are merged into one event with a trigger, because RT-07 and RT-10 each span a claim, a holder's step and an expiry, and the model says exactly one of them applies. The state tells the claim of pending and retry from a lease holder's step.")
         ("RT-03" :event "retention-work-event"
                  :when ((trigger :step) (token-valid t) (ineligible nil) (step-ok t))
                  :note "The (ineligible nil) clause is taken from RT-07's Guard cell ('the holder of the valid token makes the transition at its next step'); it is not in this row's own cell.")
         ("RT-04" :event "retention-work-event"
                  :when ((trigger :step) (token-valid t) (ineligible nil) (step-ok t))
                  :note "The (ineligible nil) clause is taken from RT-07's Guard cell ('the holder of the valid token makes the transition at its next step'); it is not in this row's own cell.")
         ("RT-05" :event "retention-work-event"
                  :when ((trigger :step) (token-valid t) (ineligible nil) (step-ok t)))
         ("RT-06" :event "retention-work-event"
                  :when ((trigger :step) (token-valid t) (ineligible nil) (step-ok nil) (attempt :below))
                  :note "The (ineligible nil) clause is taken from RT-07's Guard cell ('the holder of the valid token makes the transition at its next step'); it is not in this row's own cell.")
         ("RT-07" :event "retention-work-event"
                  :when (:or ((trigger :claim) (ineligible t))
                             ((trigger :step) (token-valid t) (ineligible t)))
                  :note "'In a lease-held state the holder of the valid token makes the transition at its next step; in pending or retry the claim (RT-02) makes it instead of leasing.' The claim clause carries none of RT-02's guards: the row states none.")
         ("RT-08" :event "retention-work-event"
                  :when ((trigger :expiry) (lease-free nil) (attempt :below)))
         ("RT-09" :event "retention-work-event"
                  :when ((trigger :step) (token-valid t) (ineligible nil) (step-ok nil) (attempt :below))
                  :note "The (ineligible nil) clause is taken from RT-07's Guard cell ('the holder of the valid token makes the transition at its next step'); it is not in this row's own cell.")
         ("RT-10" :event "retention-work-event"
                  :when (:or ((trigger :step) (token-valid t) (ineligible nil) (step-ok nil) (attempt :at-or-above))
                             ((trigger :expiry) (lease-free nil) (attempt :at-or-above)))
                  :note "The (ineligible nil) clause of the step branch is taken from RT-07's Guard cell ('the holder of the valid token makes the transition at its next step'); it is not in this row's own cell.")
         ("RT-11" :event "retention-work-event"
                  :when ((trigger :drain) (drain-requested t) (token-valid t)))
         ("RT-12" :when ()
                  :note "The guard 'same transaction as the article deletion' is the event itself.")
         ("RT-13" :when ((aged t) (run-terminal t)))
         ("RT-14" :when ((guard-holds t)))
         ("RT-15" :when ((guard-holds t)))
         ("RT-16" :event "retention-work-event"
                  :when ((trigger :expiry) (lease-free t)))
         ("RT-17" :when ((guard-holds t))))
  :otherwise
  ((:events ("retention-work-event") :states ("absent") :when ((trigger :claim :expiry))
    :kind :not-applicable
    :why "a claim selects pending and retry rows and an expiry recovers a leased row; neither addresses a row that is gone")
   (:events ("retention-work-event") :states ("absent") :when ((trigger :step)) :kind :stated
    :outcome "discarded"
    :cite "A worker that still holds the lease later finds no row and discards its result")
   (:events ("retention-work-event") :states ("completed" "discarded" "failed") :kind :stated
    :outcome "no change"
    :cite "No transition leaves a terminal state")
   (:events ("retention-work-event") :states ("pending" "retry")
    :when ((trigger :expiry :drain)) :kind :not-applicable
    :why "pending and retry hold no lease; an expiry or a drain release addresses a lease holder")
   (:events ("retention-work-event") :states ("pending" "retry")
    :when (:or ((trigger :step) (ineligible nil)) ((trigger :step) (ineligible t) (token-valid nil)))
    :kind :not-applicable
    :why "pending and retry have no lease holder to take a step")
   (:events ("retention-work-event") :states ("leased" "archive-written" "archive-verified")
    :when ((trigger :claim) (ineligible nil)) :kind :not-applicable
    :why "the claim selects pending and retry work; a lease-held item is already leased")
   (:events ("retention-work-event") :states ("pending" "retry")
    :when (:or ((trigger :claim) (ineligible nil) (gate-open nil))
               ((trigger :claim) (ineligible nil) (due nil))
               ((trigger :claim) (ineligible nil) (none-leased nil))
               ((trigger :claim) (ineligible nil) (isolation-ok nil))
               ((trigger :claim) (ineligible nil) (claim-won nil)))
    :kind :not-applicable
    :why "the claim leases the item that meets its guard; any other item stays pending or retry")
   (:events ("retention-work-event") :states ("leased" "archive-written" "archive-verified")
    :when ((trigger :step) (token-valid nil)) :kind :stated :outcome "stale-lease"
    :cite "complete-retention-step -> advanced | retried | discarded | failed | stale-lease")
   (:events ("retention-work-event") :states ("leased" "archive-written" "archive-verified")
    :when ((trigger :drain) (token-valid nil)) :kind :stated :outcome "stale-lease"
    :cite "release-retention-step -> released | stale-lease")
   (:events ("retention-work-event") :states ("leased" "archive-written" "archive-verified")
    :when ((trigger :drain) (drain-requested nil)) :kind :stated
    :outcome "no release; the lease is left to expire"
    :cite "This row applies only when the service's drain requested the cancellation.")
   (:events ("retention selection (run step of RR-03)") :states ("pending" "leased" "archive-written"
                                                                 "archive-verified" "retry" "completed"
                                                                 "discarded" "failed")
    :kind :not-applicable :why "selection creates a new work row for an article")
   (:events ("retention selection (run step of RR-03)") :states ("absent")
    :when (:or ((gate-open nil)) ((selectable nil))) :kind :not-applicable
    :why "the run step takes the articles of its fixed selection while the gate is open; others get no work")
   (:events ("owning article deleted (ART-12)") :states ("absent") :kind :not-applicable
    :why "an absent row has nothing to delete")
   (:events ("housekeeping, a retention-run step")
    :states ("absent" "pending" "leased" "archive-written" "archive-verified" "retry")
    :kind :not-applicable :why "housekeeping takes terminal rows")
   (:events ("housekeeping, a retention-run step") :states ("completed" "discarded" "failed")
    :when ((aged t) (run-terminal nil)) :kind :stated :outcome "the row is kept"
    :cite "A row of a run that is still =pending= or =running= is kept")
   (:events ("housekeeping, a retention-run step") :states ("completed" "discarded" "failed")
    :when ((aged nil)) :kind :not-applicable
    :why "the step takes the rows that meet its guard; others are kept")
   (:events ("archive-expiry step of a retention run" "marker-cleanup step of a retention run"
             "idempotency housekeeping, a retention-run step")
    :states ("pending" "leased" "archive-written" "archive-verified" "retry" "completed" "discarded" "failed")
    :kind :not-applicable :why "the step uses no work row; its source is 'no work row'")
   (:events ("archive-expiry step of a retention run" "marker-cleanup step of a retention run"
             "idempotency housekeeping, a retention-run step")
    :states ("absent") :when ((guard-holds nil)) :kind :not-applicable
    :why "the step takes the articles, markers or records that meet its guard; others are kept")))

;;; ------------------------------------------------------------------------
;;; Retention run

(define-machine "shimbun/retention-run"
  :file ".plans/characterization/shimbun-feed-state-model.org"
  :tables ("Retention-run transition table")
  :series ("RR")
  :states ("absent" "pending" "running" "completed" "failed")
  :terminal ("completed" "failed")
  :atoms ((receipt "a deletion receipt exists for the requesting administrator's subject (the fence)")
          (idem-permits "the idempotency gate permits")
          (admission-open "scheduler admission is open")
          (run-active "a run is pending or running")
          (gate-open "the claim gate is open")
          (created-24h "no run exists, or the latest run was created at least 24 hours ago")
          (can-run "the scheduler is running and the claim gate is open")
          (pass-finished "the selection is exhausted, no other step has a row left, no source is collecting, and every work item of the run is terminal")
          (step-failed "a step of the pass fails with a storage error")
          (draining "the application is shutting down and has closed the claim gate"))
  :rows (("RR-01" :when ((receipt nil) (idem-permits t) (admission-open t) (run-active nil)))
         ("RR-02" :when ((gate-open t) (run-active nil) (created-24h t)))
         ("RR-03" :source ("pending" "running") :when ((can-run t))
                  :note "The Source cell is 'pending, or running left by a drain, an earlier scheduler generation, or an earlier process' and does not split.")
         ("RR-04" :when ((pass-finished t)))
         ("RR-05" :when ((step-failed t)))
         ("RR-06" :when ((draining t))))
  :otherwise
  ((:events ("request-retention-run (administrator)") :when ((receipt t)) :kind :stated :outcome "subject-deleted"
    :cite "=subject-deleted=: the fence answers first")
   (:events ("request-retention-run (administrator)") :states ("absent") :when ((idem-permits nil)) :kind :stated
    :outcome "idempotency-key-reused or the stored response"
    :cite "request-retention-run -> accepted(run) | existing(run) | validation-failed | admission-closed | idempotency-key-reused | subject-deleted")
   (:events ("request-retention-run (administrator)") :states ("absent") :when ((admission-open nil)) :kind :stated
    :outcome "admission-closed"
    :cite "scheduler admission open (otherwise =admission-closed=)")
   (:events ("request-retention-run (administrator)") :when ((run-active t)) :kind :stated
    :outcome "no transition; the existing run is returned"
    :cite "When a run is already =pending= or =running=, make no transition and return that run.")
   (:events ("request-retention-run (administrator)") :states ("pending" "running") :kind :stated
    :outcome "no transition; the existing run is returned"
    :cite "When a run is already =pending= or =running=, make no transition and return that run.")
   (:events ("request-retention-run (administrator)" "scheduler tick" "scheduler starts or resumes the pass"
             "pass and work finished" "pass failure" "drain")
    :states ("completed" "failed") :kind :stated :outcome "no change"
    :cite "No transition leaves a terminal state")
   (:events ("scheduler tick") :states ("pending" "running") :kind :stated
    :outcome "no second run"
    :cite "RR-02 creates no run while one is =pending= or =running=")
   (:events ("scheduler tick") :states ("absent") :when ((gate-open nil)) :kind :stated
    :outcome "no run created"
    :cite "so that no work is created during shutdown")
   (:events ("scheduler tick") :states ("absent") :when ((run-active t)) :kind :stated
    :outcome "no second run"
    :cite "RR-02 creates no run while one is =pending= or =running=")
   (:events ("scheduler tick") :states ("absent") :when ((created-24h nil)) :kind :not-applicable
    :why "RR-02 creates a run only once 24 hours have passed since the latest run was created")
   (:events ("scheduler starts or resumes the pass" "pass and work finished" "pass failure" "drain")
    :states ("absent") :kind :not-applicable
    :why "the event addresses a run that must exist")
   (:events ("scheduler starts or resumes the pass") :states ("pending" "running") :when ((can-run nil))
    :kind :stated :outcome "the pass stops before its next step"
    :cite "so the pass stops before its next step")
   (:events ("pass and work finished") :states ("pending")
    :kind :not-applicable :why "a run is finished only after RR-03 has started it")
   (:events ("pass failure") :states ("pending")
    :kind :not-applicable :why "a step fails only in a run that RR-03 has started")
   (:events ("pass and work finished") :states ("running") :when ((pass-finished nil))
    :kind :not-applicable :why "the event is the end of the pass; until then the run stays running")
   (:events ("pass failure") :states ("running") :when ((step-failed nil))
    :kind :not-applicable :why "the event is the failure of a step")
   (:events ("drain") :states ("pending" "running") :when ((draining nil))
    :kind :not-applicable :why "the event is the drain")))

;;; ------------------------------------------------------------------------
;;; Subject deletion

(define-machine "shimbun/subject-deletion"
  :file ".plans/characterization/shimbun-feed-state-model.org"
  :tables ("Subject deletion and the deletion fence")
  :series ("SD")
  ;; As in akaibu/purge: one state, with the receipt an atom.
  :states ("*")
  :atoms ((file-present "the Shimbun database file exists")
          (healthy "the database is open, its schema is current, and no storage error occurs")
          (receipt "a receipt exists for the subject"))
  :never ((:when ((file-present nil) (receipt t))
           :why "the receipt is a row of the database file")
          (:when ((file-present nil) (healthy t))
           :why "an absent file does not open"))
  :rows (("SD-01" :event "purge-subject" :when ((file-present t) (healthy t) (receipt nil))
                  :source ("*")
                  :note "The guard does not mention the file; file-present=t is taken from 'the database is open'. The Source cell 'no receipt for the subject' is receipt=nil.")
         ("SD-02" :event "purge-subject" :source ("*") :when ((receipt t))
                  :note "The guard is 'none'; the Source cell 'receipt exists for the subject' is receipt=t.")
         ("SD-03" :source ("*") :when ((receipt t))
                  :note "The guard is the fence check; the Source cell 'receipt exists for that subject' is receipt=t.")
         ("SD-04" :event "purge-subject" :source ("*") :when ((file-present nil)))
         ("SD-05" :event "purge-subject" :source ("*") :when ((file-present t) (healthy nil))))
  :otherwise
  ((:events ("any request that mutates subject-scoped state, including one that would write nothing, and any worker transaction that writes a row owned by or attributed to a subject")
    :when ((receipt nil)) :kind :not-applicable
    :why "the fence refuses only when a receipt exists; without one the request is governed by the machines of its own resource")))
