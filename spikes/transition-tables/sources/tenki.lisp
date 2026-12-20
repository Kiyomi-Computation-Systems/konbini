;;;; Declarations for .plans/characterization/tenki-weather-state-model.org.
;;;; DECLARING.org explains the form.

(in-package #:transition-tables)

;;; ------------------------------------------------------------------------
;;; Location

(define-machine "tenki/location"
  :file ".plans/characterization/tenki-weather-state-model.org"
  :tables ("Location transition table")
  :series ("LOC")
  :states ("absent" "saved")
  :aliases (("any" "absent" "saved"))
  :atoms ((entry-fence "the entry fence check passed")
          (request-valid "valid request")
          (if-match "If-Match is present")
          (receipt "a deletion receipt exists for the subject (checked inside the transaction or read)")
          (key-record "an unexpired idempotency record exists for the key")
          (under-limit "the subject holds fewer than tenki.locations.max-per-subject locations")
          (coords-free "no location (no other location, for a replacement) of the subject is at these microdegrees")
          (resolved-fresh "resolve returned a match from a fresh geocoding entry")
          (owned "the request subject owns the row")
          (revision-matches "the expected revision is the current revision")
          (differs "the desired name, coordinates or country code differ from the stored ones")
          (in-insert-transaction "the step runs inside the LOC-01 or LOC-03 insert transaction, before the new record is inserted"))
  :rows (("LOC-01" :when ((entry-fence t) (request-valid t) (receipt nil) (key-record nil)
                          (under-limit t) (coords-free t)))
         ("LOC-02" :when ((entry-fence t) (request-valid t) (receipt nil) (key-record nil)
                          (under-limit t)))
         ("LOC-03" :when ((resolved-fresh t) (receipt nil) (key-record nil) (under-limit t)
                          (coords-free t))
                   :note "'every LOC-01 in-transaction guard' is read as the guards after 'inside the insert transaction' (receipt, key record, limit, coordinates); the entry fence check and request validity of LOC-01 come before it and are not repeated.")
         ("LOC-04" :when ((owned t)))
         ("LOC-05" :event "replace-location, coordinates form"
                   :when ((entry-fence t) (request-valid t) (if-match t) (receipt nil) (owned t)
                          (revision-matches t) (differs t) (coords-free t))
                   :note "LOC-05 and LOC-06 are one event with the guard 'differs' against 'identical'.")
         ("LOC-06" :event "replace-location, coordinates form"
                   :when ((entry-fence t) (request-valid t) (if-match t) (receipt nil) (owned t)
                          (revision-matches t) (differs nil))
                   :note "The event cell says 'either form'. For the place form the no-op is reached from LOC-08 ('when nothing differs, LOC-06 applies instead'); that is declared under LOC-08 as a stated answer.")
         ("LOC-07" :when ((entry-fence t) (request-valid t) (if-match t) (receipt nil) (owned t)
                          (revision-matches t)))
         ("LOC-08" :when ((resolved-fresh t) (receipt nil) (owned t) (revision-matches t)
                          (differs t) (coords-free t))
                   :note "'every LOC-05 guard is checked again' is read as the in-transaction guards of LOC-05; the entry fence check, validity and If-Match come before the resolve and are not repeated.")
         ("LOC-09" :when ((entry-fence t) (if-match t) (receipt nil) (owned t)
                          (revision-matches t)))
         ("LOC-10" :when ((entry-fence t) (request-valid t) (receipt nil) (key-record t))
                   :note "Source 'any'.")
         ("LOC-11" :when ((in-insert-transaction t))
                   :note "Source 'any'."))
  :otherwise
  (;; --- the fence and the receipt, for every mutating event
   (:events ("create-location, coordinates form" "create-location, place form: admit"
             "replace-location, coordinates form" "replace-location, place form: admit"
             "delete-location" "idempotent replay of POST /locations")
    :when ((entry-fence nil)) :kind :stated :outcome "subject-deleted"
    :cite "=subject-deleted= (=401=), not =422= or =428=")
   (:events ("create-location, coordinates form" "create-location, place form: admit"
             "create-location, place form: commit"
             "replace-location, coordinates form" "replace-location, place form: admit"
             "replace-location, place form: commit"
             "delete-location" "idempotent replay of POST /locations")
    :when ((receipt t)) :kind :stated :outcome "subject-deleted"
    :cite "the purge commits first and the write is =subject-deleted=")
   ;; --- validators
   (:events ("replace-location, coordinates form" "replace-location, place form: admit"
             "delete-location")
    :when ((entry-fence t) (if-match nil)) :kind :stated :outcome "428 precondition_required"
    :cite "it is =428 precondition_required= at the adapter")
   (:events ("create-location, coordinates form" "create-location, place form: admit"
             "idempotent replay of POST /locations")
    :when ((entry-fence t) (request-valid nil)) :kind :stated :outcome "validation-failed"
    :cite "the adapter's request validation (=422=)")
   (:events ("replace-location, coordinates form" "replace-location, place form: admit")
    :when ((entry-fence t) (if-match t) (request-valid nil)) :kind :stated
    :outcome "validation-failed"
    :cite "the adapter's request validation (=422=)")
   ;; --- create
   (:events ("create-location, coordinates form" "create-location, place form: admit")
    :when ((key-record t)) :kind :stated :outcome "LOC-10 (replay)"
    :cite "no unexpired idempotency record for the key (else LOC-10)")
   (:events ("create-location, place form: commit")
    :when ((key-record t)) :kind :stated :outcome "LOC-10 (replay)"
    :cite "writes nothing and is answered by LOC-10")
   (:events ("create-location, coordinates form" "create-location, place form: admit")
    :when ((under-limit nil)) :kind :stated :outcome "location-limit-reached"
    :cite "the other is =location-limit-reached=")
   (:events ("create-location, place form: commit")
    :when ((under-limit nil)) :kind :stated :outcome "location-limit-reached"
    :cite "LOC-03 returns =location-limit-reached=")
   (:events ("create-location, coordinates form")
    :when ((coords-free nil)) :kind :stated :outcome "duplicate-location"
    :cite "the other is =duplicate-location=")
   (:events ("create-location, place form: commit")
    :when ((coords-free nil)) :kind :stated :outcome "duplicate-location"
    :cite "The commit returns =duplicate-location=")
   (:events ("create-location, place form: commit" "replace-location, place form: commit")
    :when ((resolved-fresh nil)) :kind :stated
    :outcome "the failure or refusal class of the geocoding read (ADM-06), or place-not-found (ADM-05)"
    :cite "uses a geocoding answer only from a =fresh= entry (ADM-05)")
   (:events ("create-location, coordinates form" "create-location, place form: admit"
             "create-location, place form: commit")
    :states ("saved") :kind :not-applicable
    :why "a create makes a new location with a new UUIDv7, so the location is absent before it")
   ;; --- read
   (:events ("read-location, list-locations")
    :states ("absent") :kind :stated :outcome "location-not-found"
    :cite "an absent location and another subject's location share the one outcome =location-not-found=")
   (:events ("read-location, list-locations")
    :states ("saved") :when ((owned nil)) :kind :stated :outcome "location-not-found"
    :cite "an absent location and another subject's location share the one outcome =location-not-found=")
   ;; --- replace and delete
   (:events ("replace-location, coordinates form" "replace-location, place form: admit"
             "replace-location, place form: commit" "delete-location")
    :states ("absent") :when ((entry-fence t) (receipt nil)) :kind :stated
    :outcome "location-not-found"
    :cite "an absent location and another subject's location share the one outcome =location-not-found=")
   (:events ("replace-location, place form: commit")
    :states ("absent") :when ((receipt nil)) :kind :stated :outcome "location-not-found"
    :cite "LOC-08 returns =revision-precondition-failed= or =location-not-found=")
   (:events ("replace-location, coordinates form" "replace-location, place form: admit"
             "replace-location, place form: commit" "delete-location")
    :states ("saved") :when ((owned nil)) :kind :stated :outcome "location-not-found"
    :cite "an absent location and another subject's location share the one outcome =location-not-found=")
   (:events ("replace-location, coordinates form" "replace-location, place form: admit"
             "delete-location")
    :states ("saved") :when ((revision-matches nil)) :kind :stated
    :outcome "revision-precondition-failed"
    :cite "the revision comparison (=412=)")
   (:events ("replace-location, place form: commit")
    :states ("saved") :when ((revision-matches nil)) :kind :stated
    :outcome "revision-precondition-failed"
    :cite "LOC-08 returns =revision-precondition-failed= or =location-not-found=")
   (:events ("replace-location, coordinates form")
    :states ("saved") :when ((differs t) (coords-free nil)) :kind :stated
    :outcome "duplicate-location"
    :cite "the other is =duplicate-location=")
   (:events ("replace-location, place form: commit")
    :states ("saved") :when ((differs t) (coords-free nil)) :kind :stated
    :outcome "duplicate-location"
    :cite "The commit returns =duplicate-location=")
   (:events ("replace-location, place form: commit")
    :states ("saved") :when ((differs nil)) :kind :stated :outcome "LOC-06 (unchanged)"
    :cite "when nothing differs, LOC-06 applies instead")
   ;; --- replay and cleanup
   (:events ("idempotent replay of POST /locations")
    :when ((key-record nil)) :kind :not-applicable
    :why "a replay is the event of finding a stored record; without one the request is a create (LOC-01 or LOC-03)")
   (:events ("idempotency cleanup")
    :when ((in-insert-transaction nil)) :kind :not-applicable
    :why "cleanup is a step of the insert transaction, not a request of its own")))

;;; ------------------------------------------------------------------------
;;; Preferences

(define-machine "tenki/preferences"
  :file ".plans/characterization/tenki-weather-state-model.org"
  :tables ("Preferences machine")
  :series ("PREF")
  :states ("unset" "set")
  :atoms ((entry-fence "the entry fence check passed")
          (request-valid "valid units")
          (if-match "If-Match is present")
          (receipt "a deletion receipt exists for the subject (checked inside the transaction)")
          (revision-matches "the expected revision is the current revision (0 while unset)")
          (units-differ "units differ from the stored units"))
  :rows (("PREF-01" :when ()
                   :note "The guard is 'authenticated'. Authentication is stage 1 for every route (the stage table: 'authentication and request-only authorization'), so no row of this source encodes it.")
         ("PREF-02" :when ()
                   :note "As PREF-01: authentication is a stage of every route, not a guard of the row.")
         ("PREF-03" :when ((entry-fence t) (request-valid t) (if-match t) (receipt nil)
                           (revision-matches t))
                    :note "'expected revision is 0' is revision-matches while unset.")
         ("PREF-04" :when ((entry-fence t) (request-valid t) (if-match t) (receipt nil)
                           (revision-matches t) (units-differ t)))
         ("PREF-05" :when ((entry-fence t) (request-valid t) (if-match t) (receipt nil)
                           (revision-matches t) (units-differ nil))))
  :otherwise
  ((:events ("replace-preferences")
    :when ((entry-fence nil)) :kind :stated :outcome "subject-deleted"
    :cite "=subject-deleted= (=401=), not =422= or =428=")
   (:events ("replace-preferences")
    :when ((receipt t)) :kind :stated :outcome "subject-deleted"
    :cite "the purge commits first and the write is =subject-deleted=")
   (:events ("replace-preferences")
    :when ((entry-fence t) (if-match nil)) :kind :stated :outcome "428 precondition_required"
    :cite "it is =428 precondition_required= at the adapter")
   (:events ("replace-preferences")
    :when ((entry-fence t) (if-match t) (request-valid nil)) :kind :stated
    :outcome "validation-failed"
    :cite "the adapter's request validation (=422=)")
   (:events ("replace-preferences")
    :when ((revision-matches nil)) :kind :stated :outcome "revision-precondition-failed"
    :cite "the revision comparison (=412=)")))

;;; ------------------------------------------------------------------------
;;; Provider call admission

(define-machine "tenki/admission"
  :file ".plans/characterization/tenki-weather-state-model.org"
  :tables ("Admission transition table" "Using a geocoding answer to place a location")
  :series ("ADM")
  ;; Neither table has a Source column: the machine has one state.
  :states ("*")
  :atoms ((breaker-passes "the breaker is closed, or open with the open period ended")
          (operation "the operation of the call" :geocoding :weather)
          (subject-budget-room "the subject's budget (that of the call's operation) has room")
          (outbound-room "the outbound call budget has room")
          (geocoding-fresh "the geocoding value is fresh (CACHE-01 or CACHE-04)"))
  :rows (("ADM-01" :event "call requested"
                   :when ((breaker-passes t) (subject-budget-room t) (outbound-room t)))
         ("ADM-02" :event "call requested" :when ((breaker-passes nil)))
         ("ADM-03" :event "call requested"
                   :when ((breaker-passes t) (operation :geocoding) (subject-budget-room nil))
                   :note "The event cells say 'call requested', 'geocoding call requested' and 'weather call requested'. They are one event: the model says exactly one of ADM-01 to ADM-04 and ADM-07 matches every request for a call. The operation is an atom.")
         ("ADM-04" :event "call requested"
                   :when ((breaker-passes t) (subject-budget-room t) (outbound-room nil)))
         ("ADM-05" :when ((geocoding-fresh t)))
         ("ADM-06" :event "the geocoding read returns" :when ((geocoding-fresh nil)))
         ("ADM-07" :event "call requested"
                   :when ((breaker-passes t) (operation :weather) (subject-budget-room nil))
                   :note "See ADM-03.")))

;;; ------------------------------------------------------------------------
;;; Cache entry

(define-machine "tenki/cache"
  :file ".plans/characterization/tenki-weather-state-model.org"
  :tables ("Cache transition table")
  :series ("CACHE")
  ;; The model's own matrix splits =stale= into hold over and hold in force.
  ;; Those are two states here, so that a guard on the hold is a state.
  :states ("absent" "fresh" "refreshing" "stale-hold-over" "stale-hold-in-force" "failed-until")
  :aliases (("any" "absent" "fresh" "refreshing" "stale-hold-over" "stale-hold-in-force" "failed-until")
            ("any state except refreshing" "absent" "fresh" "stale-hold-over" "stale-hold-in-force" "failed-until")
            ("stale with the hold over" "stale-hold-over")
            ("stale with the hold in force" "stale-hold-in-force"))
  :atoms ((can-wait "the request can still wait for a provider call (false: it has spent its provider-wait allowance)")
          (admission-grants "admission grants the call (ADM-01); false: admission refuses it")
          (overdue "the in-flight call started more than the provider timeout ago (CACHE-03's 'else', and the read clause of CACHE-13)")
          (marker-ours "the entry's in-flight marker is this fetch's (and, for success, the entry still belongs to this instance generation)")
          (value-in-window "a value is present and still inside the max-stale window")
          (over-max "the count of entries not in refreshing is above max-entries")
          (instance-stopping "Tenki drains or stops under ADR 0007")
          (waiter-timeout "a waiter has waited the provider timeout and the in-flight marker is still the one it waited on"))
  :rows (("CACHE-01" :when ((can-wait t)))
         ("CACHE-02" :when ((can-wait t) (admission-grants t)))
         ("CACHE-03" :when ((can-wait t) (overdue nil))
                     :note "'(else CACHE-13)' is declared as a stated answer for overdue = t.")
         ("CACHE-04" :when ((marker-ours t))
                     :note "The generation clause is folded into marker-ours.")
         ("CACHE-05" :when ((marker-ours t) (value-in-window t)))
         ("CACHE-06" :when ((marker-ours t) (value-in-window nil)))
         ("CACHE-07" :when ((can-wait t)))
         ("CACHE-08" :when ((can-wait t)))
         ("CACHE-09" :when ((can-wait t) (admission-grants nil)))
         ("CACHE-10" :when ((over-max t)))
         ("CACHE-11" :when ((instance-stopping t)))
         ("CACHE-12" :when ((can-wait nil)))
         ("CACHE-13" :when (:or ((waiter-timeout t)) ((can-wait t) (overdue t)))
                     :note "Two ways to become overdue, as the guard says 'one of two'. The read clause is 'a read, by a request that can still wait': can-wait t with overdue t."))
  :otherwise
  ((:events ("read") :when ((can-wait nil)) :kind :stated :outcome "CACHE-12"
    :cite "the request can still wait (else CACHE-12)")
   (:events ("read") :states ("refreshing") :when ((can-wait t) (overdue t)) :kind :stated
    :outcome "CACHE-13"
    :cite "(else CACHE-13)")
   (:events ("non-waiting read") :when ((can-wait t)) :kind :not-applicable
    :why "a non-waiting read is made for a request that has spent its provider-wait allowance; a request that can still wait makes a read")
   (:events ("fetch succeeds" "fetch fails") :when ((marker-ours nil))
    :kind :stated :outcome "discarded"
    :cite "marker is no longer its own (CACHE-13 or CACHE-11 ran first) is discarded")
   (:events ("fetch succeeds" "fetch fails")
    :states ("absent" "fresh" "stale-hold-over" "stale-hold-in-force" "failed-until")
    :when ((marker-ours t)) :kind :stated :outcome "cannot occur"
    :cite "cannot occur: no call is tracked | cannot occur | CACHE-04 (success)")
   (:events ("the in-flight call is overdue") :when ((waiter-timeout nil) (overdue nil))
    :kind :not-applicable
    :why "the event is that one of its two triggers happened; neither happened while the call is not overdue")
   (:events ("the in-flight call is overdue") :when ((waiter-timeout nil) (can-wait nil))
    :kind :not-applicable
    :why "the event is that one of its two triggers happened; a read that cannot wait is not the read trigger")
   (:events ("the in-flight call is overdue")
    :states ("absent" "fresh" "stale-hold-over" "stale-hold-in-force" "failed-until")
    :kind :stated :outcome "cannot occur"
    :cite "a waiter's wait ends without a result | cannot occur: no one waits | cannot occur | CACHE-13")
   (:events ("eviction") :states ("refreshing") :kind :stated :outcome "not evictable"
    :cite "not evictable")
   (:events ("eviction") :when ((over-max nil)) :kind :not-applicable
    :why "the event is the eviction check with the count above the maximum")
   (:events ("instance stop") :when ((instance-stopping nil)) :kind :not-applicable
    :why "the event is the instance stopping")))

;;; ------------------------------------------------------------------------
;;; Circuit breaker

(define-machine "tenki/breaker"
  :file ".plans/characterization/tenki-weather-state-model.org"
  :tables ("Circuit breaker machine")
  :series ("BRK")
  :states ("closed" "open" "half-open")
  :aliases (("any" "closed" "open" "half-open"))
  :atoms ((failures-reach-threshold "failures inside the window, this one included, reach failure-threshold")
          (period-ended "the open period has ended")
          (budgets-admit "every budget that applies to the call admits it")
          (probe-within-timeout "the probe in flight started no more than the provider timeout ago")
          (tracked-probe "the call is the probe the breaker tracks"))
  :rows (("BRK-01" :when ())
         ("BRK-02" :when ())
         ("BRK-03" :when ((failures-reach-threshold nil)))
         ("BRK-04" :when ((failures-reach-threshold t)))
         ("BRK-05" :when ((period-ended nil)))
         ("BRK-06" :when ((period-ended t) (budgets-admit t)))
         ("BRK-07" :when ((probe-within-timeout t)))
         ("BRK-08" :when ((tracked-probe t)))
         ("BRK-09" :when ((tracked-probe t)))
         ("BRK-10" :when ()
                  :note "The guard says the call was not a probe. 'Every call is admitted while the breaker is =closed= or is a probe', so a call admitted while closed is never a probe and the guard only restates the event.")
         ("BRK-11" :when ())
         ("BRK-12" :when ((probe-within-timeout nil)))
         ("BRK-13" :when ((period-ended t) (budgets-admit nil)))
         ("BRK-14" :when ()))
  :otherwise
  ((:events ("call succeeds" "call fails") :states ("open" "half-open") :kind :stated
    :outcome "BRK-10"
    :cite "the result still completes its cache entry but does not move the breaker")
   (:events ("probe succeeds" "probe fails or is cancelled") :states ("closed" "open")
    :when ((tracked-probe t)) :kind :stated :outcome "cannot occur"
    :cite "cannot occur: no probe is tracked")
   (:events ("probe succeeds" "probe fails or is cancelled")
    :when ((tracked-probe nil)) :kind :stated :outcome "BRK-14 (the result is ignored)"
    :cite "the breaker ignores the result")
   (:events ("result of a call admitted while closed arrives") :states ("closed") :kind :stated
    :outcome "BRK-02 through BRK-04"
    :cite "an ordinary result in =closed=")
   ))

;;; ------------------------------------------------------------------------
;;; Deletion participant

(define-machine "tenki/deletion"
  :file ".plans/characterization/tenki-weather-state-model.org"
  :tables ("Deletion participant")
  :series ("TDEL")
  ;; The Source cell is the receipt, which is an atom here, as in akaibu/purge.
  :states ("*")
  :atoms ((receipt "a deletion receipt exists for the subject")
          (file-present "the Tenki database file exists")
          (db-ok "the database opens, is not busy past its timeout, and its migration history is current"))
  :never ((:when ((file-present nil) (db-ok t))
           :why "an absent file does not open")
          (:when ((file-present nil) (receipt t))
           :why "the receipt is a row in the Tenki database, which does not exist when the file is absent"))
  :rows (("TDEL-01" :event "purge-subject" :source ("*")
                    :when ((receipt nil) (db-ok t))
                    :note "Source 'no receipt for the subject' is the guard receipt nil.")
         ("TDEL-02" :event "purge-subject" :source ("*") :when ((receipt t))
                    :note "The event cell is 'purge-subject replay'; it is the same event as the other three. Source 'receipt present for the subject' is the guard receipt t.")
         ("TDEL-03" :event "purge-subject" :source ("*") :when ((db-ok nil))
                    :note "The guard does not mention the file or the receipt. It is not narrowed: the model does not say so.")
         ("TDEL-04" :event "purge-subject" :source ("*") :when ((file-present nil))
                    :note "The guard does not mention the receipt. It is not narrowed: the model does not say so.")))
