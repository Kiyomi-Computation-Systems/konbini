;;;; Declarations for .plans/characterization/akaibu-bookmark-state-model.org.
;;;; DECLARING.org explains the form. This file is the worked example.

(in-package #:transition-tables)

(define-machine "akaibu/bookmark"
  :file ".plans/characterization/akaibu-bookmark-state-model.org"
  :tables ("Bookmark transition table")
  :series ("BM")
  ;; "purged (no row)" in the diagram is the absence of a row.
  :states ("absent" "live" "deleted")
  :atoms ((receipt "a deletion receipt exists for the subject")
          (request-valid "valid canonical URL, user fields and exact tags")
          (key-claimed "a live bookmark of the subject holds the URL key")
          (owned "the request subject owns the bookmark")
          (revision-matches "the expected revision is the current revision")
          (differs "the desired or published content differs from what is stored")
          (lease-ok "the completion holds a current and unexpired lease")
          (eligible "eligible operation, and a valid candidate or an unchanged transport result")
          (carries-tag "the bookmark carries the tag when the transaction starts")
          (archive-candidate "no page published, last refresh failed with an archive-eligible class, archive disposition none, valid recovered candidate"))
  :rows (("BM-01" :event "create-bookmark"
                  :when ((receipt nil) (request-valid t) (key-claimed nil))
                  :note "The event cell also names import records; they are one event here.")
         ("BM-02" :when ((owned t)))
         ("BM-03" :when ((receipt nil) (owned t) (revision-matches t) (differs t)))
         ("BM-04" :when ((receipt nil) (owned t) (revision-matches t) (differs nil)))
         ("BM-05" :when ((receipt nil) (lease-ok t) (eligible t) (differs t)))
         ("BM-06" :when ((receipt nil) (lease-ok t) (eligible t) (differs nil))
                  :note "'or the transport result is unchanged' is folded into differs=nil. Read word for word, 'same as BM-05' also asks for a valid candidate, which an unchanged result never has.")
         ("BM-07" :when ((receipt nil) (owned t) (revision-matches t)))
         ("BM-08" :when ((receipt nil) (carries-tag t)))
         ("BM-09" :when ((receipt nil) (carries-tag t)))
         ("BM-10" :when ((receipt nil) (archive-candidate t)))
         ("BM-11" :when ((receipt nil))))
  :otherwise
  ((:events ("create-bookmark" "replace-bookmark" "delete-bookmark"
             "rename-organization-tag with outcome renamed or merged"
             "delete-organization-tag")
    :when ((receipt t)) :kind :stated :outcome "subject-deleted"
    :cite "If the purge commits first, the request returns =subject-deleted= and writes nothing")
   (:events ("read-live-bookmark" "replace-bookmark" "delete-bookmark")
    :states ("absent" "deleted") :kind :stated :outcome "bookmark-not-found"
    :cite "absent, deleted, and foreign bookmarks share the same local =bookmark-not-found= outcome")
   (:events ("read-live-bookmark" "replace-bookmark" "delete-bookmark")
    :states ("live") :when ((owned nil)) :kind :stated :outcome "bookmark-not-found"
    :cite "absent, deleted, and foreign bookmarks share the same local =bookmark-not-found= outcome")
   (:events ("replace-bookmark" "delete-bookmark")
    :states ("live") :when ((revision-matches nil)) :kind :stated
    :outcome "revision-precondition-failed"
    :cite "a stale one is =revision-precondition-failed=")
   (:events ("create-bookmark") :when ((request-valid nil)) :kind :stated
    :outcome "validation-failed"
    :cite "=validation-failed=: the request's fields are invalid")
   (:events ("create-bookmark") :states ("absent") :when ((key-claimed t)) :kind :stated
    :outcome "live-bookmark-url-conflict"
    :cite "=create-bookmark= for one URL is =live-bookmark-url-conflict=")
   (:events ("create-bookmark") :states ("live" "deleted") :kind :not-applicable
    :why "create-bookmark makes a new aggregate, which is absent before it; a URL that is already live is the key-claimed guard, and a tombstone has released its key")
   (:events ("publish-refresh-result") :when ((receipt t)) :kind :stated :outcome "discarded"
    :cite "=discarded= means the operation row is gone (MR-10) or a deletion receipt exists for its subject")
   (:events ("publish-refresh-result") :states ("absent") :kind :stated :outcome "discarded"
    :cite "=discarded= means the operation row is gone (MR-10) or a deletion receipt exists for its subject")
   (:events ("publish-refresh-result") :states ("deleted") :kind :stated :outcome "cancelled"
    :cite "=cancelled= means the operation is in state =cancelled= because its bookmark was deleted (MR-07)")
   (:events ("publish-refresh-result") :states ("live") :when ((lease-ok nil)) :kind :stated
    :outcome "stale-lease"
    :cite "=stale-lease= is given only when the operation row exists and is not cancelled")
   (:events ("publish-archive-result") :states ("live" "deleted")
    :when ((archive-candidate nil)) :kind :stated :outcome "skipped_changed"
    :cite "the backfill records =skipped_changed= and BM-10 does not run")
   (:events ("publish-archive-result") :states ("deleted") :kind :stated
    :outcome "skipped_changed"
    :cite "If the recheck in the write transaction fails (the bookmark was deleted")
   (:events ("publish-archive-result") :when ((receipt t)) :kind :stated
    :outcome "discarded"
    :cite "and the backfill result is discarded")
   (:events ("purge-subject (SP-01)") :when ((receipt t)) :kind :stated
    :outcome "already-purged (SP-02)"
    :cite "write nothing; outcome =already-purged(receipt)= with the stored receipt")
   (:events ("rename-organization-tag with outcome renamed or merged"
             "delete-organization-tag")
    :states ("deleted") :kind :stated :outcome "unchanged"
    :cite "A tombstone takes neither transition")
   (:events ("rename-organization-tag with outcome renamed or merged"
             "delete-organization-tag")
    :states ("live") :when ((carries-tag nil)) :kind :stated :outcome "unchanged"
    :cite "BM-08 and BM-09 are applied once per affected bookmark")
   (:events ("rename-organization-tag with outcome renamed or merged"
             "delete-organization-tag" "publish-archive-result")
    :states ("absent") :kind :not-applicable
    :why "a tag command and the archive backfill act on bookmarks that exist; a bookmark row goes away only in the purge, which leaves a receipt")
   (:events ("purge-subject (SP-01)") :states ("absent") :kind :not-applicable
    :why "BM-11 runs once for each bookmark the subject has; an absent bookmark is not one")))

(define-machine "akaibu/refresh"
  :file ".plans/characterization/akaibu-bookmark-state-model.org"
  :tables ("Refresh transition table")
  :series ("MR")
  :states ("absent" "pending" "leased" "retry" "completed" "terminal-failed" "cancelled")
  :aliases (("any state" "pending" "leased" "retry" "completed" "terminal-failed" "cancelled"))
  :terminal ("completed" "terminal-failed" "cancelled")
  :terminal-exits ("MR-10" "MR-11")
  :atoms ((receipt "a deletion receipt exists for the subject")
          (bookmark-ok "the bookmark is live and owned by the subject")
          (active-operation "the bookmark has an operation in pending, leased or retry")
          (key-recorded "the idempotency gate or the re-check finds a record for the key")
          (claimable "next-at is due, the isolation rule permits the claim, and the conditional claim succeeds")
          (token-ok "the completing token is current and unexpired")
          (eligible "the bookmark is live and the operation still eligible")
          (completion "what the worker reports" :success :retryable :terminal :release)
          (attempt "the attempt count against the attempt limit" :below :at-or-above)
          (expired "the lease has expired")
          (token-same "the row still holds the expired token the recovery read")
          (charged "the leased-work rules charge this expiry")
          (retention-due "completion time is older than the retention key"))
  :rows (("MR-01" :when ((receipt nil) (bookmark-ok t) (active-operation nil) (key-recorded nil)))
         ("MR-02" :when ((receipt nil) (bookmark-ok t) (claimable t)))
         ("MR-03" :event "complete-metadata-refresh"
                  :when ((token-ok t) (completion :success) (eligible t)))
         ("MR-04" :event "complete-metadata-refresh"
                  :when ((token-ok t) (completion :retryable) (attempt :below)))
         ("MR-05" :event "complete-metadata-refresh"
                  :when (:or ((token-ok t) (completion :terminal))
                             ((token-ok t) (completion :retryable) (attempt :at-or-above))))
         ("MR-09" :event "complete-metadata-refresh"
                  :when ((token-ok t) (completion :release)))
         ("MR-06" :event "recover expired lease"
                  :when ((expired t) (token-same t) (charged t) (attempt :below)))
         ("MR-08" :event "recover expired lease"
                  :when ((expired t) (token-same t) (charged t) (attempt :at-or-above)))
         ("MR-12" :event "recover expired lease"
                  :when ((expired t) (token-same t) (charged nil))
                  :note "'earlier generation' and 'process-recoveries below the maximum' are what make an expiry free; the model says the leased-work rules decide it.")
         ("MR-07" :when ())
         ("MR-10" :when ())
         ("MR-11" :when ((retention-due t))))
  :otherwise
  ((:events ("request-metadata-refresh") :when ((receipt t)) :kind :stated
    :outcome "subject-deleted"
    :cite "If the purge commits first, the request returns =subject-deleted= and writes nothing")
   (:events ("request-metadata-refresh") :states ("absent") :when ((active-operation t))
    :kind :stated :outcome "metadata-refresh-already-active"
    :cite "A request while another operation is active returns the typed local =metadata-refresh-already-active= outcome")
   (:events ("request-metadata-refresh") :states ("absent") :when ((key-recorded t))
    :kind :stated :outcome "the stored response"
    :cite "A replay of =request-metadata-refresh= creates nothing and returns the stored response")
   (:events ("request-metadata-refresh") :states ("absent") :when ((bookmark-ok nil))
    :kind :stated :outcome "bookmark-not-found"
    :cite "=bookmark-not-found= and =tag-not-found=")
   (:events ("request-metadata-refresh") :states ("completed" "terminal-failed" "cancelled")
    :kind :stated :outcome "the request makes a new operation; this row is unchanged"
    :cite "The arrow from =absent= to =pending= creates a new operation; it never reopens a terminal one")
   (:events ("request-metadata-refresh") :states ("pending" "leased" "retry")
    :kind :stated :outcome "metadata-refresh-already-active; this row is unchanged"
    :cite "A request while another operation is active returns the typed local =metadata-refresh-already-active= outcome")
   (:events ("claim-due-metadata-refreshes") :states ("pending" "retry")
    :when (:or ((claimable nil)) ((bookmark-ok nil)) ((receipt t)))
    :kind :not-applicable
    :why "the claim selects the rows that meet the guard; a row it does not select is unchanged")
   (:events ("claim-due-metadata-refreshes")
    :states ("absent" "leased" "completed" "terminal-failed" "cancelled")
    :kind :not-applicable
    :why "the claim selects rows in pending or retry only")
   (:events ("complete-metadata-refresh") :states ("leased") :when ((token-ok nil))
    :kind :stated :outcome "stale-lease"
    :cite "the late completion returns =stale-lease= and has no effect")
   (:events ("complete-metadata-refresh") :states ("cancelled") :kind :stated
    :outcome "cancelled"
    :cite "=cancelled= means the operation is in state =cancelled= because its bookmark was deleted (MR-07)")
   (:events ("complete-metadata-refresh") :states ("absent") :kind :stated
    :outcome "discarded"
    :cite "=discarded= means the operation row is gone (MR-10) or a deletion receipt exists for its subject")
   (:events ("complete-metadata-refresh") :states ("pending" "retry" "completed" "terminal-failed")
    :kind :stated :outcome "stale-lease"
    :cite "=stale-lease= is given only when the operation row exists and is not cancelled")
   (:events ("recover expired lease")
    :states ("absent" "pending" "retry" "completed" "terminal-failed" "cancelled")
    :kind :not-applicable :why "only a leased row has a lease to expire")
   (:events ("recover expired lease") :states ("leased")
    :when (:or ((expired nil)) ((token-same nil)))
    :kind :not-applicable
    :why "recovery selects expired leases and is conditional on the token it read; otherwise the row is unchanged")
   (:events ("bookmark deletion") :states ("completed" "terminal-failed" "cancelled")
    :kind :stated :outcome "unchanged"
    :cite "An operation that was already terminal keeps its state and outcome.")
   (:events ("bookmark deletion") :states ("absent") :kind :not-applicable
    :why "MR-07 is applied to the operations the deleted bookmark has")
   (:events ("retention removal") :states ("completed" "terminal-failed" "cancelled")
    :when ((retention-due nil)) :kind :not-applicable
    :why "retention selects rows older than the key")
   (:events ("retention removal") :states ("absent" "pending" "leased" "retry")
    :kind :not-applicable :why "retention selects terminal rows only")
   (:events ("subject purge") :states ("absent") :kind :not-applicable
    :why "MR-10 runs once for each operation row the subject has")))

(define-machine "akaibu/idempotency"
  :file ".plans/characterization/akaibu-bookmark-state-model.org"
  :tables ("Idempotency records")
  :series ("IR")
  :states ("stored")
  :aliases (("a stored record" "stored"))
  :atoms ((record-expired "the record was stored 24 hours or more before now"))
  :rows (("IR-01" :when ((record-expired t))))
  :otherwise
  ((:when ((record-expired nil)) :kind :not-applicable
    :why "the periodic pass selects expired records only")))

(define-machine "akaibu/purge"
  :file ".plans/characterization/akaibu-bookmark-state-model.org"
  :tables ("Subject purge and the deletion fence")
  :series ("SP")
  ;; The table has no Source column: the machine has one state.
  :states ("*")
  :atoms ((file-present "the Akaibu database file exists")
          (storage-ok "the database opens, its migration history is current, and no storage error occurs")
          (receipt "a receipt exists for the subject"))
  :never ((:when ((file-present nil) (receipt t))
           :why "the receipt is a row of the database file")
          (:when ((file-present nil) (storage-ok t))
           :why "an absent file does not open"))
  :rows (("SP-01" :event "purge-subject" :when ((storage-ok t) (receipt nil)))
         ("SP-02" :event "purge-subject" :when ((receipt t)))
         ("SP-03" :event "purge-subject" :when ((file-present t) (storage-ok nil))
                  :note "The guard does not mention the file; file-present=t is taken from SP-04 and from 'An absent database file is SP-04'.")
         ("SP-04" :event "purge-subject" :when ((file-present nil)))))
