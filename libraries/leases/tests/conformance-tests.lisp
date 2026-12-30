(in-package #:konbini.lib.leases.tests)

;;;; The groups LEASE-TOKEN-EXPIRY-DRAIN and LEASE-ATTEMPTS-BACKOFF of
;;;; konbini.lib.leases/conformance (Phase 3 plan, WP17): two conforming work tables, one for
;;;; each charging mode, and a broken one for each assertion.

(defun conformance-broken (mode &rest defects)
  "What the groups report of the table that charges MODE with DEFECTS."
  (conformance-reported (conformance-adapter mode :defects defects)))

(defun conformance-finding (mode kind)
  "How a finding of KIND about the table that charges MODE begins."
  (concatenate 'string (conformance-table-work (conformance-table mode)) ": " kind))

;;; The starting test

(define-test conformance-recoveries-on-a-row-that-is-replaced-are-reported
  ;; the next item for the same thing begins at 0. Its state, its attempt and its next-due time
  ;; are right, so a suite that looked at those alone would pass it
  (both-modes (mode)
    (is equal (list (list "the process recoveries outlive the item"
                          (conformance-finding mode "wrong-recoveries")))
        (conformance-broken mode :recoveries-on-the-item)
        "~S" mode)))

(define-test conformance-a-limit-that-is-equal-is-reported
  (both-modes (mode)
    (is equal (list (list "a count above a lowered limit"
                          (conformance-finding mode "wrong-outcome")
                          (conformance-finding mode "wrong-state")))
        (conformance-broken mode :limit-is-equal)
        "~S" mode)))

;;; One broken table for each assertion

(defun conformance-judged (rows adapter-of)
  "Check for each of ROWS, lists (DEFECT MODES CASE KIND ...), and each of its MODES, or both,
that the group's CASE reports the adapter that ADAPTER-OF answers for the mode and the defect,
with findings of these kinds and no other."
  (dolist (row rows)
    (destructuring-bind (defect modes case &rest kinds) row
      (dolist (mode (or modes '(:attempt :failures)))
        (is equal (mapcar (lambda (kind) (conformance-finding mode kind)) kinds)
            (cdr (assoc case (conformance-reported (funcall adapter-of mode defect))
                        :test #'string=))
            "~S ~S" defect mode)))))

(define-test conformance-each-broken-table-is-reported-by-its-assertion
  (conformance-judged
   '(;; a claim
     (:claim-spends-two (:attempt) "a claim" "wrong-attempt")
     (:claim-is-longer () "a claim" "wrong-expiry")
     (:claim-names-another-generation () "a claim" "wrong-generation")
     (:claim-clears-recoveries () "a completion" "wrong-recoveries")
     (:claims-early () "a claim" "claimed-early")
     (:claims-an-ended-item () "a claim" "claimed-not-waiting")
     (:claims-nothing () "a claim" "not-claimed")
     (:one-token () "a claim" "token-used-twice")
     ;; the suite can come between two workers only at the library's decision
     (:claims-nothing () "two claims of one item" "decision-not-seen")
     (:decides-outside () "two claims of one item" "two-holders")
     ;; the loser is told that it lost, and has written over the winner's lease
     (:loser-overwrites () "two claims of one item" "wrong-token")
     (:claim-is-longer () "two claims of one item" "wrong-expiry")
     (:an-empty-claim-moves-the-due () "a claim" "wrong-due")
     ;; the item is judged beside leases that are in no row of the database
     (:remembers-the-others () "a work item to test" "not-from-the-database")
     ;; isolation, and the order of suspect items
     (:ignores-the-others () "suspect work is worked on alone" "not-isolated")
     (:ignores-what-is-held () "suspect work is worked on alone" "not-isolated")
     (:blind-to-generations () "suspect work is worked on alone" "not-claimed")
     (:orders-by-id () "the order of two due suspect items" "wrong-order")
     (:latest-due-first () "the order of two due suspect items" "wrong-order")
     (:ties-backwards () "the order of two due suspect items" "wrong-order")
     ;; the steps of the holder
     (:takes-any-token () "a step without a valid token" "wrong-outcome")
     (:takes-an-earlier-token () "a step without a valid token" "wrong-outcome")
     (:takes-a-foreign-token () "a step without a valid token" "wrong-outcome")
     (:takes-a-recovered-token () "a step without a valid token" "wrong-outcome")
     (:complete-takes-any-token () "a step without a valid token" "wrong-outcome")
     (:checkpoint-takes-any-token (:failures) "a step without a valid token" "wrong-outcome")
     (:renewing-checkpoint-takes-any-token (:failures) "a step without a valid token"
      "wrong-outcome")
     (:release-takes-any-token () "a step without a valid token" "wrong-outcome")
     (:takes-an-expired-token () "a step without a valid token" "wrong-outcome")
     (:expires-early () "a completion" "wrong-outcome")
     (:answers-nothing () "a completion" "wrong-outcome")
     (:completion-keeps-recoveries () "a completion" "wrong-recoveries")
     (:checkpoint-keeps-recoveries (:failures) "a checkpoint" "wrong-recoveries")
     (:checkpoint-changes-the-token (:failures) "a checkpoint" "wrong-token")
     ;; an item that the event does not concern
     (:completion-clears-every-thing () "suspect work is worked on alone" "wrong-recoveries")
     (:checkpoint-renews (:failures) "a checkpoint" "wrong-expiry")
     (:checkpoint-does-not-renew (:failures) "a checkpoint" "wrong-expiry")
     (:release-clears-recoveries () "a drain release" "wrong-recoveries")
     (:release-spends (:attempt) "a drain release" "wrong-attempt")
     (:release-waits () "a drain release" "wrong-due")
     (:charge-is-due-at-once () "the charge of an expiry" "wrong-due")
     ;; two at once: the late one writes by the identifier alone, or while anyone has a lease
     (:recovers-outside (:attempt) "two recoveries of one lease"
      "wrong-state" "wrong-attempt")
     (:recovers-outside (:failures) "two recoveries of one lease" "wrong-state")
     (:recovers-what-is-leased (:attempt) "two recoveries of one lease"
      "wrong-state" "wrong-attempt")
     (:recovers-what-is-leased (:failures) "two recoveries of one lease" "wrong-state")
     (:late-recovery-counts () "two recoveries of one lease" "wrong-recoveries")
     (:recovers-outside () "a step and a recovery at once" "wrong-state" "wrong-recoveries")
     (:steps-outside (:attempt) "a step and a recovery at once"
      "wrong-state" "wrong-attempt" "wrong-recoveries")
     (:steps-outside (:failures) "a step and a recovery at once"
      "wrong-state" "wrong-recoveries" "wrong-token" "wrong-expiry")
     (:steps-on-what-is-leased (:attempt) "a step and a recovery at once"
      "wrong-state" "wrong-attempt" "wrong-recoveries")
     (:steps-on-what-is-leased (:failures) "a step and a recovery at once"
      "wrong-state" "wrong-recoveries" "wrong-token" "wrong-expiry")
     ;; a recovery by the token alone takes back a lease that its holder has renewed
     (:recovers-by-the-token (:failures) "a step and a recovery at once"
      "wrong-state" "wrong-recoveries")
     (:late-step-is-not-told () "a step and a recovery at once" "wrong-outcome")
     (:completion-clears-every-due () "suspect work is worked on alone" "wrong-due")
     ;; an expired lease
     (:recovers-early () "an expiry in the same process" "wrong-state")
     (:recovers-late () "an expiry in the same process" "wrong-state")
     (:recovers-one (:attempt) "the order of two due suspect items"
      "wrong-state" "wrong-attempt" "wrong-recoveries")
     (:always-free (:failures) "an expiry in the same process" "wrong-recoveries" "wrong-due")
     (:never-free (:failures) "an expiry after a restart" "wrong-recoveries" "wrong-due")
     (:free-once-more (:failures) "an expiry after a restart" "wrong-recoveries" "wrong-due")
     (:free-once-less (:failures) "an expiry after a restart" "wrong-recoveries" "wrong-due")
     (:free-spends (:attempt) "an expiry after a restart" "wrong-attempt")
     (:free-is-not-counted () "an expiry after a restart" "wrong-recoveries")
     (:charge-clears-recoveries () "an expiry after a restart" "wrong-recoveries")
     (:last-charge-clears-recoveries () "the process recoveries outlive the item"
      "wrong-recoveries")
     (:charge-gives-back (:attempt) "an expiry in the same process" "wrong-attempt")
     (:backoff-from-the-expiry () "the charge of an expiry" "wrong-due")
     ;; the charged count and the backoff
     (:limit-is-above () "failures up to the limit" "wrong-outcome")
     (:limit-is-above () "the charge of an expiry" "wrong-state")
     (:backoff-is-none () "failures up to the limit" "wrong-due")
     (:backoff-without-cap () "a count above a lowered limit" "wrong-due")
     (:failure-keeps-recoveries () "failures up to the limit" "wrong-recoveries")
     (:failure-counts-nothing (:failures) "failures up to the limit" "wrong-failure-count")
     (:failure-counts-two (:failures) "failures up to the limit" "wrong-failure-count")
     (:last-failure-counts-nothing (:failures) "failures up to the limit" "wrong-failure-count")
     (:charge-counts-nothing (:failures) "the charge of an expiry" "wrong-failure-count")
     (:charge-counts-nothing (:failures) "the process recoveries outlive the item"
      "limit-not-reached")
     (:last-charge-counts-nothing (:failures) "the charge of an expiry" "wrong-failure-count")
     (:free-counts (:failures) "the charge of an expiry" "wrong-failure-count")
     (:free-forgets-the-count (:failures) "the charge of an expiry" "wrong-failure-count")
     (:remembers-the-count (:failures) "the charge of an expiry" "wrong-failure-count")
     (:free-looks-at-the-limit (:failures) "the charge of an expiry" "wrong-state"
      "wrong-recoveries" "wrong-failure-count")
     (:release-counts (:failures) "the charge of an expiry" "wrong-failure-count")
     (:fail-takes-any-token () "a stale step changes no count" "wrong-outcome")
     (:complete-takes-any-token () "a stale step changes no count" "wrong-outcome")
     (:checkpoint-takes-any-token (:failures) "a stale step changes no count" "wrong-outcome")
     (:renewing-checkpoint-takes-any-token (:failures) "a stale step changes no count"
      "wrong-outcome")
     (:release-takes-any-token () "a stale step changes no count" "wrong-outcome")
     (:stale-counts (:failures) "a stale step changes no count" "wrong-failure-count")
     (:stale-completion-counts (:failures) "a stale step changes no count"
      "wrong-failure-count"))
   (lambda (mode defect) (conformance-adapter mode :defects (list defect)))))

(define-test conformance-the-cap-is-reached-however-low-the-limit
  ;; the thirteenth charged event is the first to wait for the cap
  (conformance-judged
   '((:backoff-without-cap () "a count above a lowered limit" "wrong-due"))
   (lambda (mode defect)
     (conformance-adapter mode :defects (list defect)
                               :policy (policy-of mode :limit 1 :backoff-base-seconds 1
                                                       :backoff-cap-seconds 3000)))))

(define-test conformance-the-second-group-counts-what-two-at-once-write
  ;; the first group does not look at the failure count
  (flet ((second-group (defect)
           (mapcar (lambda (failure)
                     (cons (car failure) (remove-duplicates
                                          (mapcar #'conformance-kind (cdr failure))
                                          :test #'string= :from-end t)))
                   (konbini.lib.test-support:conformance-group-failures
                    (konbini.lib.leases.conformance:lease-attempts-backoff)
                    (conformance-adapter :failures :defects (list defect))))))
    (is equal '(("two recoveries of one lease"
                 "fetch work: wrong-failure-count" "fetch work: wrong-recoveries")
                ("a step and a recovery at once" "fetch work: wrong-failure-count"))
        (second-group :late-recovery-counts))
    (is equal '(("two claims of one item" "fetch work: wrong-failure-count"))
        (second-group :loser-counts-a-failure))
    ;; a failure decided, a recovery, and then the write of the failure
    (is equal '("a step and a recovery at once")
        (mapcar #'car (second-group :steps-outside)))))

(define-test conformance-two-at-once-are-on-two-connections
  ;; a call inside a call: the outer one is the worker that has decided and not yet written
  (let ((table (conformance-table :failures))
        (outer '())
        (pairs '()))
    (flet ((watching (name function)
             (lambda (connection &rest arguments)
               (when outer
                 (destructuring-bind (outer-name . outer-connection) (first outer)
                   (push (list outer-name name (eq outer-connection connection)) pairs)))
               (push (cons name connection) outer)
               (unwind-protect (apply function connection arguments)
                 (pop outer)))))
      (is equal '()
          (conformance-failures
           (conformance-adapter
            :failures
            :claim (watching :claim (conformance-claim! table (list table)
                                                        '(:decides-outside-and-looks)))
            :recover (watching :recover
                               (conformance-recover! table '(:recovers-outside-and-looks)))
            :renewing-checkpoint (watching :renewing-checkpoint
                                           (conformance-step! table '() :renewing-checkpoint nil))
            :complete (watching :complete
                                (conformance-step! table '(:steps-outside-and-looks)
                                                   :complete nil)))))
      ;; the one that has decided, the one that comes between, and whether they share a connection
      (dolist (pair '((:claim :claim nil) (:recover :recover nil) (:recover :claim nil)
                      (:recover :complete nil) (:recover :renewing-checkpoint nil)
                      (:complete :recover nil)))
        (true (member pair pairs :test #'equal) "~S" pair))
      (false (find t pairs :key #'third)))))

(define-test conformance-the-winner-can-go-on
  ;; the one that comes too late writes nothing, and the process refuses the winner's next step
  (let* ((table (conformance-table :failures))
         (refused '())
         (claim! (conformance-claim! table (list table) '(:decides-outside-and-looks)))
         (recover! (conformance-recover! table '(:recovers-outside-and-looks)))
         (complete! (conformance-step! table '() :complete nil)))
    (flet ((refuse-what-is-leased! (connection)
             (dolist (row (conformance-rows connection table '()))
               (when (eq :leased (lease-state (cdr row)))
                 (push (lease-token (cdr row)) refused)))))
      (let ((reported
              (conformance-reported
               (conformance-adapter
                :failures
                :claim (lambda (connection &rest arguments)
                         (or (apply claim! connection arguments)
                             (progn (refuse-what-is-leased! connection) nil)))
                :recover (lambda (connection &rest arguments)
                           (apply recover! connection arguments)
                           (refuse-what-is-leased! connection))
                :complete (lambda (connection policy now-ms generation id token)
                            (if (member token refused :test #'string=)
                                :stale-lease
                                (funcall complete! connection policy now-ms generation id
                                         token)))))))
        (dolist (case '("two claims of one item" "two recoveries of one lease"))
          (is equal '("fetch work: wrong-outcome") (cdr (assoc case reported :test #'string=))
              "~A" case))))))

(define-test conformance-every-defect-is-reported
  ;; a defect that no arrangement shows would be no proof of anything
  (dolist (defect (conformance-defects))
    (true (or (conformance-broken :failures defect)
              ;; some are of the attempt, which counts only where it is what is charged
              (conformance-broken :attempt defect)
              (conformance-broken :failures :keeps-due defect)
              (conformance-failures (conformance-adapter :failures :defects (list defect)
                                                                   :replaces? t))
              (conformance-failures (conformance-adapter :failures :defects (list defect)
                                                                   :tables *conformance-tables*)))
          "~S" defect)))

(define-test conformance-the-tables-of-one-worker-are-isolated-together
  (conformance-judged
   '((:isolates-its-own-table () "suspect work is worked on alone" "not-isolated")
     (:completion-ruins-the-other-table () "suspect work is worked on alone"
      "wrong-recoveries"))
   (lambda (mode defect)
     (conformance-adapter mode :defects (list defect) :tables *conformance-tables*)))
  ;; the item of the other table is compared too, also where that table is itself sound
  (both-modes (mode)
    (let ((other (ecase mode (:attempt :failures) (:failures :attempt))))
      (is equal (list (list "suspect work is worked on alone"
                            (conformance-finding other "wrong-recoveries")))
          (conformance-reported
           (conformance-adapter
            mode :defects '(:completion-ruins-the-other-table) :tables *conformance-tables*
            :beside (list (conformance-adapter other :tables *conformance-tables*
                                                     :beside '()))))
          "~S" mode)))
  ;; the suite cannot see the other table when the adapter does not name it
  (both-modes (mode)
    (is equal '() (conformance-failures
                   (conformance-adapter mode :defects '(:isolates-its-own-table)
                                             :tables *conformance-tables* :beside '()))
        "~S" mode)))

(define-test conformance-the-failure-count-belongs-to-the-second-group
  (flet ((first-group (defect)
           (konbini.lib.test-support:conformance-group-failures
            (konbini.lib.leases.conformance:lease-token-expiry-drain)
            (conformance-adapter :failures :defects (list defect)))))
    (dolist (defect '(:release-counts :free-counts :last-charge-counts-nothing))
      (is equal '() (first-group defect) "~S" defect))))

;;; The conforming tables

(define-test conformance-the-conforming-tables-have-no-findings
  (both-modes (mode)
    (is equal '() (conformance-failures (conformance-adapter mode)) "~S" mode)
    ;; the suite works with the policy that it is given
    (dolist (overrides '((:limit 1 :free-recovery-limit 1) (:limit 1 :free-recovery-limit 10)
                         (:limit 5 :lease-seconds 1 :backoff-base-seconds 1
                          :backoff-cap-seconds 86400)
                         (:limit 2 :backoff-base-seconds 172800)))
      (is equal '()
          (conformance-failures
           (conformance-adapter mode :policy (apply #'policy-of mode overrides)))
          "~S ~S" mode overrides))
    (dolist (variant *conformance-variants*)
      (is equal '() (conformance-failures (conformance-adapter mode :defects (list variant)))
          "~S ~S" mode variant))
    ;; one worker for both tables
    (is equal '()
        (conformance-failures (conformance-adapter mode :tables *conformance-tables*))
        "~S" mode))
  ;; a failed fetch ends, and its source gets another
  (is equal '() (conformance-failures (conformance-adapter :failures :replaces? t)))
  ;; where failures are charged the attempt is the service's
  (dolist (defect '(:claim-spends-two :release-gives-back :free-gives-back :charge-gives-back))
    (is equal '() (conformance-broken :failures defect) "~S" defect)))

;;; What a table does in its own way, by a statement

(defun conformance-in-its-way (mode ways &rest overrides)
  "What the groups report of the table that charges MODE and has WAYS."
  (conformance-reported (apply #'conformance-adapter mode :defects ways overrides)))

(define-test conformance-the-ways-of-a-table-have-no-findings-when-they-are-stated
  (both-modes (mode)
    (dolist (ways '((:one-lease) (:one-held-lease) (:keeps-due) (:one-lease :keeps-due)
                    (:one-held-lease :keeps-due) (:one-lease :null-is-at-once)
                    (:one-lease :numbers-downwards) (:keeps-due :numbers-downwards)))
      (is equal '() (conformance-in-its-way mode ways) "~S ~S" mode ways)
      ;; and both tables of the worker have them
      (is equal '() (conformance-in-its-way mode ways :tables *conformance-tables*)
          "~S ~S" mode ways)
      (is equal '() (conformance-in-its-way mode ways :policy (policy-of mode :limit 1))
          "~S ~S" mode ways)))
  (is equal '() (conformance-in-its-way :failures '(:one-lease :keeps-due) :replaces? t))
  ;; the fetch work beside a table that has one lease at a time
  (dolist (way '(:one-lease :one-held-lease))
    (is equal '()
        (conformance-reported
         (conformance-adapter
          :failures :tables *conformance-tables*
          :beside (list (conformance-adapter :attempt :tables *conformance-tables* :beside '()
                                             :defects (list way)))))
        "~S" way)))

(define-test conformance-a-statement-of-one-lease-is-checked
  (flet ((alone (mode ways stating)
           (cdr (assoc "suspect work is worked on alone"
                       (conformance-in-its-way mode ways :stating stating) :test #'string=))))
    (both-modes (mode)
      (let ((second (list (conformance-finding mode "second-lease")))
            (refused (list (conformance-finding mode "not-claimed"))))
        ;; it is stated, and a second lease is given
        (is equal second (alone mode '() '(:one-lease)) "~S" mode)
        (is equal second (alone mode '() '(:one-held-lease)) "~S" mode)
        ;; it gives one beside a lease that has expired and is not yet recovered
        (is equal second (alone mode '(:one-held-lease) '(:one-lease)) "~S" mode)
        ;; it is not stated, or less is stated than there is
        (is equal refused (alone mode '(:one-lease) '()) "~S" mode)
        (is equal refused (alone mode '(:one-held-lease) '()) "~S" mode)
        (is equal refused (alone mode '(:one-lease) '(:one-held-lease)) "~S" mode)))
    ;; it refuses beside a live lease that an earlier process took, which does not count
    (both-modes (mode)
      (let* ((table (conformance-table mode))
             (sound (conformance-claim! table (list table) '())))
        (is equal (list (list "a claim" (conformance-finding mode "not-claimed")))
            (conformance-reported
             (conformance-adapter
              mode :stating '(:one-held-lease)
              :claim (lambda (connection policy now-ms generation)
                       (unless (some (lambda (row)
                                       (and (eq :leased (lease-state (cdr row)))
                                            (not (expired? (cdr row) now-ms))))
                                     (conformance-rows connection table '()))
                         (funcall sound connection policy now-ms generation)))))
            "~S" mode)))
    ;; a held lease in a table with room for one keeps the suspect fetch waiting
    (is equal '(("suspect work is worked on alone" "fetch work: not-isolated"))
        (conformance-reported
         (conformance-adapter
          :failures :defects '(:isolates-its-own-table) :tables *conformance-tables*
          :beside (list (conformance-adapter :attempt :tables *conformance-tables* :beside '()
                                             :defects '(:one-lease))))))
    ;; the statement of a table beside is checked too
    (is equal '("metadata refresh: second-lease")
        (cdr (assoc "suspect work is worked on alone"
                    (conformance-reported
                     (conformance-adapter
                      :failures :tables *conformance-tables*
                      :beside (list (conformance-adapter
                                     :attempt :tables *conformance-tables* :beside '()
                                     :stating '(:one-lease)))))
                    :test #'string=)))))

(define-test conformance-a-statement-of-a-kept-due-time-is-checked
  (flet ((of (case mode ways &rest overrides)
           (cdr (assoc case (apply #'conformance-in-its-way mode ways overrides)
                       :test #'string=))))
    (both-modes (mode)
      (let ((wrong (list (conformance-finding mode "wrong-due"))))
        ;; it is changed, to a time that has come; and it is one that is to come
        (is equal wrong (of "a drain release" mode '(:keeps-due :keeps-another-due)))
        (is equal wrong (of "an expiry after a restart" mode
                            '(:keeps-due :keeps-a-due-to-come)))
        ;; it is stated, and the time is that of the event, or none
        (dolist (case '("a drain release" "an expiry after a restart"))
          (is equal wrong (of case mode '() :stating '(:keeps-due)) "~S ~A" mode case)
          (is equal wrong (of case mode '(:null-is-at-once) :stating '(:keeps-due))
              "~S ~A" mode case)
          ;; it is not stated
          (is equal wrong (of case mode '(:keeps-due) :stating '()) "~S ~A" mode case))))))

(konbini.lib.test-support:define-conformance-run
    (konbini.lib.leases.conformance:lease-token-expiry-drain)
  :service "fixture" :adapter-label "metadata refresh" :adapter (conformance-adapter :attempt))

(konbini.lib.test-support:define-conformance-run
    (konbini.lib.leases.conformance:lease-attempts-backoff)
  :service "fixture" :adapter-label "metadata refresh" :adapter (conformance-adapter :attempt))

(konbini.lib.test-support:define-conformance-run
    (konbini.lib.leases.conformance:lease-token-expiry-drain)
  :service "fixture" :adapter-label "fetch work" :adapter (conformance-adapter :failures))

(konbini.lib.test-support:define-conformance-run
    (konbini.lib.leases.conformance:lease-attempts-backoff)
  :service "fixture" :adapter-label "fetch work" :adapter (conformance-adapter :failures))

;;; What an adapter leaves out by a statement

(define-test conformance-the-waivers-are-listed
  (is equal '(:checkpoint :renewing-checkpoint)
      (konbini.lib.leases.conformance:lease-waivers (conformance-adapter :attempt)))
  (is equal '()
      (konbini.lib.leases.conformance:lease-waivers (conformance-adapter :failures)))
  ;; in one order, whatever the order of the statement
  (is equal '(:renewing-checkpoint :retry-in-place)
      (konbini.lib.leases.conformance:lease-waivers
       (conformance-adapter :failures :without '(:retry-in-place :renewing-checkpoint))))
  ;; what is done in its own way is listed too
  (is equal '(:renewing-checkpoint :one-lease :keeps-due)
      (konbini.lib.leases.conformance:lease-waivers
       (conformance-adapter :failures :without '(:renewing-checkpoint)
                                      :stating '(:keeps-due :one-lease))))
  (is equal '(:checkpoint :renewing-checkpoint :one-held-lease)
      (konbini.lib.leases.conformance:lease-waivers
       (conformance-adapter :attempt :defects '(:one-held-lease))))
  ;; the suite believes this statement, so the list is where the reader sees it
  (is equal '()
      (conformance-failures (conformance-adapter :failures :defects '(:checkpoint-renews)
                                                           :without '(:checkpoint)))))

(define-test conformance-one-checkpoint-that-is-waived-leaves-the-other
  (flet ((steps (defect without)
           (mapcar #'car (conformance-reported
                          (conformance-adapter :failures :defects (list defect)
                                                         :without without)))))
    (let ((both '("a step without a valid token" "a stale step changes no count")))
      (is equal both (steps :checkpoint-takes-any-token '(:renewing-checkpoint)))
      (is equal both (steps :renewing-checkpoint-takes-any-token '(:checkpoint)))
      (is equal '() (steps :checkpoint-takes-any-token '(:checkpoint)))
      (is equal '() (steps :renewing-checkpoint-takes-any-token '(:renewing-checkpoint))))
    (let ((both '("a checkpoint" "a step and a recovery at once")))
      (is equal both (steps :checkpoint-renews '(:renewing-checkpoint)))
      (is equal both (steps :checkpoint-does-not-renew '(:checkpoint))))))

(define-test conformance-a-retry-in-place-is-waived-for-a-table-that-replaces-its-items
  (flet ((replacing (&rest overrides)
           (conformance-reported (apply #'conformance-adapter :failures :replaces? t overrides))))
    ;; it is stated, and the item goes back to waiting
    (is equal '(("failures up to the limit" "fetch work: retry-in-place")
                ("a count above a lowered limit" "fetch work: retry-in-place")
                ("a step and a recovery at once" "fetch work: retry-in-place"))
        (replacing :defects '(:keeps-the-failed-item)))
    ;; it is not stated, and the item ends
    (is equal '(("failures up to the limit" "fetch work: wrong-state")
                ("a count above a lowered limit" "fetch work: wrong-state")
                ("a step and a recovery at once" "fetch work: wrong-state"))
        (replacing :without '()))
    ;; the count is held although the state is not
    (is equal '(("failures up to the limit" "fetch work: wrong-failure-count")
                ("a count above a lowered limit" "fetch work: wrong-failure-count")
                ("a step and a recovery at once" "fetch work: wrong-failure-count"))
        (replacing :defects '(:failure-counts-nothing)))
    ;; one fetch does not show it, but the next one does
    (is equal '(("failures up to the limit" "fetch work: wrong-failure-count")
                ("a count above a lowered limit" "fetch work: wrong-failure-count"))
        (replacing :defects '(:failures-on-the-item)))
    (is equal '(("failures up to the limit" "fetch work: wrong-recoveries")
                ("a step and a recovery at once" "fetch work: wrong-recoveries"))
        (replacing :defects '(:failure-keeps-recoveries))))
  ;; the attempt is the item's, so a new item would never come to the limit
  (is equal '("metadata refresh: retry-not-waivable")
      (cdr (assoc "a work item to test"
                  (conformance-reported (conformance-adapter :attempt :replaces? t))
                  :test #'string=))))

;;; A run that checks nothing is a finding

(defun conformance-in-every-case (mode kind &rest overrides)
  "Check that every case of both groups reports the adapter with OVERRIDES by KIND alone."
  (let ((reported (conformance-reported (apply #'conformance-adapter mode overrides))))
    ;; the table of refreshes has no checkpoint, so one case has nothing to run
    (is = (ecase mode (:attempt 21) (:failures 22)) (length reported))
    (dolist (entry reported)
      (is equal (list (conformance-finding mode kind)) (cdr entry) "~A" (car entry)))))

(define-test conformance-an-adapter-without-an-item-is-reported
  (both-modes (mode)
    (conformance-in-every-case mode "no-item" :create-item (constantly nil))
    (conformance-in-every-case mode "no-item" :create-item (constantly ""))
    ;; the lease of an item that is not there
    (conformance-in-every-case mode "no-lease" :read-lease (constantly nil))
    (conformance-in-every-case mode "no-lease" :create-item (constantly "item-none"))
    ;; a registry with no work table: the first statement of the service fails
    (conformance-in-every-case mode "signalled"
                               :registry (make-registry "fixture" '()))))

(define-test conformance-items-that-are-in-no-table-are-reported
  ;; an adapter that plays the table in memory, and does it well
  (let ((lease nil))
    (is equal '("fetch work: no-table")
        (cdr (assoc "a work item to test"
                    (conformance-reported
                     (conformance-adapter
                      :failures
                      :create-item (lambda (connection now-ms)
                                     (declare (ignore connection))
                                     (setf lease (waiting-of :failures :next-due-ms now-ms))
                                     "item-0")
                      :read-lease (lambda (connection id)
                                    (declare (ignore connection id))
                                    lease)
                      :claim (lambda (connection policy now-ms generation)
                               (declare (ignore connection))
                               (setf lease (nth-value 1 (claim lease policy now-ms '()
                                                               :token (conformance-token '())
                                                               :generation generation)))
                               "item-0")))
                    :test #'string=)))))

(defun conformance-memory-adapter (mode)
  "An adapter of the table that charges MODE that plays it in memory, and does it well: it writes a
row that says nothing at each event, and does not look at the connection when it reads."
  (let ((rows '()) (made 0) (events 0))
    (labels ((write-something! (connection)
               (execute! connection "INSERT INTO pages (id) VALUES (?)"
                         (format nil "event-~D" (incf events))))
             (find-row (id) (assoc id rows :test #'string=))
             (add! (connection lease)
               (write-something! connection)
               (let ((id (format nil "item-~4,'0D" (incf made))))
                 (setf rows (append rows (list (cons id lease))))
                 id))
             (holder (decide)
               (lambda (connection policy now-ms generation id token)
                 (declare (ignore generation))
                 (multiple-value-bind (outcome after)
                     (funcall decide (cdr (find-row id)) policy token now-ms)
                   (write-something! connection)
                   (setf (cdr (find-row id)) after)
                   outcome))))
      (conformance-adapter
       mode
       :create-item (lambda (connection now-ms)
                      (add! connection (waiting-of mode :next-due-ms now-ms)))
       :again (lambda (connection now-ms id)
                (add! connection
                      (waiting-of mode :next-due-ms now-ms
                                       :process-recoveries
                                       (lease-process-recoveries (cdr (find-row id))))))
       :read-lease (lambda (connection id)
                     (declare (ignore connection))
                     (cdr (find-row id)))
       :claim (lambda (connection policy now-ms generation)
                (write-something! connection)
                (let ((row (first (conformance-candidates rows '() now-ms))))
                  (when row
                    (multiple-value-bind (outcome after)
                        (claim (cdr row) policy now-ms (mapcar #'cdr (remove row rows))
                               :token (conformance-token '()) :generation generation)
                      (when (and (eq :claimed outcome) (eq :waiting (lease-state (cdr row))))
                        (setf (cdr row) after)
                        (car row))))))
       :recover (lambda (connection policy now-ms generation)
                  (write-something! connection)
                  (dolist (row rows)
                    (setf (cdr row)
                          (nth-value 1 (recover (cdr row) policy now-ms
                                                :generation generation)))))
       :without '(:checkpoint :renewing-checkpoint)
       :complete (holder (lambda (lease policy token now-ms)
                           (declare (ignore policy))
                           (complete lease token now-ms)))
       :fail (holder (lambda (lease policy token now-ms) (fail lease policy token now-ms)))
       :release (holder (lambda (lease policy token now-ms)
                          (release lease policy token now-ms)))))))

(define-test conformance-leases-that-are-in-memory-are-reported
  (both-modes (mode)
    (is equal (list (conformance-finding mode "not-from-the-database"))
        (cdr (assoc "a work item to test"
                    (conformance-reported (conformance-memory-adapter mode))
                    :test #'string=))
        "~S" mode)))

(define-test conformance-one-answer-from-memory-is-reported
  ;; the leases are in the database, and one function remembers the last answer that it gave for
  ;; one: the reading of a lease, or a claim that finds no row at all
  (let* ((table (conformance-table :failures))
         (sound (conformance-claim! table (list table) '()))
         (claimed nil)
         (leases '()))
    (dolist (overrides
             (list (list :read-lease
                         (lambda (connection id)
                           (let ((lease (conformance-read connection table '() id)))
                             (when lease (push (cons id lease) leases))
                             (or lease (cdr (assoc id leases :test #'string=))))))
                   (list :claim
                         (lambda (connection &rest arguments)
                           (if (zerop (conformance-count connection table))
                               claimed
                               (setf claimed (apply sound connection arguments)))))))
      (is equal '("fetch work: not-from-the-database")
          (cdr (assoc "a work item to test"
                      (conformance-reported (apply #'conformance-adapter :failures overrides))
                      :test #'string=))
          "~S" (first overrides)))))

(define-test conformance-an-adapter-that-is-not-as-described-is-reported
  (flet ((reported (case &rest overrides)
           (cdr (assoc case (conformance-reported
                             (apply #'conformance-adapter :failures overrides))
                       :test #'string=))))
    (is equal '("fetch work: not-due")
        (reported "a claim" :create-item
                  (lambda (connection now-ms)
                    (funcall (conformance-create! (conformance-table :failures) '())
                             connection (1+ now-ms)))))
    (is equal '("fetch work: unknown-item")
        (reported "a claim" :claim (constantly "item-none")))
    ;; no item for the same thing, one for another thing, and one that has ended
    (is equal '("fetch work: no-item")
        (reported "the process recoveries outlive the item" :again (constantly nil)))
    (is equal '("fetch work: not-due")
        (reported "the process recoveries outlive the item"
                  :again (lambda (connection now-ms id)
                           (declare (ignore connection now-ms))
                           id)))
    (is equal '("fetch work: wrong-recoveries")
        (reported "the process recoveries outlive the item"
                  :again (lambda (connection now-ms id)
                           (declare (ignore id))
                           (funcall (conformance-create! (conformance-table :failures) '())
                                    connection now-ms))))
    ;; a service whose count never comes to the limit: every claim forgets it, which the
    ;; second group may not compare
    (dolist (case '("failures up to the limit" "a count above a lowered limit"))
      (is equal '("fetch work: limit-not-reached")
          (reported case
                    :claim (let ((sound (conformance-claim! (conformance-table :failures)
                                                            (list (conformance-table :failures))
                                                            '())))
                             (lambda (connection &rest arguments)
                               (let ((claimed (apply sound connection arguments)))
                                 (when claimed
                                   (execute! connection "UPDATE sources SET failure_count = 0"))
                                 claimed))))
          "~A" case))))

;;; What a run leaves behind

(define-test conformance-a-run-leaves-no-descriptor-open
  ;; `make test` runs every suite in one image, and a listener there dies when it is given
  ;; descriptor 1024. The lock of a database is never given back (ADR 0005), so the suite
  ;; has one database name for the image, and the first run takes its lock.
  (conformance-failures (conformance-adapter :attempt))
  (flet ((growth (function)
           (let ((before (conformance-open-descriptors)))
             (funcall function)
             (- (conformance-open-descriptors) before))))
    (true (plusp (conformance-open-descriptors)))
    (both-modes (mode)
      (is = 0 (growth (lambda () (conformance-failures (conformance-adapter mode)))) "~S" mode)
      (dolist (defect (conformance-defects))
        (is = 0 (growth (lambda () (conformance-broken mode defect))) "~S ~S" defect mode)))
    ;; a trial that is left while its service runs
    (is = 0 (growth (lambda ()
                      (catch 'conformance-gone
                        (conformance-failures
                         (conformance-adapter
                          :failures :claim (lambda (&rest arguments)
                                             (declare (ignore arguments))
                                             (throw 'conformance-gone nil))))))))))

(define-test conformance-the-library-is-left-as-it-was
  ;; a claim of the service leaves by a throw, each of the first in turn; one of them is the
  ;; first worker's of the race, for which the suite watches the library's function
  (let ((sound (conformance-claim! (conformance-table :attempt)
                                   (list (conformance-table :attempt)) '())))
    (dotimes (before 20)
      (let ((calls 0))
        (catch 'conformance-gone
          (conformance-failures
           (conformance-adapter :attempt :claim (lambda (&rest arguments)
                                                  (when (< before (incf calls))
                                                    (throw 'conformance-gone nil))
                                                  (apply sound arguments)))))
        (is = (1+ before) calls)
        ;; a function that is watched yet would let the second worker claim
        (is eq :claimed (values (claim (waiting-of :attempt) (policy-of :attempt) *now* '()
                                       :token "own" :generation "g1")))
        (is = (1+ before) calls)))))

(define-test conformance-a-condition-of-the-adapter-is-named-and-not-shown
  ;; once for each of the two scripts of the case
  (is equal (cons "a claim"
                  (make-list 2 :initial-element
                             (format nil "metadata refresh: signalled: ~A INVALID-ARGUMENT"
                                     "a function of the adapter signalled")))
      (assoc "a claim"
             (conformance-failures
              (conformance-adapter :attempt :claim (lambda (&rest arguments)
                                                     (declare (ignore arguments))
                                                     (error 'invalid-argument :name :token))))
             :test #'string=)))

(define-test conformance-a-finding-shows-no-token-and-no-identifier
  (let ((text (format nil "~S"
                      (mapcar (lambda (defect)
                                (conformance-failures
                                 (conformance-adapter :failures :defects (list defect))))
                              (conformance-defects)))))
    (true (search "fetch work" text))
    (dolist (value '("secret-" "item-0" "thing-" "00000000000000000000"))
      (false (search value text) value))))

;;; The groups and their adapter

(define-test conformance-the-groups-are-named-and-are-in-the-list-of-the-suite
  (let ((groups (konbini.lib.leases.conformance:conformance-groups)))
    (is equal '(("lease-token-expiry-drain"
                 "a work item to test" "a claim" "two claims of one item"
                 "suspect work is worked on alone" "the order of two due suspect items"
                 "a step without a valid token" "a completion" "a checkpoint" "a drain release"
                 "an expiry in the same process" "an expiry after a restart"
                 "two recoveries of one lease" "a step and a recovery at once"
                 "the process recoveries outlive the item")
                ("lease-attempts-backoff"
                 "a work item to test" "failures up to the limit"
                 "a count above a lowered limit" "the charge of an expiry"
                 "a stale step changes no count" "two claims of one item"
                 "two recoveries of one lease" "a step and a recovery at once"))
        (mapcar (lambda (group)
                  (cons (konbini.lib.test-support:conformance-group-name group)
                        (konbini.lib.test-support:conformance-group-case-names group)))
                groups))
    (dolist (group groups)
      (let ((text (substitute #\Space #\Newline
                              (konbini.lib.test-support:conformance-group-documentation group))))
        (dolist (phrase '("cannot prove" "goes through the functions of the adapter"
                          "which count a charged event goes to" "never sleeps"
                          "(lease-waivers adapter)"
                          "not among BESIDE" "holds a table to each statement but two"
                          "second check of its own"))
          (true (search phrase text) "The documentation lacks ~S." phrase))))))

(define-test conformance-an-adapter-is-checked-when-it-is-made
  (flet ((make (&rest overrides) (apply #'conformance-adapter :failures overrides)))
    (true (konbini.lib.leases.conformance:lease-adapter? (make)))
    (dolist (name '(:work :registry :policy :beside :without :stating :create-item :again
                    :read-lease :claim :recover :complete :checkpoint :renewing-checkpoint :fail
                    :release))
      (parachute:fail (make name 3) 'type-error "~S" name))
    (parachute:fail (make :beside '(3)) 'type-error)
    (parachute:fail (make :without '(:release)) 'type-error)
    (parachute:fail (make :without '(:checkpoint :checkpoint)) 'type-error)
    (parachute:fail (make :stating '(:checkpoint)) 'type-error)
    (parachute:fail (make :stating '(:keeps-due :keeps-due)) 'type-error)
    (parachute:fail (make :stating '(:one-lease :one-held-lease)) 'type-error)
    ;; a step that is there and is stated not to be, and one that is neither
    (parachute:fail (make :without '(:checkpoint) :checkpoint #'identity) 'type-error)
    (parachute:fail (make :checkpoint nil) 'type-error)
    ;; the two statements that have no default
    (dolist (stated '((:beside ()) (:without ())))
      (parachute:fail
          (apply #'konbini.lib.leases.conformance:make-lease-adapter
                 (append stated
                         (list :work "w" :registry (conformance-registry)
                               :policy (policy-of :failures))
                         (mapcan (lambda (name) (list name #'identity))
                                 '(:create-item :again :read-lease :claim :recover :complete
                                   :checkpoint :renewing-checkpoint :fail :release))))
          'type-error))))
