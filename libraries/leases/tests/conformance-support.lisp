(in-package #:konbini.lib.leases.tests)

;;;; The two work tables that the conformance suite is tested against, written as a service
;;;; writes its own, and named defects, each of which makes a table differ from the conforming
;;;; one in one thing. Helpers of this file are prefixed CONFORMANCE-. The names of the suite
;;;; are written with their package.
;;;;
;;;; - refreshes, each of a page: a charged event charges the attempt, there is no
;;;;   checkpoint, and the page holds the process recoveries (as Akaibu's metadata refresh);
;;;; - fetches, each of a source: a charged event charges the source, which holds the failure
;;;;   count and the process recoveries and outlives the fetch. There are both checkpoints.
;;;;
;;;; One worker may claim from both, for the isolation rule over two tables.

(defstruct (conformance-table (:constructor make-conformance-table (work items things mode)))
  "WORK is the name of the work, ITEMS and THINGS are names of tables."
  work items things mode)

(defparameter *conformance-tables*
  (list (make-conformance-table "metadata refresh" "refreshes" "pages" :attempt)
        (make-conformance-table "fetch work" "fetches" "sources" :failures)))

(defun conformance-table (mode)
  "The table whose policy charges MODE."
  (find mode *conformance-tables* :key #'conformance-table-mode))

(defun conformance-registry ()
  "The migrations of the fixture. The two columns ITEM_... of a work table are written by a
defect alone, which keeps on the row that is replaced what belongs to the thing. DUE_BEFORE_MS is
the next-due time that an item had before its claim, for a table that keeps it."
  (flet ((items (table things)
           (format nil "CREATE TABLE ~A (id TEXT PRIMARY KEY,
                          thing_id TEXT NOT NULL REFERENCES ~A (id),
                          state TEXT NOT NULL CHECK (state IN ('waiting', 'leased', 'ended')),
                          attempt INTEGER NOT NULL, token TEXT, expires_at_ms INTEGER,
                          generation TEXT, next_due_ms INTEGER,
                          due_before_ms INTEGER,
                          item_recoveries INTEGER NOT NULL DEFAULT 0,
                          item_failures INTEGER NOT NULL DEFAULT 0)"
                   table things))
         (migration (id &rest statements)
           (make-migration id statements (compute-migration-digest id statements))))
    (make-registry
     "fixture"
     (list (migration "0001-refreshes"
                      "CREATE TABLE pages (id TEXT PRIMARY KEY,
                         process_recoveries INTEGER NOT NULL DEFAULT 0)"
                      (items "refreshes" "pages"))
           (migration "0002-fetches"
                      "CREATE TABLE sources (id TEXT PRIMARY KEY,
                         process_recoveries INTEGER NOT NULL DEFAULT 0,
                         failure_count INTEGER NOT NULL DEFAULT 0)"
                      (items "fetches" "sources"))))))

;;; Rows

(defun conformance-columns (table defects)
  "The columns of the process recoveries and of the failure count: of the thing, T, or of the
item, I."
  (list (if (member :recoveries-on-the-item defects) "i.item_recoveries" "t.process_recoveries")
        (cond ((eq :attempt (conformance-table-mode table)) "NULL")
              ((member :failures-on-the-item defects) "i.item_failures")
              (t "t.failure_count"))))

(defvar *conformance-memory* (list nil)
  "The worker's connection, and the failure counts that a service with the defect
:REMEMBERS-THE-COUNT keeps in memory, conses (ID . COUNT). Another worker has none of them.")

(defun conformance-remembered (connection id)
  "The failure count of ID in the memory of the process."
  (when (and (eq :worker (connection-role connection))
             (not (eq connection (car *conformance-memory*))))
    (setf *conformance-memory* (list connection)))
  (or (cdr (assoc id (cdr *conformance-memory*) :test #'string=)) 0))

(defun conformance-rows (connection table defects)
  "The rows of TABLE, each a cons (ID . LEASE), in the order of the identifiers."
  (mapcar (lambda (row)
            (destructuring-bind (id state attempt token expires-at-ms generation next-due-ms
                                 recoveries failures)
                row
              (cons id (make-lease :state (cdr (assoc state '(("waiting" . :waiting)
                                                              ("leased" . :leased)
                                                              ("ended" . :ended))
                                                      :test #'string=))
                                   :attempt attempt :token token :expires-at-ms expires-at-ms
                                   :generation generation :next-due-ms next-due-ms
                                   :process-recoveries recoveries
                                   :failure-count (if (member :remembers-the-count defects)
                                                      (conformance-remembered connection id)
                                                      failures)))))
          (query-rows connection
                      (format nil "SELECT i.id, i.state, i.attempt, i.token, i.expires_at_ms,
                                          i.generation, i.next_due_ms, ~{~A, ~A~}
                                   FROM ~A i JOIN ~A t ON t.id = i.thing_id ORDER BY i.id"
                              (conformance-columns table defects)
                              (conformance-table-items table) (conformance-table-things table)))))

(defun conformance-read (connection table defects id)
  (cdr (assoc id (conformance-rows connection table defects) :test #'string=)))

(defun conformance-write! (connection table defects id token lease &optional (while "token IS ?2"))
  "Write LEASE to the item ID while WHILE holds, at first that it still has TOKEN, or none. True
when it did."
  (let ((items (conformance-table-items table))
        (things (conformance-table-things table)))
    (execute! connection
              (format nil "UPDATE ~A SET state = ?3, attempt = ?4, token = ?5,
                             expires_at_ms = ?6, generation = ?7, next_due_ms = ?8
                           WHERE id = ?1 AND (~A)" items while)
              id token
              (string-downcase (symbol-name (lease-state lease))) (lease-attempt lease)
              (lease-token lease) (lease-expires-at-ms lease) (lease-generation lease)
              (lease-next-due-ms lease))
    (when (= 1 (query-value connection "SELECT changes()"))
      (flet ((put! (item-column thing-column item? value)
               (if item?
                   (execute! connection (format nil "UPDATE ~A SET ~A = ? WHERE id = ?"
                                                items item-column)
                             value id)
                   (execute! connection
                             (format nil "UPDATE ~A SET ~A = ?
                                          WHERE id = (SELECT thing_id FROM ~A WHERE id = ?)"
                                     things thing-column items)
                             value id))))
        (put! "item_recoveries" "process_recoveries" (member :recoveries-on-the-item defects)
              (lease-process-recoveries lease))
        (when (member :remembers-the-count defects)
          (push (cons id (lease-failure-count lease)) (cdr *conformance-memory*)))
        (when (lease-failure-count lease)
          (put! "item_failures" "failure_count" (member :failures-on-the-item defects)
                (lease-failure-count lease))))
      t)))

(defun conformance-insert! (connection table thing number now-ms)
  "A new item of THING that is due at NOW-MS, with the identifier that NUMBER gives."
  (let ((id (format nil "item-~4,'0D" number)))
    (execute! connection (format nil "INSERT INTO ~A (id, thing_id, state, attempt, next_due_ms)
                                      VALUES (?, ?, 'waiting', 0, ?)"
                                 (conformance-table-items table))
              id thing now-ms)
    id))

(defun conformance-count (connection table)
  (query-value connection (format nil "SELECT count(*) FROM ~A" (conformance-table-items table))))

(defun conformance-create! (table defects)
  (lambda (connection now-ms)
    (with-write-transaction (connection)
      (let* ((made (conformance-count connection table))
             (thing (format nil "thing-~D" made)))
        (execute! connection (format nil "INSERT INTO ~A (id) VALUES (?)"
                                     (conformance-table-things table))
                  thing)
        (conformance-insert! connection table thing
                             (if (member :numbers-downwards defects) (- 9000 made) made)
                             now-ms)))))

(defun conformance-again! (table)
  "A new item of the thing of an item that has ended."
  (lambda (connection now-ms id)
    (with-write-transaction (connection)
      (conformance-insert! connection table
                           (query-value connection
                                        (format nil "SELECT thing_id FROM ~A WHERE id = ?"
                                                (conformance-table-items table))
                                        id)
                           (conformance-count connection table) now-ms))))

;;; Defects that change what is written after a decision

(defparameter *conformance-changes*
  (flet ((recoveries-kept (before after policy)
           (declare (ignore after policy))
           (list :process-recoveries (lease-process-recoveries before)))
         (one-attempt-back (before after policy)
           (declare (ignore before policy))
           (list :attempt (1- (lease-attempt after))))
         (one-attempt-more (before after policy)
           (declare (ignore before policy))
           (list :attempt (1+ (lease-attempt after))))
         (recoveries-cleared (before after policy)
           (declare (ignore before after policy))
           (list :process-recoveries 0))
         (count-kept (before after policy)
           (declare (ignore after policy))
           (list :failure-count (lease-failure-count before)))
         (one-failure-more (before after policy)
           (declare (ignore before policy))
           (list :failure-count (1+ (lease-failure-count after))))
         (due-later (before after policy)
           (declare (ignore before policy))
           (list :next-due-ms (after 1 (lease-next-due-ms after)))))
    `((:claim-spends-two :claimed ,#'one-attempt-more)
      (:claim-clears-recoveries :claimed ,#'recoveries-cleared)
      (:claim-is-longer :claimed
       ,(lambda (before after policy)
          (declare (ignore before policy))
          (list :expires-at-ms (1+ (lease-expires-at-ms after)))))
      ;; the next-due time that a table keeps is that of the claim, a millisecond off
      (:keeps-another-due :released
       ,(lambda (before after policy)
          (declare (ignore before policy))
          (list :next-due-ms (1- (lease-next-due-ms after)))))
      (:keeps-a-due-to-come :free
       ,(lambda (before after policy)
          (declare (ignore policy))
          (list :next-due-ms (+ (lease-next-due-ms after) (lease-expires-at-ms before)))))
      (:charge-is-due-at-once :charged-retry
       ,(lambda (before after policy)
          (declare (ignore before after policy))
          (list :next-due-ms nil)))
      (:claim-names-another-generation :claimed
       ,(lambda (before after policy)
          (declare (ignore before after policy))
          (list :generation "another")))
      (:completion-keeps-recoveries :completed ,#'recoveries-kept)
      (:checkpoint-keeps-recoveries :checkpointed ,#'recoveries-kept)
      (:checkpoint-changes-the-token :checkpointed
       ,(lambda (before after policy)
          (declare (ignore before after policy))
          (list :token "secret-other")))
      (:release-clears-recoveries :released ,#'recoveries-cleared)
      (:release-spends :released ,#'one-attempt-more)
      (:release-gives-back :released ,#'one-attempt-back)
      (:release-waits :released ,#'due-later)
      (:release-counts :released ,#'one-failure-more)
      (:failure-keeps-recoveries :retry ,#'recoveries-kept)
      (:failure-counts-nothing :retry ,#'count-kept)
      (:failure-counts-two :retry ,#'one-failure-more)
      (:last-failure-counts-nothing :terminal ,#'count-kept)
      (:backoff-is-none :retry
       ,(lambda (before after policy)
          (declare (ignore after))
          ;; the suite lets an item fail when half of the lease has passed
          (list :next-due-ms (- (lease-expires-at-ms before)
                                (* 500 (lease-policy-lease-seconds policy))))))
      (:free-spends :free ,#'one-attempt-more)
      (:free-gives-back :free ,#'one-attempt-back)
      (:free-counts :free ,#'one-failure-more)
      (:free-forgets-the-count :free
       ,(lambda (before after policy)
          (declare (ignore before after policy))
          (list :failure-count 0)))
      (:free-is-not-counted :free ,#'recoveries-kept)
      (:charge-clears-recoveries :charged-retry ,#'recoveries-cleared)
      (:last-charge-clears-recoveries :charged-terminal ,#'recoveries-cleared)
      (:charge-gives-back :charged-retry ,#'one-attempt-back)
      (:charge-counts-nothing :charged-retry ,#'count-kept)
      (:last-charge-counts-nothing :charged-terminal ,#'count-kept)
      (:backoff-from-the-expiry :charged-retry
       ,(lambda (before after policy)
          (declare (ignore after))
          ;; what a recovery at the instant of the expiry gives
          (list :next-due-ms
                (lease-next-due-ms
                 (nth-value 1 (recover before policy (lease-expires-at-ms before)
                                       :generation (lease-generation before)))))))))
  "For each of these defects the outcome after which it acts, and a function of the lease before,
the lease after and the policy, answering the slots that are written otherwise.")

(defun conformance-changed (defects outcome before after policy)
  "What the service with DEFECTS writes where the library says AFTER."
  (reduce (lambda (lease defect)
            (destructuring-bind (&optional acts-after change)
                (cdr (assoc defect *conformance-changes*))
              (if (eq outcome acts-after)
                  (apply #'make-lease
                         (apply #'with-fields lease (funcall change before lease policy)))
                  lease)))
          defects :initial-value after))

;;; Defects that change what is decided

(defparameter *conformance-decisions*
  '(:recoveries-on-the-item :failures-on-the-item :limit-is-equal :limit-is-above
    :backoff-without-cap :takes-any-token :takes-an-expired-token :expires-early :stale-counts
    :stale-completion-counts :completion-clears-every-thing
    :complete-takes-any-token :checkpoint-takes-any-token :renewing-checkpoint-takes-any-token
    :fail-takes-any-token :release-takes-any-token
    :takes-an-earlier-token :takes-a-foreign-token :takes-a-recovered-token
    :checkpoint-renews :checkpoint-does-not-renew :claims-early :claims-an-ended-item :one-token
    :claims-nothing :decides-outside :loser-overwrites :loser-counts-a-failure
    :an-empty-claim-moves-the-due :completion-clears-every-due
    :remembers-the-others :completion-ruins-the-other-table
    :recovers-outside :recovers-what-is-leased :recovers-by-the-token :late-recovery-counts
    :steps-outside :steps-on-what-is-leased :late-step-is-not-told
    :ignores-the-others :ignores-what-is-held
    :blind-to-generations :isolates-its-own-table :orders-by-id :ties-backwards
    :latest-due-first :recovers-early :recovers-late :recovers-one :never-free :always-free
    :free-once-more :free-once-less :free-looks-at-the-limit :keeps-the-failed-item
    :remembers-the-count :answers-nothing)
  "The other defects.")

(defparameter *conformance-variants*
  '(:numbers-downwards :decides-outside-and-looks :recovers-outside-and-looks
    :steps-outside-and-looks :null-is-at-once)
  "What makes a table no less conforming: a later item has a lower identifier; a claim, a recovery
or a step of the holder decides before its transaction, and writes only where the row is as it
was, for a recovery its token and its expiry; and no next-due time is written where an
item is due at once.")

(defparameter *conformance-ways* '(:one-lease :one-held-lease :keeps-due)
  "What a table may do in its own way, and must then state: a claim takes nothing beside a row that
is leased, or beside a lease that the worker holds; and an item that is given back at no cost has
the next-due time from before its claim.")

(defun conformance-policy (defects policy lease)
  "POLICY as the service with DEFECTS applies it to a charged event of LEASE."
  (let* ((count (if (lease-failure-count lease)
                    (1+ (lease-failure-count lease))
                    (lease-attempt lease)))
         (limit (lease-policy-limit policy)))
    (flet ((but (&rest overrides)
             (apply #'make-lease-policy
                    (append overrides
                            (list :limit limit
                                  :charging-mode (lease-policy-charging-mode policy)
                                  :lease-seconds (lease-policy-lease-seconds policy)
                                  :backoff-base-seconds (lease-policy-backoff-base-seconds policy)
                                  :backoff-cap-seconds (lease-policy-backoff-cap-seconds policy)
                                  :free-recovery-limit
                                  (lease-policy-free-recovery-limit policy))))))
      (cond ((or (and (member :limit-is-equal defects) (> count limit))
                 (and (member :limit-is-above defects) (= count limit)))
             (but :limit (1+ count)))
            ((member :backoff-without-cap defects) (but :backoff-cap-seconds 86400))
            ((member :free-once-more defects)
             (but :free-recovery-limit (1+ (lease-policy-free-recovery-limit policy))))
            ((member :free-once-less defects)
             ;; a limit of 1 is the lowest, so the expiry is named as this process's below
             (but :free-recovery-limit (max 1 (1- (lease-policy-free-recovery-limit policy)))))
            (t policy)))))

;;; The functions of the adapter

(defvar *conformance-tokens* 0 "How many tokens the fixture has made.")

(defun conformance-token (defects)
  (if (member :one-token defects)
      "secret-0"
      (format nil "secret-~D" (incf *conformance-tokens*))))

(defun conformance-candidates (rows defects now-ms)
  "The rows that a claim tries, the first first: the suspect ones that are due, those due longest
and then by identifier, and then the ordinary ones by identifier."
  (flet ((due (row) (or (lease-next-due-ms (cdr row)) 0)))
    (let* ((due (remove-if-not (lambda (row) (due? (cdr row) now-ms)) rows))
           (due (if (member :ties-backwards defects) (reverse due) due))
           (suspects (remove-if-not #'suspect? due :key #'cdr)))
      (append (cond ((member :orders-by-id defects) suspects)
                    ((member :latest-due-first defects) (stable-sort suspects #'> :key #'due))
                    (t (stable-sort suspects #'< :key #'due)))
              (remove-if #'suspect? due :key #'cdr)))))

(defun conformance-others (connection table tables defects id generation)
  "The leases that the claim of the item ID is judged beside, as the service with DEFECTS reads
them."
  (let* ((read (mapcan (lambda (other)
                         (mapcar #'cdr
                                 (remove (and (eq other table) id)
                                         (conformance-rows connection other defects)
                                         :key #'car :test #'equal)))
                       (if (member :isolates-its-own-table defects) (list table) tables))))
    (cond ((member :ignores-the-others defects) '())
          ((member :ignores-what-is-held defects)
           (remove :leased read :key #'lease-state))
          ((member :blind-to-generations defects)
           (mapcar (lambda (lease)
                     (apply #'make-lease (with-fields lease :generation generation)))
                   read))
          (t read))))

(defun conformance-room? (connection table defects now-ms generation)
  "True when a table that has one lease at a time, if TABLE is one, has room for it."
  (let ((leases (mapcar #'cdr (conformance-rows connection table '()))))
    (not (or (and (member :one-lease defects) (find :leased leases :key #'lease-state))
             (and (member :one-held-lease defects)
                  (some (lambda (lease) (held? lease now-ms generation)) leases))))))

(defvar *conformance-seen* '()
  "What a service with the defect :REMEMBERS-THE-OTHERS keeps in memory: for a connection the
leases that its last claim found, conses (CONNECTION . LEASES), the newest first.")

(defun conformance-with-remembered (connection leases defects)
  "LEASES, and those that the last claim on another connection found."
  (if (member :remembers-the-others defects)
      (append leases
              (cdr (find connection *conformance-seen* :key #'car :test-not #'eq)))
      leases))

(defun conformance-count-a-failure! (connection table id)
  "One failure more for the thing of ID, where TABLE counts them."
  (when (eq :failures (conformance-table-mode table))
    (execute! connection (format nil "UPDATE ~A SET failure_count = failure_count + 1
                                      WHERE id = (SELECT thing_id FROM ~A WHERE id = ?)"
                                 (conformance-table-things table)
                                 (conformance-table-items table))
              id)))

(defun conformance-claim! (table tables defects)
  "The claim of a worker that claims from TABLES. It decides inside its write transaction."
  (lambda (connection policy now-ms generation)
    (labels
        ((claimable-early (row)
           ;; the row as the service with a defect takes it to be
           (let ((lease (cdr row)))
             (cond ((and (member :claims-early defects) (eq :waiting (lease-state lease)))
                    (cons (car row) (apply #'make-lease (with-fields lease :next-due-ms nil))))
                   ((and (member :claims-an-ended-item defects) (eq :ended (lease-state lease)))
                    (cons (car row) (apply #'make-lease
                                           (with-fields lease :state :waiting :next-due-ms nil))))
                   (t row))))
         (decide ()
           ;; the item, the lease before the claim and the lease after it; or NIL
           (let ((row (first (conformance-candidates
                              (mapcar #'claimable-early (conformance-rows connection table defects))
                              defects now-ms))))
             (when (and row (not (member :claims-nothing defects))
                        (conformance-room? connection table defects now-ms generation))
               (multiple-value-bind (outcome after)
                   (claim (cdr row) policy now-ms
                          (conformance-with-remembered
                           connection
                           (conformance-others connection table tables defects (car row)
                                               generation)
                           defects)
                          :token (conformance-token defects) :generation generation)
                 (when (eq :claimed outcome)
                   (list (car row) (cdr row)
                         (conformance-changed defects outcome (cdr row) after policy)))))))
         (apply! (decided)
           (when decided
             (destructuring-bind (id before after) decided
               (let ((free? (null (lease-token (conformance-read connection table defects id)))))
                 (when (and (not free?) (member :loser-counts-a-failure defects))
                   (conformance-count-a-failure! connection table id))
                 (when (conformance-write!
                        connection table defects id nil after
                        ;; the first of these does not look whether the row is as it was; the
                        ;; second looks, and only for what it answers
                        (if (intersection '(:decides-outside :loser-overwrites) defects)
                            "true"
                            "token IS ?2"))
                   (execute! connection (format nil "UPDATE ~A SET due_before_ms = ? WHERE id = ?"
                                                (conformance-table-items table))
                             (lease-next-due-ms before) id)
                   (when (or free? (not (member :loser-overwrites defects)))
                     id)))))))
      (when (member :remembers-the-others defects)
        (push (cons connection (mapcar #'cdr (conformance-rows connection table '())))
              *conformance-seen*))
      (let ((claimed
              (if (intersection '(:decides-outside :loser-overwrites :loser-counts-a-failure
                                  :decides-outside-and-looks)
                                defects)
                  (let ((decided (decide)))
                    (with-write-transaction (connection) (apply! decided)))
                  (with-write-transaction (connection) (apply! (decide))))))
        (when (and (null claimed) (member :an-empty-claim-moves-the-due defects))
          (execute! connection (format nil "UPDATE ~A SET next_due_ms = next_due_ms + 1
                                            WHERE state = 'waiting'"
                                       (conformance-table-items table))))
        claimed))))

(defun conformance-given-back (connection table defects id outcome after)
  "The lease AFTER as the service writes it where an item is given back at no cost: a table with a
way of its own keeps the next-due time from before the claim, or writes none."
  (cond ((not (member outcome '(:released :free))) after)
        ((member :keeps-due defects)
         (apply #'make-lease
                (with-fields after
                  :next-due-ms (query-value connection
                                            (format nil "SELECT due_before_ms FROM ~A WHERE id = ?"
                                                    (conformance-table-items table))
                                            id))))
        ((member :null-is-at-once defects)
         (apply #'make-lease (with-fields after :next-due-ms nil)))
        (t after)))

(defun conformance-condition (defects blind leased)
  "While what the service with DEFECTS writes the row of an item: BLIND and LEASED are the defects
that write it always, and while it is leased, whoever has it."
  (cond ((member blind defects) "true")
        ((member leased defects) "state = 'leased'")
        (t "token IS ?2")))

(defun conformance-late-recovery! (connection table id outcome)
  "The recovery of ID came to OUTCOME, and to nothing, and the thing of ID is written all the same."
  (ecase outcome
    (:free
     (execute! connection (format nil "UPDATE ~A SET process_recoveries = process_recoveries + 1
                                       WHERE id = (SELECT thing_id FROM ~A WHERE id = ?)"
                                  (conformance-table-things table)
                                  (conformance-table-items table))
               id))
    ((:charged-retry :charged-terminal) (conformance-count-a-failure! connection table id))))

(defun conformance-recover! (table defects)
  "Recover every expired lease of TABLE."
  (lambda (connection policy now-ms generation)
    (let ((now-ms (+ now-ms (cond ((member :recovers-early defects) 1)
                                  ((member :recovers-late defects) -1)
                                  (t 0)))))
      (labels
          ((expired ()
             (let ((expired (remove-if-not (lambda (row) (expired? (cdr row) now-ms))
                                           (conformance-rows connection table defects))))
               (if (member :recovers-one defects)
                   (and expired (list (first expired)))
                   expired)))
           (generation-for (lease)
             (cond ((or (member :never-free defects)
                        (and (member :free-looks-at-the-limit defects)
                             (<= (lease-policy-limit policy)
                                 (if (lease-failure-count lease)
                                     (1+ (lease-failure-count lease))
                                     (lease-attempt lease))))
                        (and (member :free-once-less defects)
                             (= (1+ (lease-process-recoveries lease))
                                (lease-policy-free-recovery-limit policy))))
                    (lease-generation lease))
                   ((member :always-free defects) "another")
                   (t generation)))
           (decide (row)
             ;; the item, the lease before, the outcome and the lease after it
             (destructuring-bind (id . lease) row
               (multiple-value-bind (outcome after)
                   (recover lease (conformance-policy defects policy lease) now-ms
                            :generation (generation-for lease))
                 (list id lease outcome
                       (conformance-changed
                        defects outcome lease
                        (conformance-given-back connection table defects id outcome after)
                        policy)))))
           (apply! (decided)
             (destructuring-bind (id before outcome after) decided
               (unless (or (conformance-write!
                            connection table defects id (lease-token before) after
                            ;; a renewal keeps the token and moves the expiry
                            (format nil "~A~@[ AND expires_at_ms = ~D~]"
                                    (conformance-condition defects :recovers-outside
                                                           :recovers-what-is-leased)
                                    (unless (intersection
                                             '(:recovers-outside :recovers-what-is-leased
                                               :recovers-by-the-token)
                                             defects)
                                      (lease-expires-at-ms before))))
                           (not (member :late-recovery-counts defects)))
                 (conformance-late-recovery! connection table id outcome)))))
        (if (intersection '(:recovers-outside :recovers-what-is-leased :recovers-by-the-token
                            :late-recovery-counts :recovers-outside-and-looks)
                          defects)
            (let ((decided (mapcar #'decide (expired))))
              (with-write-transaction (connection) (mapc #'apply! decided)))
            (with-write-transaction (connection)
              (dolist (row (expired)) (apply! (decide row)))))))))

(defun conformance-step! (table defects name replaces? &optional (tables (list table)))
  "The step NAME of the lease holder. With REPLACES? a failure that is retried ends its item."
  (lambda (connection policy now-ms generation id token)
    (declare (ignore generation))
    (labels
        ((decide ()
           ;; the token that is stored, the outcome, and the lease to write or NIL
           (let* ((stored (conformance-read connection table defects id))
                  (lease (if (and (eq :waiting (lease-state stored))
                                  (member :takes-a-recovered-token defects))
                             (apply #'make-lease
                                    (with-fields stored :state :leased :token token
                                                        :expires-at-ms (after 1 now-ms)))
                             stored))
                  (leased? (eq :leased (lease-state lease)))
                  (policy (conformance-policy defects policy lease))
                  (token (if (and leased? (conformance-believed? defects name token))
                             (lease-token lease)
                             token))
                  (now-ms (cond ((and leased? (member :takes-an-expired-token defects))
                                 (min now-ms (1- (lease-expires-at-ms lease))))
                                ((member :expires-early defects) (1+ now-ms))
                                (t now-ms))))
             (multiple-value-bind (outcome after)
                 (ecase name
                   (:complete (complete lease token now-ms))
                   (:checkpoint (checkpoint lease policy token now-ms
                                            :renew? (member :checkpoint-renews defects)))
                   (:renewing-checkpoint
                    (checkpoint lease policy token now-ms
                                :renew? (not (member :checkpoint-does-not-renew defects))))
                   (:fail (fail lease policy token now-ms))
                   (:release (release lease policy token now-ms)))
               (list (lease-token stored) outcome
                     (cond ((not (eq :stale-lease outcome))
                            (let ((after (conformance-changed
                                          defects outcome lease
                                          (conformance-given-back connection table defects id
                                                                  outcome after)
                                          policy)))
                              (if (and replaces? (eq :retry outcome)
                                       (not (member :keeps-the-failed-item defects)))
                                  (apply #'make-lease (with-fields after :state :ended))
                                  after)))
                           ((or (and (member :stale-counts defects) (eq :fail name))
                                (and (member :stale-completion-counts defects)
                                     (eq :complete name)))
                            (apply #'make-lease
                                   (with-fields lease
                                     :failure-count (1+ (lease-failure-count lease))))))))))
         (apply! (decided)
           (destructuring-bind (stored-token outcome after) decided
             (let ((written? (and after
                                  (conformance-write!
                                   connection table defects id stored-token after
                                   (conformance-condition defects :steps-outside
                                                          :steps-on-what-is-leased)))))
               (when (eq :completed outcome)
                 (when (member :completion-clears-every-thing defects)
                   ;; an UPDATE that names no row
                   (execute! connection (format nil "UPDATE ~A SET process_recoveries = 0"
                                                (conformance-table-things table))))
                 (when (member :completion-clears-every-due defects)
                   (execute! connection (format nil "UPDATE ~A SET next_due_ms = NULL"
                                                (conformance-table-items table))))
                 (when (member :completion-ruins-the-other-table defects)
                   (dolist (other (remove table tables))
                     (execute! connection (format nil "UPDATE ~A SET process_recoveries = 7"
                                                  (conformance-table-things other))))))
               (cond ((member :answers-nothing defects) nil)
                     ((or written? (member :late-step-is-not-told defects)) outcome)
                     (t :stale-lease))))))
      (if (intersection '(:steps-outside :steps-on-what-is-leased :late-step-is-not-told
                          :steps-outside-and-looks)
                        defects)
          (let ((decided (decide)))
            (with-write-transaction (connection) (apply! decided)))
          (with-write-transaction (connection) (apply! (decide)))))))

(defun conformance-believed? (defects name token)
  "True when the service with DEFECTS believes TOKEN, whatever it is, in the step NAME."
  (or (member :takes-any-token defects)
      (member (ecase name
                (:complete :complete-takes-any-token)
                (:checkpoint :checkpoint-takes-any-token)
                (:renewing-checkpoint :renewing-checkpoint-takes-any-token)
                (:fail :fail-takes-any-token)
                (:release :release-takes-any-token))
              defects)
      (member (if (eql 0 (search "secret-" token)) :takes-an-earlier-token :takes-a-foreign-token)
              defects)))

;;; The adapter

(defun conformance-defects ()
  "Every defect a table of these tests can have, for the tests that try them all."
  (append (mapcar #'first *conformance-changes*) *conformance-decisions*))

(defun conformance-without (mode replaces?)
  "What the table that charges MODE states that it is without."
  (append (when (eq :attempt mode) '(:checkpoint :renewing-checkpoint))
          (when replaces? '(:retry-in-place))))

(defun conformance-stating (defects)
  "What the table with DEFECTS states that it does in its own way."
  (intersection *conformance-ways* defects))

(defun conformance-adapter (mode &rest overrides
                            &key defects replaces? (tables (list (conformance-table mode)))
                              (policy (policy-of mode)) (beside '() beside?)
                              (without (conformance-without mode replaces?))
                              (stating (conformance-stating defects))
                            &allow-other-keys)
  "The adapter of the table whose policy charges MODE, with DEFECTS. TABLES are those that its
worker claims from. Any argument of the suite's MAKE-LEASE-ADAPTER may stand among OVERRIDES."
  ;; one that is not in the list would be missed there
  (dolist (defect defects)
    (assert (member defect (append *conformance-variants* *conformance-ways*
                                   (conformance-defects))
                    :test #'eq)
            ()
            "~S is no defect" defect))
  (let ((table (conformance-table mode)))
    (flet ((holder (name)
             (unless (member name without)
               (conformance-step! table defects name replaces? tables))))
      (apply #'konbini.lib.leases.conformance:make-lease-adapter
             (append
              overrides
              ;; the arguments that are of this function alone stand among OVERRIDES too
              (list :allow-other-keys t
                    :work (conformance-table-work table) :registry (conformance-registry)
                    :policy policy :without without :stating stating
                    :beside (if beside?
                                beside
                                (mapcar (lambda (other)
                                          (conformance-adapter (conformance-table-mode other)
                                                               :defects defects :tables tables
                                                               :beside '()))
                                        (remove table tables)))
                    :create-item (conformance-create! table defects)
                    :again (conformance-again! table)
                    :read-lease (lambda (connection id)
                                  (conformance-read connection table defects id))
                    :claim (conformance-claim! table tables defects)
                    :recover (conformance-recover! table defects)
                    :complete (holder :complete) :checkpoint (holder :checkpoint)
                    :renewing-checkpoint (holder :renewing-checkpoint)
                    :fail (holder :fail) :release (holder :release)))))))

;;; What the groups report

(defun conformance-kind (finding)
  "The work and the kind of FINDING, which reads \"WORK: KIND: text\"."
  (let* ((colon (search ": " finding))
         (end (and colon (search ": " finding :start2 (+ 2 colon)))))
    (if end (subseq finding 0 end) finding)))

(defun conformance-failures (adapter)
  "The failures of both groups, those of the first group first."
  (mapcan (lambda (group)
            (konbini.lib.test-support:conformance-group-failures group adapter))
          (konbini.lib.leases.conformance:conformance-groups)))

(defun conformance-reported (adapter)
  "What the groups report of ADAPTER: for each case that fails its name and the work and the kind
of each finding, a kind once."
  (mapcar (lambda (failure)
            (cons (car failure)
                  (remove-duplicates (mapcar #'conformance-kind (cdr failure))
                                     :test #'string= :from-end t)))
          (conformance-failures adapter)))

(defun conformance-open-descriptors ()
  "How many file descriptors this process has open."
  (length (directory "/proc/self/fd/*" :resolve-symlinks nil)))
