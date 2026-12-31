(in-package #:konbini.service.koseki)

;;;; The table of the two authentication budgets, and its lock. Shell. Every decision is one of
;;;; budget.lisp's; this file keeps the entries, one table for both budgets, and bounds it. It is
;;;; in the memory of one service instance and is lost at a restart (ADR 0014).

(defstruct (attempt-budget (:constructor %make-attempt-budget
                               (%clock %pair-limit %client-limit %window-ms %max-entries))
                           (:copier nil) (:predicate nil))
  "The entries, the limits and the lock. TABLE finds the node of a key. ORDER holds the same
nodes as a binary heap, the window that started earliest at index 0. ENTERED counts the nodes
that ever entered. These three change, which is the point of the type, and only under the lock.
It prints its type only."
  (%clock nil :type function :read-only t)
  (%pair-limit 0 :type (integer 1) :read-only t)
  (%client-limit 0 :type (integer 1) :read-only t)
  (%window-ms 0 :type (integer 1) :read-only t)
  (%max-entries 0 :type (integer 2) :read-only t)
  (%table (make-hash-table) :type hash-table :read-only t)
  (%order (make-array 64 :adjustable t :fill-pointer 0) :type vector :read-only t)
  (%entered 0 :type (integer 0))
  (%mutex (sb-thread:make-mutex :name "authentication budget")
   :type sb-thread:mutex :read-only t))

(defmethod print-object ((budget attempt-budget) stream)
  (print-unreadable-object (budget stream) (write-string "ATTEMPT-BUDGET" stream)))

(defstruct (%node (:constructor %make-node (key serial entry)) (:copier nil) (:predicate nil))
  "The place of one key in the table: its ENTRY, and its INDEX in the order, NIL once it has
left. A key that comes back gets a new node, so whoever holds the old one can tell. ENTRY and
INDEX change, and only under the budget's lock. It prints its type only: KEY tells an address."
  (key 0 :type (integer 0) :read-only t)
  (serial 0 :type (integer 0) :read-only t)
  (entry nil :type budget-entry)
  (index nil :type (or null (integer 0))))

(defmethod print-object ((node %node) stream)
  (print-unreadable-object (node stream) (write-string "NODE" stream)))

(defmethod describe-object ((node %node) stream)
  "As PRINT-OBJECT: the default description would show the key."
  (format stream "~&~S~%" node))

(defstruct (attempt-ticket (:constructor %make-attempt-ticket (%pair-node %client-node))
                           (:copier nil) (:predicate nil))
  "An admitted attempt: the nodes that hold its units, the pair's or NIL, and the client's.
SETTLED? changes once, under the budget's lock. It prints its type only."
  (%pair-node nil :type (or null %node) :read-only t)
  (%client-node nil :type %node :read-only t)
  (%settled? nil :type boolean))

(defmethod print-object ((ticket attempt-ticket) stream)
  (print-unreadable-object (ticket stream) (write-string "ATTEMPT-TICKET" stream)))

(defun make-attempt-budget (&key clock pair-limit client-limit window-ms max-entries)
  "An empty ATTEMPT-BUDGET. CLOCK is the monotonic clock a service is constructed with
(:CLOCK), a function of no arguments that returns milliseconds; PAIR-LIMIT is
koseki.auth.max-failures-per-login-and-client, CLIENT-LIMIT koseki.auth.max-failures-per-client,
WINDOW-MS koseki.auth.window-seconds in milliseconds and MAX-ENTRIES
koseki.auth.max-tracked-keys. The ranges are the configuration's: here each is a positive
integer, and MAX-ENTRIES at least 2, the entries of one attempt."
  (%require-unprinted clock 'function)
  (%require-unprinted pair-limit '(integer 1))
  (%require-unprinted client-limit '(integer 1))
  (%require-unprinted window-ms '(integer 1))
  (%require-unprinted max-entries '(integer 2))
  (%make-attempt-budget clock pair-limit client-limit window-ms max-entries))

;;; The order of eviction, a binary heap: the node at index I is before those at 2I+1 and 2I+2.
;;; A node moves by as many steps as the heap has levels, 17 for the default bound. A list in the
;;; order of the starts would not do: an entry whose next window starts belongs somewhere in the
;;; middle of it when ended windows are still waiting to be removed.

(defun %before? (left right)
  "True when the window of LEFT started before that of RIGHT; of two that started together, the
node that entered first is before the other."
  (let ((left-start (entry-window-start (%node-entry left)))
        (right-start (entry-window-start (%node-entry right))))
    (or (< left-start right-start)
        (and (= left-start right-start) (< (%node-serial left) (%node-serial right))))))

(defun %place! (order node index)
  (setf (aref order index) node
        (%node-index node) index))

(defun %sift-up! (order node index)
  "Place NODE at INDEX of ORDER or, while it is before the parent there, above it."
  (serapeum:nlet climb ((index index))
    (let* ((above (and (plusp index) (floor (1- index) 2)))
           (parent (and above (aref order above))))
      (cond ((and parent (%before? node parent))
             (%place! order parent index)
             (climb above))
            (t (%place! order node index))))))

(defun %earlier-child (order index)
  "The child of INDEX in ORDER that is before the other, or NIL when it has none."
  (let ((left (+ 1 (* 2 index)))
        (right (+ 2 (* 2 index)))
        (count (fill-pointer order)))
    (cond ((>= left count) nil)
          ((or (>= right count) (%before? (aref order left) (aref order right)))
           (aref order left))
          (t (aref order right)))))

(defun %sift-down! (order node index)
  "Place NODE at INDEX of ORDER or, while a child there is before it, below it."
  (serapeum:nlet sink ((index index))
    (let* ((child (%earlier-child order index))
           (below (and child (%node-index child))))
      (cond ((and child (%before? child node))
             (%place! order child index)
             (sink below))
            (t (%place! order node index))))))

;;; The nodes. The caller of each of these holds the lock.

(defun %add-node! (budget key entry)
  "A new node of KEY, which has none, with ENTRY."
  (let ((order (attempt-budget-%order budget))
        (node (%make-node key (incf (attempt-budget-%entered budget)) entry)))
    (setf (gethash key (attempt-budget-%table budget)) node)
    (vector-push-extend node order)
    (%sift-up! order node (1- (fill-pointer order)))
    node))

(defun %remove-node! (budget node)
  "Take NODE out of the table, with its failures and its units. No value."
  (let* ((order (attempt-budget-%order budget))
         (index (%node-index node))
         (last (vector-pop order)))
    (remhash (%node-key node) (attempt-budget-%table budget))
    (setf (%node-index node) nil)
    ;; the last node fills the hole, and may belong above it or below
    (unless (eq last node)
      (%sift-up! order last index)
      (%sift-down! order last (%node-index last)))
    (values)))

(defun %update-node! (budget node entry)
  "Give NODE its new ENTRY, whose window starts no earlier than the old one, or take it out when
ENTRY is NIL. NODE, or NIL when it left."
  (cond ((null entry) (%remove-node! budget node) nil)
        (t (setf (%node-entry node) entry)
           (%sift-down! (attempt-budget-%order budget) node (%node-index node))
           node)))

(defun %bring-to-now! (budget node now)
  "End the window of NODE when it has ended at NOW. NODE, or NIL when nothing was left in it."
  (%update-node! budget node
                 (entry-at (%node-entry node) now (attempt-budget-%window-ms budget))))

(defun %current-node! (budget key now)
  "The node of KEY as it stands at NOW, or NIL."
  (let ((node (gethash key (attempt-budget-%table budget))))
    (and node (%bring-to-now! budget node now))))

(defconstant +ended-windows-per-reservation+ 4
  "How many ended windows one reservation clears when it needs no room for itself. It is more
than the two entries a reservation can add, so ended entries grow fewer, and it is few, so that a
table whose windows all end together is not cleared by one caller under the lock.")

(defun %make-room! (budget wanted own now)
  "Take entries out until WANTED more fit, never OWN, a node or NIL that is as it stands at NOW.
Ended windows go first, and a few of them go also when there is room. An entry is moved to its
next window at most once and removed at most once, so more steps than twice the entries are
ATTEMPT-BUDGET-INCONSISTENT."
  (let ((order (attempt-budget-%order budget))
        (window-ms (attempt-budget-%window-ms budget))
        (most (- (attempt-budget-%max-entries budget) wanted)))
    (serapeum:nlet next ((sweeps +ended-windows-per-reservation+)
                         (steps (* 2 (fill-pointer order))))
      (let* ((first (and (plusp (fill-pointer order)) (aref order 0)))
             ;; when OWN is the earliest, the next earliest is one of its children
             (node (if (and first (eq first own)) (%earlier-child order 0) first))
             (present (and node (entry-at (%node-entry node) now window-ms)))
             (ended? (and node (not (eq present (%node-entry node)))))
             (full? (> (fill-pointer order) most)))
        (cond ((and ended? (or full? (plusp sweeps)))
               ;; one that still holds a unit stays, in its next window: such entries are as
               ;; few as the attempts in progress
               (when (zerop steps)
                 (error 'attempt-budget-inconsistent))
               (%update-node! budget node present)
               (next (max 0 (1- sweeps)) (1- steps)))
              (full?
               (when (zerop steps)
                 (error 'attempt-budget-inconsistent))
               (%remove-node! budget node)
               (next sweeps (1- steps))))))))

(defun %take! (budget key node now)
  "Hold one more unit in NODE, the node of KEY, or in a new one when NODE is NIL. The node."
  (if node
      (%update-node! budget node (take-unit (%node-entry node) now))
      (%add-node! budget key (take-unit nil now))))

(defun %refusal-seconds (budget pair-node client-node now)
  "The seconds until the later end among the nodes that are at their limit, or NIL when neither
is."
  (flet ((seconds (node limit)
           (and node
                (>= (entry-count (%node-entry node)) limit)
                (entry-retry-after (%node-entry node) now (attempt-budget-%window-ms budget)))))
    (let ((pair (seconds pair-node (attempt-budget-%pair-limit budget)))
          (client (seconds client-node (attempt-budget-%client-limit budget))))
      (if (and pair client) (max pair client) (or pair client)))))

(defun reserve-attempt! (budget client-address &key login-name)
  "Admit one attempt, or refuse it, in one step under the lock. The arguments are ATTEMPT-KEYS's.

- Admitted: a ticket, and one unit is held in each budget the attempt has a key for. The ticket
  is opaque: it prints neither the address nor the name, and shows neither (the application
  withholds the address from every handler). SETTLE-ATTEMPT! takes it.
- Refused: NIL and the seconds for Retry-After, the later end when both keys are at their
  limit. Nothing is reserved in either budget, no entry is made, and which limit it was is not
  told.

The clock is read inside the lock, once. Room is made before a new entry goes in: entries whose
window has ended leave first (one that still holds a unit moves to its next window instead; a
few leave at each such reservation, and as many as it takes when the table is full), then the
entry whose window started earliest, though never one of this attempt's own two keys.
An entry that leaves takes its failures and its units along. The table never holds more than
MAX-ENTRIES entries. The time under the lock does not grow with the number of entries: a full
table is what an attacker makes, so the entries stand in a heap by their windows' starts and no
reservation walks the table. (The table's storage doubles as it first fills: that copy is the one
exception.)

Keys are made before the lock is taken. Safe from any thread."
  (%require-unprinted budget 'attempt-budget)
  (multiple-value-bind (client-key pair-key) (attempt-keys client-address :login-name login-name)
    (sb-thread:with-mutex ((attempt-budget-%mutex budget))
      (let* ((now (funcall (attempt-budget-%clock budget)))
             (client-node (%current-node! budget client-key now))
             (pair-node (and pair-key (%current-node! budget pair-key now)))
             (seconds (%refusal-seconds budget pair-node client-node now))
             (wanted (+ (if client-node 0 1) (if (and pair-key (null pair-node)) 1 0))))
        (cond (seconds (values nil seconds))
              (t
               ;; an attempt that wants room has at most one node already
               (when (plusp wanted)
                 (%make-room! budget wanted (or client-node pair-node) now))
               ;; the pair's first: of two entries that start together it leaves first, and the
               ;; client's, which covers every login name, stays
               (let ((pair (and pair-key (%take! budget pair-key pair-node now))))
                 (%make-attempt-ticket pair (%take! budget client-key client-node now)))))))))

(defun settle-attempt! (budget ticket outcome)
  "End the attempt of TICKET with OUTCOME, one of ATTEMPT-SETTLEMENT's: true when this call
settled it, NIL when an earlier one had. The first settlement stands and a later one changes
nothing, so a handler settles :FAILED as soon as a guess has failed and settles :REFUNDED in its
cleanup form on every exit; no later error refunds a failed guess.

A unit is settled in the entry it was reserved in, in whichever window that entry now has. An
entry that has left the table since settles nothing, also when its key has a new entry."
  (%require-unprinted budget 'attempt-budget)
  (%require-unprinted ticket 'attempt-ticket)
  (multiple-value-bind (pair-action client-action) (attempt-settlement outcome)
    (sb-thread:with-mutex ((attempt-budget-%mutex budget))
      (unless (attempt-ticket-%settled? ticket)
        (let ((now (funcall (attempt-budget-%clock budget))))
          (flet ((settle! (node action)
                   ;; a node that has left the table took the unit along
                   (when (and node (%node-index node))
                     (%update-node! budget node
                                    (settle-unit (entry-at (%node-entry node) now
                                                           (attempt-budget-%window-ms budget))
                                                 action)))))
            (setf (attempt-ticket-%settled? ticket) t)
            (settle! (attempt-ticket-%pair-node ticket) pair-action)
            (settle! (attempt-ticket-%client-node ticket) client-action)
            t))))))

(defun tracked-entry-count (budget)
  "How many entries BUDGET holds now, both budgets together, with those whose window has ended and
that no reservation has removed yet."
  (%require-unprinted budget 'attempt-budget)
  (sb-thread:with-mutex ((attempt-budget-%mutex budget))
    (fill-pointer (attempt-budget-%order budget))))
