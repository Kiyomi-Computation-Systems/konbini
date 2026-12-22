;;;; The handle ledger: the record of what a service acquired, so that each
;;;; handle is released exactly once and in reverse order whatever path the
;;;; service leaves by (ADR 0007, SVC-04, SVC-06, SVC-12, SVC-14 to SVC-17).

(in-package #:konbini.lib.lifecycle)

(defstruct (handle-ledger (:constructor %make-handle-ledger) (:copier nil)
                          (:predicate handle-ledger?))
  "The handles one service instance has acquired and not yet released. It is
mutable shell state and belongs to one service instance; it is safe to use
from several threads."
  (lock (sb-thread:make-mutex :name "handle ledger") :read-only t)
  (handles '() :type list))

(define-condition handle-still-held (error)
  ()
  (:report "A handle cannot be released yet: something still uses it.")
  (:documentation "Signalled by a release function to refuse: what it would
release is still in use, a connection whose worker still runs for example,
and nothing was released. RELEASE-HANDLES! keeps such a handle on the
ledger (ADR 0007, SVC-16: no in-use connection is closed)."))

(defun make-handle-ledger ()
  "A fresh, empty HANDLE-LEDGER."
  (%make-handle-ledger))

(defun record-handle! (ledger kind release-function)
  "Record on LEDGER a handle of KIND, a keyword safe to print such as
:REQUEST-POOL, that RELEASE-FUNCTION, a function of no arguments, releases.
Return no value. A KIND that is not a keyword or a RELEASE-FUNCTION that is
not a function is a TYPE-ERROR and records nothing. One kind may be recorded
more than once: each record is its own handle."
  (check-type ledger handle-ledger)
  (check-type kind keyword)
  (check-type release-function function)
  (sb-thread:with-mutex ((handle-ledger-lock ledger))
    (setf (handle-ledger-handles ledger)
          (cons (cons kind release-function) (handle-ledger-handles ledger))))
  (values))

(defun ledger-held-kinds (ledger)
  "The kinds of the handles LEDGER still holds, as a fresh list in the order
they were recorded."
  (check-type ledger handle-ledger)
  (sb-thread:with-mutex ((handle-ledger-lock ledger))
    (reverse (mapcar #'car (handle-ledger-handles ledger)))))

(defun release-handles! (ledger &key clock deadline-ms)
  "Release the handles LEDGER holds, newest first, each tried exactly once,
and return three fresh lists of kinds: those whose release function
signalled an ERROR, in the order they were tried; those not tried because
the deadline had passed, in the order they were recorded; and those whose
release function refused with HANDLE-STILL-HELD, in the order they were
tried.

- A handle is taken off the ledger before its release function is called,
  so no path, a second call and a call from another thread included, can
  release it twice. A handle whose release signalled any other ERROR is not
  put back: it counts as released.
- An ERROR from a release function is handled here and its kind returned
  (SVC-14): every remaining release is still attempted. Nothing but ERROR is
  handled.
- A release function that signals HANDLE-STILL-HELD released nothing. Its
  handle is put back on the ledger once every other handle has been tried,
  so a later call tries it again (SVC-16: no in-use connection is closed).
- With CLOCK and DEADLINE-MS (both or neither, else TYPE-ERROR): before each
  release the clock is read, and once it is at or past the deadline no
  further release function is called. Those handles stay on the ledger and
  their kinds are the second value (SVC-16: nothing is force-closed).
- On an empty ledger the three values are empty."
  (check-type ledger handle-ledger)
  (check-type clock (or null function))
  (check-type deadline-ms (or null integer))
  (unless (eq (null clock) (null deadline-ms))
    (error 'type-error :datum (list :clock clock :deadline-ms deadline-ms)
                       :expected-type '(or (cons null (cons null null))
                                        (cons function (cons integer null)))))
  (nlet next ((failed '()) (refused '()))
    (multiple-value-bind (handle late-kinds) (%take-handle! ledger clock deadline-ms)
      (if (null handle)
          (progn (%put-back! ledger refused)
                 (values (nreverse failed) late-kinds (reverse (mapcar #'car refused))))
          (ecase (handler-case (progn (funcall (cdr handle)) :released)
                   (handle-still-held () :refused)
                   (error () :failed))
            (:released (next failed refused))
            (:refused (next failed (cons handle refused)))
            (:failed (next (cons (car handle) failed) refused)))))))

(defun %put-back! (ledger refused)
  "Put the handles REFUSED, oldest first, back on LEDGER as its newest."
  (sb-thread:with-mutex ((handle-ledger-lock ledger))
    (setf (handle-ledger-handles ledger)
          (append (reverse refused) (handle-ledger-handles ledger))))
  (values))

(defun %take-handle! (ledger clock deadline-ms)
  "Under the lock of LEDGER, take its newest handle off it and return it, as
(KIND . RELEASE-FUNCTION). Return NIL and the kinds still held, in recorded
order, when CLOCK is at or past DEADLINE-MS; return NIL and no kinds when
nothing is held. CLOCK and DEADLINE-MS are both given or both NIL."
  (sb-thread:with-mutex ((handle-ledger-lock ledger))
    (let ((handles (handle-ledger-handles ledger)))
      (cond ((endp handles) (values nil '()))
            ((and clock (>= (funcall clock) deadline-ms))
             (values nil (reverse (mapcar #'car handles))))
            (t (setf (handle-ledger-handles ledger) (rest handles))
               (values (first handles) '()))))))
