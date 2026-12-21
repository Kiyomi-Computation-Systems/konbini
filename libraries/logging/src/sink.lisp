(in-package #:konbini.lib.logging)

;;;; The sink: where the application's events go. The clock and the line
;;;; writer are functions the application supplies, so this file reads no
;;;; clock and writes to no stream itself.

(defstruct (sink (:copier nil) (:constructor %make-sink))
  "A minimum level, a clock and a line writer. Immutable."
  (minimum-level :info :read-only t :type keyword)
  (clock nil :read-only t :type function)
  (line-writer nil :read-only t :type function))

(defmethod print-object ((sink sink) stream)
  "Print the minimum level only."
  (format stream "#<SINK ~A>" (level-name (sink-minimum-level sink)))
  sink)

(defun make-sink (minimum-level clock line-writer)
  "A sink that passes on events at or above MINIMUM-LEVEL, a level. CLOCK is
a function of no arguments that returns the time in milliseconds since
1970-01-01T00:00:00Z. LINE-WRITER is a function of one string, a finished
line without its newline; it adds the newline and writes.

A MINIMUM-LEVEL that is not a level signals INVALID-EVENT with reason
:LEVEL."
  (%check-level minimum-level)
  (check-type clock function)
  (check-type line-writer function)
  (%make-sink :minimum-level minimum-level :clock clock :line-writer line-writer))

(defun %plist-to-alist (plist)
  "The alist of the names and values of PLIST, a list of even length.
Signal INVALID-EVENT with reason :FIELDS when its length is odd."
  (nlet pairs ((rest plist) (pairs '()))
    (cond ((endp rest) (nreverse pairs))
          ((endp (rest rest)) (error 'invalid-event :reason :fields))
          (t (pairs (cddr rest) (cons (cons (first rest) (second rest)) pairs))))))

(defun log-event! (sink level code &rest fields)
  "Log one event to SINK. FIELDS is a property list of names and values,
as MAKE-EVENT's alist would hold them: (log-event! sink :warn
\"no_active_admin\") or (log-event! sink :info \"gc_pause\" \"pause_ms\"
140).

When LEVEL is below the sink's minimum, do nothing: the clock is not read
and the writer is not called. Otherwise read the clock once, make the
event, encode it and call the line writer once with the line. Return no
value either way.

Signal INVALID-EVENT as MAKE-EVENT does, and with reason :FIELDS when
FIELDS has an odd number of elements; a wrong LEVEL, CODE or field list is
refused even when the level is below the minimum, with the same reasons in
the same order as MAKE-EVENT, so a mistake in a debug event is found in a
test that runs at :INFO. A condition signalled by the line writer
propagates."
  (check-type sink sink)
  (%check-level level)
  (%check-code code)
  (let ((alist (%plist-to-alist fields)))
    (%check-fields alist)
    (when (level-enabled? level (sink-minimum-level sink))
      (funcall (sink-line-writer sink)
               (encode-event (make-event (funcall (sink-clock sink)) level code alist)))))
  (values))
