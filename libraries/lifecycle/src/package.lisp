(defpackage #:konbini.lib.lifecycle
  (:documentation "The lifecycle state tables of ADR 0007 (\"Lifecycle protocol
and states\") as pure decisions. Nothing here performs I/O, reads a clock or
holds state: a decision takes a state, an event and the event's guard inputs,
and returns the target state and the ID of the table row that applies.

An event in a state that the tables do not list for it signals
INVALID-LIFECYCLE-TRANSITION, as the record requires. The decisions do not
tell a pair that the record calls a programming error from one it says cannot
occur: both are unlisted, and both signal.")
  (:use #:common-lisp)
  (:import-from #:alexandria #:ensure-list)
  (:import-from #:serapeum #:nlet)
  (:import-from #:trivia #:ematch)
  (:export
   ;; Vocabulary
   #:+lifecycle-states+
   #:lifecycle-state
   #:+application-events+
   #:application-event
   #:+service-events+
   #:service-event
   #:+release-contexts+
   #:release-context
   ;; The condition
   #:invalid-lifecycle-transition
   #:invalid-lifecycle-transition-machine
   #:invalid-lifecycle-transition-state
   #:invalid-lifecycle-transition-event
   ;; Decisions
   #:application-transition
   #:service-transition
   #:exit-status))
