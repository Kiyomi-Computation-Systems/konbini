(defpackage #:konbini.lib.random
  (:documentation "The operating system's random source (ADR 0015,
\"Randomness and encoding\"; Phase 1 plan, decision 11). Every
security-relevant value and the process generation of ADR 0007 come from
RANDOM-OCTETS. CL:RANDOM and Ironclad's generator are never used for them.

This is shell code: it reads a device. It keeps no stream, no buffer and no
other state between calls, so a saved core holds nothing of it and two starts
of one executable cannot repeat a value.")
  (:use #:common-lisp)
  (:export
   #:+random-source-path+
   #:random-octets
   #:random-source-unavailable
   #:random-source-unavailable-path))
