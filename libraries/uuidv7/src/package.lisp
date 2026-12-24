(defpackage #:konbini.lib.uuidv7
  (:documentation "UUIDv7 strings (RFC 9562, version 7; ADR 0003, \"Resource
identifiers\" and \"Request identifier\").

This is core code: every function is pure. The caller reads the clock and
the operating system's random source (ADR 0015, \"Randomness and
encoding\") and hands both values in, so nothing here can fall back to
CL:RANDOM, and a saved core holds nothing of it.

The canonical form is 36 characters, lowercase, 8-4-4-4-12:

  tttttttt-tttt-7rrr-vrrr-rrrrrrrrrrrr

t is the 48-bit count of milliseconds since the Unix epoch, 7 the version,
v one of 8, 9, a and b (the variant bits 10 and two random bits), and r the
other 72 random bits. Two identifiers made in the same millisecond are
ordered by their random bits only: no counter is kept.")
  (:use #:common-lisp)
  (:export
   #:+uuidv7-random-octet-count+
   #:make-uuidv7
   #:uuidv7?
   #:parse-uuidv7
   #:uuidv7-malformed
   #:uuidv7-malformed-text))
