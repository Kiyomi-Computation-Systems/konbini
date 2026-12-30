(defpackage #:konbini.lib.http.idempotency-key
  (:documentation "The form of an idempotency key (ADR 0003, \"Idempotency and
retries\"), in one place for its two users: KONBINI.LIB.HTTP, which refuses a
malformed key, and KONBINI.LIB.IDEMPOTENCY, which names a record by one. It is a
system of its own, with no dependency, so that the idempotency library does not
load the router.")
  (:use #:common-lisp)
  (:export #:idempotency-key?))

(in-package #:konbini.lib.http.idempotency-key)

(defun idempotency-key? (object)
  "True when OBJECT is an idempotency key: a string of 1 to 128 visible ASCII
characters, #\\! (0x21) to #\\~ (0x7E). It never signals."
  (and (stringp object)
       (<= 1 (length object) 128)
       (every (lambda (character) (char<= #\! character #\~)) object)))
