(defpackage #:konbini.lib.json
  (:documentation "JSON transport values for the wire (ADR 0003, \"JSON
representation conventions\" and \"JSON parser behavior\").

This is core code: every function is pure. A transport value is one of:

  an object    a JSON-OBJECT, whose members keep their order
  an array     a simple vector of transport values
  a string     a Lisp string with no NUL and no surrogate code point
  a number     an integer, or a finite double-float
  true         the keyword :TRUE
  false        the keyword :FALSE
  null         the keyword :NULL

A member that is missing is none of these: JSON-OBJECT-GET answers it with
a second value of NIL. So the empty array, the empty object, false, null
and \"missing\" are five different things, and NIL, T and a list are never
transport values: the writer refuses them, so that an empty Lisp list can
never reach the wire as null, false or [].

Reading is strict (PARSE-JSON) and is built on Jzon's streaming parser;
writing (WRITE-JSON) keeps the members in the order given. Validation
against an operation's schema is not here: the parser answers any transport
value and its caller decides whether an object was required.")
  (:use #:common-lisp)
  (:export
   ;; values
   #:json-object
   #:json-object-from-alist
   #:json-object?
   #:json-object-members
   #:json-object-count
   #:json-object-get
   #:json-duplicate-member
   #:json-array
   #:json-array-from-list
   #:json-array?
   #:json-value?
   ;; parser
   #:+json-max-depth+
   #:parse-json
   #:json-malformed
   #:json-malformed-reason
   ;; writer
   #:write-json
   #:json-unwritable
   #:json-unwritable-reason
   ;; merge patch and equality
   #:merge-patch
   #:merge-patch-changes?
   #:json-equal?
   ;; names
   #:snake-case-name?
   ;; timestamps
   #:format-wire-timestamp
   #:parse-wire-timestamp
   #:wire-timestamp-malformed))
