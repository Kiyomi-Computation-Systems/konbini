(in-package #:konbini.lib.config)

;;;; The conditions of the library. None of them holds, and none of their
;;;; reports prints, a value that was supplied for a key, a secret
;;;; reference, or a resolved secret (ADR 0009, "Secret handling and
;;;; inspection").

(defstruct (config-problem (:copier nil))
  "One reason a configuration is refused: its CLASS and the NAMES it
concerns.

CLASS is one of:
- :UNKNOWN-VARIABLE, a KONBINI_ variable that no declaration binds; NAMES
  holds the variable's name;
- :DUPLICATE-VARIABLE, a variable the reader returned more than once; NAMES
  holds the variable's name;
- :MALFORMED, a value that does not parse as its declaration's type or
  fails its validator; NAMES holds the key;
- :INVALID-REFERENCE, a secret reference that is not a well-formed env: or
  file: reference; NAMES holds the key;
- :INAPPLICABLE, a variable set for a key that does not apply; NAMES holds
  the key;
- :MISSING-REQUIRED, an applicable key with no default and no variable;
  NAMES holds the key;
- :CONFLICT, a cross-key rule that failed; NAMES holds every key the rule
  names, in the rule's order;
- :UNRESOLVABLE-SECRET, an applicable secret reference the resolver could
  not resolve; NAMES holds the key;
- :SECRET-TOO-LARGE, a secret over the limit of its declaration; NAMES holds
  the key and LIMIT the limit in octets;
- :INVALID-SECRET, a secret its declaration's SECRET-VALIDATOR does not
  accept; NAMES holds the key.

NAMES is a list of strings. LIMIT is NIL but for :SECRET-TOO-LARGE. A problem
never holds a value."
  (class nil :read-only t :type keyword)
  (names '() :read-only t :type list)
  (limit nil :read-only t))

(define-condition invalid-configuration (error)
  ((problems :initarg :problems :reader invalid-configuration-problems))
  (:documentation "The configuration is refused. PROBLEMS is the list of
every CONFIG-PROBLEM found, sorted by class name and then by names, so two
runs on the same input report the same list.")
  (:report (lambda (condition stream)
             (format stream "The configuration is invalid:~{~%  ~A~}"
                     (mapcar (lambda (problem)
                               (format nil "~(~A~): ~{~A~^, ~}~@[ (limit ~D octets)~]"
                                       (config-problem-class problem)
                                       (config-problem-names problem)
                                       (config-problem-limit problem)))
                             (invalid-configuration-problems condition))))))

(define-condition secret-over-limit (error)
  ((limit :initarg :limit :reader secret-over-limit-limit))
  (:documentation "A secret is longer than LIMIT octets, the limit of its declaration.
A resolver signals it; it holds nothing of the content. ASSEMBLE-CONFIGURATION
turns it into a problem that names the key.")
  (:report (lambda (condition stream)
             (format stream "A secret is over its limit of ~D octets."
                     (secret-over-limit-limit condition)))))

(define-condition invalid-declaration (error)
  ((key :initarg :key :reader invalid-declaration-key)
   (reason :initarg :reason :reader invalid-declaration-reason))
  (:documentation "MAKE-DECLARATION or MAKE-RULE was given arguments that
describe no declaration: a programming error, not a configuration error.
REASON is a keyword.")
  (:report (lambda (condition stream)
             (format stream "The declaration of ~S is invalid: ~(~A~)."
                     (invalid-declaration-key condition)
                     (invalid-declaration-reason condition)))))

(define-condition invalid-declaration-set (error)
  ((problems :initarg :problems :reader invalid-declaration-set-problems))
  (:documentation "A list of declarations and rules cannot be assembled: a
programming error. PROBLEMS is what DECLARATION-SET-PROBLEMS returned.")
  (:report (lambda (condition stream)
             (format stream "The declarations are invalid:~{~%  ~S~}"
                     (invalid-declaration-set-problems condition)))))

(define-condition unknown-config-key (error)
  ((key :initarg :key :reader unknown-config-key-key))
  (:documentation "A key was asked for that no declaration of the
configuration declares.")
  (:report (lambda (condition stream)
             (format stream "No declaration has the key ~S."
                     (unknown-config-key-key condition)))))

(define-condition inapplicable-config-key (error)
  ((key :initarg :key :reader inapplicable-config-key-key))
  (:documentation "The value of a key was asked for, and the key does not
apply in this configuration.")
  (:report (lambda (condition stream)
             (format stream "The key ~S does not apply in this configuration."
                     (inapplicable-config-key-key condition)))))

(define-condition config-function-failed (error)
  ((role :initarg :role :reader config-function-failed-role)
   (key :initarg :key :initform nil :reader config-function-failed-key))
  (:documentation "A function the application supplied to
ASSEMBLE-CONFIGURATION signalled an error where the library cannot turn it
into a configuration problem: a programming error. ROLE is :APPLICABLE, for
the APPLICABLE? function of the declaration of KEY, or :CONTEXT, for the
context function, whose KEY is NIL. The original condition is neither kept
nor shown: it may hold a supplied value.")
  (:report (lambda (condition stream)
             (format stream "The ~(~A~) function~@[ of ~S~] signalled an error."
                     (config-function-failed-role condition)
                     (config-function-failed-key condition)))))

(define-condition config-key-not-boolean (error)
  ((key :initarg :key :reader config-key-not-boolean-key))
  (:documentation "CONFIG-TRUE? was asked about a key whose declared type is
not :BOOLEAN: a programming error.")
  (:report (lambda (condition stream)
             (format stream "The key ~S is not declared as a boolean."
                     (config-key-not-boolean-key condition)))))

(define-condition invalid-reader-entry (error)
  ()
  (:documentation "The reader given to ASSEMBLE-CONFIGURATION returned
something that is not a list of (NAME . VALUE) pairs of strings. The
condition holds no part of it: the entry may be a supplied value.")
  (:report (lambda (condition stream)
             (declare (ignore condition))
             (format stream "The environment reader returned an entry that is not a ~
                             (NAME . VALUE) pair of strings."))))

(define-condition secret-key-malformed (error)
  ()
  (:report (lambda (condition stream)
             (declare (ignore condition))
             (write-string "a secret key is 64 lowercase hexadecimal digits" stream)))
  (:documentation "SECRET-KEY-OCTETS was given something that is no secret key.
It holds nothing of what was given."))
