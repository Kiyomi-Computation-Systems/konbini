(defpackage #:konbini.lib.identity
  (:documentation "The request context and the policies over it (ADR 0004,
\"Decision\").

This is core code: every function is pure. A request context says who a
request acts for: a subject identifier (a canonical UUIDv7 string, opaque
to every service but Koseki), a principal kind (:SESSION or :API-TOKEN), a
set of permissions (the vocabulary is +PERMISSIONS+), and the request
identifier (a canonical UUIDv7 string). It is immutable and is passed as an
argument; nothing here keeps a current context.

This package exports the type, its readers and the policies. It does not
export a way to make a context. KONBINI.LIB.IDENTITY.CONSTRUCTOR does, and
only Koseki may use or import from it. The system
konbini.lib.identity/fixture makes contexts for tests; it is in no build
profile and only a /tests system may depend on it. `make check-boundaries`
judges both by what a package uses and imports and by what a system
depends on; it does not see a package-qualified symbol, a symbol inherited
through a third package, or a symbol looked up at run time. Package
visibility is no security boundary (ADR 0004, \"Identity configuration and
trust boundaries\"): it keeps the constructor out of normal capability
use, and code in the image that sets out to forge a context can.

A policy is a value that ALLOWS? judges against a context. Access is denied
unless a policy allows it: there is no policy that is made of nothing, and
ALL-OF and ANY-OF need at least one policy.")
  (:use #:common-lisp)
  (:import-from #:alexandria #:define-constant #:proper-list-p)
  (:import-from #:konbini.lib.uuidv7 #:uuidv7?)
  (:export
   ;; context
   #:+principal-kinds+
   #:+permissions+
   #:principal-kind?
   #:permission?
   #:request-context
   #:request-context?
   #:context-subject-id
   #:context-principal-kind
   #:context-permissions
   #:context-request-id
   #:context-has-permission?
   ;; policy
   #:policy?
   #:policy-form
   #:form-policy
   #:allows?
   #:requires-authentication
   #:requires-permission
   #:requires-session-principal
   #:requires-subject
   #:all-of
   #:any-of))

(defpackage #:konbini.lib.identity.constructor
  (:documentation "The one way to make a request context from parts. Only
Koseki, which authenticates credentials (ADR 0004, \"Decision\"), this
library, and the fixture that stands for Koseki in the full profile may use or
import from this package (`make check-boundaries`).")
  (:use #:common-lisp)
  (:export #:make-request-context))
