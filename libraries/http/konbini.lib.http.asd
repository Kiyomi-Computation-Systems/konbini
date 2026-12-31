(defsystem "konbini.lib.http"
  :description "The public HTTP surface as pure values (ADR 0003, \"Public
surface ownership\" and \"URI conventions\"): mount validation, the template
grammar of provider routes, the route manifest read from plain data, and the
composed, immutable route table with its lookup; and Problem Details
(\"Error representation\"): the catalog check, the Problem value and the
shared outcome names of ADR 0018; and the request stages before the
transaction; and what a provider uses on the wire: the cursor codec (HMAC by
Ironclad), limit and cursor, the collection envelope, entity tags, 304, 201
and 204 (ADR 0003). It opens no socket and keeps no state; it reads a request body
only through the function its caller gives, under a limit. Paths are matched
by Ningle, which is never given a request's body."
  :license "BSD-3-Clause"
  :depends-on ("alexandria" "ironclad" "ningle" "lack-component"
               "konbini.lib.http/base64url" "konbini.lib.http/idempotency-key"
               "konbini.lib.identity"
               "konbini.lib.json" "konbini.lib.uuidv7")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "paths")
               (:file "manifest")
               (:file "table")
               (:file "problems")
               (:file "stages")
               (:file "members")
               (:file "cursor")
               (:file "pagination")
               (:file "validators"))
  :in-order-to ((test-op (test-op "konbini.lib.http/tests"))))

(defsystem "konbini.lib.http/idempotency-key"
  :description "The form of an idempotency key (ADR 0003, \"Idempotency and
retries\"): one predicate, for konbini.lib.http and for
konbini.lib.idempotency, which must not load the router for it."
  :license "BSD-3-Clause"
  :pathname "idempotency-key/"
  :components ((:file "idempotency-key")))

(defsystem "konbini.lib.http/base64url"
  :description "base64url without padding (RFC 4648, section 5), for
konbini.lib.http and for a service's primary system, which must not load the
router for it."
  :license "BSD-3-Clause"
  :depends-on ("alexandria")
  :pathname "src/"
  :components ((:file "base64url")))

(defsystem "konbini.lib.http/conformance"
  :description "The conformance suite of konbini.lib.http (ADR 0018,
\"Conformance suites\"): the group request-stage-order and the adapter a
service supplies for it. Test code. Loading it defines no test and runs
nothing; a service's /tests system runs the group."
  :license "BSD-3-Clause"
  :depends-on ("konbini.lib.http" "konbini.lib.test-support")
  :pathname "conformance/"
  :serial t
  :components ((:file "package")
               (:file "request-stage-order")))

(defsystem "konbini.lib.http/tests"
  :description "The tests of konbini.lib.http."
  :license "BSD-3-Clause"
  :depends-on ("konbini.lib.http" "konbini.lib.http/base64url" "konbini.lib.http/conformance"
               "konbini.lib.test-support" "parachute"
               "alexandria" "ningle" "lack-component" "myway"
               "konbini.lib.identity" "konbini.lib.identity/fixture" "konbini.lib.json")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "paths-tests")
               (:file "manifest-tests")
               (:file "conditions-tests")
               (:file "table-tests")
               (:file "ningle-tests")
               (:file "problems-tests")
               (:file "stages-tests")
               (:file "rules-tests")
               (:file "budget-tests")
               (:file "key-tests")
               (:file "members-tests")
               (:file "base64url-tests")
               (:file "cursor-tests")
               (:file "pagination-tests")
               (:file "validators-tests")
               (:file "conformance-tests")
               (:file "ruled-conformance-tests")
               (:file "keyed-conformance-tests"))
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.LIB.HTTP.TESTS")))
