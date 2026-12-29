(defsystem "konbini.lib.openapi"
  :description "The OpenAPI contract as pure values (ADR 0008): the
canonical form of a JSON value (RFC 8785) and its SHA-256 digest, the checks
of the application base document and of one capability fragment, the schema
evaluator and the official structural schema, composition, and the
comparison of routes with operations. It takes konbini.lib.json values and
reads no source: see konbini.lib.openapi/source."
  :license "BSD-3-Clause"
  :depends-on ("cl-ppcre" "konbini.lib.http" "konbini.lib.json" "konbini.lib.uuidv7"
               "ironclad/digest/sha256" "serapeum")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "canonical")
               (:file "checks")
               (:file "formats")
               (:file "schema")
               (:file "official")
               (:file "compare")
               (:file "compose")
               (:file "contract")
               (:file "problem-codes")
               (:file "embedded"))
  :in-order-to ((test-op (test-op "konbini.lib.openapi/tests"))))

(defsystem "konbini.lib.openapi/source"
  :description "The strict reader of the OpenAPI sources (ADR 0008,
\"Source layout and fragment profile\"): JSON-compatible YAML, read from
libyaml's event stream into a konbini.lib.json value. The only system that
depends on cl-libyaml. It is a tool of the build and the tests: no build
profile depends on it."
  :license "BSD-3-Clause"
  :depends-on ("cffi" "cl-libyaml" "konbini.lib.json" "serapeum")
  :pathname "source/"
  :serial t
  :components ((:file "package")
               (:file "reader")))

(defsystem "konbini.lib.openapi/tests"
  :description "The tests of konbini.lib.openapi and of its source reader."
  :license "BSD-3-Clause"
  :depends-on ("alexandria" "cl-ppcre" "konbini.lib.http" "konbini.lib.openapi" "konbini.lib.openapi/source"
               "konbini.lib.json" "konbini.lib.test-support" "parachute")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "source-tests")
               (:file "canonical-tests")
               (:file "checks-tests")
               (:file "formats-tests")
               (:file "schema-tests")
               (:file "official-tests")
               (:file "compare-tests")
               (:file "compose-tests")
               (:file "contract-tests")
               (:file "problem-codes-tests")
               (:file "embedded-tests"))
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.LIB.OPENAPI.TESTS")))
