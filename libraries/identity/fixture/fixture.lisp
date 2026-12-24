(defpackage #:konbini.lib.identity.fixture
  (:documentation "A request context for tests (ADR 0004: \"Tests may use a
fixture constructor to exercise authorization cases\"). Only a /tests
system may depend on this system or use or import from this package.")
  (:use #:common-lisp)
  (:import-from #:alexandria #:define-constant)
  (:import-from #:konbini.lib.identity.constructor #:make-request-context)
  (:export #:fixture-request-context
           #:+fixture-subject-id+
           #:+fixture-request-id+))
(in-package #:konbini.lib.identity.fixture)

(define-constant +fixture-subject-id+ "00000000-0000-7000-8000-000000000001"
  :test #'string=
  :documentation "The subject of a fixture context that names none.")

(define-constant +fixture-request-id+ "00000000-0000-7000-8000-000000000002"
  :test #'string=
  :documentation "The request identifier of a fixture context that names
none.")

(defun fixture-request-context (&key (subject-id +fixture-subject-id+)
                                     (principal-kind :api-token)
                                     (permissions '())
                                     (request-id +fixture-request-id+))
  "A request context for a test: the same value, with the same refusals, as
KONBINI.LIB.IDENTITY.CONSTRUCTOR:MAKE-REQUEST-CONTEXT makes, with defaults
for the parts a test does not care about. By default it is an API-token
principal with no permissions, the kind that holds least: a test of an
operation that needs a session, or a permission, has to ask for it."
  (make-request-context :subject-id subject-id :principal-kind principal-kind
                        :permissions permissions :request-id request-id))
