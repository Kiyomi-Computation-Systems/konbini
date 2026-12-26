;;;; Stage 1 of a request, authentication (ADR 0018). Pure. Until Koseki
;;;; exists, a built binary has one authenticator and it denies all (Phase 2,
;;;; decision 15). MAKE-APPLICATION takes another for tests.
;;;;
;;;; An authenticator is a function of the ROUTE, the REQUEST-HEAD and the
;;;; request value with every header (see %MAKE-REQUEST), which holds the
;;;; credential; a service's functions are not given that one. It answers
;;;; by the stage protocol: (values :pass CONTEXT), CONTEXT a
;;;; KONBINI.LIB.IDENTITY:REQUEST-CONTEXT for the request's own identifier, or
;;;; (values :refuse REFUSAL).

(in-package #:konbini.app)

(defun deny-all-authenticator (route head request)
  "The authenticator of every built profile: refuse \"unauthorized\", whatever
ROUTE, HEAD and REQUEST hold."
  (declare (ignore route head request))
  (values :refuse (make-refusal "unauthorized")))
