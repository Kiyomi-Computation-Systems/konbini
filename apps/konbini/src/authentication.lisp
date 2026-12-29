;;;; Stage 1 of a request, authentication (ADR 0018). Pure. Until Koseki
;;;; exists, a built binary has one authenticator and it denies all (Phase 2,
;;;; decision 15). MAKE-APPLICATION takes another for tests.
;;;;
;;;; An authenticator is a function of the ROUTE, the REQUEST-HEAD and the
;;;; request value with every header (see %MAKE-REQUEST), which holds the
;;;; credential, and with :CLIENT-ADDRESS, the client address that the transport
;;;; stage decided, a string, or NIL when there is none. That value goes to the
;;;; authenticator alone: a service's functions are given :PEER-ADDRESS, which
;;;; is the client's own when no trusted proxy is configured. It answers
;;;; by the stage protocol: (values :pass CONTEXT), CONTEXT a
;;;; KONBINI.LIB.IDENTITY:REQUEST-CONTEXT for the request's own identifier, or
;;;; (values :refuse REFUSAL). It says who the caller is, not what the caller
;;;; may do: the application holds the context to the operation's principal and
;;;; policy after it (see %AUTHENTICATION-STAGE).

(in-package #:konbini.app)

(defun deny-all-authenticator (route head request)
  "The authenticator of every built profile: refuse \"unauthorized\", whatever
ROUTE, HEAD and REQUEST hold."
  (declare (ignore route head request))
  (values :refuse (make-refusal "unauthorized")))
