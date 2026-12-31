;;;; Stage 1 of a request, authentication (ADR 0018; ADR 0004; ADR 0014): what is
;;;; decided from values alone. Pure. %AUTHENTICATION-STAGE of dispatch.lisp asks
;;;; the authenticator and puts these together.
;;;;
;;;; The authenticator is, in this order: the function a test gave
;;;; MAKE-APPLICATION; that of the enabled service whose specification has one
;;;; (:AUTHENTICATOR of MAKE-SERVICE-SPEC), asked with %CREDENTIALS; and in a
;;;; profile without such a service DENY-ALL-AUTHENTICATOR (Phase 2, decision 15).
;;;;
;;;; The first and the last are functions of the ROUTE, the REQUEST-HEAD and the
;;;; request value with every header (see %MAKE-REQUEST), which holds the
;;;; credential, and with :CLIENT-ADDRESS, the client address that the transport
;;;; stage decided, a string, or NIL when there is none. That value goes to the
;;;; authenticator and to the budget admission of an operation that declares a
;;;; budget; the application withholds it from a service's other functions
;;;; (see %MAKE-REQUEST).
;;;;
;;;; Each answers by the stage protocol: (values :pass CONTEXT PRIVATE), CONTEXT a
;;;; KONBINI.LIB.IDENTITY:REQUEST-CONTEXT for the request's own identifier and
;;;; PRIVATE a value for the authenticating service alone, or
;;;; (values :refuse REFUSAL). It says who the caller is, not what the caller
;;;; may do: the application holds the request to its Origin, and the context to
;;;; the operation's principal and policy, after it.
;;;;
;;;; An operation that declares no authentication never reaches this stage. The
;;;; transport stage holds its unsafe requests to their Origin
;;;; (ANONYMOUS-ORIGIN-FAULT; %TRANSPORT-STAGE of dispatch.lisp).

(in-package #:konbini.app)

(defun deny-all-authenticator (route head request)
  "The authenticator of a profile in which no enabled service authenticates:
refuse \"unauthorized\", whatever ROUTE, HEAD and REQUEST hold."
  (declare (ignore route head request))
  (values :refuse (make-refusal "unauthorized")))

(defun %credentials (request client-address)
  "What the authenticator of a service is given of REQUEST, the request value
with every header, and CLIENT-ADDRESS: the property list MAKE-SERVICE-SPEC
documents. The path, the query and the other headers are not in it."
  (let ((headers (getf request :headers)))
    (list :method (getf request :method)
          :authorization (header-value headers "authorization")
          :cookie (header-value headers "cookie")
          :x-csrf-token (header-value headers "x-csrf-token")
          :request-id (getf request :request-id)
          :client-address client-address)))

(defun %authentication-answer? (outcome value request-id)
  "True when OUTCOME and VALUE are what the authenticator of a service may answer to
the request REQUEST-ID: :PASS and a request context of that identifier, or :REFUSE
and a refusal of one of the two codes of stage 1 that carries nothing else: no
issue, no extension member, no Allow and no Retry-After."
  (case outcome
    (:pass (and (request-context? value)
                (equal request-id (context-request-id value))))
    (:refuse (and (refusal? value)
                  (member (refusal-code value) '("unauthorized" "forbidden") :test #'string=)
                  (null (refusal-issues value))
                  (null (refusal-members value))
                  (null (refusal-allow value))
                  (null (refusal-retry-after value))))
    (t nil)))

(defun %check-private-value (service operation-id stages authenticating-service)
  "PRIVATE-VALUE-MISPLACED when STAGES, those of the operation OPERATION-ID of SERVICE,
ask for the private value of the authenticator and SERVICE is not
AUTHENTICATING-SERVICE, the name of the one that authenticates, or NIL. No value."
  (when (and (operation-stages-private-value? stages)
             (not (equal service authenticating-service)))
    (error 'private-value-misplaced :service service :operation operation-id))
  (values))

(defun origin-fault (method principal-kind origin public-origin)
  "Why a request of METHOD by a principal of PRINCIPAL-KIND with the Origin header
ORIGIN, a string or NIL, is refused, or NIL when it is not (ADR 0004, \"The public
HTTP edge also validates the browser =Origin= for unsafe requests\"; ADR 0014).
Only a session on a method other than GET and HEAD is held to it: ORIGIN must be
PUBLIC-ORIGIN, character for character, else \"mismatch\". With no Origin at all the
answer is \"absent\", a refusal too (Phase 3 plan, decision 23)."
  (cond ((not (eq :session principal-kind)) nil)
        ((member method '(:get :head)) nil)
        ((null origin) "absent")
        ((string= origin public-origin) nil)
        (t "mismatch")))

(defun anonymous-origin-fault (method origin public-origin)
  "Why a request of METHOD with the Origin header ORIGIN, a string or NIL, to an operation that
declares no authentication is refused, or NIL when it is not (Phase 3 plan, decision 23:
\"refuse sign-in when Origin is present and not allowed, accept it when absent\"). On a method
other than GET and HEAD an ORIGIN that is there must be PUBLIC-ORIGIN, character for character,
else \"mismatch\": \"null\", the empty string and two lines joined by a comma are refused too.
With no Origin the request is not a browser's, or comes from one that sends none, and passes."
  (cond ((member method '(:get :head)) nil)
        ((null origin) nil)
        ((string= origin public-origin) nil)
        (t "mismatch")))
