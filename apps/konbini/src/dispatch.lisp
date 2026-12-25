;;;; The application's request handler: what the listener calls for every
;;;; request (ADR 0007, "Request admission and bounded shutdown"). Shell
;;;; code. The decisions are in http.lisp, the gate in admission.lisp.

(in-package #:konbini.app)

(defun handle-request! (application method path &optional query-string)
  "Answer one request to APPLICATION and return the response, a list (STATUS
HEADERS BODY). METHOD is a keyword, PATH a string, QUERY-STRING a string or
NIL; anything else is a TYPE-ERROR. It is what the listener's handler calls,
on the request's thread, and a test may call it without a listener. Safe from
any thread and in every state of the application.

By CLASSIFY-REQUEST of METHOD and PATH:

- :HEALTH: LIVE-RESPONSE, always, in every state. It reads nothing but the
  arguments: it takes no lock of the application, asks no service and does
  not touch the gate, so it is answered while every admitted request is
  blocked and while a service's pool is saturated.
- :READY: READINESS-RESPONSE of APPLICATION-READINESS. It does not touch the
  gate and is never counted.
- :METHOD-NOT-ALLOWED and :NOT-FOUND: the response of that name. Not counted.
- :API: the request goes through the application's admission gate with
  CALL-WITH-ADMISSION, before anything else is looked at: before the route is
  looked up and before a service is touched. Refused, which is whenever the
  gate is closed (before APP-04, and from APP-09 or APP-10 on), or the count
  equals application.request.max-in-flight, or the application has no gate
  yet: UNAVAILABLE-RESPONSE. Admitted: FIND-ROUTE of the library for METHOD
  and PATH in the application's route table, and then RUN-REQUEST-STAGES with
  its answer, the route's operation stages (made by the handler factory at
  startup step 6), the request value, an empty request head and the
  application's stage functions, made for this request as closures: admission
  and transport pass, authentication refuses \"unauthorized\" (the deny-all
  authenticator: an operation that declares authentication :NONE never reaches
  it) and the rate limit passes. The request value is a fresh property list

    (:method METHOD :path PATH :query-string QUERY-STRING :cancelled? FUNCTION
     :path-parameters PARAMETERS)

  where FUNCTION, of no arguments, is true once the application has asked
  request work to stop (after APP-11; see STOP-APPLICATION!) and PARAMETERS is
  what FIND-ROUTE answered: a list of (NAME . VALUE) conses of strings, in
  the template's order. The handler is called as (HANDLER CONTEXT REQUEST
  INPUT), and CONTEXT and INPUT are NIL for the operations of today. What the
  stages answer:

  - :HANDLED: the handler's result is the response when it satisfies
    RESPONSE?; for a :HEAD request that found a GET route the response is
    the GET's status and headers with an empty body. Anything else gives
    FAILURE-RESPONSE and the event \"request_failed\" with the owning
    service's name (see MAKE-APPLICATION, ON-EVENT).
  - :REFUSED: REFUSAL-RESPONSE of the refusal: 404 for a path that is no
    route and 405 with Allow for a known path under another method, as the
    library says, and 401 for a refusal of authentication. These are interim
    answers with an empty body; WP12 replaces them with Problem Details
    bodies. A refusal whose code has no status gives the failure response.
  - A handler or a stage function that signals an ERROR gives
    FAILURE-RESPONSE and the same event. Nothing but ERROR is handled: a
    storage condition in a handler is not caught here (ADR 0015, \"Failing
    safely\").

  The request is released when the stages end or are unwound.

Before the application has a route table, that is before startup step 6,
every admitted path would be unknown; no request is admitted then."
  (check-type application application-runtime)
  (check-type method keyword)
  (check-type path string)
  (check-type query-string (or null string))
  (ecase (classify-request method path)
    (:health (live-response))
    (:ready (readiness-response (application-readiness application)))
    (:method-not-allowed (method-not-allowed-response))
    (:not-found (not-found-response))
    (:api (%handle-api! application method path query-string))))

(defun %handle-api! (application method path query-string)
  "The :API case of HANDLE-REQUEST!. The gate and the route table are read
under the record mutex, which is released before anything is called."
  (multiple-value-bind (gate table stages)
      (sb-thread:with-mutex ((application-runtime-record-mutex application))
        (values (application-runtime-gate application)
                (application-runtime-route-table application)
                (application-runtime-route-stages application)))
    (if (null gate)
        (unavailable-response)
        (call-with-admission
         gate
         (lambda () (%answer-admitted! application table stages method path query-string))
         #'unavailable-response))))

(defun request-body-limit-bytes ()
  "The most octets of a request body that the stages read: the one body limit of
the application. Interim: 0 until the body limit key and the body reader of
WP14, which no operation of today declares a use for."
  0)

(defun %request-application-stages (application request)
  "The application's four stage functions for REQUEST, as closures (ADR 0018):
admission and transport pass, authentication is the deny-all authenticator and
refuses \"unauthorized\", and the rate limit passes. The closures hold
APPLICATION and REQUEST for the stages that WP13 and WP14 build on them."
  (declare (ignorable application request))
  (make-application-stages
   :admit (lambda () (values :pass nil))
   :transport (lambda () (values :pass nil))
   :authenticate (lambda (route head)
                   (declare (ignore route head))
                   (values :refuse (make-refusal "unauthorized")))
   :rate-limit (lambda (context)
                 (declare (ignore context))
                 (values :pass nil))))

(defun %failed-request! (application owner)
  "Report the event \"request_failed\" for OWNER, a service's name or
\"application\", and answer FAILURE-RESPONSE."
  (%emit! application :error "request_failed" "service" owner)
  (failure-response))

(defun %run-stages! (application table stages method path query-string)
  "Take the request through FIND-ROUTE and RUN-REQUEST-STAGES. Three values:
the outcome, :HANDLED, :REPLAYED, :REFUSED or :FAILED (a handler or stage
function signalled an ERROR, or the stages were given no stages for a route),
the result or refusal, and the name of the service that owns the route, or
\"application\". Handles ERROR and nothing else."
  (multiple-value-bind (answer found parameters) (find-route table method path)
    (let* ((entry (and (eq answer :found) (gethash found stages)))
           (request (list :method method :path path :query-string query-string
                          :cancelled? (lambda ()
                                        (application-runtime-requests-cancelled? application))
                          :path-parameters (and (eq answer :found) parameters)))
           (owner (if entry (cdr entry) "application")))
      (multiple-value-bind (outcome value)
          (handler-case
              (run-request-stages (%request-application-stages application request)
                                  (make-request-head) answer
                                  :route (and (eq answer :found) found)
                                  :allow (and (eq answer :method-not-allowed) found)
                                  :request request
                                  :operation-stages (car entry)
                                  :max-body-bytes (request-body-limit-bytes)
                                  :read-chunk (constantly nil))
            (error () (values :failed nil)))
        (values outcome value owner)))))

(defun %answer-admitted! (application table stages method path query-string)
  "The response to the admitted request for METHOD and PATH: what the stages
make of it (see HANDLE-REQUEST!), 404 when TABLE is NIL, and 500 and the event
\"request_failed\" when a handler returns no response or a stage signals. The
caller holds no lock."
  (if (null table)
      (not-found-response)
      (multiple-value-bind (outcome value owner)
          (%run-stages! application table stages method path query-string)
        (ecase outcome
          ((:handled :replayed)
           (if (response? value)
               (if (eq method :head)
                   (list (first value) (second value) "")
                   value)
               (%failed-request! application owner)))
          (:refused (or (refusal-response value) (%failed-request! application owner)))
          (:failed (%failed-request! application owner))))))

(defun application-in-flight (application)
  "The number of /api requests APPLICATION has admitted and not yet released;
0 before it has a gate. Safe from any thread."
  (check-type application application-runtime)
  (let ((gate (%gate-of application)))
    (if gate (admission-in-flight gate) 0)))
