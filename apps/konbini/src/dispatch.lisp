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
  yet: UNAVAILABLE-RESPONSE. Admitted: the route of FIND-ROUTE for METHOD and
  PATH in the application's route table; NOT-FOUND-RESPONSE when there is
  none (the request was counted while that was found out). Otherwise the
  handler is called with one argument, the request, a fresh property list

    (:method METHOD :path PATH :query-string QUERY-STRING :cancelled? FUNCTION)

  where FUNCTION, of no arguments, is true once the application has asked
  request work to stop (after APP-11; see STOP-APPLICATION!). What the
  handler returns is the response, when it satisfies RESPONSE?. A handler
  that signals an ERROR, or returns something else, gives FAILURE-RESPONSE,
  and the event \"request_failed\" is reported with the owning service's name
  (see MAKE-APPLICATION, ON-EVENT). Nothing but ERROR is handled: a storage
  condition in a handler is not caught here (ADR 0015, \"Failing safely\").
  The request is released when the handler returns or is unwound.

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
  (multiple-value-bind (gate table)
      (sb-thread:with-mutex ((application-runtime-record-mutex application))
        (values (application-runtime-gate application)
                (application-runtime-route-table application)))
    (if (null gate)
        (unavailable-response)
        (call-with-admission
         gate
         (lambda () (%answer-admitted! application table method path query-string))
         #'unavailable-response))))

(defun %answer-admitted! (application table method path query-string)
  "The response to the admitted request for METHOD and PATH: 404 when TABLE has
no route, else what the route's handler returns when that is a response, else
500 and the event \"request_failed\". The caller holds no lock."
  (multiple-value-bind (handler owner)
      (if table (find-route table method path) (values nil nil))
    (if (null handler)
        (not-found-response)
        (let ((response (handler-case
                            (funcall handler
                                     (list :method method :path path :query-string query-string
                                           :cancelled? (lambda ()
                                                         (application-runtime-requests-cancelled?
                                                          application))))
                          (error () nil))))
          (cond ((response? response) response)
                (t (%emit! application :error "request_failed" "service" owner)
                   (failure-response)))))))

(defun application-in-flight (application)
  "The number of /api requests APPLICATION has admitted and not yet released;
0 before it has a gate. Safe from any thread."
  (check-type application application-runtime)
  (let ((gate (%gate-of application)))
    (if gate (admission-in-flight gate) 0)))
