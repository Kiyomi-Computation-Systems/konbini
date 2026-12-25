;;;; The application's request boundary and handler: what the listener calls
;;;; for every request (ADR 0007, "Request admission and bounded shutdown"; ADR
;;;; 0003, "Request identifier" and "Problem Details"). Shell code. The
;;;; decisions are in target.lisp and http.lisp, the gate in admission.lisp.

(in-package #:konbini.app)

(defun handle-arrival! (application arrival)
  "Take what the listener hands over, ARRIVAL, a property list as
START-LISTENER! describes: a request, answered by HANDLE-REQUEST!, or a
:NOTICE, reported as an event."
  (check-type application application-runtime)
  (check-type arrival list)
  (if (getf arrival :notice)
      (%note-server! application arrival)
      (handle-request! application (getf arrival :method) (getf arrival :target)
                       :headers (getf arrival :headers)
                       :peer-address (getf arrival :peer-address)
                       :server-status (getf arrival :server-status))))

(defun %condition-type (condition)
  "The name of CONDITION's type, which says nothing of what it holds."
  (symbol-name (class-name (class-of condition))))

(defun %note-server! (application arrival)
  "Report a notice of the listener: the server's warning, a response that
could not be written, or an answer in the server's place that failed. Only the
code, the condition's type and the request identifier: never text of the
condition, which can hold text of the request."
  (ematch arrival
    ((trivia:plist :notice code :condition condition :request-id request-id)
     (apply #'%emit! application
            (cond ((string= code "server_warning") :warn)
                  ((string= code "server_answer_failed") :error)
                  (t :info))
            code
            "condition" condition
            (and request-id (list "request_id" request-id))))))

(defun %new-request-id (application)
  "A UUIDv7 of APPLICATION's wall clock and random source."
  (konbini.lib.uuidv7:make-uuidv7
   (funcall (application-runtime-wall-clock application))
   (funcall (application-runtime-random-octets application)
            konbini.lib.uuidv7:+uuidv7-random-octet-count+)))

(defun handle-request! (application method target
                        &key headers (peer-address "") server-status)
  "Answer one request to APPLICATION and return the response, a list (STATUS
HEADERS BODY). It is what the listener's handler calls, on the request's
thread, and a test may call it without a listener. Safe from any thread and in
every state of the application.

METHOD is a keyword. TARGET is the raw request target, undecoded, query and
all. HEADERS is an alist of (lowercase-name . value) strings as the server gave
them. SERVER-STATUS is 400 or 500 when the server could not make a request of
what it read and asks for the answer in its place: TARGET and HEADERS are then
only for the record. Anything else is a TYPE-ERROR.

One request identifier is made before anything else is looked at. Every
response carries it as X-Request-ID, and a Problem as its request_id and
instance. A client's own X-Request-ID never replaces it; when it passes
CLIENT-REQUEST-ID? it is recorded in the event \"client_request_id\".

In order:

- SERVER-STATUS: the Problem malformed_request (400) or internal_error (500).
- PARSE-REQUEST-TARGET refuses the target, or DECLARED-LENGTH the
  Content-Length: the Problem malformed_request.
- By CLASSIFY-REQUEST of METHOD and the decoded path:
  - :HEALTH: LIVE-RESPONSE, always, in every state. It takes no lock of the
    application, asks no service and does not touch the gate, so it is answered
    while every admitted request is blocked.
  - :READY: READINESS-RESPONSE of APPLICATION-READINESS. It does not touch the
    gate and is never counted.
  - :METHOD-NOT-ALLOWED (with Allow \"GET\") and :NOT-FOUND: the Problem of
    that name. Not counted.
  - :API: the request goes through the application's admission gate with
    CALL-WITH-ADMISSION, before the route is looked up and before a service is
    touched. Refused, which is whenever the gate is closed (before APP-04, and
    from APP-09 or APP-10 on), or the count equals
    application.request.max-in-flight, or the application has no gate yet:
    UNAVAILABLE-RESPONSE. Admitted: FIND-ROUTE of the library in the
    application's route table, then RUN-REQUEST-STAGES with its answer, the
    route's operation stages (made by the handler factory at startup step 6),
    the request value of %MAKE-REQUEST, a head of the declared length,
    Content-Type, Accept and If-Match, and the application's stage functions,
    made for this request as closures: admission and transport pass,
    authentication refuses \"unauthorized\" (the deny-all authenticator: an
    operation that declares authentication :NONE never reaches it) and the rate
    limit passes. The handler is called as (HANDLER CONTEXT REQUEST INPUT), and
    CONTEXT and INPUT are NIL for the operations of today. What the stages
    answer:

    - :HANDLED: HANDLER-RESPONSE of the handler's result for the operation's
      kind; for a :HEAD request that found a GET route, the GET's status and
      headers with an empty body. No response gives the Problem internal_error
      and the event \"request_failed\".
    - :REFUSED: the Problem of the refusal's code and issues, with its Allow
      and Retry-After as headers. A code the catalog lacks gives the Problem
      internal_error and the event.
    - A handler or a stage function that signals an ERROR gives the generic
      500 Problem and the event. Nothing but ERROR is handled: a storage
      condition in a handler is not caught here (ADR 0015, \"Failing
      safely\"), and no response or event follows.

    The request is released when the stages end or are unwound.

Each response is followed by one event \"request_completed\" with the fields
\"request_id\", \"method\", \"status\", \"operation\" and \"service\" when a route was
found, and \"duration_ms\": never a path, a query or a header value.

Before the application has a route table, that is before startup step 6,
every admitted path would be unknown; no request is admitted then."
  (check-type application application-runtime)
  (check-type method keyword)
  (check-type target string)
  (check-type headers list)
  (check-type peer-address string)
  (check-type server-status (or null (member 400 500)))
  (let ((began (%now application)))
    (multiple-value-bind (request-id failure)
        (handler-case (%new-request-id application)
          (error (condition) (values nil condition)))
      (if (null request-id)
        (progn (%emit! application :error "request_failed" "service" "application"
                       "condition" (%condition-type failure))
               (list 500 (list :cache-control "no-store") ""))
        (multiple-value-bind (response operation service)
            (handler-case
                (progn
                  (%record-client-id! application headers request-id)
                  (%answer! application request-id method target headers peer-address
                            server-status))
              (error (condition)
                (%failed-request! application "application" request-id condition)))
          (destructuring-bind (status response-headers body) response
            (apply #'%emit! application :info "request_completed"
                   "request_id" request-id
                   "method" (symbol-name method)
                   "status" status
                   (append (and operation (list "operation" operation))
                           (and service (list "service" service))
                           (list "duration_ms" (max 0 (- (%now application) began)))))
            (list status
                  (list* :x-request-id request-id
                         (%without-header response-headers :x-request-id))
                  body)))))))

(defun %record-client-id! (application headers request-id)
  "Record a client's own X-Request-ID apart, when it passes the check."
  (let ((client (header-value headers "x-request-id")))
    (when (client-request-id? client)
      (%emit! application :info "client_request_id"
              "request_id" request-id "client_request_id" client))))

(defun %catalog-of (application)
  "The problem catalog of APPLICATION: the one read at startup step 2, or
before that the application's own."
  (or (application-runtime-catalog application)
      (values (read-application-catalog (application-problems)))))

(defun %problem-answer (application request-id code &rest keys &key allow retry-after)
  "The response of the Problem CODE for REQUEST-ID (see PROBLEM-RESPONSE)."
  (declare (ignore allow retry-after))
  (apply #'problem-response
         (make-problem (%catalog-of application) code request-id)
         keys))

(defun %failed-request! (application owner request-id &optional condition)
  "Report the event \"request_failed\" for OWNER, a service's name or
\"application\", and answer the generic 500 Problem, which says nothing of
CONDITION; the event holds its type."
  (apply #'%emit! application :error "request_failed" "service" owner "request_id" request-id
         (and condition (list "condition" (%condition-type condition))))
  (let ((catalog (%catalog-of application)))
    (problem-response (if condition
                          (unexpected-condition-problem catalog condition request-id)
                          (make-problem catalog "internal_error" request-id)))))

(defun %answer! (application request-id method target headers peer-address server-status)
  "Three values: the response without its X-Request-ID, and the operation
identifier and the service's name when a route was found. See HANDLE-REQUEST!."
  (if server-status
      (if (= server-status 400)
          (%problem-answer application request-id "malformed_request")
          (%failed-request! application "application" request-id))
      (multiple-value-bind (path query) (parse-request-target target)
        (multiple-value-bind (length length?) (declared-length headers)
          (if (or (null path) (not length?))
              (%problem-answer application request-id "malformed_request")
              (ecase (classify-request method path)
                (:health (live-response))
                (:ready (readiness-response (application-readiness application)))
                (:method-not-allowed
                 (%problem-answer application request-id "method_not_allowed" :allow '(:get)))
                (:not-found (%problem-answer application request-id "not_found"))
                (:api (%handle-api! application
                                    (list :method method :path path :query query
                                          :headers headers :request-id request-id
                                          :peer-address peer-address)
                                    length))))))))

(defun %handle-api! (application arrived length)
  "The :API case of HANDLE-REQUEST!, for ARRIVED, a property list of what is
known of the request, and LENGTH, its declared length. The gate and the route
table are read under the record mutex, which is released before anything is
called. The values of %ANSWER!."
  (multiple-value-bind (gate table stages)
      (sb-thread:with-mutex ((application-runtime-record-mutex application))
        (values (application-runtime-gate application)
                (application-runtime-route-table application)
                (application-runtime-route-stages application)))
    (if (null gate)
        (unavailable-response)
        (call-with-admission
         gate
         (lambda () (%answer-admitted! application table stages arrived length))
         #'unavailable-response))))

(defun request-body-limit-bytes ()
  "The most octets of a request body that the stages read: the one body limit of
the application. Interim: 0 until the body limit key and the body reader of
WP14, which no operation of today declares a use for."
  0)

(defun %make-request (application arrived path-parameters)
  "The request value, the one thing of a request that a service's functions are
given. It is made here and nowhere else. It is plain data, a fresh property
list that a provider reads with GETF and ASSOC and that needs no symbol of the
application:

  (:method KEYWORD :path STRING :path-parameters ALIST :query ALIST
   :headers ALIST :request-id STRING :peer-address STRING
   :cancelled? FUNCTION)

- :METHOD: the request's method, :HEAD included.
- :PATH: the path, percent-decoded once.
- :PATH-PARAMETERS: (NAME . VALUE) strings, in the template's order.
- :QUERY: (NAME . VALUE) strings, decoded, in order of appearance; a repeated
  name is there each time.
- :HEADERS: (NAME . VALUE) strings, the name in lowercase, as the server gave
  them: it joins with a comma the lines of most names it knows, and leaves the
  lines of another name apart.
- :REQUEST-ID: the request identifier.
- :PEER-ADDRESS: the address of the connection's other end, never a forwarded
  one.
- :CANCELLED?: a function of no arguments, true once the application has asked
  request work to stop (after APP-11; see STOP-APPLICATION!)."
  (destructuring-bind (&key method path query headers request-id peer-address) arrived
    (list :method method
          :path path
          :path-parameters path-parameters
          :query query
          :headers headers
          :request-id request-id
          :peer-address peer-address
          :cancelled? (lambda () (application-runtime-requests-cancelled? application)))))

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

(defun %run-stages! (application table stages arrived length)
  "Take the request through FIND-ROUTE and RUN-REQUEST-STAGES. Four values:
the outcome, :HANDLED, :REPLAYED, :REFUSED or :FAILED (a handler or stage
function signalled an ERROR, or the stages were given no stages for a route);
the result, refusal or condition; the ROUTE, or NIL; and the name of the
service that owns it, or NIL. Handles ERROR and nothing else."
  (destructuring-bind (&key method path headers &allow-other-keys) arrived
    (multiple-value-bind (answer found parameters) (find-route table method path)
      (let* ((route (and (eq answer :found) found))
             (entry (and route (gethash route stages)))
             (request (%make-request application arrived (and route parameters))))
        (multiple-value-bind (outcome value)
            (handler-case
                (run-request-stages (%request-application-stages application request)
                                    (make-request-head
                                     :content-length length
                                     :content-type (header-value headers "content-type")
                                     :accept (header-value headers "accept")
                                     :if-match (header-value headers "if-match"))
                                    answer
                                    :route route
                                    :allow (and (eq answer :method-not-allowed) found)
                                    :request request
                                    :operation-stages (car entry)
                                    :max-body-bytes (request-body-limit-bytes)
                                    :read-chunk (constantly nil))
              (error (condition) (values :failed condition)))
          (values outcome value route (cdr entry)))))))

(defun %answer-admitted! (application table stages arrived length)
  "The values of %ANSWER! for an admitted request: what the stages make of it
(see HANDLE-REQUEST!), and not_found when TABLE is NIL. The caller holds no
lock."
  (let ((method (getf arrived :method))
        (request-id (getf arrived :request-id)))
    (if (null table)
        (%problem-answer application request-id "not_found")
        (multiple-value-bind (outcome value route service)
            (%run-stages! application table stages arrived length)
          (let* ((operation (and route (route-operation route)))
                 (owner (or service "application"))
                 (response
                   (ecase outcome
                     ((:handled :replayed)
                      (let ((response (handler-response value (operation-kind operation))))
                        (cond ((null response)
                               (%failed-request! application owner request-id))
                              ((eq method :head)
                               (list (first response) (second response) ""))
                              (t response))))
                     (:refused
                      (if (find-catalog-entry (%catalog-of application) (refusal-code value))
                          (problem-response
                           (refusal-problem (%catalog-of application) value request-id)
                           :allow (refusal-allow value)
                           :retry-after (refusal-retry-after value))
                          (%failed-request! application owner request-id)))
                     (:failed
                      (%failed-request! application owner request-id value)))))
            (values response (and operation (operation-id operation)) service))))))

(defun application-in-flight (application)
  "The number of /api requests APPLICATION has admitted and not yet released;
0 before it has a gate. Safe from any thread."
  (check-type application application-runtime)
  (let ((gate (%gate-of application)))
    (if gate (admission-in-flight gate) 0)))
