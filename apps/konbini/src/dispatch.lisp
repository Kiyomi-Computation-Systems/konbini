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
                       :read-chunk (or (getf arrival :read-chunk) (constantly nil))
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
                        &key headers (peer-address "") server-status
                          (read-chunk (constantly nil)))
  "Answer one request to APPLICATION and return the response, a list (STATUS
HEADERS BODY). It is what the listener's handler calls, on the request's
thread, and a test may call it without a listener. Safe from any thread and in
every state of the application.

METHOD is a keyword. TARGET is the raw request target, undecoded, query and
all. HEADERS is an alist of (lowercase-name . value) strings as the server gave
them. PEER-ADDRESS is the address of the connection's other end. SERVER-STATUS
is 400, 431 or 500 when the server could not make a request of what it read and asks
for the answer in its place: TARGET and HEADERS are then only for the record.
READ-CHUNK gives the body as KONBINI.LIB.HTTP:READ-BODY-WITHIN asks: an octet
vector at each call, NIL at the end; it may signal REQUEST-BODY-UNREADABLE.
Anything else is a TYPE-ERROR.

The body is read through %GATHERED-READER: the library is given one piece, and
once the application has asked request work to stop no more is read and the
request is malformed_request.

One request identifier is made before anything else is looked at. Every
response carries it as X-Request-ID, and a Problem as its request_id and
instance. A client's own X-Request-ID never replaces it; when it passes
CLIENT-REQUEST-ID? it is recorded in the event \"client_request_id\".

In order:

- SERVER-STATUS: the Problem malformed_request (400), request_header_fields_too_large
  (431) or internal_error (500).
- PARSE-REQUEST-TARGET refuses the target, or DECLARED-LENGTH the
  Content-Length, or there is a Transfer-Encoding that is not \"chunked\": the
  Problem malformed_request.
- By CLASSIFY-REQUEST of METHOD and the decoded path:
  - :HEALTH: LIVE-RESPONSE, always, in every state. It takes no lock of the
    application, asks no service and does not touch the gate, so it is answered
    while every admitted request is blocked.
  - :READY: READINESS-RESPONSE of APPLICATION-READINESS, and when the degraded
    services have changed, the events of %REPORT-READINESS!. It does not
    touch the gate and is never counted.
  - :OPENAPI: the document composed at startup step 2 (OPENAPI-RESPONSE), in
    every state from then on, draining and stopped included; before that the
    Problem service_unavailable with Retry-After 1. It does not touch the gate
    and is never counted. It reads no file and composes nothing.
  - :HEAD of the three routes above: the status and headers of the GET, with
    no body.
  - :METHOD-NOT-ALLOWED (with Allow \"GET, HEAD\") and :NOT-FOUND: the Problem of
    that name. Not counted.
  - :API: the request goes through the application's admission gate with
    CALL-WITH-ADMISSION, before the route is looked up and before a service is
    touched. Refused, which is whenever the gate is closed (before APP-04, and
    from APP-09 or APP-10 on), or the count equals
    application.request.max-in-flight, or the application has no gate yet.
    Admitted or refused, the stages run in RUN-REQUEST-STAGES, in the
    library's order, with the application's stage functions made for this
    request as closures. Refused, the admission stage answers
    service_unavailable with Retry-After 1, and no route is looked up.
    Admitted: FIND-ROUTE of the library in the application's route table gives
    the library its answer; with a route go its operation stages (made by the
    handler factory at startup step 6), the request value of %MAKE-REQUEST, a
    head of the declared length, Content-Type, Accept, If-Match and
    Idempotency-Key, each with its lines joined by a comma, the limit
    application.request.max-body-bytes and READ-CHUNK. The application's
    stages are transport (%TRANSPORT-STAGE, ADR 0014, and for an unsafe operation that
    declares authentication :NONE the Origin), authentication
    (%AUTHENTICATION-STAGE: the authenticator, a service's when the profile has
    one, then the Origin of an unsafe request of a session, then the operation's
    principal and policy; an operation that declares authentication
    :NONE never reaches it; the library then holds an API token to the
    operation's rules for one, which may read the body) and the rate limit (%RATE-LIMIT-STAGE, ADR 0003).
    The handler is called as (HANDLER CONTEXT REQUEST INPUT), with the ticket of
    its budget besides when the operation declares one, then, for an operation that
    takes an idempotency key, what its gate passed or NIL for a request with no key,
    and last, when its stages
    ask for it, the private value of the authenticator; only the operations of the
    service that authenticates may ask. What the stages
    answer:

    - :HANDLED: a handler that answers a refusal is answered as :REFUSED is,
      but one whose status is 500 also gives the event \"request_failed\".
      Else HANDLER-RESPONSE of the handler's result for the operation's
      kind, and for an operation that declares authentication :REQUIRED,
      Cache-Control \"private, no-store\" when the handler set none (ADR 0003,
      \"Cache and privacy headers\"). For a :HEAD request that found a GET
      route, the GET's status and headers with an empty body; a Problem is
      returned whole, and the server sends none of its body. No response, a
      status outside 200 to 399 included, gives the Problem internal_error and
      the event \"request_failed\".
    - :REFUSED: the Problem of the refusal's code and issues, with its Allow
      and Retry-After as headers, and WWW-Authenticate with a 401. A body that
      cannot be read is malformed_request. A code the catalog lacks, or
      one that another service owns, gives the Problem internal_error and the
      event.
    - A handler or a stage function that signals an ERROR gives the generic
      500 Problem and the event, except a DATABASE-BUSY or a
      DATABASE-POOL-EXHAUSTED, which gives the Problem service_unavailable without
      Retry-After and the event \"request_busy\" (see %FAILED-REQUEST!). One of
      the service that authenticates is reported against that service and not the
      route's; when it cannot answer the Problem is service_unavailable
      (%FAILED-AUTHENTICATION!). Nothing but
      ERROR is handled: a storage condition in a handler is not caught here (ADR 0015, \"Failing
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
  (check-type server-status (or null (member 400 431 500)))
  (check-type read-chunk function)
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
                            server-status read-chunk))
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

(defun %failed-request! (application owner request-id &optional condition fields)
  "Report the event \"request_failed\" for OWNER, a service's name or
\"application\", and answer the generic 500 Problem, which says nothing of
CONDITION; the event holds its type, and FIELDS, more names and values of the event.

A CONDITION that is a DATABASE-BUSY or a DATABASE-POOL-EXHAUSTED is not a
failure of the request but a passing state of the database: a statement waited
out SQLite's busy timeout (Phase 2 decision 37), or no connection came free
within the checkout timeout (ADR 0016, ADR 0017). It is answered by the Problem
service_unavailable, without Retry-After since there is no estimate, and
reported by the event \"request_busy\" at :WARN, whose condition field says
which. A closed pool is a failure. This is the one place for every service."
  (let ((busy? (typep condition '(or konbini.lib.sqlite:database-busy
                                  konbini.lib.sqlite:database-pool-exhausted))))
    (apply #'%emit! application (if busy? :warn :error) (if busy? "request_busy" "request_failed")
           "service" owner "request_id" request-id
           (append (and condition (list "condition" (%condition-type condition))) fields))
    (cond (busy? (%problem-answer application request-id "service_unavailable"))
          (condition (problem-response (unexpected-condition-problem
                                        (%catalog-of application) condition request-id)))
          (t (problem-response (make-problem (%catalog-of application)
                                             "internal_error" request-id))))))

(defun %answer! (application request-id method target headers peer-address server-status
                 read-chunk)
  "Three values: the response without its X-Request-ID, and the operation
identifier and the service's name when a route was found. See HANDLE-REQUEST!."
  (if server-status
      (ecase server-status
        (400 (%problem-answer application request-id "malformed_request"))
        (431 (%problem-answer application request-id "request_header_fields_too_large"))
        (500 (%failed-request! application "application" request-id)))
      (multiple-value-bind (path query) (parse-request-target target)
        (multiple-value-bind (length length?) (declared-length headers)
          (if (or (null path) (not length?) (not (%transfer-coding-taken? headers)))
              (%problem-answer application request-id "malformed_request")
              (ecase (classify-request method path)
                (:health (%bodyless method (live-response)))
                (:ready (%bodyless method (%answer-readiness application)))
                (:openapi (%bodyless method (%answer-openapi application request-id headers)))
                (:method-not-allowed
                 (%problem-answer application request-id "method_not_allowed"
                                  :allow '(:get :head)))
                (:not-found (%problem-answer application request-id "not_found"))
                (:api (%handle-api! application
                                    (list :method method :path path :query query
                                          :query-string (request-query-string target)
                                          :headers headers :request-id request-id
                                          :peer-address peer-address
                                          :read-chunk read-chunk)
                                    length))))))))

(defun %bodyless (method response)
  "RESPONSE, of one of the application's own routes, as METHOD is answered it:
the same status and headers, and for :HEAD no body."
  (if (eq method :head)
      (destructuring-bind (status headers body) response
        (declare (ignore body))
        (list status headers ""))
      response))

(defun %reasons-text (reasons)
  "REASONS, the reasons of one degraded service, as the text of an event: their
names in one order, so that two sets of the same reasons are one text."
  (format nil "~{~A~^,~}"
          (sort (mapcar (lambda (reason) (string-downcase (symbol-name reason))) reasons)
                #'string<)))

(defun %report-readiness! (application asked degraded)
  "Report what has changed in the degraded services of APPLICATION, given the
answer DEGRADED of the probe numbered ASKED: an event \"readiness_degraded\" for
each service whose reasons are new or different, \"readiness_recovered\" for
each that has none left. An answer asked before the last one reported is
dropped: it is older news. The events are written under the report mutex, so
they are in the order of the changes; the record mutex is not held."
  (sb-thread:with-mutex ((application-runtime-readiness-mutex application))
    (when (> asked (application-runtime-readiness-reported application))
      (let ((before (application-runtime-readiness-reasons application))
            (now (mapcar (lambda (entry) (cons (car entry) (%reasons-text (cdr entry))))
                         degraded)))
        (dolist (entry (application-services application))
          (let* ((name (service-runtime-name entry))
                 (old (cdr (assoc name before :test #'string=)))
                 (new (cdr (assoc name now :test #'string=))))
            (cond ((and new (not (equal new old)))
                   (%emit! application :warn "readiness_degraded"
                           "service" name "reasons" new))
                  ((and old (not new))
                   (%emit! application :info "readiness_recovered"
                           "service" name)))))
        ;; after the events: what is kept is what has been reported
        (setf (application-runtime-readiness-reported application) asked
              (application-runtime-readiness-reasons application) now)))))

(defun %answer-readiness (application)
  "The :READY case of HANDLE-REQUEST!. The client is told no service name and no
reason: those go to the events, on a change only (%REPORT-READINESS!). An
answer that is not ready ends at the first service that is not, so it says
nothing about the others and reports no change."
  (let ((asked (1+ (sb-ext:atomic-incf (application-runtime-readiness-asked application)))))
    (multiple-value-bind (readiness degraded) (application-readiness application)
      (unless (eq readiness :not-ready)
        (%report-readiness! application asked degraded))
      (readiness-response readiness))))

(defun %answer-openapi (application request-id headers)
  "The :OPENAPI case of HANDLE-REQUEST!: the retained document
(OPENAPI-RESPONSE), or before it exists the Problem service_unavailable with
Retry-After 1. It never touches the gate."
  (let ((publication (sb-thread:with-mutex ((application-runtime-record-mutex application))
                       (application-runtime-publication application))))
    (if publication
        (openapi-response headers (publication-entity-tag publication)
                          (publication-octets publication))
        (%problem-answer application request-id "service_unavailable" :retry-after 1))))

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
    (flet ((refused () (%answer-unadmitted! application arrived length)))
      (if (null gate)
          (refused)
          (call-with-admission
           gate
           (lambda () (%answer-admitted! application table stages arrived length))
           #'refused)))))

(defun %answer-unadmitted! (application arrived length)
  "The values of %ANSWER! for a request the gate did not admit: the stages are
run with an admission function that refuses \"service_unavailable\", so a
full gate answers through the same Problem path as every refusal. The route is
never looked up, and no service is touched."
  (let ((request-id (getf arrived :request-id)))
    (multiple-value-bind (outcome refusal)
        (run-request-stages (%request-application-stages application '() nil)
                            (%request-head arrived length)
                            :not-found)
      (declare (ignore outcome))
      (values (%refusal-response application "application" request-id refusal) nil nil))))

(defun %request-head (arrived length)
  "The head of the request ARRIVED, whose declared length is LENGTH."
  (let ((headers (getf arrived :headers)))
    (make-request-head :content-length length
                       :content-type (header-value headers "content-type")
                       :accept (header-value headers "accept")
                       :if-match (header-value headers "if-match")
                       :idempotency-key (header-value headers "idempotency-key"))))

(defun %refusal-response (application owner request-id refusal)
  "The response of REFUSAL, a stage's or a handler's of OWNER, the name of the service
that provides the operation or \"application\": its Problem with its Allow and
Retry-After, or the generic 500 reported against OWNER when the catalog lacks its
code or the code is another service's (ADR 0003, \"Error catalog ownership\"), or its
extension members are not those the code declares (REFUSAL-MEMBER-FAULT). The event
then holds the code as problem_code, and as problem_fault which it was,
\"undeclared\", \"foreign\", \"undeclared_member\" or \"missing_member\"; the Problem's
texts and members are not in it."
  (let* ((catalog (%catalog-of application))
         (entry (find-catalog-entry catalog (refusal-code refusal)))
         (code-owner (and entry (entry-owner entry)))
         (fault (cond ((null entry) "undeclared")
                      ((and code-owner (string/= code-owner owner)) "foreign")
                      (t (ecase (refusal-member-fault entry refusal)
                           (:undeclared-member "undeclared_member")
                           (:missing-member "missing_member")
                           ((nil) nil))))))
    (if fault
        (%failed-request! application owner request-id nil
                          (list "problem_code" (refusal-code refusal) "problem_fault" fault))
        (problem-response (refusal-problem catalog refusal request-id)
                          :allow (refusal-allow refusal)
                          :retry-after (refusal-retry-after refusal)))))

(defun request-body-limit-bytes (application)
  "The most octets of a request body that the stages read: the one body limit of
the application, application.request.max-body-bytes (ADR 0003, \"Request
limits\")."
  (konbini.lib.config:config-value (application-runtime-configuration application)
                                   "application.request.max-body-bytes"))

(defun %withheld-header? (header)
  "True when HEADER, a (NAME . VALUE) of a request, is one no service is given: a
credential, the CSRF token that goes with a session, the idempotency key, which a
service is given by its gate's argument alone, once it is judged, a header in which a proxy
says who the client is (forwarded and x-forwarded-*, of which the application reads
x-forwarded-for and x-forwarded-proto), or x-real-ip. The proxy's are withheld so that a service takes the application's
answer. That is a convention that prevents mistakes and not a boundary: another
header that a proxy adds on its own reaches the handler, by decision."
  (let ((name (car header)))
    (or (member name '("authorization" "proxy-authorization" "cookie" "x-csrf-token" "forwarded"
                       "x-real-ip" "idempotency-key")
                :test #'string=)
        (alexandria:starts-with-subseq "x-forwarded-" name))))

(defun %make-request (application arrived path-parameters)
  "Two values: the request value that a service's functions are given, and the
same with every header and :PEER-ADDRESS, which only the application's own stage
functions, transport and authentication, are given. The request value is made here and
nowhere else. It is plain data, a fresh property list that a provider reads
with GETF and ASSOC and that needs no symbol of the application:

  (:method KEYWORD :path STRING :path-parameters ALIST :query ALIST
   :query-string STRING-OR-NIL :headers ALIST :request-id STRING :cancelled? FUNCTION)

- :METHOD: the request's method, :HEAD included.
- :PATH: the path, percent-decoded once.
- :PATH-PARAMETERS: (NAME . VALUE) strings, in the template's order.
- :QUERY: (NAME . VALUE) strings, decoded, in order of appearance; a repeated
  name is there each time.
- :QUERY-STRING: the query as it was sent, not decoded, or NIL when the target
  has no question mark: for the digest of a request that carries an
  idempotency key (ADR 0003, \"Idempotency and retries\").
- :HEADERS: (NAME . VALUE) strings, the name in lowercase, as the server gave
  them: it joins with a comma the lines of most names it knows, and leaves the
  lines of another name apart. A service's functions are not given
  authorization, proxy-authorization, cookie, x-csrf-token, idempotency-key, which the
  gate of an operation that takes one is given as an argument, forwarded, x-real-ip
  or any name that begins x-forwarded- (%WITHHELD-HEADER?).
- :REQUEST-ID: the request identifier.
- :CANCELLED?: a function of no arguments, true once the application has asked
  request work to stop (after APP-11; see STOP-APPLICATION!).

The application puts no address in it (the owner's decision, MD-LIF-98), and
withholds the forwarding headers, those it reads to decide one among them, and
x-real-ip; another header that a
proxy adds on its own is among :HEADERS. The client address that the transport
stage decided is given to the authenticator
(%AUTHENTICATION-STAGE) and to the budget admission of an operation that declares
a :BUDGET (KONBINI.LIB.HTTP:MAKE-OPERATION-STAGES), and to no handler. The
address of the connection's other end is that same address when no trusted proxy
is configured, so a service is not given it either: in the second value alone it
is :PEER-ADDRESS, never a forwarded one."
  (destructuring-bind (&key method path query query-string headers request-id peer-address
                       &allow-other-keys)
      arrived
    (flet ((request-value (headers)
             (list :method method
                   :path path
                   :path-parameters path-parameters
                   :query query
                   :query-string query-string
                   :headers headers
                   :request-id request-id
                   :cancelled? (lambda ()
                                 (application-runtime-requests-cancelled? application)))))
      (values (request-value (remove-if #'%withheld-header? headers))
              (list* :peer-address peer-address (request-value headers))))))

(defun %transfer-coding-taken? (headers)
  "True when HEADERS name no transfer coding, or \"chunked\" and no other, in
any case, with white space around it. The one coding the application reads."
  (let ((value (header-value headers "transfer-encoding")))
    (or (null value)
        (string-equal "chunked" (string-trim '(#\Space #\Tab) value)))))

(defun %public-origin (application)
  "The one origin that a browser's unsafe request may name (ADR 0014)."
  (konbini.lib.config:config-value (application-runtime-configuration application)
                                   "application.public-origin"))

(defun %report-origin! (application request owner fault)
  "Report the event \"origin_refused\" for REQUEST, to an operation of the service OWNER, with
FAULT, why: never the header's value."
  (%emit! application :warn "origin_refused" "service" owner
          "request_id" (getf request :request-id) "reason" fault))

(defun %anonymous-origin-fault! (application request owner route)
  "ANONYMOUS-ORIGIN-FAULT of REQUEST, reported, when ROUTE, an operation of the service OWNER,
declares no authentication; else NIL, since %AUTHENTICATION-STAGE looks at the Origin then."
  (when (eq :none (operation-authentication (route-operation route)))
    (let ((fault (anonymous-origin-fault (getf request :method)
                                         (header-value (getf request :headers) "origin")
                                         (%public-origin application))))
      (when fault
        (%report-origin! application request owner fault))
      fault)))

(defun %transport-stage (application request owner route)
  "The transport stage (ADR 0014) for REQUEST, the request value with every
header (see %MAKE-REQUEST), at ROUTE, an operation of the service OWNER, or NIL when no
operation was found. In this order:

1. the refusal of TRANSPORT-DECISION: \"malformed_request\" or \"insecure_transport\";
2. for an operation that declares no authentication, the Origin of an unsafe request
   (%ANONYMOUS-ORIGIN-FAULT!; Phase 3 plan, decision 23): \"forbidden\".

It is the only application's stage that such an operation reaches once it is admitted. So this
403 comes before the framing (413, 415, 406), the body (400, 422) and the budget (429): a refused
request has had none of its body read and counts as no attempt. The Origin of a session comes
after the framing and the credential (413, 415, 406, 401, then 403).

A pass has as its value the client address it found, a
string in canonical form, or NIL when there is none. The request stages hand
that value to %AUTHENTICATION-STAGE and to an operation's budget admission. The
scheme is not kept: no later stage of
today reads it."
  (let ((headers (getf request :headers)))
    (multiple-value-bind (decision answer)
        (transport-decision (application-runtime-trusted-addresses application)
                            (application-runtime-allow-insecure? application)
                            (getf request :peer-address)
                            (header-value headers "x-forwarded-for")
                            (header-value headers "x-forwarded-proto")
                            (getf request :path))
      (ecase decision
        (:pass (if (and route (%anonymous-origin-fault! application request owner route))
                   (values :refuse (make-refusal "forbidden"))
                   (values :pass answer)))
        (:refuse (values :refuse (make-refusal answer)))))))

(defun %service-running? (application name)
  "True when the service NAME of APPLICATION is :RUNNING."
  (sb-thread:with-mutex ((application-runtime-record-mutex application))
    (let ((entry (find name (application-runtime-registry application)
                       :key #'service-runtime-name :test #'string=)))
      (and entry (eq :running (service-runtime-state entry))))))

(defun %ask-service (application name credentials)
  "The three values of the authenticator of the service NAME for CREDENTIALS
\(%CREDENTIALS). When it gives no answer: AUTHENTICATION-FAILED, which names the
service,

- :NOT-RUNNING when the service has not started yet, or is not :RUNNING, before
  the call or once the call has signalled an ERROR: a pool closed under a
  request by the shutdown is no fault;
- :UNAVAILABLE when it signalled one of the conditions of a database that cannot be
  asked now: the credential may be good (MD-LIF-100);
- :FAILED for any other ERROR, and for an answer outside the protocol
  \(%AUTHENTICATION-ANSWER?).

Nothing but ERROR is handled."
  (let ((function (sb-thread:with-mutex ((application-runtime-record-mutex application))
                    (application-runtime-service-authenticator application))))
    (flet ((failed (reason &optional cause)
             (error 'authentication-failed :service name :reason reason :cause cause)))
      (unless (and function (%service-running? application name))
        (failed :not-running))
      (multiple-value-bind (outcome value private)
          (handler-case (funcall function credentials)
            (error (condition)
              (failed (cond ((not (%service-running? application name)) :not-running)
                            ((typep condition
                                    '(or konbini.lib.sqlite:database-busy
                                      konbini.lib.sqlite:database-pool-exhausted
                                      konbini.lib.sqlite:database-pool-closed
                                      konbini.lib.sqlite:database-unavailable
                                      konbini.lib.sqlite:database-statement-failed))
                             :unavailable)
                            (t :failed))
                      condition)))
        (unless (%authentication-answer? outcome value (getf credentials :request-id))
          (failed :failed (make-condition 'stage-protocol-violated :stage :authentication)))
        (values outcome value private)))))

(defun %authenticate (application request route head client-address)
  "Ask the authenticator of APPLICATION (see authentication.lisp) about REQUEST,
the request value with every header, at ROUTE. Its three values."
  (let ((given (application-runtime-authenticator application))
        (service (%authenticating-service application))
        (whole (list* :client-address client-address request)))
    (cond (given (funcall given route head whole))
          (service (%ask-service application service (%credentials request client-address)))
          (t (deny-all-authenticator route head whole)))))

(defun %authenticating-service (application)
  "The name of the enabled service that authenticates, or NIL."
  (sb-thread:with-mutex ((application-runtime-record-mutex application))
    (application-runtime-authenticating-service application)))

(defun %authentication-stage (application request owner route head client-address)
  "Stage 1 (ADR 0018) for REQUEST, the request value with every header, at
ROUTE, an operation of the service OWNER. In this order:

1. the authenticator (%AUTHENTICATE), which holds the credential and, for a
   session on an unsafe method, its CSRF token;
2. the Origin of the request (ORIGIN-FAULT), after any authenticator, a test's
   too: \"forbidden\", and the event \"origin_refused\" with OWNER and why, never the
   header's value;
3. for the context passed, the kind of principal and the policy the operation of
   ROUTE declares: a context they do not allow is refused \"forbidden\" (ADR 0014,
   \"Where the check runs\": before the validator, the body and every lookup).

The rules of the operation's :TOKEN-REFUSED-WHEN, which look at the path and the
body, are evaluated after it by RUN-REQUEST-STAGES.

The third value is the private value of the authenticator, NIL unless OWNER is the
service that authenticates (MD-LIF-85). An operation of another service that asks
for it has refused the start already (%CHECK-PRIVATE-VALUE)."
  (multiple-value-bind (outcome value private)
      (%authenticate application request route head client-address)
    (if (not (eq outcome :pass))
        (values outcome value)
        (let ((fault (origin-fault (getf request :method)
                                   (context-principal-kind value)
                                   (header-value (getf request :headers) "origin")
                                   (%public-origin application))))
          (when fault
            (%report-origin! application request owner fault))
          (if (or fault (not (operation-allows? (route-operation route) value)))
              (values :refuse (make-refusal "forbidden"))
              (values :pass value
                      (and (equal owner (%authenticating-service application))
                           private)))))))

(defun %rate-limit-stage (application context)
  "The rate limit stage for CONTEXT, the request context authentication gave:
count the request against its subject, or refuse \"rate_limited\" with the
seconds left of the subject's window."
  (let ((retry-after (take-rate-slot! (application-runtime-rate-limiter application)
                                      (context-subject-id context)
                                      (%now application))))
    (if retry-after
        (values :refuse (make-refusal "rate_limited" :retry-after retry-after))
        (values :pass nil))))

(defun %request-application-stages (application request admitted? &optional owner route)
  "The application's four stage functions for REQUEST, as closures (ADR 0018):
REQUEST being the request value with every header (see %MAKE-REQUEST), ROUTE that of the
operation it asks for and OWNER the name of the service whose it is, or both NIL:
admission passes when ADMITTED? and else refuses \"service_unavailable\" with
Retry-After 1, transport is %TRANSPORT-STAGE, authentication is
%AUTHENTICATION-STAGE, and the rate limit is %RATE-LIMIT-STAGE. The
closures hold APPLICATION and REQUEST."
  (make-application-stages
   :admit (lambda ()
            (if admitted?
                (values :pass nil)
                (values :refuse (make-refusal "service_unavailable" :retry-after 1))))
   :transport (lambda () (%transport-stage application request owner route))
   :authenticate (lambda (route head client-address)
                   (%authentication-stage application request owner route head
                                          client-address))
   :rate-limit (lambda (context) (%rate-limit-stage application context))))

(defun %run-stages! (application table stages arrived length)
  "Take the request through FIND-ROUTE and RUN-REQUEST-STAGES. Four values:
the outcome, :HANDLED, :REPLAYED, :REFUSED or :FAILED (a handler or stage
function signalled an ERROR, or the stages were given no stages for a route);
the result, refusal or condition; the ROUTE, or NIL; and the name of the
service that owns it, or NIL. Handles ERROR and nothing else."
  (destructuring-bind (&key method path &allow-other-keys) arrived
    (multiple-value-bind (answer found parameters) (find-route table method path)
      (let* ((route (and (eq answer :found) found))
             (entry (and route (gethash route stages))))
        (multiple-value-bind (request whole-request)
            (%make-request application arrived (and route parameters))
          (multiple-value-bind (outcome value)
              (handler-case
                  (run-request-stages (%request-application-stages application whole-request t
                                                                   (cdr entry) route)
                                      (%request-head arrived length)
                                      answer
                                      :route route
                                      :allow (and (eq answer :method-not-allowed) found)
                                      :request request
                                      :operation-stages (car entry)
                                      :max-body-bytes (request-body-limit-bytes application)
                                      :read-chunk (%gathered-reader
                                                   (getf arrived :read-chunk)
                                                   (request-body-limit-bytes application)
                                                   (lambda ()
                                                     (application-runtime-requests-cancelled?
                                                      application))))
                (request-body-unreadable ()
                  (values :refused (make-refusal "malformed_request")))
                (error (condition) (values :failed condition)))
            (values outcome value route (cdr entry))))))))

(defun %handler-refusal-response (application owner request-id refusal)
  "The response of REFUSAL, one a handler of OWNER answered: that of
%REFUSAL-RESPONSE, except that a Problem of status 500 is a fault of the
service, answered and reported by %FAILED-REQUEST!."
  (let ((entry (find-catalog-entry (%catalog-of application) (refusal-code refusal))))
    (if (and entry (= 500 (entry-status entry)))
        (%failed-request! application owner request-id)
        (%refusal-response application owner request-id refusal))))

(defun %handled-response (application owner request-id method route value)
  "The response of VALUE, what the handler of ROUTE's operation answered for OWNER to a
request of METHOD: its Problem when it is a refusal; else the response
HANDLER-RESPONSE makes of it, private to the subject for an authenticated
operation and with no body for :HEAD, or the generic 500 when it makes none."
  (if (refusal? value)
      (%handler-refusal-response application owner request-id value)
      (let ((response (handler-response value (operation-kind (route-operation route)))))
        (if (null response)
            (%failed-request! application owner request-id)
            (destructuring-bind (status headers body)
                (if (eq :required (operation-authentication (route-operation route)))
                    (%private response)
                    response)
              (list status headers (if (eq method :head) "" body)))))))

(defun %private (response)
  "RESPONSE with Cache-Control \"private, no-store\" when it names none: the
default of an authenticated answer (ADR 0003, \"Cache and privacy headers\")."
  (destructuring-bind (status headers body) response
    (if (getf headers :cache-control)
        response
        (list status (list* :cache-control "private, no-store" headers) body))))

(defun %failed-authentication! (application request-id failure)
  "The response and the event of FAILURE, an AUTHENTICATION-FAILED, reported
against the service that authenticates. :FAILED, a busy database and an exhausted
pool are %FAILED-REQUEST!'s, 500 and 503. Any other :UNAVAILABLE and :NOT-RUNNING
are the Problem service_unavailable, without Retry-After since there is no
estimate (ADR 0003), and the event \"authentication_unavailable\": at :ERROR when
the service runs and its database cannot be used, else at :WARN."
  (let ((service (authentication-failed-service failure))
        (reason (authentication-failed-reason failure))
        (cause (authentication-failed-cause failure)))
    (if (or (eq :failed reason)
            (and (eq :unavailable reason)
                 (typep cause '(or konbini.lib.sqlite:database-busy
                                konbini.lib.sqlite:database-pool-exhausted))))
        (%failed-request! application service request-id cause)
        (progn
          (apply #'%emit! application (if (eq :unavailable reason) :error :warn)
                 "authentication_unavailable" "service" service "request_id" request-id
                 (and cause (list "condition" (%condition-type cause))))
          (%problem-answer application request-id "service_unavailable")))))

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
                      (%handled-response application owner request-id method route value))
                     (:refused
                      (%refusal-response application owner request-id value))
                     (:failed
                      (if (typep value 'authentication-failed)
                          (%failed-authentication! application request-id value)
                          (%failed-request! application owner request-id value))))))
            (values response (and operation (operation-id operation)) service))))))

(defun application-in-flight (application)
  "The number of /api requests APPLICATION has admitted and not yet released;
0 before it has a gate. Safe from any thread."
  (check-type application application-runtime)
  (let ((gate (%gate-of application)))
    (if gate (admission-in-flight gate) 0)))
