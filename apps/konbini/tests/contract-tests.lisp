;;;; The HTTP contract suite (ADR 0008 AC 10 and 12; ADR 0003, "Contract
;;;; coverage"; Phase 2 plan, WP20): the real spine application on a real
;;;; listener, each answer held to the composed document, and at the end the
;;;; ledger of what was observed against what the document says can be.
;;;;
;;;; The requests to the three operations that end the process when their
;;;; handler runs (exhaust, exhaustHeap, exhaustHeapSlowly) are all refused
;;;; before the handler. A change that lets one through ends the test image.

(in-package #:konbini.app.tests)

(alexandria:define-constant +ct-ledger-exemptions+ '()
  :test #'equal
  :documentation "The documented (OPERATION-ID STATUS CONTENT-TYPE REASON) no
test can honestly produce (decision 27). None: every documented refusal is made
before a handler runs or by the fixtures' own keys.")

(alexandria:define-constant +ct-echo-operations+
    '((:get "/ping" "ping") (:get "/hold" "hold") (:get "/exhaust" "exhaust")
      (:get "/exhaust-heap" "exhaustHeap") (:get "/exhaust-heap-slowly" "exhaustHeapSlowly")
      (:get "/spawn-error" "spawnError") (:get "/collect" "collect")
      (:post "/submit" "submit") (:post "/private" "private"))
  :test #'equal
  :documentation "(METHOD PATH NAME) of each operation of spine-echo.")

(defun ct-operations ()
  "(METHOD TARGET OPERATION-ID) of each operation of the two fixtures."
  (append (mapcar (lambda (entry)
                    (destructuring-bind (method path name) entry
                      (list method (concatenate 'string "/api/v1/spine-echo" path)
                            (concatenate 'string "spine-echo." name))))
                  +ct-echo-operations+)
          (list (list :get "/api/v1/spine-store/hold-connection" "spine-store.holdConnection")
                (list :get "/api/v1/spine-store/arm-worker-fault" "spine-store.armWorkerFault"))))

(alexandria:define-constant +ct-json+ "{\"message\":\"hello\"}" :test #'string=)

(defun ct-post-headers (&rest extra)
  (append (list (cons "Content-Type" "application/json")) extra))

(defun ct-authorization ()
  (cons "Authorization" (st-bearer +fixture-subject-id+)))

(defun ct-request-of (method &key (authorize? t))
  "The headers and body of a good request of METHOD, as two values."
  (if (eq method :post)
      (values (if authorize? (ct-post-headers (ct-authorization)) (ct-post-headers)) +ct-json+)
      (values '() nil)))

(defun ct-call-with-application (path pairs function)
  "Call FUNCTION with a started spine application on PATH with a real listener
and its port, the configuration PAIRS set besides; stop it afterwards."
  (spine-migrate! path)
  (let* ((port (hc-free-port))
         (application
           (make-application
            (konbini.app.spine:make-spine-profile)
            (apply #'spine-configuration path
                   (cons "application.listener.port" (princ-to-string port))
                   pairs)
            :authenticator #'st-authenticate
            :listen-function (ct-listen-function))))
    (unwind-protect
         (progn
           (is eq :running (start-application! application))
           (funcall function application port))
      (konbini.service.spine-echo:release-held-requests!
       (spine-service application "spine-echo"))
      (konbini.service.spine-store:release-held-connections!
       (spine-service application "spine-store"))
      (stop-application! application))))

(defun ct-document (port)
  "The composed document the application at PORT serves."
  (multiple-value-bind (status headers body) (hc-get port "/openapi.json")
    (declare (ignore headers))
    (is = 200 status)
    (konbini.lib.json:parse-json (sb-ext:string-to-octets body :external-format :utf-8))))

(defun ct-operational! (recorder port)
  "The success and every refusal of the application's own three operations."
  (ct-check! recorder port :get "/health" 200 "operational.health")
  (ct-check! recorder port :head "/health" 200 "operational.health")
  (ct-check! recorder port :get "/health/ready" 200 "operational.ready")
  (let ((tag (cdr (assoc "etag"
                         (ct-check! recorder port :get "/openapi.json" 200 "operational.openapi")
                         :test #'string=))))
    (ct-check! recorder port :head "/openapi.json" 200 "operational.openapi")
    (ct-check! recorder port :get "/openapi.json" 304 "operational.openapi"
               :headers (list (cons "If-None-Match" tag))))
  (mapc (lambda (entry)
          (destructuring-bind (path id) entry
            (ct-check! recorder port :get (concatenate 'string path "?a=%zz") 400 id)
            ;; arranged: no client can cause it at will, for health, ready and
            ;; openapi each
            (ct-check! recorder port :get path 500 id
                       :headers (list (cons +ct-server-status-header+ "1")))))
        '(("/health" "operational.health")
          ("/health/ready" "operational.ready")
          ("/openapi.json" "operational.openapi"))))

(defun ct-before-handler! (recorder port)
  "Every refusal made before the handler, of every operation of the fixtures,
but transport's and the gate's."
  (mapc (lambda (entry)
          (destructuring-bind (method target id) entry
            (multiple-value-bind (headers body) (ct-request-of method)
              (ct-check! recorder port method (concatenate 'string target "?a=%zz") 400 id
                         :headers headers :body body)
              (ct-check! recorder port method (concatenate 'string target "?colour=red") 422 id
                         :headers headers :body body)
              (ct-check! recorder port method target 413 id
                         :headers (append headers (list (cons "Content-Length" "99999999"))))
              ;; holdConnection's own 500 is made by CT-SATURATED-POOL!
              (unless (string= id "spine-store.holdConnection")
                ;; arranged: no client can cause it at will, for each of
                ;; submit, private, ping, hold, the exhausting three, spawnError,
                ;; collect and armWorkerFault
                (ct-check! recorder port method target 500 id
                           :headers (append headers (list (cons +ct-server-status-header+ "1")))
                           :body body)))))
        (ct-operations))
  (mapc (lambda (target id)
          (ct-check! recorder port :post target 415 id
                     :headers (list (cons "Content-Type" "text/plain") (ct-authorization))
                     :body "hello")
          (ct-check! recorder port :post target 400 id
                     :headers (ct-post-headers (ct-authorization)) :body "{"))
        '("/api/v1/spine-echo/submit" "/api/v1/spine-echo/private")
        '("spine-echo.submit" "spine-echo.private"))
  (ct-check! recorder port :post "/api/v1/spine-echo/private" 401 "spine-echo.private"
             :headers (ct-post-headers) :body +ct-json+))

(defun ct-successes! (recorder port)
  "The success of each operation that answers, but hold and holdConnection."
  (ct-check! recorder port :get "/api/v1/spine-echo/ping" 200 "spine-echo.ping")
  (ct-check! recorder port :head "/api/v1/spine-echo/ping" 200 "spine-echo.ping")
  (ct-check! recorder port :get "/api/v1/spine-echo/collect" 200 "spine-echo.collect")
  (ct-check! recorder port :get "/api/v1/spine-store/arm-worker-fault" 200
             "spine-store.armWorkerFault")
  (ct-check! recorder port :post "/api/v1/spine-echo/submit" 200 "spine-echo.submit"
             :headers (ct-post-headers) :body +ct-json+)
  (ct-check! recorder port :post "/api/v1/spine-echo/private" 200 "spine-echo.private"
             :headers (ct-post-headers (ct-authorization)) :body +ct-json+)
  ;; The thread it starts fails with nothing to handle it, which in a test
  ;; image with no debugger would end the process: end the thread only.
  (let ((hook sb-ext:*invoke-debugger-hook*))
    (unwind-protect
         (progn
           (setf sb-ext:*invoke-debugger-hook*
                 (lambda (condition previous)
                   (declare (ignore condition previous))
                   (sb-thread:abort-thread)))
           (ct-check! recorder port :get "/api/v1/spine-echo/spawn-error" 200
                      "spine-echo.spawnError")
           (true (dp-wait-until
                  (lambda () (null (ls-named-threads "spine-echo failing thread"))))))
      (setf sb-ext:*invoke-debugger-hook* hook))))

(defun ct-routing! (recorder port)
  "404 and 405 from routing, which are no operation's."
  (ct-check! recorder port :get "/api/v1/spine-echo/nothing" 404 nil)
  (ct-check! recorder port :get "/nothing" 404 nil)
  (ct-check! recorder port :delete "/api/v1/spine-echo/ping" 405 nil)
  (ct-check! recorder port :post "/openapi.json" 405 nil))

(defun ct-held! (recorder application port method target operation run)
  "Send a request that is held, call RUN, then let it go with RELEASE, the value
RUN answers, and record the held answer: 200 of OPERATION. The octets of its
body."
  (let ((client (hc-open port)))
    (unwind-protect
         (progn
           (hc-send client (ct-request-text method target '() nil))
           (true (dp-wait-until (lambda () (= 1 (application-in-flight application))))
                 "~A is held" target)
           (let ((release (funcall run)))
             (funcall release))
           (multiple-value-bind (status id findings headers octets)
               (ct-answer! recorder method target (hc-read-all client :timeout 30))
             (declare (ignore headers))
             (is eql 200 status "the held ~A" target)
             (is equal operation id)
             (is equal '() (ct-findings-text findings))
             octets))
      (hc-close client))))

(defun ct-full-gate! (recorder application port)
  "The 503 of every operation of the fixtures from a full admission gate, and
the success of hold, the request that fills it."
  (ct-held!
   recorder application port :get "/api/v1/spine-echo/hold" "spine-echo.hold"
   (lambda ()
     (mapc (lambda (entry)
             (destructuring-bind (method target id) entry
               (multiple-value-bind (headers body) (ct-request-of method)
                 (multiple-value-bind (status operation findings response-headers octets)
                     (ct-send! recorder port method target :headers headers :body body)
                   (is eql 503 status "~A" target)
                   ;; ADR 0007: what the admission limit always sends
                   (is equal "1" (cdr (assoc "retry-after" response-headers :test #'string=))
                       "the gate's Retry-After on ~A" target)
                   (is equal id operation)
                   (is equal '() (ct-findings-text findings) "~A" target)
                   ;; no handler answered it: it holds too as the 503 of no
                   ;; operation
                   (is equal '()
                       (ct-findings-text
                        (konbini.lib.openapi:response-findings
                         (ct-recorder-document recorder) nil status
                         (cdr (assoc "content-type" response-headers :test #'string=))
                         response-headers octets))
                       "~A" target)))))
           (ct-operations))
     (lambda ()
       (konbini.service.spine-echo:release-held-requests!
        (spine-service application "spine-echo"))))))

(defun ct-saturated-pool! (recorder application port)
  "The success of holdConnection, and while it holds the one connection of the
pool, the 503 of readiness and the 500 of a second holdConnection, which waits
for the connection and gets none. The body of the success is the text the
document gives as its example."
  (let ((body (ct-held!
               recorder application port :get "/api/v1/spine-store/hold-connection"
               "spine-store.holdConnection"
               (lambda ()
                 (true (dp-wait-until
                        (lambda () (eql 503 (nth-value 0 (hc-get port "/health/ready"))))))
                 (ct-check! recorder port :get "/health/ready" 503 "operational.ready")
                 (ct-check! recorder port :get "/api/v1/spine-store/hold-connection" 500
                            "spine-store.holdConnection")
                 (lambda ()
                   (konbini.service.spine-store:release-held-connections!
                    (spine-service application "spine-store")))))))
    (is equal
        (oa-at (ct-recorder-document recorder) "paths" "/api/v1/spine-store/hold-connection"
               "get" "responses" "200" "content" "text/plain" "example")
        (and body (sb-ext:octets-to-string body :external-format :utf-8))
        "the example of holdConnection is what a fresh application answers")))

(defun ct-rate-limit! (recorder port)
  "The 429 of the one authenticated operation: its subject's window filled."
  (let ((limited (serapeum:nlet next ((sent 0))
                   (multiple-value-bind (status id findings)
                       (ct-send! recorder port :post "/api/v1/spine-echo/private"
                                 :headers (ct-post-headers (ct-authorization)) :body +ct-json+)
                     (cond ((eql status 429)
                            (is equal "spine-echo.private" id)
                            (is equal '() (ct-findings-text findings))
                            t)
                           ((< sent 80) (next (1+ sent)))
                           (t nil))))))
    (true limited "no 429 in 80 requests of a limit of 60")))

(defun ct-insecure! (recorder port)
  "The 403 of every operation of the fixtures over plain HTTP."
  (mapc (lambda (entry)
          (destructuring-bind (method target id) entry
            (multiple-value-bind (headers body) (ct-request-of method)
              (ct-check! recorder port method target 403 id :headers headers :body body))))
        (ct-operations)))

(define-test every-answer-holds-to-the-document-and-the-ledger-covers-it
  (call-with-spine-directory
   (lambda (directory)
     (let ((recorder nil))
       (ct-call-with-application
        (concatenate 'string directory "app.db")
        '(("application.request.max-in-flight" . "1")
          ("application.rate-limit.requests-per-minute" . "60")
          ("spine-store.database.pool-size" . "1"))
        (lambda (application port)
          (setf recorder (make-ct-recorder :document (ct-document port)))
          (ct-operational! recorder port)
          (ct-before-handler! recorder port)
          (ct-successes! recorder port)
          (ct-routing! recorder port)
          (ct-full-gate! recorder application port)
          (ct-rate-limit! recorder port)))
       ;; two requests at once, which the gate above would not let in
       (ct-call-with-application
        (concatenate 'string directory "pool.db")
        '(("spine-store.database.pool-size" . "1"))
        (lambda (application port)
          (ct-saturated-pool! recorder application port)))
       (ct-call-with-application
        (concatenate 'string directory "plain.db")
        '(("application.transport.allow-insecure" . "false"))
        (lambda (application port)
          (declare (ignore application))
          (ct-insecure! recorder port)))
       (is equal '()
           (ct-findings-text
            (konbini.lib.openapi:ledger-findings
             (ct-recorder-document recorder) (ct-recorder-observations recorder)
             :exemptions +ct-ledger-exemptions+)))))))

;;; The recorder on fabricated responses: what must fail it

(defun ct-fabricated (headers body)
  "The reasons of the findings of a 200 of spine-echo.ping with HEADERS and BODY,
held to the spine's composed document."
  (mapcar #'konbini.lib.openapi:finding-reason
          (ct-record! (make-ct-recorder
                       :document (compose-profile-document
                                  (konbini.app.spine:make-spine-profile)
                                  '(:spine-store :spine-echo) "0.0.0-dev"))
                      "spine-echo.ping" 200 headers
                      (and body (sb-ext:string-to-octets body :external-format :utf-8)))))

(define-test a-text-answer-with-no-content-type-fails-the-recorder
  (is equal '() (ct-fabricated '(("content-type" . "text/plain")) "pong"))
  (is equal '(:undocumented-media-type) (ct-fabricated '() "pong")))

(define-test an-answer-the-document-does-not-allow-fails-the-recorder
  (is equal '(:undocumented-media-type)
      (ct-fabricated '(("content-type" . "application/json")) "\"pong\""))
  (is equal '(:missing-body) (ct-fabricated '(("content-type" . "text/plain")) nil)))

(define-test a-head-answer-is-checked-and-left-out-of-the-ledger
  (let ((recorder (make-ct-recorder
                   :document (compose-profile-document
                              (konbini.app.spine:make-spine-profile)
                              '(:spine-store :spine-echo) "0.0.0-dev"))))
    (is equal '()
        (ct-record! recorder "spine-echo.ping" 200 '(("content-type" . "text/plain")) nil
                    :head? t))
    (is equal '() (ct-recorder-observations recorder))))

;;; The recorder judges what it receives

(defun ct-spine-recorder ()
  (make-ct-recorder :document (compose-profile-document (konbini.app.spine:make-spine-profile)
                                                        '(:spine-store :spine-echo) "0.0.0-dev")))

(defun ct-raw (status-line headers body)
  "The text of a response."
  (let ((crlf (coerce (list #\Return #\Linefeed) 'string)))
    (with-output-to-string (out)
      (format out "HTTP/1.1 ~A~A" status-line crlf)
      (mapc (lambda (header) (format out "~A: ~A~A" (car header) (cdr header) crlf)) headers)
      (write-string crlf out)
      (write-string body out))))

(define-test the-recorder-answers-the-findings-of-a-raw-response
  (is equal '(:undocumented-media-type)
      (mapcar #'konbini.lib.openapi:finding-reason
              (nth-value 2 (ct-answer! (ct-spine-recorder) :get "/api/v1/spine-echo/ping"
                                       (ct-raw "200 OK" '() "pong"))))))

(define-test the-recorder-reads-the-path-as-the-application-does
  (flet ((operation (method target)
           (nth-value 1 (ct-answer! (ct-spine-recorder) method target
                                    (ct-raw "404 Not Found" '() "")))))
    (is equal "spine-echo.ping" (operation :get "/api/v1/spine-echo/p%69ng?a=%zz"))
    (is eq nil (operation :options "/api/v1/spine-echo/ping"))
    (is eq nil (operation :get "/api/v1/spine-echo/.."))))

(defvar *ct-arguments* '()
  "The arguments of CT-CHECK! that the inner test runs.")

(define-test ct-check-as-the-arguments-say
  ;; run by the suite, where there are no arguments, it does nothing
  (when *ct-arguments*
    (apply #'ct-check! *ct-arguments*)))

(defun ct-outcome (response expected-status expected-operation)
  "The status of a test that runs CT-CHECK! against a listener answering
RESPONSE to GET /api/v1/spine-echo/ping."
  (let ((outcome nil))
    (ls-with-listener (listener port (lambda (arrival)
                                       (declare (ignore arrival))
                                       response))
      ;; Parachute also adds the inner report to what is running, so the inner
      ;; test is cut off from it or its failures would be this run's
      (let ((*ct-arguments* (list (ct-spine-recorder) port :get "/api/v1/spine-echo/ping"
                                  expected-status expected-operation))
            (parachute::*parent* nil)
            (parachute::*context* nil))
        (setf outcome (parachute:status
                       (parachute:test 'ct-check-as-the-arguments-say
                                       :report 'parachute:quiet)))))
    outcome))

(define-test ct-check-fails-on-a-wrong-status-operation-or-body
  (let ((good (list 200 '(:content-type "text/plain") "pong")))
    (is eq :passed (ct-outcome good 200 "spine-echo.ping"))
    (is eq :failed (ct-outcome good 201 "spine-echo.ping") "the status")
    (is eq :failed (ct-outcome good 200 "spine-echo.hold") "the operation")
    (is eq :failed (ct-outcome (list 200 '() "pong") 200 "spine-echo.ping") "the findings")))

;;; What the base requires (ADR 0003; the recorder sees a missing header only
;;; where it is required)

(defun ct-base-at (&rest names)
  "The value at NAMES in the embedded base, a reference to a component followed."
  (serapeum:nlet next ((value (konbini.lib.json:parse-json (application-base-document)))
                       (names names))
    (let ((reference (and (konbini.lib.json:json-object? value)
                          (konbini.lib.json:json-object-get value "$ref"))))
      (cond (reference
             (next (apply #'oa-at (konbini.lib.json:parse-json (application-base-document))
                          (rest (uiop:split-string reference :separator "/")))
                   names))
            ((endp names) value)
            (t (next (oa-at value (first names)) (rest names)))))))

(defun ct-required? (&rest names)
  (eq :true (oa-at (apply #'ct-base-at names) "required")))

(define-test the-example-validation-issue-is-one-the-application-sends
  (let ((sent (first (konbini.lib.http:unknown-parameter-issues '(("colour" . "red")) '())))
        (shown (elt (ct-base-at "components" "responses" "ValidationErrorResponse" "content"
                                "application/problem+json" "example" "errors")
                    0)))
    (is equal (konbini.lib.http:issue-code sent) (oa-at shown "code"))
    (is equal (konbini.lib.http:issue-parameter sent) (oa-at shown "parameter"))
    (is equal (konbini.lib.http:issue-detail sent) (oa-at shown "detail"))))

(define-test the-base-requires-the-headers-every-such-response-carries
  (true (ct-required? "components" "responses" "RateLimitedResponse" "headers" "Retry-After"))
  (true (ct-required? "components" "responses" "MethodNotAllowedResponse" "headers" "Allow"))
  (false (ct-required? "components" "responses" "ServiceUnavailableResponse" "headers"
                       "Retry-After")
         "a handler's 503 need have no estimate")
  (dolist (status '("200" "304"))
    (dolist (name '("ETag" "Cache-Control"))
      (true (ct-required? "paths" "/openapi.json" "get" "responses" status "headers" name)
            "~A of ~A" name status)))
  (let ((declared (append
                   (mapcar (lambda (name) (list "components" "responses" name))
                           (mapcar #'car (konbini.lib.json:json-object-members
                                          (ct-base-at "components" "responses"))))
                   (mapcan (lambda (path)
                             (mapcar (lambda (status) (list "paths" path "get" "responses" status))
                                     (mapcar #'car (konbini.lib.json:json-object-members
                                                    (ct-base-at "paths" path "get" "responses")))))
                           '("/health" "/health/ready" "/openapi.json")))))
    (dolist (response declared)
      (when (apply #'oa-at (apply #'ct-base-at response) '("headers" "X-Request-ID"))
        (true (apply #'ct-required? (append response '("headers" "X-Request-ID")))
              "X-Request-ID of ~{~A ~}" response)))))
