;;;; The recorder of the HTTP contract suite (ADR 0008, "Route manifest and
;;;; coverage gate"; ADR 0003, "Contract coverage"): every response a test
;;;; receives is held to the composed document, and each one of an operation is
;;;; an entry of the ledger.

(in-package #:konbini.app.tests)

(defstruct (ct-recorder (:copier nil))
  "DOCUMENT, the composed document the responses are held to, and OBSERVATIONS,
the ledger: (OPERATION-ID STATUS CONTENT-TYPE CODE), CODE that of a Problem or NIL,
newest first. LEAKS holds what
the name scan found in the answers, (OPERATION-ID STATUS PLACE NAME), and
SCANNED counts the answers it read."
  (document nil :read-only t)
  (observations '())
  (leaks '())
  (scanned 0))

(defun ct-problem-code (content-type body)
  "The code of the Problem in BODY, octets or NIL, of CONTENT-TYPE; NIL when it is
none."
  (and body
       (equal content-type "application/problem+json")
       (bd-member (sb-ext:octets-to-string body :external-format :utf-8) "code")))

(defun ct-record! (recorder operation-id status headers body &key head?)
  "Hold the response STATUS, HEADERS (an alist of (lowercase-name . value)) and
BODY (octets or NIL) to the document of RECORDER, as an answer of OPERATION-ID,
or of none when NIL, and add it to the ledger when it is one's. The answer to a
HEAD request (HEAD?) is held to the document and left out of the ledger: its
bodyless pair is no pair of the GET it is derived from. Every answer, whatever
it is of, is read by the name scan (NS-ANSWER-LEAKS) into the recorder's LEAKS:
a new operation's answers are scanned because they are recorded. The findings of
RESPONSE-FINDINGS."
  (let ((content-type (cdr (assoc "content-type" headers :test #'string=))))
    (incf (ct-recorder-scanned recorder))
    (mapc (lambda (leak)
            (push (list* operation-id status leak) (ct-recorder-leaks recorder)))
          (ns-answer-leaks headers body))
    (when (and operation-id (not head?))
      (push (list operation-id status content-type (ct-problem-code content-type body))
            (ct-recorder-observations recorder)))
    (konbini.lib.openapi:response-findings (ct-recorder-document recorder) operation-id
                                           status content-type headers body :head? head?)))

(defun ct-findings-text (findings)
  "FINDINGS as data that a failing assertion prints."
  (mapcar (lambda (finding)
            (list (konbini.lib.openapi:finding-reason finding)
                  (konbini.lib.openapi:finding-pointer finding)
                  (konbini.lib.openapi:finding-detail finding)))
          findings))

;;; The requests

(defun ct-request-text (method target headers body)
  "The bytes, as a string, of a request with METHOD, a keyword, for TARGET with
HEADERS, (NAME . VALUE) strings, and BODY, a string or NIL. A Content-Length
of BODY is added unless HEADERS give one."
  (let ((crlf (coerce (list #\Return #\Linefeed) 'string))
        (headers (append (list (cons "Host" "127.0.0.1"))
                         headers
                         (if (and body (not (assoc "Content-Length" headers :test #'string-equal)))
                             (list (cons "Content-Length" (princ-to-string (length body))))
                             '()))))
    (with-output-to-string (out)
      (format out "~A ~A HTTP/1.1~A" method target crlf)
      (mapc (lambda (header) (format out "~A: ~A~A" (car header) (cdr header) crlf)) headers)
      (write-string crlf out)
      (when body (write-string body out)))))

(defun ct-path (target)
  "TARGET without its query."
  (subseq target 0 (position #\? target)))

(defun ct-operation (recorder method target)
  "The operationId of the operation of RECORDER's document that the application
serves METHOD on TARGET with, or NIL: the path is read as the application reads
it, and a method that no operation may declare is no operation's. The query has
no say: a request refused for its query is still its path's operation's."
  (let ((path (and (member method konbini.lib.http:+route-methods+)
                   (values (parse-request-target (ct-path target))))))
    (and path
         (values (konbini.lib.openapi:find-operation (ct-recorder-document recorder)
                                                     method path)))))

(defun ct-answer! (recorder method target text)
  "What RECORDER makes of the raw response TEXT to a request of METHOD for
TARGET: five values, the status, the operationId (CT-OPERATION) or NIL, the
findings, the headers and the body's octets."
  (multiple-value-bind (status headers body) (hc-parse-response text)
    (let ((operation-id (ct-operation recorder method target))
          (octets (and body (plusp (length body))
                       (sb-ext:string-to-octets body :external-format :utf-8))))
      (values status
              operation-id
              (and status
                   (ct-record! recorder operation-id status headers octets
                               :head? (eq method :head)))
              headers
              octets))))

(defun ct-send! (recorder port method target &key headers body expect-request)
  "Send one request to PORT and record its answer: the values of CT-ANSWER!.
The request is held to the document too (CT-REQUEST-JUDGEMENT, whose EXPECT is
EXPECT-REQUEST), and a finding fails the test."
  (multiple-value-bind (status operation findings response-headers octets)
      (ct-answer! recorder method target
                  (hc-exchange port (ct-request-text method target headers body) :timeout 30))
    (when status
      (is equal '() (ct-request-judgement recorder operation target headers body status
                                          expect-request)
          "the request of ~A ~A answered ~D" method target status))
    (values status operation findings response-headers octets)))

(defun ct-check! (recorder port method target expected-status expected-operation
                  &key headers body expect-request)
  "Send one request and assert its status, its operation and that it holds to
the document. The response's headers."
  (multiple-value-bind (status operation findings response-headers)
      (ct-send! recorder port method target :headers headers :body body
                                            :expect-request expect-request)
    (is eql expected-status status "~A ~A" method target)
    (is equal expected-operation operation "the operation of ~A ~A" method target)
    (is equal '() (ct-findings-text findings) "~A ~A answered ~D" method target status)
    response-headers))

;;; The request against the document

(defun ct-request-judgement (recorder operation-id target headers body status &optional expect)
  "What is wrong with a request of OPERATION-ID, or of no operation when NIL,
for TARGET with HEADERS, (NAME . VALUE) strings, and BODY, a string or NIL, that
was answered STATUS: a list of (REASON POINTER DETAIL), empty when nothing is.
EXPECT says what the request is to the document:

- :VALID, it holds to what the document says (KONBINI.LIB.OPENAPI:REQUEST-FINDINGS);
- :INVALID, it breaks it, so that no finding is :REQUEST-NOT-INVALID;
- :UNJUDGED, neither.

NIL, the default, is :VALID for a status below 400, :INVALID for 422 and
:UNJUDGED for another: a refusal made for what is not a parameter or a body
says nothing of them. A request whose path or query the application cannot
read is unjudged."
  (multiple-value-bind (path query) (parse-request-target target)
    (let ((expect (or expect (cond ((< status 400) :valid)
                                   ((= status 422) :invalid)
                                   (t :unjudged)))))
      (if (or (null operation-id) (null path) (eq expect :unjudged))
          '()
          (let ((findings (konbini.lib.openapi:request-findings
                           (ct-recorder-document recorder) operation-id query headers
                           (cdr (assoc "Content-Type" headers :test #'string-equal))
                           (and body (sb-ext:string-to-octets body :external-format :utf-8)))))
            (ecase expect
              (:valid (ct-findings-text findings))
              (:invalid (if findings
                            '()
                            (list (list :request-not-invalid "" operation-id))))))))))

;;; The bound on the head

(defun ct-pointer-route (pointer)
  "The method, a keyword, and the path template of the operation at POINTER, such as
\"/paths/~1api~1v1~1x/get\"."
  (destructuring-bind (root paths path method) (uiop:split-string pointer :separator "/")
    (declare (ignore root paths))
    (values (alexandria:make-keyword (string-upcase method))
            (serapeum:string-replace-all "~1" path "/"))))

(defun ct-large-header ()
  "A header that alone puts a request's head over its bound of 16384 octets."
  (cons "X-Pad" (make-string 16384 :initial-element #\a)))

(defun ct-large-heads! (recorder port &optional pointers)
  "The 431 of each operation of RECORDER's document, or of those at POINTERS alone: one
request with a header of 16384 octets, without a credential, a body or anything else that
the operation asks for, since the head is judged before all of them."
  (dolist (entry (ksl-pointers-of (ct-recorder-document recorder)))
    (destructuring-bind (id . pointer) entry
      (when (or (endp pointers) (member pointer pointers :test #'string=))
        (multiple-value-bind (method template) (ct-pointer-route pointer)
          ;; a parameter's place is taken by its name, which is a segment like another
          (ct-check! recorder port method (remove-if (lambda (c) (find c "{}")) template) 431 id
                     :headers (list (ct-large-header))))))))

;;; The listener with one addition

(alexandria:define-constant +ct-server-status-header+ "x-ct-server-status"
  :test #'string=
  :documentation
  "A request with this header is handed to the application as one the server
could not make a request of, which the listener does with :SERVER-STATUS 500.
An arranged answer: the suite uses it for the operations whose 500 no client
can cause at will.")

(defun ct-listen-function ()
  "The real listener's listen function, with +CT-SERVER-STATUS-HEADER+."
  (let ((real (make-listen-function)))
    (lambda (handler settings context)
      (funcall real
               (lambda (arrival)
                 (funcall handler
                          (if (and (not (getf arrival :notice))
                                   (assoc +ct-server-status-header+ (getf arrival :headers)
                                          :test #'string=))
                              (list* :server-status 500 :read-chunk (constantly nil) arrival)
                              arrival)))
               settings context))))

;;; What the suites of both profiles do

(defun ct-post-headers (&rest extra)
  (append (list (cons "Content-Type" "application/json")) extra))

(defun ct-authorization (&key admin?)
  "The header of an API token of the fixture subject."
  (cons "Authorization" (st-bearer +fixture-subject-id+ :admin? admin?)))

(defun ct-session (&key admin?)
  "The header of a session of the fixture subject."
  (cons "Cookie" (st-cookie +fixture-subject-id+ :admin? admin?)))

(defun ct-origin ()
  "The Origin header that an unsafe request of a session needs."
  (cons "Origin" +st-origin+))

(defun ct-call-with-served-application (profile make-configuration function
                                        &key release on-event
                                          (authenticator #'st-authenticate))
  "Call FUNCTION with a started application of PROFILE, its AUTHENTICATOR the
fixture's, or with NIL the profile's own, and its listener real, and the port. MAKE-CONFIGURATION is a function
of the port that answers the configuration. RELEASE, a function of the
application, lets go of whatever a held request holds; the application is then
stopped. ON-EVENT, when not NIL, is the application's event function."
  (let* ((port (hc-free-port))
         (application (apply #'make-application profile (funcall make-configuration port)
                             :listen-function (ct-listen-function)
                             :on-event on-event
                             (and authenticator (list :authenticator authenticator)))))
    (unwind-protect
         (progn
           (is eq :running (start-application! application))
           (funcall function application port))
      (when release (funcall release application))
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

(defun ct-held! (recorder application port method target operation run
                 &key headers (rest "") (status 200))
  "Send a request that is held, call RUN, then let it go with RELEASE, the value
RUN answers, send REST, what HEADERS left the request short of, and record the
held answer: STATUS of OPERATION. The octets of its body."
  (let ((client (hc-open port)))
    (unwind-protect
         (progn
           (hc-send client (ct-request-text method target headers nil))
           (true (dp-wait-until (lambda () (= 1 (application-in-flight application))))
                 "~A is held" target)
           (let ((release (funcall run)))
             (funcall release))
           (hc-send client rest)
           (multiple-value-bind (answered id findings response-headers octets)
               (ct-answer! recorder method target (hc-read-all client :timeout 30))
             (declare (ignore response-headers))
             (is equal '() (ct-request-judgement
                            recorder id target headers
                            (and (plusp (length rest)) rest) answered)
                 "the held request of ~A" target)
             (is eql status answered "the held ~A" target)
             (is equal operation id)
             (is equal '() (ct-findings-text findings))
             octets))
      (hc-close client))))

(defun ct-gate-refusals! (recorder port operations request-of)
  "The 503 of every one of OPERATIONS, (METHOD TARGET OPERATION-ID), from a full
admission gate. REQUEST-OF is a function of a method and an operation identifier
that answers the headers and body of a good request of it."
  (mapc (lambda (entry)
          (destructuring-bind (method target id) entry
            (multiple-value-bind (headers body) (funcall request-of method id)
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
        operations))

(defun ct-insecure! (recorder port operations request-of)
  "The 403 of every one of OPERATIONS over plain HTTP."
  (mapc (lambda (entry)
          (destructuring-bind (method target id) entry
            (multiple-value-bind (headers body) (funcall request-of method id)
              (ct-check! recorder port method target 403 id :headers headers :body body))))
        operations))
