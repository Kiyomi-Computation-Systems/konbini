;;;; The listener: Hunchentoot, run through Clack's Hunchentoot handler (ADR
;;;; 0015, "HTTP server"). Shell code. A listener is a value; no variable of
;;;; this file holds one, and two listeners in one image share nothing that
;;;; this file sets.
;;;;
;;;; How the record's requirements are met, each proved by a test:
;;;;
;;;; - The listener runs CLACK.HANDLER.HUNCHENTOOT:RUN on a thread this file
;;;;   makes, not through CLACK:CLACKUP. CLACKUP runs the handler on a thread
;;;;   of Clack's own, where a bind failure is an unhandled error that ends a
;;;;   process whose debugger is disabled; here it is an ERROR this file
;;;;   handles and reports (ADR 0007 AC 2).
;;;; - The thread limit and the accept limit, the thread limit plus 32, are
;;;;   always both passed: Clack passes them on only when both are given.
;;;; - Persistent connections are off: one request per connection.
;;;; - The read and write timeouts: the listener's thread binds
;;;;   HUNCHENTOOT:*DEFAULT-CONNECTION-TIMEOUT* around the call, so the
;;;;   acceptor Clack creates there takes the value for both. The global
;;;;   value is never set.
;;;; - Stop: the listener's thread is interrupted with a THROW to a tag of
;;;;   its own, and RUN's cleanup stops Hunchentoot without :SOFT. Requests
;;;;   in flight are not waited for here and are not interrupted: the
;;;;   admission gate's count bounds the shutdown (ADR 0007).
;;;; - The handler is given the raw request target, never Clack's :PATH-INFO,
;;;;   which Hunchentoot has already decoded, and the header lines Hunchentoot
;;;;   read, never Clack's table, which drops all but one line of a name, nor
;;;;   Clack's :CONTENT-LENGTH, which reads "0x" and "0,7" as 0.
;;;; - What Hunchentoot would answer itself (CD-13): a target it cannot decode
;;;;   or a Content-Type it cannot read is given to the handler, which answers in
;;;;   the server's place; no body is read for it, and if that answer fails the
;;;;   body is empty. Its 503 past the accept limit has an empty body. What it
;;;;   writes straight to the socket (a request line it cannot read) is left as
;;;;   it is (decision 13).
;;;; - The Host header is read before Clack, which splits it at colons: a
;;;;   malformed one is answered 400, and a bracketed IPv6 address is served
;;;;   without Clack's request conversion.
;;;; - No response has a Server header, and one with no Content-Type gets none
;;;;   (Hunchentoot would call it text/html).
;;;; - Nothing is printed (CD-14): a warning on a request thread and a response
;;;;   that cannot be written are handed to the handler as notices.
;;;; - Nothing but ERROR and WARNING is handled, on the listener's thread or on
;;;;   a request thread.

(in-package #:konbini.app)

(define-condition listener-start-failed (error)
  ((reason :initarg :reason :reader listener-start-failed-reason
           :documentation "One of :BIND-FAILED (the address and port could
not be bound, or Hunchentoot could not start) and :NOT-SERVING (the listener
thread ended without an error before it served)."))
  (:report (lambda (condition stream)
             (format stream "The listener did not start: ~(~A~)."
                     (listener-start-failed-reason condition))))
  (:documentation "START-LISTENER! could not bring a listener up. It holds
no address, no port and nothing of the underlying condition."))

(defstruct (listener (:constructor %make-listener) (:copier nil)
                     (:conc-name %listener-) (:predicate listener?))
  "A running or stopped listener. Use the exported functions. The slots that
change are written by the listener's own thread or under MUTEX, and read
after the thread's end or at a poll: this is the imperative shell."
  (thread nil)
  (tag nil :read-only t)
  (mutex (sb-thread:make-mutex :name "listener") :read-only t)
  (address "" :read-only t :type string)
  (port 0 :read-only t :type integer)
  ;; Set by the listener's thread once it is inside its CATCH: an interrupt
  ;; before that would throw to a tag that is not there yet.
  (entered? nil :type boolean)
  ;; Set by the listener's thread when it ended with an ERROR.
  (failed? nil :type boolean)
  ;; Set by the request wrapper once a request went through HANDLER.
  (served? nil :type boolean)
  (read-timeout nil)
  (write-timeout nil)
  ;; Hunchentoot's own listener thread, found by name when the first request
  ;; arrives. Its name is the address and port, which a second listener that
  ;; failed to bind there shares, so the thread itself is kept.
  (acceptor-thread nil)
  ;; Set under MUTEX by the one call that asked the thread to stop.
  (stopped? nil :type boolean))

(defun %thread-name (listener)
  "The name Hunchentoot gives its own listener thread for LISTENER's address
and port."
  (format nil "hunchentoot-listener-~A:~A"
          (%listener-address listener) (%listener-port listener)))

(defun %find-acceptor-thread (listener)
  "The live thread Hunchentoot named for LISTENER's address and port, or NIL."
  (let ((name (%thread-name listener)))
    (find-if (lambda (thread) (equal name (sb-thread:thread-name thread)))
             (sb-thread:list-all-threads))))

(defun %listener-ended? (listener)
  "True when LISTENER's own thread has ended and so has Hunchentoot's
listener thread, once one was seen serving for it."
  (let ((acceptor-thread (%listener-acceptor-thread listener)))
    (and (not (sb-thread:thread-alive-p (%listener-thread listener)))
         (or (null acceptor-thread)
             (not (sb-thread:thread-alive-p acceptor-thread))))))

(defun %request-stop! (listener)
  "Ask LISTENER's thread to stop, once: the first call interrupts the thread
with a THROW to its tag, while it lives. Later calls do nothing."
  (let ((tag (%listener-tag listener))
        (thread (%listener-thread listener)))
    (sb-thread:with-mutex ((%listener-mutex listener))
      (unless (%listener-stopped? listener)
        (setf (%listener-stopped? listener) t)
        (when (sb-thread:thread-alive-p thread)
          ;; The thread may leave its CATCH between the test and the
          ;; interrupt; a THROW to a tag no longer there is a CONTROL-ERROR
          ;; in that thread, which this handles.
          (handler-case
              (sb-thread:interrupt-thread
               thread
               (lambda ()
                 (handler-case (throw tag :stopped)
                   (control-error () nil))))
            (error () nil)))))
    (values)))

(defun %await-end! (listener seconds)
  "Wait in real time, at most SECONDS, until LISTENER has ended."
  (nlet wait ((remaining (round (* seconds 100))))
    (cond ((%listener-ended? listener) t)
          ((<= remaining 0) nil)
          (t (sleep 0.01) (wait (1- remaining))))))

(defun %abandon! (listener)
  "Stop LISTENER's thread and wait for it, for a start that did not succeed.
A thread interrupted while Hunchentoot is still starting can leave Hunchentoot's
listener thread and the bound socket behind: Hunchentoot makes its listener
thread before it records it, and its own stop then fails on the missing record.
So the interrupt waits, at most five seconds of real time, until the thread
has either ended or served a request; a thread that has not yet entered its
CATCH is also waited for, since a throw then would find no tag and the thread
would go on to serve. Only then is the interrupt safe. Return true when the
listener has ended within ten more seconds, NIL when it has not: after those
fifteen seconds nothing more is tried."
  (let ((limit (+ (get-internal-real-time) (* 5 internal-time-units-per-second))))
    (nlet settle ()
      (unless (or (not (sb-thread:thread-alive-p (%listener-thread listener)))
                  (and (%listener-entered? listener) (%listener-served? listener))
                  (>= (get-internal-real-time) limit))
        (when (%listener-entered? listener)
          (%probe! listener nil))
        (sleep 0.01)
        (settle))))
  (%request-stop! listener)
  (%await-end! listener 10))

(defun %run-listener! (listener app max-threads io-timeout-seconds)
  "The body of the listener's thread."
  (handler-case
      (catch (%listener-tag listener)
        (setf (%listener-entered? listener) t)
        (let ((*standard-output* (make-broadcast-stream))
              (*error-output* (make-broadcast-stream))
              (hunchentoot:*default-connection-timeout* io-timeout-seconds))
          (clack.handler.hunchentoot:run
           app
           :address (%listener-address listener)
           :port (%listener-port listener)
           :max-thread-count max-threads
           :max-accept-count (+ max-threads 32)
           :persistent-connections-p nil)))
    (error ()
      (setf (%listener-failed? listener) t))))

(defun %request-headers (request)
  "The header lines of REQUEST as Hunchentoot read them, an alist of
(lowercase-name . value) strings."
  (mapcar (lambda (header)
            (cons (string-downcase (string (car header))) (copy-seq (cdr header))))
          (hunchentoot:headers-in* request)))

(defun %arrival (request target server-status)
  "The request REQUEST with the raw TARGET, as the handler is given it."
  (list :method (hunchentoot:request-method* request)
        :target (or target "")
        :headers (%request-headers request)
        :peer-address (or (hunchentoot:remote-addr* request) "")
        :server-status server-status))

(defun %wire-response (response)
  "RESPONSE as Clack writes it: the body in octets, a Server header that
Hunchentoot then leaves out, and no Content-Type where RESPONSE has none."
  (destructuring-bind (status headers body) response
    (list status
          (append (%without-header headers :server)
                  (and (not (getf headers :content-type)) (list :content-type nil))
                  (list :server nil))
          (etypecase body
            (null (make-array 0 :element-type '(unsigned-byte 8)))
            (string (sb-ext:string-to-octets body :external-format :utf-8))
            ((vector (unsigned-byte 8)) (coerce body '(simple-array (unsigned-byte 8) (*))))))))

(defun %notice (handler code condition request-id)
  "Hand the handler a notice: CODE, and the type of CONDITION, never its text."
  (funcall handler (list :notice code
                         :condition (symbol-name (class-name (class-of condition)))
                         :request-id request-id)))

(defun %clack-app (listener handler)
  "The Clack application of LISTENER for HANDLER: it converts the request,
notes the request and the acceptor's timeouts, and writes the response. The
methods on Hunchentoot below call it too, with an environment of one key:
:KONBINI-SERVER-STATUS, to answer in the server's place, :KONBINI-WARNING or
:KONBINI-FAILURE."
  (lambda (env)
    (let ((acceptor hunchentoot:*acceptor*)
          (server-status (getf env :konbini-server-status))
          (warning (getf env :konbini-warning)))
      (cond
        (warning (%notice handler "server_warning" warning nil))
        ((getf env :konbini-failure)
         (%notice handler "server_answer_failed" (getf env :konbini-failure) nil))
        (server-status
         (%wire-response
          (funcall handler (%arrival hunchentoot:*request*
                                     (hunchentoot:request-uri* hunchentoot:*request*)
                                     server-status))))
        (t
         (unless (%listener-acceptor-thread listener)
           (setf (%listener-acceptor-thread listener) (%find-acceptor-thread listener)))
         (setf (%listener-read-timeout listener) (hunchentoot:acceptor-read-timeout acceptor)
               (%listener-write-timeout listener) (hunchentoot:acceptor-write-timeout acceptor))
         (let* ((response (unwind-protect
                               (funcall handler (%arrival hunchentoot:*request*
                                                          (getf env :request-uri)
                                                          nil))
                            (setf (%listener-served? listener) t)))
                (wire (%wire-response response)))
           (lambda (respond)
             (handler-case (funcall respond wire)
               (error (condition)
                 (%notice handler "response_write_failed" condition
                          (getf (second response) :x-request-id))))
             nil)))))))

;;; Methods on Hunchentoot's own extension points, for the acceptor class of
;;; Clack's handler. Its internal names are pinned by ocicl.csv; the boundary
;;; tests fail if one changes.

(defun %withhold-body! ()
  "Take the request's body as a stream and read none of it. Without this
Hunchentoot reads the body before it answers: it allocates the declared length,
whatever the client says it is. FORCE-BINARY keeps it from parsing the
Content-Type, which signals for one it cannot read."
  (hunchentoot:raw-post-data :request hunchentoot:*request*
                             :force-binary t :want-stream t))

(defun %answer-in-place (acceptor status)
  "The body of the application's answer for a response of STATUS that
Hunchentoot was about to make, with its headers set on the reply. An error
gives an empty body and a notice: none may reach Hunchentoot, whose page names
it and reads the body."
  (let ((app (clack.handler.hunchentoot::acceptor-app acceptor)))
    (handler-case
        (progn
          (%withhold-body!)
          (destructuring-bind (answered headers body)
              (funcall app (list :konbini-server-status status))
            (declare (ignore answered))
            (%set-reply-headers! headers)
            body))
      (error (condition)
        (setf (hunchentoot:header-out :server) nil
              (hunchentoot:content-type*) nil)
        (funcall app (list :konbini-failure condition))
        ""))))

(defmethod hunchentoot:acceptor-status-message
    ((acceptor clack.handler.hunchentoot::clack-acceptor) status &rest properties
     &key &allow-other-keys)
  "The body of a response Hunchentoot makes itself: for 400 and 500 the
application's own answer; for the 503 past the accept limit nothing, whose
headers Hunchentoot does not let us choose; nothing for a response of the
application that failed before its status line."
  (declare (ignore properties))
  (cond ((eql status 503) "")
        ((hunchentoot:header-out :x-request-id) "")
        ((member status '(400 500)) (%answer-in-place acceptor status))
        (t (call-next-method))))

(defmethod hunchentoot:acceptor-dispatch-request :around
    ((acceptor clack.handler.hunchentoot::clack-acceptor) request)
  "Clack's handler splits the Host header at colons: two of them signal there.
A malformed Host is answered 400, and a bracketed IPv6 address is served with
the one thing the application takes from Clack's environment, the raw target."
  (let ((form (host-form (hunchentoot:header-in* :host request))))
    (if (eq form :plain)
        (call-next-method)
        (progn
          (%withhold-body!)
          (clack.handler.hunchentoot::handle-response
           (funcall (clack.handler.hunchentoot::acceptor-app acceptor)
                    (if (eq form :bracketed)
                        (list :request-uri (hunchentoot:request-uri* request))
                        (list :konbini-server-status 400))))))))

(defun %set-reply-headers! (headers)
  "Set the header plist HEADERS on the current reply."
  (nlet next ((rest headers))
    (unless (endp rest)
      (if (eq (first rest) :content-type)
          (setf (hunchentoot:content-type*) (second rest))
          (setf (hunchentoot:header-out (first rest)) (second rest)))
      (next (cddr rest)))))

(defmethod hunchentoot:process-connection :around
    ((acceptor clack.handler.hunchentoot::clack-acceptor) (socket standard-object))
  "A warning on a request thread would be printed to standard error as text;
it is handed to the handler as a notice. The socket is specialized so that this
method does not replace the one of Clack's handler."
  (handler-bind ((warning (lambda (condition)
                            (funcall (clack.handler.hunchentoot::acceptor-app acceptor)
                                     (list :konbini-warning condition))
                            (when (find-restart 'muffle-warning condition)
                              (muffle-warning condition)))))
    (call-next-method)))

(defun %connect-or-nil (address port)
  "A connected socket to ADDRESS and PORT, or NIL when the connection fails."
  (let* ((six? (find #\: address))
         (socket (make-instance (if six? 'sb-bsd-sockets:inet6-socket
                                    'sb-bsd-sockets:inet-socket)
                                :type :stream :protocol :tcp))
         (connected? nil))
    (unwind-protect
         (handler-case
             (progn
               (sb-bsd-sockets:socket-connect
                socket
                (if six?
                    (sb-bsd-sockets:make-inet6-address address)
                    (sb-bsd-sockets:make-inet-address address))
                port)
               (setf connected? t)
               socket)
           (error () nil))
      (unless connected?
        (sb-bsd-sockets:socket-close socket)))))

(defun %probe-address (address)
  "Where to reach a listener on ADDRESS: the loopback of its family for an
unspecified address."
  (cond ((string= address "0.0.0.0") "127.0.0.1")
        ((and (find #\: address)
              (every (lambda (character) (find character ":0")) address))
         "::1")
        (t address)))

(defun %drain! (socket)
  "Read what SOCKET receives until the server closes it, for at most a second:
a close with the answer unread makes the server's write fail."
  (let ((buffer (make-array 4096 :element-type '(unsigned-byte 8)))
        (deadline (+ (get-internal-real-time) internal-time-units-per-second)))
    (nlet next ()
      (let ((length (nth-value 1 (sb-bsd-sockets:socket-receive
                                  socket buffer nil :dontwait t))))
        (cond ((eql length 0))
              ((>= (get-internal-real-time) deadline))
              (t (unless length (sleep 0.001))
                 (next)))))))

(defun %probe! (listener context)
  "One probe: connect, send GET /health, and wait up to half a second for the
request to reach the handler; when it did, read the answer to its end. Looks at
CONTEXT between waits unless it is NIL."
  (let* ((address (%probe-address (%listener-address listener)))
         (socket (%connect-or-nil address (%listener-port listener))))
    (if (null socket)
        (sleep 0.01)
        (unwind-protect
             (let ((request (format nil "GET /health HTTP/1.1~C~CHost: ~A~C~C~
                                     Connection: close~C~C~C~C"
                                    #\Return #\Linefeed
                                    (if (find #\: address)
                                        (format nil "[~A]" address)
                                        address)
                                    #\Return #\Linefeed
                                    #\Return #\Linefeed #\Return #\Linefeed)))
               (handler-case
                   (progn
                     (sb-bsd-sockets:socket-send socket request nil)
                     (nlet wait ((ticks 0))
                       (cond ((%listener-served? listener) (%drain! socket) t)
                             ((>= ticks 50) nil)
                             ((not (sb-thread:thread-alive-p (%listener-thread listener))) nil)
                             (t (when context
                                  (konbini.lib.lifecycle:check-operation! context))
                                (sleep 0.01)
                                (wait (1+ ticks))))))
                 (sb-bsd-sockets:socket-error () nil)))
          (sb-bsd-sockets:socket-close socket)))))

(defun %await-serving! (listener context)
  "Probe LISTENER until a request reaches the handler; signal what ends the
wait otherwise."
  (nlet look ()
    (konbini.lib.lifecycle:check-operation! context)
    (cond ((%listener-served? listener) t)
          ((not (sb-thread:thread-alive-p (%listener-thread listener)))
           (error 'listener-start-failed
                  :reason (if (%listener-failed? listener) :bind-failed :not-serving)))
          (t (%probe! listener context)
             (look)))))

(defun start-listener! (handler &key address port max-threads io-timeout-seconds context)
  "Bind ADDRESS and PORT and serve HANDLER there; return the LISTENER once
it is serving.

- HANDLER: a function of one argument, a property list, called on the
  request's thread. For a request it is

    (:method KEYWORD :target STRING :headers ALIST :peer-address STRING
     :server-status STATUS)

  TARGET is the raw request target, undecoded; HEADERS (lowercase-name .
  value) strings; STATUS NIL, or 400 or 500 when the server could not make a
  request of what it read and asks for the answer in its place. It returns a
  response, a list (STATUS HEADERS BODY) as http.lisp describes, and the
  listener writes it without a Server header. Else the list is a notice,

    (:notice CODE :condition STRING :request-id STRING-OR-NIL)

  with CODE \"server_warning\", \"response_write_failed\" or
  \"server_answer_failed\", and the answer is
  not used. HANDLER handles its own errors: the listener handles none for it,
  so that Clack's own fallback (a plain-text 500 and a line on the error
  output) is reached only by a defect.
- ADDRESS: an IPv4 or IPv6 address, a string, for example \"0.0.0.0\",
  \"127.0.0.1\" or \"::1\" (application.listener.address).
- PORT: an integer from 1 to 65535 (application.listener.port).
- MAX-THREADS: an integer of at least 1 (application.listener.max-threads).
  The accept limit is MAX-THREADS plus 32.
- IO-TIMEOUT-SECONDS: an integer of at least 1
  (application.listener.io-timeout-seconds): both the read and the write
  timeout of the acceptor.
- CONTEXT: an OPERATION-CONTEXT; its deadline bounds the wait.

A TYPE-ERROR for an argument of another type; all six are required.

It makes one thread, named \"konbini listener\", which calls
CLACK.HANDLER.HUNCHENTOOT:RUN as the head of this file says. In that thread
*STANDARD-OUTPUT* and *ERROR-OUTPUT* are bound to a stream that discards,
which silences Hunchentoot's own message log (its destination is taken in
that thread). The threads that serve requests do not inherit the binding:
what Clack prints when HANDLER signals, and what SBCL prints for a condition
nothing handles, go to the process's standard error. A warning on those threads
and a failure to write a response are notices to HANDLER instead.

It then waits until the listener serves: it connects to the port itself (to
the loopback of the family when ADDRESS is unspecified, else to ADDRESS),
sends GET /health,
and knows the listener is up when that request reached HANDLER through this
listener; a response from some other process that holds the port proves
nothing and is not taken for it. The probe request is given to HANDLER like
any other. The acceptor's two timeouts are read from the running acceptor
when a request is handled, and LISTENER-TIMEOUTS returns them.

It ends in one of four ways:

- the listener serves: the LISTENER;
- the thread reported an ERROR (the port is taken, the address cannot be
  bound): LISTENER-START-FAILED with :BIND-FAILED, or with :NOT-SERVING when
  the thread ended without one;
- CHECK-OPERATION! of CONTEXT, called between two looks, signals
  OPERATION-ABORTED or OPERATION-DEADLINE-EXCEEDED: it propagates.

In every way but the first the listener is stopped before the condition
reaches the caller: the call waits, in real time and whatever CONTEXT's
deadline, up to five seconds for the thread to settle and ten more for it to
end. A thread that has still not ended then is left, with its port: the
condition reaches the caller all the same. Between two looks it sleeps 10 ms
of real time."
  (check-type handler function)
  (check-type address string)
  (check-type port (integer 1 65535))
  (check-type max-threads (integer 1))
  (check-type io-timeout-seconds (integer 1))
  (check-type context konbini.lib.lifecycle:operation-context)
  (let* ((listener (%make-listener :tag (list :listener-stop) :address address :port port))
         (app (%clack-app listener handler))
         (started? nil))
    (setf (%listener-thread listener)
          (sb-thread:make-thread
           (lambda () (%run-listener! listener app max-threads io-timeout-seconds))
           :name "konbini listener"))
    (unwind-protect
         (progn (%await-serving! listener context)
                (setf started? t)
                listener)
      (unless started?
        (%abandon! listener)))))

(defun stop-listener! (listener context)
  "Stop LISTENER from accepting connections and return true when its thread
and Hunchentoot's listener thread have ended, NIL when they had not by the
deadline of CONTEXT, an OPERATION-CONTEXT (only its clock and its deadline
are used; its stop request is not looked at). It waits in real time, at most
20 ms at a stretch, and reads the clock after each. Nothing is forced when
the deadline comes first.

A request in flight is neither waited for nor interrupted: its thread goes
on, and it can still write its response. A second call, and a call from
another thread during the first, stops nothing twice: it waits like the first
and returns what it finds. Safe from any thread but the listener's own."
  (check-type listener listener)
  (check-type context konbini.lib.lifecycle:operation-context)
  (%request-stop! listener)
  (nlet wait ()
    (let ((remaining (konbini.lib.lifecycle:operation-remaining-ms context)))
      (cond ((%listener-ended? listener) t)
            ((zerop remaining) nil)
            (t (sleep (/ (min 20 remaining) 1000))
               (wait))))))

(defun listener-alive? (listener)
  "True while LISTENER's own thread is alive."
  (check-type listener listener)
  (sb-thread:thread-alive-p (%listener-thread listener)))

(defun listener-timeouts (listener)
  "The read timeout and the write timeout of LISTENER's running acceptor, in
seconds, as two values, read from the acceptor itself while it handled a
request (ADR 0015 AC 12). Both are set once START-LISTENER! has returned."
  (check-type listener listener)
  (values (%listener-read-timeout listener) (%listener-write-timeout listener)))

(defun make-listen-function ()
  "The listen function MAKE-APPLICATION uses unless it is given another: a
function of three arguments, (HANDLER SETTINGS CONTEXT), that calls
START-LISTENER! with HANDLER, CONTEXT and SETTINGS, a property list (:ADDRESS
A :PORT P :MAX-THREADS N :IO-TIMEOUT-SECONDS S), and returns a stop function:
a function of one argument, an OPERATION-CONTEXT, that calls STOP-LISTENER!
on the listener and returns what it returns. It signals what START-LISTENER!
signals."
  (lambda (handler settings context)
    (ematch settings
      ((trivia:plist :address address :port port :max-threads max-threads
              :io-timeout-seconds io-timeout-seconds)
       (let ((listener (start-listener! handler :address address :port port
                                                :max-threads max-threads
                                                :io-timeout-seconds io-timeout-seconds
                                                :context context)))
         (lambda (stop-context)
           (stop-listener! listener stop-context)))))))
