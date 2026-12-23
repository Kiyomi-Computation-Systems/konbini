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
;;;; - Nothing but ERROR is handled, on the listener's thread or on a request
;;;;   thread.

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

(defun %clack-app (listener handler)
  "The Clack application of LISTENER for HANDLER: it converts the request,
notes the request and the acceptor's timeouts, and converts the response."
  (lambda (env)
    (let ((acceptor hunchentoot:*acceptor*))
      (unless (%listener-acceptor-thread listener)
        (setf (%listener-acceptor-thread listener) (%find-acceptor-thread listener)))
      (setf (%listener-read-timeout listener) (hunchentoot:acceptor-read-timeout acceptor)
            (%listener-write-timeout listener) (hunchentoot:acceptor-write-timeout acceptor)))
    (ematch (unwind-protect
                 (funcall handler
                          (getf env :request-method)
                          (getf env :path-info)
                          (getf env :query-string))
              (setf (%listener-served? listener) t))
      ((list status headers body)
       (list status headers (list body))))))

(defun %connect-or-nil (address port)
  "A connected socket to ADDRESS and PORT, or NIL when the connection fails."
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp))
        (connected? nil))
    (unwind-protect
         (handler-case
             (progn
               (sb-bsd-sockets:socket-connect
                socket (sb-bsd-sockets:make-inet-address address) port)
               (setf connected? t)
               socket)
           (error () nil))
      (unless connected?
        (sb-bsd-sockets:socket-close socket)))))

(defun %probe! (listener context)
  "One probe: connect, send GET /health, and wait up to half a second for the
request to reach the handler. Looks at CONTEXT between waits unless it is
NIL."
  (let* ((address (if (string= (%listener-address listener) "0.0.0.0")
                      "127.0.0.1"
                      (%listener-address listener)))
         (socket (%connect-or-nil address (%listener-port listener))))
    (if (null socket)
        (sleep 0.01)
        (unwind-protect
             (let ((request (format nil "GET /health HTTP/1.1~C~CHost: ~A~C~CConnection: close~C~C~C~C"
                                    #\Return #\Linefeed address #\Return #\Linefeed
                                    #\Return #\Linefeed #\Return #\Linefeed)))
               (handler-case
                   (progn
                     (sb-bsd-sockets:socket-send socket request nil)
                     (nlet wait ((ticks 0))
                       (cond ((%listener-served? listener) t)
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

- HANDLER: a function of three arguments, (METHOD PATH QUERY-STRING): the
  request method as a keyword, the path of the request target as a string and
  its query string or NIL. It returns a response, a list (STATUS HEADERS
  BODY) as http.lisp describes, and is called on the request's thread. The
  listener hands the response to Clack as it is. HANDLER handles its own
  errors: the listener handles none for it, so that Clack's own fallback (a
  plain-text 500 and a line on the error output) is reached only by a defect.
- ADDRESS: an IPv4 address in dotted form, a string, for example \"0.0.0.0\"
  or \"127.0.0.1\" (application.listener.address).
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
nothing handles, go to the process's standard error.

It then waits until the listener serves: it connects to the port itself (to
127.0.0.1 when ADDRESS is \"0.0.0.0\", else to ADDRESS), sends GET /health,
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
