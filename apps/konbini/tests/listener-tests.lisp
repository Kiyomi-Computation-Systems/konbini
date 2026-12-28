;;;; The tests of the listener (ADR 0015, "HTTP server"; ADR 0007 AC 2 and AC
;;;; 44; ADR 0015 AC 11 and AC 12). Every test starts its own listener on a
;;;; port of its own and stops it in an UNWIND-PROTECT. Test code: it may use
;;;; the clock, threads and sockets freely.

(in-package #:konbini.app.tests)

;;; Helpers

(defun ls-ms ()
  (floor (* 1000 (get-internal-real-time)) internal-time-units-per-second))

(defun ls-context (&key (seconds 10) stop?)
  "A context whose deadline is SECONDS from now (negative: passed) and whose
stop request is set when STOP?."
  (konbini.lib.lifecycle:make-operation-context
   :deadline-ms (+ (ls-ms) (* 1000 seconds))
   :clock #'ls-ms
   :stop-requested? (lambda () stop?)))

(defstruct (ls-log (:conc-name ls-log-))
  (mutex (sb-thread:make-mutex :name "ls-log"))
  (entries '()))

(defun ls-log! (log entry)
  (sb-thread:with-mutex ((ls-log-mutex log))
    (push entry (ls-log-entries log))))

(defun ls-entries (log)
  (sb-thread:with-mutex ((ls-log-mutex log))
    (reverse (ls-log-entries log))))

(defun ls-request (arrival)
  "The method, path and query string of ARRIVAL, what the listener hands its
handler."
  (let* ((target (getf arrival :target))
         (mark (position #\? target)))
    (list (getf arrival :method) (subseq target 0 mark)
          (and mark (subseq target (1+ mark))))))

(defun ls-handler (log &key (status 200) (headers '(:x-test "yes" :content-type "text/plain"))
                         (body "hello"))
  "A handler that logs (METHOD PATH QUERY) and returns the given response."
  (lambda (arrival)
    (ls-log! log (ls-request arrival))
    (list status headers body)))

(defmacro ls-with-listener ((listener port handler &rest keys) &body body)
  "Run BODY with LISTENER started on a free PORT, and stop it afterwards."
  `(let* ((,port (hc-free-port))
          (,listener (start-listener! ,handler ,@keys :port ,port
                                      :address "127.0.0.1"
                                      :max-threads 4 :io-timeout-seconds 2
                                      :context (ls-context))))
     (unwind-protect (progn ,@body)
       (stop-listener! ,listener (ls-context)))))

(defun ls-threads-left (before)
  "Wait, for at most 5 s, until no live thread is outside BEFORE, a list of
threads; the threads that still are, so that a failed assertion names them.
Threads are compared, not counted: the end of one thread of BEFORE cannot hide
another that was left."
  (flet ((new () (set-difference (sb-thread:list-all-threads) before)))
    (dp-wait-until (lambda () (endp (new))))
    (new)))

(defun ls-named-threads (fragment)
  (remove-if-not (lambda (thread)
                   (let ((name (sb-thread:thread-name thread)))
                     (and (stringp name) (search fragment name))))
                 (sb-thread:list-all-threads)))

(defun ls-hunchentoot-threads (port)
  (remove-if-not (lambda (thread)
                   (let ((name (sb-thread:thread-name thread)))
                     (and (stringp name)
                          (search "hunchentoot-listener" name)
                          (serapeum:string-suffix-p (format nil ":~D" port) name))))
                 (sb-thread:list-all-threads)))

(defun ls-header (headers name)
  (cdr (assoc name headers :test #'string=)))

(defun ls-occurrences (needle text)
  (serapeum:nlet scan ((start 0) (count 0))
    (let ((found (search needle text :start2 start)))
      (if found
          (scan (1+ found) (1+ count))
          count))))

(defun ls-refused? (port)
  (eq :refused (nth-value 1 (hc-exchange port "" :timeout 1))))

(defun ls-seconds (thunk)
  "The real seconds THUNK takes, and its values after that."
  (let ((start (get-internal-real-time)))
    (let ((values (multiple-value-list (funcall thunk))))
      (values (/ (- (get-internal-real-time) start) internal-time-units-per-second 1.0)
              values))))

(defun ls-call-capturing (thunk)
  "Call THUNK with *STANDARD-OUTPUT* and *ERROR-OUTPUT* bound to string
streams in this thread AND with their global values set to the same streams,
so that a thread made inside THUNK, which sees the global values, writes
there too. Returns the ERROR THUNK signalled or NIL, then the text of each
stream. The global values are restored afterwards."
  (let ((out (make-string-output-stream))
        (err (make-string-output-stream))
        (old-out (sb-ext:symbol-global-value '*standard-output*))
        (old-err (sb-ext:symbol-global-value '*error-output*))
        (condition nil))
    (unwind-protect
         (progn
           (setf (sb-ext:symbol-global-value '*standard-output*) out
                 (sb-ext:symbol-global-value '*error-output*) err)
           (let ((*standard-output* out) (*error-output* err))
             (setf condition (handler-case (progn (funcall thunk) nil)
                               (error (c) c)))))
      (setf (sb-ext:symbol-global-value '*standard-output*) old-out
            (sb-ext:symbol-global-value '*error-output*) old-err))
    (values condition (get-output-stream-string out) (get-output-stream-string err))))

;;; Serving

(define-test listener-serves-what-the-handler-returns
  (let ((log (make-ls-log)))
    (ls-with-listener (listener port (ls-handler log))
      (multiple-value-bind (status headers body) (hc-get port "/x?a=1")
        (is = 200 status)
        (is equal "yes" (ls-header headers "x-test"))
        (is equal "text/plain" (ls-header headers "content-type"))
        (is equal "hello" body))
      (hc-get port "/y")
      (hc-exchange port (format nil "POST /z HTTP/1.1~C~CHost: x~C~CContent-Length: 0~C~C~C~C"
                                #\Return #\Linefeed #\Return #\Linefeed
                                #\Return #\Linefeed #\Return #\Linefeed))
      ;; The first entry is the self-probe.
      (is equal '((:get "/x" "a=1") (:get "/y" nil) (:post "/z" nil))
          (rest (ls-entries log))))))

(define-test listener-self-probe-reached-the-handler-before-start-returned
  (let ((log (make-ls-log)))
    (ls-with-listener (listener port (ls-handler log))
      (let ((entries (ls-entries log)))
        (true entries)
        (is equal '(:get "/health" nil) (first entries))
        (true (every (lambda (entry) (equal entry '(:get "/health" nil))) entries))))))

(define-test listener-start-returns-only-after-the-probe-went-through-the-handler
  (let ((log (make-ls-log))
        (port (hc-free-port)))
    (let ((listener (start-listener! (lambda (arrival)
                                       (sleep 0.3)
                                       (ls-log! log (ls-request arrival))
                                       (list 200 '() ""))
                                     :address "127.0.0.1" :port port :max-threads 4
                                     :io-timeout-seconds 2 :context (ls-context))))
      (unwind-protect
           (is equal '((:get "/health" nil)) (ls-entries log))
        (stop-listener! listener (ls-context))))))

;;; Timeouts (ADR 0015 AC 12)

(define-test listener-timeouts-are-the-configured-ones-and-the-global-is-untouched
  (let ((global hunchentoot:*default-connection-timeout*)
        (log (make-ls-log)))
    (ls-with-listener (listener port (ls-handler log) :io-timeout-seconds 1)
      (multiple-value-bind (read write) (listener-timeouts listener)
        (is = 1 read)
        (is = 1 write))
      (let ((client (hc-open port)))
        (unwind-protect
             (multiple-value-bind (seconds results)
                 (ls-seconds (lambda () (hc-read-all client :timeout 5)))
               (is eq :closed (second results))
               (true (<= 0.8 seconds 2.5)))
          (hc-close client))))
    (is = global hunchentoot:*default-connection-timeout*)
    (is = 20 (sb-ext:symbol-global-value 'hunchentoot:*default-connection-timeout*))))

(define-test listener-two-listeners-report-their-own-timeouts
  (let ((log (make-ls-log)))
    (ls-with-listener (one port-one (ls-handler log) :io-timeout-seconds 1)
      (ls-with-listener (three port-three (ls-handler log) :io-timeout-seconds 3)
        (is equal '(1 1) (multiple-value-list (listener-timeouts one)))
        (is equal '(3 3) (multiple-value-list (listener-timeouts three)))
        (is = 200 (hc-get port-one "/a"))
        (is = 200 (hc-get port-three "/a"))))))

(define-test listener-closes-an-incomplete-request-at-the-timeout-without-calling-the-handler
  (let ((log (make-ls-log)))
    (ls-with-listener (listener port (ls-handler log) :io-timeout-seconds 1)
      (let ((before (length (ls-entries log)))
            (half-line (hc-open port))
            (no-blank-line (hc-open port)))
        (unwind-protect
             (progn
               (hc-send half-line "GET /half HT")
               (hc-send no-blank-line
                        (format nil "GET /header HTTP/1.1~C~CHost: x~C~C"
                                #\Return #\Linefeed #\Return #\Linefeed))
               (multiple-value-bind (seconds results)
                   (ls-seconds (lambda () (hc-read-all half-line :timeout 5)))
                 (is eq :closed (second results))
                 (true (<= 0.8 seconds 2.5)))
               (multiple-value-bind (seconds results)
                   (ls-seconds (lambda () (hc-read-all no-blank-line :timeout 5)))
                 (is eq :closed (second results))
                 (true (<= 0 seconds 2.5))))
          (hc-close half-line)
          (hc-close no-blank-line))
        (is = before (length (ls-entries log)))))))

;;; One request per connection (ADR 0015 AC 11)

(define-test listener-serves-one-request-per-connection
  (let ((log (make-ls-log)))
    (ls-with-listener (listener port (ls-handler log))
      (let ((text (hc-exchange port (concatenate 'string
                                                 (hc-request-text :get "/one")
                                                 (hc-request-text :get "/two")))))
        (is = 1 (ls-occurrences "HTTP/1.1 200" text))
        (is equal "Close" (ls-header (nth-value 1 (hc-parse-response text)) "connection"))
        (is equal '((:get "/one" nil)) (rest (ls-entries log)))))))

;;; The limits

(define-test listener-passes-both-limits-and-turns-persistent-connections-off
  (let ((log (make-ls-log))
        (taskmaster-reader (find-symbol "ACCEPTOR-TASKMASTER" "HUNCHENTOOT")))
    (true (fboundp taskmaster-reader))
    (let ((port (hc-free-port)))
      (let ((listener
              (start-listener!
               (lambda (arrival)
                 (when (string= (getf arrival :target) "/limits")
                   (let ((taskmaster (funcall taskmaster-reader hunchentoot:*acceptor*)))
                     (ls-log! log (list (hunchentoot:taskmaster-max-thread-count taskmaster)
                                        (hunchentoot:taskmaster-max-accept-count taskmaster)
                                        (hunchentoot:acceptor-persistent-connections-p
                                         hunchentoot:*acceptor*)))))
                 (list 200 '() "ok"))
               :address "127.0.0.1" :port port :max-threads 5 :io-timeout-seconds 2
               :context (ls-context))))
        (unwind-protect
             (progn (hc-get port "/limits")
                    (is equal '((5 37 nil)) (ls-entries log)))
          (stop-listener! listener (ls-context)))))))

;;; Failures of start-listener!

(define-test listener-bind-failure-on-a-port-another-listener-holds
  (let ((log (make-ls-log)))
    (ls-with-listener (first-listener port (ls-handler log))
      (let ((before (sb-thread:list-all-threads)))
        (multiple-value-bind (condition out err seconds)
            (let ((start (get-internal-real-time)))
              (multiple-value-bind (condition out err)
                  (ls-call-capturing
                   (lambda ()
                     (start-listener! (ls-handler log) :address "127.0.0.1" :port port
                                                       :max-threads 4 :io-timeout-seconds 2
                                                       :context (ls-context))))
                (values condition out err
                        (/ (- (get-internal-real-time) start)
                           internal-time-units-per-second 1.0))))
          ;; The failure is reported at once, not after a wait for the
          ;; other listener's thread of the same name to end.
          (true (< seconds 2))
          (true (typep condition 'listener-start-failed))
          (when (typep condition 'listener-start-failed)
            (is eq :bind-failed (listener-start-failed-reason condition)))
          (is equal "" out)
          (is equal "" err))
        (is equal '() (ls-threads-left before))
        (is = 200 (hc-get port "/still"))
        (true (listener-alive? first-listener))))))

(define-test listener-bind-failure-on-a-port-a-plain-socket-holds
  (let ((port (hc-free-port))
        (socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (unwind-protect
         (progn
           (setf (sb-bsd-sockets:sockopt-reuse-address socket) t)
           (sb-bsd-sockets:socket-bind socket (sb-bsd-sockets:make-inet-address "127.0.0.1") port)
           (sb-bsd-sockets:socket-listen socket 5)
           (let ((before (sb-thread:list-all-threads)))
             (multiple-value-bind (condition out err)
                 (ls-call-capturing
                  (lambda ()
                    (start-listener! (ls-handler (make-ls-log)) :address "127.0.0.1"
                                                                :port port :max-threads 4
                                                                :io-timeout-seconds 2
                                                                :context (ls-context))))
               (true (typep condition 'listener-start-failed))
               (when (typep condition 'listener-start-failed)
                 (is eq :bind-failed (listener-start-failed-reason condition)))
               (is equal "" out)
               (is equal "" err))
             (is equal '() (ls-threads-left before))))
      (sb-bsd-sockets:socket-close socket))))

(define-test listener-start-ends-on-an-abort-or-a-passed-deadline-and-frees-the-port
  (dolist (scenario (list (cons 'konbini.lib.lifecycle:operation-aborted (ls-context :stop? t))
                      (cons 'konbini.lib.lifecycle:operation-deadline-exceeded
                            (ls-context :seconds -1))))
    (let ((port (hc-free-port))
          (before (sb-thread:list-all-threads)))
      (multiple-value-bind (condition out err)
          (ls-call-capturing
           (lambda ()
             (start-listener! (ls-handler (make-ls-log)) :address "127.0.0.1" :port port
                                                         :max-threads 4 :io-timeout-seconds 2
                                                         :context (cdr scenario))))
        (true (typep condition (car scenario)))
        (is equal "" out)
        (is equal "" err))
      (is equal '() (ls-threads-left before))
      (is equal '() (ls-hunchentoot-threads port))
      ;; The port is free at once.
      (let ((listener (start-listener! (ls-handler (make-ls-log)) :address "127.0.0.1"
                                                                  :port port :max-threads 4
                                                                  :io-timeout-seconds 2
                                                                  :context (ls-context))))
        (is eq t (stop-listener! listener (ls-context)))))))

(define-test listener-start-checks-its-arguments
  (let ((handler (ls-handler (make-ls-log))))
    (fail (start-listener! handler :address "127.0.0.1" :port 0 :max-threads 4
                                   :io-timeout-seconds 2 :context (ls-context))
        'type-error)
    (fail (start-listener! handler :address "127.0.0.1" :port 8080 :max-threads 0
                                   :io-timeout-seconds 2 :context (ls-context))
        'type-error)
    (fail (start-listener! handler :address 7 :port 8080 :max-threads 4
                                   :io-timeout-seconds 2 :context (ls-context))
        'type-error)
    (fail (start-listener! handler :address "127.0.0.1" :port 8080 :max-threads 4
                                   :io-timeout-seconds 2 :context nil)
        'type-error)))

;;; Stop

(define-test listener-stop-ends-the-threads-and-refuses-connections
  (let* ((port (hc-free-port))
         (before (length (ls-named-threads "konbini listener")))
         (listener (start-listener! (ls-handler (make-ls-log)) :address "127.0.0.1" :port port
                                                               :max-threads 4 :io-timeout-seconds 2
                                                               :context (ls-context))))
    (true (listener-alive? listener))
    (is = (1+ before) (length (ls-named-threads "konbini listener")))
    ;; Everything is read the moment STOP-LISTENER! returns (before any
    ;; assertion, which is slow enough to hide a stop that did not wait).
    (let* ((result (stop-listener! listener (ls-context)))
           (alive? (listener-alive? listener))
           (konbini-count (length (ls-named-threads "konbini listener")))
           (hunchentoot (ls-hunchentoot-threads port)))
      (is eq t result)
      (false alive?)
      (is = before konbini-count)
      (is equal '() hunchentoot))
    (true (ls-refused? port))
    ;; A second call does nothing and returns true.
    (let ((before (sb-thread:list-all-threads)))
      (is eq t (stop-listener! listener (ls-context)))
      (is equal '() (ls-threads-left before)))))

(define-test listener-two-threads-stopping-at-once-both-get-true
  (let* ((port (hc-free-port))
         (listener (start-listener! (ls-handler (make-ls-log)) :address "127.0.0.1" :port port
                                                               :max-threads 4 :io-timeout-seconds 2
                                                               :context (ls-context)))
         (threads (ls-spawn 2 (lambda ()
                                         (stop-listener! listener (ls-context))))))
    (is equal '(t t) (mapcar #'sb-thread:join-thread threads))
    (true (ls-refused? port))))

(defun ls-spawn (count function)
  "COUNT threads that each call FUNCTION."
  (mapcar (lambda (index)
            (declare (ignore index))
            (sb-thread:make-thread function :name "ls-stopper"))
          (make-list count)))

(define-test listener-request-in-flight-completes-during-shutdown
  (let* ((entered (sb-thread:make-semaphore :name "entered"))
         (release (sb-thread:make-semaphore :name "release"))
         (port (hc-free-port))
         (listener
           (start-listener!
            (lambda (arrival &aux (path (second (ls-request arrival))))
                            (when (string= path "/hold")
                (sb-thread:signal-semaphore entered)
                (sb-thread:wait-on-semaphore release :timeout 10))
              (list 200 '(:content-type "text/plain") "finished"))
            :address "127.0.0.1" :port port :max-threads 4 :io-timeout-seconds 5
            :context (ls-context)))
         (client (hc-open port)))
    (unwind-protect
         (progn
           (hc-send client (hc-request-text :get "/hold"))
           (true (sb-thread:wait-on-semaphore entered :timeout 5))
           (is eq t (stop-listener! listener (ls-context)))
           (true (ls-refused? port))
           (sb-thread:signal-semaphore release)
           (multiple-value-bind (text reason) (hc-read-all client :timeout 5)
             (is eq :closed reason)
             (multiple-value-bind (status headers body) (hc-parse-response text)
               (declare (ignore headers))
               (is = 200 status)
               (is equal "finished" body))))
      (sb-thread:signal-semaphore release)
      (hc-close client)
      (stop-listener! listener (ls-context)))))

(define-test listener-stop-after-the-deadline-returns-nil-and-forces-nothing
  (let* ((log (make-ls-log))
         (port (hc-free-port))
         (listener (start-listener! (ls-handler log) :address "127.0.0.1" :port port
                                                     :max-threads 4 :io-timeout-seconds 2
                                                     :context (ls-context))))
    (unwind-protect
         (progn
           ;; The deadline has passed at once: the stop was asked for, the
           ;; threads had not ended when it was looked at, so NIL.
           (is eq nil (stop-listener! listener (ls-context :seconds -1)))
           ;; Nothing was forced: a later call with time waits it out.
           (is eq t (stop-listener! listener (ls-context)))
           (true (ls-refused? port)))
      (stop-listener! listener (ls-context)))))

;;; The wildcard address

(define-test listener-on-the-wildcard-address-is-probed-through-loopback
  (let ((log (make-ls-log)))
    (ls-with-listener (listener port (ls-handler log) :address "0.0.0.0")
      (is equal '((:get "/health" nil)) (ls-entries log))
      (is = 200 (hc-get port "/wild")))))

;;; Responses pass through

(define-test listener-passes-a-503-with-retry-after-and-a-404-unchanged
  (let ((log (make-ls-log)))
    (let ((handler (lambda (arrival &aux (path (second (ls-request arrival))))
                     (ls-log! log (ls-request arrival))
                     (if (string= path "/busy")
                         (list 503 '(:retry-after "1") "")
                         (list 404 '() "")))))
      (ls-with-listener (listener port handler)
        (multiple-value-bind (status headers body) (hc-get port "/busy")
          (is = 503 status)
          (is equal "1" (ls-header headers "retry-after"))
          (is equal "" body))
        (multiple-value-bind (status headers body) (hc-get port "/nothing")
          (is = 404 status)
          (is equal nil (ls-header headers "retry-after"))
          (is equal "" body))))))

(define-test listener-two-listeners-serve-their-own-handlers
  (let ((a (make-ls-log)) (b (make-ls-log)))
    (ls-with-listener (one port-one (ls-handler a :body "from a"))
      (ls-with-listener (two port-two (ls-handler b :body "from b"))
        (is equal "from a" (nth-value 2 (hc-get port-one "/")))
        (is equal "from b" (nth-value 2 (hc-get port-two "/")))
        (is = 2 (length (ls-entries a)))
        (is = 2 (length (ls-entries b)))))))

;;; The listen function

(define-test listener-listen-function-starts-a-listener-and-returns-its-stop
  (let* ((log (make-ls-log))
         (port (hc-free-port))
         (stop (funcall (make-listen-function)
                        (ls-handler log)
                        (list :address "127.0.0.1" :port port :max-threads 4
                              :io-timeout-seconds 2)
                        (ls-context))))
    (unwind-protect
         (is = 200 (hc-get port "/"))
      (is eq t (funcall stop (ls-context))))
    (true (ls-refused? port))))

;;; Build

(define-test listener-the-build-has-no-ssl-package
  (is eq nil (find-package "CL+SSL")))

(defun ls-serves-on (address client-host)
  "Start a listener on ADDRESS and check that a request to CLIENT-HOST is served."
  (let ((port (hc-free-port))
        (log (make-ls-log)))
    (let ((listener (start-listener! (ls-handler log) :address address :port port
                                     :max-threads 4 :io-timeout-seconds 2
                                     :context (ls-context :seconds 3))))
      (unwind-protect
           (let ((client (hc-open port :host client-host)))
             (unwind-protect
                  (progn (hc-send client (hc-request-text :get "/six"))
                         (is eql 200 (hc-parse-response (hc-read-all client)) address))
               (hc-close client)))
        (stop-listener! listener (ls-context))))))

(define-test listener-serves-on-the-ipv6-loopback
  (ls-serves-on "::1" "::1"))

(define-test listener-serves-on-the-ipv6-unspecified-address
  (ls-serves-on "::" "::1"))

(define-test listener-the-probe-reads-the-answer-before-it-closes
  "A probe that closed first made every start log a failed write. An answer too
large for one write shows it."
  (let ((log (make-ls-log))
        (large (make-string 8000000 :initial-element #\a)))
    (ls-with-listener (listener port (lambda (arrival)
                                       (cond ((getf arrival :notice)
                                              (ls-log! log (getf arrival :notice))
                                              nil)
                                             (t (list 200 '() large)))))
      (sleep 0.3)
      (is equal '() (ls-entries log)))))

(define-test listener-the-probe-goes-to-the-loopback-of-the-family
  (dolist (row '(("0.0.0.0" "127.0.0.1") ("127.0.0.1" "127.0.0.1") ("::" "::1")
                 ("0:0:0:0:0:0:0:0" "::1") ("::1" "::1") ("2001:db8::1" "2001:db8::1")))
    (is string= (second row) (konbini.app::%probe-address (first row)) (first row))))
