;;;; FETCH-ONE-HOP: one request, to an address the caller chose, and how it
;;;; ended. Spike code: read it, never reuse it (spikes/README.org).

(in-package #:fetch-client)

;;; Cancellation: any thread may set the flag; the transfer reads it.

(defstruct (cancel-flag (:constructor make-cancel-flag ()))
  (count 0 :type sb-ext:word))

(defun cancel! (flag)
  (sb-ext:atomic-incf (cancel-flag-count flag))
  flag)

(defun cancelled? (flag)
  (sb-thread:barrier (:read))
  (plusp (cancel-flag-count flag)))

;;; Outcomes

(defstruct answer
  "A response that ended the way its framing says, which is not always a complete
one. With a Content-Length or chunks every octet that the peer framed is here.
Without either, the close of the connection is the end: over plain HTTP a body cut
short looks like a whole one (over TLS a cut is a :TRANSFER-FAILURE). And curl
never says that a compressed body stopped in the middle, whatever its framing:
BODY is then the part that could be inflated.

ADDRESS and PORT are those curl reports it connected to. HEADERS is a list of
(lower-case name . value), in the order received. OCTETS is how many octets of body
curl delivered."
  (status nil :read-only t) (headers nil :read-only t) (body nil :read-only t)
  (address nil :read-only t) (port nil :read-only t)
  (octets 0 :read-only t) (used-proxy? nil :read-only t) (trace nil :read-only t))

(deftype failure-kind ()
  '(member
    :deadline           ; the time for the whole hop ran out
    :cancelled          ; the flag was set
    :too-large          ; more octets than the limit, or too many of trailers,
                        ; or too many on the wire for a body within the limit
    :refused-encoding   ; a Content-Encoding that was not asked for
    :refused-scheme     ; curl's own protocol list refused it
    :refused-url        ; curl could not read the URL
    :refused-userinfo   ; the URL holds a user name or a password
    :wrong-address      ; the connection went to another address; nothing was sent
    :connect-failure    ; no connection (code 6 means a name was looked up!)
    :tls-failure        ; the handshake or the certificate
    :callback-failure   ; a condition in a callback; see FAILURE-CONDITION
    :transfer-failure)) ; anything else: an early close, a bad header or encoding

(defstruct failure
  "A hop that gave no answer. CODE and MESSAGE are curl's, but where the hop has
something better to say: a refusal of its own, or a stop between two calls of
curl, which has no code. ADDRESS and PORT are NIL when no connection was made.
OCTETS is how many octets of body had been delivered when it stopped."
  (kind nil :read-only t :type failure-kind)
  (code nil :read-only t) (message nil :read-only t) (condition nil :read-only t)
  (address nil :read-only t) (port nil :read-only t)
  (octets 0 :read-only t) (used-proxy? nil :read-only t) (trace nil :read-only t))

(define-condition not-a-numeric-address (error)
  ((address :initarg :address :reader not-a-numeric-address-address))
  (:report (lambda (condition stream)
             (format stream "~S is not a numeric address; curl would look it up."
                     (not-a-numeric-address-address condition)))))

(define-condition refused-header (error)
  ((name :initarg :name :reader refused-header-name)
   (why :initarg :why :reader refused-header-why))
  (:report (lambda (condition stream)
             (format stream "the request header ~S ~A" (refused-header-name condition)
                     (refused-header-why condition)))))

(defun answer-header (answer name)
  "The value of the first header NAME (lower case) of ANSWER, or NIL."
  (cdr (assoc name (answer-headers answer) :test #'string=)))

;;; The state of one hop. libcurl calls every callback on the thread that is
;;; inside curl_easy_perform or curl_multi_perform, so a dynamic binding is
;;; enough to find it, and no Lisp object is ever passed through C.

(defstruct hop
  (limit 0 :read-only t) (flag nil :read-only t) (on-chunk nil :read-only t)
  (ends-at nil :read-only t)            ; internal real time, or NIL
  (codings nil :read-only t)            ; those asked for, or :ANY
  (address nil :read-only t) (port nil :read-only t) ; the chosen ones; NIL: any
  (wire-limit nil :read-only t)         ; octets, or NIL
  (trace? nil :read-only t)
  (segments '()) (filled 0)             ; the body so far; see KEEP-OCTETS!
  (octets 0) (headers '())
  (head-status nil)                     ; of the head being read, NIL between two
  (head-complete? nil)                  ; the final head
  (trailer-octets 0) (wire-octets 0)
  (stopped nil) (note nil) (condition nil) (trace '()))

(defvar *hop*)

(defun stop! (hop kind &optional note)
  "Record why HOP is to stop. The first reason stays."
  (unless (hop-stopped hop)
    (setf (hop-stopped hop) kind
          (hop-note hop) note))
  hop)

(defun hop-cancelled? (hop)
  (and (hop-flag hop) (cancelled? (hop-flag hop))))

(defmacro stopping-on-error (stop-value &body body)
  "The value of BODY for C. A Lisp ERROR never unwinds through C: it is kept
in the hop and STOP-VALUE goes to curl. Once one is kept, every later callback
stops as well.

Only ERROR is handled. Any other exit still unwinds through C: a
STORAGE-CONDITION, and what a handler or a restart outside the hop does with a
condition that is no ERROR, such as SB-EXT:TIMEOUT, SB-SYS:DEADLINE-TIMEOUT or a
WARNING. An interrupt (a thread's termination, a timer) does not get here while
curl runs: PERFORM-HOP holds it back."
  `(if (hop-condition *hop*)
       ,stop-value
       (handler-case (progn ,@body)
         (error (condition)
           (setf (hop-condition *hop*) condition)
           ,stop-value))))

(defconstant +write-error+ #xFFFFFFFF
  "CURL_WRITEFUNC_ERROR: never a count that was delivered.")

;;; The body is kept in segments, newest first, all full but the newest. Each is as
;;; large as all before it, up to 1 MiB, so a small body costs little and a large one
;;; few segments, which SBCL's collector does not copy (it moves no object of several
;;; pages). One vector for each write of curl's, 16 KiB, would be copied again and
;;; again.

(defparameter *largest-segment* 1048576)

(defun keep-octets! (hop pointer count)
  "Add the COUNT octets at POINTER to the body of HOP."
  (let* ((newest (first (hop-segments hop)))
         (now (if newest (min count (- (length newest) (hop-filled hop))) 0))
         (rest (- count now)))
    (when (plusp now)
      (copy-octets-into! newest (hop-filled hop) pointer now)
      (incf (hop-filled hop) now))
    (when (plusp rest)
      (let ((fresh (make-array (max rest (min *largest-segment* (hop-octets hop)))
                               :element-type '(unsigned-byte 8))))
        (copy-octets-into! fresh 0 (cffi:inc-pointer pointer now) rest)
        (push fresh (hop-segments hop))
        (setf (hop-filled hop) rest)))))

(defun receive-body! (hop pointer count)
  "Keep the COUNT octets at POINTER. Returns COUNT, or +WRITE-ERROR+ once the limit
is passed."
  (incf (hop-octets hop) count)
  (cond ((> (hop-octets hop) (hop-limit hop))
         (stop! hop :too-large)
         (setf (hop-segments hop) '())
         +write-error+)
        (t
         (when (hop-on-chunk hop)
           (funcall (hop-on-chunk hop) (copy-octets pointer count)))
         (keep-octets! hop pointer count)
         count)))

;;; LIMIT counts what the body inflates to. A peer can send without end and never
;;; add to it: a chunk extension, or deflate blocks that hold nothing. So what
;;; arrives is counted as well, before anything is taken off it. curl gives that to
;;; its debug callback only.

(defun wire-limit (limit)
  "The most octets accepted from the connection, under TLS, for a body of LIMIT.
Twelve for an octet of body is the most an honest response needs: one octet,
deflated and flushed alone, is 7, and a chunk of 7 has 5 octets of framing (not
compressed, it is 6 in all). 320 KiB is for the rest: 300 of heads, where curl
itself stops, 16 of trailers, and the ends of the gzip and chunk formats."
  (+ (* 12 limit) (* 320 1024)))

(defun receive-wire! (hop count)
  "Count COUNT octets that arrived."
  (incf (hop-wire-octets hop) count)
  (when (and (hop-wire-limit hop) (> (hop-wire-octets hop) (hop-wire-limit hop)))
    (stop! hop :too-large
           (format nil "more than ~D octets on the wire for a body of at most ~D"
                   (hop-wire-limit hop) (hop-limit hop)))))

;;; curl decodes every coding it was built with, whether the request asked for
;;; it or not, so the hop holds the response to what was asked.

(defun coding-names (text)
  "The codings that TEXT, the value of an Accept-Encoding or Content-Encoding
field, names: lower case, without parameters, x-gzip as gzip (RFC 9110)."
  (mapcar (lambda (name) (if (string= "x-gzip" name) "gzip" name))
          (remove "" (mapcar (lambda (part)
                               (string-downcase
                                (string-trim '(#\Space #\Tab)
                                             (subseq part 0 (position #\; part)))))
                             (uiop:split-string text :separator ","))
                  :test #'string=)))

(defun hold-to-codings! (hop value)
  "Stop HOP when VALUE, of a Content-Encoding field, names a coding that was not
asked for. \"identity\" is no coding."
  (unless (eq :any (hop-codings hop))
    (let ((strangers (set-difference (coding-names value)
                                     (cons "identity" (hop-codings hop))
                                     :test #'string=)))
      (when strangers
        (stop! hop :refused-encoding
               (format nil "Content-Encoding ~S was not asked for" value))))))

(defun receive-header-line! (hop line)
  "Keep a LINE of a head. curl delivers the head of every interim (1xx) response
as well, and the status line of the next one starts again. Only the first line of
a head is a status line: \"HTTP/x: 100\" further down is a field like any other.
101 is final, as curl takes it, since the hop never asks for an upgrade. The
codings of every head are checked, since curl sets up its decoders from any of
them."
  (cond ((and (null (hop-head-status hop)) (uiop:string-prefix-p "HTTP/" line))
         (let ((space (position #\Space line)))
           (setf (hop-head-status hop)
                 (or (and space (parse-integer line :start space :junk-allowed t)) 0)
                 (hop-headers hop) '())))
        ((string= "" line)
         (let ((status (or (hop-head-status hop) 0)))
           (if (and (<= 100 status 199) (/= 101 status))
               (setf (hop-head-status hop) nil)
               (setf (hop-head-complete? hop) t))))
        ((position #\: line)
         (let* ((colon (position #\: line))
                (name (string-downcase (subseq line 0 colon)))
                (value (string-trim '(#\Space #\Tab) (subseq line (1+ colon)))))
           (push (cons name value) (hop-headers hop))
           (when (string= "content-encoding" name)
             (hold-to-codings! hop value)))))
  line)

;;; After the head of the final response the header callback gets the trailers of
;;; a chunked body. Nobody reads them. They have a cap of their own and do not
;;; count against LIMIT: that is the size of body the caller wants, which may be
;;; large, while curl keeps every trailer line in memory until the handle is
;;; gone. 16 KiB is far more than any trailer field in use needs.

(defparameter *trailer-limit* 16384 "The most octets of trailers accepted.")

(defun receive-trailer! (hop count)
  "Count COUNT octets of trailers. They are not copied."
  (incf (hop-trailer-octets hop) count)
  (when (> (hop-trailer-octets hop) *trailer-limit*)
    (stop! hop :too-large
           (format nil "more than ~D octets of trailers" *trailer-limit*))))

(defun check-connection! (hop address port)
  "Stop HOP unless ADDRESS and PORT, which curl says it connected to, are those
chosen."
  (unless (or (null (hop-address hop))
              (and (same-address? address (hop-address hop)) (= port (hop-port hop))))
    (stop! hop :wrong-address
           (format nil "connected to ~A port ~D, not to ~A port ~D; no request was sent"
                   address port (hop-address hop) (hop-port hop)))))

(cffi:defcallback on-body :size
    ((data :pointer) (size :size) (count :size) (user :pointer))
  (declare (ignore user))
  (stopping-on-error +write-error+
    (if (hop-stopped *hop*)
        +write-error+
        (receive-body! *hop* data (* size count)))))

(cffi:defcallback on-header :size
    ((data :pointer) (size :size) (count :size) (user :pointer))
  (declare (ignore user))
  (stopping-on-error +write-error+
    (let ((octets (* size count)))
      (if (hop-head-complete? *hop*)
          (receive-trailer! *hop* octets)
          (receive-header-line!
           *hop* (string-right-trim '(#\Return #\Newline)
                                    (octets-to-text (copy-octets data octets)))))
      (if (hop-stopped *hop*) +write-error+ octets))))

(cffi:defcallback on-progress :int
    ((user :pointer) (download-total :int64) (downloaded :int64)
     (upload-total :int64) (uploaded :int64))
  (declare (ignore user download-total downloaded upload-total uploaded))
  (stopping-on-error 1
    (when (hop-cancelled? *hop*)
      (stop! *hop* :cancelled))
    (if (hop-stopped *hop*) 1 0)))

;;; curl calls this one once the connection, TLS included, is made and before it
;;; sends the request.
(cffi:defcallback on-connected :int
    ((user :pointer) (address :pointer) (local-address :pointer)
     (port :int) (local-port :int))
  (declare (ignore user local-address local-port))
  (stopping-on-error 1
    (check-connection! *hop* (cffi:foreign-string-to-lisp address) port)
    (if (hop-stopped *hop*) 1 0)))

;;; The debug callback: curl's own account (0), the octets that arrive, of a head
;;; (1) or of a body as it is framed (3), and the request (2). It is given a pointer
;;; to curl's buffer, so counting copies nothing. curl ignores what it returns, so an
;;; error or a stop in it is kept, and the next callback or the next turn of DRIVE!
;;; stops the transfer.
(cffi:defcallback on-trace :int
    ((handle :pointer) (type :int) (data :pointer) (size :size) (user :pointer))
  (declare (ignore handle user))
  (stopping-on-error 0
    (when (member type '(1 3))
      (receive-wire! *hop* size))
    (let ((mark (and (hop-trace? *hop*) (case type (0 "* ") (2 "> ")))))
      (when mark
        (push (format nil "~A~A" mark
                      (string-right-trim '(#\Return #\Newline)
                                         (octets-to-text (copy-octets data size))))
              (hop-trace *hop*))))
    0))

;;; Options

(defun connect-to-entry (address port)
  "The CURLOPT_CONNECT_TO entry that sends every connection of the handle to
ADDRESS and PORT. The first two fields are empty, which matches any host and
any port of the URL, so there is no name to get wrong and nothing that can
fall through to the system resolver."
  (format nil (ecase (numeric-address-family address)
                (4 "::~A:~D")
                (6 "::[~A]:~D"))
          address port))

;;; Request headers

(defparameter *own-headers*
  '("host" "content-length" "transfer-encoding" "connection" "accept-encoding"
    "te" "trailer" "upgrade" "expect" "keep-alive" "proxy-connection")
  "Fields a caller may not give. Host is the name the URL, SNI and the certificate
check use. The next two would give a GET a body, or a second request hidden in one.
Accept-Encoding has an argument of its own, which the refusal of codings rests on.
The others speak of the connection, which is the hop's.")

(defun token? (text)
  "True when TEXT is a token of RFC 9110, which is what a field name must be."
  (and (string/= "" text)
       (every (lambda (character)
                (or (and (< (char-code character) 128) (alphanumericp character))
                    (find character "!#$%&'*+-.^_`|~")))
              text)))

(defun field-text? (text)
  "True when TEXT can be a field's value: no control character but the tab, so no CR,
LF or NUL, and nothing that is not one octet."
  (every (lambda (character)
           (or (char= #\Tab character)
               (<= 32 (char-code character) 126)
               (<= 128 (char-code character) 255)))
         text))

(defun header-line (name value)
  "The entry of CURLOPT_HTTPHEADER for a field. curl takes \"Name:\" as an order to
leave its own field out, and \"Name;\" as a field without a value. Signals
REFUSED-HEADER."
  (flet ((refuse! (why) (error 'refused-header :name name :why why)))
    (check-type name string)
    (check-type value string)
    (cond ((not (token? name)) (refuse! "has a name that is not a token"))
          ((member name *own-headers* :test #'string-equal) (refuse! "is the hop's own"))
          ((not (field-text? value))
           (refuse! "has a value with a control character, or one past Latin-1"))
          ((string= "" (string-trim '(#\Space #\Tab) value)) (format nil "~A;" name))
          (t (format nil "~A: ~A" name value)))))

(defun set-transport-options! (handle url connect-to error-buffer
                               &key limit deadline accept-encoding ca-file
                                    early-size-check? headers)
  (flet ((option! (name value) (set-option! handle name value)))
    (option! :url url)
    (option! :error-buffer error-buffer)
    ;; Where it connects.
    (option! :connect-to connect-to)
    (option! :proxy "")
    (option! :no-proxy "*")
    (option! :protocols "http,https")
    ;; Belt and braces: it is asked only when curl follows a redirect, which the
    ;; next line forbids, and then PROTOCOLS is asked as well.
    (option! :redirect-protocols "http,https")
    (option! :follow-location 0)
    (option! :pre-request-function (cffi:callback on-connected))
    ;; No credentials: a URL that holds some is refused, .netrc is not read.
    (option! :disallow-userinfo 1)
    (option! :netrc 0)
    (when headers
      (option! :http-header headers))
    ;; One request, one connection, HTTP/1.1.
    (option! :http-version 2)
    (option! :fresh-connect 1)
    (option! :forbid-reuse 1)
    ;; TLS. Setting CAPATH to NULL drops the directory curl was built with.
    (option! :ssl-verify-peer 1)
    (option! :ssl-verify-host 2)
    (when ca-file
      (option! :ca-info (namestring ca-file))
      (option! :ca-path nil))
    ;; Bounds. TIMEOUT_MS 0 would mean no limit, and CEILING of a positive
    ;; number is never 0.
    (option! :no-signal 1)
    (option! :timeout-ms (ceiling (* 1000 deadline)))
    (when early-size-check?
      (option! :max-file-size limit))
    (when accept-encoding
      (option! :accept-encoding accept-encoding))
    ;; Callbacks.
    (option! :write-function (cffi:callback on-body))
    (option! :header-function (cffi:callback on-header))
    (option! :transfer-info-function (cffi:callback on-progress))
    (option! :no-progress 0)
    (option! :debug-function (cffi:callback on-trace))
    (option! :verbose 1)
    handle))

;;; How it ended

(defun failure-kind-of (hop code connected?)
  "Why the hop ended without an answer, or NIL when it has one. What the hop
recorded comes before CODE: curl has one code for every stop. Code 1 is a
refused scheme only when no connection was made: curl also gives it for an
HTTP/0.9 response. So with 67, a user name in the URL, which a server's refusal to
log in gives as well."
  (cond ((hop-condition hop) :callback-failure)
        ((hop-stopped hop))
        (t (case code
             (0 nil)
             (1 (if connected? :transfer-failure :refused-scheme))
             (3 :refused-url)
             ((6 7) :connect-failure)
             (28 :deadline)
             (63 :too-large)
             (67 (if connected? :transfer-failure :refused-userinfo))
             ((35 53 54 58 59 60 64 66 77 80 82 83 90 91 98 101) :tls-failure)
             (t :transfer-failure)))))

(defun body-of (hop)
  "The body, as one octet vector. Each segment is let go as it is copied."
  (let ((newest (first (hop-segments hop))))
    (if (and newest (= (hop-filled hop) (length newest) (hop-octets hop)))
        newest                          ; the only one, and full
        (let ((body (make-array (hop-octets hop) :element-type '(unsigned-byte 8))))
          (serapeum:nlet next ((end (hop-octets hop)) (count (hop-filled hop)))
            (if (plusp end)
                (let ((start (- end count)))
                  (replace body (pop (hop-segments hop))
                           :start1 start :end1 end)
                  (next start (length (first (hop-segments hop)))))
                body))))))

(defun outcome (hop handle code error-buffer)
  "The ANSWER or the FAILURE of HOP. CODE is NIL when curl did not end it."
  (let* ((address (primary-ip handle))
         (connected? (and (or address (plusp (connection-count handle))) t))
         (kind (failure-kind-of hop code connected?))
         (trace (reverse (hop-trace hop))))
    (if kind
        (let ((text (cffi:foreign-string-to-lisp error-buffer)))
          (make-failure :kind kind :code code
                        :message (cond ((hop-note hop))
                                       ((string/= "" text) text)
                                       (code (easy-strerror code)))
                        :condition (hop-condition hop)
                        :address address :port (and address (primary-port handle))
                        :octets (hop-octets hop) :used-proxy? (used-proxy? handle)
                        :trace trace))
        (make-answer :status (response-code handle)
                     :headers (reverse (hop-headers hop))
                     :body (body-of hop)
                     :address address :port (and address (primary-port handle))
                     :octets (hop-octets hop) :used-proxy? (used-proxy? handle)
                     :trace trace))))

;;; Performing. curl_easy_perform gives the hop no say until curl calls back:
;;; about once a second while a body is stalled, and not at all before the
;;; connection is made. So the hop drives the transfer itself, through a multi
;;; handle, and looks at the flag and the clock at every turn. A turn is short
;;; because nothing wakes curl_multi_poll when the flag is set; the other way,
;;; curl_multi_wakeup, would put the multi handle into the flag, and a lock
;;; around both, so that no CANCEL! reaches a handle that is gone.

(defparameter *turn-milliseconds* 50 "The longest curl may wait in one turn.")

(defun milliseconds-left (hop)
  "Until the deadline of HOP, rounded up; not positive once it has passed."
  (ceiling (* 1000 (- (hop-ends-at hop) (get-internal-real-time)))
           internal-time-units-per-second))

(defun drive! (multi hop take-interrupts!)
  "Run the one transfer of MULTI. Returns curl's code for how it ended, or NIL
when it was stopped between two calls of curl; HOP then says why."
  (serapeum:nlet turn ()
    (funcall take-interrupts!)
    (cond ((or (hop-condition hop) (hop-stopped hop)) nil)
          ((hop-cancelled? hop)
           (stop! hop :cancelled "cancelled between two calls of curl")
           nil)
          ((not (plusp (milliseconds-left hop)))
           (stop! hop :deadline "the deadline passed between two calls of curl")
           nil)
          (t
           (multi-perform! multi)
           (or (multi-finished-code multi)
               (progn
                 (multi-poll! multi (max 0 (min *turn-milliseconds* (milliseconds-left hop))))
                 (turn)))))))

(defmacro with-resource ((variable create free!) &body body)
  "Run BODY with VARIABLE bound to what CREATE returns, and then call FREE! on
it. CREATE runs inside the protection; use it where interrupts are held back,
or one could come between its return and the assignment."
  `(let ((,variable nil))
     (unwind-protect
          (progn (setf ,variable ,create)
                 ,@body)
       (when ,variable
         (,free! ,variable)))))

(defvar *tweak* nil
  "For the probes: a function called on the handle when all its options are set, so
that one of them can be taken away from the real hop.")

(defun perform-hop (hop url address port way headers options)
  "Interrupts are held back from before the first handle is made until the last
is freed. WAY :MULTI takes them once a turn, between two calls of curl, so none
can unwind through C and none waits longer than a turn and the callbacks in it.
WAY :EASY takes them inside curl_easy_perform, as a plain call would: it is kept
to show the difference."
  (let ((*hop* hop))
    (cffi:with-foreign-object (error-buffer :char 256)
      (setf (cffi:mem-aref error-buffer :char 0) 0)
      (sb-sys:without-interrupts
        ;; The cleanups run inside the binding of *HOP*: curl may call the trace
        ;; callback while it closes the connection.
        (with-resource (connect-to (slist-of-one (connect-to-entry address port))
                                   slist-free-all!)
          (with-resource (multi (and (eq :multi way) (multi-init!)) multi-cleanup!)
            (with-resource (header-list (and headers (slist-of headers)) slist-free-all!)
              (with-resource (handle (easy-init!) easy-cleanup!)
                (apply #'set-transport-options! handle url connect-to error-buffer
                       :headers header-list options)
                (when *tweak*
                  (funcall *tweak* handle))
                (ecase way
                  (:multi
                   (with-resource (added (multi-add! multi handle)
                                         (lambda (handle) (multi-remove! multi handle)))
                     (outcome hop added
                              (drive! multi hop (lambda () (sb-sys:with-local-interrupts nil)))
                              error-buffer)))
                  (:easy
                   (outcome hop handle
                            (sb-sys:with-local-interrupts (perform! handle))
                            error-buffer)))))))))))

(defun fetch-one-hop (url address port
                      &key (limit 1048576) (deadline 10) flag headers
                           (accept-encoding "gzip, deflate") ca-file on-chunk
                           trace? (early-size-check? t) (way :multi))
  "GET URL over one new connection to ADDRESS (numeric, as text) and PORT, and
return an ANSWER or a FAILURE. The URL keeps its name, which is what SNI, the
certificate check and the Host header use; nothing is looked up. Redirects are
not followed. No request is sent unless the connection is to ADDRESS and PORT, and
none to a URL that holds a user name or a password.

LIMIT             the most octets of body accepted, after decompression. What may
                  arrive on the wire follows from it: see WIRE-LIMIT
DEADLINE          seconds for the whole hop; any positive real
FLAG              a CANCEL-FLAG another thread may CANCEL!; it is read in every
                  phase, at least every *TURN-MILLISECONDS*
HEADERS           more fields of the request, a list of (name . value), for example
                  ((\"If-None-Match\" . \"\\\"x\\\"\")). Signals REFUSED-HEADER for a name
                  that is not a token or is in *OWN-HEADERS*, and for a value with a
                  CR, an LF, a NUL or another control character
ACCEPT-ENCODING   what to ask for. curl decodes whatever it can, asked or not,
                  so a response with a coding that is not named here is refused
                  before any of its body is delivered. NIL asks for nothing,
                  decodes nothing and refuses nothing: the body comes as sent.
                  \"\" asks for all that curl can decode, and refuses nothing
CA-FILE           the only trust anchors, in PEM; NIL for curl's default
ON-CHUNK          called with each octet vector as it arrives, inside the
                  write callback, with C on the stack and interrupts held back.
                  An ERROR in it ends the hop as :CALLBACK-FAILURE. Only ERROR
                  is caught: SB-EXT:TIMEOUT, SB-SYS:DEADLINE-TIMEOUT, or a
                  WARNING that a handler of the caller's leaves by, unwinds
                  through C. So no deadline, no wait and no handler that exits
                  for such a condition belongs around or in it
TRACE?            keep curl's own account of the transfer in the outcome
EARLY-SIZE-CHECK? also give LIMIT to curl (CURLOPT_MAXFILESIZE); NIL leaves the
                  limit to the write callback alone
WAY               :MULTI drives the transfer turn by turn; :EASY leaves it to
                  curl_easy_perform, where an unmade connection cannot be
                  cancelled and an interrupt unwinds through C"
  (check-type url string)
  (check-type address string)
  (check-type port (integer 1 65535))
  (check-type limit (integer 1))
  (check-type deadline (real (0)))
  (check-type flag (or null cancel-flag))
  (check-type way (member :multi :easy))
  (check-type headers list)
  (unless (numeric-address-family address)
    (error 'not-a-numeric-address :address address))
  (let ((header-lines (mapcar (lambda (header) (header-line (car header) (cdr header)))
                              headers)))
    (cond ((find #\Nul url)
           ;; C would read the URL only as far as the NUL.
           (make-failure :kind :refused-url :message "the URL holds a NUL"))
          ((and flag (cancelled? flag))
           (make-failure :kind :cancelled :message "cancelled before it began"))
          (t
           (ensure-global-init!)
           (perform-hop (make-hop :limit limit :flag flag :on-chunk on-chunk
                                  :address address :port port
                                  :wire-limit (wire-limit limit) :trace? trace?
                                  :ends-at (+ (get-internal-real-time)
                                              (ceiling (* deadline internal-time-units-per-second)))
                                  :codings (if (member accept-encoding '(nil "") :test #'equal)
                                               :any
                                               (coding-names accept-encoding)))
                        url address port way header-lines
                        (list :limit limit :deadline deadline
                              :accept-encoding accept-encoding :ca-file ca-file
                              :early-size-check? early-size-check?))))))

(defun observe-outcome (outcome)
  "Print what OUTCOME holds, one observation a line, and return it."
  (etypecase outcome
    (answer
     (observe "answer, status" (answer-status outcome))
     (observe "headers" (answer-headers outcome))
     (observe "body octets" (length (answer-body outcome)))
     (observe "connected to" (list (answer-address outcome) (answer-port outcome)))
     (observe "used a proxy" (answer-used-proxy? outcome)))
    (failure
     (observe "failure" (failure-kind outcome))
     (observe "curl's code" (failure-code outcome))
     (observe "curl's message" (failure-message outcome))
     (observe "condition" (and (failure-condition outcome)
                               (princ-to-string (failure-condition outcome))))
     (observe "body octets delivered" (failure-octets outcome))
     (observe "connected to" (list (failure-address outcome) (failure-port outcome)))
     (observe "used a proxy" (failure-used-proxy? outcome))))
  outcome)
