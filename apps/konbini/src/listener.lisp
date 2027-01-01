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
;;;; - The head of a request is at most 16384 octets, counted while it is read, and a
;;;;   longer one is answered 431 by the application: see "The request head".
;;;; - The Host header is read before Clack, which splits it at colons: a
;;;;   malformed one is answered 400, and a bracketed IPv6 address is served
;;;;   without Clack's request conversion.
;;;; - No response has a Server header, and one with no Content-Type gets none
;;;;   (Hunchentoot would call it text/html).
;;;; - Nothing is printed (CD-14): a warning on a request thread and a response
;;;;   that cannot be written are handed to the handler as notices.
;;;; - Nothing but ERROR, WARNING and REQUEST-HEAD-TOO-LARGE, which is neither, is
;;;;   handled, on the listener's thread or on a request thread.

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

;;; The request head: the request line and the header lines, through the empty line
;;; that ends them. Hunchentoot reads a line of any length, so the bound is in the stream
;;; it reads from (ADR 0003, "Request limits"; FL-APP-24).

(defconstant +head-octets+ 16384
  "The most octets of a request's head, its empty line included.")

(define-condition request-head-too-large (condition)
  ((stream :initarg :stream :reader request-head-too-large-stream
           :documentation "The connection's own stream, to answer on."))
  (:documentation "The head of a request needs more than +HEAD-OCTETS+ octets. It is
signalled with ERROR and yet is no ERROR: Hunchentoot handles every ERROR of a
connection by closing it, nearer than any handler of this file."))

(defclass head-bounded-stream (sb-gray:fundamental-binary-input-stream
                               sb-gray:fundamental-binary-output-stream)
  ((connection :initarg :connection :reader %bounded-connection
               :documentation "The connection's own stream.")
   (octets :initform 0 :accessor %head-octets-read
           :documentation "The octets of the head read so far, or NIL once it has ended.")
   (ending :initform 0 :accessor %head-ending
           :documentation "How many octets of CR LF CR LF the last ones read are."))
  (:documentation "A connection whose input is bounded until the head of its one request
has been read, and which is the connection itself in every other way. The thread of the
connection alone uses it."))

(defun %bound-head (connection)
  "CONNECTION, a binary stream for input and output, with the bound on the head."
  (make-instance 'head-bounded-stream :connection connection))

(defun %connection-of (stream)
  "The connection under STREAM when it is a HEAD-BOUNDED-STREAM, else STREAM."
  (if (typep stream 'head-bounded-stream)
      (%bounded-connection stream)
      stream))

(defun %next-ending (ending octet)
  "How many octets of CR LF CR LF end what has been read, when ENDING did before
OCTET. Chunga ends a line at CR LF and at nothing else, so LF LF ends no head. A head
that it ends at a line of white space is not seen to end here: %BODY-READER reads past
this stream."
  (cond ((= octet 13) (if (= ending 2) 3 1))
        ((and (= octet 10) (oddp ending)) (1+ ending))
        (t 0)))

(defun %note-head-octet! (stream octet)
  "Count OCTET, read from STREAM's connection, as one of the head."
  (let ((ending (%next-ending (%head-ending stream) octet)))
    (setf (%head-ending stream) ending
          (%head-octets-read stream) (if (= ending 4)
                                         nil
                                         (1+ (%head-octets-read stream))))))

(defmethod sb-gray:stream-read-byte ((stream head-bounded-stream))
  "The next octet, or :EOF. REQUEST-HEAD-TOO-LARGE in place of reading the octet past
the bound."
  (let ((octets (%head-octets-read stream))
        (connection (%bounded-connection stream)))
    (when (and octets (>= octets +head-octets+))
      (error 'request-head-too-large :stream connection))
    (let ((octet (read-byte connection nil :eof)))
      (when (and octets (integerp octet))
        (%note-head-octet! stream octet))
      octet)))

(defmethod sb-gray:stream-read-sequence ((stream head-bounded-stream) sequence
                                         &optional (start 0) end)
  "As READ-SEQUENCE: an octet at a time while the head lasts."
  (let ((end (or end (length sequence))))
    (nlet next ((index start))
      (cond ((>= index end) index)
            ((null (%head-octets-read stream))
             (read-sequence sequence (%bounded-connection stream) :start index :end end))
            (t (let ((octet (read-byte stream nil nil)))
                 (if octet
                     (progn (setf (elt sequence index) octet)
                            (next (1+ index)))
                     index)))))))

(defmethod stream-element-type ((stream head-bounded-stream))
  '(unsigned-byte 8))

(defmethod sb-gray:stream-listen ((stream head-bounded-stream))
  (listen (%bounded-connection stream)))

(defmethod sb-gray:stream-write-byte ((stream head-bounded-stream) octet)
  (write-byte octet (%bounded-connection stream)))

(defmethod sb-gray:stream-write-sequence ((stream head-bounded-stream) sequence
                                          &optional (start 0) end)
  (write-sequence sequence (%bounded-connection stream) :start start :end end))

(defmethod sb-gray:stream-force-output ((stream head-bounded-stream))
  (force-output (%bounded-connection stream)))

(defmethod sb-gray:stream-finish-output ((stream head-bounded-stream))
  (finish-output (%bounded-connection stream)))

(defmethod close ((stream head-bounded-stream) &key abort)
  "Close the connection too."
  (close (%bounded-connection stream) :abort abort)
  (call-next-method))

;;; The request body. Hunchentoot's chunked reader (Chunga) allocates a buffer
;;; of each announced chunk's size before it gives out one octet, so a client's
;;; "FFFFFFFF" would cost 4 GiB before any limit is looked at. The chunked
;;; coding is therefore read here, from the stream under Chunga's, a piece at a
;;; time.
;;;
;;; The chunked coding as it is read: a chunk-size line is 1 to 16 hexadecimal
;;; digits, then optional white space, then nothing or an extension that ";"
;;; begins. An extension is read over, not looked into. Every line ends in CR
;;; LF, holds no NUL and no bare CR or LF, and is at most 4096 octets; the
;;; extensions of one body are at most 16384 octets together. The data of a
;;; chunk is followed at once by CR LF. After the last chunk come at most 100
;;; trailer lines and an empty line.

(defvar *body-cancelled?* (constantly nil)
  "A function of no argument, true once the body being read on this thread is
to be read no further. %GATHERED-READER binds it.")

(defconstant +body-piece-octets+ 8192
  "The most octets of a body one call of a body reader gives.")

(defconstant +chunk-line-octets+ 4096
  "The most octets of a chunk-size line or a trailer line.")

(defconstant +extension-octets+ 16384
  "The most octets of chunk extensions in one body.")

(defconstant +trailer-lines+ 100
  "The most trailer lines of a chunked body.")

(defconstant +chunk-size-digits+ 16
  "The most hexadecimal digits of a chunk size.")

(define-condition request-body-unreadable (error)
  ()
  (:report "The request body could not be read.")
  (:documentation "A body reader found bad chunked framing, an end before the
announced one, or a read that failed or timed out. It holds nothing of the
request."))

(defun %unreadable ()
  "Signal REQUEST-BODY-UNREADABLE."
  (error 'request-body-unreadable))

(defun %read-piece (stream most)
  "The next octets of STREAM, at least one and at most MOST, or
REQUEST-BODY-UNREADABLE at its end. Waits only for the first: what has not
arrived is left for the next call, so that a body over the limit is seen as
soon as it is over."
  (let* ((piece (make-array most :element-type '(unsigned-byte 8)))
         (first (read-byte stream nil nil)))
    (unless first
      (%unreadable))
    (setf (aref piece 0) first)
    (nlet more ((index 1))
      (if (and (< index most) (listen stream))
          (let ((octet (read-byte stream nil nil)))
            (if octet
                (progn (setf (aref piece index) octet)
                       (more (1+ index)))
                (subseq piece 0 index)))
          (subseq piece 0 index)))))

(defun %framing-octet (stream)
  "The next octet of STREAM, or NIL at its end, for the framing of the chunked
coding, which may trickle in: REQUEST-BODY-UNREADABLE once the read is
cancelled."
  (when (funcall *body-cancelled?*)
    (%unreadable))
  (read-byte stream nil nil))

(defun %expect-line-end! (stream)
  "Read CR LF from STREAM, or REQUEST-BODY-UNREADABLE at the first octet that
is not it."
  (unless (and (eql 13 (%framing-octet stream))
               (eql 10 (%framing-octet stream)))
    (%unreadable)))

(defun %read-line-octets (stream)
  "The octets of STREAM up to a CR LF, which is consumed, as a string;
REQUEST-BODY-UNREADABLE at the end of STREAM, past +CHUNK-LINE-OCTETS+, or
for a NUL or a bare CR or LF."
  (nlet next ((line '()) (length 0))
    (let ((octet (%framing-octet stream)))
      (cond ((or (null octet) (= octet 0) (= octet 10)) (%unreadable))
            ((= octet 13)
             (unless (eql 10 (%framing-octet stream))
               (%unreadable))
             (map 'string #'code-char (nreverse line)))
            ((>= length +chunk-line-octets+) (%unreadable))
            (t (next (cons octet line) (1+ length)))))))

(defun %chunk-size (line)
  "Two values: the size a chunk-size LINE announces, and the octets of what
follows the digits, an extension or white space."
  (let* ((end (or (position-if-not (lambda (character) (digit-char-p character 16)) line)
                  (length line)))
         (rest (position-if-not (lambda (character) (find character '(#\Space #\Tab)))
                                line :start end)))
    (unless (and (<= 1 end +chunk-size-digits+)
                 (or (null rest) (char= #\; (char line rest))))
      (%unreadable))
    (values (parse-integer line :end end :radix 16)
            (- (length line) end))))

(defun %read-trailers! (stream)
  "Read the trailer lines of STREAM up to the empty one."
  (nlet next ((count 0))
    (unless (string= "" (%read-line-octets stream))
      (when (>= count +trailer-lines+)
        (%unreadable))
      (next (1+ count)))))

(defun %chunked-reader (stream)
  "The body reader of the chunked coding on STREAM. The closure's state, the
octets left of the present chunk, the extension octets read and whether the
body ended, is its own."
  (let ((left 0)
        (extensions 0)
        (ended? nil))
    (lambda ()
      (cond (ended? nil)
            (t (when (zerop left)
                 (multiple-value-bind (size extension)
                     (%chunk-size (%read-line-octets stream))
                   (incf extensions extension)
                   (when (> extensions +extension-octets+)
                     (%unreadable))
                   (setf left size)))
               (if (zerop left)
                   (progn (%read-trailers! stream)
                          (setf ended? t)
                          nil)
                   (let ((piece (%read-piece stream (min left +body-piece-octets+))))
                     (decf left (length piece))
                     (when (zerop left)
                       (%expect-line-end! stream))
                     piece)))))))

(defun %length-reader (stream length)
  "The body reader of LENGTH octets on STREAM."
  (let ((left length))
    (lambda ()
      (if (zerop left)
          nil
          (let ((piece (%read-piece stream (min left +body-piece-octets+))))
            (decf left (length piece))
            piece)))))

(defun %grown (buffer used needed most)
  "A vector of at least NEEDED octets that begins with the first USED of
BUFFER: twice BUFFER's length, but no more than MOST when NEEDED fits in it."
  (let ((larger (make-array (max needed (min most (* 2 (length buffer))))
                            :element-type '(unsigned-byte 8))))
    (replace larger buffer :end2 used)))

(defun %gathered-reader (read-chunk limit cancelled?)
  "A body reader that gives READ-CHUNK's octets as one piece, then NIL:
READ-BODY-WITHIN keeps each piece it is given, so a body that comes in many
small ones would cost many times its length. It stops as soon as the octets
pass LIMIT, and gives what it has, which is then over LIMIT. Before each piece
it asks CANCELLED?, a function of no argument, and so does the reader of the
chunked framing: REQUEST-BODY-UNREADABLE once it is true."
  (let ((ended? nil))
    (lambda ()
      (if ended?
          nil
          (let ((*body-cancelled?* cancelled?))
            (nlet gather ((buffer (make-array 0 :element-type '(unsigned-byte 8)))
                          (used 0))
              (when (funcall cancelled?)
                (%unreadable))
              (let ((piece (and (<= used limit) (funcall read-chunk))))
                (if piece
                    (let* ((total (+ used (length piece)))
                           (room (if (> total (length buffer))
                                     (%grown buffer used total
                                             (+ limit +body-piece-octets+))
                                     buffer)))
                      (replace room piece :start1 used)
                      (gather room total))
                    (progn
                      (setf ended? t)
                      (and (plusp used) (subseq buffer 0 used)))))))))))

(defun %body-reader (request)
  "A function of no argument that gives the next octets of REQUEST's body, or
NIL at its end, for READ-BODY-WITHIN. Nothing is read until it is called, and
it signals REQUEST-BODY-UNREADABLE for a body it cannot read. A request that
declares neither a length nor the chunked coding has no body. The octets come from the
connection itself, not through the stream that bounds the head."
  (let ((stream (hunchentoot::content-stream request)))
    (multiple-value-bind (length length?) (declared-length (%request-headers request))
      (let ((reader (cond ((chunga:chunked-stream-input-chunking-p stream)
                           (%chunked-reader
                            (%connection-of (chunga:chunked-stream-stream stream))))
                          ((and length? length)
                           (%length-reader (%connection-of stream) length))
                          (t (constantly nil)))))
        (lambda ()
          (handler-case (funcall reader)
            (stream-error () (%unreadable))))))))

(defun %arrival (request target server-status)
  "The request REQUEST with the raw TARGET, as the handler is given it."
  (list :method (hunchentoot:request-method* request)
        :target (or target "")
        :headers (%request-headers request)
        :peer-address (or (hunchentoot:remote-addr* request) "")
        :server-status server-status
        ;; none for an answer in the server's place, which reads no body
        :read-chunk (if server-status (constantly nil) (%body-reader request))))

(defun %unread-arrival (server-status)
  "What the handler is given when the server has no request to hand over, since it did
not read the whole head: an answer of SERVER-STATUS is asked for, and nothing is said of
the request."
  (list :method :unknown :target "" :headers '() :peer-address ""
        :server-status server-status :read-chunk (constantly nil)))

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
:KONBINI-FAILURE; or of two, :KONBINI-UNWRITTEN and :REQUEST-ID, the condition that
ended the writing of an answer and the answer's identifier."
  (lambda (env)
    (let ((acceptor hunchentoot:*acceptor*)
          (server-status (getf env :konbini-server-status))
          (warning (getf env :konbini-warning)))
      (cond
        (warning (%notice handler "server_warning" warning nil))
        ((getf env :konbini-failure)
         (%notice handler "server_answer_failed" (getf env :konbini-failure) nil))
        ((getf env :konbini-unwritten)
         (%notice handler "response_write_failed" (getf env :konbini-unwritten)
                  (getf env :request-id)))
        ((eql server-status 431)
         (%wire-response (funcall handler (%unread-arrival server-status))))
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

(defmethod hunchentoot:acceptor-output-chunking-p :around
    ((acceptor clack.handler.hunchentoot::clack-acceptor))
  "A 204 or a 304 has no content, so it gets no framing for one (RFC 9110).
Hunchentoot would announce a chunked body for any response of unknown length."
  (and (not (and (boundp 'hunchentoot:*reply*)
                 (member (hunchentoot:return-code*) '(204 304))))
       (call-next-method)))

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

(defmethod hunchentoot:initialize-connection-stream
    ((acceptor clack.handler.hunchentoot::clack-acceptor) stream)
  "Bound the head of the connection's one request."
  (%bound-head (call-next-method)))

(defconstant +refused-head-octets+ 262144
  "The most octets read and thrown away after a head was refused.")

(defun %end-output! (connection)
  "Say on CONNECTION, a socket's stream, that no more is written: shutdown(2) with
SHUT_WR, which is 1. The result is not looked at: a connection that is gone needs none."
  (sb-alien:alien-funcall
   (sb-alien:extern-alien "shutdown" (function sb-alien:int sb-alien:int sb-alien:int))
   (sb-sys:fd-stream-fd connection) 1)
  (values))

(defun %discard-input! (connection)
  "Read what CONNECTION, a socket's stream, still receives and throw it away, until its
end, +REFUSED-HEAD-OCTETS+ octets or one second of real time. A socket closed with octets
unread resets the connection, and the client may then lose the answer."
  (let ((deadline (+ (get-internal-real-time) internal-time-units-per-second)))
    (nlet next ((octets 0))
      (let ((remaining (- deadline (get-internal-real-time))))
        (when (and (< octets +refused-head-octets+)
                   (plusp remaining)
                   (or (listen connection)
                       (sb-sys:wait-until-fd-usable
                        (sb-sys:fd-stream-fd connection) :input
                        (/ remaining internal-time-units-per-second) nil))
                   (read-byte connection nil nil))
          (next (1+ octets)))))))

(defun %write-answer! (connection status headers body)
  "Write a whole response to CONNECTION: STATUS, the header plist HEADERS without the
names whose value is NIL, and BODY, octets."
  (let ((head (with-output-to-string (out)
                (flet ((line (control &rest arguments)
                         (format out "~?~C~C" control arguments #\Return #\Linefeed)))
                  (line "HTTP/1.1 ~D ~A" status (hunchentoot:reason-phrase status))
                  (nlet next ((rest (list* :content-length (length body)
                                           :date (hunchentoot:rfc-1123-date)
                                           :connection "close"
                                           headers)))
                    (unless (endp rest)
                      (when (second rest)
                        (line "~A: ~A" (string-capitalize (first rest)) (second rest)))
                      (next (cddr rest))))
                  (line "")))))
    (write-sequence (sb-ext:string-to-octets head :external-format :latin-1) connection)
    (write-sequence body connection)
    (finish-output connection)))

(defun %refuse-head! (acceptor connection)
  "Answer 431 on CONNECTION with the application's Problem, in place of a request whose
head was not read to its end. It is called where the condition was signalled, so that
Hunchentoot has not closed the connection yet. An ERROR of the application gives an empty
body, and both that and a failed write are notices."
  (let ((app (clack.handler.hunchentoot::acceptor-app acceptor)))
    (destructuring-bind (status headers body)
        (handler-case (funcall app (list :konbini-server-status 431))
          (error (condition)
            (funcall app (list :konbini-failure condition))
            (list 431 '() (make-array 0 :element-type '(unsigned-byte 8)))))
      (handler-case (progn (%write-answer! connection status headers body)
                           (%end-output! connection))
        (error (condition)
          (funcall app (list :konbini-unwritten condition
                             :request-id (getf headers :x-request-id)))))
      (%discard-input! connection))))

(defmethod hunchentoot:process-connection :around
    ((acceptor clack.handler.hunchentoot::clack-acceptor) (socket standard-object))
  "A warning on a request thread would be printed to standard error as text;
it is handed to the handler as a notice. A head over the bound is answered here, and the
connection is then left to Hunchentoot to close. The socket is specialized so that this
method does not replace the one of Clack's handler."
  (handler-bind ((warning (lambda (condition)
                            (funcall (clack.handler.hunchentoot::acceptor-app acceptor)
                                     (list :konbini-warning condition))
                            (when (find-restart 'muffle-warning condition)
                              (muffle-warning condition)))))
    (block connection
      (handler-bind ((request-head-too-large
                       (lambda (condition)
                         ;; Hunchentoot's handler does not stand here, and an ERROR that
                         ;; nothing handles ends the process. What can be told has been:
                         ;; this is a reset while the rest is read, or a failed notice.
                         (handler-case
                             (%refuse-head! acceptor (request-head-too-large-stream condition))
                           (error () nil))
                         (return-from connection nil))))
        (call-next-method)))))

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
     :server-status STATUS :read-chunk FUNCTION)

  TARGET is the raw request target, undecoded; HEADERS (lowercase-name .
  value) strings; STATUS NIL, or 400, 431 or 500 when the server could not make a
  request of what it read and asks for the answer in its place. With 431 the head is
  longer than 16384 octets and was not read to its end: METHOD is :UNKNOWN, and TARGET,
  HEADERS and PEER-ADDRESS are empty. READ-CHUNK is
  a function of no argument that gives the next octets of the body, a
  (simple-array (unsigned-byte 8) (*)), or NIL at its end, and signals
  REQUEST-BODY-UNREADABLE (bad framing, an early end, a read that failed);
  HANDLER calls it on the request's thread only. It returns a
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
