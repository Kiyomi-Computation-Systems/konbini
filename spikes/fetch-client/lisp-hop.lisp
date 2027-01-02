;;;; What the two adapters for a client written in Lisp share (drakma-hop.lisp and
;;;; dexador-hop.lisp): FETCH-ONE-HOP with the arguments, the outcomes and the
;;;; failure kinds of hop.lisp, over a connection that the adapter opens, checks
;;;; and bounds, and hands to the client by its documented :STREAM argument.
;;;;
;;;; Both clients can be given a stream and neither then connects, does TLS or sets
;;;; a time limit. So those are the adapter's. Nothing of a client is redefined, and
;;;; none of its internal functions is called.
;;;;
;;;; What the client still does: it writes the request, parses the head it is handed
;;;; once more, strips the chunks, which are checked by then, and, Dexador, inflates. Of
;;;; what its call returns only the stream of the body is kept: the status and the fields
;;;; of an answer are the adapter's own reading.
;;;;
;;;; It is loaded after hop.lisp and replaces its FETCH-ONE-HOP. The record of a hop
;;;; (the struct HOP, STOP!, RECEIVE-BODY!, RECEIVE-WIRE!, RECEIVE-TRAILER!,
;;;; RECEIVE-HEADER-LINE!, HOLD-TO-CODINGS!, CHECK-CONNECTION!, WIRE-LIMIT) is
;;;; hop.lisp's own, so a probe that breaks one of them breaks all three hops.
;;;; libcurl is in the process, loaded by binding.lisp, and is never called.
;;;;
;;;; Spike code: read it, never reuse it (spikes/README.org).

(require "sb-bsd-sockets")
(in-package #:fetch-client)

;;; How a hop ends early: the first reason is kept in HOP, and the stack is left at
;;; once. An ERROR must not pass through Dexador while it sends the request or reads
;;; the head: its own handler would connect to the host of the URL, by name, and send
;;; the request again. So the connection's errors end here, below the client.

(defvar *leave-hop* nil "A function that leaves the hop. It does not return.")

(defvar *take-interrupts* nil "A function that takes the interrupts held back.")

(defun leave! () (funcall *leave-hop*))

(defun end-hop! (hop kind &optional note)
  (stop! hop kind note)
  (leave!))

(defun leave-if-stopped! (hop)
  (when (or (hop-stopped hop) (hop-condition hop))
    (leave!)))

(defun take-turn! (hop)
  "Take the interrupts that were held back, and read the flag and the clock."
  (funcall *take-interrupts*)
  (unless (spoiled? :no-turn)
    (when (hop-cancelled? hop)
      (end-hop! hop :cancelled "cancelled between two waits")))
  (unless (plusp (milliseconds-left hop))
    (end-hop! hop :deadline "the deadline passed")))

(defparameter *turn-seconds* (/ *turn-milliseconds* 1000))

(defmacro with-turns ((hop) &body body)
  "Run BODY so that every wait in it on a descriptor, those inside cl+ssl
included, is cut into turns. The deadline is SBCL's: when a turn is over it signals,
below the wait, and the handler either leaves the hop or puts the deadline off by
another turn, which resumes the wait."
  `(handler-bind ((sb-sys:deadline-timeout
                    (lambda (condition)
                      (take-turn! ,hop)
                      (sb-sys:defer-deadline *turn-seconds* condition))))
     (sb-sys:with-deadline (:seconds *turn-seconds*)
       ,@body)))

;;; The connection

(defconstant +never-check-subject+ #x20 "X509_CHECK_FLAG_NEVER_CHECK_SUBJECT of x509v3.h.")

(defun address-text (octets)
  "The vector OCTETS of a socket's address as inet_ntop writes it."
  (cffi:with-foreign-objects ((source :uint8 16) (text :char 64))
    (dotimes (index (length octets))
      (setf (cffi:mem-aref source :uint8 index) (aref octets index)))
    (cffi:foreign-funcall "inet_ntop" :int (if (= 4 (length octets)) 2 10)
                                      :pointer source :pointer text :uint32 64 :pointer)
    (cffi:foreign-string-to-lisp text)))

(defun address-octets (address)
  "The vector that SOCKET-CONNECT takes for the numeric ADDRESS: no text goes there,
so nothing can be looked up."
  (coerce (rest (parse-address address)) '(vector (unsigned-byte 8))))

(defun make-socket! (address)
  (make-instance (ecase (numeric-address-family address)
                   (4 'sb-bsd-sockets:inet-socket)
                   (6 'sb-bsd-sockets:inet6-socket))
                 :type :stream :protocol :tcp))

(defun close-socket! (socket)
  (sb-bsd-sockets:socket-close socket :abort t))

(define-condition not-connected (error)
  ((code :initarg :code :reader not-connected-code))
  (:report (lambda (condition stream)
             (format stream "connect: ~A" (sb-int:strerror (not-connected-code condition))))))

(defun connect-socket! (socket address port)
  "Connect without blocking, and wait in turns."
  (setf (sb-bsd-sockets:non-blocking-mode socket) t)
  (handler-case (sb-bsd-sockets:socket-connect socket (address-octets address) port)
    (sb-bsd-sockets:operation-in-progress ()
      (sb-sys:wait-until-fd-usable (sb-bsd-sockets:socket-file-descriptor socket) :output)))
  (let ((code (sb-bsd-sockets:sockopt-error socket)))
    (unless (zerop code)
      (error 'not-connected :code code)))
  (sb-bsd-sockets:socket-peername socket))

(defun make-tls-context! (ca-file)
  (cl+ssl:make-context :verify-mode (if (spoiled? :no-verify-peer)
                                        cl+ssl:+ssl-verify-none+
                                        cl+ssl:+ssl-verify-peer+)
                       :verify-location (if ca-file (namestring ca-file) :default)))

(defun forget-variables! ()
  "OpenSSL reads SSL_CERT_FILE and SSL_CERT_DIR when it is asked for its default
anchors, and may read SSLKEYLOGFILE. The same are removed as for curl, in the process
that makes the hop, which is not the one that built an executable."
  (dolist (name *unwanted-variables*)
    (when (uiop:getenv name)
      (sb-posix:unsetenv name))))

(defun name-for-tls (host)
  "HOST without the dot that may end a name: SNI has none."
  (if (uiop:string-suffix-p host ".")
      (subseq host 0 (1- (length host)))
      host))

(defun free-tls-context! (context)
  (cl+ssl:ssl-ctx-free context))

(define-condition name-not-in-certificate (error)
  ((name :initarg :name :reader name-not-in-certificate-name))
  (:report (lambda (condition stream)
             (format stream "verify: no alternative name of the certificate is ~A"
                     (name-not-in-certificate-name condition)))))

(defun certificate-names? (stream host)
  "True when an alternative name of the peer's certificate is HOST. cl+ssl has checked
the name before, but takes the subject's common name too, even where the alternative
names say otherwise, which RFC 6125 forbids. OpenSSL's own check is told never to."
  (with-resource (certificate (cl+ssl:ssl-stream-x509-certificate stream) cl+ssl:x509-free)
    (eql 1 (if (numeric-address-family host)
               (cffi:foreign-funcall "X509_check_ip_asc" :pointer certificate :string host
                                                         :uint 0 :int)
               (cffi:foreign-funcall "X509_check_host" :pointer certificate :string host
                                                       :size 0
                                                       :uint (if (spoiled? :subject)
                                                                 0
                                                                 +never-check-subject+)
                                                       :pointer (cffi:null-pointer) :int)))))

(defun start-tls! (socket host ca-file)
  "The TLS stream over SOCKET, its certificate checked against HOST. One context for
one hop: cl+ssl keeps the trust anchors there."
  (let* ((host (name-for-tls host))
         (verify? (not (or (spoiled? :no-verify-host) (spoiled? :no-verify-peer))))
         (stream (with-resource (context (make-tls-context! ca-file) free-tls-context!)
                   (cl+ssl:with-global-context (context)
                     (cl+ssl:make-ssl-client-stream
                      (sb-bsd-sockets:socket-file-descriptor socket)
                      :hostname host :verify (if verify? :required nil)
                      :buffer-size 16384)))))
    (when (and verify? (not (spoiled? :common-name)) (not (certificate-names? stream host)))
      (close stream :abort t)
      (error 'name-not-in-certificate :name host))
    stream))

(defun close-tls! (stream)
  (close stream :abort t))

;;; The stream the client is given

(defclass guard (sb-gray:fundamental-binary-input-stream
                 sb-gray:fundamental-binary-output-stream)
  ((hop :initarg :hop :reader guard-hop)
   (descriptor :initarg :descriptor :reader guard-descriptor)
   (tls :initarg :tls :reader guard-tls)
   (gives-up? :initarg :gives-up? :reader guard-gives-up?
              :documentation "True for a client that closes the stream before it
connects again by itself: a close before the response is then the end of the hop.")
   (hidden :initarg :hidden :initform nil :reader guard-hidden
           :documentation "A function of the headers: true when Content-Encoding is to
be kept from the client, because the adapter decodes.")
   (strict-names? :initarg :strict-names? :initform nil :reader guard-strict-names?
                  :documentation "True for a client that refuses a whole response for one
field whose name is no token: it is not shown such a field.")
   (request :initform '() :accessor guard-request)     ; octet vectors, newest first
   (head :initform nil :accessor guard-head)           ; what is left of it, or NIL
   (head-start :initform 0 :accessor guard-head-start)
   (phase :initform :request :accessor guard-phase)    ; :REQUEST :HEAD :BODY
   (framing :initform nil :accessor guard-framing)
   (left :initform 0 :accessor guard-left
         :documentation "How many octets of a body without chunks may be waited for at
once: what is missing of its Content-Length, or up to one more than the limit.")
   (buffer :initform (make-array 16384 :element-type '(unsigned-byte 8)) :reader guard-buffer)
   (start :initform 0 :accessor guard-start)
   (end :initform 0 :accessor guard-end)
   (open? :initform t :accessor guard-open?))
  (:documentation "Counts what arrives, reads the head of every response and passes on
the last one, and never lets an error of the connection reach the client."))

(defun read-plain! (guard)
  "Octets read into the buffer, 0 at the end of the connection."
  (let ((buffer (guard-buffer guard))
        (descriptor (guard-descriptor guard)))
    (serapeum:nlet again ()
      (let ((count (sb-sys:with-pinned-objects (buffer)
                     (handler-case (sb-posix:read descriptor (sb-sys:vector-sap buffer)
                                                  (length buffer))
                       (sb-posix:syscall-error (condition)
                         (if (member (sb-posix:syscall-errno condition)
                                     (list sb-posix:eagain sb-posix:eintr))
                             nil
                             (error condition)))))))
        (or count
            (progn (sb-sys:wait-until-fd-usable descriptor :input)
                   (again)))))))

(defun read-tls! (guard wanted)
  "The same through cl+ssl, whose READ-SEQUENCE waits until it has all it was asked
for or the connection ends. So it is asked only for WANTED octets, which the hop cannot
do without; the wait is cut into turns as any other."
  (let ((buffer (guard-buffer guard)))
    (if (plusp wanted)
        (read-sequence buffer (guard-tls guard) :end (min wanted (length buffer)))
        (read-tls-at-hand! guard))))

(defun read-tls-at-hand! (guard)
  "One octet, which may wait, and then those at hand: for what has no length known, a
head, the lines around a chunk, an encoded body that the close ends. Among chunks it
stops with a line, since what follows a size line has a length. cl+ssl's LISTEN signals at
the end of the connection, a proper one included: that is left for the next READ-BYTE to
say, or the octets read so far would be lost."
  (let ((buffer (guard-buffer guard))
        (tls (guard-tls guard))
        (chunks? (guard-framing guard)))
    (serapeum:nlet next ((count 0))
      (if (and (< count (length buffer))
               (or (zerop count)
                   (and (not (and chunks? (= 10 (aref buffer (1- count)))))
                        (handler-case (listen tls)
                          (error () nil)))))
          (let ((octet (read-byte tls nil nil)))
            (cond (octet (setf (aref buffer count) octet)
                         (next (1+ count)))
                  (t count)))
          count))))

(defun call-guarded (hop function)
  (handler-case (funcall function)
    (error (condition)
      (end-hop! hop :transfer-failure (princ-to-string condition)))))

(defmacro guarded ((hop) &body body)
  "The value of BODY. An ERROR in it ends the hop."
  `(call-guarded ,hop (lambda () ,@body)))

(defun refill! (guard)
  "Read what there is. Returns the octets now in the buffer, 0 at the end."
  (let ((hop (guard-hop guard)))
    (serapeum:nlet again ()
      (take-turn! hop)
      (let ((count (guarded (hop)
                     (if (guard-tls guard)
                         (read-tls! guard (octets-wanted guard))
                         (read-plain! guard)))))
        (setf (guard-left guard) (max 0 (- (guard-left guard) count)))
        (receive-wire! hop count)
        (leave-if-stopped! hop)
        (let ((kept (if (guard-framing guard)
                        (watch-chunks! guard (guard-framing guard) 0 count)
                        count)))
          (setf (guard-start guard) 0 (guard-end guard) kept)
          (if (and (zerop kept) (plusp count))
              (again)
              kept))))))

(defun next-octet! (guard)
  "The next octet of the connection, or NIL at its end."
  (if (and (= (guard-start guard) (guard-end guard)) (zerop (refill! guard)))
      nil
      (prog1 (aref (guard-buffer guard) (guard-start guard))
        (incf (guard-start guard)))))

;;; Chunks. Chunga, under both clients, makes a vector of whatever size a chunk
;;; announces, and keeps every chunk extension (FL-APP-11). So the size line is read
;;; here first: a chunk past the limit ends the hop before the client sees its size,
;;; extensions are taken out, and trailers are counted.

(defparameter *chunk-line-limit* 16384 "The most octets of one chunk-size line.")

(defstruct framing
  (largest 0 :read-only t)              ; the largest chunk accepted
  (state :size)                         ; :SIZE :EXTENSION :DATA :DATA-END :TRAILER :DONE
  (size 0) (digits 0) (left 0) (line 0) (blank? t)
  (whole 0))                            ; octets of body in chunks that are all here

(defun octets-wanted (guard)
  "How many octets of data are certain to be needed next, or 0."
  (let ((framing (guard-framing guard)))
    (cond ((null framing) (guard-left guard))
          ((eq :data (framing-state framing)) (framing-left framing))
          (t 0))))

(defun digit-of (octet) (digit-char-p (code-char octet) 16))

(defun end-size-line! (hop framing)
  (let ((size (framing-size framing)))
    (when (zerop (framing-digits framing))
      (end-hop! hop :transfer-failure "a chunk without a size"))
    (setf (framing-left framing) size
          (framing-line framing) 0
          (framing-blank? framing) t
          (framing-state framing) (if (zerop size) :trailer :data))))

(defun watch-size! (hop framing octet)
  "One octet of a size line. True when the client is to have it."
  (when (> (incf (framing-line framing)) *chunk-line-limit*)
    (end-hop! hop :too-large (format nil "a chunk-size line of more than ~D octets"
                                     *chunk-line-limit*)))
  (let ((digit (and (eq :size (framing-state framing)) (digit-of octet))))
    (cond (digit
           (incf (framing-digits framing))
           (setf (framing-size framing) (+ digit (* 16 (framing-size framing))))
           (when (and (> (framing-size framing) (framing-largest framing))
                      (not (spoiled? :any-chunk)))
             (end-hop! hop :too-large (format nil "a chunk of more than ~D octets"
                                              (framing-largest framing))))
           t)
          ((= 10 octet) (end-size-line! hop framing) t)
          ((= 13 octet) t)
          (t (setf (framing-state framing) :extension)
             (spoiled? :extensions)))))

(defun watch-trailer! (hop framing octet)
  "One octet of the trailers. A line is counted when it ends, its CRLF included, and
the empty one that ends them is not."
  (incf (framing-line framing))
  (unless (member octet '(10 13))
    (setf (framing-blank? framing) nil))
  (let ((blank? (framing-blank? framing))
        (line (framing-line framing)))
    (when (or (= 10 octet) (> line *trailer-limit*))
      (cond (blank? (setf (framing-state framing) :done))
            (t (receive-trailer! hop line)
               (leave-if-stopped! hop)
               (setf (framing-line framing) 0
                     (framing-blank? framing) (= 10 octet)))))))

(defun watch-chunks! (guard framing start end)
  "Look at the octets of the buffer from START to END before the client does, and
close the gaps where extensions were. Returns the new end."
  (let ((hop (guard-hop guard))
        (buffer (guard-buffer guard)))
    (serapeum:nlet next ((from start) (to start))
      (if (>= from end)
          to
          (ecase (framing-state framing)
            (:data
             (let ((count (min (framing-left framing) (- end from))))
               (unless (= from to)
                 (replace buffer buffer :start1 to :start2 from :end2 (+ from count)))
               (when (zerop (decf (framing-left framing) count))
                 (incf (framing-whole framing) (framing-size framing))
                 (setf (framing-state framing) :data-end))
               (next (+ from count) (+ to count))))
            (:done to)
            ((:size :extension :data-end :trailer)
             (let* ((octet (aref buffer from))
                    (kept? (ecase (framing-state framing)
                             ((:size :extension) (watch-size! hop framing octet))
                             (:data-end
                              (when (= 10 octet)
                                (setf (framing-state framing) :size (framing-size framing) 0
                                      (framing-digits framing) 0 (framing-line framing) 0))
                              t)
                             (:trailer (watch-trailer! hop framing octet) t))))
               (when kept?
                 (setf (aref buffer to) octet))
               (next (1+ from) (if kept? (1+ to) to)))))))))

;;; The head

(defparameter *head-limit* (* 300 1024) "The most octets of heads accepted, as curl has it.")

(defparameter *interim-limit* 20 "The most interim heads before the final one.")

(defun field-values (headers name)
  (mapcar #'cdr (remove name headers :key #'car :test-not #'string=)))

(defun content-length-of (headers)
  "Two values: the length or NIL, and false when the fields do not say one."
  (let ((texts (remove-duplicates (field-values headers "content-length") :test #'string=)))
    (cond ((null texts) (values nil t))
          ((and (null (rest texts)) (string/= "" (first texts))
                (every #'digit-char-p (first texts)))
           (values (parse-integer (first texts)) t))
          (t (values nil nil)))))

(defun body-framing (hop headers status)
  "How the body of the response ends: :NONE, :CHUNKED, a number of octets, or :CLOSE.
A framing the client and the adapter could read in two ways ends the hop."
  (let ((codings (field-values headers "transfer-encoding")))
    (multiple-value-bind (length clear?) (content-length-of headers)
      (cond ((or (< status 200) (member status '(204 304))) :none)
            ((and codings (or (rest codings) (string-not-equal "chunked" (first codings))))
             (end-hop! hop :transfer-failure
                       (format nil "a Transfer-Encoding other than chunked: ~{~A~^, ~}" codings)))
            (codings :chunked)
            ((not clear?)
             (end-hop! hop :transfer-failure "Content-Length is no number, or is two"))
            (length length)
            ((spoiled? :no-close) 0)     ; as a client that knows no such body
            (t :close)))))

(defun read-head! (guard)
  "Read the head of every response up to the final one, whose octets are returned.
Interim heads are not passed on: Dexador takes the first for the response, and Drakma
every one but 100."
  (let ((hop (guard-hop guard)))
    (serapeum:nlet next-line ((lines '()) (octets 0) (interim 0))
      (when (and (> interim *interim-limit*) (not (spoiled? :any-head)))
        (end-hop! hop :too-large (format nil "more than ~D interim heads" *interim-limit*)))
      (let* ((line (read-head-line! guard (- *head-limit* octets)))
             (text (string-right-trim '(#\Return #\Newline) (octets-to-text line))))
        (when (and (null (hop-head-status hop)) (not (uiop:string-prefix-p "HTTP/1." text)))
          (end-hop! hop :transfer-failure "the response is not one of HTTP/1"))
        (when (find (char (concatenate 'string text "x") 0) '(#\Space #\Tab))
          (end-hop! hop :transfer-failure "a header field on more than one line"))
        (receive-header-line! hop text)
        (leave-if-stopped! hop)
        (cond ((hop-head-complete? hop) (reverse (cons line lines)))
              ((null (hop-head-status hop))
               (next-line '() (+ octets (length line)) (1+ interim)))
              (t (next-line (cons line lines) (+ octets (length line)) interim)))))))

(defun read-head-line! (guard room)
  "The octets of one line, its end included."
  (let ((hop (guard-hop guard))
        (line (make-array 80 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (serapeum:nlet next ()
      (let ((octet (next-octet! guard)))
        (unless octet
          (end-hop! hop :transfer-failure "the connection ended before the head did"))
        (vector-push-extend octet line)
        (when (and (> (length line) room) (not (spoiled? :any-head)))
          (end-hop! hop :too-large (format nil "more than ~D octets of heads" *head-limit*)))
        (if (= 10 octet)
            line
            (next))))))

(defun field-line? (name line)
  "True when LINE is of the field NAME, in lower case."
  (uiop:string-prefix-p (format nil "~A:" name) (string-downcase (octets-to-text line))))

(defun odd-name? (line)
  "True when LINE, one of a head after the first, has a name that is no token."
  (let* ((text (octets-to-text line))
         (colon (position #\: text)))
    (and colon (not (token? (subseq text 0 colon))))))

(defun shown-lines (guard headers lines)
  "Those of LINES that the client is to see."
  (let* ((hidden (append (and (guard-hidden guard) (funcall (guard-hidden guard) headers)
                              '("content-encoding"))
                         (and (spoiled? :short) '("content-length"))))
         (rest (remove-if (lambda (line)
                            (some (lambda (name) (field-line? name line)) hidden))
                          (rest lines))))
    (cons (first lines)
          (if (and (guard-strict-names? guard) (not (spoiled? :odd-names)))
              (remove-if #'odd-name? rest)
              rest))))

(defun take-head! (guard)
  "Read the head, decide how the body is framed, and keep what the client is to see."
  (let* ((hop (guard-hop guard))
         (lines (read-head! guard))
         (headers (reverse (hop-headers hop)))
         (framing (body-framing hop headers (hop-head-status hop)))
         (shown (shown-lines guard headers lines)))
    (setf (guard-head guard) (apply #'concatenate '(vector (unsigned-byte 8)) shown)
          (guard-phase guard) :head)
    (setf (guard-left guard)
          (max 0 (- (cond ((integerp framing) framing)
                          ((and (eq :close framing) (null (codings-of headers)))
                           (1+ (hop-limit hop)))
                          (t 0))
                    (- (guard-end guard) (guard-start guard)))))
    (when (eq :chunked framing)
      (setf (guard-framing guard)
            (make-framing :largest (if (or (null (hop-wire-limit hop))
                                           (field-values headers "content-encoding"))
                                       (or (hop-wire-limit hop) most-positive-fixnum)
                                       (hop-limit hop))))
      (setf (guard-end guard)
            (watch-chunks! guard (guard-framing guard) (guard-start guard) (guard-end guard))))))

;;; The methods the clients call

(defmethod stream-element-type ((stream guard)) '(unsigned-byte 8))
(defmethod open-stream-p ((stream guard)) (guard-open? stream))
(defmethod input-stream-p ((stream guard)) t)
(defmethod output-stream-p ((stream guard)) t)

(defmethod close ((stream guard) &key abort)
  "The adapter closes the connection itself."
  (declare (ignore abort))
  (when (and (guard-gives-up? stream) (not (eq :body (guard-phase stream)))
             (null (hop-stopped (guard-hop stream))))
    (end-hop! (guard-hop stream) :transfer-failure
              "the client gave up on the request or on the head of the response"))
  (setf (guard-open? stream) nil)
  t)

(defmethod sb-gray:stream-read-byte ((stream guard))
  (when (eq :request (guard-phase stream))
    (take-head! stream))
  (let ((head (guard-head stream)))
    (cond ((null head) (or (next-octet! stream) :eof))
          (t (prog1 (aref head (guard-head-start stream))
               (when (= (length head) (incf (guard-head-start stream)))
                 (setf (guard-head stream) nil)))))))

(defmethod sb-gray:stream-read-sequence ((stream guard) sequence &optional (start 0) end)
  (let ((end (or end (length sequence))))
    (serapeum:nlet next ((at start))
      (cond ((>= at end) at)
            ((or (guard-head stream) (eq :request (guard-phase stream)))
             (setf (elt sequence at) (sb-gray:stream-read-byte stream))
             (next (1+ at)))
            ((and (= (guard-start stream) (guard-end stream)) (zerop (refill! stream))) at)
            (t (let ((count (min (- end at) (- (guard-end stream) (guard-start stream)))))
                 (replace sequence (guard-buffer stream)
                          :start1 at :start2 (guard-start stream)
                          :end2 (+ (guard-start stream) count))
                 (incf (guard-start stream) count)
                 (next (+ at count))))))))

(defmethod sb-gray:stream-listen ((stream guard))
  (and (or (guard-head stream) (< (guard-start stream) (guard-end stream))) t))

(defmethod sb-gray:stream-write-byte ((stream guard) octet)
  (push (vector octet) (guard-request stream))
  octet)

(defmethod sb-gray:stream-write-sequence ((stream guard) sequence &optional (start 0) end)
  (push (subseq sequence start end) (guard-request stream))
  sequence)

(defun write-plain! (guard octets)
  (let ((descriptor (guard-descriptor guard)))
    (serapeum:nlet next ((start 0))
      (when (< start (length octets))
        (let ((count (sb-sys:with-pinned-objects (octets)
                       (handler-case (sb-posix:write descriptor
                                                     (sb-sys:sap+ (sb-sys:vector-sap octets) start)
                                                     (- (length octets) start))
                         (sb-posix:syscall-error (condition)
                           (if (member (sb-posix:syscall-errno condition)
                                       (list sb-posix:eagain sb-posix:eintr))
                               0
                               (error condition)))))))
          (when (zerop count)
            (sb-sys:wait-until-fd-usable descriptor :output))
          (next (+ start count)))))))

(defun send-request! (guard)
  (let ((octets (coerce (apply #'concatenate '(vector (unsigned-byte 8))
                               (reverse (guard-request guard)))
                        '(simple-array (unsigned-byte 8) (*))))
        (hop (guard-hop guard)))
    (setf (guard-request guard) '())
    (take-turn! hop)
    (when (hop-trace? hop)
      (push (format nil "> ~A" (octets-to-text octets)) (hop-trace hop)))
    (guarded (hop)
      (cond ((guard-tls guard)
             (write-sequence octets (guard-tls guard))
             (force-output (guard-tls guard)))
            (t (write-plain! guard octets))))))

(defmethod sb-gray:stream-force-output ((stream guard)) (send-request! stream) nil)
(defmethod sb-gray:stream-finish-output ((stream guard)) (send-request! stream) nil)

;;; The body

(defun ready-octets (guard)
  "How many octets of body the client can hand over without a wait."
  (let ((framing (guard-framing guard)))
    (if framing
        (framing-whole framing)
        (- (guard-end guard) (guard-start guard)))))

(defun read-body-piece! (stream guard piece taken most)
  "Octets read from the client's STREAM into PIECE, 0 at its end. TAKEN were read
before, and no more than MOST are wanted. It waits for one octet only."
  (let ((ready (if (guard-framing guard)
                   (- (framing-whole (guard-framing guard)) taken)
                   (ready-octets guard))))
    (cond ((plusp ready)
           (read-sequence piece stream :end (min ready most (length piece))))
          (t (let ((octet (read-byte stream nil nil)))
               (cond (octet (setf (aref piece 0) octet) 1)
                     (t 0)))))))

(defun take-octets! (hop octets count)
  "Hand COUNT OCTETS of body to hop.lisp's own RECEIVE-BODY!, with the limit."
  (when (plusp count)
    (handler-case
        (cffi:with-pointer-to-vector-data (pointer octets)
          (receive-body! hop pointer count))
      (error (condition) (setf (hop-condition hop) condition)))
    (leave-if-stopped! hop)))

(defun receive-identity! (hop stream guard length)
  "Every octet of the body, as the client gives them. LENGTH is what Content-Length
says, or NIL. Hands each piece to TAKE-OCTETS!."
  (receive-pieces! hop stream guard length (lambda (piece count) (take-octets! hop piece count))))

(defun receive-pieces! (hop stream guard length take!)
  (let ((piece (make-array 16384 :element-type '(unsigned-byte 8))))
    (serapeum:nlet next ((taken 0))
      (let* ((most (if length (- length taken) (length piece)))
             (count (if (plusp most) (read-body-piece! stream guard piece taken most) 0)))
        (cond ((plusp count)
               (funcall take! piece count)
               (next (+ taken count)))
              ((and length (< taken length) (not (spoiled? :short)))
               (end-hop! hop :transfer-failure
                         (format nil "the body ended after ~D of ~D octets" taken length))))))))

;;; Inflating, with chipz, which comes with both clients. In pieces, so that the
;;; limit is held as the octets appear.

(defun make-inflater (hop coding take!)
  "A function of an octet vector and a count, which inflates them and hands the result
to TAKE!; with a count of NIL it signals unless the compressed data ended."
  (let ((state (chipz:make-dstate (cond ((string= "gzip" coding) :gzip)
                                        ((string= "deflate" coding) :zlib)
                                        (t (end-hop! hop :transfer-failure
                                                     (format nil "no decoder for ~A" coding))))))
        (output (make-array 16384 :element-type '(unsigned-byte 8))))
    (lambda (octets count)
      (if count
          (serapeum:nlet next ((start 0))
            (multiple-value-bind (consumed produced)
                (chipz:decompress output state octets :input-start start :input-end count)
              (funcall take! output produced)
              (when (or (plusp produced) (and (plusp consumed) (< (+ start consumed) count)))
                (next (+ start consumed)))))
          (chipz:finish-dstate state)))))

(defun receive-inflated! (hop stream guard length codings)
  "CODINGS in the order they were applied."
  (let* ((inflaters (reduce (lambda (chain coding)
                              (cons (make-inflater hop coding
                                                   (if chain
                                                       (first chain)
                                                       (lambda (octets count)
                                                         (take-octets! hop octets count))))
                                    chain))
                            codings :initial-value '())))
    (receive-pieces! hop stream guard length (first inflaters))
    (dolist (inflater inflaters)
      (funcall inflater nil nil))))

(defun codings-of (headers)
  (remove "identity" (alexandria:mappend #'coding-names (field-values headers "content-encoding"))
          :test #'string=))

;;; The URL. The client's parser reads it, and the adapter refuses what that parser
;;; and a strict reading of the authority do not agree on.

(defun raw-authority (url)
  "What stands between // and the next /, ? or #, or NIL."
  (let ((start (search "://" url)))
    (and start
         (subseq url (+ 3 start)
                 (or (position-if (lambda (character) (find character "/?#")) url
                                  :start (+ 3 start))
                     (length url))))))

(defun host-of-authority (authority)
  "The host in AUTHORITY, without the brackets of an IPv6 address, or NIL when it is
not the name of a host or an address, with or without a port."
  (if (uiop:string-prefix-p "[" authority)
      (let* ((end (position #\] authority))
             (host (and end (subseq authority 1 end))))
        (and host
             (eql 6 (numeric-address-family host))
             (port-text? (subseq authority (1+ end)))
             host))
      (let* ((colon (or (position #\: authority) (length authority)))
             (host (subseq authority 0 colon)))
        (and (string/= "" host)
             (every (lambda (character)
                      (and (< (char-code character) 128)
                           (or (alphanumericp character) (find character "-._"))))
                    host)
             (port-text? (subseq authority colon))
             host))))

(defun port-text? (text)
  (or (string= "" text)
      (and (char= #\: (char text 0))
           (every #'digit-char-p (subseq text 1))
           (or (= 1 (length text)) (<= 1 (parse-integer text :start 1) 65535)))))

(defun plain-text? (url)
  "True when every character of URL may stand in one: no space, no control character,
nothing past ASCII."
  (every (lambda (character) (< 32 (char-code character) 127)) url))

(defun read-url (url)
  "Two values: what the client parsed, or NIL and then a FAILURE; and the host."
  (flet ((refuse (kind message)
           (return-from read-url (values nil (make-failure :kind kind :message message)))))
    (unless (plain-text? url)
      (refuse :refused-url "a space, a control character or one past ASCII"))
    (let* ((parsed (handler-case (client-parse-url url)
                     (error (condition)
                       (if (find #\@ (or (raw-authority url) ""))
                           (refuse :refused-userinfo "the URL holds a user name or a password")
                           (refuse :refused-url (princ-to-string condition))))))
           (scheme (client-url-scheme parsed))
           (authority (raw-authority url)))
      (when (and (null scheme) (null authority))
        (refuse :refused-url "no scheme"))
      (unless (or (member scheme '("http" "https") :test #'equalp) (spoiled? :open-schemes))
        (refuse :refused-scheme (format nil "the scheme ~A is not http or https" scheme)))
      (when (and (find #\@ (or authority "")) (not (spoiled? :userinfo)))
        (refuse :refused-userinfo "the URL holds a user name or a password"))
      (let ((host (host-of-authority (or authority ""))))
        (unless (or (and host (equalp host (string-trim "[]" (or (client-url-host parsed) ""))))
                    (spoiled? :userinfo) (spoiled? :open-schemes))
          (refuse :refused-url "the host is not one that every parser reads alike"))
        (values parsed (or host (client-url-host parsed)) (equalp "https" scheme))))))

;;; Performing

(defun lisp-outcome (hop peer)
  (let ((kind (cond ((hop-condition hop) :callback-failure)
                    (t (hop-stopped hop))))
        (address (car peer))
        (port (cdr peer))
        (trace (reverse (hop-trace hop))))
    (if kind
        (make-failure :kind kind :message (hop-note hop) :condition (hop-condition hop)
                      :address address :port port :octets (hop-octets hop) :trace trace)
        (make-answer :status (hop-head-status hop) :headers (reverse (hop-headers hop))
                     :body (body-of hop) :address address :port port
                     :octets (hop-octets hop) :trace trace))))

(defun run-hop! (hop socket request host tls? headers note-peer! keep-tls!
                 &key accept-encoding ca-file early-size-check?)
  (let ((stage :connect-failure))
    (handler-case
        (progn
          (multiple-value-bind (octets port)
              (connect-socket! socket (hop-address hop) (hop-port hop))
            (let ((address (address-text octets)))
              (funcall note-peer! address port)
              (check-connection! hop address port)
              (leave-if-stopped! hop)))
          (setf stage :tls-failure)
          (let ((tls (and tls? (funcall keep-tls! (start-tls! socket host ca-file)))))
            (setf stage :transfer-failure)
            (client-exchange! hop request
                              (sb-bsd-sockets:socket-file-descriptor socket) tls
                              headers accept-encoding
                              (lambda (length)
                                (when (and early-size-check? length (> length (hop-limit hop)))
                                  (end-hop! hop :too-large
                                            "Content-Length is more than the limit"))))))
      (error (condition)
        (end-hop! hop stage (princ-to-string condition))))))

(defun perform-lisp-hop (hop request host tls? headers options)
  "Interrupts are held back but for one moment in each turn, so that none comes
between the making of a thing and the note that it is to be freed."
  (let ((*hop* hop) (peer (cons nil nil)))
    (sb-sys:without-interrupts
      (with-resource (socket (make-socket! (hop-address hop)) close-socket!)
        (let ((tls nil))
          (unwind-protect
               (block hop
                 (let ((*leave-hop* (lambda () (return-from hop nil)))
                       (*take-interrupts* (lambda () (sb-sys:with-local-interrupts nil))))
                   (with-turns (hop)
                     (apply #'run-hop! hop socket request host tls? headers
                            (lambda (address port)
                              (setf (car peer) address (cdr peer) port))
                            (lambda (stream) (setf tls stream))
                            options))))
            (when tls
              (close-tls! tls))))))
    (lisp-outcome hop peer)))

(defun fetch-one-hop (url address port
                      &key (limit 1048576) (deadline 10) flag headers
                           (accept-encoding "gzip, deflate") ca-file on-chunk
                           trace? (early-size-check? t) (way :multi))
  "As FETCH-ONE-HOP of hop.lisp, with these differences. ACCEPT-ENCODING \"\" asks for
gzip and deflate, all there is a decoder for, and refuses the rest. TRACE? keeps the
request only. CODE of a failure is always NIL. WAY :ALONE is the client as its manual
has it, with none of the adapter: see CLIENT-ALONE."
  (check-type url string)
  (check-type address string)
  (check-type port (integer 1 65535))
  (check-type limit (integer 1))
  (check-type deadline (real (0)))
  (check-type flag (or null cancel-flag))
  (check-type headers list)
  (check-type way (member :multi :alone))
  (unless (numeric-address-family address)
    (error 'not-a-numeric-address :address address))
  (dolist (header headers)
    (header-line (car header) (cdr header)))
  (when (eq :alone way)
    (return-from fetch-one-hop
      (client-alone url :address address :port port :limit limit :deadline deadline
                        :ca-file ca-file :accept-encoding accept-encoding)))
  (multiple-value-bind (request host tls?) (read-url url)
    (cond ((null request) host)
          ((and flag (cancelled? flag))
           (make-failure :kind :cancelled :message "cancelled before it began"))
          (t
           (forget-variables!)
           (let ((asked (if (equal "" accept-encoding) "gzip, deflate" accept-encoding)))
             (perform-lisp-hop
              (make-hop :limit limit :flag flag :on-chunk on-chunk :address address :port port
                        :wire-limit (wire-limit limit) :trace? trace?
                        :ends-at (+ (get-internal-real-time)
                                    (ceiling (* deadline internal-time-units-per-second)))
                        :codings (if asked (coding-names asked) :any))
              request host tls? headers
              (list :accept-encoding asked :ca-file ca-file
                    :early-size-check? early-size-check?)))))))

;;; For the clients alone

(defun read-alone (body status headers limit)
  "The outcome of reading BODY, a stream of the client's, in pieces until LIMIT is
passed. Nothing else is held to anything. The address is not known: no client says."
  (let ((hop (make-hop :limit limit))
        (piece (make-array 16384 :element-type '(unsigned-byte 8))))
    (serapeum:nlet next ()
      (let ((count (if (hop-stopped hop) 0 (read-sequence piece body))))
        (when (plusp count)
          (cffi:with-pointer-to-vector-data (pointer piece)
            (receive-body! hop pointer count))
          (next))))
    (if (hop-stopped hop)
        (make-failure :kind (hop-stopped hop) :octets (hop-octets hop))
        (make-answer :status status :headers headers :body (body-of hop)
                     :octets (hop-octets hop)))))

(defun alone-failure (condition)
  (make-failure :kind :transfer-failure
                :message (format nil "~(~A~): ~A" (type-of condition) condition)))
