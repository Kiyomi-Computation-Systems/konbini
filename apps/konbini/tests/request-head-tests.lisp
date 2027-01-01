;;;; The bound on a request's head (ADR 0003, "Request limits"; FL-APP-24): the
;;;; request line and every header line, through the empty line that ends them, are at
;;;; most 16384 octets, and a longer one is answered 431 without being read. Helpers are
;;;; prefixed RH-.

(in-package #:konbini.app.tests)

(defconstant +rh-octets+ 16384
  "The bound, written out, so that no test reads it from the code it judges.")

(defun rh-padded (octets request-line &rest header-lines)
  "A head of exactly OCTETS octets: REQUEST-LINE, a Host, HEADER-LINES and one X-Pad
header that fills it up."
  (flet ((head (pad)
           (apply #'bd-lines request-line "Host: h"
                  (append header-lines (list (concatenate 'string "X-Pad: " pad))))))
    (head (make-string (- octets (length (head ""))) :initial-element #\a))))

(defun rh-receive (client)
  "Everything CLIENT receives, as a string, and how it ended: :CLOSED by an orderly
end, :RESET, or :TIMEOUT after 5 s. HC-READ-ALL calls a reset closed too."
  (let* ((socket (hc-client-socket client))
         (descriptor (sb-bsd-sockets:socket-file-descriptor socket))
         (buffer (make-array 4096 :element-type '(unsigned-byte 8))))
    (serapeum:nlet receive ((chunks '()))
      (flet ((done (reason) (values (%hc-decode (%hc-concatenate chunks)) reason)))
        (if (not (sb-sys:wait-until-fd-usable descriptor :input 5))
            (done :timeout)
            (let ((count (handler-case
                             (nth-value 1 (sb-bsd-sockets:socket-receive socket buffer nil))
                           (sb-bsd-sockets:socket-error () nil))))
              (cond ((null count) (done :reset))
                    ((zerop count) (done :closed))
                    (t (receive (cons (subseq buffer 0 count) chunks))))))))))

(defmacro rh-with-client ((client port) &body body)
  `(let ((,client (hc-open ,port)))
     (unwind-protect (progn ,@body)
       (hc-close ,client))))

;;; Over a real socket

(define-test request-head-of-the-bound-is-served
  ;; WATCHED: the bound one octet lower
  (bd-with (port world application)
    (let ((text (rh-padded +rh-octets+ "GET /api/v1/bd/ok HTTP/1.1")))
      (is = +rh-octets+ (length text))
      (multiple-value-bind (status headers body) (bd-send port text)
        (declare (ignore headers))
        (is eql 200 status)
        (is equal "ok" body)))))

(define-test request-head-one-octet-over-the-bound-is-431
  ;; WATCHED: the bound one octet higher; the code of another Problem; the event left out
  (bd-with (port world application)
    (let ((before (bd-completed world))
          (text (rh-padded (1+ +rh-octets+) "GET /api/v1/bd/ok?q=target-secret HTTP/1.1"
                           "Cookie: cookie-secret")))
      (is = (1+ +rh-octets+) (length text))
      (multiple-value-bind (headers body)
          (bd-problem port 431 "request_header_fields_too_large" text)
        (is equal "Request header fields too large" (bd-member body "title"))
        (is equal "close" (string-downcase (bd-header headers "connection")))
        (is equal (princ-to-string (length body)) (bd-header headers "content-length"))
        (true (bd-header headers "date"))
        (false (bd-header headers "server"))
        ;; logged once, as every answer is, with nothing of the request
        (is = (1+ before) (bd-completed world))
        (let ((fields (bd-last world "request_completed")))
          (is equal '("request_id" "method" "status" "duration_ms") (bd-names fields))
          (is equal (bd-header headers "x-request-id") (bd-field fields "request_id"))
          (is eql 431 (bd-field fields "status"))))
      (is = 0 (length *bd-requests*))
      (is equal '() (bd-events world "request_failed"))
      (is equal '() (bd-events world "server_warning"))
      (false (search "-secret" (prin1-to-string (fk-reported world)))))
    (is eql 200 (bd-get port "/health"))))

(define-test request-head-is-judged-at-the-bound-and-not-at-its-end
  ;; The client sends the 16384 octets and no more, and its head has not ended. A server
  ;; that wanted one octet more would wait for it until its timeout and answer nothing.
  ;; WATCHED: the bound asked for after an octet is read, not before
  (bd-with (port world application)
    (rh-with-client (client port)
      (hc-send client (subseq (rh-padded (1+ +rh-octets+) "GET /health HTTP/1.1")
                              0 +rh-octets+))
      (is eql 431 (hc-parse-response (rh-receive client))))))

(define-test request-head-without-end-is-answered-while-it-is-sent
  ;; The client sends until the server is gone. What it could send is the bound, what the
  ;; server throws away afterwards and the kernel's buffers; a server that read the head to
  ;; its end would take all 64 MiB.
  ;; WATCHED: no bound
  (bd-with (port world application)
    (rh-with-client (client port)
      (let* ((most (* 64 1024 1024))
             (piece (make-string 65536 :initial-element #\a))
             (sent (handler-case
                       (progn
                         (hc-send client (format nil "GET /health HTTP/1.1~C~CCookie: "
                                                 #\Return #\Linefeed))
                         (serapeum:nlet next ((sent 0))
                           (if (>= sent most)
                               sent
                               (if (handler-case (progn (hc-send client piece) t)
                                     (sb-bsd-sockets:socket-error () nil))
                                   (next (+ sent (length piece)))
                                   sent))))
                     (sb-bsd-sockets:socket-error () 0))))
        (true (< sent (floor most 2)) "the server took ~D octets" sent)
        (is eql 431 (hc-parse-response (rh-receive client)))))))

(define-test request-head-refused-is-answered-before-an-orderly-end
  ;; A close with octets unread resets the connection, and a client may lose the answer.
  ;; WATCHED: the rest of what was sent not read and the end of the output not said
  (bd-with (port world application)
    (dolist (octets '(16385 20000 100000 200000))
      (rh-with-client (client port)
        (hc-send client (rh-padded octets "GET /health HTTP/1.1"))
        (multiple-value-bind (text reason) (rh-receive client)
          (is eq :closed reason "~D octets" octets)
          (is eql 431 (hc-parse-response text) "~D octets" octets))))))

(define-test request-line-alone-over-the-bound-is-431
  ;; WATCHED: the count begun after the first line
  (bd-with (port world application)
    (bd-problem port 431 "request_header_fields_too_large"
                (bd-target (format nil "/~A" (make-string +rh-octets+ :initial-element #\a))))
    (bd-problem port 431 "request_header_fields_too_large"
                (make-string (* 2 +rh-octets+) :initial-element #\a))))

(define-test request-head-of-many-small-lines-over-the-bound-is-431
  ;; It is the sum that is bounded. WATCHED: the count begun again at each line
  (bd-with (port world application)
    (flet ((lines (count)
             (apply #'bd-lines "GET /api/v1/bd/ok HTTP/1.1" "Host: h"
                    (rh-small-lines count))))
      (is eql 200 (bd-send port (lines 500)))
      (bd-problem port 431 "request_header_fields_too_large" (lines 1000)))))

(defun rh-small-lines (count)
  "COUNT header lines of 20 octets each, with their ends."
  (mapcar (lambda (index) (format nil "X-Line-~4,'0D: abcde" index)) (alexandria:iota count)))

;;; The body

(defun rh-body-handler (arrival)
  "Answer the number of octets of ARRIVAL's body, and the sum of their codes."
  (if (getf arrival :notice)
      nil
      (let ((read-chunk (getf arrival :read-chunk)))
        (serapeum:nlet next ((octets 0) (sum 0))
          (let ((piece (funcall read-chunk)))
            (if piece
                (next (+ octets (length piece)) (+ sum (reduce #'+ piece)))
                (list 200 '(:content-type "text/plain") (format nil "~D ~D" octets sum))))))))

(defun rh-chunked (body)
  "BODY in the chunked coding, in chunks of 5000."
  (with-output-to-string (out)
    (serapeum:nlet next ((start 0))
      (let ((end (min (length body) (+ start 5000))))
        (format out "~X~C~C~A~C~C" (- end start) #\Return #\Linefeed
                (subseq body start end) #\Return #\Linefeed)
        (when (< start end)
          (next end))))))

(define-test request-head-bound-leaves-the-body-alone
  ;; A head that Chunga ends at a line of white space has no empty line in it, so what
  ;; follows it is still counted: the body is read past the count.
  ;; WATCHED: the body read through the counting stream, which counts that one's body; and
  ;; with the count never ended besides, every body
  (let* ((body (make-string 200000 :initial-element #\b))
         (expected (format nil "200000 ~D" (* 200000 (char-code #\b))))
         (crlf (coerce '(#\Return #\Linefeed) 'string)))
    (ls-with-listener (listener port #'rh-body-handler)
      (dolist (row (list (list "Content-Length: 200000" body)
                         (list "Transfer-Encoding: chunked" (rh-chunked body))))
        (destructuring-bind (framing sent) row
          (dolist (end (list crlf (concatenate 'string " " crlf " " crlf)))
            (multiple-value-bind (status headers answer)
                (bd-send port (concatenate 'string "POST /x HTTP/1.1" crlf "Host: h" crlf
                                           framing crlf end sent))
              (declare (ignore headers))
              (is eql 200 status "~A" framing)
              (is equal expected answer "~A" framing))))))))

;;; After the answer

(define-test request-head-refused-ends-the-answer-before-the-connection
  ;; The client is told at once that the answer is whole, while the server still takes what
  ;; is sent: on a connection that is closed the second send fails.
  ;; WATCHED: the end of the output not said; the rest of what was sent not read
  (bd-with (port world application)
    (rh-with-client (client port)
      (hc-send client (rh-padded (1+ +rh-octets+) "GET /health HTTP/1.1"))
      (is eq :closed (nth-value 1 (rh-receive client)))
      (true (handler-case (progn (hc-send client "a")
                                 (sleep 0.05)
                                 (hc-send client "a")
                                 t)
              (sb-bsd-sockets:socket-error () nil))))))

(define-test request-head-refused-does-not-keep-an-idle-connection
  ;; What is still sent is taken for one second; after that the connection is closed,
  ;; though the client neither sends nor closes: two sends then fail.
  ;; WATCHED: the one second made an hour
  (bd-with (port world application)
    (rh-with-client (client port)
      (hc-send client (rh-padded (1+ +rh-octets+) "GET /health HTTP/1.1"))
      (is eq :closed (nth-value 1 (rh-receive client)))
      (sleep 2)
      (true (handler-case (progn (hc-send client "a")
                                 (sleep 0.05)
                                 (hc-send client "a")
                                 nil)
              (sb-bsd-sockets:socket-error () t))))))

;;; An answer that fails

(define-test request-head-refusal-that-fails-is-a-bare-431
  ;; WATCHED: the handler's ERROR not handled
  (let ((log (make-ls-log)))
    (ls-with-listener (listener port (lambda (arrival)
                                       (cond ((getf arrival :notice)
                                              (ls-log! log (getf arrival :notice))
                                              nil)
                                             ((getf arrival :server-status)
                                              (error "SERVER-ANSWER-SECRET"))
                                             (t (list 200 '() "")))))
      (multiple-value-bind (status headers body raw)
          (bd-send port (rh-padded (1+ +rh-octets+) "GET /health HTTP/1.1"))
        (declare (ignore headers))
        (is eql 431 status)
        (is equal "" body)
        (false (search "SECRET" raw)))
      (is equal '("server_answer_failed") (ls-entries log)))))

(define-test request-head-refusal-whose-notice-fails-too-ends-the-connection-alone
  ;; WATCHED: the ERROR let go, which ends the process
  (ls-with-listener (listener port (lambda (arrival)
                                     (when (or (getf arrival :notice)
                                               (getf arrival :server-status))
                                       (error "no answer and no notice"))
                                     (list 200 '() "")))
    (is equal "" (nth-value 3 (bd-send port (rh-padded (1+ +rh-octets+)
                                                       "GET /health HTTP/1.1"))))
    (is eql 200 (bd-get port "/health"))))

;;; The stream

(defclass rh-peer (sb-gray:fundamental-binary-input-stream
                   sb-gray:fundamental-binary-output-stream)
  ((sent :initarg :sent :reader rh-sent
         :documentation "The octets the peer sends, over and over.")
   (read :initform 0 :accessor rh-read :documentation "How many were read of them.")
   (calls :initform '() :accessor rh-calls :documentation "What was called, newest first."))
  (:documentation "A connection's stream that notes what is asked of it."))

(defmethod stream-element-type ((stream rh-peer)) '(unsigned-byte 8))

(defmethod sb-gray:stream-read-byte ((stream rh-peer))
  (prog1 (aref (rh-sent stream) (mod (rh-read stream) (length (rh-sent stream))))
    (incf (rh-read stream))))

(defmethod sb-gray:stream-listen ((stream rh-peer))
  (push :listen (rh-calls stream))
  t)

(defmethod sb-gray:stream-write-byte ((stream rh-peer) octet)
  (push (list :byte octet) (rh-calls stream))
  octet)

(defmethod sb-gray:stream-write-sequence ((stream rh-peer) sequence &optional (start 0) end)
  (push (list :sequence (coerce (subseq sequence start end) 'list)) (rh-calls stream))
  sequence)

(defmethod sb-gray:stream-finish-output ((stream rh-peer))
  (push :finish (rh-calls stream))
  nil)

(defmethod sb-gray:stream-force-output ((stream rh-peer))
  (push :force (rh-calls stream))
  nil)

(defmethod close ((stream rh-peer) &key abort)
  (push (list :close abort) (rh-calls stream))
  (call-next-method))

(defun rh-streams (&rest codes)
  "A stream that bounds the head, on a peer that sends CODES, a list of octets and
strings, over and over; and the peer."
  (let ((peer (make-instance
               'rh-peer
               :sent (coerce (alexandria:mappend
                              (lambda (code)
                                (if (stringp code) (map 'list #'char-code code) (list code)))
                              codes)
                             'vector))))
    (values (konbini.app::%bound-head peer) peer)))

(defun rh-read-most (stream most)
  "Read octets of STREAM until MOST are read or it refuses: how many, and whether it
refused."
  (serapeum:nlet next ((count 0))
    (if (= count most)
        (values count nil)
        (if (handler-case (progn (read-byte stream) t)
              (konbini.app::request-head-too-large () nil))
            (next (1+ count))
            (values count t)))))

(define-test head-bound-takes-no-octet-past-the-bound
  ;; WATCHED: the bound asked for after an octet is read, not before
  (multiple-value-bind (stream peer) (rh-streams "a")
    (is equal (list +rh-octets+ t)
        (multiple-value-list (rh-read-most stream (* 2 +rh-octets+))))
    (is = +rh-octets+ (rh-read peer))))

(define-test head-bound-ends-with-the-empty-line-and-only-with-it
  ;; Chunga ends a line at CR LF alone, so bare line feeds are octets of a line.
  ;; WATCHED: a count that never ends; LF LF taken for the end; CR LF x CR LF taken for it;
  ;; CR LF CR CR LF taken for it
  (flet ((refused? (&rest codes)
           (nth-value 1 (rh-read-most (apply #'rh-streams codes) (* 2 +rh-octets+)))))
    (is eq nil (refused? "GET / HTTP/1.1" 13 10 "A: b" 13 10 13 10))
    (is eq nil (refused? 13 13 10 13 10))
    (is eq t (refused? "a" 10 10))
    (is eq t (refused? "a" 10 10 10 10))
    (is eq t (refused? "a" 10 10 13 10))
    (is eq t (refused? "a" 13 10 " " 13 10))
    (is eq t (refused? "a" 13 10 13 13 10))
    (is eq t (refused? "a" 13 10 10 13))
    (is eq t (refused? "a" 13 13))))

(define-test head-bound-holds-for-a-read-of-a-sequence
  ;; WATCHED: a sequence read from the peer at once while the head lasts
  (multiple-value-bind (stream peer) (rh-streams "a")
    (let ((buffer (make-array (* 2 +rh-octets+) :element-type '(unsigned-byte 8))))
      (true (handler-case (progn (read-sequence buffer stream) nil)
              (konbini.app::request-head-too-large () t)))
      (is = +rh-octets+ (rh-read peer))))
  (let ((stream (rh-streams "abc" 13 10 13 10))
        (buffer (make-array 40000 :element-type '(unsigned-byte 8) :initial-element 0)))
    (is = 39999 (read-sequence buffer stream :start 1 :end 39999))
    (is equalp #(0 97 98 99 13 10 13 10 97) (subseq buffer 0 9))
    (is = 0 (aref buffer 39999))))

(define-test head-bound-passes-everything-else-through
  ;; WATCHED: each method in turn left out
  (multiple-value-bind (stream peer) (rh-streams "a")
    (is equal '(unsigned-byte 8) (stream-element-type stream))
    (true (input-stream-p stream))
    (true (output-stream-p stream))
    (true (listen stream))
    (write-byte 7 stream)
    (write-sequence #(1 2 3 4) stream :start 1 :end 3)
    (force-output stream)
    (finish-output stream)
    (true (open-stream-p stream))
    (close stream :abort t)
    (false (open-stream-p stream))
    (false (open-stream-p peer))
    (is equal '(:listen (:byte 7) (:sequence (2 3)) :force :finish (:close t))
        (reverse (rh-calls peer)))
    (is = 0 (rh-read peer))))

;;; A client that is gone

(defclass rh-gone-peer (rh-peer) ()
  (:documentation "A peer that sends without end and can be sent nothing."))

(defmethod sb-gray:stream-write-sequence ((stream rh-gone-peer) sequence &optional start end)
  (declare (ignore sequence start end))
  (error 'stream-error :stream stream))

(define-test request-head-refusal-that-cannot-be-written-is-a-notice
  ;; and what is thrown away after it is bounded, however fast it comes.
  ;; WATCHED: the failed write not handled; no bound on what is thrown away
  (let* ((seen '())
         (app (lambda (env)
                (push env seen)
                (list 431 '(:x-request-id "the-id") (map '(vector (unsigned-byte 8)) #'char-code "b"))))
         (peer (make-instance 'rh-gone-peer :sent #(97))))
    (konbini.app::%refuse-head!
     (make-instance 'clack.handler.hunchentoot::clack-acceptor :app app) peer)
    (is = 2 (length seen))
    (is equal '(:konbini-server-status 431) (second seen))
    (is eq 'stream-error (type-of (getf (first seen) :konbini-unwritten)))
    (is equal "the-id" (getf (first seen) :request-id))
    (true (<= 1 (rh-read peer) 262144) "~D octets" (rh-read peer))))

(define-test a-notice-of-an-unwritten-refusal-names-its-request
  ;; WATCHED: the case left out of the application of the listener
  (let* ((log (make-ls-log))
         (app (konbini.app::%clack-app nil (lambda (arrival) (ls-log! log arrival) nil))))
    (let ((hunchentoot:*acceptor* nil))
      (funcall app (list :konbini-unwritten (make-condition 'stream-error) :request-id "the-id")))
    (is equal '((:notice "response_write_failed" :condition "STREAM-ERROR" :request-id "the-id"))
        (ls-entries log))))
