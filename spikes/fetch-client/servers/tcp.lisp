;;;; The scripted TCP server: its own process, started by servers.lisp.
;;;;
;;;;   scripts/sbcl-sealed.sh --non-interactive --load servers/tcp.lisp \
;;;;       --end-toplevel-options SPEC-FILE
;;;;
;;;; SPEC-FILE holds one property list: :ADDRESS, :PORT (0 for any) and :STEPS,
;;;; which every connection runs from the start, each on its own thread.
;;;; GUIDE.org lists the steps. It logs to standard output, and it ends when
;;;; its standard input does, so it cannot outlive the probe that started it.
;;;;
;;;; Spike code: read it, never reuse it (spikes/README.org).

(require "sb-bsd-sockets")
(asdf:load-system "serapeum")

(defpackage #:fetch-client-server
  (:use #:cl))
(in-package #:fetch-client-server)

(defvar *log-lock* (sb-thread:make-mutex :name "log"))

(defun note (control &rest arguments)
  (sb-thread:with-mutex (*log-lock*)
    (format t "~&~?~%" control arguments)
    (finish-output)))

(defstruct connection
  (number 0 :read-only t) (stream nil :read-only t) (sent 0))

(defun octets-of (text)
  (map '(vector (unsigned-byte 8)) #'char-code text))

(defun send! (connection octets)
  (write-sequence octets (connection-stream connection))
  (finish-output (connection-stream connection))
  (incf (connection-sent connection) (length octets)))

(defun read-head-line (stream)
  "The next line without its CRLF, or NIL at the end of the stream."
  (serapeum:nlet next ((characters '()))
    (let ((octet (read-byte stream nil nil)))
      (cond ((null octet) nil)
            ((= 10 octet)
             (string-right-trim '(#\Return) (coerce (nreverse characters) 'string)))
            (t (next (cons (code-char octet) characters)))))))

(defun await-request! (connection)
  (serapeum:nlet next ((mark "REQUEST"))
    (let ((line (read-head-line (connection-stream connection))))
      (cond ((null line) (note "GONE ~D before its request ended" (connection-number connection)))
            ((string= "" line) nil)
            (t (note "~A ~D ~A" mark (connection-number connection) line)
               (next "HEADER"))))))

(defun fill! (connection count octet)
  "Send COUNT octets, 64 KiB at a time."
  (let ((block (make-array 65536 :element-type '(unsigned-byte 8) :initial-element octet)))
    (serapeum:nlet next ((left count))
      (when (plusp left)
        (send! connection (if (< left 65536) (subseq block 0 left) block))
        (next (- left 65536))))))

(defun send-file! (connection path)
  (with-open-file (file path :element-type '(unsigned-byte 8))
    (let ((block (make-array 65536 :element-type '(unsigned-byte 8))))
      (serapeum:nlet next ()
        (let ((count (read-sequence block file)))
          (when (plusp count)
            (send! connection (subseq block 0 count))
            (next)))))))

(defun hold! (connection)
  "Say nothing more, and keep the connection until the peer closes it."
  (serapeum:nlet next ()
    (when (read-byte (connection-stream connection) nil nil)
      (next)))
  (note "GONE ~D closed by the peer" (connection-number connection)))

(defun run-step! (connection step)
  (destructuring-bind (operation &rest arguments) step
    (ecase operation
      (:await-request (await-request! connection))
      (:send (dolist (text arguments) (send! connection (octets-of text))))
      (:fill (fill! connection (first arguments) (or (second arguments) 0)))
      (:send-file (send-file! connection (first arguments)))
      (:pause (sleep (first arguments)))
      (:repeat (dotimes (turn (first arguments))
                 (dolist (inner (rest arguments)) (run-step! connection inner))))
      (:hold (hold! connection)))))

(defun serve! (socket number steps)
  (let ((connection (make-connection
                     :number number
                     :stream (sb-bsd-sockets:socket-make-stream
                              socket :input t :output t :buffering :full
                                     :element-type '(unsigned-byte 8)))))
    (unwind-protect
         (handler-case (dolist (step steps) (run-step! connection step))
           ;; The peer went away: what the limits and the cancellation do.
           (error (condition)
             (note "GONE ~D ~A" number (substitute #\Space #\Newline
                                                   (princ-to-string condition)))))
      (note "DONE ~D sent ~D octets" number (connection-sent connection))
      (close (connection-stream connection) :abort t)
      (sb-bsd-sockets:socket-close socket :abort t))))

(defun address-text (address)
  (if (= 4 (length address))
      (format nil "~{~D~^.~}" (coerce address 'list))
      (format nil "~(~{~2,'0x~2,'0x~^:~}~)" (coerce address 'list))))

(defun accept-forever! (listener steps)
  (serapeum:nlet next ((number 1))
    (multiple-value-bind (socket address port) (sb-bsd-sockets:socket-accept listener)
      (note "ACCEPT ~D from ~A:~D" number (address-text address) port)
      (sb-thread:make-thread #'serve! :arguments (list socket number steps)))
    (next (1+ number))))

(defun bound-listener (address port)
  "A socket bound to ADDRESS, which is IPv6 when it holds a colon."
  (multiple-value-bind (class octets)
      (if (find #\: address)
          (values 'sb-bsd-sockets:inet6-socket (sb-bsd-sockets:make-inet6-address address))
          (values 'sb-bsd-sockets:inet-socket (sb-bsd-sockets:make-inet-address address)))
    (let ((listener (make-instance class :type :stream :protocol :tcp)))
      (setf (sb-bsd-sockets:sockopt-reuse-address listener) t)
      (sb-bsd-sockets:socket-bind listener octets port)
      listener)))

(defun main (spec)
  (let ((listener (bound-listener (getf spec :address) (getf spec :port))))
    (sb-bsd-sockets:socket-listen listener 128)
    (note "LISTEN ~A:~D" (getf spec :address)
          (nth-value 1 (sb-bsd-sockets:socket-name listener)))
    (sb-thread:make-thread #'accept-forever! :arguments (list listener (getf spec :steps)))
    (serapeum:nlet next ()
      (when (read-line *standard-input* nil nil) (next)))
    (sb-ext:exit :code 0 :abort t)))

(main (with-open-file (file (car (last sb-ext:*posix-argv*)))
        (with-standard-io-syntax (read file))))
