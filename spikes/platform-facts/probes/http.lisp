;;;; A raw HTTP client and a Clack test application, shared by the
;;;; hunchentoot and shutdown probes. Loaded after common.lisp.

(pushnew :hunchentoot-no-ssl *features*)
(asdf:load-system "clack")
(asdf:load-system "clack-handler-hunchentoot")
(in-package #:platform-facts)

(defun free-port ()
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (unwind-protect
         (progn (sb-bsd-sockets:socket-bind socket #(127 0 0 1) 0)
                (nth-value 1 (sb-bsd-sockets:socket-name socket)))
      (sb-bsd-sockets:socket-close socket))))

(defun crlf (&rest lines)
  (format nil "~{~A~C~C~}" (mapcan (lambda (line) (list line #\Return #\Linefeed)) lines)))

(defun get-request (path &rest headers)
  (apply #'crlf (format nil "GET ~A HTTP/1.1" path) "Host: probe" (append headers (list ""))))

(defun read-to-end (stream)
  "Everything the peer sends until it closes, as a string. A reset counts as
a close."
  (with-output-to-string (out)
    (handler-case
        (serapeum:nlet next ()
          (let ((char (read-char stream nil nil)))
            (when char (write-char char out) (next))))
      (stream-error () nil)
      (sb-int:simple-stream-error () nil))))

(defun exchange (port text &key (before-read (constantly nil)))
  "Connect, send TEXT, read until the server closes. Returns the reply, the
seconds it took, and :refused if nothing listened."
  (let ((start (now)))
    (handler-case
        (let ((socket (usocket:socket-connect "127.0.0.1" port)))
          (unwind-protect
               (let ((stream (usocket:socket-stream socket)))
                 (handler-case (progn (write-string text stream) (finish-output stream))
                   (stream-error () nil))
                 (funcall before-read stream)
                 (values (read-to-end stream) (seconds-since start)))
            (ignore-errors-on-close socket)))
      (usocket:connection-refused-error () (values :refused (seconds-since start))))))

(defun ignore-errors-on-close (socket)
  (handler-case (usocket:socket-close socket)
    (error () nil)))

(defun status-line (reply)
  (cond ((not (stringp reply)) reply)
        ((string= reply "") :closed-without-reply)
        (t (string-right-trim '(#\Return) (subseq reply 0 (position #\Linefeed reply))))))

(defun count-occurrences (needle haystack)
  (serapeum:nlet next ((start 0) (count 0))
    (let ((found (search needle haystack :start2 start)))
      (if found (next (+ found (length needle)) (1+ count)) count))))

;;; The application. /slow/N sleeps N seconds. It counts handlers running now
;;; and the most that ever ran at once.
(defparameter *running* (list 0))
(defparameter *most-running* 0)
(defparameter *completed* (list 0))
(defparameter *lock* (sb-thread:make-mutex :name "probe counters"))

(defun reset-counters! ()
  (sb-thread:with-mutex (*lock*)
    (setf (first *running*) 0 *most-running* 0 (first *completed*) 0)))

(defun app (env)
  (let* ((path (getf env :path-info))
         (seconds (if (uiop:string-prefix-p "/slow/" path)
                      (parse-integer path :start 6)
                      0)))
    (sb-thread:with-mutex (*lock*)
      (incf (first *running*))
      (setf *most-running* (max *most-running* (first *running*))))
    (unwind-protect
         (progn (sleep seconds)
                (sb-thread:with-mutex (*lock*) (incf (first *completed*)))
                (list 200 '(:content-type "text/plain") (list (format nil "slept ~D" seconds))))
      (sb-thread:with-mutex (*lock*) (decf (first *running*))))))

(defun listening? (port)
  (handler-case (progn (usocket:socket-close (usocket:socket-connect "127.0.0.1" port)) t)
    (usocket:connection-refused-error () nil)))

(defun start-server (port &rest options)
  (let ((handler (apply #'clack:clackup #'app :server :hunchentoot :address "127.0.0.1"
                        :port port :use-default-middlewares nil :silent t :debug nil
                        options)))
    (wait-until (lambda () (listening? port)))
    handler))
