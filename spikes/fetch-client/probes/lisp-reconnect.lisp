;;;; Case 1 for a client written in Lisp, when the request or the head goes wrong. A
;;;; client may take a stream it was given for an idle one that the server closed in the
;;;; meantime, connect again by itself, to the host of the URL, by name, and send the
;;;; request again. The address checked is then not the one used. Passes when, for a
;;;; connection closed at once, closed after the request, reset, or answered with a head
;;;; that cannot be read, no name is looked up, no other server is connected to, and the
;;;; chosen one gets one connection.
;;;;
;;;; The same with the client given a plain stream, as its manual has it, is shown and
;;;; not judged.
;;;;
;;;; To watch the verdict fail, set SPIKE_BREAK:
;;;;   reconnects  the client may close its stream without the end of the hop, which
;;;;               only Dexador does
;;;;   elsewhere   after the hop the client is asked again, by the name in the URL

(require "sb-bsd-sockets")
(in-package #:fetch-client)

(defparameter *break* (uiop:getenv "SPIKE_BREAK"))
(when (equal *break* "reconnects")
  (setf *spoiled* '(:reconnects)))

(defparameter *name* "answers-b.test" "A name that the resolver of this probe answers B.")
(defparameter *a* "127.0.0.2")
(defparameter *b* "127.0.0.1")

(defvar *asked* '() "What the system resolver was asked, newest first.")

(sb-int:encapsulate 'sb-bsd-sockets:get-host-by-name 'record
                    (lambda (function name &rest arguments)
                      (push name *asked*)
                      (apply function (if (equalp name *name*) *b* name) arguments)))

(defparameter *endings*
  `(("closed at once" (:pause 0))
    ("closed after the request" (:await-request))
    ("closed in the head" (:await-request) (:send "HTTP/1.1 200 OK"))
    ("a head with a bad status line" (:await-request)
     (:send ,(http-head "HTTP/1.1 20x OK" "Content-Length: 0")))
    ("a head with a bad version" (:await-request)
     (:send ,(http-head "HTTP/1.x 200 OK" "Content-Length: 0")))
    ("a head with a bad field name" (:await-request)
     (:send ,(http-head "HTTP/1.1 200 OK" "bad name: 1" "Content-Length: 0")))
    ("a head with a control character" (:await-request)
     (:send ,(http-head "HTTP/1.1 200 OK" (format nil "X: a~Cb" (code-char 1)) "Content-Length: 0")))
    ("a length too large to be one" (:await-request)
     (:send ,(http-head "HTTP/1.1 200 OK" "Content-Length: 99999999999999999999999999")))))

(defun bare-stream-fetch (url address port)
  "The client with a connected stream of usocket's and nothing else of the adapter."
  (let ((stream (usocket:socket-stream
                 (usocket:socket-connect address port :element-type '(unsigned-byte 8)))))
    (unwind-protect
         (handler-case
             (ecase *client*
               (:dexador
                (list :answer (nth-value 1 (funcall 'dexador-with-stream url stream))))
               (:drakma
                (list :answer (nth-value 1 (funcall 'drakma-with-stream url stream)))))
           (error (condition) (list :error (type-of condition))))
      (close stream :abort t))))

(ecase *client*
  (:dexador
   (defun dexador-with-stream (url stream)
     (uiop:symbol-call '#:dexador '#:request url :stream stream :max-redirects 0 :proxy nil
                       :use-connection-pool nil :headers '(("User-Agent" . "konbini-spike")))))
  (:drakma
   (defun drakma-with-stream (url stream)
     (uiop:symbol-call '#:drakma '#:http-request url :redirect nil :user-agent "konbini-spike"
                       :stream (flexi-streams:make-flexi-stream
                                (chunga:make-chunked-stream stream) :external-format :latin-1)))))

(defun hop-ending (url address port)
  (let ((outcome (fetch-one-hop url address port :deadline 5)))
    (when (equal *break* "elsewhere")
      (client-alone url :limit 1000 :deadline 2))
    (if (answer-p outcome)
        (list :answer (answer-status outcome))
        (list (failure-kind outcome) (failure-message outcome)))))

(defun try-ending (label steps b fetch)
  "True when only the chosen server was connected to, once, and no name was asked for."
  (with-server (a (start-scripted-server! steps :address *a* :port (server-port b)))
    (let ((before (server-connections b)))
      (setf *asked* '())
      (let ((ending (funcall fetch (format nil "http://~A:~D/" *name* (server-port b))
                             *a* (server-port b))))
        (sleep 0.3)
        (let ((at-a (server-connections a))
              (at-b (- (server-connections b) before))
              (names (remove-if (lambda (name) (and (stringp name) (numeric-address-family name)))
                                (reverse *asked*))))
          (observe label (list :ending ending :connections-at-a at-a :at-b at-b :asked names))
          (and (= 1 at-a) (zerop at-b) (null names)))))))

(observe "SPIKE_BREAK" *break*)

(with-server (b (start-scripted-server!
                 `((:await-request)
                   (:send ,(http-head "HTTP/1.1 200 OK" "Content-Length: 6") "from B"))
                 :address *b*))
  (section "the client with a plain stream, not judged")
  (let* ((alone (mapcar (lambda (entry)
                          (try-ending (first entry) (rest entry) b #'bare-stream-fetch))
                        *endings*))
         (failed (progn
                   (section "the hop")
                   (remove nil
                           (mapcar
                            (lambda (entry)
                              (if (try-ending (first entry) (rest entry) b #'hop-ending)
                                  nil
                                  (first entry)))
                            *endings*)))))
    (section "conclusion")
    (verdict 1 (if failed :fail :pass)
             (format nil "~D ways to spoil the head or the connection: ~:[no name looked up, no second connection~;ANOTHER CONNECTION OR A LOOKUP after ~:*~{~A~^, ~}~]; the client given a plain stream connected elsewhere after ~D of them"
                     (length *endings*) failed (count nil alone)))))
