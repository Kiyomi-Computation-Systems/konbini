;;;; Case 5: a body delimited by the close of the connection, with neither a
;;;; Content-Length nor chunking. Passes when the whole body is returned.
;;;;
;;;; The last part is an observation: over TLS a server says that it is done, so a
;;;; connection that was cut can be told from one that was closed.
;;;;
;;;; This is the worked probe of GUIDE.org.
;;;;
;;;; SPIKE_BREAK=no-close, for a client in Lisp, takes a body without a length for an
;;;; empty one.

(in-package #:fetch-client)

(when (equal "no-close" (uiop:getenv "SPIKE_BREAK"))
  (setf *spoiled* '(:no-close)))

(defparameter *fill* 200000)
(defparameter *tail* "the last octets before the close")

(section "a body that ends when the peer closes")

(defparameter *sent*
  (concatenate '(vector (unsigned-byte 8))
               (make-array *fill* :initial-element 65) (text-to-octets *tail*)))

(with-server (server (start-scripted-server!
                      `((:await-request)
                        (:send ,(http-head "HTTP/1.1 200 OK" "Content-Type: text/plain"))
                        (:fill ,*fill* 65)
                        (:pause 0.3)    ; the tail comes in a segment of its own
                        (:send ,*tail*))))
  (let* ((outcome (observe-outcome
                   (fetch-one-hop "http://site.test/feed"
                                  (server-address server) (server-port server))))
         (body (if (answer-p outcome) (answer-body outcome) #()))
         (intact (or (mismatch *sent* body) (length *sent*))))
    (observe "octets sent" (length *sent*))
    (observe "the body's last octets"
             (octets-to-text (subseq body (max 0 (- (length body) (length *tail*))))))
    (observe "the server's log" (server-log server))
    (verdict 5
             (if (and (answer-p outcome)
                      (= 200 (answer-status outcome))
                      (null (answer-header outcome "content-length"))
                      (null (answer-header outcome "transfer-encoding"))
                      (equalp *sent* body))
                 :pass
                 :fail)
             (format nil "~D octets returned, the first ~D of the ~D sent are intact"
                     (length body) intact (length *sent*)))))

;;; Not part of the verdict: such a body over TLS, ended properly and cut

(section "not part of the verdict: over TLS, the connection closed properly, and cut")

(defparameter *authority* (make-authority!))
(defparameter *certificate* (issue-certificate! *authority* "site.test"))

(defun tls-hop (server)
  (fetch-one-hop "https://site.test/page" (server-address server) (server-port server)
                 :ca-file (certificate-file *authority*) :deadline 10))

(defun observe-ending (label outcome)
  (observe label (etypecase outcome
                   (answer (list :answer (octets-to-text (answer-body outcome))))
                   (failure (list (failure-kind outcome) (failure-code outcome)
                                  (failure-message outcome)
                                  :octets (failure-octets outcome))))))

;;; After a file s_server closes the connection as TLS says, with a close_notify.
(write-octets-file! "page" (http-head "HTTP/1.1 200 OK") "hello, and mo")
(with-server (server (start-tls-server! *certificate* :mode :files
                                                      :directory (scratch-directory)))
  (observe-ending "closed by the server" (tls-hop server)))

;;; The kit's way to stop a server kills it, which sends none.
(let* ((server (start-tls-server! *certificate* :mode :silent))
       (hop (sb-thread:make-thread #'tls-hop :arguments (list server))))
  (wait-until (lambda () (find "GET /page HTTP/1.1" (server-log server) :test #'search))
              :timeout 5)
  (tls-server-send! server (http-head "HTTP/1.1 200 OK") "hello, and mo")
  (sleep 0.5)
  (stop-server! server)
  (observe-ending "cut: the server was killed" (sb-thread:join-thread hop)))
(observe "what this shows" "without TLS a body like this that was cut short is an answer like any other; over TLS the cut is reported")
