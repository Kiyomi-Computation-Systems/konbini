;;;; Case 5: a body delimited by the close of the connection, with neither a
;;;; Content-Length nor chunking. Passes when the whole body is returned.
;;;;
;;;; This is the worked probe of GUIDE.org.

(in-package #:fetch-client)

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
