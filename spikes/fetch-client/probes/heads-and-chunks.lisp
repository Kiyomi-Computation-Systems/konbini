;;;; What a head or a chunk may announce. A head without end, a chunk-size line without
;;;; end and a chunk that says it is huge come before any octet of a body, so the limit
;;;; on the body does not see them, and a client that reads a head whole, or makes room
;;;; for a chunk as it is announced (Chunga does: FL-APP-11), can be made to take all
;;;; the memory there is. Passes when each ends the hop with little memory used, and
;;;; when a small honest response with an extension on every chunk comes back whole and
;;;; soon, with as little memory: Chunga, given the extensions, keeps them all, and copies
;;;; the list of them at every chunk.
;;;;
;;;; It gives a verdict on case 7, whose limit would otherwise not hold. It was written
;;;; for the comparison and runs for all three clients.
;;;;
;;;; What becomes of interim heads, of framings that two readers may read in two ways
;;;; and of fields with odd names is shown, and not judged.
;;;;
;;;; SPIKE_BREAK, for a client in Lisp:
;;;;   any-chunk  a chunk of any size is passed on
;;;;   any-head   a head of any size is
;;;;   extensions  the extensions of chunks are passed on

(in-package #:fetch-client)

(defparameter *break* (uiop:getenv "SPIKE_BREAK"))
(when (member *break* '("any-chunk" "any-head" "extensions") :test #'equal)
  (setf *spoiled* (list (intern (string-upcase *break*) :keyword))))

(defparameter *growth-bound* (* 8 1024) "KiB the peak may grow by, as in trailers.lisp.")
(defparameter *consed-bound* (* 64 1048576)
  "Octets a hop may take from the Lisp heap. Room that was made and not yet written to is
in this and not in the peak, and it is what exhausts the heap.")

(defun crlf (control &rest arguments)
  (format nil "~?~C~C" control arguments #\Return #\Newline))

(defun fetch-measured (title steps &key (deadline 10))
  "Four values: the outcome, what the peak grew by, in KiB, the seconds, and the octets
taken from the Lisp heap."
  (section title)
  (with-server (server (start-scripted-server! (cons '(:await-request) steps)))
    (sb-ext:gc :full t)
    (let ((before (reset-peak-memory!))
          (consed-before (sb-ext:get-bytes-consed)))
      (multiple-value-bind (outcome seconds)
          (timed (handler-bind ((warning #'muffle-warning)) ; Chunga's, one a chunk
                   (fetch-one-hop "http://site.test/" (server-address server)
                                  (server-port server) :deadline deadline)))
        (let ((growth (- (peak-memory) before))
              (consed (- (sb-ext:get-bytes-consed) consed-before)))
          (observe "ending"
                   (if (answer-p outcome)
                       (list :answer (answer-status outcome) :octets (answer-octets outcome))
                       (list (failure-kind outcome) (failure-message outcome))))
          (observe "seconds" seconds)
          (observe "VmHWM growth, KiB" growth)
          (observe "taken from the Lisp heap, KiB" (round consed 1024))
          (values outcome growth seconds consed))))))

(defun stopped? (title steps)
  (multiple-value-bind (outcome growth seconds consed) (fetch-measured title steps)
    (declare (ignore seconds))
    (and (failure-p outcome) (not (eq :deadline (failure-kind outcome)))
         (<= growth *growth-bound*)
         (<= consed *consed-bound*))))

(defparameter *chunked* (http-head "HTTP/1.1 200 OK" "Transfer-Encoding: chunked"))

(defun whole? ()
  "20,000 chunks of one octet, each with an extension."
  (multiple-value-bind (outcome growth seconds consed)
      (fetch-measured "honest: an extension on each of 20,000 chunks"
                      `((:send-file ,(namestring
                                      (write-octets-file!
                                       "extensions" *chunked*
                                       (with-output-to-string (stream)
                                         (dotimes (number 20000)
                                           (write-string (crlf "1;name=value") stream)
                                           (write-string (crlf "x") stream))
                                         (write-string (crlf "0") stream)
                                         (write-string (crlf "") stream)))))))
    (and (answer-p outcome) (= 20000 (answer-octets outcome)) (< seconds 2)
         (<= growth *growth-bound*) (<= consed *consed-bound*))))

(observe "SPIKE_BREAK" *break*)

(fetch-measured "whatever a first transfer allocates"
                `((:send ,(http-head "HTTP/1.1 200 OK" "Content-Length: 2") "ok")))

(let* ((results
         (list
          (cons "a header line without end"
                (stopped? "a header line without end"
                          `((:send ,(crlf "HTTP/1.1 200 OK") "X: ") (:fill 64000000 97))))
          (cons "a head without end"
                (stopped? "a head without end: 64 MB of lines"
                          `((:send ,(crlf "HTTP/1.1 200 OK"))
                            (:repeat 1000 (:send ,(apply #'concatenate 'string
                                                         (make-list 64 :initial-element
                                                                    (crlf "X: ~A" (make-string 995 :initial-element #\a)))))))))
          (cons "interim heads without end"
                (stopped? "interim heads without end"
                          `((:repeat 20000 (:send ,(apply #'concatenate 'string
                                                          (make-list 100 :initial-element
                                                                     (http-head "HTTP/1.1 102 Processing"))))))))
          (cons "a chunk that says 400 MB"
                (stopped? "a chunk that says 400 MB, and nothing after it"
                          `((:send ,*chunked* ,(crlf "17D78400")))))
          (cons "a chunk that says 2^60 octets"
                (stopped? "a chunk that says 2^60 octets"
                          `((:send ,*chunked* ,(crlf "1000000000000000")))))
          (cons "extensions on every chunk" (whole?))))
       (failed (mapcar #'car (remove-if #'cdr results))))

  (defun observe-head (label &rest steps)
    "How a response of STEPS ends: what two readers could disagree on."
    (with-server (server (start-scripted-server! (cons '(:await-request) steps)))
      (let ((outcome (fetch-one-hop "http://site.test/" (server-address server)
                                    (server-port server) :deadline 2)))
        (observe label
                 (if (answer-p outcome)
                     (list :answer (answer-status outcome) (octets-to-text (answer-body outcome))
                           (answer-headers outcome))
                     (list (failure-kind outcome) (failure-message outcome)))))))

  (section "not judged")
  (flet ((head (&rest lines) (list :send (apply #'http-head lines))))
    (observe-head "103, then 200" (head "HTTP/1.1 103 Early Hints" "Link: </a>")
                  (head "HTTP/1.1 200 OK" "Content-Length: 2") '(:send "ok"))
    (observe-head "two equal Content-Lengths"
                  (head "HTTP/1.1 200 OK" "Content-Length: 2" "Content-Length: 2") '(:send "ok"))
    (observe-head "two different Content-Lengths"
                  (head "HTTP/1.1 200 OK" "Content-Length: 2" "Content-Length: 4") '(:send "okok"))
    (observe-head "Content-Length: -1" (head "HTTP/1.1 200 OK" "Content-Length: -1") '(:send "ok"))
    (observe-head "Content-Length and chunks"
                  (head "HTTP/1.1 200 OK" "Content-Length: 9" "Transfer-Encoding: chunked")
                  (list :send (crlf "2") (crlf "ok") (crlf "0") (crlf "")))
    (observe-head "chunks that stop" (list :send *chunked* (crlf "5") "ok"))
    (observe-head "204 that keeps the connection" (head "HTTP/1.1 204 No Content") '(:hold))
    (observe-head "304 with a Content-Length" (head "HTTP/1.1 304 Not Modified" "Content-Length: 9")
                  '(:hold))
    (observe-head "a field on two lines"
                  (head "HTTP/1.1 200 OK" "X-Long: one" " two" "Content-Length: 2") '(:send "ok"))
    (observe-head "a field nobody knows, twice"
                  (head "HTTP/1.1 200 OK" "X-Nobody-Knows: 1" "X-Nobody-Knows: 2"
                        "Content-Length: 2")
                  '(:send "ok"))
    (observe-head "status 404 with a page" (head "HTTP/1.1 404 Not Found" "Content-Length: 2")
                  '(:send "no"))
    (observe-head "HTTP/0.9" '(:send "hello"))
    (observe-head "a head that is no head" '(:send "HTTP/1.1 abc") (head "" ":::")))

  (section "conclusion")
  (verdict 7 (if failed :fail :pass)
           (if failed
               (format nil "not stopped, or with more than ~D KiB or ~D from the Lisp heap, or not whole: ~{~A~^, ~}"
                       *growth-bound* (round *consed-bound* 1024) failed)
               "a header line, a head and interim heads without end and chunks that say 400 MB and 2^60 end the hop with little memory used; an extension on each of 20,000 chunks costs no more, and the body comes whole")))
