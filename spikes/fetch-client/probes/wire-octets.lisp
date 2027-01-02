;;;; The octets on the wire are bounded. LIMIT counts what a body inflates to, and a
;;;; peer can send without end and never add to it: one chunk extension that does not
;;;; stop, or a gzip stream of deflate blocks that hold nothing. Passes when both are
;;;; stopped as too large soon after the cap that WIRE-LIMIT gives, with curl's early
;;;; size check and without it, and when honest bodies of exactly the limit come back
;;;; whole however small the pieces they are sent in: chunks of one octet, and, the
;;;; worst there is, octets deflated and flushed one at a time, each in a chunk of its
;;;; own. The second is judged without the early size check, which refuses it for
;;;; another reason: curl holds the compressed size to the limit as well. So a body
;;;; that is larger compressed than not is refused although it is within the limit;
;;;; that is shown, with one that gzip itself makes, and not judged.
;;;;
;;;; It gives a verdict on case 7, whose limit means little without this one.
;;;;
;;;; What is counted is what curl's debug callback is given. It is set for every hop,
;;;; and the last part measures what that costs on a large body.
;;;; For a client in Lisp what is counted is what the adapter reads, TLS taken off, and
;;;; there is no callback whose cost could be measured.
;;;;
;;;; To watch the verdict fail, set SPIKE_BREAK:
;;;;   no-cap   nothing is counted against a cap, as the hop was before it had one
;;;;   tight    five octets for an octet of body: the honest bodies are refused

(in-package #:fetch-client)

(defparameter *break* (uiop:getenv "SPIKE_BREAK"))
(defparameter *real-wire-limit* #'wire-limit)

(defvar *arrived* 0 "The octets the hop has counted.")

(sb-int:encapsulate 'wire-limit 'break
                    (lambda (function limit)
                      (cond ((equal *break* "no-cap") nil)
                            ((equal *break* "tight") (* 5 limit))
                            (t (funcall function limit)))))
(sb-int:encapsulate 'receive-wire! 'watch
                    (lambda (function hop count)
                      (incf *arrived* count)
                      (funcall function hop count)))

(defun text-of (octets) (map 'string #'code-char octets))

(defun server-sent (server)
  "The octets the server says it had written, once it has given up or ended."
  (wait-until (lambda () (server-lines server "DONE")) :timeout 20)
  (let ((line (first (server-lines server "DONE"))))
    (and line (parse-integer line :start (+ 5 (search "sent " line)) :junk-allowed t))))

(defun fetch-from (title steps limit early?)
  "Three values: the outcome, the seconds it took, and the octets the server had
written by its end."
  (section (format nil "~A, a limit of ~D, early size check ~:[off~;on~]" title limit early?))
  (setf *arrived* 0)
  (with-server (server (start-scripted-server! (cons '(:await-request) steps)))
    (multiple-value-bind (outcome seconds)
        (timed (fetch-one-hop "http://site.test/" (server-address server) (server-port server)
                              :limit limit :deadline 4 :early-size-check? early?))
      (let ((sent (server-sent server)))
        (etypecase outcome
          (answer (observe "answer, status and body octets"
                           (list (answer-status outcome) (answer-octets outcome))))
          (failure (observe "failure"
                            (list (failure-kind outcome) (failure-code outcome)
                                  (failure-message outcome)))))
        (observe "seconds" seconds)
        (observe "the cap on the wire" (wire-limit limit))
        (observe "octets the hop counted" *arrived*)
        (observe "octets the server had written" sent)
        (values outcome seconds sent)))))

;;; The attacks

(defun crlf (control &rest arguments)
  (format nil "~?~C~C" control arguments #\Return #\Newline))

(defun endless-extension ()
  `((:send ,(http-head "HTTP/1.1 200 OK" "Transfer-Encoding: chunked") "5;x=")
    (:fill 100000000000 97)))

(defparameter *gzip-head* (text-of #(31 139 8 0 0 0 0 0 0 3)))

(defun endless-empty-blocks ()
  "A gzip stream of stored blocks of no octets, 5 octets each."
  (let ((blocks (with-output-to-string (stream)
                  (dotimes (turn 13107)
                    (write-string (text-of #(0 0 0 255 255)) stream)))))
    `((:send ,(http-head "HTTP/1.1 200 OK" "Content-Encoding: gzip") ,*gzip-head*)
      (:repeat 1000000 (:send ,blocks)))))

(defparameter *slack* (* 8 1048576)
  "How far the server may be past the cap: what the kernel holds for both sockets.")

(defun stopped? (title steps limit early?)
  "True when the hop ended as too large, and the server had not got far past the cap."
  (multiple-value-bind (outcome seconds sent) (fetch-from title steps limit early?)
    (declare (ignore seconds))
    (and (failure-p outcome)
         (eq :too-large (failure-kind outcome))
         (< sent (+ (funcall *real-wire-limit* limit) *slack*)))))

;;; The honest bodies

(defparameter *body*
  (let ((state (sb-ext:seed-random-state 7)))
    (map-into (make-array 200000 :element-type '(unsigned-byte 8))
              (lambda () (random 256 state))))
  "Octets that do not compress.")

(defun chunks (pieces)
  "PIECES, strings, as a chunked body."
  (with-output-to-string (stream)
    (dolist (piece pieces)
      (write-string (crlf "~X" (length piece)) stream)
      (write-string (crlf "~A" piece) stream))
    (write-string (crlf "0") stream)
    (write-string (crlf "") stream)))

(defun reversed-bits (value count)
  "The COUNT low bits of VALUE in the opposite order: a Huffman code goes into a
deflate stream with its highest bit first."
  (reduce #'logior (alexandria:iota count)
          :key (lambda (index) (ash (ldb (byte 1 index) value) (- count 1 index)))))

(defun flushed-octet (octet)
  "What a compressor writes for OCTET and a sync flush: a block with the fixed codes
that holds the octet and its end, and an empty stored block. Seven octets."
  (multiple-value-bind (code size)
      (if (< octet 144) (values (+ #x30 octet) 8) (values (+ #x190 (- octet 144)) 9))
    ;; Block type 01, then the code, then seven zero bits for the end of the block,
    ;; and three more for the type of the stored block: 21 or 22 bits.
    (let ((bits (logior #b010 (ash (reversed-bits code size) 3))))
      (text-of (list (ldb (byte 8 0) bits) (ldb (byte 8 8) bits) (ldb (byte 8 16) bits)
                     0 0 255 255)))))

(defun crc-32 (octets)
  (logxor #xffffffff
          (reduce (lambda (crc octet)
                    (serapeum:nlet next ((mixed (logxor crc octet)) (left 8))
                      (if (zerop left)
                          mixed
                          (next (if (logbitp 0 mixed)
                                    (logxor #xedb88320 (ash mixed -1))
                                    (ash mixed -1))
                                (1- left)))))
                  octets :initial-value #xffffffff)))

(defun little-endian (value)
  (text-of (mapcar (lambda (index) (ldb (byte 8 (* 8 index)) value)) '(0 1 2 3))))

(defun served (name text)
  "Steps that send TEXT, which is long, from a file."
  `((:send-file ,(namestring (write-octets-file! name text)))))

(defun one-octet-chunks ()
  (served "tiny" (concatenate 'string
                              (http-head "HTTP/1.1 200 OK" "Transfer-Encoding: chunked")
                              (chunks (map 'list (lambda (octet) (string (code-char octet)))
                                           *body*)))))

(defun one-octet-flushes ()
  (served "flushed"
          (concatenate 'string
                       (http-head "HTTP/1.1 200 OK" "Transfer-Encoding: chunked"
                                  "Content-Encoding: gzip")
                       (chunks (append (list *gzip-head*)
                                       (map 'list #'flushed-octet *body*)
                                       ;; An empty last block, the CRC and the size.
                                       (list (text-of #(3 0))
                                             (little-endian (crc-32 *body*))
                                             (little-endian (length *body*))))))))

(defun gzip-of-body ()
  "What gzip makes of the body, which does not compress, with a Content-Length."
  (let ((path (namestring (write-octets-file! "incompressible" *body*))))
    (uiop:run-program (list "gzip" "-k" "-f" "-n" path))
    (let ((size (with-open-file (stream (concatenate 'string path ".gz")) (file-length stream))))
      `((:send ,(http-head "HTTP/1.1 200 OK" "Content-Encoding: gzip"
                           (format nil "Content-Length: ~D" size)))
        (:send-file ,(concatenate 'string path ".gz"))))))

(defun whole? (title steps early?)
  (let ((outcome (fetch-from title steps (length *body*) early?)))
    (observe "octets on the wire for an octet of body"
             (format nil "~,2F" (/ *arrived* (length *body*))))
    (and (answer-p outcome) (equalp *body* (answer-body outcome)))))

;;; The cost of the debug callback

(defparameter *large* 1000000000)

(defun seconds-of-large-body (server counted?)
  (let ((*tweak* (if counted? nil (lambda (handle) (set-option! handle :verbose 0)))))
    (multiple-value-bind (outcome seconds)
        (timed (fetch-one-hop "http://site.test/" (server-address server) (server-port server)
                              :limit *large* :deadline 60))
      (if (and (answer-p outcome) (= *large* (answer-octets outcome)))
          seconds
          (error 'kit-error :what "the large body did not come" :output "")))))

(defun observe-cost! ()
  (section "what the debug callback costs, a body of 1,000,000,000 octets")
  (with-server (server (start-scripted-server!
                        `((:await-request) (:send ,(http-head "HTTP/1.1 200 OK"))
                          (:fill ,*large* 65))))
    (seconds-of-large-body server t)    ; the memory is there from here on
    (let ((pairs (mapcar (lambda (turn)
                           (declare (ignore turn))
                           (sb-ext:gc :full t)
                           (let ((counted (seconds-of-large-body server t)))
                             (sb-ext:gc :full t)
                             (list counted (seconds-of-large-body server nil))))
                         '(1 2 3 4 5))))
      (flet ((median (times) (nth 2 (sort (copy-list times) #'<))))
        (observe "seconds with it, five times" (mapcar #'first pairs))
        (observe "seconds without it, five times" (mapcar #'second pairs))
        (observe "medians" (list (median (mapcar #'first pairs))
                                 (median (mapcar #'second pairs))))))))

;;; The run

(observe "SPIKE_BREAK" *break*)

(let* ((attacks
         (alexandria:mappend
          (lambda (early?)
            (list (cons (format nil "an endless chunk extension (early check ~:[off~;on~])" early?)
                        (stopped? "an endless chunk extension" (endless-extension) 1000 early?))
                  (cons (format nil "a gzip stream of empty blocks (early check ~:[off~;on~])" early?)
                        (stopped? "a gzip stream of empty blocks" (endless-empty-blocks)
                                  1000000 early?))))
          '(t nil)))
       (honest
         (list (cons "chunks of one octet (early check on)"
                     (whole? "an honest body in chunks of one octet" (one-octet-chunks) t))
               (cons "chunks of one octet (early check off)"
                     (whole? "an honest body in chunks of one octet" (one-octet-chunks) nil))
               (cons "octets deflated and flushed one by one (early check off)"
                     (whole? "an honest body, each octet deflated, flushed and chunked alone"
                             (one-octet-flushes) nil))))
       (not-stopped (mapcar #'car (remove-if #'cdr attacks)))
       (refused (mapcar #'car (remove-if #'cdr honest))))
  (unless *break*
    (section "observations: a body within the limit that is larger compressed")
    (dolist (early? '(t nil))
      (observe (format nil "came back whole, early size check ~:[off~;on~]" early?)
               (whole? "an honest body of octets that do not compress, as gzip sends it"
                       (gzip-of-body) early?)))
    (when (curl?)
      (observe-cost!)))
  (section "conclusion")
  (verdict 7
           (if (or not-stopped refused) :fail :pass)
           (if (or not-stopped refused)
               (format nil "~@[not stopped at the cap on the wire: ~{~A~^, ~}; ~]~@[honest and refused: ~{~A~^, ~}~]"
                       not-stopped refused)
               "an endless chunk extension and a gzip stream of empty blocks stopped at the cap on the wire, both ways; honest bodies of the limit in the smallest pieces pass")))
