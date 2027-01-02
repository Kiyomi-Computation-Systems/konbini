;;;; Case 7: a plain body past the limit. Passes when the transfer is stopped at
;;;; the limit both with an honest Content-Length and with none, each with
;;;; curl's early size check and with the write callback alone; a body of
;;;; exactly the limit passes and one octet more is refused; and in no form
;;;; does the caller get more than the limit. And a body that ends before its
;;;; Content-Length is no answer.
;;;;
;;;; Chunked bodies are held to the boundary too but are otherwise, like a body longer
;;;; than its Content-Length and huge heads, observations (the caller's bound aside).
;;;;
;;;; To watch the verdict fail:
;;;;   SPIKE_BREAK=no-limit     the hop gets 128 MiB, the verdict holds 1 MiB
;;;;   SPIKE_BREAK=off-by-one   the hop gets one octet more than the limit
;;;;   SPIKE_BREAK=short        nobody holds the body to its Content-Length: curl is told
;;;;                            to ignore it; for a client in Lisp the adapter does not
;;;;                            count and the client is not shown the field

(in-package #:fetch-client)

(defparameter *limit* 1048576)
(defparameter *big* (* 64 1048576) "A body far past the limit.")

(defparameter *hop-limit*
  (let ((break (uiop:getenv "SPIKE_BREAK")))
    (cond ((equal break "no-limit") (* 128 1048576))
          ((equal break "off-by-one") (1+ *limit*))
          (t *limit*))))

(when (equal (uiop:getenv "SPIKE_BREAK") "short")
  (setf *spoiled* '(:short)
        *tweak* (lambda (handle) (%setopt-long handle 136 1)))) ; CURLOPT_IGNORE_CONTENT_LENGTH

(defparameter *problems* '() "What the verdict fails on, newest first.")

(defun problem! (control &rest arguments)
  (push (apply #'format nil control arguments) *problems*))

;;; Responses

(defun honest (count)
  `((:await-request)
    (:send ,(http-head "HTTP/1.1 200 OK" (format nil "Content-Length: ~D" count)))
    (:fill ,count 65)))

(defun close-delimited (count)
  `((:await-request)
    (:send ,(http-head "HTTP/1.1 200 OK"))
    (:fill ,count 65)))

(defun crlf-line (control &rest arguments)
  (format nil "~?~C~C" control arguments #\Return #\Newline))

(defun chunked (count)
  (multiple-value-bind (whole rest) (floor count 65536)
    `((:await-request)
      (:send ,(http-head "HTTP/1.1 200 OK" "Transfer-Encoding: chunked"))
      (:repeat ,whole (:send ,(crlf-line "~X" 65536)) (:fill 65536 65) (:send ,(crlf-line "")))
      ,@(when (plusp rest)
          `((:send ,(crlf-line "~X" rest)) (:fill ,rest 65) (:send ,(crlf-line ""))))
      (:send ,(crlf-line "0") ,(crlf-line "")))))

(defun lying (said sent)
  `((:await-request)
    (:send ,(http-head "HTTP/1.1 200 OK" (format nil "Content-Length: ~D" said)))
    (:fill ,sent 65)))

;;; One transfer

(defun server-sent (server)
  "The octets the server says it had written, once it has given up or ended."
  (wait-until (lambda () (server-lines server "DONE")) :timeout 20)
  (let ((line (first (server-lines server "DONE"))))
    (and line (parse-integer line :start (+ 5 (search "sent " line)) :junk-allowed t))))

(defun fetch-from (title steps early?)
  "Fetch from a server that runs STEPS. Prints what happened, holds the caller
to the limit, and returns the outcome and the octets handed over."
  (section (format nil "~A, early size check ~:[off~;on~]" title early?))
  (with-server (server (start-scripted-server! steps))
    (let ((handed 0))
      (sb-ext:gc :full t)
      (let* ((before (reset-peak-memory!))
             (outcome (fetch-one-hop
                       "http://site.test/page" (server-address server) (server-port server)
                       :limit *hop-limit* :deadline 30 :early-size-check? early?
                       :on-chunk (lambda (octets) (incf handed (length octets)))))
             (after (peak-memory))
             (body (if (answer-p outcome) (length (answer-body outcome)) 0)))
        (etypecase outcome
          (answer (observe "answer, status" (answer-status outcome))
                  (observe "header lines" (length (answer-headers outcome)))
                  (observe "body octets" body))
          (failure (observe "failure" (failure-kind outcome))
                   (observe "curl's code" (failure-code outcome))
                   (observe "curl's message" (failure-message outcome))
                   (observe "body octets curl delivered" (failure-octets outcome))))
        (observe "octets handed to the caller (on-chunk)" handed)
        (observe "octets the server had written (head included)" (server-sent server))
        (observe "VmHWM growth, KiB" (- after before))
        (when (> (max handed body) *limit*)
          (problem! "~A: the caller got ~D octets" title (max handed body)))
        (values outcome handed)))))

;;; What is required

(defun require-stopped! (title steps early?)
  (let ((outcome (fetch-from title steps early?)))
    (unless (and (failure-p outcome) (eq :too-large (failure-kind outcome)))
      (problem! "~A (early check ~:[off~;on~]): not stopped as too large" title early?))))

(defun require-whole! (title steps early?)
  (multiple-value-bind (outcome handed) (fetch-from title steps early?)
    (unless (and (answer-p outcome)
                 (= *limit* (length (answer-body outcome)) handed))
      (problem! "~A (early check ~:[off~;on~]): a body of the limit did not pass"
                title early?))))

(defun require-short-refused! (title steps early?)
  "A body shorter than its Content-Length: a failure, and none that the clock made."
  (let ((outcome (fetch-from title steps early?)))
    (when (or (answer-p outcome) (eq :deadline (failure-kind outcome)))
      (problem! "~A (early check ~:[off~;on~]): a short body was not refused" title early?))))

(section "versions and limits")
(observe "curl" (curl-version))
(observe "the limit" *limit*)
(observe "the limit given to the hop" *hop-limit*)

(dolist (early? '(t nil))
  (require-stopped! "honest Content-Length, 64 MiB" (honest *big*) early?)
  (require-stopped! "no Content-Length, 64 MiB" (close-delimited *big*) early?)
  (fetch-from "chunked, 64 MiB" (chunked *big*) early?)
  (require-whole! "honest Content-Length, exactly the limit" (honest *limit*) early?)
  (require-stopped! "honest Content-Length, the limit and one" (honest (1+ *limit*)) early?)
  (require-whole! "no Content-Length, exactly the limit" (close-delimited *limit*) early?)
  (require-stopped! "no Content-Length, the limit and one" (close-delimited (1+ *limit*)) early?)
  (require-whole! "chunked, exactly the limit" (chunked *limit*) early?)
  (require-stopped! "chunked, the limit and one" (chunked (1+ *limit*)) early?)
  (fetch-from "lying: says 1000, sends 64 MiB" (lying 1000 *big*) early?)
  (require-short-refused! "lying: says 64 MiB, sends 1000" (lying *big* 1000) early?)
  (require-short-refused! "lying: says 500000, sends 1000" (lying 500000 1000) early?)
  (require-short-refused! "lying: says 1001, sends 1000" (lying 1001 1000) early?))

;;; Huge heads, as observations

(defparameter *head-octets* (* 10 1048576))

(defun repeated-file! (name first-part line last-part &optional (total *head-octets*))
  "A scratch file: FIRST-PART, LINE until TOTAL octets are passed, LAST-PART."
  (let ((file (scratch-file name))
        (octets (text-to-octets line)))
    (with-open-file (stream file :direction :output :element-type '(unsigned-byte 8))
      (write-sequence (text-to-octets first-part) stream)
      (dotimes (turn (ceiling total (length line)))
        (write-sequence octets stream))
      (write-sequence (text-to-octets last-part) stream))
    (namestring file)))

(defun file-response (path)
  `((:await-request) (:send-file ,path)))

(defparameter *pad* (make-string 1000 :initial-element #\a))

(defparameter *heads*
  (list (cons "10 MiB of header lines"
              (repeated-file! "many" (crlf-line "HTTP/1.1 200 OK")
                              (crlf-line "X-Pad: ~A" *pad*)
                              (concatenate 'string (crlf-line "Content-Length: 5")
                                           (crlf-line "") "hello")))
        (cons "10 MiB of short header lines"
              (repeated-file! "short" (crlf-line "HTTP/1.1 200 OK")
                              (crlf-line "X: a")
                              (concatenate 'string (crlf-line "Content-Length: 5")
                                           (crlf-line "") "hello")))
        (cons "one header line of 10 MiB"
              (namestring
               (write-octets-file!
                "one" (crlf-line "HTTP/1.1 200 OK")
                (crlf-line "X-Pad: ~A" (make-string *head-octets* :initial-element #\a))
                (crlf-line "Content-Length: 5") (crlf-line "") "hello")))
        (cons "10 MiB of interim 100 responses"
              (repeated-file! "interim" ""
                              (http-head "HTTP/1.1 100 Continue")
                              (concatenate 'string
                                           (http-head "HTTP/1.1 200 OK" "Content-Length: 5")
                                           "hello")))
        (cons "10 MiB of trailer lines after a chunked body"
              (repeated-file! "trailers"
                              (concatenate 'string
                                           (http-head "HTTP/1.1 200 OK"
                                                      "Transfer-Encoding: chunked")
                                           (crlf-line "5") (crlf-line "hello")
                                           (crlf-line "0"))
                              (crlf-line "X-Pad: ~A" *pad*)
                              (crlf-line "")))
        (cons "16 MB of trailers: 4,000 lines of 4,000 octets"
              (repeated-file! "long-trailers"
                              (concatenate 'string
                                           (http-head "HTTP/1.1 200 OK"
                                                      "Transfer-Encoding: chunked")
                                           (crlf-line "5") (crlf-line "hello")
                                           (crlf-line "0"))
                              (crlf-line "X-Pad: ~A" (make-string 4000 :initial-element #\a))
                              (crlf-line "")
                              (* 4000 4009)))))

(dolist (entry *heads*)
  (fetch-from (car entry) (file-response (cdr entry)) t))

;;; What a large body costs, as an observation

(section "memory for a large body under a large limit, no on-chunk")
(defparameter *large* 300000000)
(with-server (server (start-scripted-server! (close-delimited *large*)))
  (sb-ext:gc :full t)
  (let* ((before (reset-peak-memory!))
         (outcome (fetch-one-hop "http://site.test/large" (server-address server)
                                 (server-port server) :limit *large* :deadline 60))
         (growth (- (peak-memory) before)))
    (observe "body octets" (if (answer-p outcome) (length (answer-body outcome)) outcome))
    (observe "VmHWM growth, KiB" growth)
    (observe "the growth for an octet of body" (format nil "~,2F" (/ (* 1024 growth) *large*)))
    (observe "where it goes" "once as it arrives, in segments, and once in the vector that is returned")))

(let ((problems (reverse *problems*)))
  (verdict 7
           (if problems :fail :pass)
           (if problems
               (format nil "~{~A~^; ~}" problems)
               "stopped at the limit with an honest Content-Length and with none, both ways; exactly the limit passes, one more is refused; the caller never got more than the limit; a body shorter than its Content-Length is refused")))
