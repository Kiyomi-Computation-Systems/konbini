;;;; The trailers of a chunked body are bounded. They come after the body, so
;;;; neither the limit on the body nor curl's limit on a head counts them, and
;;;; nobody reads them. Passes when 16 MB of them are stopped at the hop's cap
;;;; with little memory used, a response with no more than the cap comes back
;;;; whole, and one octet more than the cap is refused. The cap counts from the end
;;;; of the head, so a head may not be able to hide its end: a field named HTTP/x,
;;;; which looks like a status line, must change neither the cap nor the fields
;;;; before it.
;;;;
;;;; It gives a verdict on case 7, whose limit would otherwise not hold.
;;;;
;;;; To watch it fail, and to see whose the memory was, set SPIKE_BREAK:
;;;;   no-cap            no cap, and each trailer line is made into strings, as the
;;;;                     hop did before it had one
;;;;   no-cap-no-strings no cap, no strings: what is left is curl's own
;;;;   status-anywhere   any line that begins with HTTP/ is taken for a status line,
;;;;                     as the hop did once
;;;;   odd-names         Dexador is shown a field whose name is no token, and refuses
;;;;                     the whole response

(in-package #:fetch-client)

(defparameter *break* (uiop:getenv "SPIKE_BREAK"))
(when (equal *break* "odd-names")
  (setf *spoiled* '(:odd-names)))
(defparameter *cap* *trailer-limit* "The hop's cap, whatever the break does.")
(defparameter *growth-bound* (* 8 1024) "KiB the peak may grow by.")

(defvar *trailer-calls* 0)
(defvar *most-malloc* 0 "The most malloc had handed out at a trailer.")

(when (member *break* '("no-cap" "no-cap-no-strings") :test #'equal)
  (setf *trailer-limit* most-positive-fixnum))

(defun string-of-line (count)
  "What the hop made of a header line of COUNT octets, CRLF included: an octet
vector, a string of it, and a copy of that without the CRLF."
  (let ((octets (make-array count :element-type '(unsigned-byte 8) :initial-element 97)))
    (replace octets #(13 10) :start1 (- count 2))
    (string-right-trim '(#\Return #\Newline) (octets-to-text octets))))

(sb-int:encapsulate 'receive-trailer! 'watch
                    (lambda (function hop count)
                      (when (zerop (mod *trailer-calls* 200))
                        (setf *most-malloc* (max *most-malloc* (malloc-in-use))))
                      (incf *trailer-calls*)
                      (when (equal *break* "no-cap")
                        (string-of-line count))
                      (funcall function hop count)))

(sb-int:encapsulate 'receive-header-line! 'forget
                    (lambda (function hop line)
                      (when (and (equal *break* "status-anywhere")
                                 (uiop:string-prefix-p "HTTP/" line))
                        (setf (hop-head-status hop) nil))
                      (funcall function hop line)))

(defun trailers-file! (name lines fields)
  "A chunked response with FIELDS in its head, the body \"hello\" and LINES as
trailers, as a file."
  (let ((file (scratch-file name)))
    (with-open-file (stream file :direction :output :if-exists :supersede
                                 :element-type '(unsigned-byte 8))
      (flet ((put! (control &rest arguments)
               (write-sequence (text-to-octets (apply #'format nil control arguments)) stream)))
        (put! "~A" (apply #'http-head "HTTP/1.1 200 OK" "Transfer-Encoding: chunked" fields))
        (put! "5~C~Chello~2:*~C~C0~2:*~C~C" #\Return #\Newline)
        (dolist (line lines)
          (put! "~A~C~C" line #\Return #\Newline))
        (put! "~C~C" #\Return #\Newline)))
    (namestring file)))

(defun line-of (octets)
  "A trailer line of OCTETS octets, its CRLF included."
  (format nil "X-Pad: ~A" (make-string (- octets 9) :initial-element #\a)))

(defun fetch-measured (title lines &rest fields)
  "A property list: the outcome, and what was used to get it."
  (section title)
  (setf *trailer-calls* 0 *most-malloc* 0)
  (with-server (server (start-scripted-server!
                        `((:await-request)
                          (:send-file ,(trailers-file! "trailers" lines fields)))))
    (sb-ext:gc :full t)
    (let* ((malloc (malloc-in-use))
           (consed (sb-ext:get-bytes-consed))
           (peak (reset-peak-memory!))
           (outcome (fetch-one-hop "http://site.test/" (server-address server)
                                   (server-port server) :deadline 30))
           (growth (- (peak-memory) peak))
           (garbage (- (sb-ext:get-bytes-consed) consed)))
      (observe-outcome outcome)
      (observe "octets of trailers sent, final line excluded"
               (reduce #'+ lines :key (lambda (line) (+ 2 (length line)))))
      (observe "trailer lines the hop was given" *trailer-calls*)
      (observe "VmHWM growth, KiB" growth)
      (observe "malloc's growth at a trailer line, most, KiB (curl's own)"
               (round (- (max malloc *most-malloc*) malloc) 1024))
      (observe "octets Lisp allocated, KiB" (round garbage 1024))
      (list :outcome outcome :growth growth))))

(defun location-kept? (status-line &rest lines)
  "Send a 302 whose Location is followed by LINES. True when the answer is the 302
with its Location."
  (section (format nil "a Location, then ~{~A~^, ~}" lines))
  (with-server (server (start-scripted-server!
                        `((:await-request)
                          (:send ,(apply #'http-head status-line "Location: /next"
                                         (append lines '("Content-Length: 0")))))))
    (let ((outcome (observe-outcome
                    (fetch-one-hop "http://site.test/" (server-address server)
                                   (server-port server) :deadline 5))))
      (and (answer-p outcome)
           (= 302 (answer-status outcome))
           (equal "/next" (answer-header outcome "location"))))))

(defun whole? (result)
  (let ((outcome (getf result :outcome)))
    (and (answer-p outcome) (string= "hello" (octets-to-text (answer-body outcome))))))

(defun stopped? (result)
  (let ((outcome (getf result :outcome)))
    (and (failure-p outcome) (eq :too-large (failure-kind outcome)))))

(observe "SPIKE_BREAK" *break*)
(observe "the cap, octets" *cap*)

;;; Whatever a first transfer allocates is allocated before the measured one.
(fetch-measured "no trailers" '())

(let* ((flood (fetch-measured "16 MB of trailers: 4,000 lines of 4,000 octets"
                              (make-list 4000 :initial-element (line-of 4000))))
       ;; The empty line that ends the trailers does not reach the callback, or
       ;; counts for two octets; the next two results tell.
       (under (fetch-measured "trailers of exactly the cap"
                              (make-list 16 :initial-element (line-of (/ *cap* 16)))))
       (over (fetch-measured "one octet more than the cap"
                             (cons (line-of (1+ (/ *cap* 16)))
                                   (make-list 15 :initial-element (line-of (/ *cap* 16))))))
       (hidden (fetch-measured "the same 16 MB, and a field HTTP/x: 100 in the head"
                               (make-list 4000 :initial-element (line-of 4000))
                               "HTTP/x: 100"))
       (kept? (and (location-kept? "HTTP/1.1 302 Found" "HTTP/x: y")
                   (location-kept? "HTTP/1.1 302 Found" "HTTP/1.1: 100" "HTTP/1.1 : 100")))
       (after-interim? (location-kept? (format nil "HTTP/1.1 103 Early Hints~C~CLink: </a>~2:*~C~C~2:*~C~CHTTP/1.1 302 Found" #\Return #\Newline)
                                       "HTTP/x: y"))
       (problems
         (remove nil (list (unless (and (stopped? hidden)
                                        (<= (getf hidden :growth) *growth-bound*))
                             (format nil "with HTTP/x: 100 in the head 16 MB of trailers were not stopped, or the peak grew too much: ~D KiB"
                                     (getf hidden :growth)))
                           (unless (and kept? after-interim?)
                             "a field named HTTP/... dropped the Location before it") (unless (stopped? flood) "16 MB of trailers were not stopped")
                           (when (> (getf flood :growth) *growth-bound*)
                             (format nil "the peak grew by ~D KiB" (getf flood :growth)))
                           (unless (whole? under) "trailers of the cap were refused")
                           (unless (stopped? over) "an octet more than the cap was accepted")))))
  (section "conclusion")
  (verdict 7
           (if problems :fail :pass)
           (if problems
               (format nil "~{~A~^; ~}" problems)
               (format nil "16 MB of trailers stopped at ~D octets, the peak grew by ~D KiB, by ~D with a field HTTP/x: 100 in the head; exactly the cap passes, one octet more does not; such a field drops no Location"
                       *cap* (getf flood :growth) (getf hidden :growth)))))
