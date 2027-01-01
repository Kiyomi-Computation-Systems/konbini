;;;; Case 6: a small compressed body that inflates far past the limit. Passes
;;;; when the transfer stops as the DECOMPRESSED size passes the limit and
;;;; memory stays bounded, both with curl's early size check
;;;; (CURLOPT_MAXFILESIZE) and with the write callback alone.
;;;;
;;;; Only the gzip bomb decides the verdict. Double gzip, deflate, and br, zstd
;;;; and an unknown encoding sent unasked, all three refused before any body is
;;;; delivered, are observations.
;;;;
;;;; To watch the verdict fail: SPIKE_BREAK=no-limit gives the hop a limit of
;;;; 256 MiB while the verdict still holds it to 1 MiB.

(in-package #:fetch-client)

(defparameter *limit* 1048576)
(defparameter *inflated* (* 1024 1024 1024))
(defparameter *growth-bound* (* 64 1024) "KiB the peak may grow by.")
(defparameter *piece* 4096)

(defparameter *hop-limit*
  (if (equal "no-limit" (uiop:getenv "SPIKE_BREAK"))
      (* 256 1048576)
      *limit*))

;;; Bodies

(defun file-octets (path)
  (with-open-file (stream path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length stream) :element-type '(unsigned-byte 8))))
      (read-sequence octets stream)
      octets)))

(defun gzip-twice-file! (name count)
  (let ((file (scratch-file name)))
    (uiop:run-program (format nil "head -c ~D /dev/zero | gzip -9 -n | gzip -9 -n > ~A"
                              count (uiop:escape-sh-token (namestring file))))
    file))

(defun big-endian (value width)
  (let ((octets (make-array width :element-type '(unsigned-byte 8))))
    (dotimes (index width octets)
      (setf (aref octets index) (ldb (byte 8 (* 8 (- width 1 index))) value)))))

(defun deflate-files! (gzip-file count)
  "From GZIP-FILE of COUNT zeros (made with -n: a 10 octet head, an 8 octet
tail) a zlib-wrapped body and a raw one. The Adler-32 of COUNT zeros is
(COUNT mod 65521) * 65536 + 1. Returns both paths."
  (let* ((gzip (file-octets gzip-file))
         (raw (subseq gzip 10 (- (length gzip) 8))))
    (values (write-octets-file! "zlib" (big-endian #x78da 2) raw
                                (big-endian (+ (* 65536 (mod count 65521)) 1) 4))
            (write-octets-file! "raw-deflate" raw))))

(defun zstd-zeros-file! (name count)
  "A zstd frame of COUNT zeros (a multiple of 128 KiB) in RLE blocks of four
octets each: magic, descriptor 0, a 128 KiB window, then the blocks."
  (let* ((size (* 128 1024))
         (blocks (floor count size))
         (frame (make-array (+ 6 (* 4 blocks)) :element-type '(unsigned-byte 8)
                                               :initial-element 0)))
    (replace frame #(#x28 #xb5 #x2f #xfd #x00 #x38))
    (dotimes (index blocks)
      ;; Block header, little-endian: last flag, type 1 (RLE), size.
      (let ((header (logior (if (= index (1- blocks)) 1 0) (ash 1 1) (ash size 3))))
        (dotimes (octet 3)
          (setf (aref frame (+ 6 (* 4 index) octet))
                (ldb (byte 8 (* 8 octet)) header)))))
    (write-octets-file! name frame)))

(defun brotli-hello-file! ()
  "A brotli stream by hand: one uncompressed meta-block holding \"hello\", then
an empty last one."
  (write-octets-file! "hello.br"
                      (coerce #(#x40 #x00 #x10) '(vector (unsigned-byte 8)))
                      "hello"
                      (coerce #(#x03) '(vector (unsigned-byte 8)))))

;;; Servers

(defun head-for (encoding)
  (http-head "HTTP/1.1 200 OK" "Content-Type: text/plain"
             (format nil "Content-Encoding: ~A" encoding)))

(defun piece-files! (path)
  "PATH cut into files of *PIECE* octets; their names in order."
  (let ((octets (file-octets path)))
    (serapeum:nlet next ((start 0) (names '()))
      (if (>= start (length octets))
          (nreverse names)
          (let ((end (min (length octets) (+ start *piece*))))
            (next end
                  (cons (namestring
                         (write-octets-file! (format nil "piece-~D" start)
                                             (subseq octets start end)))
                        names)))))))

(defun server-sent (server)
  "The octets the server says it had written, once it has given up or ended."
  (wait-until (lambda () (server-lines server "DONE")) :timeout 20)
  (let ((line (first (server-lines server "DONE"))))
    (and line (parse-integer line :start (+ 5 (search "sent " line)) :junk-allowed t))))

;;; One transfer

(defun fetch-measured (steps &key (early? t) (accept-encoding "gzip, deflate"))
  "Fetch from a server that runs STEPS. Prints what happened and returns a
property list."
  (with-server (server (start-scripted-server! steps))
    (let ((handed 0))
      (sb-ext:gc :full t)
      (let* ((before (reset-peak-memory!))
             (outcome (fetch-one-hop
                       "http://site.test/bomb" (server-address server) (server-port server)
                       :limit *hop-limit* :deadline 60 :early-size-check? early?
                       :accept-encoding accept-encoding
                       :on-chunk (lambda (octets) (incf handed (length octets)))))
             (after (peak-memory))
             (sent (server-sent server)))
        (observe-outcome outcome)
        (observe "octets handed to the caller" handed)
        (observe "octets the server had written (head included)" sent)
        (observe "VmHWM before and after, KiB" (list before after))
        (observe "VmHWM growth, KiB" (- after before))
        (observe "Accept-Encoding as received"
                 (remove-if-not (lambda (line) (search "Accept-Encoding" line))
                                (server-lines server "HEADER")))
        (list :outcome outcome :handed handed :sent sent :growth (- after before))))))

(defun problems (result)
  "Why RESULT is not a transfer stopped at *LIMIT* with bounded memory."
  (let ((outcome (getf result :outcome)))
    (remove nil
            (list (unless (and (failure-p outcome) (eq :too-large (failure-kind outcome)))
                    "not stopped as too large")
                  (when (> (getf result :handed) *limit*)
                    (format nil "the caller got ~D octets" (getf result :handed)))
                  (when (> (getf result :growth) *growth-bound*)
                    (format nil "the peak grew ~D KiB" (getf result :growth)))))))

(section "versions")
(observe "curl" (curl-version))

(section "the bodies")
(defparameter *bomb* (gzip-zeros-file! "bomb.gz" *inflated*))
(defparameter *bomb-size* (length (file-octets *bomb*)))
(observe "octets it inflates to" *inflated*)
(observe "gzip body octets" *bomb-size*)
(observe "the limit" *limit*)
(observe "the limit given to the hop" *hop-limit*)

(defparameter *paced*
  (cons '(:await-request)
        (cons `(:send ,(head-for "gzip"))
              (alexandria:mappend (lambda (name) (list `(:send-file ,name) '(:pause 0.005)))
                                  (piece-files! *bomb*)))))

(section "gzip bomb, early size check on, no Content-Length")
(defparameter *early* (fetch-measured *paced* :early? t))
(section "gzip bomb, write callback alone")
(defparameter *late* (fetch-measured *paced* :early? nil))

(defun whole (path encoding)
  `((:await-request)
    (:send ,(head-for encoding))
    (:send-file ,(namestring path))))

(defun both-ways (title steps)
  (dolist (early? '(t nil))
    (section (format nil "~A, early size check ~:[off~;on~]" title early?))
    (fetch-measured steps :early? early?)))

(both-ways "observation: Content-Encoding: gzip, gzip"
           (whole (gzip-twice-file! "double.gz" *inflated*) "gzip, gzip"))
(multiple-value-bind (zlib raw) (deflate-files! *bomb* *inflated*)
  (both-ways "observation: deflate (zlib wrapper)" (whole zlib "deflate"))
  (both-ways "observation: deflate (raw)" (whole raw "deflate")))
(both-ways "observation: zstd, not asked for"
           (whole (zstd-zeros-file! "bomb.zst" *inflated*) "zstd"))
(section "observation: br, not asked for, a body of \"hello\"")
(let ((outcome (getf (fetch-measured (whole (brotli-hello-file!) "br")) :outcome)))
  (when (answer-p outcome)
    (observe "the body" (octets-to-text (answer-body outcome)))))
(section "observation: an encoding curl does not know")
(fetch-measured (whole (write-octets-file! "odd" "hello") "x-odd"))
(defun observe-codings (label &rest lines)
  "What becomes of the small zstd body under a head of LINES."
  (section (format nil "observation: ~A" label))
  (fetch-measured `((:await-request)
                    (:send ,(apply #'http-head lines))
                    (:send-file ,(namestring (scratch-file "small.zst"))))))

(zstd-zeros-file! "small.zst" (* 128 1024))
(observe-codings "zstd under a second Content-Encoding line"
                 "HTTP/1.1 200 OK" "Content-Encoding: gzip" "content-encoding:ZSTD")
(observe-codings "zstd named in an interim head only"
                 "HTTP/1.1 103 Early Hints" "Content-Encoding: zstd" ""
                 "HTTP/1.1 200 OK" "Content-Type: text/plain")
(observe-codings "zstd on a folded line"
                 "HTTP/1.1 200 OK" "Content-Encoding:" " zstd")
(observe-codings "zstd as a transfer coding"
                 "HTTP/1.1 200 OK" "Transfer-Encoding: zstd")
(observe-codings "Content-Encoding: identity" "HTTP/1.1 200 OK" "Content-Encoding: identity")
(section "observation: x-gzip, another name of gzip")
(fetch-measured (whole (gzip-zeros-file! "small.gz" 1000) "x-gzip"))
(section "observation: zstd when nothing is asked for (:accept-encoding nil)")
(fetch-measured (whole (scratch-file "small.zst") "zstd") :accept-encoding nil)
(section "observation: what curl sends when asked for all it has (:accept-encoding \"\")")
(fetch-measured (whole (write-octets-file! "plain" "") "identity") :accept-encoding "")

(let ((problems (append (mapcar (lambda (text) (format nil "early check on: ~A" text))
                                (problems *early*))
                        (mapcar (lambda (text) (format nil "callback alone: ~A" text))
                                (problems *late*))
                        (when (>= *bomb-size* (* 2 *limit*))
                          (list "the compressed body is not small")))))
  (verdict 6
           (if problems :fail :pass)
           (if problems
               (format nil "~{~A~^; ~}" problems)
               (format nil "~D octets inflating to ~D stopped both ways; caller got ~D and ~D; peak grew ~D and ~D KiB"
                       *bomb-size* *inflated*
                       (getf *early* :handed) (getf *late* :handed)
                       (getf *early* :growth) (getf *late* :growth)))))
