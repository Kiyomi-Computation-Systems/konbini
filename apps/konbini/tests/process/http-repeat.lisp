;;;; One HTTP request again and again, each on a connection of its own, for the process tests of a
;;;; rate limit (scripts/tests/full-test.sh, deletion-test.sh): one process sends them all, so that
;;;; they come close together.
;;;;
;;;;   scripts/sbcl-sealed.sh --non-interactive --load THIS-FILE \
;;;;     --end-toplevel-options PORT FILE TIMES [CODE [SECONDS]]
;;;;
;;;; It sends the octets of FILE, a whole request, to 127.0.0.1:PORT until an answer has the status
;;;; CODE, or TIMES times at most, and with SECONDS for no longer than that many seconds (the request
;;;; under way is finished), and prints a line "count STATUS N" for each status that came
;;;; ("none" for a connection with no status line), an empty line, and the last answer as it came.
;;;; The exit status is 0 when the last answer has the status CODE, or without CODE, and else 1.
;;;; It loads nothing of Konbini.
(require :sb-bsd-sockets)

(defun file-text (path)
  (with-open-file (in path :external-format :latin-1)
    (let ((text (make-string (file-length in))))
      (subseq text 0 (read-sequence text in)))))

(defun reply-to (port text)
  "What the server answers to TEXT until it closes the connection, or for 30 seconds."
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (unwind-protect
         (progn
           (sb-bsd-sockets:socket-connect socket #(127 0 0 1) port)
           (let ((stream (sb-bsd-sockets:socket-make-stream
                          socket :input t :output t :element-type 'character
                          :external-format :latin-1 :timeout 30)))
             (with-output-to-string (out)
               (handler-case
                   (progn
                     (write-string text stream)
                     (finish-output stream)
                     (do ((character (read-char stream nil) (read-char stream nil)))
                         ((null character))
                       (write-char character out)))
                 (stream-error () nil)))))
      (sb-bsd-sockets:socket-close socket))))

(defun status-of (reply)
  (if (and (>= (length reply) 12) (string= "HTTP/1.1 " reply :end2 9))
      (subseq reply 9 12)
      "none"))

(destructuring-bind (port file times &optional code seconds) (uiop:command-line-arguments)
  (let ((text (file-text file))
        (end (and seconds (+ (get-internal-real-time)
                             (* internal-time-units-per-second (parse-integer seconds)))))
        (counts (make-hash-table :test 'equal))
        (last-reply ""))
    (dotimes (index (parse-integer times))
      (setf last-reply (reply-to (parse-integer port) text))
      (incf (gethash (status-of last-reply) counts 0))
      (when (or (equal code (status-of last-reply))
                (and end (> (get-internal-real-time) end)))
        (return)))
    (maphash (lambda (status count) (format t "count ~A ~D~%" status count)) counts)
    (format t "~%~A" last-reply)
    (finish-output)
    (sb-ext:exit :code (if (or (null code) (equal code (status-of last-reply))) 0 1)
                 :abort t)))
