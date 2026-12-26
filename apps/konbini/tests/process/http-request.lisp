;;;; One HTTP request over a raw socket, for the process tests of `serve`
;;;; (Phase 1 plan, decision 15: sb-bsd-sockets, no client library).
;;;;
;;;;   scripts/sbcl-sealed.sh --non-interactive --load THIS-FILE \
;;;;     --end-toplevel-options PORT PATH [TIMEOUT-SECONDS [HEADER-LINE ...]]
;;;;
;;;; It sends GET PATH to 127.0.0.1:PORT, with the HEADER-LINEs given, or, when PATH is
;;;; "@FILE", the octets of FILE as they are, and prints what came back, as it
;;;; came, until the server closed the connection or the timeout passed. The
;;;; exit status is 0 when a status line arrived, 3 when the connection was
;;;; refused and 4 when it was accepted and nothing that begins "HTTP/" came.
;;;; It loads nothing of Konbini.
(require :sb-bsd-sockets)

(defun request-text (path headers)
  (if (and (plusp (length path)) (char= #\@ (char path 0)))
      (with-open-file (in (subseq path 1) :external-format :latin-1)
        (let ((text (make-string (file-length in))))
          (subseq text 0 (read-sequence text in))))
      (format nil "~{~A~C~C~}~C~C"
              (mapcan (lambda (line) (list line #\Return #\Newline))
                      (list* (format nil "GET ~A HTTP/1.1" path) "Host: localhost" headers))
              #\Return #\Newline)))

(defun read-reply (stream)
  "Everything STREAM gives until end of file or a timeout."
  (with-output-to-string (out)
    (handler-case
        (do ((character (read-char stream nil) (read-char stream nil)))
            ((null character))
          (write-char character out))
      (sb-sys:io-timeout () nil)
      (stream-error () nil))))

(defun main (port path timeout headers)
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (unwind-protect
         (handler-case
             (progn
               (sb-bsd-sockets:socket-connect socket #(127 0 0 1) port)
               (let ((stream (sb-bsd-sockets:socket-make-stream
                              socket :input t :output t :element-type 'character
                              :external-format :latin-1 :timeout timeout)))
                 (write-string (request-text path headers) stream)
                 (finish-output stream)
                 (let ((reply (read-reply stream)))
                   (write-string reply)
                   (finish-output)
                   (if (and (>= (length reply) 5) (string= "HTTP/" reply :end2 5)) 0 4))))
           (sb-bsd-sockets:connection-refused-error () 3))
      (sb-bsd-sockets:socket-close socket))))

(let ((arguments (uiop:command-line-arguments)))
  (sb-ext:exit :code (main (parse-integer (first arguments))
                           (second arguments)
                           (if (third arguments) (parse-integer (third arguments)) 10)
                           (cdddr arguments))
               :abort t))
