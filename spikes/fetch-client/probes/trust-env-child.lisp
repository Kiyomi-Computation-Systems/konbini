;;;; One TLS hop for trust-env.lisp, in a process of its own, because curl and GnuTLS
;;;; read their environment when they are loaded or initialized. Not a probe (the
;;;; runner skips -child files).
;;;;
;;;; The arguments: MODE, ADDRESS, PORT, and the trust anchors' file or - for none.
;;;; MODE is `hop' for the hop as it is; `raw' for the hop without the removal of any
;;;; variable, which shows what the library does with them; or `names', the hop with
;;;; every getenv of the libraries recorded.
;;;;
;;;; It prints one line, RESULT and a property list.

(in-package #:fetch-client)

(destructuring-bind (mode address port ca-file) (last sb-ext:*posix-argv* 4)
  (defparameter *mode* mode)
  (defparameter *address* address)
  (defparameter *port* (parse-integer port))
  (defparameter *ca-file* (if (string= "-" ca-file) nil ca-file)))

(when (string= "raw" *mode*)
  (setf *unwanted-variables* '()))

;;; Recording. What a library reads as it is loaded, before this file runs, is not
;;; seen.

(defvar *names* '() "What getenv was asked for.")
(defvar *getenv* (cffi:foreign-symbol-pointer "getenv"))

(cffi:defcallback recording-getenv :pointer ((name :pointer))
  (pushnew (cffi:foreign-string-to-lisp name) *names* :test #'string=)
  (cffi:foreign-funcall-pointer *getenv* () :pointer name :pointer))

(when (string= "names" *mode*)
  (load (merge-pathnames "probes/slots-common-child.lisp" *spike-directory*))
  (dolist (library '("libcurl" "libssl" "libcrypto" "libgnutls" "libp11-kit" "libnettle" "libidn2" "libpsl"
                     "libunistring" "libgssapi_krb5" "libkrb5" "libnghttp2" "libzstd"))
    (dolist (symbol '("getenv" "secure_getenv"))
      (hook-symbol! library symbol (cffi:callback recording-getenv)))))

(let* ((outcome (fetch-one-hop "https://site.test/" *address* *port* :ca-file *ca-file*
                               :deadline 5 :trace? t))
       (lines (if (answer-p outcome) (answer-trace outcome) (failure-trace outcome))))
  (format t "~&RESULT ~S~%"
          (list :ending (if (answer-p outcome)
                            (list :answer (answer-status outcome))
                            (list (failure-kind outcome) (failure-message outcome)))
                :trust (let ((at (position-if (lambda (line) (search "Trust Anchors" line))
                                              lines)))
                         (and at (ldiff (nthcdr (1+ at) lines)
                                        (member-if-not (lambda (line)
                                                         (uiop:string-prefix-p "*   " line))
                                                       (nthcdr (1+ at) lines)))))
                :still-set (remove-if-not #'uiop:getenv
                                          '("SSL_CERT_FILE" "SSL_CERT_DIR" "SSLKEYLOGFILE"))
                :names (sort (copy-list *names*) #'string<))))
