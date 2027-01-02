;;;; What a hop trusts, and what the environment can change about it. Passes, for case
;;;; 2, when a certificate that the given anchors did not sign is refused whatever
;;;; SSL_CERT_FILE and SSL_CERT_DIR say, one that they signed is accepted, no anchors
;;;; at all trust nobody here, and SSLKEYLOGFILE makes no file of TLS keys.
;;;;
;;;; Each line is trust-env-child.lisp in a process of its own, started with the
;;;; variables named. `raw' is the same hop without the binding's removal of them, and
;;;; shows that there is something to remove; it is not judged, since a libcurl without
;;;; Guix's patch does not read SSL_CERT_FILE.
;;;;
;;;; SPIKE_BREAK=keep-variables runs every hop raw: the verdict must fail.

(in-package #:fetch-client)

(defparameter *break* (uiop:getenv "SPIKE_BREAK"))

(defparameter *cleared*
  '("SSL_CERT_FILE" "SSL_CERT_DIR" "SSLKEYLOGFILE" "CURL_CA_BUNDLE"
    "GNUTLS_SYSTEM_PRIORITY_FILE" "GNUTLS_DEBUG_LEVEL")
  "Taken out of a child's environment before its own are put in.")

(defun child-environment (variables)
  (append variables
          (remove-if (lambda (entry)
                       (member (subseq entry 0 (position #\= entry)) *cleared* :test #'string=))
                     (sb-ext:posix-environ))))

(defun result-of (output)
  "The property list in the RESULT line of OUTPUT. It may take several lines."
  (let ((at (search "RESULT (" output)))
    (if at
        (let ((*read-eval* nil)) (read-from-string output t nil :start (+ at 7)))
        (error 'kit-error :what "the child gave no result" :output output))))

(defun setting (name value)
  (format nil "~A=~A" name (if (pathnamep value) (namestring value) value)))

(defun hop-in-child (mode server ca-file &rest variables)
  "The child's result, and what it printed."
  (flet ((path (name) (namestring (merge-pathnames name *spike-directory*))))
    (let* ((output (make-string-output-stream))
           (process (sb-ext:run-program
                     (path "../../scripts/sbcl-sealed.sh")
                     (list "--non-interactive"
                           "--load" (path "probes/common.lisp")
                           "--load" (path "probes/trust-env-child.lisp")
                           "--end-toplevel-options"
                           (if (equal *break* "keep-variables") "raw" mode)
                           (server-address server) (princ-to-string (server-port server))
                           (if ca-file (namestring ca-file) "-"))
                     :environment (child-environment variables)
                     :input nil :output output :error :output)))
      (declare (ignore process))
      (let ((text (get-output-stream-string output)))
        (values (result-of text) text)))))

(defun answered? (result) (eq :answer (first (getf result :ending))))
(defun refused? (result) (eq :tls-failure (first (getf result :ending))))

(defun show (label result &rest more)
  "Print RESULT, without what is empty, and return it."
  (observe label (append (list (getf result :ending))
                         (and (getf result :still-set)
                              (list :still-set (getf result :still-set)))
                         more))
  result)

(defparameter *authority* (make-authority!))
(defparameter *stranger* (make-authority! "stranger"))
(defparameter *given* (certificate-file *authority*))
(defparameter *strange-file* (certificate-file *stranger*))

(defparameter *strange-directory* (scratch-file "strange-ca/"))
(ensure-directories-exist *strange-directory*)
(uiop:copy-file *strange-file* (merge-pathnames "stranger.pem" *strange-directory*))
;; OpenSSL looks a certificate up by this name; GnuTLS reads every file.
(uiop:copy-file *strange-file*
                (merge-pathnames (format nil "~A.0" (uiop:stripln
                                                     (run-openssl! "x509" "-noout" "-hash" "-in"
                                                                   (namestring *strange-file*))))
                                 *strange-directory*))

(defparameter *key-log* (scratch-file "keys.log"))

(defun key-log-lines ()
  "How many lines of keys the file has, or NIL when there is none. It is deleted."
  (and (probe-file *key-log*)
       (prog1 (length (uiop:read-file-lines *key-log*))
         (delete-file *key-log*))))

(observe "SPIKE_BREAK" *break*)
(observe "curl" (curl-version))

(with-server (ours (start-tls-server!
                    (make-certificate! "ours" "site.test" '("subjectAltName=DNS:site.test")
                                       *authority*)
                    :mode :www))
  (with-server (theirs (start-tls-server!
                        (make-certificate! "theirs" "site.test" '("subjectAltName=DNS:site.test")
                                           *stranger*)
                        :mode :www))
    (let ((problems '()))
      (flet ((require! (what true?)
               (unless true? (push what problems))))
        (section "no :ca-file")
        (let ((result (show ":ca-file NIL, no variable set" (hop-in-child "hop" ours nil))))
          (observe "what curl says it trusts" (getf result :trust))
          (require! "with no anchors a private authority was trusted" (refused? result)))
        (let ((entry (setting "SSL_CERT_FILE" *given*)))
          (require! "SSL_CERT_FILE gave a hop its anchors"
                    (refused? (show ":ca-file NIL, SSL_CERT_FILE names the server's authority"
                                    (hop-in-child "hop" ours nil entry))))
          (show "the same, raw" (hop-in-child "raw" ours nil entry)))

        (section "another authority in the environment; :ca-file is not the one that signed")
        (dolist (entry (list (setting "SSL_CERT_FILE" *strange-file*)
                             (setting "SSL_CERT_DIR" *strange-directory*)))
          (let ((name (subseq entry 0 (position #\= entry))))
            (require! (format nil "~A replaced :ca-file" name)
                      (refused? (show (format nil "~A names the authority that signed" name)
                                      (hop-in-child "hop" theirs *given* entry))))
            (require! (format nil "with ~A the right certificate was refused" name)
                      (answered? (show (format nil "~A, and a server :ca-file did sign" name)
                                       (hop-in-child "hop" ours *given* entry))))
            (show "raw: the certificate :ca-file did not sign"
                  (hop-in-child "raw" theirs *given* entry))))

        (section "SSLKEYLOGFILE")
        (let* ((entry (setting "SSLKEYLOGFILE" *key-log*))
               (result (hop-in-child "hop" ours *given* entry))
               (lines (key-log-lines)))
          (show "SSLKEYLOGFILE set" result :lines-of-keys-written lines)
          (require! "SSLKEYLOGFILE was honoured" (and (answered? result) (null lines)))
          (let ((raw (hop-in-child "raw" ours *given* entry)))
            (show "the same, raw" raw :lines-of-keys-written (key-log-lines))))

        (section "observations: variables the binding leaves alone")
        (show "CURL_CA_BUNDLE names the authority that signed, :ca-file does not"
              (hop-in-child "raw" theirs *given* (setting "CURL_CA_BUNDLE" *strange-file*)))
        (let ((file (write-octets-file! "gnutls.conf"
                                        (format nil "[overrides]~%disabled-version = tls1.3~%disabled-version = tls1.2~%"))))
          (show "GNUTLS_SYSTEM_PRIORITY_FILE names a file that disables TLS 1.2 and 1.3"
                (hop-in-child "hop" ours *given* (setting "GNUTLS_SYSTEM_PRIORITY_FILE" file))))
        (multiple-value-bind (result text)
            (hop-in-child "hop" ours *given* (setting "GNUTLS_DEBUG_LEVEL" "9"))
          (show "GNUTLS_DEBUG_LEVEL is 9" result
                :lines-gnutls-printed (count-if (lambda (line) (uiop:string-prefix-p "gnutls[" line))
                                                (uiop:split-string text :separator '(#\Newline)))))

        (section "every name curl and its libraries ask getenv for, from curl_global_init on")
        (observe "names" (getf (hop-in-child "names" ours *given*) :names)))

      (verdict 2
               (if problems :fail :pass)
               (if problems
                   (format nil "~{~A~^; ~}" (reverse problems))
                   "only the given anchors count, whatever SSL_CERT_FILE and SSL_CERT_DIR say; with none a private authority is refused; SSLKEYLOGFILE writes nothing")))))
