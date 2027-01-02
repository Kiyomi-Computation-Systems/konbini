;;;; Case 2 with Drakma, as a comparison with libcurl: with a chosen address, is
;;;; the URL's name sent for SNI and is the certificate held to that name? It
;;;; prints no verdict line: cases are decided by the libcurl probes.
;;;;
;;;; The comparison is of two clients on two TLS libraries: Drakma runs on OpenSSL
;;;; through cl+ssl, which checks the host name itself, and curl here on GnuTLS.
;;;;
;;;; SPIKE_BREAK=no-verify leaves :VERIFY at Drakma's default, which is NIL:
;;;; wrong certificates are then accepted and the last line must say fail.

(in-package #:fetch-client)
(load (merge-pathnames "probes/drakma-common-child.lisp" *spike-directory*))

(observe-versions)

(defparameter *chosen* "127.0.0.2")
(defparameter *authority* (make-authority!))
(defparameter *stranger* (make-authority! "stranger"))
(defparameter *right* (issue-certificate! *authority* "site.test"))
(defparameter *wrong* (issue-certificate! *authority* "other.test"))
(defparameter *address-only*
  (issue-certificate! *authority* "address.test" :san (format nil "IP:~A" *chosen*)))
(defparameter *untrusted* (issue-certificate! *stranger* "untrusted.test" :san "DNS:site.test"))

;;; Its subject's common name is site.test and its alternative name is another.
;;; RFC 6125 says the common name counts only when there is no alternative name.
(defparameter *common-name-only*
  (make-certificate! "leaf-common-name" "site.test"
                     '("basicConstraints=critical,CA:FALSE"
                       "extendedKeyUsage=serverAuth"
                       "subjectAltName=DNS:other.test")
                     *authority*))

(defun verify-arguments ()
  (append (unless (eq :no-verify (break-switch)) (list :verify :required))
          (list :ca-file (namestring (certificate-file *authority*)))))

(defun url-of (server)
  (format nil "https://site.test:~D/" (server-port server)))

(defun way-a (server &optional (arguments (verify-arguments)))
  (apply #'get-real-host (url-of server) *chosen* arguments))

(defun way-b (server)
  (get-own-stream (url-of server) *chosen* (server-port server)
                  :tls-host "site.test" :ca-file (certificate-file *authority*)))

(defun try (title certificate &key extra)
  "The outcomes of both ways against a server with CERTIFICATE, as a list."
  (section title)
  (with-server (server (start-tls-server! certificate :mode :www :address *chosen*
                                                      :extra extra))
    (let ((a (observe "way A, :real-host" (way-a server)))
          (asked (observe "  the resolver was asked" (reverse *resolver-asked*)))
          (b (observe "way B, the caller's own stream" (way-b server))))
      (declare (ignore asked))
      (list a b))))

(defun libcurl-refuses? (certificate)
  "Does the spike's own hop refuse a server with CERTIFICATE?"
  (with-server (server (start-tls-server! certificate :mode :www :address *chosen*))
    (let ((outcome (fetch-one-hop (url-of server) *chosen* (server-port server)
                                  :ca-file (certificate-file *authority*))))
      (observe "libcurl against the same certificate"
               (if (answer-p outcome)
                   (list :status (answer-status outcome))
                   (list (failure-kind outcome) (failure-message outcome))))
      (failure-p outcome))))

(defun both-ok? (outcomes) (every #'ok? outcomes))
(defun both-refused? (outcomes) (notany #'ok? outcomes))

(let ((right (try "a certificate for the name" *right*))
      (sni (try "the right certificate only for a client that sends the name site.test" *wrong*
                :extra (list "-servername" "site.test"
                             "-cert2" (namestring (certificate-file *right*))
                             "-key2" (namestring (certificate-key *right*)))))
      (wrong (try "a certificate for other.test" *wrong*))
      (address (try "a certificate for the address, not the name" *address-only*))
      (untrusted (try "a certificate for the name, from an authority not in :ca-file" *untrusted*))
      (common-name (try "common name site.test, alternative name other.test" *common-name-only*))
      (libcurl-refused? (libcurl-refuses? *common-name-only*)))
  (observe "both ways accepted the common name although there is an alternative name"
           (mapcar #'ok? common-name))

  (section "Drakma's default, :verify not given")
  (with-server (server (start-tls-server! *untrusted* :mode :www :address *chosen*))
    (observe "a certificate from a stranger" (way-a server '())))
  (with-server (server (start-tls-server! *wrong* :mode :www :address *chosen*))
    (observe "a certificate for other.test" (way-a server '())))

  (section "conclusion")
  (conclude 2
            (list (cons "the right certificate was refused" (both-ok? right))
                  (cons "the name was not sent for SNI" (both-ok? sni))
                  (cons "a certificate for another name was accepted" (both-refused? wrong))
                  (cons "a certificate for the address was accepted" (both-refused? address))
                  (cons "an untrusted authority was accepted" (both-refused? untrusted)))
            (format nil "; :verify :required must be given, the default checks nothing; a certificate whose alternative name is another host and whose common name is this one was ~:[refused~;ACCEPTED~] by Drakma (cl+ssl falls back to the common name) and ~:[accepted~;refused~] by libcurl; Drakma ran on OpenSSL, curl on GnuTLS"
                    (some #'ok? common-name) libcurl-refused?)))
