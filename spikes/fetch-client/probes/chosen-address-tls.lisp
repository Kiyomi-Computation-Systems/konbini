;;;; Case 2: the chosen address with TLS. A certificate for the name, served on
;;;; the chosen address. Passes when the name is sent for SNI, the certificate
;;;; is verified against the name and not the address, and a certificate that
;;;; does not answer for the name, or that no trusted authority signed, is
;;;; refused. The common name does not answer for it, neither beside an alternative name
;;;; that is another nor alone.
;;;;
;;;; SNI is read on the server: `openssl s_server' holds a certificate for
;;;; another name and gives the right one only to a client that sent the name,
;;;; and it logs the name it was sent. The server runs under `stdbuf -oL': the
;;;; kit kills it at the end, which loses what is still in its buffer.
;;;;
;;;; Breaks, each of which must turn the verdict to fail:
;;;;   SPIKE_BREAK=no-verify-host  CURLOPT_SSL_VERIFYHOST 0
;;;;   SPIKE_BREAK=no-verify-peer  CURLOPT_SSL_VERIFYPEER 0
;;;;   SPIKE_BREAK=by-address      put the chosen address in the URL, so curl
;;;;                               sends no name and checks the address
;;;;   SPIKE_BREAK=common-name     for a client in Lisp: cl+ssl's own check alone, which
;;;;                               takes the common name whatever the others say
;;;;   SPIKE_BREAK=subject         for a client in Lisp: OpenSSL's check without the flag
;;;;                               X509_CHECK_FLAG_NEVER_CHECK_SUBJECT, which takes the
;;;;                               common name of a certificate with no alternative name
;;;;
;;;; Set it inside the container:
;;;;   spikes/fetch-client/env sh -c 'SPIKE_BREAK=by-address PROBE=chosen-address-tls make spike NAME=fetch-client'

(in-package #:fetch-client)

(defparameter *a* "127.0.0.2")
(defparameter *name* "site.test")
(defparameter *break* (or (uiop:getenv "SPIKE_BREAK") ""))

(defun weakened-fetch (url address port ca-file option)
  "The hop's own options with OPTION set to 0."
  (let ((connect-to (slist-of-one (connect-to-entry address port)))
        (handle (easy-init!))
        (*hop* (make-hop :limit 65536 :trace? t)))
    (cffi:with-foreign-object (error-buffer :char 256)
      (setf (cffi:mem-aref error-buffer :char 0) 0)
      (unwind-protect
           (progn
             (set-transport-options! handle url connect-to error-buffer
                                     :limit 65536 :deadline 5 :ca-file ca-file)
             (set-option! handle option 0)
             (outcome *hop* handle (perform! handle) error-buffer))
        (easy-cleanup! handle)
        (slist-free-all! connect-to)))))

(defun tls-fetch (host server ca-file)
  "Fetch https://HOST:port/ from SERVER's address, trusting CA-FILE only."
  (let ((url (format nil "https://~A:~D/"
                     (if (string= *break* "by-address") (server-address server) host)
                     (server-port server))))
    (observe "URL" url)
    (cond ((and (not (curl?)) (member *break* '("no-verify-host" "no-verify-peer") :test #'string=))
           (let ((*spoiled* (list (intern (string-upcase *break*) :keyword))))
             (fetch-one-hop url (server-address server) (server-port server)
                            :deadline 5 :ca-file ca-file :trace? t)))
          ((string= *break* "no-verify-host")
           (weakened-fetch url (server-address server) (server-port server)
                           ca-file :ssl-verify-host))
          ((string= *break* "no-verify-peer")
           (weakened-fetch url (server-address server) (server-port server)
                           ca-file :ssl-verify-peer))
          (t (fetch-one-hop url (server-address server) (server-port server)
                            :deadline 5 :ca-file ca-file :trace? t)))))

(defun describe-outcome! (outcome)
  (etypecase outcome
    (answer (observe "answer, status" (answer-status outcome))
     (observe "connected to" (list (answer-address outcome) (answer-port outcome))))
    (failure (observe "failure" (failure-kind outcome))
     (observe "curl's code and message"
              (list (failure-code outcome) (failure-message outcome)))
     (observe "connected to" (list (failure-address outcome) (failure-port outcome)))))
  (observe "trace lines about the address and the certificate"
           (remove-if-not (lambda (line)
                            (some (lambda (word) (search word line :test #'char-equal))
                                  '("trying" "certificate" "common name" "subjectalt")))
                          (etypecase outcome
                            (answer (answer-trace outcome))
                            (failure (failure-trace outcome)))))
  outcome)

(defun server-said (server word)
  (remove-if-not (lambda (line) (search word line :test #'char-equal))
                 (server-log server)))

(defun certificate! (file-name subject san authority)
  (make-certificate! file-name subject
                     (list "basicConstraints=critical,CA:FALSE"
                           "extendedKeyUsage=serverAuth"
                           (if san
                               (format nil "subjectAltName=~A" san)
                               "keyUsage=critical,digitalSignature"))
                     authority))

(defun path (file) (namestring file))

(defun start-sni-server! (default named)
  "`openssl s_server' on the chosen address with DEFAULT for every client and
NAMED for one that sends +NAME+, its output line-buffered."
  (start-server! `("sh" "-c" ,*openssl-wrapper* "sh"
                        ,(path (scratch-file (format nil "server-~D.fifo"
                                                     (1+ *server-count*))))
                        "stdbuf" "-oL" "openssl" "s_server"
                        "-accept" ,(format nil "~A:0" *a*)
                        "-cert" ,(path (certificate-file default))
                        "-key" ,(path (certificate-key default))
                        "-servername" ,*name*
                        "-cert2" ,(path (certificate-file named))
                        "-key2" ,(path (certificate-key named))
                        "-www")
                 *a* "ACCEPT "))

(defvar *authority* (make-authority!))
(defvar *stranger* (make-authority! "stranger"))
(defvar *ca* (certificate-file *authority*))

(defvar *good* (certificate! "good" *name* "DNS:site.test" *authority*))
(defvar *other* (certificate! "other" "other.test" "DNS:other.test" *authority*))
(defvar *untrusted* (certificate! "untrusted" *name* "DNS:site.test" *stranger*))
(defvar *address-only* (certificate! "address-only" *a* "IP:127.0.0.2" *authority*))
(defvar *address-cn-name* (certificate! "address-cn-name" *name* "IP:127.0.0.2" *authority*))

(defvar *other-cn-name* (certificate! "other-cn-name" *name* "DNS:other.test" *authority*))

(defvar *name-only-in-cn* (certificate! "name-only-in-cn" *name* nil *authority*))

(when (member *break* '("common-name" "subject") :test #'string=)
  (setf *spoiled* (list (intern (string-upcase *break*) :keyword))))

(observe "SPIKE_BREAK" *break*)

;;; The name is sent, and the certificate is checked against it

(defun good-certificate! (label host)
  "Serve the certificate for the name only to a client that sends the name.
Returns two values: whether the answer was 200 from the chosen address, and
whether the server was sent exactly that name."
  (section label)
  (with-server (server (start-sni-server! *other* *good*))
    (observe "server's default certificate" "for other.test")
    (let ((outcome (describe-outcome! (tls-fetch host server *ca*))))
      (wait-until (lambda () (server-said server "TLS extension")) :timeout 2)
      (let ((said (observe "server logged" (server-said server "TLS extension"))))
        (values (and (answer-p outcome)
                     (= 200 (answer-status outcome))
                     (equal (answer-address outcome) *a*))
                (and said
                     (every (lambda (line) (search "\"site.test\"" line)) said)
                     t))))))

(defun refused! (label certificate)
  "Serve CERTIFICATE alone. True when the hop ends in :TLS-FAILURE and the
server was sent no request."
  (section label)
  (with-server (server (start-tls-server! certificate :mode :silent :address *a*))
    (let ((outcome (describe-outcome! (tls-fetch *name* server *ca*))))
      (sleep 0.3)
      (let ((requests (observe "server received request lines"
                               (server-said server "GET /"))))
        (and (failure-p outcome)
             (eq :tls-failure (failure-kind outcome))
             (null requests))))))

(multiple-value-bind (answered? sni?)
    (good-certificate! "a certificate for the name, on the chosen address" *name*)
  (let ((parts (list
                (cons "the certificate for the name is accepted on 127.0.0.2" answered?)
                (cons "the server was sent the name for SNI" sni?)
                (cons "a certificate for another name is refused"
                      (refused! "a certificate for another name" *other*))
                (cons "a certificate from an untrusted authority is refused"
                      (refused! "a certificate for the name from an untrusted authority"
                                *untrusted*))
                (cons "a certificate that names only the chosen address is refused"
                      (refused! "a certificate for the chosen address (CN and SAN), not the name"
                                *address-only*))
                (cons "a certificate whose alternative name is another and whose common name is this one is refused"
                      (refused! "a certificate for another name whose common name is this one"
                                *other-cn-name*))
                (cons "a certificate with no alternative name whose common name is this one is refused"
                      (refused! "a certificate with no alternative name; its common name is this one"
                                *name-only-in-cn*)))))
    (let ((failed (mapcar #'car (remove-if #'cdr parts))))
      (verdict 2
               (if failed :fail :pass)
               (if failed
                   (format nil "failed: ~{~A~^; ~}" failed)
                   (format nil "~{~A~^; ~}" (mapcar #'car parts)))))))

;;; Not part of the verdict

(section "not part of the verdict: CN is the name, the only SAN is the chosen address")
(with-server (server (start-tls-server! *address-cn-name* :mode :www :address *a*))
  (describe-outcome! (tls-fetch *name* server *ca*)))

(good-certificate! "not part of the verdict: a trailing dot on the name" "site.test.")
