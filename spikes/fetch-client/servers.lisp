;;;; The server kit: local servers for the cases, each its own process on the
;;;; loopback interface, and throwaway certificates. GUIDE.org has one call of
;;;; each. Spike code: read it, never reuse it (spikes/README.org).

(in-package #:fetch-client)

(define-condition kit-error (error)
  ((what :initarg :what :reader kit-error-what)
   (output :initarg :output :reader kit-error-output))
  (:report (lambda (condition stream)
             (format stream "~A~%~A" (kit-error-what condition)
                     (kit-error-output condition)))))

;;; A directory of this process's own, deleted when it exits

(defun scratch-directory ()
  "This probe's own empty directory, under out/tmp/. Made at the first call and
deleted when the process exits. SPIKE_SCRATCH, which the runner sets, is a
directory under out/tmp/ that the runner deletes even when the probe was killed."
  (or *scratch*
      (let ((parent (uiop:ensure-directory-pathname
                     (or (uiop:getenv "SPIKE_SCRATCH")
                         (merge-pathnames "out/tmp/" *spike-directory*)))))
        (ensure-directories-exist parent)
        (setf *scratch* (uiop:ensure-directory-pathname
                         (sb-posix:mkdtemp (namestring (merge-pathnames "probe-XXXXXX" parent))))))))

(defun scratch-file (name)
  (merge-pathnames name (scratch-directory)))

;;; Servers

(defvar *servers* '() "The running servers of this probe.")

(defvar *server-count* 0)

(defstruct server
  "A running server. ADDRESS and PORT are where it listens."
  (process nil :read-only t) (log-file nil :read-only t)
  (address nil :read-only t) (port nil))

(defun server-log (server)
  "The lines SERVER has logged so far."
  (uiop:read-file-lines (server-log-file server)))

(defun server-lines (server mark)
  "The logged lines that begin with the word MARK, such as \"REQUEST\"."
  (remove-if-not (lambda (line) (uiop:string-prefix-p (format nil "~A " mark) line))
                 (server-log server)))

(defun server-connections (server)
  "How many connections a scripted server has accepted."
  (length (server-lines server "ACCEPT")))

(defun stop-server! (server)
  "Stop SERVER and wait until it is gone. Every server ends when its standard
input does; one that does not within two seconds is killed. One that is gone
already died, and what it said last is printed: the probe's results are in doubt."
  (let ((process (server-process server)))
    (unless (sb-ext:process-alive-p process)
      (let ((lines (server-log server)))
        (observe "A SERVER HAD DIED; the last lines of its log" (last lines 20))))
    (close (sb-ext:process-input process) :abort t)
    (unless (wait-until (lambda () (not (sb-ext:process-alive-p process))) :timeout 2)
      (sb-ext:process-kill process 9))
    (sb-ext:process-wait process)
    (setf *servers* (remove server *servers*))
    server))

(defun logged-port (server prefix)
  "The port in the line of SERVER's log that begins with PREFIX, or NIL."
  (let ((line (find-if (lambda (line) (uiop:string-prefix-p prefix line))
                       (server-log server))))
    (and line (parse-integer line :start (1+ (position #\: line :from-end t))
                                  :junk-allowed t))))

(defun start-server! (command address port-prefix &key directory)
  "Run COMMAND, a list, and wait until its log names the port it listens on."
  (let* ((log-file (scratch-file (format nil "server-~D.log" (incf *server-count*))))
         (server (make-server
                  :address address :log-file log-file
                  :process (sb-ext:run-program
                            (first command) (rest command)
                            :search t :wait nil :input :stream :output log-file
                            :if-output-exists :supersede :error :output
                            :directory directory))))
    (push server *servers*)
    (setf (server-port server)
          (wait-until (lambda () (logged-port server port-prefix)) :timeout 30))
    (unless (server-port server)
      (stop-server! server)
      (error 'kit-error :what "a server did not start"
                        :output (uiop:read-file-string log-file)))
    server))

(defun start-scripted-server! (steps &key (address "127.0.0.1") (port 0))
  "A plain TCP server that runs STEPS for every connection, then closes it."
  (let ((spec-file (scratch-file (format nil "server-~D.spec" (1+ *server-count*)))))
    (with-open-file (file spec-file :direction :output :if-exists :supersede)
      (with-standard-io-syntax
        (prin1 (list :address address :port port :steps steps) file)))
    (start-server! (list (namestring (merge-pathnames "../../scripts/sbcl-sealed.sh"
                                                      *spike-directory*))
                         "--non-interactive"
                         "--load" (namestring (merge-pathnames "servers/tcp.lisp"
                                                               *spike-directory*))
                         "--end-toplevel-options" (namestring spec-file))
                   address "LISTEN ")))

(defun http-head (&rest lines)
  "LINES, each ended by CRLF, and the empty line that ends a head."
  (format nil "~{~A~C~C~}~C~C"
          (alexandria:mappend (lambda (line) (list line #\Return #\Newline)) lines)
          #\Return #\Newline))

(defmacro with-server ((variable form) &body body)
  "Run BODY with VARIABLE bound to the server FORM starts, then stop it."
  `(let ((,variable ,form))
     (unwind-protect (progn ,@body)
       (stop-server! ,variable))))

;;; Certificates and TLS

(defun run-openssl! (&rest arguments)
  (multiple-value-bind (output error-output status)
      (uiop:run-program (cons "openssl" arguments)
                        :output :string :error-output :output :ignore-error-status t)
    (declare (ignore error-output))
    (unless (zerop status)
      (error 'kit-error :what (format nil "openssl ~{~A~^ ~} ended with ~D" arguments status)
                        :output output))
    output))

(defstruct certificate
  "The paths of a certificate and its key, both PEM."
  (file nil :read-only t) (key nil :read-only t))

(defun openssl-config ()
  "A configuration of our own, so no case depends on the system's."
  (let ((file (scratch-file "openssl.cnf")))
    (unless (probe-file file)
      (with-open-file (stream file :direction :output)
        (format stream "[req]~%distinguished_name = dn~%[dn]~%")))
    (namestring file)))

(defun make-certificate! (name subject extensions &optional issuer)
  (let ((file (scratch-file (format nil "~A.pem" name)))
        (key (scratch-file (format nil "~A.key" name))))
    (apply #'run-openssl!
           `("req" "-x509" "-config" ,(openssl-config)
                   "-newkey" "ec" "-pkeyopt" "ec_paramgen_curve:prime256v1" "-nodes"
                   "-days" "2" "-subj" ,(format nil "/CN=~A" subject)
                   "-keyout" ,(namestring key) "-out" ,(namestring file)
                   ,@(alexandria:mappend (lambda (extension) (list "-addext" extension))
                                       extensions)
                   ,@(when issuer
                       (list "-CA" (namestring (certificate-file issuer))
                             "-CAkey" (namestring (certificate-key issuer))))))
    (make-certificate :file file :key key)))

(defun make-authority! (&optional (name "authority"))
  "A throwaway certificate authority. Give its CERTIFICATE-FILE as :CA-FILE."
  (make-certificate! name (format nil "Spike ~A" name)
                     '("basicConstraints=critical,CA:TRUE"
                       "keyUsage=critical,keyCertSign,cRLSign")))

(defun issue-certificate! (authority host &key (san (format nil "DNS:~A" host)))
  "A certificate for HOST, signed by AUTHORITY. SAN replaces its alternative
names, for example \"IP:127.0.0.2\"."
  (make-certificate! (format nil "leaf-~A" host) host
                     (list "basicConstraints=critical,CA:FALSE"
                           "extendedKeyUsage=serverAuth"
                           (format nil "subjectAltName=~A" san))
                     authority))

(defparameter *openssl-wrapper*
  "fifo=$1; shift; mkfifo \"$fifo\"; \"$@\" <>\"$fifo\" & pid=$!; cat >/dev/null; kill -9 $pid"
  "openssl s_server in its plain mode ends when its own standard input does, so
it gets a pipe that never ends, and the shell kills it when the probe closes
the shell's input or dies.")

(defun start-tls-server! (certificate &key (mode :silent) (address "127.0.0.1") (port 0)
                                           directory extra)
  "`openssl s_server' with CERTIFICATE. MODE is :SILENT (complete the
handshake, print what arrives, never answer), :WWW (answer every request with a
page about the connection), or :FILES (answer GET /NAME with the octets of the
file NAME in DIRECTORY, which holds the whole response, head included). EXTRA is
more arguments for s_server. It serves one connection at a time."
  (check-type mode (member :silent :www :files))
  (start-server! `("sh" "-c" ,*openssl-wrapper* "sh"
                        ,(namestring (scratch-file (format nil "server-~D.fifo"
                                                           (1+ *server-count*))))
                        "openssl" "s_server"
                        "-accept" ,(format nil "~A:~D" address port)
                        "-cert" ,(namestring (certificate-file certificate))
                        "-key" ,(namestring (certificate-key certificate))
                        ,@(ecase mode
                            (:silent '())
                            (:www '("-www"))
                            (:files '("-HTTP")))
                        ,@extra)
                 address "ACCEPT "
                 :directory (and directory (namestring directory))))

(defun tls-server-send! (server &rest texts)
  "Send TEXTS to the client of SERVER, a TLS server whose mode is :SILENT: what its
standard input gets, `openssl s_server' passes on, each text at once. No text may
begin with a letter it takes for a command, such as Q."
  (with-open-file (stream (make-pathname :type "fifo" :defaults (server-log-file server))
                          :direction :output :if-exists :append :external-format :latin-1)
    (dolist (text texts)
      (write-string text stream)
      (finish-output stream))))

;;; Files to serve

(defun write-octets-file! (name &rest parts)
  "A scratch file NAME of PARTS, each a string (one octet a character) or an
octet vector. Returns its path."
  (let ((file (scratch-file name)))
    (with-open-file (stream file :direction :output :if-exists :supersede
                                 :element-type '(unsigned-byte 8))
      (dolist (part parts)
        (write-sequence (if (stringp part) (text-to-octets part) part) stream)))
    file))

(defun gzip-zeros-file! (name count)
  "A scratch file NAME: a gzip body that inflates to COUNT zero octets."
  (let ((file (scratch-file name)))
    (uiop:run-program (format nil "head -c ~D /dev/zero | gzip -9 -n > ~A" count
                              (uiop:escape-sh-token (namestring file))))
    file))

;;; Nothing outlives the probe

(defun clean-up! ()
  (mapc #'stop-server! *servers*)
  (when *scratch*
    (uiop:delete-directory-tree *scratch* :validate t :if-does-not-exist :ignore)))

(push 'clean-up! sb-ext:*exit-hooks*)
