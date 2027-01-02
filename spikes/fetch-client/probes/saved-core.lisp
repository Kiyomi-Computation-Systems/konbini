;;;; The binding and the hop in a saved executable, as the product will have them. The
;;;; process that builds it loads libcurl, initializes it and makes a hop; the process
;;;; that runs it starts with SSL_CERT_FILE, SSL_CERT_DIR and SSLKEYLOGFILE in its
;;;; environment and makes three TLS hops. It shows that the variables are removed in
;;;; the process that runs and not only in the one that built, that libcurl is opened
;;;; and initialized again, and that the callbacks work.
;;;;
;;;; These are observations. Only if the running process trusted the wrong authority,
;;;; or wrote TLS keys, is there a verdict, a failure of case 2.
;;;;
;;;; For a client in Lisp the library is OpenSSL's, and what it says of curl's
;;;; initialization means nothing.
;;;;
;;;; SPIKE_BREAK=keep-ready saves the core without forgetting that curl was
;;;; initialized: that failure must then be there.

(in-package #:fetch-client)

(defparameter *break* (uiop:getenv "SPIKE_BREAK"))

(defun path (name) (namestring (merge-pathnames name *spike-directory*)))

(defparameter *executable* (namestring (scratch-file "hop")))
(defparameter *key-log* (scratch-file "keys.log"))

(defun run! (command &key environment)
  "What COMMAND printed, and its exit code."
  (let* ((output (make-string-output-stream))
         (process (sb-ext:run-program (first command) (rest command)
                                      :environment (append environment (sb-ext:posix-environ))
                                      :input nil :output output :error :output)))
    (values (get-output-stream-string output) (sb-ext:process-exit-code process))))

(defun build! (server)
  (multiple-value-bind (output code)
      (run! `(,(path "../../scripts/sbcl-sealed.sh") "--non-interactive"
              "--load" ,(path "probes/common.lisp")
              ,@(when (equal *break* "keep-ready")
                  '("--eval" "(setf sb-ext:*save-hooks* (remove 'fetch-client::forget-global-init! sb-ext:*save-hooks*))"))
              "--load" ,(path "probes/saved-core-child.lisp")
              "--end-toplevel-options" ,*executable*
              ,(server-address server) ,(princ-to-string (server-port server))))
    (observe "exit code of the build" code)
    (observe "what it printed of its hop"
             (find "before the save" (uiop:split-string output :separator '(#\Newline))
                   :test #'search))
    (unless (probe-file *executable*)
      (error 'kit-error :what "no executable was saved" :output output))
    (observe "octets of the executable"
             (with-open-file (stream *executable*) (file-length stream)))))

(observe "SPIKE_BREAK" *break*)

(let* ((authority (make-authority!))
       (stranger (make-authority! "stranger"))
       (strange-directory (scratch-file "strange-ca/")))
  (ensure-directories-exist strange-directory)
  (uiop:copy-file (certificate-file stranger) (merge-pathnames "stranger.pem" strange-directory))
  (section "the build")
  (with-server (plain (start-scripted-server!
                       `((:await-request)
                         (:send ,(http-head "HTTP/1.1 200 OK" "Content-Length: 0")))))
    (build! plain))
  (section "the run, in a new process")
  (with-server (ours (start-tls-server!
                      (make-certificate! "ours" "site.test" '("subjectAltName=DNS:site.test")
                                         authority)
                      :mode :www))
    (with-server (theirs (start-tls-server!
                          (make-certificate! "theirs" "site.test"
                                             '("subjectAltName=DNS:site.test") stranger)
                          :mode :www))
      (flet ((place (server) (format nil "~A/~D" (server-address server) (server-port server))))
        (multiple-value-bind (output code)
            (run! (list *executable* (namestring (certificate-file authority))
                        (place ours) (place theirs) (place ours))
                  :environment
                  (list (format nil "SSL_CERT_FILE=~A" (namestring (certificate-file stranger)))
                        (format nil "SSL_CERT_DIR=~A" (namestring strange-directory))
                        (format nil "SSLKEYLOGFILE=~A" (namestring *key-log*))))
          (let* ((at (search "RESULT (" output))
                 (result (if at
                             (let ((*read-eval* nil))
                               (read-from-string output t nil :start (+ at 7)))
                             (error 'kit-error :what "the executable gave no result"
                                               :output output)))
                 (endings (getf result :endings))
                 (keys? (and (probe-file *key-log*) t)))
            (observe "exit code" code)
            (observe "the library SBCL opened again, by the name CFFI gave it"
                     (getf result :library-opened-again))
            (observe "its version" (getf result :version))
            (observe "believed curl initialized as it started"
                     (getf result :initialized-at-the-start))
            (observe "variables set as it started" (getf result :variables-set-before))
            (observe "variables set after the hops" (getf result :variables-set-after))
            (observe "a server :ca-file vouches for, one the environment does, the first again"
                     endings)
            (observe "a file of TLS keys was written" keys?)
            (when (or keys? (eq :answer (first (second endings))))
              (verdict 2 :fail "in a saved executable the environment decided whom a hop trusts, or its TLS keys were written"))
            (section "conclusion")
            (observe "a saved executable"
                     (if (and (equal '(:answer 200) (first endings))
                              (eq :tls-failure (first (second endings)))
                              (equal '(:answer 200) (third endings))
                              (null (getf result :variables-set-after))
                              (not keys?))
                         "pass: the library opened again and initialized, the variables removed, the hops as they should be"
                         "fail"))))))))
