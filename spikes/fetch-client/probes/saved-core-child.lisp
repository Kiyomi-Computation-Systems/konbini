;;;; Builds the executable that saved-core.lisp runs: this spike's binding and hop in
;;;; a saved core. Not a probe (the runner skips -child files).
;;;;
;;;; The arguments when it builds: the executable's path, and the address and port of
;;;; a plain server for one hop before the save, so that what the building process has
;;;; initialized is there to be forgotten. The arguments of the executable: the trust
;;;; anchors' file, then an address and a port for each TLS server to ask.

(in-package #:fetch-client)

(defun ending (outcome)
  (if (answer-p outcome)
      (list :answer (answer-status outcome))
      (list (failure-kind outcome) (failure-code outcome))))

(defun names-set ()
  (remove-if-not #'uiop:getenv *unwanted-variables*))

(defun run-hops! ()
  "What the executable does."
  (destructuring-bind (ca-file . servers) (rest sb-ext:*posix-argv*)
    (let ((ready? *global-ready?*)
          (before (names-set))
          (library (sb-alien::shared-object-namestring
                    (find (if (curl?) "libcurl" "libssl") sb-sys:*shared-objects*
                          :key #'sb-alien::shared-object-namestring :test #'search))))
      (format t "~&RESULT ~S~%"
              (list :library-opened-again library :version (if (curl?)
                                 (curl-version)
                                 (cffi:foreign-funcall "OpenSSL_version" :int 0 :string))
                    :initialized-at-the-start ready? :variables-set-before before
                    :endings (mapcar (lambda (server)
                                       (destructuring-bind (address port)
                                           (uiop:split-string server :separator "/")
                                         (ending (fetch-one-hop "https://site.test/" address
                                                                (parse-integer port)
                                                                :ca-file ca-file :deadline 5))))
                                     servers)
                    :variables-set-after (names-set)))
      (finish-output)
      (sb-ext:exit :code 0))))

(destructuring-bind (path address port) (last sb-ext:*posix-argv* 3)
  (observe "before the save: a hop, and curl initialized"
           (list (ending (fetch-one-hop "http://site.test/" address (parse-integer port)))
                 *global-ready?*))
  (sb-ext:save-lisp-and-die path :executable t :save-runtime-options t :toplevel #'run-hops!))
