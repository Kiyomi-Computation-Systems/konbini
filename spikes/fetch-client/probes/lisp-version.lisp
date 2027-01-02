;;;; Case 14 for a client written in Lisp: can its version and the TLS library's be
;;;; reported, so that `make doctor' could hold both to a pin? The client's is the one
;;;; its ASDF system states, and the directory ocicl restored it to; the library's is
;;;; what OpenSSL says of itself, asked through CFFI, and it must be what the `openssl'
;;;; command of this environment says.
;;;;
;;;; SPIKE_BREAK=mute leaves the library's answer empty: the verdict must fail.

(in-package #:fetch-client)

(defparameter *break* (uiop:getenv "SPIKE_BREAK"))

(defun directory-name (directory) (car (last (pathname-directory directory))))

(defun openssl-says ()
  (if (equal *break* "mute")
      ""
      (cffi:foreign-funcall "OpenSSL_version" :int 0 :string)))

(defun mapped-libraries ()
  "The shared libraries of this process that TLS and HTTP come from, by file name."
  (sort (remove-duplicates
         (remove nil (mapcar (lambda (line)
                               (let ((slash (position #\/ line :from-end t)))
                                 (and slash
                                      (some (lambda (name) (search name line))
                                            '("libssl" "libcrypto"))
                                      (subseq line (1+ slash)))))
                             (uiop:read-file-lines "/proc/self/maps")))
         :test #'string=)
        #'string<))

(section "what can be asked")
(observe "SPIKE_BREAK" *break*)

(let* ((system (string-downcase (symbol-name *client*)))
       (version (observe "the client's version, from its ASDF system" (asdf:component-version (asdf:find-system system))))
       (directories (observe "the systems the project does not pin"
                             (mapcar #'directory-name *client-directories*)))
       (library (observe "OpenSSL_version" (openssl-says)))
       (command (observe "the openssl command of this environment" (uiop:stripln (run-openssl! "version")))))
  (declare (ignore directories))
  (observe "cl+ssl, usocket, chunga, flexi-streams"
           (mapcar (lambda (name) (directory-name (asdf:system-source-directory name)))
                   '("cl+ssl" "usocket" "chunga" "flexi-streams")))
  (observe "the libraries mapped" (mapped-libraries))
  (verdict 14
           (if (and (stringp version) (string/= "" version)
                    (string/= "" library) (uiop:string-prefix-p library command))
               :pass
               :fail)
           (format nil "~A ~A, TLS library ~A" system version library)))
