;;;; What the three Drakma probes share: it loads Drakma, and holds the two
;;;; supported ways to make Drakma connect to an address the caller chose.
;;;; Not a probe (the runner skips -child files); each probe loads it.
;;;;
;;;; Drakma is not an agreed library and not in ocicl.csv. It is restored by
;;;; hand into .guix-env/drakma/, which git ignores. When that directory is
;;;; absent this file says so and ends the process with status 0, so that the
;;;; probe prints no verdict and is not taken for a crash.
;;;;
;;;; Only the three systems the project lacks (drakma, puri, chipz) come from
;;;; there. Everything else, cl+ssl and usocket included, is the version
;;;; ocicl.csv pins.
;;;;
;;;; Spike code: read it, never reuse it (spikes/README.org).

(in-package #:fetch-client)

(defparameter *drakma-directory*
  (merge-pathnames "../../.guix-env/drakma/ocicl/" *spike-directory*))

(defun restored-directories ()
  "The directories of the three added systems, those that exist."
  (alexandria:mappend
   (lambda (name)
     (directory (merge-pathnames (format nil "~A-*/" name) *drakma-directory*)))
   '("drakma" "puri" "chipz")))

(unless (= 3 (length (restored-directories)))
  (section "Drakma")
  (observe "drakma" "not run: Drakma is not restored under .guix-env/drakma/ (RESULT.org says how)")
  (uiop:quit 0))

(asdf:initialize-source-registry
 `(:source-registry
   ,@(mapcar (lambda (directory) (list :directory directory)) (restored-directories))
   :inherit-configuration))

;;; The compiler's notes on other people's code stay out of the observations.
;;; An error still ends the probe.
(let ((*standard-output* (make-broadcast-stream))
      (*error-output* (make-broadcast-stream)))
  (handler-bind ((warning #'muffle-warning))
    (asdf:load-system "drakma")))

(defun break-switch ()
  "The value of SPIKE_BREAK as a keyword, or NIL."
  (let ((value (uiop:getenv "SPIKE_BREAK")))
    (and value (string/= "" value) (intern (string-upcase value) :keyword))))

(defun observe-versions ()
  (section "versions")
  (when (break-switch)
    (observe "SPIKE_BREAK" (break-switch)))
  (observe "directories added to the registry"
           (mapcar (lambda (directory) (car (last (pathname-directory directory))))
                   (restored-directories)))
  (observe "cl+ssl, usocket"
           (mapcar (lambda (system)
                     (car (last (pathname-directory (asdf:system-source-directory system)))))
                   '("cl+ssl" "usocket")))
  (observe-tls-libraries))

;;; The system resolver, watched. usocket asks it through one function,
;;; SB-BSD-SOCKETS:GET-HOST-BY-NAME (getaddrinfo), numeric addresses included.
;;; A name under .test is refused here, without a query to the network: it is
;;; the answer that name must get.

(defvar *resolver-asked* '() "What the system resolver was asked, last first.")

(sb-int:encapsulate
 'sb-bsd-sockets:get-host-by-name 'watch
 (lambda (function name &rest arguments)
   (push name *resolver-asked*)
   (if (uiop:string-suffix-p name ".test")
       (error 'sb-bsd-sockets:host-not-found-error
              :error-code -2 :syscall "getaddrinfo (refused by the probe)")
       (apply function name arguments))))

(defun numeric? (name)
  (every (lambda (character) (or (digit-char-p character) (char= #\. character))) name))

(defun names-asked ()
  "The names that are not numeric addresses the resolver was asked for."
  (remove-if #'numeric? (reverse *resolver-asked*)))

;;; Drakma's own User-Agent names the kernel of the machine, and the servers' logs are
;;; part of the saved output.
(defparameter *user-agent* "konbini-spike")

(defun observe-tls-libraries ()
  "Drakma and the hop do not run on one TLS library here."
  (observe "TLS libraries: Drakma's, and curl's"
           (list (cffi:foreign-funcall "OpenSSL_version" :int 0 :string)
                 (getf (curl-version-info) :ssl-version))))

;;; One request, as a property list

(defun one-line (text)
  (substitute #\Space #\Newline (princ-to-string text)))

(defun dotted (address)
  (format nil "~{~D~^.~}" (coerce address 'list)))

(defun describe-condition (condition)
  (list :error (type-of condition) :text (one-line condition)
        :is-an-error? (typep condition 'error)))

(defmacro outcome-of (&body body)
  "The property list of BODY, or one that describes the condition it ended with.
SB-SYS:DEADLINE-TIMEOUT and SB-EXT:TIMEOUT are named because they are serious
conditions and not errors: a handler for ERROR alone lets them through."
  `(handler-case (progn ,@body)
     (error (condition) (describe-condition condition))
     (sb-sys:deadline-timeout (condition) (describe-condition condition))
     (sb-ext:timeout (condition) (describe-condition condition))))

(defun get-real-host (url address &rest arguments)
  "Way A: Drakma connects, to :REAL-HOST ADDRESS and the port of URL. NIL for
ADDRESS leaves it to the resolver."
  (setf *resolver-asked* '())
  (outcome-of
    (multiple-value-bind (body status headers uri)
        (apply #'drakma:http-request url
               :redirect nil :real-host address :user-agent *user-agent* arguments)
      (declare (ignore headers))
      (list :status status :octets (length body) :uri (princ-to-string uri)))))

(defun wrap-for-drakma (stream)
  "STREAM as HTTP-REQUEST wants its :STREAM argument: what it builds itself."
  (flexi-streams:make-flexi-stream (chunga:make-chunked-stream stream)
                                   :external-format :latin-1))

(defun start-tls! (stream host ca-file)
  "Drakma attaches no TLS to a stream it is given, so the caller must. The
arguments are those Drakma passes for :VERIFY :REQUIRED."
  (cl+ssl:with-global-context
      ((cl+ssl:make-context :verify-mode cl+ssl:+ssl-verify-none+
                            :verify-location (namestring ca-file))
       :auto-free-p t)
    (cl+ssl:make-ssl-client-stream stream :verify :required :hostname host)))

(defun get-own-stream (url address port &key tls-host ca-file read-timeout)
  "Way B: the caller connects to ADDRESS, and asks the socket where it is
connected to; Drakma only speaks HTTP over the stream."
  (setf *resolver-asked* '())
  (outcome-of
    (let* ((socket (usocket:socket-connect address port
                                           :element-type '(unsigned-byte 8)
                                           :connection-timeout 5
                                           :read-timeout read-timeout))
           (peer (format nil "~A:~D" (dotted (usocket:get-peer-address socket))
                         (usocket:get-peer-port socket))))
      (unwind-protect
           (let ((stream (if tls-host
                             (start-tls! (usocket:socket-stream socket) tls-host ca-file)
                             (usocket:socket-stream socket))))
             (multiple-value-bind (body status)
                 (drakma:http-request url :redirect nil :user-agent *user-agent*
                                          :stream (wrap-for-drakma stream))
               (list :status status :octets (length body) :connected-to peer)))
        (usocket:socket-close socket)))))

(defun ok? (outcome)
  (eql 200 (getf outcome :status)))

(defun conclude (case-number checks &optional (note ""))
  "The last line of a probe. CHECKS is a list of (what . true?)."
  (let ((failed (mapcar #'car (remove-if #'cdr checks))))
    (observe (format nil "drakma case ~D" case-number)
             (format nil "~:[pass: ~A~;fail: ~:*~{~A~^; ~}~]" failed
                     (format nil "~R check~:P ~:*~[~;holds~:;hold~]~A" (length checks) note)))))
