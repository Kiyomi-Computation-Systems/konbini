;;;; Case 1: the chosen address. The caller's resolver answers A (127.0.0.2) for
;;;; the check; the system resolver would answer B (127.0.0.1). Passes when the
;;;; connection goes to A, the transport reports A, and the system resolver is
;;;; never asked.
;;;;
;;;; "Never asked" is observed, not argued: the probe replaces libcurl's own
;;;; entry for getaddrinfo (the slot of its global offset table) with a Lisp
;;;; function that records every name libcurl asks about. For the name in
;;;; +B-NAME+ that function also answers B, so there is a name, other than
;;;; `localhost' (which curl answers by itself), that the system resolver
;;;; answers differently. Controls without the forced address show that the
;;;; record and server B both see a lookup when one happens.
;;;;
;;;; Breaks, each of which must turn the verdict to fail:
;;;;   SPIKE_BREAK=unforced       transfer without CURLOPT_CONNECT_TO
;;;;   SPIKE_BREAK=wrong-address  give the hop B in place of the checked A
;;;;
;;;; Set it inside the container:
;;;;   spikes/fetch-client/env sh -c 'SPIKE_BREAK=unforced PROBE=chosen-address make spike NAME=fetch-client'

(require "sb-bsd-sockets")
(in-package #:fetch-client)

(defparameter *a* "127.0.0.2")
(defparameter *b* "127.0.0.1")
(defparameter *b-name* "answers-b.test")
(defparameter *break* (or (uiop:getenv "SPIKE_BREAK") ""))

;;; The record of what libcurl asks the system resolver. The function runs on
;;; curl's resolver thread, so the list is global and locked.

(defvar *asked* '())
(defvar *asked-lock* (sb-thread:make-mutex :name "asked"))
(defvar *real-getaddrinfo* (cffi:foreign-symbol-pointer "getaddrinfo"))

(defun call-getaddrinfo (node service hints result)
  (cffi:foreign-funcall-pointer *real-getaddrinfo* ()
                                :pointer node :pointer service
                                :pointer hints :pointer result :int))

(cffi:defcallback recording-getaddrinfo :int
    ((node :pointer) (service :pointer) (hints :pointer) (result :pointer))
  (let ((name (if (cffi:null-pointer-p node) "" (cffi:foreign-string-to-lisp node))))
    (sb-thread:with-mutex (*asked-lock*)
      (push name *asked*))
    (if (string= name *b-name*)
        (cffi:with-foreign-string (answer *b*)
          (call-getaddrinfo answer service hints result))
        (call-getaddrinfo node service hints result))))

(defun take-asked! ()
  "The names asked since the last call, oldest first."
  (sb-thread:with-mutex (*asked-lock*)
    (prog1 (reverse *asked*)
      (setf *asked* '()))))

(defun names-asked (asked)
  "The entries of ASKED that are names: a numeric address is no lookup."
  (remove-if #'numeric-address-family asked))

;;; Finding the slot: the relocations of the ELF64 file libcurl was loaded
;;; from, as they are on x86-64 and arm64 alike.

(defun libcurl-mapping ()
  "Two values: the path of the loaded libcurl and the address it is loaded at."
  (with-open-file (maps "/proc/self/maps")
    (serapeum:nlet next ()
      (let ((line (read-line maps nil nil)))
        (cond ((null line) (error 'kit-error :what "libcurl is not mapped" :output ""))
              ((and (search "/libcurl.so" line) (search " 00000000 " line))
               (values (subseq line (position #\/ line))
                       (parse-integer line :end (position #\- line) :radix 16)))
              (t (next)))))))

(defun file-octets (path)
  (with-open-file (stream path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length stream) :element-type '(unsigned-byte 8))))
      (read-sequence octets stream)
      octets)))

(defun little (octets start count)
  (serapeum:nlet next ((index (1- count)) (value 0))
    (if (minusp index)
        value
        (next (1- index) (+ (ash value 8) (aref octets (+ start index)))))))

(defun slot-offsets (octets symbol)
  "The r_offset of every relocation against SYMBOL in the ELF64 file OCTETS."
  (let ((table (little octets #x28 8))
        (entry (little octets #x3a 2))
        (count (little octets #x3c 2))
        (offsets '()))
    (labels ((header (index field size)
               (little octets (+ table (* index entry) field) size))
             (name-at (start)
               (octets-to-text (subseq octets start (position 0 octets :start start)))))
      (dotimes (section count offsets)
        (when (= 4 (header section 4 4))        ; SHT_RELA
          (let* ((symbols (header section 40 4))
                 (strings (header symbols 40 4)))
            (dotimes (index (floor (header section 32 8) 24))
              (let* ((at (+ (header section 24 8) (* index 24)))
                     (number (little octets (+ at 12) 4))
                     (symbol-at (+ (header symbols 24 8) (* number 24))))
                (when (and (plusp number)
                           (string= symbol
                                    (name-at (+ (header strings 24 8)
                                                (little octets symbol-at 4)))))
                  (push (little octets at 8) offsets))))))))))

(defun hook-getaddrinfo! ()
  "Point libcurl's getaddrinfo at the recording function. Returns how many
slots were changed."
  (multiple-value-bind (path base) (libcurl-mapping)
    (let ((offsets (slot-offsets (file-octets path) "getaddrinfo"))
          (page (cffi:foreign-funcall "getpagesize" :int)))
      (dolist (offset offsets (length offsets))
        (let ((address (+ base offset)))
          (unless (zerop (cffi:foreign-funcall "mprotect"
                                               :pointer (cffi:make-pointer
                                                         (* page (floor address page)))
                                               :size page :int 3 :int))
            (error 'kit-error :what "mprotect refused" :output path))
          (setf (cffi:mem-ref (cffi:make-pointer address) :pointer)
                (cffi:callback recording-getaddrinfo)))))))

;;; The two transfers

(defun unforced-fetch (url)
  "The hop's own options, without CURLOPT_CONNECT_TO: curl resolves the name."
  (let ((handle (easy-init!))
        (*hop* (make-hop :limit 65536)))
    (cffi:with-foreign-object (error-buffer :char 256)
      (setf (cffi:mem-aref error-buffer :char 0) 0)
      (unwind-protect
           (progn
             (set-transport-options! handle url (cffi:null-pointer) error-buffer
                                     :limit 65536 :deadline 5)
             (outcome *hop* handle (perform! handle) error-buffer))
        (easy-cleanup! handle)))))

(defun resolve-and-fetch (resolver host url port &key (deadline 5))
  "Ask RESOLVER for HOST's address, and fetch URL from what it answered."
  (let ((address (funcall resolver host)))
    (cond ((string= *break* "unforced") (unforced-fetch url))
          (t (fetch-one-hop url (if (string= *break* "wrong-address") *b* address)
                            port :deadline deadline)))))

;;; Servers: A and B on one port number, so that a connection that goes astray
;;; with the right port lands on B.

(defun steps-of (who)
  `((:await-request)
    (:send ,(http-head "HTTP/1.1 200 OK" "Content-Length: 6" "Connection: close"))
    (:send ,(format nil "from ~A" who))))

(defun connected-to (outcome)
  (etypecase outcome
    (answer (list (answer-address outcome) (answer-port outcome)))
    (failure (list (failure-address outcome) (failure-port outcome)))))

(defun who-answered (outcome)
  (etypecase outcome
    (answer (octets-to-text (answer-body outcome)))
    (failure (list (failure-kind outcome) (failure-message outcome)))))

(defun new-lines (server mark seen)
  (nthcdr seen (server-lines server mark)))

(defun try-shape! (label host url a b)
  "Fetch URL with a resolver that answers A for HOST. True when the connection
went to A and nowhere else and no name was looked up."
  (let* ((port (server-port a))
         (a-before (server-connections a))
         (b-before (server-connections b))
         (headers-before (length (server-lines a "HEADER")))
         (resolver-calls '()))
    (section label)
    (take-asked!)
    (observe "URL" url)
    (let* ((outcome (resolve-and-fetch (lambda (name) (push name resolver-calls) *a*)
                                       host url port))
           (asked (take-asked!)))
      (wait-until (lambda () (> (server-connections a) a-before)) :timeout 0.3)
      (observe "the caller's resolver was asked" resolver-calls)
      (observe "the transport reports" (connected-to outcome))
      (observe "answered by" (who-answered outcome))
      (observe "new connections at A, at B"
               (list (- (server-connections a) a-before)
                     (- (server-connections b) b-before)))
      (observe "Host header A saw"
               (find "Host:" (new-lines a "HEADER" headers-before) :test #'search))
      (observe "libcurl asked getaddrinfo for" asked)
      (and (answer-p outcome)
           (equal (connected-to outcome) (list *a* port))
           (equal "from A" (who-answered outcome))
           (= 1 (- (server-connections a) a-before))
           (= b-before (server-connections b))
           (null (names-asked asked))))))

(defun control! (host a b)
  "The same name with nothing forced. True when it reaches B."
  (section (format nil "control, nothing forced: ~A" host))
  (take-asked!)
  (let* ((b-before (server-connections b))
         (outcome (unforced-fetch (format nil "http://~A:~D/" host (server-port a))))
         (asked (take-asked!)))
    (observe "answered by" (who-answered outcome))
    (observe "the transport reports" (connected-to outcome))
    (observe "libcurl asked getaddrinfo for" asked)
    (observe "new connections at B" (- (server-connections b) b-before))
    (values (equal "from B" (who-answered outcome)) asked)))

(observe "SPIKE_BREAK" *break*)
(observe "getaddrinfo slots of libcurl now recorded" (hook-getaddrinfo!))

(section "what this process's system resolver says")
(dolist (name (list "site.test" "localhost"))
  (observe name
           (handler-case (coerce (sb-bsd-sockets:host-ent-address
                                  (sb-bsd-sockets:get-host-by-name name))
                                 'list)
             (sb-bsd-sockets:name-service-error (condition)
               (princ-to-string condition)))))

(with-server (a (start-scripted-server! (steps-of "A") :address *a*))
  (with-server (b (start-scripted-server! (steps-of "B") :address *b* :port (server-port a)))
    (let* ((port (server-port a))
           (url (lambda (host &optional (url-port port))
                  (format nil "http://~A:~D/" host url-port)))
           (controls
             (multiple-value-bind (reached-b? asked) (control! *b-name* a b)
               (multiple-value-bind (localhost-reached-b?) (control! "localhost" a b)
                 (and reached-b? localhost-reached-b?
                      (member *b-name* asked :test #'string=)))))
           (shapes
             (list
              (list "a .test name nothing can answer" "site.test" (funcall url "site.test"))
              (list "a name the system resolver answers B" *b-name* (funcall url *b-name*))
              (list "localhost" "localhost" (funcall url "localhost"))
              (list "trailing dot" "site.test" (funcall url "site.test."))
              (list "trailing dot on localhost" "localhost" (funcall url "localhost."))
              (list "upper case" *b-name* (funcall url (string-upcase *b-name*)))
              (list "no port in the URL" *b-name* (format nil "http://~A/" *b-name*))
              (list "another port in the URL" *b-name* (funcall url *b-name* 1))
              (list "userinfo that looks like a host" "localhost"
                    (format nil "http://site.test@localhost:~D/" port))
              (list "IPv6 literal" "::1" (funcall url "[::1]"))
              (list "numeric address B in the URL" *b* (funcall url *b*))
              (list "numeric address B as one number" *b* (funcall url "2130706433"))))
           (results (mapcar (lambda (shape)
                              (destructuring-bind (label host address) shape
                                (cons label (try-shape! label host address a b))))
                            shapes))
           (failed (mapcar #'car (remove-if #'cdr results))))
      (verdict 1
               (if (and controls (null failed)) :pass :fail)
               (format nil "~D of ~D URL shapes reached only A with no name looked up~
                            ~@[; failed: ~{~A~^, ~}~]; controls without a forced address ~
                            ~:[DID NOT reach~;reached~] B"
                       (- (length results) (length failed)) (length results)
                       failed controls)))))

;;; Not part of the verdict

(section "not part of the verdict: a resolver that never returns")
(let* ((never (sb-thread:make-semaphore))
       (thread (sb-thread:make-thread
                (lambda ()
                  (resolve-and-fetch (lambda (name)
                                       (declare (ignore name))
                                       (sb-thread:wait-on-semaphore never)
                                       *a*)
                                     "site.test" "http://site.test/" 9 :deadline 1)))))
  (observe "hop deadline, seconds" 1)
  (observe "after 3 seconds the call has"
           (sb-thread:join-thread thread :timeout 3 :default :not-returned))
  (observe "its thread is alive" (sb-thread:thread-alive-p thread))
  (observe "what this shows" "the hop's deadline starts in the hop; nothing here bounds the resolver")
  (sb-thread:terminate-thread thread)
  (sb-thread:join-thread thread :default nil))
