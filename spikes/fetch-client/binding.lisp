;;;; A throwaway binding to libcurl, through CFFI: the easy interface, and the
;;;; part of the multi interface that drives one transfer; only what the cases
;;;; of QUESTION.org need. Spike code: read it, never reuse it
;;;; (spikes/README.org). The numbers are those of curl 8.20.0's curl.h; they
;;;; are part of libcurl's ABI and do not change between releases.

(asdf:load-system "cffi")
(in-package #:fetch-client)

(cffi:define-foreign-library libcurl
  (:unix "libcurl.so.4"))
(cffi:use-foreign-library libcurl)

;;; Conditions

(cffi:defcfun ("curl_easy_strerror" easy-strerror) :string (code :int))
(cffi:defcfun ("curl_multi_strerror" multi-strerror) :string (code :int))

(define-condition curl-error (error)
  ((operation :initarg :operation :reader curl-error-operation)
   (code :initarg :code :reader curl-error-code)
   (text :initarg :text :reader curl-error-text))
  (:report (lambda (condition stream)
             (format stream "libcurl: ~A failed with code ~A (~A)"
                     (curl-error-operation condition)
                     (curl-error-code condition)
                     (curl-error-text condition))))
  (:documentation "A call that prepares or drives a transfer failed. How a
transfer itself ended is never a condition: it is a code, which PERFORM! returns
and MULTI-FINISHED-CODE reads."))

(defun curl-error! (operation code &optional (text (easy-strerror code)))
  (error 'curl-error :operation operation :code code :text text))

(defun check-code (operation code)
  (if (zerop code) code (curl-error! operation code)))

(defun check-multi-code (operation code)
  "As CHECK-CODE, for a CURLMcode, which numbers its failures differently."
  (if (zerop code) code (curl-error! operation code (multi-strerror code))))

;;; Global state. curl_global_init must run once before any other thread uses
;;; the library, so it runs here, as the binding is loaded.
;;;
;;; Guix patches its libcurl (curl-use-ssl-cert-env.patch): curl_global_init
;;; reads SSL_CERT_FILE and SSL_CERT_DIR, and every transfer then uses them IN
;;; PLACE OF the CURLOPT_CAINFO and CURLOPT_CAPATH the program set. The
;;; container sets both variables. So they are removed first; an unpatched
;;; libcurl does not read them.

(cffi:defcfun ("curl_global_init" %global-init) :int (flags :long))
(defconstant +global-all+ 3)
(mapc #'sb-posix:unsetenv '("SSL_CERT_FILE" "SSL_CERT_DIR"))
(check-code "curl_global_init" (%global-init +global-all+))

;;; Versions

(cffi:defcfun ("curl_version" curl-version) :string
  "The one line that names curl's version and those of the libraries it uses.")

(cffi:defcfun ("curl_version_info" %version-info) :pointer (age :int))

(cffi:defcstruct version-data
  (age :int) (version :string) (version-number :uint) (host :string)
  (features :int) (ssl-version :string) (ssl-version-number :long)
  (libz-version :string) (protocols :pointer))

(defun curl-protocols (array)
  "The NULL-terminated ARRAY of C strings as a list."
  (serapeum:nlet next ((index 0) (names '()))
    (let ((pointer (cffi:mem-aref array :pointer index)))
      (if (cffi:null-pointer-p pointer)
          (nreverse names)
          (next (1+ index) (cons (cffi:foreign-string-to-lisp pointer) names))))))

(defun curl-version-info ()
  "A property list: :VERSION, :SSL-VERSION, :LIBZ-VERSION, :HOST, :PROTOCOLS."
  (cffi:with-foreign-slots ((version ssl-version libz-version host protocols)
                            (%version-info 0) (:struct version-data))
    (list :version version :ssl-version ssl-version :libz-version libz-version
          :host host :protocols (curl-protocols protocols))))

;;; String lists

(cffi:defcfun ("curl_slist_append" %slist-append) :pointer (list :pointer) (text :string))
(cffi:defcfun ("curl_slist_free_all" slist-free-all!) :void (list :pointer))

(defun slist-of-one (text)
  "A new curl_slist that holds TEXT. The caller frees it, after the handle."
  (let ((list (%slist-append (cffi:null-pointer) text)))
    (if (cffi:null-pointer-p list)
        (curl-error! "curl_slist_append" 27)
        list)))

;;; Easy handles

(cffi:defcfun ("curl_easy_init" %easy-init) :pointer)
(cffi:defcfun ("curl_easy_cleanup" easy-cleanup!) :void (handle :pointer))
(cffi:defcfun ("curl_easy_perform" perform!) :int
  "Run the transfer and return curl's code for how it ended."
  (handle :pointer))

(defun easy-init! ()
  (let ((handle (%easy-init)))
    (if (cffi:null-pointer-p handle)
        (curl-error! "curl_easy_init" 2)
        handle)))

;;; A multi handle, which here only ever holds one easy handle. None of these
;;; calls waits for the network but curl_multi_poll, and that one no longer than
;;; it is told to.

(cffi:defcfun ("curl_multi_init" %multi-init) :pointer)
(cffi:defcfun ("curl_multi_cleanup" multi-cleanup!) :int (multi :pointer))
(cffi:defcfun ("curl_multi_add_handle" %multi-add) :int (multi :pointer) (handle :pointer))
(cffi:defcfun ("curl_multi_remove_handle" multi-remove!) :int
  (multi :pointer) (handle :pointer))
(cffi:defcfun ("curl_multi_perform" %multi-perform) :int
  (multi :pointer) (running :pointer))
(cffi:defcfun ("curl_multi_poll" %multi-poll) :int
  (multi :pointer) (extra :pointer) (extra-count :uint) (milliseconds :int)
  (ready :pointer))
(cffi:defcfun ("curl_multi_info_read" %multi-info-read) :pointer
  (multi :pointer) (left :pointer))

(cffi:defcstruct message
  (kind :int) (handle :pointer) (result :int))

(defconstant +message-done+ 1)

(defun multi-init! ()
  (let ((multi (%multi-init)))
    (if (cffi:null-pointer-p multi)
        (curl-error! "curl_multi_init" 3 (multi-strerror 3))
        multi)))

(defun multi-add! (multi handle)
  (check-multi-code "curl_multi_add_handle" (%multi-add multi handle))
  handle)

(defun multi-perform! (multi)
  "Do what can be done now, callbacks included, without waiting."
  (cffi:with-foreign-object (running :int)
    (check-multi-code "curl_multi_perform" (%multi-perform multi running))))

(defun multi-poll! (multi milliseconds)
  "Wait until there is something to do, a timer of curl's own included, or until
MILLISECONDS have passed."
  (check-multi-code "curl_multi_poll"
                    (%multi-poll multi (cffi:null-pointer) 0 milliseconds
                                 (cffi:null-pointer))))

(defun multi-finished-code (multi)
  "Curl's code for how the one transfer of MULTI ended, or NIL while it runs."
  (cffi:with-foreign-object (left :int)
    (let ((message (%multi-info-read multi left)))
      (if (cffi:null-pointer-p message)
          nil
          (cffi:with-foreign-slots ((kind result) message (:struct message))
            (and (= +message-done+ kind) result))))))

;;; curl_easy_setopt is variadic and reads its third argument by the class of
;;; the option, so each class has its own typed entry. On Linux, x86-64 and
;;; arm64 both pass a variadic integer or pointer as they pass a named one, so
;;; a plain declaration with the right type is a correct call. (Apple's arm64
;;; differs; it is not a target.)

(cffi:defcfun ("curl_easy_setopt" %setopt-long) :int
  (handle :pointer) (option :int) (value :long))
(cffi:defcfun ("curl_easy_setopt" %setopt-off-t) :int
  (handle :pointer) (option :int) (value :int64))
(cffi:defcfun ("curl_easy_setopt" %setopt-pointer) :int
  (handle :pointer) (option :int) (value :pointer))

(defparameter *options*
  (serapeum:dict
   :url '(:string 10002)
   :proxy '(:string 10004)
   :error-buffer '(:pointer 10010)
   :write-function '(:pointer 20011)
   :user-agent '(:string 10018)
   :http-header '(:pointer 10023)
   :verbose '(:long 41)
   :no-progress '(:long 43)
   :netrc '(:long 51)
   :follow-location '(:long 52)
   :ssl-verify-peer '(:long 64)
   :ca-info '(:string 10065)
   :fresh-connect '(:long 74)
   :forbid-reuse '(:long 75)
   :header-function '(:pointer 20079)
   :ssl-verify-host '(:long 81)
   :http-version '(:long 84)
   :debug-function '(:pointer 20094)
   :ca-path '(:string 10097)
   :no-signal '(:long 99)
   :accept-encoding '(:string 10102)
   :max-file-size '(:off-t 30117)
   :timeout-ms '(:long 155)
   :connect-timeout-ms '(:long 156)
   :no-proxy '(:string 10177)
   :resolve '(:pointer 10203)
   :transfer-info-function '(:pointer 20219)
   :connect-to '(:pointer 10243)
   :protocols '(:string 10318)
   :redirect-protocols '(:string 10319))
  "Option name -> (class number).")

(defun set-option! (handle name value)
  "Set the option NAME of HANDLE. A :STRING option takes a string, which curl
copies, or NIL for a null pointer. Signals CURL-ERROR when curl refuses it."
  (destructuring-bind (class number) (gethash name *options*)
    (check-code
     (format nil "curl_easy_setopt ~A" name)
     (ecase class
       (:long (%setopt-long handle number value))
       (:off-t (%setopt-off-t handle number value))
       (:pointer (%setopt-pointer handle number value))
       (:string (if value
                    (cffi:with-foreign-string (text value)
                      (%setopt-pointer handle number text))
                    (%setopt-pointer handle number (cffi:null-pointer))))))))

;;; curl_easy_getinfo is variadic too; every answer comes through a pointer.

(cffi:defcfun ("curl_easy_getinfo" %getinfo) :int
  (handle :pointer) (info :int) (result :pointer))

(defun info-long (handle number)
  (cffi:with-foreign-object (result :long)
    (check-code "curl_easy_getinfo" (%getinfo handle number result))
    (cffi:mem-ref result :long)))

(defun info-string (handle number)
  "A copy of the string, or NIL when it is null or empty."
  (cffi:with-foreign-object (result :pointer)
    (check-code "curl_easy_getinfo" (%getinfo handle number result))
    (let ((pointer (cffi:mem-ref result :pointer)))
      (if (cffi:null-pointer-p pointer)
          nil
          (let ((text (cffi:foreign-string-to-lisp pointer)))
            (if (string= "" text) nil text))))))

(defun response-code (handle) (info-long handle #x200002))
(defun primary-port (handle) (info-long handle #x200028))
(defun primary-ip (handle) (info-string handle #x100020))
(defun connection-count (handle)
  "How many connections the transfer has opened."
  (info-long handle #x20001A))
(defun used-proxy? (handle) (plusp (info-long handle #x200042)))

;;; Octets

(defun copy-octets (pointer count)
  "A fresh octet vector of the COUNT octets at POINTER."
  (let ((octets (make-array count :element-type '(unsigned-byte 8))))
    (cffi:with-pointer-to-vector-data (target octets)
      (cffi:foreign-funcall "memcpy" :pointer target :pointer pointer :size count :pointer))
    octets))

(defun octets-to-text (octets)
  "OCTETS as Latin-1, which maps every octet to one character."
  (map 'string #'code-char octets))

(defun text-to-octets (text)
  (map '(vector (unsigned-byte 8)) #'char-code text))

;;; Addresses

(defun numeric-address-family (address)
  "4 or 6 when ADDRESS is a numeric address in the strict form inet_pton
takes, or NIL. Nothing is ever looked up."
  (cffi:with-foreign-object (result :uint8 16)
    (flet ((parses? (family)
             (= 1 (cffi:foreign-funcall "inet_pton" :int family :string address
                                                    :pointer result :int))))
      (cond ((find #\Nul address) nil)
            ((parses? 2) 4)
            ((parses? 10) 6)))))
