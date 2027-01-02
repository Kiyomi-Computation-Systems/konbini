;;;; FETCH-ONE-HOP on Drakma 2.0.10. lisp-hop.lisp, loaded here, holds what this
;;;; adapter and Dexador's share.
;;;;
;;;; Each rule, and who keeps it:
;;;;
;;;;   the chosen address        adapter, over a supported interface (:STREAM). Drakma's own
;;;;                             :REAL-HOST connects there too, but takes the port from the
;;;;                             URL, and says nothing of where it connected
;;;;   the address compared      adapter, over a supported interface
;;;;   the name for SNI and for  adapter, over a supported interface (cl+ssl): Drakma does no
;;;;   the certificate           TLS on a stream it is given. Alone it does, and verifies
;;;;                             when told :VERIFY :REQUIRED
;;;;   the alternative names     adapter, over a supported interface (OpenSSL through
;;;;   decide                    CFFI): cl+ssl takes the common name as well
;;;;   the deadline              adapter, over a supported interface (SBCL's deadlines).
;;;;                             :CONNECTION-TIMEOUT bounds each wait, and none over TLS
;;;;   cancellation              adapter, over a supported interface
;;;;   a body ended by close     the client's own
;;;;   chunks                    the client's own (Chunga), but for the size of a chunk and
;;;;                             its extensions: adapter
;;;;   Content-Length            adapter: Drakma's stream does not end there
;;;;   the limit, and after      adapter, over a supported interface (:WANT-STREAM; chipz)
;;;;   inflating
;;;;   the caps on the wire,     adapter, over a supported interface
;;;;   heads and trailers
;;;;   a coding not asked for    adapter. Drakma decodes nothing unless told
;;;;   no redirect               the client's own (:REDIRECT NIL)
;;;;   refused schemes           the client's own, and adapter before it connects
;;;;   userinfo refused          adapter: puri reads it as a part of the host
;;;;   the Host field of an      adapter, over a supported interface (puri's URI): Drakma
;;;;   IPv6 address              writes it without the brackets
;;;;   no proxy                  adapter: the connection is made. Alone Drakma reads no variable
;;;;   interim responses         the client's own for 100, adapter for the others
;;;;   every header field        adapter: Drakma drops a field whose name is no keyword yet
;;;;
;;;; No rule was found that needs a change to Drakma.
;;;;
;;;; Spike code: read it, never reuse it (spikes/README.org).

(in-package #:fetch-client)

(load-client! "drakma" "drakma" '("drakma" "puri" "chipz"))
(load (merge-pathnames "lisp-hop.lisp" *spike-directory*))

(defparameter *agent* "konbini-spike"
  "Drakma's own names the kernel's version.")

(defun client-parse-url (url)
  "puri takes the brackets of an IPv6 address away, and Drakma writes the Host field
without them: they are put back."
  (let* ((uri (puri:parse-uri url))
         (host (puri:uri-host uri)))
    (when (and host (eql 6 (numeric-address-family host)))
      (setf (puri:uri-host uri) (format nil "[~A]" host)))
    uri))
(defun client-url-scheme (uri)
  (and (puri:uri-scheme uri) (string-downcase (symbol-name (puri:uri-scheme uri)))))
(defun client-url-host (uri) (puri:uri-host uri))

(defun given? (name headers) (assoc name headers :test #'string-equal))

(defun request-fields (headers accept-encoding)
  (append (and accept-encoding (list (cons "Accept-Encoding" accept-encoding)))
          headers))

(defmacro quietly (&body body)
  "BODY without what Drakma and Chunga warn about the response."
  `(handler-bind ((drakma:drakma-warning #'muffle-warning)
                  (chunga:chunga-warning #'muffle-warning))
     ,@body))

(defun client-exchange! (hop request descriptor tls headers accept-encoding check-length)
  "Send the request for REQUEST, a URI of puri's, and receive the response into HOP."
  (let* ((guard (make-instance 'guard :hop hop :descriptor descriptor :tls tls :gives-up? nil))
         (drakma:*no-proxy-domains* '())
         (body (quietly
                 (drakma:http-request
                  request
                  :stream (flexi-streams:make-flexi-stream (chunga:make-chunked-stream guard)
                                                           :external-format :latin-1)
                  :redirect (if (spoiled? :follow) 5 nil)
                  :proxy nil :cookie-jar nil :close t
                  :want-stream t :decode-content nil :force-binary t
                  :user-agent (if (given? "User-Agent" headers) nil *agent*)
                  :accept (if (given? "Accept" headers) nil "*/*")
                  :additional-headers (request-fields headers accept-encoding)))))
    (setf (guard-phase guard) :body)
    (let* ((fields (reverse (hop-headers hop)))
           (framing (body-framing hop fields (hop-head-status hop)))
           (length (and (integerp framing) framing))
           (codings (and accept-encoding (codings-of fields)))
           (octets (and (streamp body) (flexi-streams:flexi-stream-stream body))))
      (funcall check-length length)
      (cond ((or (eq :none framing) (eql 0 length)) nil)
            (codings (receive-inflated! hop octets guard length codings))
            (t (receive-identity! hop octets guard length))))))

(defun use-proxy! (url)
  "Make the proxy at URL Drakma's default for this process, as a caller might."
  (let ((uri (puri:parse-uri url)))
    (setf drakma:*default-http-proxy* (list (puri:uri-host uri) (puri:uri-port uri)))))

;;; The client with none of the adapter

(defun alone-url (url port)
  "URL with PORT: :REAL-HOST takes the port from the URL."
  (let ((uri (puri:parse-uri url)))
    (setf (puri:uri-port uri) port)
    uri))

(defun client-alone (url &key address port limit deadline ca-file accept-encoding)
  "What Drakma does by itself when it is asked as its manual says. No address: it
looks the host up. The caller reads the stream as far as LIMIT and one octet more."
  (handler-case
      (multiple-value-bind (body status headers uri stream)
          (drakma:http-request (if address (alone-url url port) url)
                               :real-host address
                               :redirect (if (spoiled? :follow) 5 nil)
                               :connection-timeout deadline
                               :verify :required :ca-file (and ca-file (namestring ca-file))
                               :user-agent *agent* :want-stream t :force-binary t
                               :decode-content (and accept-encoding t)
                               :additional-headers (request-fields '() accept-encoding))
        (declare (ignore uri))
        (unwind-protect
             (read-alone body status
                         (mapcar (lambda (field)
                                   (cons (string-downcase (string (car field))) (cdr field)))
                                 headers)
                         limit)
          (close stream :abort t)))
    (error (condition) (alone-failure condition))))
