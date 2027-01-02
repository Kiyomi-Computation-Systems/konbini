;;;; FETCH-ONE-HOP on Dexador. lisp-hop.lisp, loaded here, holds what this adapter and
;;;; Drakma's share. SPIKE_DEXADOR=predecessor loads the version the predecessor
;;;; pinned, in place of the current one.
;;;;
;;;; Ways to choose the address, looked for in the source: there is no argument for
;;;; an address, a resolver or a socket. :STREAM, a stream that is already connected, is
;;;; the only one. Dexador then writes the request there, does no TLS and sets no time
;;;; limit. An address in the URL with a Host field of one's own serves plain HTTP
;;;; only: the name for SNI and for the certificate comes from the URL.
;;;;
;;;; :STREAM has a trap. On an error before the head of the response is read, other
;;;; than a timeout, Dexador closes the stream it was given, looks the host of the URL
;;;; up, connects there, and sends the request again. So no error of the connection
;;;; may reach it; and when an error is its own (a head it cannot parse), it closes the
;;;; stream before it connects, and that close is where the adapter ends the hop.
;;;;
;;;; Each rule, and who keeps it:
;;;;
;;;;   the chosen address        adapter, over a supported interface (:STREAM)
;;;;   no second connection      adapter, over a supported interface (the stream's CLOSE)
;;;;   the address compared      adapter, over a supported interface
;;;;   the name for SNI and for  adapter, over a supported interface (cl+ssl). Alone Dexador
;;;;   the certificate           does it, and verifies
;;;;   the alternative names     adapter, over a supported interface (OpenSSL through
;;;;   decide                    CFFI): cl+ssl takes the common name as well
;;;;   the deadline              adapter, over a supported interface (SBCL's deadlines)
;;;;   cancellation              adapter, over a supported interface
;;;;   a body ended by close     the client's own
;;;;   chunks                    the client's own (Chunga), but for the size of a chunk and
;;;;                             its extensions: adapter
;;;;   Content-Length            the client's own in the current version; in the
;;;;                             predecessor's a short body passes, so the adapter counts
;;;;   the limit, and after      adapter: it reads the client's stream (:WANT-STREAM) in
;;;;   inflating                 pieces. Dexador inflates, in pieces, when Content-Encoding is
;;;;                             exactly gzip or deflate
;;;;   the caps on the wire,     adapter, over a supported interface
;;;;   heads and trailers
;;;;   a coding not asked for    adapter. Dexador decodes what it can, asked or not
;;;;   a body as it was sent     adapter: Dexador cannot be told not to inflate, so the
;;;;                             Content-Encoding line is kept from it
;;;;   no redirect               the client's own (:MAX-REDIRECTS 0)
;;;;   refused schemes           adapter: Dexador has no such check
;;;;   userinfo refused          adapter: Dexador drops it and goes on
;;;;   no proxy                  adapter: the connection is made. :PROXY NIL is given too,
;;;;                             and is enough for Dexador alone
;;;;   interim responses         adapter: Dexador takes the first for the response
;;;;   every header field        the client's own, without their order, but for a field whose
;;;;                             name is no token: Dexador refuses the whole response, so
;;;;                             it is not shown such a field: adapter
;;;;
;;;; No rule was found that needs a change to Dexador.
;;;;
;;;; Spike code: read it, never reuse it (spikes/README.org).

(in-package #:fetch-client)

(defparameter *predecessor?* (equal "predecessor" (uiop:getenv "SPIKE_DEXADOR")))

(load-client! "dexador" "dexador" '("dexador" "cl-cookie" "trivial-mimes" "chipz")
              :instead (and *predecessor?* '(("dexador" . "dexador-predecessor"))))
(load (merge-pathnames "lisp-hop.lisp" *spike-directory*))

(defparameter *agent* "konbini-spike"
  "Dexador's own names the kernel's version.")

(defun client-parse-url (url) (quri:uri url))
(defun client-url-scheme (uri) (quri:uri-scheme uri))
(defun client-url-host (uri) (quri:uri-host uri))

(defun given? (name headers) (assoc name headers :test #'string-equal))

(defun request-fields (headers accept-encoding)
  (append (and accept-encoding (list (cons "Accept-Encoding" accept-encoding)))
          (and (not (given? "User-Agent" headers)) (list (cons "User-Agent" *agent*)))
          headers))

(defun client-inflates? (fields)
  "True when Dexador decodes the body by itself: one field, and one of two texts."
  (let ((values (field-values fields "content-encoding")))
    (and (null (rest values)) (member (first values) '("gzip" "deflate") :test #'equal) t)))

(defmacro returning-every-status (&body body)
  "BODY, a call of Dexador, with a status of 400 and above returned like any other."
  `(handler-bind ((dexador:http-request-failed #'dexador:ignore-and-continue)
                  (chunga:chunga-warning #'muffle-warning))
     ,@body))

(defun client-exchange! (hop request descriptor tls headers accept-encoding check-length)
  "Send the request for REQUEST, a URI of quri's, and receive the response into HOP."
  (let* ((hidden? (lambda (fields)
                    (or (null accept-encoding) (not (client-inflates? fields)))))
         (guard (make-instance 'guard :hop hop :descriptor descriptor :tls tls
                                      :gives-up? (not (spoiled? :reconnects)) :hidden hidden? :strict-names? t))
         (body (returning-every-status
                 (dexador:request request
                                  :stream guard :method :get
                                  :headers (request-fields headers accept-encoding)
                                  :max-redirects (if (spoiled? :follow) 5 0)
                                  :keep-alive nil :use-connection-pool nil
                                  :proxy nil :insecure nil :cookie-jar nil
                                  :connect-timeout nil :read-timeout nil
                                  :want-stream t :force-binary t :verbose nil))))
    (setf (guard-phase guard) :body)
    (let* ((fields (reverse (hop-headers hop)))
           (framing (body-framing hop fields (hop-head-status hop)))
           (length (and (integerp framing) framing))
           (codings (and accept-encoding (codings-of fields))))
      (funcall check-length length)
      (cond ((or (eq :none framing) (eql 0 length)) nil)
            ((and codings (client-inflates? fields)) (receive-client-inflated! hop body))
            (codings (receive-inflated! hop body guard length codings))
            (t (receive-identity! hop body guard length))))))

(defun receive-client-inflated! (hop body)
  "Read what Dexador inflates, a piece at a time."
  (let ((piece (make-array 16384 :element-type '(unsigned-byte 8))))
    (serapeum:nlet next ()
      (let ((count (read-sequence piece body)))
        (when (plusp count)
          (take-octets! hop piece count)
          (next))))))

(defun use-proxy! (url)
  "Make the proxy at URL Dexador's default, as HTTP_PROXY does when it is loaded."
  (setf dexador:*default-proxy* url))

;;; The client with none of the adapter

(defun client-alone (url &key address port limit deadline ca-file accept-encoding)
  "What Dexador does by itself when it is asked as its manual says. ADDRESS and PORT
have nowhere to go: it connects to the host and the port of the URL. The caller reads
the stream as far as LIMIT and one octet more."
  (declare (ignore address port))
  (handler-case
      (multiple-value-bind (body status headers)
          (returning-every-status
            (apply #'dexador:request url
                   :method :get :headers (request-fields '() accept-encoding)
                   :max-redirects (if (spoiled? :follow) 5 0)
                   :keep-alive nil :use-connection-pool nil
                   :connect-timeout deadline :read-timeout deadline
                   :insecure nil :ca-path ca-file :want-stream t :force-binary t
                   (and (not (spoiled? :proxy)) '(:proxy nil))))
        (unwind-protect
             (read-alone body status
                         (mapcar (lambda (field) (cons (car field) (princ-to-string (cdr field))))
                                 (alexandria:hash-table-alist headers))
                         limit)
          (close body :abort t)))
    (error (condition) (alone-failure condition))))
