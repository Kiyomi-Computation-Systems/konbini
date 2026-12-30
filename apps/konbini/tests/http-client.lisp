;;;; A raw-socket HTTP client for the listener's tests (Phase 1 plan, decision
;;;; 15: SBCL's sb-bsd-sockets, no client library). It sends the bytes a test
;;;; gives it, which a client library would not: half a header, two requests
;;;; on one connection, nothing at all.

(in-package #:konbini.app.tests)

(defstruct (hc-client (:constructor %make-hc-client (socket)) (:copier nil))
  "An open connection of the test client."
  socket
  (closed? nil))

(defun %hc-new-socket (&optional (host "127.0.0.1"))
  (make-instance (if (find #\: host)
                     'sb-bsd-sockets:inet6-socket
                     'sb-bsd-sockets:inet-socket)
                 :type :stream :protocol :tcp))

(defun %hc-address (host)
  (if (find #\: host)
      (sb-bsd-sockets:make-inet6-address host)
      (sb-bsd-sockets:make-inet-address host)))

(defun hc-free-port ()
  "A TCP port on 127.0.0.1 that was free a moment ago: bind port 0, read the
port, close."
  (let ((socket (%hc-new-socket)))
    (unwind-protect
         (progn
           (setf (sb-bsd-sockets:sockopt-reuse-address socket) t)
           (sb-bsd-sockets:socket-bind socket (%hc-address "127.0.0.1") 0)
           (nth-value 1 (sb-bsd-sockets:socket-name socket)))
      (sb-bsd-sockets:socket-close socket))))

(defun hc-open (port &key (host "127.0.0.1"))
  "A connected client for HOST and PORT. Signals an ERROR when the connection
is refused."
  (let ((socket (%hc-new-socket host))
        (connected? nil))
    (unwind-protect
         (progn
           (sb-bsd-sockets:socket-connect socket (%hc-address host) port)
           (setf connected? t)
           (%make-hc-client socket))
      (unless connected?
        (sb-bsd-sockets:socket-close socket)))))

(defun hc-send (client text)
  "Write TEXT to CLIENT: a string as UTF-8, or a vector of octets as they are.
The test writes CR LF itself."
  (check-type text (or string (vector (unsigned-byte 8))))
  (let ((octets (if (stringp text)
                    (sb-ext:string-to-octets text :external-format :utf-8)
                    text)))
    (serapeum:nlet send ((start 0))
      (when (< start (length octets))
        (let ((sent (sb-bsd-sockets:socket-send (hc-client-socket client)
                                                (subseq octets start) nil)))
          (send (+ start sent))))))
  (values))

(defun %hc-concatenate (chunks)
  "The octet vector of CHUNKS, a list of octet vectors in reverse order."
  (let* ((ordered (reverse chunks))
         (result (make-array (reduce #'+ ordered :key #'length)
                             :element-type '(unsigned-byte 8))))
    (serapeum:nlet copy ((remaining ordered) (position 0))
      (when remaining
        (replace result (first remaining) :start1 position)
        (copy (rest remaining) (+ position (length (first remaining))))))
    result))

(defun %hc-decode (octets)
  (sb-ext:octets-to-string octets :external-format '(:utf-8 :replacement #\?)))

(defun hc-read-all (client &key (timeout 5))
  "Everything CLIENT receives until the peer closes or TIMEOUT seconds pass,
as a string, and :CLOSED or :TIMEOUT."
  (let* ((socket (hc-client-socket client))
         (descriptor (sb-bsd-sockets:socket-file-descriptor socket))
         (deadline (+ (get-internal-real-time)
                      (round (* timeout internal-time-units-per-second))))
         (buffer (make-array 4096 :element-type '(unsigned-byte 8))))
    (serapeum:nlet receive ((chunks '()))
      (let ((remaining (/ (- deadline (get-internal-real-time))
                          internal-time-units-per-second)))
        (flet ((done (reason) (values (%hc-decode (%hc-concatenate chunks)) reason)))
          (cond ((<= remaining 0) (done :timeout))
                ((not (sb-sys:wait-until-fd-usable descriptor :input remaining))
                 (done :timeout))
                (t
                 (let ((count (handler-case
                                  (nth-value 1 (sb-bsd-sockets:socket-receive
                                                socket buffer nil))
                                (error () 0))))
                   (if (zerop count)
                       (done :closed)
                       (receive (cons (subseq buffer 0 count) chunks)))))))))))

(defun hc-close (client)
  "Close CLIENT. Safe to call twice."
  (unless (hc-client-closed? client)
    (setf (hc-client-closed? client) t)
    (sb-bsd-sockets:socket-close (hc-client-socket client)))
  (values))

(defun hc-reset (client)
  "Close CLIENT with a reset in place of an orderly end: SO_LINGER of no
seconds (Linux: SOL_SOCKET 1, SO_LINGER 13)."
  (unless (hc-client-closed? client)
    (sb-alien:with-alien ((linger (sb-alien:array sb-alien:int 2)))
      (setf (sb-alien:deref linger 0) 1
            (sb-alien:deref linger 1) 0)
      (sb-alien:alien-funcall
       (sb-alien:extern-alien "setsockopt" (function sb-alien:int sb-alien:int sb-alien:int
                                                     sb-alien:int (* t) sb-alien:int))
       (sb-bsd-sockets:socket-file-descriptor (hc-client-socket client))
       1 13 (sb-alien:addr (sb-alien:deref linger 0)) 8))
    (hc-close client))
  (values))

(defun hc-exchange (port text &key (timeout 5))
  "Open, send TEXT, read everything, close. The two values of HC-READ-ALL;
\"\" and :REFUSED when the connection is refused."
  (let ((client (handler-case (hc-open port)
                  (error () nil))))
    (if (null client)
        (values "" :refused)
        (unwind-protect
             (progn (hc-send client text)
                    (hc-read-all client :timeout timeout))
          (hc-close client)))))

(defun hc-request-text (method path)
  "The bytes of a request for PATH with METHOD (a keyword or string), as a
string, for tests that send it in parts."
  (format nil "~A ~A HTTP/1.1~C~CHost: 127.0.0.1~C~C~C~C"
          method path #\Return #\Linefeed #\Return #\Linefeed
          #\Return #\Linefeed))

(defun %hc-split-lines (text)
  "TEXT split at CR LF."
  (let ((separator (format nil "~C~C" #\Return #\Linefeed)))
    (serapeum:nlet split ((start 0) (lines '()))
      (let ((end (search separator text :start2 start)))
        (if end
            (split (+ end 2) (cons (subseq text start end) lines))
            (nreverse (cons (subseq text start) lines)))))))

(defun %hc-parse-header (line)
  (let ((colon (position #\: line)))
    (when colon
      (cons (string-downcase (string-trim " " (subseq line 0 colon)))
            (string-trim " " (subseq line (1+ colon)))))))

(defun %hc-unchunk (octets)
  "OCTETS with chunked transfer encoding undone. A truncated body gives what
arrived."
  (let ((crlf (map 'vector #'char-code (list #\Return #\Linefeed))))
    (serapeum:nlet next ((position 0) (chunks '()))
      (let ((line-end (search crlf octets :start2 position)))
        (if (null line-end)
            (%hc-concatenate chunks)
            (let* ((size-text (sb-ext:octets-to-string octets :start position
                                                              :end line-end
                                                              :external-format :latin-1))
                   (size (parse-integer size-text :radix 16 :junk-allowed t))
                   (start (+ line-end 2)))
              (cond ((or (null size) (zerop size)) (%hc-concatenate chunks))
                    (t (let ((end (min (length octets) (+ start size))))
                         (next (+ end 2) (cons (subseq octets start end) chunks)))))))))))

(defun hc-parse-response (text)
  "The status of the response in TEXT as an integer, its headers as an alist
of (lowercase-name . value), and its body as a string with chunked transfer
encoding undone: three values. NIL when TEXT holds no status line."
  (let* ((separator (format nil "~C~C~C~C" #\Return #\Linefeed #\Return #\Linefeed))
         (head-end (search separator text))
         (head (subseq text 0 head-end))
         (lines (%hc-split-lines head))
         (status-line (first lines))
         (status (and (> (length status-line) 12)
                      (string= "HTTP/" status-line :end2 5)
                      (parse-integer status-line :start 9 :end 12 :junk-allowed t))))
    (when status
      (let* ((headers (remove nil (mapcar #'%hc-parse-header (rest lines))))
             (body (if head-end (subseq text (+ head-end 4)) ""))
             (chunked? (search "chunked" (or (cdr (assoc "transfer-encoding" headers
                                                          :test #'string=))
                                             ""))))
        (values status headers
                (if chunked?
                    (%hc-decode (%hc-unchunk (sb-ext:string-to-octets
                                              body :external-format :utf-8)))
                    body))))))

(defun hc-get (port path &key (timeout 5))
  "GET PATH from PORT over a fresh connection: the three values of
HC-PARSE-RESPONSE."
  (hc-parse-response (hc-exchange port (hc-request-text :get path)
                                  :timeout timeout)))

(defun st-with-origin (pairs)
  "PAIRS, (NAME . VALUE) of environment variables, with the public origin that
every configuration needs unless PAIRS gives one."
  (if (assoc "KONBINI_APPLICATION_PUBLIC_ORIGIN" pairs :test #'string=)
      pairs
      (cons '("KONBINI_APPLICATION_PUBLIC_ORIGIN" . "https://konbini.example") pairs)))

(defun st-entries (entries)
  "ENTRIES, \"NAME=VALUE\" strings of an environment, with the public origin
unless ENTRIES gives one."
  (if (some (lambda (entry)
              (alexandria:starts-with-subseq "KONBINI_APPLICATION_PUBLIC_ORIGIN=" entry))
            entries)
      entries
      (cons "KONBINI_APPLICATION_PUBLIC_ORIGIN=https://konbini.example" entries)))

(defun st-assemble-profile-configuration (profile &key reader resolver)
  "ASSEMBLE-PROFILE-CONFIGURATION with ST-WITH-ORIGIN around what READER
gives: for the tests that are about something else."
  (assemble-profile-configuration profile
                                  :reader (lambda () (st-with-origin (funcall reader)))
                                  :resolver resolver))

(defun st-allowing-insecure (pairs)
  "PAIRS, (KEY . TEXT) of configuration, with plain HTTP allowed unless PAIRS
says otherwise: the tests that are about something else send no forwarded
headers, and the default refuses every /api/v1 request without them."
  (if (assoc "application.transport.allow-insecure" pairs :test #'string=)
      pairs
      (cons '("application.transport.allow-insecure" . "true") pairs)))

(defun st-without-insecure-warning (pairs on-event)
  "ON-EVENT, a function or NIL, but deaf to the start's warning that plain
HTTP is allowed when it was ST-ALLOWING-INSECURE that allowed it: the tests
that list every event of a start are about something else."
  (if (or (null on-event)
          (assoc "application.transport.allow-insecure" pairs :test #'string=))
      on-event
      (lambda (level code &rest fields)
        (unless (string= code "insecure_transport_allowed")
          (apply on-event level code fields)))))

;;; The Origin a browser of the tests' configuration sends (ST-WITH-ORIGIN): an
;;; unsafe request of a session needs it (Phase 3 plan, WP9).

(alexandria:define-constant +st-origin+ "https://konbini.example" :test #'string=)

;;; The fixture authenticator (ADR 0004: "Tests may use a fixture constructor").
;;; It is test code: no build profile holds it.

(defvar *st-contexts* '()
  "The request contexts the fixture authenticator made, newest first. Set, not
bound: it runs on the listener's request threads.")

(defun st-bearer (subject-id &key admin?)
  "The Authorization value the fixture authenticator takes for SUBJECT-ID: an
API token, with the permission :ADMIN when ADMIN?."
  (concatenate 'string "Bearer " (if admin? "admin:" "") subject-id))

(defun st-cookie (subject-id &key admin?)
  "The Cookie value the fixture authenticator takes for a session of SUBJECT-ID,
with the permission :ADMIN when ADMIN?."
  (concatenate 'string "__Host-konbini_session=" (if admin? "admin:" "") subject-id))

(defun %st-credential (headers)
  "Two values: the kind of principal the credential in HEADERS is of, and its
text; or NIL. An Authorization comes before a Cookie."
  (flet ((after (name prefix)
           (let ((value (cdr (assoc name headers :test #'string=))))
             (and value
                  (alexandria:starts-with-subseq prefix value)
                  (subseq value (length prefix))))))
    (let ((token (after "authorization" "Bearer ")))
      (if token
          (values :api-token token)
          (let ((session (after "cookie" "__Host-konbini_session=")))
            (and session (values :session session)))))))

(defun st-authenticate (route head request)
  "An authenticator for tests: it takes the values of ST-BEARER and ST-COOKIE.
The context carries the request's own identifier."
  (declare (ignore route head))
  (multiple-value-bind (kind text) (%st-credential (getf request :headers))
    (if kind
        (let* ((admin? (alexandria:starts-with-subseq "admin:" text))
               (context (fixture-request-context
                         :subject-id (if admin? (subseq text (length "admin:")) text)
                         :principal-kind kind
                         :permissions (if admin? '(:admin) '())
                         :request-id (getf request :request-id))))
          (sb-ext:atomic-push context (symbol-value '*st-contexts*))
          (values :pass context))
        (values :refuse (konbini.lib.http:make-refusal "unauthorized")))))
