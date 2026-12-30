;;;; The stages, wired (Phase 2, WP14): the gate's Problem, the transport
;;;; stage, the body limit, the authenticator and the rate limiter, through
;;;; HANDLE-REQUEST! and, where the wire matters, the listener.

(in-package #:konbini.app.tests)

;;; The gate's refusal is a Problem (ADR 0007 AC 43; ADR 0003, "Request limits")

(defun st-check-unavailable (response)
  "Check that RESPONSE is the Problem service_unavailable with Retry-After 1
and one request identifier in header and body."
  (is = 503 (first response))
  (is equal "application/problem+json" (dp-header response :content-type))
  (is equal "1" (dp-header response :retry-after))
  (is equal "no-store" (dp-header response :cache-control))
  (is equal "service_unavailable" (bd-member (third response) "code"))
  (let ((identifier (dp-header response :x-request-id)))
    (true (konbini.lib.uuidv7:uuidv7? (or identifier "")))
    (is equal identifier (bd-member (third response) "request_id"))))

(define-test stages-a-full-gate-answers-a-problem-with-the-request-identifier
  ;; The starting test of WP14.
  (let* ((application (dp-application '("application.request.max-in-flight" . "1")))
         (service (dp-start! application))
         (threads (dp-hold-and-wait application 1)))
    (unwind-protect
         (progn
           (st-check-unavailable (handle-request! application :get "/api/v1/held/ok"))
           ;; CD-21: a refused request is not counted
           (is = 1 (application-in-flight application))
           (dotimes (index 3)
             (handle-request! application :get "/api/v1/held/ok"))
           (is = 1 (application-in-flight application)))
      (dp-release! service)
      (mapc #'fk-join threads)
      (stop-application! application))
    (is = 0 (application-in-flight application))))

(define-test stages-before-the-gate-exists-the-refusal-is-the-same-problem
  (let ((application (dp-application)))
    (st-check-unavailable (handle-request! application :get "/api/v1/held/ok"))
    (st-check-unavailable (handle-request! application :get "/api"))))

;;; Stage B: the transport rules (ADR 0014)

(defun st-get (application &key (path "/api/v1/held/ok") (method :get) headers
                                (peer "127.0.0.1"))
  "One request to APPLICATION from the address PEER."
  (handle-request! application method path :headers headers :peer-address peer))

(defun st-secure-application (&rest pairs)
  "An application of DP-PROFILE that refuses plain HTTP, the default."
  (apply #'dp-application (cons "application.transport.allow-insecure" "false") pairs))

(define-test stages-plain-http-is-403-insecure-transport-under-api-v1
  (let* ((application (st-secure-application))
         (service (dp-start! application)))
    (let ((response (st-get application)))
      (is equal '(403 "insecure_transport") (dp-summary response))
      (is equal (dp-header response :x-request-id) (bd-member (third response) "request_id")))
    ;; a forwarded protocol from a peer that is not trusted counts for nothing
    (is = 403 (first (st-get application :headers '(("x-forwarded-proto" . "https")))))
    ;; the refusal comes before the route: an unknown path is 403 too
    (is = 403 (first (st-get application :path "/api/v1/held/nothing")))
    ;; outside /api/v1 nothing is refused
    (is = 404 (first (st-get application :path "/api/nowhere")))
    (is = 200 (first (st-get application :path "/health")))
    (is = 0 (dp-service-calls service))
    (is = 0 (application-in-flight application))
    (stop-application! application)))

(define-test stages-a-trusted-proxy-names-the-client-and-the-scheme
  (let* ((application (st-secure-application
                       '("application.proxy.trusted-addresses" . "10.0.0.0/8, 127.0.0.1")))
         (service (dp-start! application)))
    (is = 200 (first (st-get application
                             :headers '(("x-forwarded-for" . "203.0.113.9")
                                        ("x-forwarded-proto" . "https")))))
    ;; the lines of a repeated header are one value
    (is = 200 (first (st-get application
                             :headers '(("x-forwarded-for" . "203.0.113.9")
                                        ("x-forwarded-for" . "10.1.2.3")
                                        ("x-forwarded-proto" . "https")))))
    (is equal '(400 "malformed_request")
        (dp-summary (st-get application :headers '(("x-forwarded-proto" . "https")))))
    (is equal '(403 "insecure_transport")
        (dp-summary (st-get application :headers '(("x-forwarded-for" . "203.0.113.9")
                                                   ("x-forwarded-proto" . "http")))))
    (is = 2 (dp-service-calls service))
    (stop-application! application)))

(define-test stages-the-gate-refuses-before-the-transport-rules
  (let* ((application (st-secure-application
                       '("application.request.max-in-flight" . "1")
                       '("application.proxy.trusted-addresses" . "127.0.0.1")))
         (service (dp-start! application))
         (thread (dp-safe-thread
                  (lambda ()
                    (st-get application :path "/api/v1/held/hold"
                                        :headers '(("x-forwarded-for" . "203.0.113.9")
                                                   ("x-forwarded-proto" . "https"))))
                  "st holder")))
    (unwind-protect
         (progn
           (true (dp-wait-until (lambda () (= 1 (application-in-flight application)))))
           (st-check-unavailable (st-get application)))
      (dp-release! service)
      (fk-join thread)
      (stop-application! application))))

;;; Stage B: the body limit and framing (ADR 0003, "Request limits")

(defvar *st-bodies* '()
  "The values the validate stage of an operation of ST was given, newest first.
Set, not bound: the stages run on the listener's request threads.")

(defun st-remember (context request body)
  (declare (ignore context request))
  (sb-ext:atomic-push body (symbol-value '*st-bodies*))
  (values :pass body))

(defun st-operation (id method template &rest keys)
  (apply #'bd-operation id method template :capability "st" keys))

(defun st-operations ()
  (list (st-operation "submit" :post "/submit" :kind :non-json :body :json
                      :validate #'st-remember :handler (bd-text "submitted"))
        (st-operation "private" :post "/private" :kind :non-json :body :json
                      :authentication :required
                      :validate #'st-remember :handler (bd-text "private"))
        (st-operation "plain" :post "/plain" :kind :non-json :handler (bd-text "plain"))
        (st-operation "nothing" :get "/nothing" :kind :non-json
                      :handler (bd-answer (list 204 '() nil)))
        (st-operation "unchanged" :get "/unchanged" :kind :non-json
                      :handler (bd-answer (list 304 '() nil)))))

(defun st-profile (&optional (operations #'st-operations))
  (make-profile
   :id :st
   :services (list (make-service-spec
                    :id :st :required? t :default-enabled? t
                    :constructor (lambda (&rest arguments &key &allow-other-keys)
                                   (apply #'dp-make-service arguments))
                    :capabilities (list (make-test-capability
                                         :id :st :default-mount "/api/v1/st"
                                         :manifest (lambda ()
                                                     (list :operations
                                                           (funcall operations)))))))))

(defmacro st-with ((port world application &rest arguments) &body body)
  "BD-WITH for the profile of ST, with a body limit of 2048."
  `(bd-with (,port ,world ,application :profile (st-profile)
                                       :pairs '(("application.request.max-body-bytes" . "2048"))
                                       ,@arguments)
     (setf *st-bodies* '())
     ,@body))

(defun st-octets (text)
  (sb-ext:string-to-octets text :external-format :utf-8))

(defun st-json-of-length (length)
  "A JSON string literal of LENGTH octets."
  (format nil "\"~A\"" (make-string (- length 2) :initial-element #\a)))

(defun st-post (port path &rest header-lines-and-body)
  "POST to PATH: HEADER-LINES-AND-BODY is a list of header lines and, last, the
text that follows the head. The three values of HC-PARSE-RESPONSE."
  (let ((lines (butlast header-lines-and-body))
        (body (car (last header-lines-and-body))))
    (bd-send port (concatenate
                   'string
                   (apply #'bd-lines (format nil "POST ~A HTTP/1.1" path) "Host: h" lines)
                   body)
             :timeout 8)))

(defun st-chunk (text)
  "TEXT as one chunk of the chunked coding."
  (format nil "~X~C~C~A~C~C" (length (st-octets text)) #\Return #\Linefeed text
          #\Return #\Linefeed))

(defun st-last-chunk ()
  (format nil "0~C~C~C~C" #\Return #\Linefeed #\Return #\Linefeed))

(defun st-post-chunked (port path chunks &key (type "application/json"))
  (st-post port path (format nil "Content-Type: ~A" type) "Transfer-Encoding: chunked" chunks))

(defun st-application-with-null-listener (&rest pairs)
  "A fresh application of ST over the listen function that binds nothing."
  (let ((profile (st-profile)))
    (make-application
     profile (st-assemble-profile-configuration
              profile
              :reader (lambda ()
                        (mapcar (lambda (pair)
                                  (cons (konbini.lib.config:environment-name (car pair))
                                        (cdr pair)))
                                (st-allowing-insecure pairs))))
     :listen-function (dp-null-listen-function))))

(define-test stages-a-declared-length-over-the-limit-is-413-before-the-body-is-read
  (let* ((application (st-application-with-null-listener
                       '("application.request.max-body-bytes" . "1024")))
         (reads (list 0))
         (body (st-octets (st-json-of-length 1024))))
    (flet ((post (length)
             (let ((chunks (list body)))
               (handle-request! application :post "/api/v1/st/submit"
                                :headers (list (cons "content-type" "application/json")
                                               (cons "content-length"
                                                     (format nil "~D" length)))
                                :peer-address "127.0.0.1"
                                :read-chunk (lambda ()
                                              (incf (first reads))
                                              (pop chunks))))))
      (is eq :running (start-application! application))
      (setf *st-bodies* '())
      (is equal '(413 "payload_too_large") (dp-summary (post 1025)))
      (is = 0 (first reads) "nothing was read")
      (is = 200 (first (post 1024)) "the limit itself passes")
      (is = 1 (length *st-bodies*))
      (is = 1022 (length (first *st-bodies*)))
      (stop-application! application))))

(define-test stages-the-body-limit-is-the-configured-one-over-the-listener
  (st-with (port world application)
    (flet ((post (length)
             (st-post port "/api/v1/st/submit" "Content-Type: application/json"
                      (format nil "Content-Length: ~D" length) (st-json-of-length length))))
      (is eql 200 (post 2048))
      (is = 2046 (length (first *st-bodies*)))
      (is eql 413 (post 2049))
      ;; a declared length over the limit is answered with no body sent
      (multiple-value-bind (seconds values)
          (ls-seconds (lambda ()
                        (st-post port "/api/v1/st/submit" "Content-Type: application/json"
                                 "Content-Length: 100000000" "")))
        (true (< seconds 1.5) "took ~As" seconds)
        (is eql 413 (first values))))))

(define-test stages-a-chunked-body-is-read-whole-within-the-limit
  (st-with (port world application)
    (is eql 200 (st-post-chunked port "/api/v1/st/submit"
                                 (concatenate 'string (st-chunk "{\"a\":") (st-chunk "[1,2]}")
                                              (st-last-chunk))))
    (is equal '(1 2) (coerce (konbini.lib.json:json-object-get (first *st-bodies*) "a") 'list))
    ;; a chunk extension and a trailer are read over
    (is eql 200 (st-post-chunked
                 port "/api/v1/st/submit"
                 (format nil "2;name=value~C~C{}~C~C0~C~CX-Trailer: t~C~C~C~C"
                         #\Return #\Linefeed #\Return #\Linefeed #\Return #\Linefeed
                         #\Return #\Linefeed #\Return #\Linefeed)))))

(define-test stages-a-chunked-body-over-the-limit-is-refused-while-streaming
  ;; The body never ends: no last chunk is sent. An answer that waits for the
  ;; end, or for a whole announced chunk, comes after the read timeout.
  (st-with (port world application)
    (let ((several (format nil "~{~A~}" (make-list 3 :initial-element
                                                   (st-chunk (make-string 900 :initial-element
                                                                          #\a)))))
          ;; one chunk that announces 4 GiB: it may not be allocated
          (giant (format nil "FFFFFFFF~C~C~A" #\Return #\Linefeed
                         (make-string 3000 :initial-element #\a))))
      (dolist (chunks (list several giant))
        (multiple-value-bind (seconds values)
            (ls-seconds (lambda () (st-post-chunked port "/api/v1/st/submit" chunks)))
          (true (< seconds 1.5) "took ~As" seconds)
          (is eql 413 (first values))
          (is equal "payload_too_large" (bd-member (third values) "code"))))
      (is = 0 (length *st-bodies*))
      (is eql 200 (bd-get port "/health")))))

(define-test stages-a-body-that-cannot-be-read-is-a-malformed-request
  (st-with (port world application)
    (flet ((status-of (&rest post)
             (multiple-value-bind (status headers body) (apply #'st-post port post)
               (declare (ignore headers))
               (list status (bd-member body "code")))))
      (dolist (chunks (list (format nil "zz~C~C{}" #\Return #\Linefeed)
                            (format nil "2~C~C{}XX" #\Return #\Linefeed)
                            (format nil "2~C~C{" #\Return #\Linefeed)
                            (format nil "11111111111111111111~C~C" #\Return #\Linefeed)))
        (is equal '(400 "malformed_request")
            (status-of "/api/v1/st/submit" "Content-Type: application/json"
                       "Transfer-Encoding: chunked" chunks)
            chunks))
      ;; a body shorter than it declares: the read times out
      (is equal '(400 "malformed_request")
          (status-of "/api/v1/st/submit" "Content-Type: application/json"
                     "Content-Length: 100" "{}"))
      (is = 0 (length *st-bodies*))
      (is eql 0 (length (bd-events world "request_failed"))))))

;;; Stage 1: the deny-all authenticator (ADR 0018; decision 15)

(defun st-private-post (application &rest headers)
  "POST a JSON body to /private through HANDLE-REQUEST!, with HEADERS besides."
  (let ((chunks (list (st-octets "{}"))))
    (handle-request! application :post "/api/v1/st/private"
                     :headers (append headers '(("content-type" . "application/json")))
                     :peer-address "127.0.0.1"
                     :read-chunk (lambda () (pop chunks)))))

(define-test stages-the-default-authenticator-denies-every-credential
  (let ((application (st-application-with-null-listener)))
    (is eq :running (start-application! application))
    (setf *st-bodies* '())
    (dolist (headers (list '() (list (cons "authorization" (st-bearer +fixture-subject-id+)))))
      (let ((response (apply #'st-private-post application headers)))
        (is equal '(401 "unauthorized") (dp-summary response))
        (is equal "Bearer" (dp-header response :www-authenticate))))
    (is = 0 (length *st-bodies*) "the body was not read")
    ;; no other refusal carries the challenge
    (is eq nil (dp-header (handle-request! application :get "/api/v1/st/nowhere"
                                           :peer-address "127.0.0.1")
                          :www-authenticate))
    (stop-application! application)))

(define-test stages-a-fixture-authenticator-passes-with-the-requests-own-identifier
  (let* ((profile (st-profile))
         (application (make-application
                       profile (st-assemble-profile-configuration
                                profile :reader (lambda ()
                                                  '(("KONBINI_APPLICATION_TRANSPORT_ALLOW_INSECURE"
                                                     . "true"))))
                       :listen-function (dp-null-listen-function)
                       :authenticator #'st-authenticate)))
    (is eq :running (start-application! application))
    (setf *st-contexts* '())
    (let ((response (st-private-post application
                                     (cons "authorization" (st-bearer +fixture-subject-id+)))))
      (is = 200 (first response))
      (is = 1 (length *st-contexts*))
      (is equal (dp-header response :x-request-id) (context-request-id (first *st-contexts*))))
    (is = 401 (first (st-private-post application)))
    (stop-application! application)))

;;; Stage 1: the operation's principal and policy (ADR 0014, "Operations that
;;; require a session"; ADR 0018; Phase 3 plan, WP6)

(defvar *st-seen* '()
  "The request values the authenticator of ST-WATCHING-AUTHENTICATE was given,
newest first.")

(defun st-watching-authenticate (route head request)
  "ST-AUTHENTICATE, which keeps the request value it is given."
  (push request *st-seen*)
  (st-authenticate route head request))

(defun st-guarded-operations ()
  "Operations that refuse some principals: one takes a session only, one an
administrator, one a session or an administrator, and the last needs a session
that is an administrator, an If-Match and a body. ST-GUARDED-PROFILE adds one
of the kind :ADMINISTRATION."
  (flet ((guarded (id method &rest keys)
           (apply #'st-operation id method (concatenate 'string "/" id)
                  :kind :non-json :authentication :required
                  :handler (bd-text id) keys)))
    (list (guarded "session" :get :principal :session)
          (guarded "admin" :get :policy '(:permission :admin))
          (guarded "either" :get
                   :policy '(:any-of (:session-principal) (:permission :admin)))
          (guarded "change" :put :principal :session :policy '(:permission :admin)
                                 :validator :required :body :json
                                 :validate #'st-remember))))

(defun st-guarded-profile ()
  "ST-PROFILE of ST-GUARDED-OPERATIONS, with the administration capability of one
operation, which takes an administrator."
  (make-profile
   :id :st
   :services
   (list (make-service-spec
          :id :st :required? t :default-enabled? t
          :constructor (lambda (&rest arguments &key &allow-other-keys)
                         (apply #'dp-make-service arguments))
          :capabilities
          (list (make-test-capability
                 :id :st :default-mount "/api/v1/st"
                 :manifest (lambda () (list :operations (st-guarded-operations))))
                (make-test-capability
                 :id :admin :default-mount "/api/v1/admin"
                 :manifest (lambda ()
                             (list :operations
                                   (list (bd-operation
                                          "guarded" :get "/guarded" :capability "admin"
                                          :kind :administration :authentication :required
                                          :policy '(:permission :admin)
                                          :handler (bd-answer
                                                    (list 200 '()
                                                          (konbini.lib.json:json-object)))))))))))))

(defun st-guarded-application (&rest pairs)
  "A started application of ST-GUARDED-PROFILE that ST-WATCHING-AUTHENTICATE
authenticates, with a clock that stands still, so that no rate window ends."
  (let* ((profile (st-guarded-profile))
         (application (make-application
                       profile (st-assemble-profile-configuration
                                profile
                                :reader (lambda ()
                                          (mapcar (lambda (pair)
                                                    (cons (konbini.lib.config:environment-name
                                                           (car pair))
                                                          (cdr pair)))
                                                  (st-allowing-insecure pairs))))
                       :listen-function (dp-null-listen-function)
                       :clock (constantly 5000)
                       :authenticator #'st-watching-authenticate)))
    (is eq :running (start-application! application))
    (setf *st-seen* '() *st-bodies* '() *bd-requests* '())
    application))

(defun st-credential (kind &optional admin?)
  "The header of a principal of KIND, an administrator when ADMIN?."
  (ecase kind
    (:session (cons "cookie" (st-cookie +fixture-subject-id+ :admin? admin?)))
    (:api-token (cons "authorization" (st-bearer +fixture-subject-id+ :admin? admin?)))))

(define-test stages-a-principal-the-operation-does-not-take-is-403-and-no-handler-runs
  (let ((application (st-guarded-application)))
    ;; for a session, a session that is an administrator, a token, a token that is
    ;; a HEAD is held to what its GET is
    (dolist (row '((:get "/st/session" 200 200 403 403) (:get "/st/admin" 403 200 403 200)
                   (:get "/st/either" 200 200 403 200) (:get "/admin/guarded" 403 200 403 200)
                   (:head "/st/session" 200 200 403 403) (:head "/st/admin" 403 200 403 200)))
      (mapc (lambda (credential status)
              (setf *bd-requests* '())
              (let ((response (st-get application
                                      :method (first row)
                                      :path (concatenate 'string "/api/v1" (second row))
                                      :headers (list (apply #'st-credential credential)))))
                (is = status (first response) "~A ~A ~S" (first row) (second row) credential)
                (is = (if (= status 200) 1 0) (length *bd-requests*)
                    "~A ~A ~S: the handler's calls" (first row) (second row) credential)
                (when (= status 403)
                  (is equal '(403 "forbidden") (dp-summary response))
                  (is eq nil (dp-header response :www-authenticate)))))
            '((:session) (:session t) (:api-token) (:api-token t))
            (cddr row)))
    ;; no credential at all is still 401
    (is = 401 (first (st-get application :path "/api/v1/st/session")))
    (is = 0 (application-in-flight application))
    (stop-application! application)))

(defun st-guarded-status (application path credential)
  "The status and the code of a GET of PATH, below /api/v1/st, with CREDENTIAL."
  (dp-summary (st-get application :path (concatenate 'string "/api/v1/st" path)
                                  :headers (list credential))))

(define-test stages-a-refused-principal-over-the-limit-is-403-and-not-429
  "ADR 0018, stage 3 after stage 1; ADR 0003, \"Request limits\"."
  (let ((application (st-guarded-application
                      '("application.rate-limit.requests-per-minute" . "60")))
        (session (st-credential :session)))
    (dotimes (index 60)
      (is = 200 (first (st-guarded-status application "/session" session))))
    ;; the subject's window is full
    (is equal '(429 "rate_limited") (st-guarded-status application "/session" session))
    (is equal '(403 "forbidden") (st-guarded-status application "/admin" session))
    (is equal '(403 "forbidden")
        (st-guarded-status application "/session" (st-credential :api-token)))
    (stop-application! application)))

(define-test stages-a-refused-principal-is-not-counted-against-the-limit
  "ADR 0018: a request that stage 1 refuses is not counted."
  (let ((application (st-guarded-application
                      '("application.rate-limit.requests-per-minute" . "60"))))
    (dotimes (index 70)
      (is equal '(403 "forbidden")
          (st-guarded-status application "/session" (st-credential :api-token))))
    ;; the same subject has its whole window left
    (dotimes (index 60)
      (is = 200 (first (st-guarded-status application "/session" (st-credential :session)))))
    (is equal '(429 "rate_limited")
        (st-guarded-status application "/session" (st-credential :session)))
    (stop-application! application)))

(define-test stages-a-principal-is-refused-before-428-422-and-the-body
  "ADR 0014, \"Where the check runs\"."
  (let ((application (st-guarded-application))
        (reads 0))
    (labels ((change-at (target credential body &rest headers)
               (let ((chunks (list (st-octets body))))
                 (dp-summary
                  (handle-request! application :put target
                                   :headers (list* credential
                                                   '("content-type" . "application/json")
                                                   (cons "origin" +st-origin+) headers)
                                   :peer-address "127.0.0.1"
                                   :read-chunk (lambda () (incf reads) (pop chunks))))))
             (change (&rest arguments)
               (apply #'change-at "/api/v1/st/change" arguments)))
      (let ((tag '("if-match" . "\"t\"")))
        ;; a token, and a session without the permission
        (dolist (credential (list (st-credential :api-token t) (st-credential :session)))
          (is equal '(403 "forbidden") (change credential "{}") "no If-Match")
          (is equal '(403 "forbidden") (change credential "{" tag) "a body that is not JSON")
          (is equal '(403 "forbidden")
              (change-at "/api/v1/st/change?colour=red" credential "{}" tag)
              "an unknown query name"))
        (is = 0 reads "no body was read")
        (is = 0 (length *st-bodies*))
        ;; the same requests of a principal it takes reach those refusals
        (let ((taken (st-credential :session t)))
          (is equal '(428 "precondition_required") (change taken "{}"))
          (is equal '(400 "malformed_request") (change taken "{" tag))
          (is equal '(422 "validation_error")
              (change-at "/api/v1/st/change?colour=red" taken "{}" tag))
          (is equal 200 (first (change taken "{}" tag))))))
    (stop-application! application)))

(define-test stages-the-client-address-decided-by-transport-reaches-the-authenticator
  (flet ((seen (application &rest arguments)
           (setf *st-seen* '() *bd-requests* '())
           (is = 200 (first (apply #'st-get application :path "/api/v1/st/session" arguments)))
           (is = 1 (length *st-seen*))
           (is = 1 (length *bd-requests*))
           (is eq nil (getf (first *bd-requests*) :client-address))
           (is eq nil (getf (first *bd-requests*) :peer-address))
           (getf (first *st-seen*) :client-address)))
    (let ((session (st-credential :session))
          (forwarded '("x-forwarded-for" . "198.51.100.7, 203.0.113.9")))
      ;; no trusted proxy: the peer, whatever it says of another
      (let ((application (st-guarded-application)))
        (is equal "192.0.2.4"
            (seen application :peer "192.0.2.4" :headers (list session forwarded)))
        (stop-application! application))
      ;; behind one: what the proxy saw
      (let ((application (st-guarded-application
                          '("application.proxy.trusted-addresses" . "127.0.0.1"))))
        (is equal "203.0.113.9"
            (seen application :peer "127.0.0.1"
                              :headers (list session forwarded '("x-forwarded-proto" . "https"))))
        (is equal "192.0.2.4"
            (seen application :peer "192.0.2.4" :headers (list session forwarded)))
        (stop-application! application)))))

(defparameter +st-other-subject+ "00000000-0000-7000-8000-0000000000aa")

;;; Stage 1: the rules over the body and the path (ADR 0018, "Request-only
;;; authorization"; ADR 0014, "Operations that require a session"; Phase 3
;;; plan, WP7)

(defun st-ruled-operations ()
  "One operation with ADR 0014's rules for the state of a subject: a token may
not name active, nor name its own subject."
  (list (st-operation "state" :put "/subjects/{subject_id}/state"
                      :kind :non-json :authentication :required :validator :required
                      :body :json :validate #'st-remember :handler (bd-text "state")
                      :facts '(:token-refused-when
                               (((:member-equals "state" "active"))
                                ((:own-subject "subject_id")))))))

(defun st-started-application (operations &rest pairs)
  "A started application of ST-PROFILE of OPERATIONS that
ST-WATCHING-AUTHENTICATE authenticates, with a clock that stands still."
  (let* ((profile (st-profile operations))
         (application (make-application
                       profile (st-assemble-profile-configuration
                                profile
                                :reader (lambda ()
                                          (mapcar (lambda (pair)
                                                    (cons (konbini.lib.config:environment-name
                                                           (car pair))
                                                          (cdr pair)))
                                                  (st-allowing-insecure pairs))))
                       :listen-function (dp-null-listen-function)
                       :clock (constantly 5000)
                       :authenticator #'st-watching-authenticate)))
    (is eq :running (start-application! application))
    (setf *st-seen* '() *st-bodies* '() *bd-requests* '())
    application))

(defun st-sent (application method path body &key headers (type "application/json")
                                               (peer "127.0.0.1"))
  "Send BODY, a string, to PATH below /api/v1/st, with the Origin that a session
needs: two values, the response and
how often the body was read, the end of it not counted."
  (let ((chunks (list (st-octets body)))
        (reads 0))
    (values (handle-request! application method (concatenate 'string "/api/v1/st" path)
                             :headers (list* (cons "content-type" type)
                                             (cons "origin" +st-origin+) headers)
                             :peer-address peer
                             :read-chunk (lambda () (when chunks (incf reads)) (pop chunks)))
            reads)))

(define-test stages-a-token-whose-body-names-a-refused-member-is-403-and-not-428
  ;; The starting test of Phase 3, WP7.
  (let ((application (st-started-application #'st-ruled-operations))
        (path (format nil "/subjects/~A/state" +st-other-subject+)))
    (is equal '(403 "forbidden")
        (dp-summary (st-sent application :put path "{\"state\":\"active\"}"
                             :headers (list (st-credential :api-token)))))
    (is = 0 (length *bd-requests*))
    (stop-application! application)))

(defun st-put-state (application kind subject body &rest keys)
  "PUT the state of SUBJECT as BODY with a credential of KIND: the status or the
list of the status and the code, and how often the body was read. KEYS are
ST-SENT's, its headers added to the credential."
  (multiple-value-bind (response reads)
      (apply #'st-sent application :put (format nil "/subjects/~A/state" subject) body
             :headers (cons (st-credential kind) (getf keys :headers))
             (alexandria:remove-from-plist keys :headers))
    (list (if (= 200 (first response)) 200 (dp-summary response)) reads)))

(define-test stages-the-rules-for-a-token-come-before-428-422-and-the-limit
  (let ((application (st-started-application
                      #'st-ruled-operations
                      '("application.rate-limit.requests-per-minute" . "60")
                      '("application.request.max-body-bytes" . "1024")))
        (tag '(("if-match" . "\"t\"")))
        (active "{\"state\":\"active\"}")
        (disabled "{\"state\":\"disabled\"}"))
    (flet ((answer (expected &rest arguments)
             (is equal expected (apply #'st-put-state application arguments)
                 "~S" arguments)))
      ;; more than the subject's window holds: a refused request is not counted
      (dotimes (index 70)
        (answer '((403 "forbidden") 1) :api-token +st-other-subject+ active))
      (answer '((403 "forbidden") 1) :api-token +st-other-subject+ active :headers tag)
      (answer '((403 "forbidden") 0) :api-token +fixture-subject-id+ disabled)
      (answer '((400 "malformed_request") 1) :api-token +st-other-subject+ "{")
      ;; framing first, with nothing read
      (answer '((415 "unsupported_media_type") 0)
              :api-token +st-other-subject+ active :type "text/plain")
      (answer '((413 "payload_too_large") 0)
              :api-token +st-other-subject+ active :headers '(("content-length" . "1025")))
      (is = 0 (length *st-bodies*))
      (is = 0 (length *bd-requests*))
      ;; what no rule refuses goes on, the body read once
      (answer '((428 "precondition_required") 1) :api-token +st-other-subject+ disabled)
      (answer '(200 1) :api-token +st-other-subject+ disabled :headers tag)
      ;; a session is asked nothing, and its body is not read early
      (answer '((428 "precondition_required") 0) :session +fixture-subject-id+ active)
      (answer '(200 1) :session +fixture-subject-id+ active :headers tag)
      (is = 2 (length *bd-requests*)))
    (stop-application! application)))

;;; The service's budget and the client address (ADR 0018, "Unauthenticated
;;; mutating operations"; ADR 0014; MD-LIF-98)

(defvar *st-admissions* '()
  "The arguments of the budget admissions of ST-BUDGETED-OPERATIONS, newest
first.")

(defvar *st-handled* '()
  "The arguments of its handlers, newest first.")

(defun st-budgeted-operations ()
  "A sign-in whose budget admits every body but one that names \"spent\", and a
change of a signed-in subject whose budget comes after its validation."
  (flet ((operation (id place &rest keys)
           (apply #'st-operation id :post (concatenate 'string "/" id)
                  :kind :non-json :body :json :facts (list :budget place)
                  :stages
                  (list :budget-admission
                        (lambda (&rest arguments)
                          (push arguments *st-admissions*)
                          (if (nth-value 1 (konbini.lib.json:json-object-get
                                            (third arguments) "spent"))
                              (values :refuse (konbini.lib.http:make-refusal
                                               "rate_limited" :retry-after 41))
                              (values :pass :the-ticket)))
                        :budget-release #'identity
                        :handler (lambda (&rest arguments)
                                   (push arguments *st-handled*)
                                   (list 200 '() "")))
                  keys)))
    (list (operation "enter" :after-parse)
          (operation "change" :after-validation :authentication :required))))

(define-test stages-a-spent-budget-is-429-with-retry-after-in-the-answer
  (let ((application (st-started-application #'st-budgeted-operations)))
    (setf *st-admissions* '() *st-handled* '())
    (let ((response (st-sent application :post "/enter" "{\"spent\":1}")))
      (is equal '(429 "rate_limited") (dp-summary response))
      (is equal "41" (dp-header response :retry-after))
      (is equal "no-store" (dp-header response :cache-control)))
    (is = 1 (length *st-admissions*))
    ;; a body that cannot be parsed is 400 and is not counted
    (is equal '(400 "malformed_request") (dp-summary (st-sent application :post "/enter" "{")))
    (is = 1 (length *st-admissions*))
    (is = 0 (length *st-handled*))
    (stop-application! application)))

(define-test stages-a-budget-that-cannot-be-released-is-a-fault-of-its-service
  ;; ADR 0015, "Failing safely": an error of a request is mapped to a Problem by
  ;; the HTTP shell; ADR 0003: 500 is an unexpected server failure. The 422 that
  ;; would hide the lost unit is not answered.
  (bd-with (port world application
            :profile (st-profile
                      (lambda ()
                        (list (st-operation
                               "enter" :post "/enter" :kind :non-json :body :json
                               :facts '(:budget :after-parse)
                               :stages
                               (list :budget-admission (constantly :pass)
                                     :budget-release (lambda (ticket)
                                                       (declare (ignore ticket))
                                                       (error 'fk-error))
                                     :validate (lambda (&rest arguments)
                                                 (declare (ignore arguments))
                                                 (values :refuse
                                                         (konbini.lib.http:outcome-refusal
                                                          :validation-failed)))
                                     :handler (constantly (list 200 '() ""))))))))
    (is equal '(500 "internal_error") (dp-summary (st-sent application :post "/enter" "{}")))
    (let ((events (bd-events world "request_failed")))
      (is = 1 (length events))
      (is equal "st" (bd-field (first events) "service"))
      (true (search "FK-ERROR" (string-upcase (princ-to-string
                                               (bd-field (first events) "condition"))))))))

(defun st-holds? (value text)
  "True when VALUE, a tree of conses, holds a string that holds TEXT."
  (typecase value
    (cons (or (st-holds? (car value) text) (st-holds? (cdr value) text)))
    (string (search text value))
    (t nil)))

(define-test stages-the-address-reaches-the-budget-and-never-the-handler
  (flet ((seen (application path &rest arguments)
           (setf *st-admissions* '() *st-handled* '())
           (is = 200 (first (apply #'st-sent application :post path "{}" arguments)))
           (is = 1 (length *st-admissions*))
           (is = 1 (length *st-handled*))
           (destructuring-bind (context request input ticket) (first *st-handled*)
             (declare (ignore context input))
             (is eq :the-ticket ticket)
             ;; the request value is the admission's own, and holds no address
             (is eq request (second (first *st-admissions*)))
             (dolist (address '("192.0.2.4" "203.0.113.9" "198.51.100.7" "127.0.0.1"))
               (false (st-holds? request address) "the handler was given ~A" address)))
           (fourth (first *st-admissions*))))
    (dolist (case (list (list "/enter" '()) (list "/change" (list (st-credential :session)))))
      (destructuring-bind (path credential) case
        (let ((forwarded (list* '("x-forwarded-for" . "198.51.100.7, 203.0.113.9")
                                '("x-real-ip" . "203.0.113.9")
                                credential)))
          ;; no trusted proxy: the peer, whatever it says of another
          (let ((application (st-started-application #'st-budgeted-operations)))
            (is equal "192.0.2.4" (seen application path :peer "192.0.2.4" :headers forwarded))
            (stop-application! application))
          ;; behind one: what the proxy saw
          (let ((application (st-started-application
                              #'st-budgeted-operations
                              '("application.proxy.trusted-addresses" . "127.0.0.1"))))
            (is equal "203.0.113.9"
                (seen application path :headers (cons '("x-forwarded-proto" . "https")
                                                      forwarded)))
            (is equal "192.0.2.4" (seen application path :peer "192.0.2.4" :headers forwarded))
            (stop-application! application)))))))

(define-test stages-a-header-of-an-address-that-the-application-does-not-read-reaches-the-handler
  ;; by the owner's decision: withheld are the headers the application reads for
  ;; its answer and X-Real-IP, and no list of what else a proxy might add
  (let ((application (st-started-application #'st-budgeted-operations)))
    (setf *st-handled* '())
    (is = 200 (first (st-sent application :post "/enter" "{}"
                              :headers '(("x-real-ip" . "198.51.100.7")
                                         ("cf-connecting-ip" . "198.51.100.8")))))
    (let ((headers (getf (second (first *st-handled*)) :headers)))
      (is equal "198.51.100.8" (cdr (assoc "cf-connecting-ip" headers :test #'string=)))
      (is eq nil (assoc "x-real-ip" headers :test #'string=)))
    (stop-application! application)))

;;; The plan's watched failure: the credential is looked at after framing

(define-test stages-a-wrong-media-type-with-no-credential-is-415-not-401
  (let ((application (st-application-with-null-listener)))
    (is eq :running (start-application! application))
    (is equal '(415 "unsupported_media_type")
        (dp-summary (handle-request! application :post "/api/v1/st/private"
                                     :headers '(("content-type" . "text/plain"))
                                     :peer-address "127.0.0.1")))
    (stop-application! application)))

;;; Stage 3: the rate limit (ADR 0003, "Request limits"; decision 15, a fixed
;;; window of 60 seconds for each subject)

(define-test stages-the-window-admits-the-limit-and-says-how-long-to-wait
  (flet ((decide (window now limit)
           (multiple-value-list (rate-decision window now limit))))
    (destructuring-bind (admitted? first-window retry) (decide nil 1000 2)
      (true admitted?)
      (is eq nil retry)
      (destructuring-bind (admitted? second-window retry) (decide first-window 1500 2)
        (true admitted?)
        (is eq nil retry)
        ;; the third is refused; the window is the first request's, so it
        ;; ends at 61000
        (dolist (row '((1500 60) (1001 60) (31000 30) (31001 30) (60000 1) (60999 1)))
          (destructuring-bind (admitted? window retry)
              (decide second-window (first row) 2)
            (false admitted?)
            (is eq second-window window "a refused request counts nothing")
            (is = (second row) retry "at ~D" (first row))))
        ;; at the end a new window starts, and counts from one again
        (destructuring-bind (admitted? window retry) (decide second-window 61000 2)
          (true admitted?)
          (is eq nil retry)
          (true (first (decide window 61001 2)))
          (false (first (decide (second (decide window 61001 2)) 61002 2))))))))

(define-test stages-a-subjects-entry-is-dropped-once-its-window-has-ended
  (let ((limiter (make-rate-limiter 60)))
    (dotimes (index 5)
      (take-rate-slot! limiter (format nil "subject-~D" index) 0))
    (is = 5 (rate-limiter-size limiter))
    (take-rate-slot! limiter "subject-0" 59999)
    (is = 5 (rate-limiter-size limiter))
    (take-rate-slot! limiter "late" 60000)
    (is = 1 (rate-limiter-size limiter))
    ;; a window that ends between two sweeps is dropped at the next
    (take-rate-slot! limiter "later" 90000)
    (take-rate-slot! limiter "last" 150000)
    (is = 1 (rate-limiter-size limiter))))

(defun st-limited-application (clock &rest pairs)
  "A started application of ST with the fixture authenticator, a limit of 60
requests a minute and the monotonic clock CLOCK, a list of one integer."
  (let* ((profile (st-profile))
         (variables (mapcar (lambda (pair)
                              (cons (konbini.lib.config:environment-name (car pair)) (cdr pair)))
                            (st-allowing-insecure
                             (append pairs
                                     (list (cons "application.rate-limit.requests-per-minute"
                                                 "60"))))))
         (application (make-application
                       profile (st-assemble-profile-configuration profile
                                                               :reader (lambda () variables))
                       :clock (lambda () (first clock))
                       :listen-function (dp-null-listen-function)
                       :authenticator #'st-authenticate)))
    (is eq :running (start-application! application))
    application))

(defun st-as (application subject)
  "One request by SUBJECT to the authenticated operation."
  (st-private-post application (cons "authorization" (st-bearer subject))))

(define-test stages-a-subject-over-the-limit-is-429-until-its-window-ends
  (let* ((clock (list 5000))
         (application (st-limited-application clock)))
    (dotimes (index 60)
      (is = 200 (first (st-as application +fixture-subject-id+))))
    (let ((response (st-as application +fixture-subject-id+)))
      (is equal '(429 "rate_limited") (dp-summary response))
      (is equal "60" (dp-header response :retry-after))
      (is equal (dp-header response :x-request-id) (bd-member (third response) "request_id")))
    (setf (first clock) 35500)
    (is equal "30" (dp-header (st-as application +fixture-subject-id+) :retry-after))
    ;; another subject has its own count
    (is = 200 (first (st-as application +st-other-subject+)))
    (setf (first clock) 64999)
    (is equal "1" (dp-header (st-as application +fixture-subject-id+) :retry-after))
    (setf (first clock) 65000)
    (is = 200 (first (st-as application +fixture-subject-id+)))
    (stop-application! application)))

(define-test stages-the-limit-counts-only-authenticated-requests
  (let* ((clock (list 0))
         (application (st-limited-application clock)))
    ;; refused at authentication: not counted
    (dotimes (index 100)
      (is = 401 (first (st-private-post application))))
    ;; refused at framing, before authentication: not counted
    (dotimes (index 100)
      (handle-request! application :post "/api/v1/st/private"
                       :headers (list (cons "authorization" (st-bearer +fixture-subject-id+))
                                      (cons "content-type" "text/plain"))))
    (dotimes (index 60)
      (is = 200 (first (st-as application +fixture-subject-id+))))
    (is = 429 (first (st-as application +fixture-subject-id+)))
    ;; the application limits no unauthenticated operation
    (dotimes (index 100)
      (is = 200 (first (handle-request! application :post "/api/v1/st/submit"
                                        :headers '(("content-type" . "application/json"))
                                        :read-chunk (let ((chunks (list (st-octets "{}"))))
                                                      (lambda () (pop chunks)))))))
    (stop-application! application)))

;;; CD-21: the reserve of one thread, and refused requests are not counted

(define-test stages-one-thread-is-left-when-the-gate-is-full
  ;; Four request threads, three admitted: /health and the refusals still have
  ;; a thread. The holds end after the test releases them.
  (bd-with (port world application
            :pairs '(("application.listener.max-threads" . "4")
                     ("application.request.max-in-flight" . "3")))
    (let ((holders (mapcar (lambda (index)
                             (declare (ignore index))
                             (let ((client (hc-open port)))
                               (hc-send client (bd-target "/api/v1/bd/hold"))
                               client))
                           (alexandria:iota 3))))
      (unwind-protect
           (progn
             (true (dp-wait-until (lambda () (= 3 (application-in-flight application)))))
             (dotimes (index 5)
               (multiple-value-bind (status headers body)
                   (bd-send port (bd-target "/api/v1/bd/ok") :timeout 2)
                 (is eql 503 status)
                 (is equal "1" (bd-header headers "retry-after"))
                 (is equal "service_unavailable" (bd-member body "code")))
               (is eql 200 (bd-send port (bd-target "/health") :timeout 2))
               (is = 3 (application-in-flight application))))
        (dotimes (index 3)
          (sb-thread:signal-semaphore *bd-hold*))
        (dolist (client holders)
          (hc-read-all client)
          (hc-close client))))
    (true (dp-wait-until (lambda () (= 0 (application-in-flight application)))))))

;;; A status that has no content (RFC 9110) is sent without framing for one

(define-test stages-a-204-has-no-body-framing
  (bd-with (port world application :profile (st-profile))
    (multiple-value-bind (status headers body)
        (bd-send port (bd-target "/api/v1/st/nothing"))
      (is eql 204 status)
      (is eq nil (bd-header headers "transfer-encoding"))
      (is eq nil (bd-header headers "content-length"))
      (is equal "" (or body "")))))

;;; A 304 has no content either

(define-test stages-a-304-has-no-body-framing
  (bd-with (port world application :profile (st-profile))
    (multiple-value-bind (status headers body)
        (bd-send port (bd-target "/api/v1/st/unchanged"))
      (is eql 304 status)
      (is eq nil (bd-header headers "transfer-encoding"))
      (is eq nil (bd-header headers "content-length"))
      (is equal "" (or body "")))))

;;; The body readers, over a stream of octets in memory

(defclass st-octet-stream (sb-gray:fundamental-binary-input-stream)
  ((octets :initarg :octets :reader st-stream-octets)
   (position :initform 0 :accessor st-stream-position)
   ;; False: every octet arrives in a packet of its own.
   (ready? :initarg :ready? :reader st-stream-ready?)))

(defmethod sb-gray:stream-read-byte ((stream st-octet-stream))
  (if (< (st-stream-position stream) (length (st-stream-octets stream)))
      (prog1 (aref (st-stream-octets stream) (st-stream-position stream))
        (incf (st-stream-position stream)))
      :eof))

(defmethod sb-gray:stream-listen ((stream st-octet-stream))
  (and (st-stream-ready? stream)
       (< (st-stream-position stream) (length (st-stream-octets stream)))))

(defun st-stream (text &key (ready? t))
  (make-instance 'st-octet-stream :octets (st-octets text) :ready? ready?))

(defun st-crlf (text)
  "TEXT with each | made CR LF."
  (with-output-to-string (out)
    (map nil (lambda (character)
               (if (char= #\| character)
                   (format out "~C~C" #\Return #\Linefeed)
                   (write-char character out)))
         text)))

(defun st-drain (reader)
  "The pieces READER gives up to its end."
  (serapeum:nlet next ((pieces '()))
    (let ((piece (funcall reader)))
      (if piece
          (next (cons piece pieces))
          (nreverse pieces)))))

(defun st-decode (stream)
  "The body of the chunked STREAM as a string, or :UNREADABLE."
  (handler-case
      (format nil "~{~A~}"
              (mapcar (lambda (piece) (map 'string #'code-char piece))
                      (st-drain (konbini.app::%chunked-reader stream))))
    (konbini.app::request-body-unreadable () :unreadable)))

(defun st-decoded (text)
  (st-decode (st-stream (st-crlf text))))

(defun st-times (count text)
  (format nil "~{~A~}" (make-list count :initial-element text)))

(define-test stages-the-chunked-framing-rules
  ;; the size
  (is equal "a" (st-decoded "1|a|0||"))
  (is eq :unreadable (st-decoded "|a|0||") "an empty size")
  (is eq :unreadable (st-decoded ";x=y|a|0||") "an empty size before an extension")
  (is equal "a" (st-decoded "0000000000000001|a|0||") "16 digits")
  (is eq :unreadable (st-decoded "00000000000000001|a|0||") "17 digits")
  (is eq :unreadable (st-decoded "1x|a|0||") "junk after the size")
  (is eq :unreadable (st-decoded "1 x|a|0||") "junk after white space")
  (is equal "a" (st-decoded "1 |a|0||"))
  (is equal "a" (st-decoded (format nil "1~C;x|a|0||" #\Tab)))
  (is equal "a" (st-decoded "1 ; x=\"y z\"|a|0||"))
  ;; the line
  (is equal "a" (st-decoded (format nil "1;~A|a|0||" (st-times 4094 "e"))) "4096 octets")
  (is eq :unreadable (st-decoded (format nil "1;~A|a|0||" (st-times 4095 "e"))) "4097")
  (is eq :unreadable (st-decoded (format nil "1~CXa|0||" #\Return)) "a bare CR")
  (is eq :unreadable (st-decoded (format nil "1;a~Cb|a|0||" #\Linefeed)) "a bare LF")
  (is eq :unreadable (st-decoded (format nil "1;a~Cb|a|0||" (code-char 0))) "a NUL")
  ;; the end of a chunk's data
  (let ((stream (st-stream (st-crlf "1|aXY more"))))
    (is eq :unreadable (st-decode stream))
    (is = 5 (st-stream-position stream) "refused at the first octet after the data"))
  ;; the trailers
  (is equal "a" (st-decoded (format nil "1|a|0|~A|" (st-times 100 "T: v|"))))
  (is eq :unreadable (st-decoded (format nil "1|a|0|~A|" (st-times 101 "T: v|"))))
  (is eq :unreadable (st-decoded "1|a|0|T: v|") "no empty line")
  (is eq :unreadable (st-decoded "1|a|0|") "no empty line"))

(define-test stages-the-extensions-of-a-body-are-bounded-together
  (let ((chunk (format nil "1;~A|a|" (st-times 1023 "e"))))
    ;; 16 chunks of 1024 extension octets
    (is equal (st-times 16 "a") (st-decoded (format nil "~A0||" (st-times 16 chunk))))
    (is eq :unreadable (st-decoded (format nil "~A0||" (st-times 17 chunk))))))

;;; What the library is handed: one piece, however the body came

(defun st-gathered (reader &key (limit 100000) (cancelled? (constantly nil)))
  (konbini.app::%gathered-reader reader limit cancelled?))

(define-test stages-the-library-is-handed-one-piece-for-a-body-of-small-ones
  (flet ((check (reader length)
           (let ((pieces (st-drain (st-gathered reader :limit length))))
             (is = 1 (length pieces))
             (is = length (length (first pieces))))))
    ;; one-octet chunks, all arrived at once
    (check (konbini.app::%chunked-reader
            (st-stream (st-crlf (format nil "~A0||" (st-times 20000 "1|a|")))))
           20000)
    ;; chunks and a declared length, one octet a packet
    (check (konbini.app::%chunked-reader
            (st-stream (st-crlf (format nil "~A0||" (st-times 20000 "1|a|"))) :ready? nil))
           20000)
    (check (konbini.app::%length-reader
            (st-stream (st-times 20000 "a") :ready? nil) 20000)
           20000)))

(define-test stages-the-gathered-reader-stops-as-soon-as-the-body-is-over-the-limit
  (let* ((calls 0)
         ;; the source ends at last, so that a reader that goes on is seen
         (reader (st-gathered (lambda () (and (<= (incf calls) 100) (st-octets "abcd")))
                              :limit 10)))
    (is = 12 (length (funcall reader)))
    (is = 3 calls)
    (is eq nil (funcall reader))
    (is = 3 calls))
  (let ((reader (st-gathered (constantly nil))))
    (is eq nil (funcall reader))))

;; Pieces that end exactly at the limit: the reader must ask once more, or a
;; longer body is cut at the limit and taken for one that fits.
(define-test stages-the-gathered-reader-reads-on-when-the-pieces-end-at-the-limit
  (let* ((calls 0)
         (reader (st-gathered (lambda () (and (<= (incf calls) 100) (st-octets "abcd")))
                              :limit 8)))
    (is = 12 (length (funcall reader)))
    (is = 3 calls))
  (let* ((calls 0)
         (reader (st-gathered (lambda () (and (<= (incf calls) 2) (st-octets "abcd")))
                              :limit 8)))
    (is = 8 (length (funcall reader)))
    (is = 3 calls)))

;;; A body read ends when the application asks request work to stop

(define-test stages-a-cancelled-request-reads-no-more-of-its-body
  (let* ((calls 0)
         (reader (st-gathered (lambda () (incf calls) (st-octets "a"))
                              :cancelled? (lambda () (>= calls 3)))))
    (fail (funcall reader) 'konbini.app::request-body-unreadable)
    (is = 3 calls))
  ;; a size line that trickles in is left too
  (let ((stream (st-stream (st-crlf (format nil "1;~A|a|0||" (st-times 100 "e"))))))
    (is eq :unreadable
        (let ((konbini.app::*body-cancelled?*
                (lambda () (>= (st-stream-position stream) 10))))
          (st-decode stream)))
    (is = 10 (st-stream-position stream))))

(define-test stages-a-shutdown-ends-a-slow-body-with-malformed-request
  (let ((application (st-application-with-null-listener))
        (reads 0))
    (is eq :running (start-application! application))
    (is equal '(400 "malformed_request")
        (dp-summary
         (handle-request! application :post "/api/v1/st/submit"
                          :headers '(("content-type" . "application/json"))
                          :peer-address "127.0.0.1"
                          :read-chunk
                          (lambda ()
                            (incf reads)
                            (when (= reads 2)
                              (setf (konbini.app::application-runtime-requests-cancelled?
                                     application)
                                    t))
                            (and (< reads 50) (st-octets " "))))))
    (is = 2 reads)
    (stop-application! application)))

;;; Transfer codings

(define-test stages-only-the-chunked-transfer-coding-is-taken
  (let ((application (st-application-with-null-listener)))
    (is eq :running (start-application! application))
    (flet ((status-of (&rest values)
             (first (handle-request!
                     application :post "/api/v1/st/plain"
                     :headers (mapcar (lambda (value) (cons "transfer-encoding" value))
                                      values)
                     :peer-address "127.0.0.1"))))
      (dolist (value (list "chunked" "CHUNKED" (format nil " ~CChunked " #\Tab)))
        (is = 200 (status-of value) value))
      (dolist (value '("gzip, chunked" "chunked, gzip" "chunked, chunked" "chunked,"
                       "gzip" "xchunked" "chunked;q=1" "identity" ""))
        (is = 400 (status-of value) value))
      (is = 400 (status-of "chunked" "chunked")))
    (is = 400 (first (handle-request! application :get "/health"
                                      :headers '(("transfer-encoding" . "gzip")))))
    (stop-application! application)))

(define-test stages-chunked-framing-wins-over-a-declared-length
  (st-with (port world application)
    (is eql 200 (st-post port "/api/v1/st/submit" "Content-Type: application/json"
                         "Content-Length: 1" "Transfer-Encoding: chunked"
                         (concatenate 'string (st-chunk "[1,2]") (st-last-chunk))))
    (is equal '(1 2) (coerce (first *st-bodies*) 'list))))

(define-test stages-data-with-no-line-end-after-it-is-refused-at-once
  (st-with (port world application)
    (multiple-value-bind (seconds values)
        (ls-seconds (lambda ()
                      (st-post-chunked port "/api/v1/st/submit"
                                       (st-crlf "2|{}XX"))))
      (true (< seconds 1.5) "took ~As" seconds)
      (is eql 400 (first values)))))

;;; The window's edges

(define-test stages-retry-after-is-from-1-to-60
  (let ((window (nth-value 1 (rate-decision nil 1000 1))))
    (is = 60 (nth-value 2 (rate-decision window -100000 1)))
    (is = 60 (nth-value 2 (rate-decision window 999 1)))))

(define-test stages-a-sweep-keeps-the-windows-that-have-not-ended
  (let ((limiter (make-rate-limiter 1)))
    (is eq nil (take-rate-slot! limiter "first" 0))
    (is eq nil (take-rate-slot! limiter "live" 59999))
    ;; this one sweeps
    (is eq nil (take-rate-slot! limiter "other" 60000))
    (is = 2 (rate-limiter-size limiter))
    (true (take-rate-slot! limiter "live" 60001))))

(define-test stages-threads-of-one-subject-are-admitted-exactly-the-limit
  (let* ((limit 20000)
         (limiter (make-rate-limiter limit))
         (admitted (list 0))
         (go? nil)
         (threads (mapcar (lambda (index)
                            (dp-safe-thread
                             (lambda ()
                               (serapeum:nlet wait ()
                                 (unless (progn (sb-thread:barrier (:read)) go?)
                                   (wait)))
                               (dotimes (attempt 2000)
                                 (unless (take-rate-slot! limiter "subject" 0)
                                   (sb-ext:atomic-incf (car admitted)))))
                             (format nil "st rate ~D" index)))
                          (alexandria:iota 16))))
    (setf go? t)
    (sb-thread:barrier (:write))
    (mapc #'fk-join threads)
    (is = limit (car admitted))))
