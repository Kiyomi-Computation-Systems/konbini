;;;; The authenticator from a service (Phase 3 plan, WP9; ADR 0004; ADR 0018,
;;;; stage 1; MD-LIF-85, MD-LIF-91 and MD-LIF-100). First over the full profile,
;;;; whose Koseki reads its own database; then over AU, a profile of
;;;; services that hold nothing, whose authenticator the test chooses.

(in-package #:konbini.app.tests)

;;; The full profile

;;; Koseki's rows, planted by the tests' own SQL and by Koseki's own functions: two accounts, ADA
;;; (no permission), who has a session, and REN, an administrator, who has an API token.

(alexandria:define-constant +au-subject+ "0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c01" :test #'string=)
(alexandria:define-constant +au-session-id+ "0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c05" :test #'string=)
(alexandria:define-constant +au-admin-subject+ "0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c02"
  :test #'string=)

(alexandria:define-constant +au-csrf+ "csrf-canary-5b1e" :test #'string=
  :documentation "The CSRF token of the private value of the tests' own authenticator, below.")

(defvar *au-full-session* nil "The text of ADA's session, in AU-CALL-WITH-FULL.")
(defvar *au-full-csrf* nil "The CSRF token of that session.")
(defvar *au-full-token* nil "The text of REN's API token.")

(defun au-add-account! (path subject login-name &key admin? password-row?)
  "Put an active account into Koseki's database at PATH. PASSWORD-ROW? gives it a hash that no
password matches, for an account that only counts as one with a password."
  (kss-execute! path "INSERT INTO accounts VALUES (?, ?, ?, 'active', 1, 1, 1)"
                subject login-name login-name)
  (when admin?
    (kss-execute! path "INSERT INTO account_permissions (subject, permission) VALUES (?, 'admin')"
                  subject))
  (when password-row?
    (kss-execute! path "INSERT INTO password_credentials (subject, phc, version) VALUES (?, 'x', 1)"
                  subject)))

(defun au-add-session! (application path subject id octet)
  "Put a session of SUBJECT, issued now, into the database at PATH: two values, the text of its
cookie and its CSRF token."
  (let ((credential (konbini.service.koseki:make-credential
                     :session id
                     (make-array 32 :element-type '(unsigned-byte 8) :initial-element octet)))
        (now (funcall (konbini.app::application-runtime-wall-clock application))))
    (multiple-value-bind (verifier generation)
        (konbini.service.koseki:make-verifier
         (konbini.service.koseki:koseki-verifier-keys (spine-service application "koseki"))
         credential)
      (kss-execute! path
                    "INSERT INTO sessions (id, subject, verifier, generation, issued_at_ms, last_used_at_ms) VALUES (?, ?, ?, ?, ?, ?)"
                    id subject verifier generation now now))
    (values (konbini.service.koseki:credential-text credential)
            (konbini.service.koseki:csrf-token credential))))

(defun au-call-with-full (function &optional pairs)
  "Call FUNCTION with a started full application whose authenticator is
Koseki's, its port, the reader of its events and the path of Koseki's
database, which holds ADA's session and REN's administrator's token."
  (call-with-spine-directory
   (lambda (directory)
     (multiple-value-bind (on-event events) (bz-events-recorder)
       (ctf-call-with-application
        directory pairs
        (lambda (application port)
          (let ((path (concatenate 'string directory "koseki.db")))
            (au-add-account! path +au-subject+ "ada")
            (au-add-account! path +au-admin-subject+ "ren" :admin? t)
            (multiple-value-bind (session csrf)
                (au-add-session! application path +au-subject+ +au-session-id+ 9)
              (let* ((*au-full-session* session)
                     (*au-full-csrf* csrf)
                     (*au-full-token*
                       (subseq (cdr (assoc "Authorization"
                                           (ks-add-api-token! application path
                                                              :subject +au-admin-subject+
                                                              :id "0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c06"
                                                              :permissions '("admin"))
                                           :test #'string=))
                               (length "Bearer "))))
                (funcall function application port events path)))))
        :on-event on-event :authenticator nil)))))

(defun au-cookie (&optional (secret *au-full-session*))
  (cons "Cookie" (concatenate 'string "__Host-konbini_session=" secret)))

(defun au-bearer (&optional (secret *au-full-token*))
  (cons "Authorization" (concatenate 'string "Bearer " secret)))

(defun au-send (port method target &rest headers)
  "The status, the headers and the text of the body of one request."
  (hc-parse-response
   (hc-exchange port (ct-request-text method target headers nil) :timeout 30)))

(define-test a-services-authenticator-answers-another-services-operation
  ;; The starting test of WP9.
  (au-call-with-full
   (lambda (application port events path)
     (declare (ignore application events path))
     (multiple-value-bind (status headers body)
         (au-send port :get "/api/v1/archives/caller" (au-cookie))
       (declare (ignore headers))
       (is eql 200 status)
       (is equal (format nil "{\"subject_id\":\"~A\",\"principal_kind\":\"session\"}"
                         +au-subject+)
           body))
     (multiple-value-bind (status headers body)
         (au-send port :get "/api/v1/archives/caller" (au-bearer))
       (declare (ignore headers))
       (is eql 200 status)
       (true (search "\"principal_kind\":\"api_token\"" body)))
     ;; a credential its database does not hold, one of the other kind, and none
     (is eql 401 (au-send port :get "/api/v1/archives/caller" (au-cookie "session-of-bob")))
     (is eql 401 (au-send port :get "/api/v1/archives/caller" (au-cookie *au-full-token*)))
     (is eql 401 (au-send port :get "/api/v1/archives/caller"))
     ;; an Authorization header decides alone: a good cookie beside a wrong bearer is refused
     ;; WATCHED: the cookie looked at first when both are sent
     (is eql 401 (au-send port :get "/api/v1/archives/caller" (au-cookie) (au-bearer "nobody"))))))

(define-test the-private-value-reaches-the-authenticating-services-own-operation
  (au-call-with-full
   (lambda (application port events path)
     (declare (ignore application events path))
     (multiple-value-bind (status headers body)
         (au-send port :get "/api/v1/accounts/sessions/current" (au-cookie))
       (declare (ignore headers))
       (is eql 200 status)
       (is equal *au-full-csrf* (bd-member body "csrf_token"))
       (is equal +au-session-id+ (bd-member body "id")))
     ;; a token has no session, and is refused by the operation
     (is eql 403 (au-send port :get "/api/v1/accounts/sessions/current" (au-bearer)))
     (multiple-value-bind (status headers body)
         (au-send port :get "/api/v1/archives/caller" (au-cookie))
       (is eql 200 status)
       (false (st-holds? (cons body headers) *au-full-csrf*))))))

(define-test a-session-needs-its-csrf-token-and-the-origin-and-a-token-needs-neither
  (au-call-with-full
   (lambda (application port events path)
     (declare (ignore application path))
     (let ((title 0))
       (flet ((end (&rest headers)
                (multiple-value-bind (status headers body)
                    (ks-request port :post "/api/v1/archives/items" :headers headers
                                     :body (format nil "{\"title\":\"t~D\"}" (incf title)))
                  (declare (ignore headers))
                  (if (eql 201 status) 201 (list status (bd-member body "code"))))))
         (let ((csrf (cons "X-CSRF-Token" *au-full-csrf*)))
           (is equal 201 (end (au-cookie) csrf (ct-origin)))
           (is equal 201 (end (au-bearer)))
           (is equal '(403 "forbidden") (end (au-cookie) (ct-origin)))
           (is equal '(403 "forbidden")
               (end (au-cookie) (cons "X-CSRF-Token" "another") (ct-origin)))
           (is equal '() (bz-events-of events "origin_refused") "the authenticator refused these")
           (is equal '(403 "forbidden")
               (end (au-cookie) csrf (cons "Origin" "https://evil.example")))
           (is = 1 (length (bz-events-of events "origin_refused")))
           (false (st-holds? (funcall events) "evil") "the header's value is not logged")
           (false (st-holds? (funcall events) *au-full-csrf*))))))))

(define-test a-busy-authenticating-service-is-503-and-is-named-and-not-the-routes-owner
  (au-call-with-full
   (lambda (application port events path)
     (declare (ignore path))
     (let ((pool (konbini.service.koseki:koseki-pool (spine-service application "koseki"))))
       (flet ((ask ()
                (multiple-value-bind (status headers body)
                    (au-send port :get "/api/v1/archives/caller" (au-cookie))
                  (is equal nil (assoc "retry-after" headers :test #'string=))
                  (list status (bd-member body "code")
                        (cdr (assoc "x-request-id" headers :test #'string=))))))
         (destructuring-bind (status code id)
             (konbini.lib.sqlite:with-pooled-connection (connection pool)
               (declare (ignore connection))
               (ask))
           (is equal '(503 "service_unavailable") (list status code))
           (is equal (list (list :warn "request_busy" "service" "koseki" "request_id" id
                                 "condition" "DATABASE-POOL-EXHAUSTED"))
               (bz-events-of events "request_busy")))
         (konbini.lib.sqlite:close-pool! pool)
         (destructuring-bind (status code id) (ask)
           (is equal '(503 "service_unavailable") (list status code))
           (is equal (list (list :error "authentication_unavailable" "service" "koseki"
                                 "request_id" id "condition" "DATABASE-POOL-CLOSED"))
               (bz-events-of events "authentication_unavailable")))
         (is equal '() (bz-events-of events "request_failed")))))
   '(("koseki.database.pool-size" . "1")
     ("koseki.database.checkout-timeout-ms" . "200")
     ("koseki.database.readiness-timeout-ms" . "200"))))

;;; AU: two services that hold nothing, GATE and SHOP, with the same operations

(defvar *au-log* '() "What was done, newest first.")
(defvar *au-asked* '() "The credentials GATE's authenticator was given, newest first.")
(defvar *au-handled* '() "The arguments of each handler's call, newest first.")
(defvar *au-answer* nil "What GATE's authenticator does: a function of the credentials.")

(define-condition au-fault (error) () (:report "au-free-text-canary"))

(defun au-context (credentials kind &key admin?)
  (fixture-request-context :principal-kind kind :permissions (if admin? '(:admin) '())
                           :request-id (getf credentials :request-id)))

(defun au-passing (kind &key admin?)
  "An answer of a principal of KIND, with a private value."
  (lambda (credentials)
    (values :pass (au-context credentials kind :admin? admin?) (list :csrf-token +au-csrf+))))

(defun au-ask (credentials)
  (push credentials *au-asked*)
  (funcall *au-answer* credentials))

(defun au-stages (name private?)
  "The arguments of MAKE-OPERATION-STAGES of an operation of the service NAME, whose
handler asks for the private value when PRIVATE? is true."
  (list :private-value? private?
        :handler (lambda (&rest arguments)
                   (push (cons name arguments) *au-handled*)
                   (list 200 '() "done"))))

(defun au-operations (capability private?)
  "GET /see, POST /mark and PUT /fill, with a body, for any principal, and PUT
/change, with a body, for an administrator. The handlers ask for the private value when
PRIVATE? is true."
  (flet ((operation (id method &rest keys)
           (apply #'bd-operation id method (concatenate 'string "/" id)
                  :kind :non-json :capability capability :authentication :required
                  :stages (au-stages capability private?)
                  keys)))
    (list (operation "see" :get)
          (operation "mark" :post)
          (operation "fill" :put :body :json)
          (operation "change" :put :policy '(:permission :admin) :body :json))))

(defun au-spec (id authenticator private?)
  "The service ID with the operations of AU; it is required when it authenticates."
  (let ((name (string-downcase (symbol-name id))))
    (make-service-spec
     :id id :required? (and authenticator t) :authenticator authenticator
     :constructor (lambda (&key log-event report-worker-event &allow-other-keys)
                    (push (list :constructed name) *au-log*)
                    (make-instance 'sc-service
                                   :log-event log-event :report report-worker-event
                                   :act (lambda (service context)
                                          (declare (ignore service context))
                                          (push (list :started name) *au-log*))))
     :capabilities (list (make-test-capability
                          :id id :default-mount (concatenate 'string "/api/v1/" name)
                          :manifest (lambda ()
                                      (list :operations (au-operations name private?))))))))

(defun au-taking (service)
  "GATE's :AUTHENTICATOR."
  (push (list :taken (type-of service)) *au-log*)
  #'au-ask)

(defun au-application (&key (gate #'au-taking) shop pairs authenticator
                         (gate-private? (and gate t)) shop-private?)
  "Two values: a new application of GATE and SHOP, not started, whose claims are GATE
and SHOP, and the reader of its events. The operations of GATE ask for the private
value when GATE-PRIVATE? is true, those of SHOP when SHOP-PRIVATE? is."
  (setf *au-log* '() *au-asked* '() *au-handled* '() *au-answer* (au-passing :session))
  (multiple-value-bind (on-event events) (bz-events-recorder)
    (let ((profile (make-profile :id :au
                                 :services (list (au-spec :gate gate gate-private?)
                                                 (au-spec :shop shop shop-private?)))))
      (values (make-application
               profile
               (st-assemble-profile-configuration
                profile
                :reader (lambda ()
                          (mapcar (lambda (pair)
                                    (cons (konbini.lib.config:environment-name (car pair))
                                          (cdr pair)))
                                  (st-allowing-insecure pairs))))
               :listen-function (dp-null-listen-function) :clock (constantly 5000)
               :on-event on-event :authenticator authenticator)
              events))))

(defmacro au-with ((application events &rest arguments) &body body)
  `(multiple-value-bind (,application ,events) (au-application ,@arguments)
     (declare (ignorable ,events))
     (is eq :running (start-application! ,application))
     (unwind-protect (progn ,@body)
       (stop-application! ,application))))

(defun au-request (application method path &rest headers)
  "Three values: the status or, for a Problem, the status and the code; how often
the body was read; and the response."
  (let* ((reads 0)
         (chunks (list (st-octets "{}")))
         (response (handle-request! application method (concatenate 'string "/api/v1" path)
                                    :headers (if (member method '(:put :post))
                                                 (cons '("content-type" . "application/json")
                                                       headers)
                                                 headers)
                                    :peer-address "192.0.2.4"
                                    :read-chunk (lambda ()
                                                  (when chunks (incf reads))
                                                  (pop chunks)))))
    (values (if (= 200 (first response)) 200 (dp-summary response)) reads response)))

(defun au-origin (&optional (origin +st-origin+))
  (cons "origin" origin))

(defun au-give-shop-the-flag! (application)
  "Give the operations of SHOP, in the started APPLICATION, stages that ask for the private
value, past the check of the start, so that a test sees what stage 1 itself withholds."
  (let ((stages (konbini.app::application-runtime-route-stages application)))
    (maphash (lambda (route entry)
               (when (string= "shop" (cdr entry))
                 (setf (gethash route stages)
                       (cons (apply #'konbini.lib.http:make-operation-stages
                                    (au-stages "shop" t))
                             "shop"))))
             stages)
    (values)))

(define-test another-services-handler-never-receives-the-private-value
  ;; The plan's watched failure. A test's authenticator is held to it too.
  (dolist (given? '(nil t))
    (au-with (application events
                          :authenticator (and given?
                                              (lambda (route head request)
                                                (declare (ignore route head))
                                                (funcall *au-answer* request))))
      (au-give-shop-the-flag! application)
      (dolist (principal '((:session nil) (:session t) (:api-token nil) (:api-token t)))
        (destructuring-bind (kind admin?) principal
          (setf *au-answer* (au-passing kind :admin? admin?))
          (dolist (request (append '((:get "see") (:head "see") (:post "mark") (:put "fill"))
                                   (and admin? '((:put "change")))))
            (dolist (service '("gate" "shop"))
              (let ((name (list given? kind admin? request service)))
                (setf *au-handled* '())
                (is equal 200
                    (au-request application (first request)
                                (format nil "/~A/~A" service (second request))
                                (au-origin) (cons "cookie" "cookie-canary")
                                (cons "x-csrf-token" +au-csrf+))
                    "~S" name)
                (is = 1 (length *au-handled*) "~S" name)
                (destructuring-bind (&optional handler &rest arguments) (first *au-handled*)
                  (is equal service handler "~S" name)
                  (is = 4 (length arguments) "~S" name)
                  (is equal (and (string= service "gate") (list :csrf-token +au-csrf+))
                      (fourth arguments)
                      "~S" name)
                  (false (st-holds? arguments "cookie-canary") "~S" name)
                  (when (string= service "shop")
                    (false (st-holds? arguments +au-csrf+)
                           "it is nowhere in what the handler was given: ~S" name))))))))
      (false (st-holds? (funcall events) +au-csrf+)))))

(define-test an-operation-of-another-service-that-asks-for-the-private-value-refuses-the-start
  (dolist (row (list (list "shop" :shop-private? t)
                     (list "gate" :gate nil :gate-private? t)
                     ;; a test's authenticator makes no service the one
                     (list "gate" :gate nil :gate-private? t
                                  :authenticator (lambda (&rest arguments)
                                                   (declare (ignore arguments))
                                                   nil))))
    (destructuring-bind (service &rest arguments) row
      (multiple-value-bind (application events) (apply #'au-application arguments)
        (is eq :stopped (start-application! application))
        (is equal (list (cons service "routes_invalid"))
            (final-report-failures (application-final-report application)))
        (is equal (list (list :error "startup_refused" "component" service
                              "reason" "routes_invalid"
                              "report"
                              (format nil "operation ~A.change: its stages ask for the private ~
                                           value of the authenticator, and the service ~A does ~
                                           not authenticate"
                                      service service)))
            (bz-events-of events "startup_refused")))))
  (let* ((asking (konbini.lib.http:make-operation-stages :handler #'list :private-value? t))
         (condition (handler-case
                        (konbini.app::%check-private-value "shop" "shop.see" asking "gate")
                      (private-value-misplaced (condition) condition))))
    (of-type private-value-misplaced condition)
    (when (typep condition 'private-value-misplaced)
      (is equal '("shop" "shop.see")
          (list (private-value-misplaced-service condition)
                (private-value-misplaced-operation condition))))))

(define-test the-authenticator-is-given-the-credentials-and-no-more
  (au-with (application events)
    (multiple-value-bind (status reads response)
        (au-request application :get "/shop/see?q=1" '("authorization" . "Bearer a")
                    '("cookie" . "b") '("x-csrf-token" . "c") '("accept" . "*/*"))
      (declare (ignore status reads))
      (is equal (list (list :method :get :authorization "Bearer a" :cookie "b" :x-csrf-token "c"
                            :request-id (dp-header response :x-request-id)
                            :client-address "192.0.2.4"))
          *au-asked*))
    (setf *au-asked* '())
    (au-request application :put "/shop/change")
    (is equal '(:put nil nil nil)
        (mapcar (lambda (key) (getf (first *au-asked*) key))
                '(:method :authorization :cookie :x-csrf-token)))))

(define-test the-authenticator-is-given-the-client-the-transport-stage-decided
  ;; behind a trusted proxy, the peer is the proxy
  (au-with (application events
                        :pairs '(("application.proxy.trusted-addresses" . "192.0.2.4")))
    (is equal 200 (au-request application :get "/shop/see"
                              '("x-forwarded-for" . "198.51.100.7, 203.0.113.9")
                              '("x-forwarded-proto" . "https")))
    (is equal '("203.0.113.9")
        (mapcar (lambda (credentials) (getf credentials :client-address)) *au-asked*))))

(define-test the-authenticator-is-given-every-line-of-a-credential-header
  ;; joined by a comma, in order: none is dropped, and two are not a credential
  (au-with (application events)
    (au-request application :get "/shop/see" '("cookie" . "a=1") '("cookie" . "b=2")
                '("authorization" . "Bearer a") '("authorization" . "Bearer b")
                '("x-csrf-token" . "c") '("x-csrf-token" . "d"))
    (is equal '("a=1,b=2" "Bearer a,Bearer b" "c,d")
        (mapcar (lambda (key) (getf (first *au-asked*) key))
                '(:cookie :authorization :x-csrf-token)))))

(define-test a-profile-without-an-authenticating-service-denies-all
  (au-with (application events :gate nil)
    (dolist (path '("/gate/see" "/shop/see"))
      (is equal '(401 "unauthorized")
          (au-request application :get path '("authorization" . "Bearer a"))))
    (is equal '() *au-asked*)
    (is equal '() *au-handled*)))

(define-test two-enabled-services-that-authenticate-refuse-the-start
  (multiple-value-bind (application events) (au-application :shop #'au-taking)
    (is eq :stopped (start-application! application))
    (is equal '(("application" . "authenticators_invalid"))
        (final-report-failures (application-final-report application)))
    (is equal '((:error "startup_refused" "component" "application"
                 "reason" "authenticators_invalid"
                 "report" "More than one enabled service authenticates: gate, shop."))
        (bz-events-of events "startup_refused"))
    (is equal '() *au-log* "nothing was constructed")
    (let ((condition (handler-case (plan-authenticating-service (application-plan application))
                       (multiple-authenticators (condition) condition))))
      (is equal '("gate" "shop") (multiple-authenticators-services condition)))))

(define-test the-authenticator-is-taken-right-after-its-service-has-started
  ;; What a request gets while there is none to ask is in
  ;; AN-AUTHENTICATING-SERVICE-THAT-DOES-NOT-RUN-IS-503.
  (au-with (application events)
    (is equal '((:constructed "gate") (:constructed "shop") (:started "gate")
                (:taken sc-service) (:started "shop"))
        (reverse *au-log*))
    (is equal 200 (au-request application :get "/shop/see"))))

(define-test an-authenticator-that-cannot-be-taken-fails-the-start-of-its-service
  (dolist (row (list (list (constantly nil)
                           "report" "The function of :AUTHENTICATOR answered no function.")
                     (list (lambda (service) (declare (ignore service)) (error 'au-fault))
                           "report" "The function of :AUTHENTICATOR signalled an error."
                           "condition" "AU-FAULT")))
    (multiple-value-bind (application events) (au-application :gate (first row))
      (is eq :stopped (start-application! application))
      (is equal '(("gate" . "authenticator_failed"))
          (final-report-failures (application-final-report application)))
      (is equal (list (list* :error "startup_refused" "component" "gate"
                             "reason" "authenticator_failed" (rest row)))
          (bz-events-of events "startup_refused"))
      (false (st-holds? (funcall events) "au-free-text-canary"))
      (false (member '(:started "shop") *au-log* :test #'equal)))))

(define-test the-origin-is-held-to-a-session-on-an-unsafe-method-whoever-authenticates
  (dolist (given? '(nil t))
    (let ((kind nil))
      (au-with (application events
                            :authenticator (and given?
                                                (lambda (route head request)
                                                  (declare (ignore route head))
                                                  (funcall (au-passing kind) request))))
        (dolist (row (list (list :session :post (list (au-origin)) 200 nil)
                           (list :session :post '() nil "absent")
                           (list :session :post (list (au-origin "https://evil.example")) nil "mismatch")
                           (list :session :post (list (au-origin "https://konbini.example/")) nil "mismatch")
                           (list :session :post (list (au-origin "https://KONBINI.example")) nil "mismatch")
                           (list :session :post (list (au-origin "null")) nil "mismatch")
                           (list :session :post (list (au-origin "")) nil "mismatch")
                           (list :session :post (list (au-origin) (au-origin)) nil "mismatch")
                           (list :session :post (list (au-origin "http://konbini.example")) nil "mismatch")
                           (list :session :post (list (au-origin "HTTPS://konbini.example")) nil "mismatch")
                           (list :session :post (list (au-origin "https://konbini.example.evil")) nil "mismatch")
                           (list :session :post (list (au-origin "https://konbini.example:443")) nil "mismatch")
                           (list :session :post (list (cons "referer" +st-origin+)) nil "absent")
                           (list :session :get '() 200 nil)
                           (list :session :get (list (au-origin "https://evil.example")) 200 nil)
                           (list :session :head (list (au-origin "https://evil.example")) 200 nil)
                           (list :api-token :post '() 200 nil)
                           (list :api-token :post (list (au-origin "https://evil.example")) 200 nil)))
          (destructuring-bind (principal method headers expected reason) row
            (setf kind principal
                  *au-answer* (au-passing principal)
                  *au-handled* '())
            (let ((seen (length (bz-events-of events "origin_refused"))))
              (multiple-value-bind (answer reads response)
                  (apply #'au-request application method
                         (if (eq method :post) "/shop/mark" "/shop/see") headers)
                (declare (ignore reads))
                (is equal (or expected '(403 "forbidden")) answer "~S" row)
                (is = (if expected 1 0) (length *au-handled*) "~S" row)
                (is equal (and reason
                               (list (list :warn "origin_refused" "service" "shop" "request_id"
                                           (dp-header response :x-request-id) "reason" reason)))
                    (nthcdr seen (bz-events-of events "origin_refused"))
                    "~S" row)))))))))

(define-test the-origin-is-looked-at-before-the-principal-and-the-policy
  ;; Both refusals are 403 forbidden: the event says that the Origin was looked
  ;; at although the session lacks the permission too.
  (au-with (application events)
    (is equal '(403 "forbidden")
        (au-request application :put "/shop/change" (au-origin "https://evil.example")))
    (is = 1 (length (bz-events-of events "origin_refused")))
    (is equal '(403 "forbidden") (au-request application :put "/shop/change" (au-origin)))
    (is = 1 (length (bz-events-of events "origin_refused")) "this one is the policy's")
    ;; and after the authenticator, whose refusal ends stage 1
    (setf *au-answer* (lambda (credentials)
                        (declare (ignore credentials))
                        (values :refuse (konbini.lib.http:make-refusal "unauthorized"))))
    (is equal '(401 "unauthorized")
        (au-request application :put "/shop/change" (au-origin "https://evil.example")))
    (is = 1 (length (bz-events-of events "origin_refused")))
    (is equal '() *au-handled*)))

(define-test what-an-authenticator-signals-is-answered-and-reported-against-its-service
  (au-with (application events)
    (dolist (row (list (list 'konbini.lib.sqlite:database-busy 503 :warn "request_busy")
                       (list 'konbini.lib.sqlite:database-pool-exhausted 503 :warn "request_busy")
                       (list 'konbini.lib.sqlite:database-pool-closed 503 :error
                             "authentication_unavailable")
                       (list '(konbini.lib.sqlite:database-unavailable :reason :cannot-open) 503
                             :error "authentication_unavailable")
                       (list '(konbini.lib.sqlite:database-statement-failed :code :corrupt) 503
                             :error "authentication_unavailable")
                       (list '(konbini.lib.sqlite:connection-misuse :reason :closed) 500
                             :error "request_failed")
                       (list 'au-fault 500 :error "request_failed")))
      (destructuring-bind (condition status level code) row
        (let ((condition (alexandria:ensure-list condition))
              (seen (length (funcall events))))
          (setf *au-answer* (lambda (credentials)
                              (declare (ignore credentials))
                              (apply #'error condition)))
          (multiple-value-bind (answer reads response)
              (au-request application :put "/shop/change" (au-origin))
            (is equal (list status (if (= 503 status) "service_unavailable" "internal_error"))
                answer "~S" row)
            (is = 0 reads)
            (is eq nil (dp-header response :retry-after))
            (is equal (list (list level code "service" "gate" "request_id"
                                  (dp-header response :x-request-id)
                                  "condition" (symbol-name (first condition))))
                (remove "request_completed" (nthcdr seen (funcall events))
                        :key #'second :test #'string=)
                "~S" row)))))
    (false (st-holds? (funcall events) "au-free-text-canary"))
    (is equal '() *au-handled*)))

(define-test an-answer-outside-the-protocol-is-a-failure-of-the-authenticating-service
  (au-with (application events)
    (flet ((refusal (&rest arguments)
             (list :refuse (apply #'konbini.lib.http:make-refusal arguments))))
      (dolist (answer (list '(nil) '(:pass nil) '(:pass "ada") '(:refuse nil) '(:refuse "forbidden")
                            (refusal "not_found")
                            (refusal "rate_limited" :retry-after 5)
                            (refusal "forbidden" :members '(("reason" . "canary")))
                            (refusal "unauthorized" :members '(("reason" . "canary")))
                            (refusal "unauthorized" :allow '(:get))
                            (refusal "unauthorized" :retry-after 5)
                            (refusal "forbidden" :retry-after 0)
                            (refusal "forbidden" :issues (list (konbini.lib.http:make-validation-issue
                                                                :query "c" "d" :parameter "p")))
                            ;; the context of another request
                            (list :pass (fixture-request-context
                                         :principal-kind :session
                                         :request-id "0190f5a1-7c3e-7b21-9d44-3f6a2b1c8e5d"))))
        (let ((seen (length (bz-events-of events "request_failed"))))
          (setf *au-answer* (lambda (credentials)
                              (declare (ignore credentials))
                              (values-list answer)))
          (multiple-value-bind (given reads response) (au-request application :get "/shop/see")
            (declare (ignore reads))
            (is equal '(500 "internal_error") given "~S" answer)
            (is eq nil (dp-header response :allow) "~S" answer)
            (is eq nil (dp-header response :retry-after) "~S" answer)
            (is equal (list (list :error "request_failed" "service" "gate" "request_id"
                                  (dp-header response :x-request-id)
                                  "condition" "STAGE-PROTOCOL-VIOLATED"))
                (nthcdr seen (bz-events-of events "request_failed"))
                "~S" answer)))))
    (is equal '() *au-handled*)))

(define-test an-authenticating-service-that-does-not-run-is-503
  (au-with (application events)
    (let ((entry (first (application-services application))))
      (flet ((state (state) (setf (konbini.app::service-runtime-state entry) state))
             (ask ()
               (let ((seen (length (bz-events-of events "authentication_unavailable"))))
                 (is equal '(503 "service_unavailable") (au-request application :get "/shop/see"))
                 (let ((new (nthcdr seen (bz-events-of events "authentication_unavailable"))))
                   (is = 1 (length new))
                   (list (first (first new)) (bd-field (cddr (first new)) "service")
                         (bd-field (cddr (first new)) "condition"))))))
        (state :draining)
        (unwind-protect (is equal '(:warn "gate" nil) (ask))
          (state :running))
        (is equal '() *au-asked* "it was not asked")
        ;; it stops while it is being asked: what it then signals is no fault
        (setf *au-answer* (lambda (credentials)
                            (declare (ignore credentials))
                            (state :draining)
                            (error 'au-fault)))
        (unwind-protect (is equal '(:warn "gate" "AU-FAULT") (ask))
          (state :running))
        (is equal '() (bz-events-of events "request_failed")))
      ;; before its authenticator was taken
      (setf (konbini.app::application-runtime-service-authenticator application) nil)
      (is equal '(503 "service_unavailable") (au-request application :get "/shop/see")))))

(define-test a-request-refused-in-authentication-takes-no-slot-and-reads-no-body
  (au-with (application events :pairs '(("application.rate-limit.requests-per-minute" . "60")))
    (flet ((refused (count expected answer &rest headers)
             (setf *au-answer* answer)
             (dotimes (index count)
               (multiple-value-bind (given reads)
                   (apply #'au-request application :put "/shop/change" headers)
                 (is equal expected given)
                 (is = 0 reads)))))
      (refused 70 '(403 "forbidden") (au-passing :session :admin? t) (au-origin "https://evil.example"))
      (refused 70 '(403 "forbidden") (au-passing :session :admin? t))
      (refused 70 '(403 "forbidden")
               (lambda (credentials)
                 (declare (ignore credentials))
                 (values :refuse (konbini.lib.http:make-refusal "forbidden"))))
      (refused 1 '(503 "service_unavailable")
               (lambda (credentials)
                 (declare (ignore credentials))
                 (error 'konbini.lib.sqlite:database-busy)))
      ;; the subject's window is whole
      (setf *au-answer* (au-passing :session :admin? t))
      (dotimes (index 60)
        (is equal 200 (au-request application :put "/shop/change" (au-origin))))
      (is equal '(429 "rate_limited") (au-request application :put "/shop/change" (au-origin))))))

;;; The codes a service may not log (MD-LIF-91)

(define-test a-services-log-refuses-the-applications-own-event-codes
  (au-with (application events)
    (let* ((service (service-runtime-service (first (application-services application))))
           (log (sc-service-log-event service))
           (before (length (funcall events))))
      (dolist (code konbini.app::+application-event-codes+)
        (let ((condition (handler-case
                             (funcall log (konbini.lib.logging:make-event 0 :info code))
                           (event-code-reserved (condition) condition))))
          (of-type event-code-reserved condition "~A" code)
          (when (typep condition 'event-code-reserved)
            (is equal (list "gate" code) (list (event-code-reserved-service condition)
                                               (event-code-reserved-code condition))))))
      (is = before (length (funcall events)) "nothing was logged")
      (funcall log (konbini.lib.logging:make-event 0 :info "gate_opened"))
      (is equal '((:info "gate_opened" "service" "gate")) (bz-events-of events "gate_opened")))))

(defun au-source-forms ()
  "The forms of every Lisp file of the system konbini.app."
  (let ((*package* (find-package '#:konbini.app)))
    (mappend #'uiop:read-file-forms
             (remove "lisp" (mapcar #'asdf:component-pathname
                                    (asdf:component-children (asdf:find-system "konbini.app")))
                     :key #'pathname-type :test-not #'equal))))

(defun au-named? (object &rest names)
  "True when OBJECT is a symbol with one of NAMES, in whatever package."
  (and (symbolp object) (member (symbol-name object) names :test #'string=) t))

(defun au-literals (form)
  "Two values: the event codes that FORM, the argument CODE of a report, can be when it is
a string or an IF, COND, CASE or ECASE of strings; and whether that is all it can be."
  (flet ((all (forms)
           (let ((complete? t))
             (values (mappend (lambda (form)
                                (multiple-value-bind (codes known?) (au-literals form)
                                  (unless known? (setf complete? nil))
                                  codes))
                              forms)
                     complete?))))
    (cond ((konbini.lib.logging:event-code? form) (values (list form) t))
          ((atom form) (values '() nil))
          ((and (au-named? (first form) "IF") (= 4 (length form))) (all (cddr form)))
          ((au-named? (first form) "COND") (all (mapcar #'alexandria:lastcar (rest form))))
          ((au-named? (first form) "CASE" "ECASE")
           (all (mapcar #'alexandria:lastcar (cddr form))))
          (t (values '() nil)))))

(defun au-reported (form)
  "Two values, when FORM reports an event: true, and the form of its code. The reports are
the calls of the application's functions that take a code, by name or through FUNCALL or
APPLY, of the function MAKE-APPLICATION is given as :ON-EVENT, and the listener's notice.
A list that has no such argument gives NIL for it."
  (flet ((place (operator)
           (cond ((au-named? operator "%EMIT!" "%LOG!" "LOG-EVENT!") 3)
                 ((au-named? operator "FAILURE-LINE" "%NOTICE") 2)
                 (t nil)))
         (argument (index) (values t (and (alexandria:proper-list-p form) (nth index form)))))
    (let* ((operator (first form))
           (called (and (au-named? operator "FUNCALL" "APPLY") (consp (rest form))
                        (second form)))
           (named (if (and (consp called) (au-named? (first called) "FUNCTION" "QUOTE"))
                      (second called)
                      called)))
      (cond ((place operator) (argument (place operator)))
            ((and called (place named)) (argument (1+ (place named))))
            ((and called
                  (or (au-named? named "ON-EVENT")
                      (and (consp named) (au-named? (first named) "APPLICATION-RUNTIME-ON-EVENT"))))
             (argument 3))
            ((and (au-named? operator "LIST") (eq :notice (second form))) (argument 2))
            ;; a reporting function handed on: what it is called with is not seen
            ((and (au-named? operator "FUNCTION" "QUOTE") (place (second form))) (values t form))
            (t nil)))))

(defun au-text (form)
  "FORM as text, without the packages of its symbols."
  (let ((*print-gensym* nil) (*print-pretty* nil))
    (labels ((bare (form)
               (cond ((consp form) (cons (bare (car form)) (bare (cdr form))))
                     ((and form (symbolp form)) (make-symbol (symbol-name form)))
                     (t form))))
      (prin1-to-string (bare form)))))

(defun au-scan (form name)
  "Two values over FORM and all the forms in it, which stand in the definition NAME: the
event codes reported; and for each report whose code is not known from the source,
(NAME CODE-FORM), as text."
  (let ((codes '())
        (unknown '()))
    (labels ((note (code)
               (multiple-value-bind (literals complete?) (au-literals code)
                 (setf codes (append literals codes))
                 (unless complete?
                   (push (list name (au-text code)) unknown))))
             (walk (form)
               (when (consp form)
                 (multiple-value-bind (report? code) (au-reported form)
                   (when report? (note code)))
                 (walk-list (if (and (au-named? (first form) "FUNCALL" "APPLY")
                                     (consp (rest form)) (consp (second form))
                                     (au-named? (first (second form)) "FUNCTION" "QUOTE"))
                                (cddr form)
                                form))))
             (walk-list (rest)
               (when (consp rest)
                 (walk (car rest))
                 (walk-list (cdr rest)))))
      (walk form)
      (values codes (nreverse unknown)))))

(defun au-scan-source (forms)
  "AU-SCAN over FORMS, the toplevel forms of a source: the codes sorted, each once, and
the reports whose code is not known."
  (let ((codes '())
        (unknown '()))
    (dolist (form forms)
      (multiple-value-bind (found missing)
          (au-scan form (and (consp form) (consp (rest form)) (symbolp (second form))
                             (symbol-name (second form))))
        (setf codes (append found codes)
              unknown (append unknown missing))))
    (values (sort (remove-duplicates codes :test #'string=) #'string<) unknown)))

(define-test the-reader-of-event-codes-sees-each-report-or-says-that-it-cannot
  (flet ((scan (form) (multiple-value-list (au-scan-source (list (list 'defun 'f '(x) form))))))
    (dolist (row '(((%emit! x :info "cache_v2_opened" "k" "not_a_code") "cache_v2_opened")
                   ((apply #'%emit! x :info "one" rest) "one")
                   ((funcall '%emit! x :info "one") "one")
                   ((konbini.lib.logging:log-event! x :info "one") "one")
                   ((apply #'konbini.lib.logging:log-event! x :info "one" rest) "one")
                   ((%log! x :info "one") "one")
                   ((failure-line 0 "one" x x x) "one")
                   ((%notice x "one" x x) "one")
                   ((funcall x (list :notice "one")) "one")
                   ((funcall on-event :info "one") "one")
                   ((apply (application-runtime-on-event x) :info "one" rest) "one")
                   ((let ((y (when x (%emit! x :info "one")))) y) "one")
                   ((%emit! x :info (if x "one" "two")) "one" "two")
                   ((%emit! x :info (cond (x "one") (t (if x "three" "two")))) "one" "three" "two")
                   ((%emit! x :info (ecase x (:a "one") (:b "two"))) "one" "two")))
      (is equal (list (rest row) '()) (scan (first row)) "~S" (first row)))
    ;; what it cannot know is told, with what it does know
    (dolist (row '(((let ((code "one")) (%emit! x :info code)) () "CODE")
                   ((%emit! x :info (or x "one")) () "(OR X \"one\")")
                   ((%emit! x :info (when x "one")) () "(WHEN X \"one\")")
                   ((%emit! x :info (if x "one")) () "(IF X \"one\")")
                   ((%emit! x :info (if x "one" y)) ("one") "(IF X \"one\" Y)")
                   ((%emit! x :info "Not a code") () "\"Not a code\"")
                   ((%emit! x :info) () "NIL")
                   ((funcall (application-runtime-on-event x) :info code) () "CODE")
                   ((funcall on-event :info code) () "CODE")
                   ((apply #'%emit! arguments) () "NIL")
                   ((mapc #'%emit! x y z) () "(FUNCTION %EMIT!)")))
      (destructuring-bind (form codes missing) row
        (is equal (list codes (list (list "F" missing))) (scan form) "~S" form)))))

(define-test the-list-of-the-applications-event-codes-is-what-its-source-reports
  (multiple-value-bind (codes unknown) (au-scan-source (au-source-forms))
    (is equal konbini.app::+application-event-codes+ codes)
    ;; The functions that pass on a code they were given: those of their callers are
    ;; read, and a service's are held to the list by %SERVICE-LOGGER itself. Another
    ;; report whose code the source does not show fails here.
    (is equal '(("%NOTICE" "CODE") ("%EMIT!" "CODE") ("%SERVICE-LOGGER" "(EVENT-CODE EVENT)")
                ("%NOTE-SERVER!" "CODE") ("%SERVE-CONFIGURED!" "CODE") ("%LOG!" "CODE")
                ("%CONSTRUCT-FOR-COMMAND" "CODE"))
        unknown)))
