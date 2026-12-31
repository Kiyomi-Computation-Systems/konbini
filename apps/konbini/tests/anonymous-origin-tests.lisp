(in-package #:konbini.app.tests)

;;;; The Origin of an unsafe request that needs no authentication (Phase 3 plan, decision 23). First
;;;; the decision alone, then AO, an application of operations of every method, then the sign-in of
;;;; the full profile's Koseki on a real listener. Helpers are prefixed AO-.

(defparameter *ao-foreign-origins*
  (list "https://evil.example" "null" "" "http://konbini.example" "HTTPS://konbini.example"
        "https://KONBINI.example" "https://konbini.example/" "https://konbini.example:443"
        "https://konbini.example.evil" "https://konbini.exampl" "https://a.konbini.example"
        "https://konbini.example,https://konbini.example")
  "Values of Origin that are not +ST-ORIGIN+ character for character.")

(define-test a-foreign-origin-is-refused-without-a-session-too-and-an-absent-one-is-not
  ;; WATCHED: refuse an absent one
  (flet ((fault (method origin)
           (konbini.app::anonymous-origin-fault method origin +st-origin+)))
    (is equal nil (fault :post nil))
    (is equal nil (fault :post +st-origin+))
    (is equal nil (fault :get "https://evil.example"))
    (is equal nil (fault :head "https://evil.example"))
    (dolist (method '(:post :put :patch :delete))
      (dolist (origin *ao-foreign-origins*)
        (is equal "mismatch" (fault method origin) "~S ~S" method origin)))))

;;; AO

(defvar *ao-calls* '()
  "What the operations of AO did, newest first: :ADMITTED by the budget, or :HANDLED.")

(defun ao-operations ()
  "Public operations of each method; ENTER, public, with a JSON body and a budget, as a sign-in
has; and KEPT, the same without the budget, for a principal."
  (flet ((operation (id method &rest keys)
           (apply #'st-operation id method (concatenate 'string "/" id)
                  (append keys
                          (list :kind :non-json
                                :stages (list :handler (lambda (&rest arguments)
                                                         (declare (ignore arguments))
                                                         (push :handled *ao-calls*)
                                                         (list 200 '() "done"))))))))
    (list (operation "look" :get)
          (operation "mark" :post)
          (operation "fill" :put)
          (operation "mend" :patch :body :merge-patch)
          (operation "drop" :delete)
          (operation "enter" :post
                     :kind :normal :body :json :facts '(:budget :after-parse)
                     :stages (list :budget-admission (lambda (&rest arguments)
                                                       (declare (ignore arguments))
                                                       (push :admitted *ao-calls*)
                                                       (values :pass nil))
                                   :budget-release (constantly nil)
                                   :handler (lambda (&rest arguments)
                                              (declare (ignore arguments))
                                              (push :handled *ao-calls*)
                                              (list 200 '() (konbini.lib.json:json-object)))))
          (operation "kept" :post
                     :kind :normal :body :json :authentication :required
                     :stages (list :handler (lambda (&rest arguments)
                                              (declare (ignore arguments))
                                              (push :handled *ao-calls*)
                                              (list 200 '() (konbini.lib.json:json-object))))))))

(defun ao-call-with-application (function &rest pairs)
  "Call FUNCTION with a started application of AO, configured with PAIRS besides, that takes
1024 octets of a body, and the reader of its events."
  (multiple-value-bind (on-event events) (bz-events-recorder)
    (let* ((profile (st-profile #'ao-operations))
           (application
             (make-application
              profile
              (st-assemble-profile-configuration
               profile
               :reader (lambda ()
                         (mapcar (lambda (pair)
                                   (cons (konbini.lib.config:environment-name (car pair))
                                         (cdr pair)))
                                 (st-allowing-insecure
                                  (cons '("application.request.max-body-bytes" . "1024") pairs)))))
              :listen-function (dp-null-listen-function) :clock (constantly 5000)
              :on-event on-event :authenticator #'st-authenticate)))
      (is equal '(:running ())
          (list (start-application! application) (bz-events-of events "startup_refused")))
      (unwind-protect (funcall function application events)
        (stop-application! application)))))

(defun ao-request (application method path &rest headers)
  "Three values: the status, with the code when the answer is a Problem; how often the body was
read; and the response. *AO-CALLS* then holds the calls of this request."
  (setf *ao-calls* '())
  (let* ((reads 0)
         (chunks (list (st-octets "{}")))
         (response (handle-request! application method (concatenate 'string "/api/v1/st" path)
                                    :headers headers :peer-address "127.0.0.1"
                                    :read-chunk (lambda ()
                                                  (when chunks (incf reads))
                                                  (pop chunks)))))
    (values (if (= 200 (first response)) 200 (dp-summary response)) reads response)))

(defun ao-body-without-identifier (response)
  "The text of the Problem RESPONSE, with ID in place of its request identifier."
  (uiop:frob-substrings (third response) (list (dp-header response :x-request-id)) "ID"))

(alexandria:define-constant +ao-json+ '("content-type" . "application/json") :test #'equal)

(define-test the-origin-is-held-to-every-unsafe-operation-that-needs-no-authentication
  (ao-call-with-application
   (lambda (application events)
     (flet ((refused (method path &rest headers)
              (let ((seen (length (bz-events-of events "origin_refused"))))
                (multiple-value-bind (answer reads response)
                    (apply #'ao-request application method path headers)
                  (is equal '(403 "forbidden") answer "~S ~S ~S" method path headers)
                  (is = 0 reads "~S ~S ~S" method path headers)
                  (is equal '() *ao-calls* "~S ~S ~S" method path headers)
                  (is equal (list (list :warn "origin_refused" "service" "st" "request_id"
                                        (dp-header response :x-request-id) "reason" "mismatch"))
                      (nthcdr seen (bz-events-of events "origin_refused"))
                      "~S ~S ~S" method path headers))))
            (passes (method path &rest headers)
              (let ((seen (length (bz-events-of events "origin_refused"))))
                (is equal 200 (apply #'ao-request application method path headers)
                    "~S ~S ~S" method path headers)
                (is eq :handled (first *ao-calls*) "~S ~S ~S" method path headers)
                (is = seen (length (bz-events-of events "origin_refused"))
                    "~S ~S ~S" method path headers))))
       (dolist (row (list (list* :post "/mark" +ao-json+) (list* :put "/fill" +ao-json+)
                          (list* :delete "/drop" +ao-json+) (list* :post "/enter" +ao-json+)
                          (list* :patch "/mend"
                                 '("content-type" . "application/merge-patch+json"))))
         (destructuring-bind (method path . type) row
           (dolist (origin *ao-foreign-origins*)
             (refused method path type (au-origin origin)))
           ;; two lines are no origin, whichever of them is the allowed one
           (refused method path type (au-origin) (au-origin))
           (refused method path type (au-origin) (au-origin "https://evil.example"))
           (passes method path type)
           (passes method path type (au-origin))
           (passes method path type (cons "referer" "https://evil.example/"))
           ;; a credential that nobody reads changes nothing
           (refused method path type (au-origin "null") (st-credential :api-token))))
       (dolist (method '(:get :head))
         (passes method "/look")
         (passes method "/look" (au-origin "https://evil.example")))
       (false (st-holds? (funcall events) "evil") "the header's value is not logged")))))

(define-test the-origin-without-a-session-is-looked-at-before-the-framing-and-the-budget
  (ao-call-with-application
   (lambda (application events)
     (let ((defects (list (list '(413 "payload_too_large") +ao-json+ '("content-length" . "1025"))
                          (list '(415 "unsupported_media_type") '("content-type" . "text/plain"))
                          (list '(406 "not_acceptable") +ao-json+ '("accept" . "text/html"))))
           (evil (au-origin "https://evil.example")))
       (dolist (defect defects)
         (destructuring-bind (answer &rest headers) defect
           ;; without authentication the Origin comes first
           (is equal answer (apply #'ao-request application :post "/enter" headers))
           (is equal answer (apply #'ao-request application :post "/enter" (au-origin) headers))
           (is equal '(403 "forbidden")
               (apply #'ao-request application :post "/enter" evil headers)
               "before ~S" answer)
           ;; with it the framing does, as before
           (is equal answer
               (apply #'ao-request application :post "/kept" evil (st-credential :session) headers)
               "~S before the session's" answer)))
       (is = 3 (length (bz-events-of events "origin_refused")))
       ;; an operation that authenticates asks who it is first, and looks at the Origin once
       (is equal '(401 "unauthorized") (ao-request application :post "/kept" +ao-json+ evil))
       (is = 3 (length (bz-events-of events "origin_refused")))
       (is equal '(403 "forbidden")
           (ao-request application :post "/kept" +ao-json+ evil (st-credential :session)))
       (is = 4 (length (bz-events-of events "origin_refused")))
       (is equal 200 (ao-request application :post "/kept" +ao-json+ evil
                                 (st-credential :api-token)))
       (is = 4 (length (bz-events-of events "origin_refused")))
       ;; the budget is taken by a request that passes, and by no other
       (is equal 200 (ao-request application :post "/enter" +ao-json+ (au-origin)))
       (is equal '(:handled :admitted) *ao-calls*)
       ;; where no operation is found there is none to protect
       (is equal '(404 "not_found") (ao-request application :post "/nothing" evil))
       (is equal '(405 "method_not_allowed") (ao-request application :post "/look" evil))
       (is = 4 (length (bz-events-of events "origin_refused")))))))

(define-test the-origin-without-a-session-is-looked-at-after-the-transport-rules
  (ao-call-with-application
   (lambda (application events)
     (let ((evil (au-origin "https://evil.example"))
           (client '("x-forwarded-for" . "203.0.113.9")))
       (is equal '(400 "malformed_request")
           (ao-request application :post "/mark" evil '("x-forwarded-proto" . "https")))
       (is equal '(403 "insecure_transport")
           (ao-request application :post "/mark" evil client '("x-forwarded-proto" . "http")))
       (is equal '() (bz-events-of events "origin_refused"))
       (is equal '(403 "forbidden")
           (ao-request application :post "/mark" evil client '("x-forwarded-proto" . "https")))
       (is = 1 (length (bz-events-of events "origin_refused")))))
   '("application.transport.allow-insecure" . "false")
   '("application.proxy.trusted-addresses" . "127.0.0.1")))

(define-test the-body-of-a-refused-origin-does-not-say-what-refused-it
  ;; it is the body of a principal without the permission, and of a session's foreign Origin
  (ao-call-with-application
   (lambda (application events)
     (declare (ignore events))
     (flet ((body (path &rest headers)
              (ao-body-without-identifier
               (nth-value 2 (apply #'ao-request application :post path +ao-json+
                                   (au-origin "https://evil.example") headers)))))
       (let ((anonymous (body "/enter")))
         (is equal (body "/kept" (st-credential :session)) anonymous)
         (true (search "\"code\":\"forbidden\"" anonymous))
         (false (search "rigin" anonymous))
         ;; nobody is authenticated: the text claims no subject
         (false (search "authenticated" anonymous :test #'char-equal))
         (false (search "subject" anonymous :test #'char-equal))
         (false (search "issues" anonymous)))))))

(defun au-add-password-account! (application path)
  "Put the account hana, whose password is *KS-PASSWORD*, into the database at PATH. One real hash."
  (let ((connection (konbini.lib.sqlite:open-connection! path :worker)))
    (unwind-protect
         (konbini.service.koseki:with-hash-slot
             (slot (konbini.service.koseki:koseki-password-hasher
                    (spine-service application "koseki")))
           (is eq :created
               (konbini.service.koseki:provision-account!
                connection :subject "0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c08" :login-name "hana"
                           :display-name "hana" :permissions '()
                           :phc (konbini.service.koseki:hash-password
                                 slot (konbini.service.koseki:make-password (symbol-value '*ks-password*)))
                           :event-id "0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c09"
                           :now (funcall (konbini.app::application-runtime-wall-clock
                                          application)))))
      (konbini.lib.sqlite:close-connection! connection))))

(define-test the-sign-in-refuses-a-foreign-origin-on-a-listener-as-the-document-says
  (au-call-with-full
   (lambda (application port events path)
     (au-add-password-account! application path)
     (let ((recorder (make-ct-recorder :document (ct-document port)))
           (good (format nil "{\"login_name\":\"hana\",\"password\":\"~A\"}" (symbol-value '*ks-password*)))
           (wrong "{\"login_name\":\"hana\",\"password\":\"no\"}"))
       (flet ((sign-in (status body &rest headers)
                (ct-check! recorder port :post "/api/v1/accounts/sessions" status
                           "accounts.createSession"
                           :headers (apply #'ct-post-headers headers) :body body)))
         ;; more wrong passwords than the budget holds: none of them is counted
         (dotimes (index 5)
           (sign-in 403 wrong (cons "Origin" "https://evil.example")))
         (sign-in 403 good (cons "Origin" "null"))
         (sign-in 403 good (ct-origin) (ct-origin))
         (is = 7 (length (bz-events-of events "origin_refused")))
         (sign-in 201 good)
         (sign-in 201 good (ct-origin))
         (sign-in 401 wrong (ct-origin))
         (is = 7 (length (bz-events-of events "origin_refused"))))))))
