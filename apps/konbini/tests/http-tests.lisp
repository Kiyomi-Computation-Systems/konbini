(in-package #:konbini.app.tests)

;;;; What the application answers on its listener, as pure decisions (ADR
;;;; 0007, ADR 0003): the request classes, the fixed responses and the response
;;;; to a refusal of the request stages.

;;; classify-request

(define-test http-classify-the-two-health-paths-by-get
  (is eq :health (classify-request :get "/health"))
  (is eq :ready (classify-request :get "/health/ready")))

(define-test http-classify-the-two-health-paths-by-head
  (is eq :health (classify-request :head "/health"))
  (is eq :ready (classify-request :head "/health/ready")))

(define-test http-classify-any-other-method-on-a-health-path-is-not-allowed
  (dolist (method '(:post :put :patch :delete :options :trace :connect :propfind))
    (is eq :method-not-allowed (classify-request method "/health"))
    (is eq :method-not-allowed (classify-request method "/health/ready"))))

(define-test http-classify-api-takes-every-method-on-api-and-below
  (dolist (method '(:get :post :put :patch :delete :head :options))
    (dolist (path '("/api" "/api/" "/api/x" "/api/spine-echo/hold" "/api//" "/api/a/b/c/"
                    "/api/%2e" "/api/?"))
      (is eq :api (classify-request method path)))))

(define-test http-classify-everything-else-is-not-found
  (dolist (method '(:get :post :delete))
    (dolist (path '("/health/" "/Health" "/HEALTH" "/health?x" "/health/ready/"
                    "/health/Ready" "/health/ready?x=1" "/health/other" "/health/ready/x"
                    "/health/ready " " /health" "/health " "/healthz" "/health//ready"
                    "/api2" "/apix" "/apix/y" "/Api" "/API/x" "/api?x" "/api#x" "/ api"
                    "api" "api/x" "health" "/" "" "//" "//api" "/x/api" "/x" "/%61pi"
                    "/./health" "/health/." "/health/../health"))
      (is eq :not-found (classify-request method path)
          "~S ~S" method path))))

(define-test http-classify-checks-its-argument-types
  (fail (classify-request "GET" "/health") 'type-error)
  (fail (classify-request nil "/health") 'type-error)
  (fail (classify-request 'get "/health") 'type-error)
  (fail (classify-request :get nil) 'type-error)
  (fail (classify-request :get :health) 'type-error)
  (fail (classify-request :get #\/) 'type-error))

;;; The fixed responses

(defun ht-header (response name)
  "The value of header NAME in RESPONSE, or NIL."
  (getf (second response) name))

(defun ht-check-response (response status headers body)
  "Check RESPONSE against STATUS, the exact header plist HEADERS (compared by
name, with no extra header) and BODY."
  (is = status (first response))
  (is = (length headers) (length (second response)))
  (ht-check-headers response headers)
  (is string= body (third response))
  (is = 3 (length response)))

(defun ht-check-headers (response headers)
  "Check every name and value of the plist HEADERS in RESPONSE."
  (serapeum:nlet next ((rest headers))
    (unless (endp rest)
      (is equal (second rest) (ht-header response (first rest))
          "header ~S" (first rest))
      (true (stringp (ht-header response (first rest))))
      (next (cddr rest)))))

(define-test http-live-response-is-byte-exact
  (ht-check-response (live-response) 200
                     '(:content-type "application/json" :cache-control "no-store")
                     "{\"status\":\"live\"}"))

(define-test http-readiness-response-ready
  (ht-check-response (readiness-response :ready) 200
                     '(:content-type "application/json" :cache-control "no-store")
                     "{\"status\":\"ready\"}"))

(define-test http-readiness-response-degraded
  (ht-check-response (readiness-response :degraded) 200
                     '(:content-type "application/json" :cache-control "no-store")
                     "{\"status\":\"ready\",\"degraded\":true}"))

(define-test http-readiness-response-not-ready
  (ht-check-response (readiness-response :not-ready) 503
                     '(:content-type "application/json" :cache-control "no-store")
                     "{\"status\":\"not_ready\"}"))

(define-test http-readiness-response-refuses-anything-else
  (dolist (bad '(:live :unknown nil t "ready" 0 :READY-X))
    (fail (readiness-response bad) 'type-error)))

(define-test http-every-response-function-returns-a-fresh-response-that-is-a-response
  (dolist (maker (list #'live-response (lambda () (readiness-response :ready))
                       (lambda () (readiness-response :degraded))
                       (lambda () (readiness-response :not-ready))))
    ;; response? is what a handler may answer: a 503 of the application's own
    ;; is not one
    (let* ((first (funcall maker))
           (status (first first)))
      (is eq (< status 400) (response? first))
      (is equal first (funcall maker))
      (false (eq first (funcall maker)))
      (false (eq (second first) (second (funcall maker))))
      ;; Damage the first answer in every way a caller could.
      (setf (first first) 999
            (third first) "changed")
      (setf (second first) (list :x "y"))
      (is equal (funcall maker) (funcall maker))
      (is eq (< status 400) (response? (funcall maker)))
      (is = 3 (length (funcall maker)))
      (true (/= 999 (first (funcall maker)))))))

(define-test http-the-health-bodies-hold-nothing-but-their-status
  (dolist (response (list (live-response) (readiness-response :ready)
                          (readiness-response :degraded) (readiness-response :not-ready)))
    (false (search "service" (third response)))
    (false (search "spine" (third response)))
    (false (search "/" (third response)))))

;;; response?

(define-test http-response-accepts-what-a-handler-may-return
  (true (response? (list 200 '() "")))
  (true (response? (list 399 '() "body")))
  (true (response? (list 302 (list :content-type "text/plain") "x")))
  (true (response? (list 201 (list :content-type "a" :x-y "b" :allow "GET") "{}")))
  (true (response? (list 200 '() (make-string 3 :initial-element #\a)))))

(define-test http-response-rejects-what-is-not-a-list-of-three
  (dolist (bad (list nil 200 "x" :x '(200) '(200 ()) '(200 () "" extra)
                     (list* 200 '() "")                ; improper: (200 NIL . "")
                     (list* 200 '() "x" "tail")        ; improper after three
                     (vector 200 '() "")))
    (false (response? bad) "~S" bad)))

(define-test http-response-rejects-a-circular-list
  (let ((circular (list 200 '() "")))
    (setf (cdr (last circular)) circular)
    (false (response? circular))))

(define-test http-response-rejects-a-status-out-of-range-or-not-an-integer
  (dolist (status (list 199 100 0 -1 400 404 500 599 600 999 200.0 "200" nil :ok 201/1000 5/2))
    (false (response? (list status '() "")) "~S" status)))

(define-test http-response-takes-the-status-limits
  (true (response? (list 200 '() "")))
  (true (response? (list 399 '() "")))
  (false (response? (list 199 '() "")))
  (false (response? (list 400 '() ""))))

(define-test http-response-rejects-a-bad-header-plist
  (dolist (bad (list '(:a) '(:a "x" :b) '(:a "x" "y") (list "a" "x") (list 'a "x")
                     (list :a 1) (list :a nil) (list :a :b) (list :a 'sym)
                     (list :a "x" :b 2) (list :a (list "x")) 5 "plist" :keyword
                     (list* :a "x" "dotted") (list :a "x" nil "y")))
    (false (response? (list 200 bad "")) "~S" bad)))

(define-test http-response-rejects-a-header-name-with-a-lowercase-letter
  (dolist (headers (list (list :|Cache-Control| "public") (list :|cache-control| "public")
                         (list :|Content-Type| "a") (list :|CONTENT-LENGTh| "0")
                         (list :x-a "1" :|X-b| "2")))
    (false (response? (list 200 headers "")) "~S" headers)))

(define-test http-response-rejects-a-header-name-given-twice
  (dolist (headers '((:x-a "1" :x-a "2") (:x-a "1" :x-a "1")
                     (:cache-control "a" :etag "b" :cache-control "c")))
    (false (response? (list 200 headers "")) "~S" headers)))

(define-test http-response-rejects-an-empty-header-value
  (dolist (headers '((:allow "") (:cache-control "") (:x-a "1" :x-b "")))
    (false (response? (list 200 headers "")) "~S" headers)))

;;; The body, by the operation's kind

(defun ht-octets (&rest octets)
  (make-array (length octets) :element-type '(unsigned-byte 8) :initial-contents octets))

(define-test http-response-of-a-non-json-operation-takes-nil-a-string-or-octets
  (dolist (body (list nil "" "x" (ht-octets) (ht-octets 0 255)))
    (true (response? (list 200 '() body)) "~S" body)
    (true (response? (list 200 '() body) :non-json) "~S" body))
  (dolist (bad (list :body 5 '(1) (vector 1 2) #\a '("x")))
    (false (response? (list 200 '() bad) :non-json) "~S" bad)))

(define-test http-response-of-another-kind-takes-nil-or-a-json-value
  (dolist (body (list nil "x" 5 :true :null (vector 1 2)
                      (konbini.lib.json:json-object-from-alist (list (cons "a" 1)))))
    (true (response? (list 200 '() body) :normal) "~S" body))
  (dolist (bad (list '(1 2) 'symbol :other #\a (cons 1 2)))
    (false (response? (list 200 '() bad) :normal) "~S" bad)))

(define-test http-handler-response-writes-a-json-body-and-labels-it
  (is equal (list 201 '(:content-type "application/json" :x-a "b") "\"text\"")
      (let ((response (handler-response (list 201 '(:content-type "text/plain" :x-a "b") "text")
                                        :normal)))
        (list (first response) (second response)
              (third response))))
  (is equal (list 204 '(:x-a "b") nil)
      (handler-response (list 204 '(:x-a "b") nil) :normal))
  (is equal (list 200 '(:content-type "text/plain") "\"text\"")
      (handler-response (list 200 '(:content-type "text/plain") "\"text\"") :non-json))
  (is eq nil (handler-response (list 200 '() '(1)) :normal))
  (is eq nil (handler-response "no" :non-json)))

;;; A 204 has headers and no content (Phase 3, WP8)

(define-test http-response-of-a-204-takes-headers-and-neither-a-body-nor-a-media-type
  (dolist (kind '(:normal :non-json))
    (dolist (headers '(() (:etag "\"v2\"") (:etag "\"v2\"" :x-a "b")))
      (true (response? (list 204 headers nil) kind) "~S ~S" kind headers)
      (is equal (list 204 headers nil) (handler-response (list 204 headers nil) kind)))
    ;; an empty text is a body too
    (dolist (body (list "" "x" (ht-octets) (ht-octets 1)))
      (false (response? (list 204 '() body) :non-json) "~S" body))
    (dolist (body (list "x" :null :true 0 (vector) (konbini.lib.json:json-object)))
      (false (response? (list 204 '() body) :normal) "~S" body)
      (is eq nil (handler-response (list 204 '() body) :normal) "~S" body))
    (false (response? (list 204 '(:content-type "application/json") nil) kind))
    (false (response? (list 204 '(:etag "\"v2\"" :content-type "text/plain") nil) kind)))
  ;; not a rule of the others
  (true (response? (list 200 '(:content-type "text/plain") nil))))

(define-test http-response-of-a-304-takes-neither-a-body-nor-a-media-type
  (true (response? (list 304 '(:etag "\"v2\"") nil)))
  (dolist (body (list "" "x" (ht-octets) (ht-octets 1)))
    (false (response? (list 304 '() body)) "~S" body))
  (false (response? (list 304 '() :null) :normal))
  (false (response? (list 304 '(:content-type "text/plain") nil))))

(define-test http-response-of-a-205-has-no-content
  ;; RFC 9110, 15.3.6; a content of length 0 is what it allows
  (dolist (body (list nil "" (ht-octets)))
    (true (response? (list 205 '() body)) "~S" body))
  (dolist (body (list "x" (ht-octets 1)))
    (false (response? (list 205 '() body)) "~S" body))
  (true (response? (list 205 '() nil) :normal))
  ;; an empty text is written as JSON with its quotes
  (dolist (body (list "" "x" 0 (vector)))
    (false (response? (list 205 '() body) :normal) "~S" body)))

;;; problem-response

(define-test http-problem-response-is-the-problem-with-its-headers
  (let* ((catalog (konbini.lib.http:read-problem-catalog (application-problems)))
         (identifier "01890a5d-ac96-774b-bcce-b302099a8057")
         (problem (konbini.lib.http:make-problem catalog "not_found" identifier)))
    (destructuring-bind (status headers body) (problem-response problem)
      (is = 404 status)
      (is equal '(:content-type "application/problem+json" :cache-control "no-store") headers)
      (true (search "\"code\":\"not_found\"" body)))
    (is equal '(:content-type "application/problem+json" :cache-control "no-store"
                :allow "GET, HEAD, DELETE" :retry-after "12")
        (second (problem-response problem :allow '(:get :head :delete) :retry-after 12)))))

(define-test http-the-application-catalog-holds-the-codes-it-answers-with
  (let ((catalog (konbini.lib.http:read-problem-catalog (application-problems))))
    (dolist (code (append (mapcar #'car konbini.lib.http:+required-problems+)
                          '("service_unavailable")))
      (true (konbini.lib.http:find-catalog-entry catalog code) code))))

(define-test http-only-a-401-carries-a-challenge
  (let* ((catalog (konbini.lib.http:read-problem-catalog (application-problems)))
         (identifier "00000000-0000-7000-8000-000000000001"))
    (dolist (entry (application-problems))
      (let* ((code (getf entry :code))
             (problem (konbini.lib.http:make-problem catalog code identifier))
             (headers (second (problem-response problem))))
        (is equal (if (= 401 (getf entry :status)) "Bearer" nil)
            (getf headers :www-authenticate)
            code)))))

(define-test http-a-catalog-without-a-code-the-application-answers-with-is-refused
  (dolist (code '("malformed_request" "unauthorized" "insecure_transport" "not_found"
                  "method_not_allowed" "payload_too_large" "rate_limited"
                  "request_header_fields_too_large" "internal_error" "service_unavailable"))
    (let ((without (remove code (application-problems)
                           :key (lambda (entry) (getf entry :code)) :test #'string=))
          (wrong (mapcar (lambda (entry)
                           (if (string= code (getf entry :code))
                               (list* :status 418 (alexandria:remove-from-plist entry :status))
                               entry))
                         (application-problems))))
      (is eq nil (konbini.app::read-application-catalog without) code)
      (is eq nil (konbini.app::read-application-catalog wrong) code))))

(define-test http-the-boot-check-names-every-code-the-application-answers-with
  ;; The library requires some of these itself (unauthorized and
  ;; payload_too_large among them), so only the list tells that the
  ;; application holds them to their status too.
  (dolist (row '(("malformed_request" . 400) ("unauthorized" . 401)
                 ("insecure_transport" . 403) ("not_found" . 404)
                 ("method_not_allowed" . 405) ("payload_too_large" . 413)
                 ("rate_limited" . 429) ("request_header_fields_too_large" . 431)
                 ("internal_error" . 500) ("service_unavailable" . 503)))
    (is equal (cdr row)
        (cdr (assoc (car row) (konbini.app::%application-problem-statuses) :test #'string=))
        (car row))))
