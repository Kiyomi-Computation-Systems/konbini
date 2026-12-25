(in-package #:konbini.app.tests)

;;;; What the application answers on its listener, as pure decisions (ADR
;;;; 0007, ADR 0003): the request classes, the fixed responses and the response
;;;; to a refusal of the request stages.

;;; classify-request

(define-test http-classify-the-two-health-paths-by-get
  (is eq :health (classify-request :get "/health"))
  (is eq :ready (classify-request :get "/health/ready")))

(define-test http-classify-any-other-method-on-a-health-path-is-not-allowed
  (dolist (method '(:post :put :patch :delete :head :options :trace :connect :propfind))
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

(define-test http-unavailable-response-has-retry-after-and-no-body
  (ht-check-response (unavailable-response) 503
                     '(:retry-after "1" :cache-control "no-store") ""))

(define-test http-not-found-response
  (ht-check-response (not-found-response) 404 '(:cache-control "no-store") ""))

(define-test http-method-not-allowed-response
  (ht-check-response (method-not-allowed-response) 405
                     '(:allow "GET" :cache-control "no-store") ""))

(define-test http-failure-response
  (ht-check-response (failure-response) 500 '(:cache-control "no-store") ""))

(define-test http-every-response-function-returns-a-fresh-response-that-is-a-response
  (dolist (maker (list #'live-response (lambda () (readiness-response :ready))
                       (lambda () (readiness-response :degraded))
                       (lambda () (readiness-response :not-ready))
                       #'unavailable-response #'not-found-response
                       #'method-not-allowed-response #'failure-response))
    (let ((first (funcall maker)))
      (true (response? first))
      (is equal first (funcall maker))
      (false (eq first (funcall maker)))
      (false (eq (second first) (second (funcall maker))))
      ;; Damage the first answer in every way a caller could.
      (setf (first first) 999
            (third first) "changed")
      (setf (second first) (list :x "y"))
      (is equal (funcall maker) (funcall maker))
      (true (response? (funcall maker)))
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
  (true (response? (list 599 '() "body")))
  (true (response? (list 404 (list :content-type "text/plain") "x")))
  (true (response? (list 201 (list :content-type "a" :x-y "b" :allow "") "{}")))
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
  (dolist (status (list 199 100 0 -1 600 999 200.0 "200" nil :ok 201/1000 5/2))
    (false (response? (list status '() "")) "~S" status)))

(define-test http-response-takes-the-status-limits
  (true (response? (list 200 '() "")))
  (true (response? (list 599 '() "")))
  (false (response? (list 199 '() "")))
  (false (response? (list 600 '() ""))))

(define-test http-response-rejects-a-bad-header-plist
  (dolist (bad (list '(:a) '(:a "x" :b) '(:a "x" "y") (list "a" "x") (list 'a "x")
                     (list :a 1) (list :a nil) (list :a :b) (list :a 'sym)
                     (list :a "x" :b 2) (list :a (list "x")) 5 "plist" :keyword
                     (list* :a "x" "dotted") (list :a "x" nil "y")))
    (false (response? (list 200 bad "")) "~S" bad)))

(define-test http-response-rejects-a-body-that-is-not-a-string
  (dolist (bad (list nil :body 5 '(1) #(1 2) #\a '("x")
                     (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0)))
    (false (response? (list 200 '() bad)) "~S" bad)))

;;; refusal-response

(define-test http-refusal-response-has-the-status-of-the-code-and-no-body
  (dolist (row '(("not_found" . 404) ("method_not_allowed" . 405) ("unauthorized" . 401)
                 ("not_acceptable" . 406) ("payload_too_large" . 413)
                 ("unsupported_media_type" . 415) ("precondition_required" . 428)
                 ("malformed_request" . 400) ("validation_error" . 422)))
    (is equal (list (cdr row) '(:cache-control "no-store") "")
        (refusal-response (konbini.lib.http:make-refusal (car row)))
        (car row))))

(define-test http-refusal-response-lists-the-allowed-methods-in-order
  (is equal '(405 (:cache-control "no-store" :allow "GET, HEAD") "")
      (refusal-response (konbini.lib.http:make-refusal "method_not_allowed"
                                                       :allow '(:get :head))))
  (is equal '(405 (:cache-control "no-store" :allow "GET, HEAD, POST, DELETE") "")
      (refusal-response (konbini.lib.http:make-refusal "method_not_allowed"
                                                       :allow '(:get :head :post :delete)))))

(define-test http-refusal-response-has-no-answer-for-a-code-without-a-status
  (is eq nil (refusal-response (konbini.lib.http:make-refusal "no_such_code"))))

(define-test http-refusal-response-checks-its-type
  (fail (refusal-response "not_found") type-error)
  (fail (refusal-response nil) type-error))
