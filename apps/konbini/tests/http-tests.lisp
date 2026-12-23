(in-package #:konbini.app.tests)

;;;; What the application answers on its listener, as pure decisions (ADR
;;;; 0007, ADR 0003): the request classes, the fixed responses and the route
;;;; table of the enabled services.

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

;;; make-route-table

(defun ht-handler (&optional tag)
  "A fresh handler function that answers TAG."
  (lambda (&rest arguments) (declare (ignore arguments)) tag))

(defun ht-reason-of (services)
  "The reason and the service of the ROUTES-INVALID that MAKE-ROUTE-TABLE
signals for SERVICES, as a list, or :NONE when it builds a table."
  (handler-case (progn (make-route-table services) :none)
    (routes-invalid (condition)
      (list (routes-invalid-reason condition) (routes-invalid-service condition)))))

(define-test http-route-table-of-nothing-is-empty
  (is = 0 (route-table-count (make-route-table '())))
  (is = 0 (route-table-count (make-route-table (list (cons "a" '()) (cons "b" '())))))
  (true (route-table? (make-route-table '())))
  (false (route-table? (list "x"))))

(define-test http-route-table-puts-each-route-under-api-service-and-path
  (let* ((get-hold (ht-handler :get-hold))
         (post-hold (ht-handler :post-hold))
         (deep (ht-handler :deep))
         (table (make-route-table
                 (list (cons "spine-echo" (list (list :get "/hold" get-hold)
                                                (list :post "/hold" post-hold)
                                                (list :delete "/a-1/b-2" deep)))))))
    (is = 3 (route-table-count table))
    (multiple-value-bind (handler service) (find-route table :get "/api/spine-echo/hold")
      (is eq get-hold handler)
      (is string= "spine-echo" service))
    (is eq post-hold (find-route table :post "/api/spine-echo/hold"))
    (is eq deep (find-route table :delete "/api/spine-echo/a-1/b-2"))))

(define-test http-route-table-accepts-every-method-of-the-list
  (let ((table (make-route-table
                (list (cons "s" (mapcar (lambda (method) (list method "/r" (ht-handler method)))
                                        '(:get :post :put :patch :delete)))))))
    (is = 5 (route-table-count table))
    (dolist (method '(:get :post :put :patch :delete))
      (is eq method (funcall (find-route table method "/api/s/r"))))))

(define-test http-route-table-accepts-the-characters-of-the-path-rule
  (dolist (path '("/a" "/0" "/-" "/a-b" "/a/b" "/abcdefghijklmnopqrstuvwxyz0123456789-"
                  "/a/-/0" "/--"))
    (is eq :none (ht-reason-of (list (cons "s" (list (list :get path (ht-handler)))))) "~S" path)))

(define-test http-route-table-rejects-each-path-that-breaks-the-rule
  (dolist (path (list "A" "/A" "/aB" "/Hold" "/a//b" "//" "//a" "/a//" "/a/" "/hold/" "/"
                      "" "hold" "a/b" " /a" "/a " "/a b" "/." "/a.b" "/%" "/a%2fb" "/%41"
                      "/a_b" "/a?b" "/a#b" "/a:b" "/a+b" "/a~b" "/é" "/a\\b" "/a*b"
                      (format nil "/~C" (code-char 0))
                      (format nil "/~C" (code-char 127))
                      (concatenate 'string "/a" (string #\Newline))))
    (is equal '(:invalid-path "s")
        (ht-reason-of (list (cons "s" (list (list :get path (ht-handler))))))
        "~S" path)))

(define-test http-route-table-rejects-a-path-that-is-not-a-string
  (dolist (path (list nil :hold 'hold 5 #\a '("/a") #(#\/ #\a)))
    (is equal '(:invalid-path "s")
        (ht-reason-of (list (cons "s" (list (list :get path (ht-handler))))))
        "~S" path)))

(define-test http-route-table-reports-a-routes-value-that-is-not-a-list
  (dolist (routes (list :x 5 "routes" 'sym (vector 1)
                        (list* (list :get "/a" (ht-handler)) :dotted)
                        (list* (list :get "/a" (ht-handler)) (list :x) 5)))
    (is equal '(:not-a-list "svc") (ht-reason-of (list (cons "svc" routes))) "~S" routes)))

(define-test http-route-table-reports-a-circular-routes-list
  (let ((routes (list (list :get "/a" (ht-handler)))))
    (setf (cdr (last routes)) routes)
    (is equal '(:not-a-list "svc") (ht-reason-of (list (cons "svc" routes))))))

(define-test http-route-table-reports-a-malformed-route
  (dolist (route (list nil :x "route" 5 '(:get) '(:get "/a") '(:get "/a" f g)
                       (list :get "/a" (ht-handler) nil)
                       (list* :get "/a" #'identity)     ; improper
                       (vector :get "/a" #'identity)))
    (is equal '(:malformed-route "svc") (ht-reason-of (list (cons "svc" (list route))))
        "~S" route)))

(define-test http-route-table-reports-an-unknown-method
  (dolist (method (list :head :options :trace :connect :GET2 nil "GET" 'get 5 t))
    (is equal '(:unknown-method "svc")
        (ht-reason-of (list (cons "svc" (list (list method "/a" (ht-handler))))))
        "~S" method)))

(define-test http-route-table-reports-a-handler-that-is-not-a-function
  (dolist (handler (list nil 'identity "f" 5 :f '(lambda ()) t))
    (is equal '(:not-a-function "svc")
        (ht-reason-of (list (cons "svc" (list (list :get "/a" handler)))))
        "~S" handler)))

(define-test http-route-table-reports-a-duplicate-method-and-path-in-one-service
  (let ((one (ht-handler 1)) (two (ht-handler 2)))
    (is equal '(:duplicate-route "svc")
        (ht-reason-of (list (cons "svc" (list (list :get "/a" one) (list :get "/a" two)))))))
  (is equal '(:duplicate-route "svc")
      (ht-reason-of (list (cons "svc" (list (list :get "/a" (ht-handler))
                                            (list :post "/b" (ht-handler))
                                            (list :get "/a" (ht-handler)))))))
  (let ((same (ht-handler)))
    (is equal '(:duplicate-route "svc")
        (ht-reason-of (list (cons "svc" (list (list :get "/a" same) (list :get "/a" same))))))))

(define-test http-route-table-allows-one-path-under-two-methods
  (let ((table (make-route-table
                (list (cons "svc" (list (list :get "/a" (ht-handler))
                                        (list :post "/a" (ht-handler))))))))
    (is = 2 (route-table-count table))))

(define-test http-route-table-allows-the-same-relative-route-in-two-services
  (let* ((one (ht-handler 1)) (two (ht-handler 2))
         (table (make-route-table (list (cons "alpha" (list (list :get "/a" one)))
                                        (cons "beta" (list (list :get "/a" two)))))))
    (is = 2 (route-table-count table))
    (multiple-value-bind (handler service) (find-route table :get "/api/alpha/a")
      (is eq one handler)
      (is string= "alpha" service))
    (multiple-value-bind (handler service) (find-route table :get "/api/beta/a")
      (is eq two handler)
      (is string= "beta" service))))

(define-test http-route-table-first-problem-in-a-route-wins
  ;; Order: malformed, method, path, function, duplicate.
  (is equal '(:unknown-method "s")
      (ht-reason-of (list (cons "s" (list (list :head "BAD" nil))))))
  (is equal '(:invalid-path "s")
      (ht-reason-of (list (cons "s" (list (list :get "BAD" nil))))))
  (is equal '(:not-a-function "s")
      (ht-reason-of (list (cons "s" (list (list :get "/ok" nil))))))
  (is equal '(:malformed-route "s")
      (ht-reason-of (list (cons "s" (list (list :head "BAD")))))))

(define-test http-route-table-first-problem-in-the-routes-wins
  (is equal '(:invalid-path "s")
      (ht-reason-of (list (cons "s" (list (list :get "/a" (ht-handler))
                                          (list :get "BAD" (ht-handler))
                                          (list :head "/b" (ht-handler))
                                          :malformed)))))
  (is equal '(:unknown-method "s")
      (ht-reason-of (list (cons "s" (list (list :head "/b" (ht-handler))
                                          (list :get "BAD" (ht-handler)))))))
  ;; A duplicate that comes before a malformed route still wins.
  (is equal '(:duplicate-route "s")
      (ht-reason-of (list (cons "s" (list (list :get "/a" (ht-handler))
                                          (list :get "/a" (ht-handler))
                                          :malformed))))))

(define-test http-route-table-names-the-first-service-that-has-a-problem
  (is equal '(:invalid-path "second")
      (ht-reason-of (list (cons "first" (list (list :get "/a" (ht-handler))))
                          (cons "second" (list (list :get "A" (ht-handler))))
                          (cons "third" :not-a-list))))
  (is equal '(:not-a-list "first")
      (ht-reason-of (list (cons "first" 5)
                          (cons "second" (list (list :get "A" (ht-handler))))))))

(define-test http-route-table-signals-the-condition-with-reason-and-service
  (handler-case (make-route-table (list (cons "svc-x" :nope)))
    (routes-invalid (condition)
      (is eq :not-a-list (routes-invalid-reason condition))
      (is string= "svc-x" (routes-invalid-service condition))
      (true (search "svc-x" (princ-to-string condition))))
    (:no-error (table) (declare (ignore table)) (true nil "no condition"))))

(define-test http-route-table-refuses-services-that-are-not-a-list-of-named-conses
  (dolist (bad (list :x 5 "services" 'sym (vector 1)
                     (list* (cons "a" '()) :dotted)
                     (list :not-a-cons)
                     (list nil)
                     (list (cons :symbol-name '()))
                     (list (cons 5 '()))
                     (list (cons nil '()))
                     (list (cons "ok" '()) (cons 'bad '()))))
    (fail (make-route-table bad) 'type-error)))

(define-test http-route-table-checks-all-service-names-before-any-routes
  ;; The second name is not a string: a TYPE-ERROR, not the invalid route of the first.
  (fail (make-route-table (list (cons "a" :not-a-list) (cons :b '()))) 'type-error))

(define-test http-route-table-keeps-nothing-of-the-callers-lists
  (let* ((handler (ht-handler :kept))
         (path (copy-seq "/hold"))
         (name (copy-seq "svc"))
         (route (list :get path handler))
         (routes (list route))
         (service (cons name routes))
         (services (list service))
         (table (make-route-table services)))
    ;; Damage every cons and string the caller owns.
    (setf (first route) :post
          (second route) "/changed"
          (third route) (ht-handler :other)
          (first routes) (list :delete "/gone" (ht-handler))
          (cdr service) '()
          (car service) "other"
          (first services) (cons "zzz" '()))
    (setf (char path 1) #\x
          (char name 0) #\q)
    (is = 1 (route-table-count table))
    (multiple-value-bind (found service-name) (find-route table :get "/api/svc/hold")
      (is eq handler found)
      (is string= "svc" service-name))
    (false (find-route table :post "/api/svc/hold"))
    (false (find-route table :get "/api/svc/changed"))
    (false (find-route table :get "/api/qvc/hold"))
    (false (find-route table :get "/api/svc/xold"))))

(define-test http-route-table-service-name-answered-is-not-the-callers-string
  (let* ((name (copy-seq "svc"))
         (table (make-route-table (list (cons name (list (list :get "/a" (ht-handler))))))))
    (multiple-value-bind (handler service) (find-route table :get "/api/svc/a")
      (declare (ignore handler))
      (false (eq service name))
      (is string= "svc" service))))

(define-test http-route-table-is-not-changed-by-a-failed-build
  (let ((services (list (cons "a" (list (list :get "/ok" (ht-handler))))
                        (cons "b" (list (list :get "BAD" (ht-handler)))))))
    (fail (make-route-table services) 'routes-invalid)
    (is equal "/ok" (second (first (cdr (first services)))))))

;;; find-route

(define-test http-find-route-matches-method-and-full-path-exactly
  (let* ((echo (ht-handler :echo)) (store (ht-handler :store))
         (table (make-route-table
                 (list (cons "spine-echo" (list (list :get "/hold" echo)))
                       (cons "spine-store" (list (list :post "/items" store)))))))
    (multiple-value-bind (handler service) (find-route table :get "/api/spine-echo/hold")
      (is eq echo handler)
      (is string= "spine-echo" service))
    (multiple-value-bind (handler service) (find-route table :post "/api/spine-store/items")
      (is eq store handler)
      (is string= "spine-store" service))
    (dolist (miss '((:post "/api/spine-echo/hold")           ; wrong method
                    (:get "/api/spine-store/hold")           ; wrong service
                    (:get "/api/spine-echo/items")
                    (:get "/api/spine-echo")                 ; a prefix of the path
                    (:get "/api/spine-echo/")
                    (:get "/api/spine-echo/hol")
                    (:get "/api/spine-ech/hold")
                    (:get "/api/spine-echo/hold/")           ; trailing slash
                    (:get "/api/spine-echo/hold/x")          ; longer
                    (:get "/api/spine-echo/Hold")            ; case
                    (:get "/API/spine-echo/hold")
                    (:get "/spine-echo/hold")                ; relative, no prefix
                    (:get "/hold")
                    (:get "api/spine-echo/hold")
                    (:get "/api/spine-echo/hold?x=1")
                    (:get "/api//spine-echo/hold")
                    (:get "")
                    (:get "/")
                    (:head "/api/spine-echo/hold")
                    (:delete "/api/spine-store/items")))
      (multiple-value-bind (handler service) (find-route table (first miss) (second miss))
        (false handler "~S" miss)
        (false service "~S" miss)))))

(define-test http-find-route-on-an-empty-table-finds-nothing
  (multiple-value-bind (handler service)
      (find-route (make-route-table '()) :get "/api/x/y")
    (false handler)
    (false service)))

(define-test http-find-route-checks-its-argument-types
  (let ((table (make-route-table '())))
    (fail (find-route nil :get "/x") 'type-error)
    (fail (find-route (list table) :get "/x") 'type-error)
    (fail (find-route table "GET" "/x") 'type-error)
    (fail (find-route table :get :x) 'type-error)
    (fail (find-route table :get nil) 'type-error)
    (fail (route-table-count nil) 'type-error)))

(define-test http-find-route-returns-the-handler-the-caller-gave
  (let* ((handler (ht-handler :mine))
         (table (make-route-table (list (cons "s" (list (list :get "/a" handler)))))))
    (is eq handler (find-route table :get "/api/s/a"))
    (is eq :mine (funcall (find-route table :get "/api/s/a")))))

(define-test http-route-table-counts-routes-across-services
  (let ((table (make-route-table
                (list (cons "a" (list (list :get "/x" (ht-handler)) (list :get "/y" (ht-handler))))
                      (cons "b" '())
                      (cons "c" (list (list :get "/x" (ht-handler))))))))
    (is = 3 (route-table-count table))))
