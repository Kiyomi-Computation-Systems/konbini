(in-package #:konbini.app.tests)

;;;; Helpers of this file are prefixed CP-.
;;;;
;;;; What the stage B checkpoint decided (Phase 2, WP15a; ADR 0018, stages 5
;;;; and 8 to 10; ADR 0003, "Problem Details", "Cache and privacy headers",
;;;; "Query parameter names and values" and "Merge Patch"): a handler's
;;;; refusal, the cache header of an authenticated answer, the declared query
;;;; names, the patch object, and the headers a service is not given. The
;;;; operations are those of the profile of ST (stage-tests.lisp).

(defvar *cp-seen* '()
  "(STAGE . HEADERS), newest first: what the authenticator and the stage
functions of /seen were given. Set, not bound: they run on any thread.")

(defvar *cp-validated* 0
  "How often a validate function of CP ran. Set, not bound.")

(defun cp-operation (id template answer &rest keys)
  "A GET operation of ST at TEMPLATE whose handler answers ANSWER."
  (apply #'st-operation id :get template :handler (bd-answer answer) keys))

(defun cp-refusal (&rest arguments)
  (apply #'konbini.lib.http:make-refusal arguments))

(defun cp-counting (context request body)
  (declare (ignore context request))
  (incf *cp-validated*)
  (values :pass body))

(defun cp-note! (stage request)
  (sb-ext:atomic-push (cons stage (getf request :headers)) (symbol-value '*cp-seen*)))

(defun cp-seen-operation (id template authentication)
  "An operation that records the headers its fence, validate and handler
functions are given."
  (list :method :get :template template
        :operation-id (concatenate 'string "st." id)
        :kind :non-json
        :policy (if (eq :none authentication) :public '(:authentication))
        :contract "bd.contract"
        :request (list :authentication authentication)
        :handler-factory
        (lambda (service context)
          (declare (ignore service context))
          (konbini.lib.http:make-operation-stages
           :fence-entry (lambda (context request)
                          (declare (ignore context))
                          (cp-note! :fence-entry request)
                          (values :pass nil))
           :validate (lambda (context request body)
                       (declare (ignore context))
                       (cp-note! :validate request)
                       (values :pass body))
           :handler (lambda (context request input)
                      (declare (ignore context input))
                      (cp-note! :handler request)
                      (list 200 '() "seen"))))))

(defun cp-required (id template answer)
  (cp-operation id template answer :kind :non-json :authentication :required))

(defun cp-json (id template status &optional headers)
  "An operation of kind :NORMAL that requires authentication and answers STATUS
with HEADERS and a JSON object."
  (cp-operation id template
                (list status headers (konbini.lib.json:json-object "a" 1))
                :authentication :required))

(defun cp-statuses ()
  (mapcar (lambda (status)
            (cp-required (format nil "s~Dp" status) (format nil "/private/~D" status)
                         (list status '() "mine")))
          '(201 202 203 300 301 302 303)))

(defun cp-operations ()
  (append
   (cp-statuses)
   (list
    (cp-json "json" "/json" 200)
    (cp-json "created" "/created" 201)
    (cp-json "jsonTagged" "/json-tagged" 200 (list :etag "\"v1\""))
    (cp-required "tagged" "/tagged" (list 200 (list :etag "\"v1\"") "mine"))
    (cp-required "mixedCase" "/mixed-case"
                 (list 200 (list :|Cache-Control| "public, max-age=60") "mine"))
    (cp-required "twice" "/twice"
                 (list 200 (list :cache-control "public" :cache-control "private") "mine"))
    (cp-required "empty" "/empty" (list 200 (list :cache-control "") "mine"))
    (cp-operation "internal" "/refuse/internal" (cp-refusal "internal_error"))
    (cp-operation "upstream" "/refuse/upstream" (cp-refusal "upstream_failure"))
    (cp-operation "stageInternal" "/refuse/stage-internal" (list 200 '() "never")
                  :validate (bd-refuse "internal_error") :kind :non-json))
   (list
    (cp-operation "notFound" "/refuse/not-found" (cp-refusal "not_found"))
    (cp-operation "invalid" "/refuse/invalid"
                  (cp-refusal "validation_error"
                              :issues (list (konbini.lib.http:make-validation-issue
                                             :query "unknown" "Not known." :parameter "q"))))
    (cp-operation "outcome" "/refuse/outcome"
                  (konbini.lib.http:outcome-refusal :validation-failed))
    (cp-operation "busy" "/refuse/busy" (cp-refusal "service_unavailable" :retry-after 9))
    (cp-operation "challenge" "/refuse/challenge" (cp-refusal "unauthorized"))
    (cp-operation "uncatalogued" "/refuse/uncatalogued" (cp-refusal "no_such_code"))
    (cp-operation "s399" "/status/399" (list 399 '() "edge") :kind :non-json)
    (cp-operation "s400" "/status/400" (list 400 '() "secret") :kind :non-json)
    (cp-operation "s404" "/status/404" (list 404 '() "secret") :kind :non-json)
    (cp-operation "s500" "/status/500" (list 500 '() "secret") :kind :non-json)
    (cp-required "private" "/private" (list 200 '() "mine"))
    (cp-required "gone" "/gone" (list 204 '() nil))
    (cp-required "goneTagged" "/gone/tagged"
                 (konbini.lib.http:no-content-response :entity-tag "\"v2\""
                                                       :headers (list :x-kept "yes")))
    (cp-required "goneBody" "/gone/body" (list 204 '() "secret"))
    (cp-required "goneTyped" "/gone/typed" (list 204 (list :content-type "text/plain") nil))
    (cp-required "sameBody" "/same/body" (list 304 '() "secret"))
    (cp-operation "goneJson" "/gone/json" (list 204 '() (konbini.lib.json:json-object "a" "secret"))
                  :authentication :required)
    (cp-required "same" "/same" (list 304 '() nil))
    (cp-required "own" "/own" (list 200 (list :cache-control "private, max-age=60") "mine"))
    (cp-required "deny" "/deny" (cp-refusal "not_found"))
    (cp-required "broken" "/broken" (list 500 '() "mine"))
    (cp-operation "open" "/open" (list 200 '() "all") :kind :non-json)
    (cp-seen-operation "seenPrivate" "/seen/private" :required)
    (cp-seen-operation "seenOpen" "/seen/open" :none)
    (cp-operation "search" "/search" (list 200 '() "found") :kind :non-json
                  :query '("limit" "tag") :validate #'cp-counting)
    (cp-operation "bare" "/bare" (list 200 '() "bare") :kind :non-json
                  :validate #'cp-counting))
   (list (st-operation "change" :patch "/change" :kind :non-json :body :merge-patch
                                                 :query '("dry_run")
                                                 :validate #'cp-counting
                                                 :handler (bd-text "changed")))))

(defun cp-admin-operations ()
  (list (bd-operation "denyAdministrator" :get "/deny" :capability "st" :kind :administration
                      :authentication :required :policy '(:permission :admin)
                      :handler (bd-answer (cp-refusal "not_found")))))

(defun cp-profile ()
  "The profile of CP: the capability of ST, with an administration group, which an
operation of kind :ADMINISTRATION belongs to."
  (make-profile
   :id :cp
   :services (list (make-service-spec
                    :id :st :required? t :default-enabled? t
                    :constructor (lambda (&rest arguments &key &allow-other-keys)
                                   (apply #'dp-make-service arguments))
                    :capabilities
                    (list (make-test-capability
                           :id :st :default-mount "/api/v1/st"
                           :manifest (lambda () (list :operations (cp-operations)))
                           :administration (lambda ()
                                             (list :operations (cp-admin-operations)))))))))

(defun cp-authenticate (route head request)
  "The fixture authenticator, which records the headers it is given."
  (cp-note! :authenticate request)
  (st-authenticate route head request))

(defmacro cp-with ((port world application) &body body)
  `(progn
     (setf *cp-seen* '() *cp-validated* 0)
     (bd-with (,port ,world ,application :profile (cp-profile)
                                         :authenticator #'cp-authenticate)
       ,@body)))

(defun cp-request (application path &key (method :get) headers (credential? t) body type)
  "The response of METHOD on PATH of ST through HANDLE-REQUEST!."
  (let ((chunks (and body (list (st-octets body)))))
    (handle-request! application method (concatenate 'string "/api/v1/st" path)
                     :headers (append (and credential?
                                           (list (cons "authorization"
                                                       (st-bearer +fixture-subject-id+))))
                                      (and type (list (cons "content-type" type)))
                                      headers)
                     :peer-address "127.0.0.1"
                     :read-chunk (lambda () (pop chunks)))))

;;; 1. A handler may answer a refusal

(define-test checkpoint-a-handler-that-answers-not-found-is-a-404-problem
  ;; The starting test of WP15a, over the real listener.
  (cp-with (port world application)
    (bd-problem port 404 "not_found" (bd-target "/api/v1/st/refuse/not-found"))
    (true (dp-wait-until (lambda () (= 2 (bd-completed world)))))
    (is eql 404 (bd-field (car (last (bd-events world "request_completed"))) "status"))
    (is eql 0 (length (bd-events world "request_failed")))))

(define-test checkpoint-a-handler-refusal-is-answered-as-a-stage-refusal-is
  (cp-with (port world application)
    (dolist (path '("/api/v1/st/refuse/invalid" "/api/v1/st/refuse/outcome"))
      (bd-problem port 422 "validation_error" (bd-target path)))
    (multiple-value-bind (headers body)
        (bd-problem port 422 "validation_error" (bd-target "/api/v1/st/refuse/invalid"))
      (declare (ignore headers))
      (true (search "\"errors\":[{\"location\":\"query\",\"parameter\":\"q\"" body)))
    (let ((headers (bd-problem port 503 "service_unavailable"
                               (bd-target "/api/v1/st/refuse/busy"))))
      (is equal "9" (bd-header headers "retry-after")))
    (let ((headers (bd-problem port 401 "unauthorized"
                               (bd-target "/api/v1/st/refuse/challenge"))))
      (is equal "Bearer" (bd-header headers "www-authenticate")))))

(define-test checkpoint-a-handler-refusal-outside-the-catalog-is-the-generic-500
  (cp-with (port world application)
    (multiple-value-bind (headers body)
        (bd-problem port 500 "internal_error" (bd-target "/api/v1/st/refuse/uncatalogued"))
      (false (search "no_such_code" body))
      (is equal (list "service" "st" "request_id" (bd-header headers "x-request-id"))
          (subseq (car (last (bd-events world "request_failed"))) 0 4)))))

(define-test checkpoint-a-plain-status-is-from-200-to-399
  (cp-with (port world application)
    (is = 399 (first (cp-request application "/status/399")))
    (is equal "edge" (third (cp-request application "/status/399")))
    (dolist (path '("/status/400" "/status/404" "/status/500"))
      (let ((response (cp-request application path)))
        (is equal '(500 "internal_error") (dp-summary response) path)
        (false (search "secret" (third response)))))
    (is = 3 (length (bd-events world "request_failed")))))

(define-test checkpoint-a-handler-refusal-on-head-is-the-problem-with-no-body-sent
  (cp-with (port world application)
    (let ((response (cp-request application "/refuse/not-found" :method :head)))
      (is = 404 (first response))
      (is equal "application/problem+json" (dp-header response :content-type))
      ;; as a stage's refusal is returned; the server leaves the body out
      (is equal "not_found" (bd-member (third response) "code")))
    (multiple-value-bind (status headers body)
        (bd-send port (bd-lines "HEAD /api/v1/st/refuse/not-found HTTP/1.1" "Host: h"))
      (is eql 404 status)
      (is equal "application/problem+json" (bd-header headers "content-type"))
      (is equal "" body))))

(define-test checkpoint-a-handlers-internal-error-is-reported-against-the-service
  (cp-with (port world application)
    (multiple-value-bind (headers body)
        (bd-problem port 500 "internal_error" (bd-target "/api/v1/st/refuse/internal"))
      (declare (ignore body))
      (is equal (list (list "service" "st" "request_id" (bd-header headers "x-request-id")))
          (bd-events world "request_failed")))))

(define-test checkpoint-a-502-or-503-refusal-and-a-stages-500-are-not-reported
  (cp-with (port world application)
    (is = 502 (first (cp-request application "/refuse/upstream")))
    (is = 503 (first (cp-request application "/refuse/busy")))
    (is equal '(500 "internal_error")
        (dp-summary (cp-request application "/refuse/stage-internal")))
    (is = 0 (length (bd-events world "request_failed")))))

(define-test checkpoint-a-handler-refusal-of-an-administration-operation
  (cp-with (port world application)
    (let ((response (handle-request! application :get "/api/v1/admin/st/deny"
                                     :headers (list (cons "authorization"
                                                          (st-bearer +fixture-subject-id+
                                                                     :admin? t)))
                                     :peer-address "127.0.0.1")))
      (is equal '(404 "not_found") (dp-summary response))
      (is equal "no-store" (dp-header response :cache-control)))))

;;; The headers a handler may not give

(define-test checkpoint-a-bad-handler-header-is-the-generic-500
  (cp-with (port world application)
    (dolist (path '("/mixed-case" "/twice" "/empty"))
      (multiple-value-bind (status headers body)
          (bd-send port (bd-lines (format nil "GET /api/v1/st~A HTTP/1.1" path) "Host: h"
                                  (format nil "Authorization: ~A"
                                          (st-bearer +fixture-subject-id+))))
        (is eql 500 status path)
        (is equal '("no-store")
            (mapcar #'cdr (remove "cache-control" headers :key #'car :test-not #'string=))
            path)
        (true (konbini.lib.uuidv7:uuidv7? (or (bd-header headers "x-request-id") "")) path)
        (is equal "internal_error" (bd-member body "code") path)))))

;;; 2. Cache-Control of an authenticated operation

(define-test checkpoint-an-authenticated-answer-is-private-on-every-status
  (cp-with (port world application)
    (dolist (row '((200 "/private" :get) (204 "/gone" :get) (304 "/same" :get)
                   (200 "/private" :head) (204 "/gone" :head)))
      (destructuring-bind (status path method) row
        (let ((response (cp-request application path :method method)))
          (is = status (first response) "~S" row)
          (is equal "private, no-store" (dp-header response :cache-control) "~S" row))))
    (multiple-value-bind (status headers)
        (bd-send port (bd-lines "GET /api/v1/st/private HTTP/1.1" "Host: h"
                                (format nil "Authorization: ~A"
                                        (st-bearer +fixture-subject-id+))))
      (is eql 200 status)
      (is equal '("private, no-store")
          (mapcar #'cdr (remove "cache-control" headers :key #'car :test-not #'string=))))))

(define-test checkpoint-every-success-status-kind-and-entity-tag-is-private
  (cp-with (port world application)
    (dolist (row '((201 "/private/201") (202 "/private/202") (203 "/private/203")
                   (300 "/private/300") (301 "/private/301") (302 "/private/302")
                   (303 "/private/303") (200 "/json") (201 "/created")
                   (200 "/json-tagged") (200 "/tagged")))
      (destructuring-bind (status path) row
        (let ((response (cp-request application path)))
          (is = status (first response) path)
          (is equal "private, no-store" (dp-header response :cache-control) path))))))

(define-test checkpoint-a-handlers-own-cache-control-is-kept
  (cp-with (port world application)
    (dolist (method '(:get :head))
      (let ((response (cp-request application "/own" :method method)))
        (is equal "private, max-age=60" (dp-header response :cache-control))
        (is = 1 (count :cache-control (second response)))))))

(define-test checkpoint-an-anonymous-answer-gets-no-cache-control
  (cp-with (port world application)
    (dolist (credential? '(t nil))
      (let ((response (cp-request application "/open" :credential? credential?)))
        (is = 200 (first response))
        (is eq nil (dp-header response :cache-control))))))

(define-test checkpoint-a-problem-of-an-authenticated-operation-keeps-no-store
  (cp-with (port world application)
    (dolist (row '((404 "/deny" t) (401 "/private" nil) (500 "/broken" t)))
      (destructuring-bind (status path credential?) row
        (let ((response (cp-request application path :credential? credential?)))
          (is = status (first response))
          (is equal "no-store" (dp-header response :cache-control))
          (is = 1 (count :cache-control (second response))))))))

;;; 3. The declared query names

(define-test checkpoint-a-query-name-that-is-not-declared-is-422-before-validate
  (cp-with (port world application)
    (is = 200 (first (cp-request application "/search?limit=1&tag=a&tag=b")))
    (is = 1 *cp-validated*)
    (let ((response (cp-request application "/search?zz=1&limit=2&aa=2&zz=3")))
      (is equal '(422 "validation_error") (dp-summary response))
      (true (search "\"parameter\":\"zz\"" (third response)))
      (true (search "\"parameter\":\"aa\"" (third response)))
      (false (search "\"parameter\":\"limit\"" (third response)))
      (is = 1 *cp-validated*))
    ;; an operation that declares none takes none
    (is = 200 (first (cp-request application "/bare")))
    (is equal '(422 "validation_error") (dp-summary (cp-request application "/bare?limit=1")))
    (is = 2 *cp-validated*)))

;;; 4. A patch is an object

(define-test checkpoint-a-query-name-is-compared-with-case-and-a-patch-takes-its-own
  (cp-with (port world application)
    (is equal '(422 "validation_error")
        (dp-summary (cp-request application "/search?LIMIT=1")))
    (is = 200 (first (cp-request application "/change?dry_run=true" :method :patch :body "{}"
                                 :type "application/merge-patch+json")))))

(define-test checkpoint-a-patch-that-is-not-an-object-is-422
  (cp-with (port world application)
    (flet ((change (body)
             (cp-request application "/change" :method :patch :body body
                                              :type "application/merge-patch+json")))
      (dolist (body '("[1]" "1" "null" "\"a\"" "true"))
        (is equal '(422 "validation_error") (dp-summary (change body)) body))
      (is = 0 *cp-validated*)
      (is = 200 (first (change "{}")))
      (is = 1 *cp-validated*))))

;;; 5. The headers a service is not given

(alexandria:define-constant +cp-headers+
    '(("cookie" . "s=1") ("x-csrf-token" . "t") ("forwarded" . "for=203.0.113.9") ("x-forwarded-for" . "203.0.113.9")
      ("x-forwarded-proto" . "https") ("x-forwarded-host" . "h.example")
      ("x-forwarded-" . "bare") ("x-forwarded" . "kept") ("x-forwardedfor" . "kept")
      ("proxy-authorization" . "p") ("set-cookie" . "kept") ("x-kept" . "yes"))
  :test #'equal)

(alexandria:define-constant +cp-kept+
    '("x-forwarded" "x-forwardedfor" "set-cookie" "x-kept")
  :test #'equal)

(defun cp-names (stage)
  "The header names each record of STAGE holds, oldest first."
  (mapcar (lambda (record) (mapcar #'car (cdr record)))
          (reverse (remove stage *cp-seen* :key #'car :test-not #'eq))))

(define-test checkpoint-a-service-is-not-given-the-credential-headers
  (cp-with (port world application)
    (is = 200 (first (cp-request application "/seen/private" :headers +cp-headers+)))
    (is equal (list (cons "authorization" (mapcar #'car +cp-headers+)))
        (cp-names :authenticate))
    (dolist (stage '(:fence-entry :validate :handler))
      (is equal (list +cp-kept+) (cp-names stage) "~S" stage))))

(define-test checkpoint-an-anonymous-operation-is-not-given-them-either
  (cp-with (port world application)
    (is = 200 (first (cp-request application "/seen/open" :headers +cp-headers+)))
    (is equal '() (cp-names :authenticate))
    (dolist (stage '(:validate :handler))
      (is equal (list +cp-kept+) (cp-names stage) "~S" stage))))

;;; A 204 with headers (Phase 3, WP8)

(defun cp-private-get (port path)
  (bd-send port (bd-lines (format nil "GET /api/v1/st~A HTTP/1.1" path) "Host: h"
                          (format nil "Authorization: ~A" (st-bearer +fixture-subject-id+)))))

(define-test checkpoint-a-204-carries-its-headers-and-no-content
  (cp-with (port world application)
    (multiple-value-bind (status headers body) (cp-private-get port "/gone/tagged")
      (is eql 204 status)
      (is equal "\"v2\"" (bd-header headers "etag"))
      (is equal "yes" (bd-header headers "x-kept"))
      (is equal "private, no-store" (bd-header headers "cache-control"))
      (true (bd-header headers "x-request-id"))
      (dolist (name '("content-type" "content-length" "transfer-encoding"))
        (is eq nil (bd-header headers name) name))
      (is equal "" (or body "")))
    (is = 0 (length (bd-events world "request_failed")))))

(define-test checkpoint-a-204-or-304-with-a-body-or-a-media-type-is-the-handlers-fault
  (cp-with (port world application)
    (dolist (path '("/gone/body" "/gone/typed" "/gone/json" "/same/body"))
      (multiple-value-bind (status headers body) (cp-private-get port path)
        (is eql 500 status path)
        (is equal "application/problem+json" (bd-header headers "content-type") path)
        (is equal "internal_error" (bd-member (or body "{}") "code") path)
        (false (search "secret" (or body "")) path)))
    (is = 4 (length (bd-events world "request_failed")))))
