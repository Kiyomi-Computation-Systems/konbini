;;;; What the application answers on its listener, as pure decisions (ADR
;;;; 0007, "Liveness, readiness, and degradation" and "Request admission and
;;;; bounded shutdown"; ADR 0003, "API and operational planes"). No I/O, no
;;;; clock, no state: dispatch.lisp and listener.lisp are the shell.
;;;;
;;;; A response is a list (STATUS HEADERS BODY): STATUS an integer, HEADERS a
;;;; property list of keyword names and string values as Clack takes it
;;;; (:CONTENT-TYPE, :CACHE-CONTROL, :RETRY-AFTER, :ALLOW), BODY a string.
;;;; Every function below returns a fresh list.
;;;;
;;;; There are no Problem bodies yet (Phase 2, WP12). So a refusal is told by
;;;; its status and its Retry-After or Allow alone. The routes are the
;;;; library's (KONBINI.LIB.HTTP:ROUTE-TABLE, ADR 0003), mounted by the
;;;; capability mounts of the profile: see mounts.lisp and dispatch.lisp.

(in-package #:konbini.app)

(defun classify-request (method path)
  "What kind of request METHOD and PATH are. METHOD is a keyword as Clack
gives it (:GET, :POST, ...); PATH is the path of the request target without
its query string, as received. One of:

- :HEALTH: :GET of exactly \"/health\";
- :READY: :GET of exactly \"/health/ready\";
- :METHOD-NOT-ALLOWED: any other method on one of those two paths;
- :API: any method on \"/api\" or on a path that begins \"/api/\";
- :NOT-FOUND: everything else, which includes \"/health/\" and every other
  descendant of \"/health\" (the application reserves them and serves
  nothing there), \"/apix\", \"/\" and the empty string.

The match is exact and case-sensitive: no trailing slash is removed, nothing
is decoded and nothing is normalized. A METHOD that is not a keyword or a PATH
that is not a string is a TYPE-ERROR."
  (check-type method keyword)
  (check-type path string)
  (cond ((string= path "/health") (if (eq method :get) :health :method-not-allowed))
        ((string= path "/health/ready") (if (eq method :get) :ready :method-not-allowed))
        ((or (string= path "/api")
             (and (> (length path) 4) (string= path "/api/" :end1 5)))
         :api)
        (t :not-found)))

(defun %json-headers ()
  "A fresh header plist for a JSON answer that must not be cached."
  (list :content-type "application/json" :cache-control "no-store"))

(defun live-response ()
  "The answer of GET /health: 200, Content-Type \"application/json\",
Cache-Control \"no-store\", body {\"status\":\"live\"} exactly."
  (list 200 (%json-headers) "{\"status\":\"live\"}"))

(defun readiness-response (readiness)
  "The answer of GET /health/ready for READINESS, one of :READY, :DEGRADED
and :NOT-READY; anything else is a TYPE-ERROR. Content-Type
\"application/json\" and Cache-Control \"no-store\" in all three:

| :READY | 200 | {\"status\":\"ready\"} |
| :DEGRADED | 200 | {\"status\":\"ready\",\"degraded\":true} |
| :NOT-READY | 503 | {\"status\":\"not_ready\"} |

The bodies are these exact strings and hold nothing else: no service name,
path, reason or state."
  (check-type readiness (member :ready :degraded :not-ready))
  (ecase readiness
    (:ready (list 200 (%json-headers) "{\"status\":\"ready\"}"))
    (:degraded (list 200 (%json-headers) "{\"status\":\"ready\",\"degraded\":true}"))
    (:not-ready (list 503 (%json-headers) "{\"status\":\"not_ready\"}"))))

(defun unavailable-response ()
  "The refusal of the admission gate: 503 with Retry-After \"1\" and
Cache-Control \"no-store\", and an empty body (the Problem body of ADR 0003
is Phase 2)."
  (list 503 (list :retry-after "1" :cache-control "no-store") ""))

(defun not-found-response ()
  "404 with Cache-Control \"no-store\" and an empty body."
  (list 404 (list :cache-control "no-store") ""))

(defun method-not-allowed-response ()
  "405 with Allow \"GET\", Cache-Control \"no-store\" and an empty body."
  (list 405 (list :allow "GET" :cache-control "no-store") ""))

(defun %allow-text (methods)
  "The value of an Allow header for METHODS, a list of method keywords: the names
in uppercase, in the order given, joined by a comma and a space."
  (format nil "~{~A~^, ~}" (mapcar #'symbol-name methods)))

(defun refusal-response (refusal)
  "The interim response of REFUSAL, a KONBINI.LIB.HTTP:REFUSAL that the request
stages returned, or NIL when its code has no status: the status of its code
in KONBINI.LIB.HTTP:+REQUIRED-PROBLEMS+, Cache-Control \"no-store\", an Allow
header (the methods of the refusal, in order, in uppercase, joined by a comma and a
space) when the refusal has an allow set, and an empty body. As the 404 and
405 responses of /health are. WP12 replaces the empty body with a Problem
Details body, and the Retry-After and the request identifier join the headers
then."
  (check-type refusal (satisfies konbini.lib.http:refusal?))
  (let ((status (cdr (assoc (refusal-code refusal) +required-problems+ :test #'string=)))
        (allow (refusal-allow refusal)))
    (and status
         (list status
               (append (list :cache-control "no-store")
                       (and allow (list :allow (%allow-text allow))))
               ""))))

(defun failure-response ()
  "The answer when a route handler signalled an ERROR: 500 with Cache-Control
\"no-store\" and an empty body. Nothing of the condition is in it."
  (list 500 (list :cache-control "no-store") ""))

(defun response? (object)
  "True when OBJECT is a response a route handler may return: a proper list
of exactly three elements, an integer from 200 to 599, a property list whose
names are keywords and whose values are strings, and a string."
  (and (alexandria:proper-list-p object)
       (= (length object) 3)
       (destructuring-bind (status headers body) object
         (and (typep status '(integer 200 599))
              (%header-plist? headers)
              (stringp body)))))

(defun %header-plist? (object)
  "True when OBJECT is a proper property list of keyword names and string
values."
  (and (alexandria:proper-list-p object)
       (evenp (length object))
       (nlet next ((rest object))
         (cond ((endp rest) t)
               ((and (keywordp (first rest)) (stringp (second rest)))
                (next (cddr rest)))
               (t nil)))))
