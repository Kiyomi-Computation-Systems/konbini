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
;;;; Phase 1 has no request stages, no Problem bodies and no mounts (Phase 2:
;;;; konbini.lib.http, ADR 0003). So a refusal is told by its status and its
;;;; Retry-After alone, and a service's routes stand under /api/<service
;;;; name>, which is a test arrangement of the spine profile and not a public
;;;; mount.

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

;;; Routes

(defstruct (route-table (:constructor %make-route-table) (:copier nil)
                        (:predicate route-table?))
  "The routes of an application's enabled services, as MAKE-ROUTE-TABLE made
it. Immutable."
  (routes (make-hash-table :test 'equal) :read-only t :type hash-table))

(defun %services? (object)
  "True when OBJECT is a proper list of conses whose cars are strings."
  (and (alexandria:proper-list-p object)
       (every (lambda (service) (and (consp service) (stringp (car service))))
              object)))

(defun %route-path-char? (char)
  "True when CHAR may stand in a relative route path: a lowercase ASCII
letter, a digit, a hyphen or a slash."
  (or (char<= #\a char #\z) (char<= #\0 char #\9)
      (char= char #\-) (char= char #\/)))

(defun %route-path? (path)
  "True when PATH is a relative route path as MAKE-ROUTE-TABLE defines it."
  (and (stringp path)
       (> (length path) 1)
       (char= (char path 0) #\/)
       (char/= (char path (1- (length path))) #\/)
       (every #'%route-path-char? path)
       (not (search "//" path))))

(defun %route-problem (route)
  "The reason ROUTE is not a route, or NIL when it is one: the first of
:MALFORMED-ROUTE, :UNKNOWN-METHOD, :INVALID-PATH and :NOT-A-FUNCTION."
  (if (and (alexandria:proper-list-p route) (= (length route) 3))
      (destructuring-bind (method path handler) route
        (cond ((not (member method '(:get :post :put :patch :delete))) :unknown-method)
              ((not (%route-path? path)) :invalid-path)
              ((not (functionp handler)) :not-a-function)
              (t nil)))
      :malformed-route))

(defun %add-service-routes! (table name routes)
  "Put the routes of the service NAME into TABLE, a hash table the caller
allocated, or signal ROUTES-INVALID. The key is (METHOD . FULL-PATH) and the
value is (HANDLER . NAME), both built here from fresh strings."
  (flet ((invalid (reason)
           (error 'routes-invalid :reason reason :service (copy-seq name))))
    (unless (alexandria:proper-list-p routes)
      (invalid :not-a-list))
    (dolist (route routes)
      (let ((problem (%route-problem route)))
        (when problem
          (invalid problem))
        (destructuring-bind (method path handler) route
          (let ((key (cons method (concatenate 'string "/api/" name path))))
            (when (nth-value 1 (gethash key table))
              (invalid :duplicate-route))
            (setf (gethash key table) (cons handler (copy-seq name)))))))))

(defun make-route-table (services)
  "The ROUTE-TABLE of SERVICES, a list of (NAME . ROUTES) pairs in the
application's start order: NAME is a service's name and ROUTES is what its
route provider returned.

ROUTES must be a proper list of routes. A route is a proper list of exactly
three elements (METHOD PATH HANDLER): METHOD one of :GET, :POST, :PUT, :PATCH
and :DELETE; PATH a relative path, a string that begins with \"/\", is longer
than that one character, and holds only lowercase ASCII letters, digits,
hyphens and single slashes, with no slash at its end; HANDLER a function. A
service supplies relative routes and never the prefix (ADR 0002 AC 5): the
table puts the route at \"/api/\" NAME PATH, for example \"/api/spine-echo/hold\"
for the route (:GET \"/hold\" F) of \"spine-echo\".

Signals ROUTES-INVALID, which names the service and one of these reasons:
:NOT-A-LIST (ROUTES is not a proper list), :MALFORMED-ROUTE (an element is
not a list of exactly three), :UNKNOWN-METHOD, :INVALID-PATH, :NOT-A-FUNCTION,
:DUPLICATE-ROUTE (the same method and path twice in one service). The first
problem in order ends it. SERVICES that is not a proper list of conses with
string names is a TYPE-ERROR. Nothing of SERVICES is kept but the handlers and
the strings the table builds; an empty SERVICES, or services with empty
ROUTES, give an empty table."
  (check-type services (satisfies %services?)
              "a proper list of (NAME . ROUTES) conses with string names")
  (let ((table (make-hash-table :test 'equal)))
    (dolist (service services)
      (%add-service-routes! table (car service) (cdr service)))
    (%make-route-table :routes table)))

(defun find-route (table method path)
  "The route of TABLE for METHOD, a keyword, and PATH, the full request path
(\"/api/spine-echo/hold\"), as two values: the handler and the name of the
service that owns it; NIL and NIL when the table has none. The match is exact
and case-sensitive."
  (check-type table route-table)
  (check-type method keyword)
  (check-type path string)
  (let ((entry (gethash (cons method path) (route-table-routes table))))
    (if entry
        (values (car entry) (cdr entry))
        (values nil nil))))

(defun route-table-count (table)
  "The number of routes in TABLE."
  (check-type table route-table)
  (hash-table-count (route-table-routes table)))
