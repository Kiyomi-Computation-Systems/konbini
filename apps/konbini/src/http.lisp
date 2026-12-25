;;;; What the application answers on its listener, as pure decisions (ADR
;;;; 0007, "Liveness, readiness, and degradation" and "Request admission and
;;;; bounded shutdown"; ADR 0003, "API and operational planes" and "Problem
;;;; Details"). No I/O, no clock, no state: dispatch.lisp and listener.lisp are
;;;; the shell.
;;;;
;;;; A response is a list (STATUS HEADERS BODY): STATUS an integer, HEADERS a
;;;; property list of keyword names and string values as Clack takes it
;;;; (:CONTENT-TYPE, :CACHE-CONTROL, :RETRY-AFTER, :ALLOW, :X-REQUEST-ID), BODY
;;;; NIL, a string or an octet vector. Every function below returns a fresh
;;;; list.
;;;;
;;;; An error is told by a Problem body. The one exception until WP14 is the
;;;; admission gate's refusal. The routes are the library's
;;;; (KONBINI.LIB.HTTP:ROUTE-TABLE, ADR 0003), mounted by the capability mounts
;;;; of the profile: see mounts.lisp and dispatch.lisp.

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
Cache-Control \"no-store\", and an empty body. It is the one error without a
Problem body, left so for WP14, which wires the gate as stage A."
  (list 503 (list :retry-after "1" :cache-control "no-store") ""))

(defun %allow-text (methods)
  "The value of an Allow header for METHODS, a list of method keywords: the names
in uppercase, in the order given, joined by a comma and a space."
  (format nil "~{~A~^, ~}" (mapcar #'symbol-name methods)))

(defun problem-response (problem &key allow retry-after)
  "The response of PROBLEM, a KONBINI.LIB.HTTP:PROBLEM: its status, the media
type of a Problem, Cache-Control \"no-store\", an Allow header of ALLOW, a list
of methods, and a Retry-After of RETRY-AFTER, seconds, when given, and the
Problem's JSON."
  (check-type problem problem)
  (check-type allow list)
  (check-type retry-after (or null (integer 0)))
  (list (problem-status problem)
        (append (list :content-type (copy-seq +problem-media-type+) :cache-control "no-store")
                (and allow (list :allow (%allow-text allow)))
                (and retry-after (list :retry-after (format nil "~D" retry-after))))
        (write-json (problem-json problem))))

(defun %octets? (object)
  (typep object '(vector (unsigned-byte 8))))

(defun %scalar-text? (text)
  "True when TEXT holds no surrogate, so that UTF-8 can encode it."
  (notany (lambda (character) (<= #xD800 (char-code character) #xDFFF)) text))

(defun %header-value? (text)
  "True when TEXT can be the value of a header as it is written: Latin-1 with
no control character but the tab."
  (every (lambda (character)
           (let ((code (char-code character)))
             (or (= code 9) (<= 32 code 126) (<= 160 code 255))))
         text))

(defun %header-name? (name)
  "True when NAME, a keyword, is a header a handler may set: letters, digits
and hyphens, and none of those the listener writes itself."
  (and (keywordp name)
       (not (member name '(:content-length :server :transfer-encoding)))
       (every (lambda (character)
                (or (char<= #\A (char-upcase character) #\Z)
                    (%ascii-digit? character)
                    (char= #\- character)))
              (symbol-name name))))

(defun response? (object &optional (kind :non-json))
  "True when OBJECT is an answer a route handler of an operation of KIND, its
manifest's kind, may give: the plain data (STATUS HEADERS BODY), a proper list
of exactly three elements.

- STATUS: an integer from 200 to 599.
- HEADERS: a property list of keyword names and string values. A name is
  letters, digits and hyphens, and not :CONTENT-LENGTH, :SERVER or
  :TRANSFER-ENCODING, which are the listener's; a value is Latin-1 with no
  control character but the tab.
- BODY: NIL for no body; else, for the kind :NON-JSON, a string or an octet
  vector, sent as it is, the string as UTF-8, so with no surrogate; for any
  other kind a JSON transport value
  (KONBINI.LIB.JSON), which the application writes and labels
  application/json.

A handler does not answer a Problem: a problem is a refusal of a stage
function (MD-LIF-66)."
  (and (alexandria:proper-list-p object)
       (= (length object) 3)
       (destructuring-bind (status headers body) object
         (and (typep status '(integer 200 599))
              (%header-plist? headers)
              (or (null body)
                  (if (eq kind :non-json)
                      (or (and (stringp body) (%scalar-text? body)) (%octets? body))
                      (json-value? body)))))))

(defun %without-header (headers name)
  "A fresh header plist of HEADERS without the header NAME."
  (nlet next ((rest headers) (kept '()))
    (cond ((endp rest) (nreverse kept))
          ((eq name (first rest)) (next (cddr rest) kept))
          (t (next (cddr rest) (list* (second rest) (first rest) kept))))))

(defun handler-response (answer kind)
  "The response of ANSWER, what the handler of an operation of KIND gave, or
NIL when it is no answer (see RESPONSE?) or its JSON cannot be written. The
body is checked here, before a status is committed."
  (check-type kind keyword)
  (and (response? answer kind)
       (destructuring-bind (status headers body) answer
         (if (or (eq kind :non-json) (null body))
             (list status (copy-list headers) body)
             (let ((text (handler-case (write-json body)
                           (error () nil))))
               (and text
                    (%scalar-text? text)
                    (list status
                          (list* :content-type "application/json"
                                 (%without-header headers :content-type))
                          text)))))))

(defun %header-plist? (object)
  "True when OBJECT is a proper property list of keyword names and string
values."
  (and (alexandria:proper-list-p object)
       (evenp (length object))
       (nlet next ((rest object))
         (cond ((endp rest) t)
               ((and (%header-name? (first rest))
                     (stringp (second rest))
                     (%header-value? (second rest)))
                (next (cddr rest)))
               (t nil)))))
