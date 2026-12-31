;;;; A busy database (Phase 2 plan, WP21b and owner decision 37): a write that
;;;; waits out SQLite's busy timeout answers 503 service_unavailable without
;;;; Retry-After, for every service, at the application's dispatch. The write
;;;; lock is held by a second connection, as another writer of the file would
;;;; hold it, and the service's pooled connection waits 150 ms instead of the
;;;; library's 5 s: the pool has one connection, whose busy timeout the test
;;;; lowers for itself (BZ-SHORTEN!).

(in-package #:konbini.app.tests)

(defconstant +bz-wait-ms+ 150
  "The busy timeout of the pooled connection in these tests.")

(defun bz-events-recorder ()
  "Two functions: an event function for the application, and one of no
arguments that answers the events so far, oldest first, each (LEVEL CODE
. FIELDS)."
  (let ((cell (list '())))
    (values (lambda (level code &rest fields)
              (sb-ext:atomic-push (list* level code fields) (car cell)))
            (lambda () (reverse (car cell))))))

(defun bz-shorten-pool! (pool)
  "Lower the busy timeout of the one connection of POOL. The
library lowers it for a readiness probe only, so the test sets it under the
library, on the connection's handle, as SET-CONNECTION-BUSY-TIMEOUT! does."
  (konbini.lib.sqlite:with-pooled-connection (connection pool)
    (konbini.lib.sqlite::with-sqlite-floats
      (sqlite:set-busy-timeout (konbini.lib.sqlite::connection-handle connection)
                               +bz-wait-ms+))))

(defun bz-shorten! (application &optional (name "fake-akaibu"))
  "BZ-SHORTEN-POOL! for the pool of fake-akaibu, the service NAME of APPLICATION."
  (bz-shorten-pool! (konbini.service.fake-akaibu::%pool (spine-service application name))))

(defun bz-call-holding-write! (path function)
  "Call FUNCTION while a second connection holds the write lock of the database
at PATH."
  (let ((holder (konbini.lib.sqlite:open-connection! path :worker)))
    (unwind-protect
         (konbini.lib.sqlite:with-write-transaction (holder)
           (funcall function))
      (konbini.lib.sqlite:close-connection! holder))))

(defun bz-call-with-archives (function)
  "Call FUNCTION with a started full application over a real listener, its port,
the path of fake-akaibu's database and the reader of its events."
  (call-with-spine-directory
   (lambda (directory)
     (multiple-value-bind (on-event events) (bz-events-recorder)
       (ctf-call-with-application
        directory
        '(("fake-akaibu.database.pool-size" . "1"))
        (lambda (application port)
          (bz-shorten! application)
          (funcall function application port
                   (concatenate 'string directory "akaibu.db") events))
        :on-event on-event)))))

(defun bz-send (port method target &rest headers)
  "Send one request of the subject with HEADERS besides, a JSON body for a
write: the status, the headers and the Problem or body as parsed JSON, and the
milliseconds it took."
  (let ((start (get-internal-real-time)))
    (multiple-value-bind (status response-headers body)
        (hc-parse-response
         (hc-exchange port (ct-request-text method target
                                            (if (member method '(:post :put))
                                                (apply #'ct-post-headers (ct-authorization) headers)
                                                (cons (ct-authorization) headers))
                                            (and (member method '(:post :put))
                                                 "{\"title\":\"a\"}"))
                      :timeout 30))
      (values status response-headers
              (konbini.lib.json:parse-json
               (sb-ext:string-to-octets body :external-format :utf-8))
              (floor (* 1000 (- (get-internal-real-time) start))
                     internal-time-units-per-second)))))

(defun bz-events-of (events code)
  (remove code (funcall events) :key #'second :test-not #'string=))

(defun bz-call-with-leased-pool (function)
  "Call FUNCTION with a started full application over a real listener, its port,
the reader of its events and fake-akaibu's pool of one connection, which is
leased for the whole call and waited for 200 ms."
  (call-with-spine-directory
   (lambda (directory)
     (multiple-value-bind (on-event events) (bz-events-recorder)
       (ctf-call-with-application
        directory
        '(("fake-akaibu.database.pool-size" . "1")
          ("fake-akaibu.database.checkout-timeout-ms" . "200")
          ("fake-akaibu.database.readiness-timeout-ms" . "200"))
        (lambda (application port)
          (let ((pool (konbini.service.fake-akaibu::%pool
                       (spine-service application "fake-akaibu"))))
            (funcall function port events pool)))
        :on-event on-event)))))

(defun bz-check-event (events code level condition headers)
  "The one event CODE is at LEVEL and holds exactly the service, the request's
identifier and CONDITION's type: no path, query or value."
  (let ((found (bz-events-of events code)))
    (is = 1 (length found) "~S" (funcall events))
    (is equal (list level code
                    "service" "fake-akaibu"
                    "request_id" (cdr (assoc "x-request-id" headers :test #'string=))
                    "condition" condition)
        (first found))))

(define-test a-request-that-gets-no-connection-in-time-answers-503-without-retry-after
  "ADR 0016 and ADR 0017: an exhausted pool is 503 service_unavailable."
  (bz-call-with-leased-pool
   (lambda (port events pool)
     (konbini.lib.sqlite:with-pooled-connection (connection pool)
       (declare (ignore connection))
       (multiple-value-bind (status headers problem milliseconds)
           (bz-send port :get "/api/v1/archives/items")
         (is eql 503 status)
         (is equal "service_unavailable" (oa-at problem "code"))
         (is equal nil (assoc "retry-after" headers :test #'string=))
         (true (>= milliseconds 200) "answered in ~D ms: it did not wait" milliseconds)
         (bz-check-event events "request_busy" :warn "DATABASE-POOL-EXHAUSTED" headers))
       (is equal '() (bz-events-of events "request_failed"))))))

(define-test a-request-of-a-closed-pool-is-a-500
  "A closed pool is no passing state: only a busy database and an exhausted pool
are 503."
  (bz-call-with-leased-pool
   (lambda (port events pool)
     (konbini.lib.sqlite:close-pool! pool)
     (multiple-value-bind (status headers problem)
         (bz-send port :get "/api/v1/archives/items")
       (is eql 500 status)
       (is equal "internal_error" (oa-at problem "code"))
       (bz-check-event events "request_failed" :error "DATABASE-POOL-CLOSED" headers)))))

(define-test a-read-that-meets-a-busy-database-answers-503
  "A reader waits for the recovery of the log's index
(RD-CALL-WITH-BUSY-DATABASE); a HEAD is answered as the GET, with no body."
  (bz-call-with-archives
   (lambda (application port path events)
     (declare (ignore application))
     (rd-call-with-busy-database
      path
      (lambda ()
        (multiple-value-bind (status headers problem)
            (bz-send port :get "/api/v1/archives/items")
          (is eql 503 status)
          (is equal "service_unavailable" (oa-at problem "code"))
          (is equal nil (assoc "retry-after" headers :test #'string=))
          (bz-check-event events "request_busy" :warn "DATABASE-BUSY" headers))
        (multiple-value-bind (status headers body)
            (hc-parse-response
             (hc-exchange port (ct-request-text :head "/api/v1/archives/items"
                                                (list (ct-authorization)) nil)
                          :timeout 30))
          (is eql 503 status)
          (is equal "application/problem+json"
              (cdr (assoc "content-type" headers :test #'string=)))
          (is equal "" body)))))))

(define-test a-write-that-waits-out-the-busy-timeout-answers-503-without-retry-after
  (bz-call-with-archives
   (lambda (application port path events)
     (declare (ignore application))
     (bz-call-holding-write!
      path
      (lambda ()
        (multiple-value-bind (status headers problem milliseconds)
            (bz-send port :post "/api/v1/archives/items")
          (is eql 503 status)
          (is equal "service_unavailable" (oa-at problem "code"))
          (is equal nil (assoc "retry-after" headers :test #'string=))
          (is equal "no-store" (cdr (assoc "cache-control" headers :test #'string=)))
          (true (>= milliseconds +bz-wait-ms+) "answered in ~D ms: it did not wait" milliseconds)
          (bz-check-event events "request_busy" :warn "DATABASE-BUSY" headers))
        (is equal '() (bz-events-of events "request_failed"))))
     ;; the writer gone, the same request is served: nothing was created and the
     ;; connection went back to the pool
     (is eql 201 (bz-send port :post "/api/v1/archives/items")))))

(define-test a-replacement-that-waits-out-the-busy-timeout-answers-503
  (bz-call-with-archives
   (lambda (application port path events)
     (declare (ignore application events))
     (multiple-value-bind (status headers) (bz-send port :post "/api/v1/archives/items")
       (is eql 201 status)
       (let ((location (cdr (assoc "location" headers :test #'string=)))
             (tag (cdr (assoc "etag" headers :test #'string=))))
         (bz-call-holding-write!
          path
          (lambda ()
            (is eql 503 (bz-send port :put location (cons "If-Match" tag))))))))))

(define-test a-read-beside-a-held-write-transaction-is-served
  "In WAL a reader does not wait for a writer."
  (bz-call-with-archives
   (lambda (application port path events)
     (declare (ignore application))
     (bz-call-holding-write!
      path
      (lambda ()
        (multiple-value-bind (status headers body milliseconds)
            (bz-send port :get "/api/v1/archives/items")
          (declare (ignore headers body))
          (is eql 200 status)
          (true (< milliseconds +bz-wait-ms+) "the read waited ~D ms" milliseconds))
        (is equal '() (bz-events-of events "request_busy")))))))
