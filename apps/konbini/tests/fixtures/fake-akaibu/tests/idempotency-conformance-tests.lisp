(in-package #:konbini.service.fake-akaibu.tests)

;;;; The run of the group IDEMPOTENCY-GATE of konbini.lib.idempotency/conformance
;;;; (ADR 0018, "Which service runs which group": one run for the service). It is
;;;; the example for the adapter of a real service. Helpers of this file are
;;;; prefixed GATE-.

(defun gate-call-with-service (path clock function)
  "FUNCTION is given a CLIENT, which holds the service and the context that the
application gives its factories."
  (with-started-service (service path)
    (funcall function (make-test-client service :wall-clock clock))))

(defun gate-operation-stages (client operation-id wrap)
  "The stages of OPERATION-ID, of the functions that its factory passes, with WRAP's gate."
  (let ((functions (cond ((string= operation-id "archives.saveItem")
                          (konbini.service.fake-akaibu.http:save-stage-functions
                           (client-service client) (client-context client))))))
    (apply #'konbini.lib.http:make-operation-stages
           :idempotency-gate (funcall wrap (getf functions :idempotency-gate))
           ;; the first of two arguments of one name is the one that counts
           functions)))

(defun gate-application-stages (subject)
  (flet ((pass (value)
           (lambda (&rest arguments)
             (declare (ignore arguments))
             (values :pass value))))
    (konbini.lib.http:make-application-stages
     :admit (pass nil) :transport (pass nil) :rate-limit (pass nil)
     :authenticate (pass (fixture-request-context :subject-id subject)))))

(defun gate-answer (outcome result)
  "The two values of RUN-REQUEST-STAGES as the suite takes an answer. The body is the octets
that the application writes."
  (if (or (eq :refused outcome) (konbini.lib.http:refusal? result))
      (list :refused (konbini.lib.http:refusal-code result))
      (destructuring-bind (status headers body) result
        (list :answered status headers
              (and body (sb-ext:string-to-octets (write-json body) :external-format :utf-8))))))

(defun gate-send (client operation-id subject key body wrap)
  "Take the request with BODY, a string of JSON, to its operation, as the application does."
  (let* ((route (find operation-id
                      (konbini.lib.http:route-table-routes (client-table client))
                      :key (lambda (route)
                             (konbini.lib.http:operation-id
                              (konbini.lib.http:route-operation route)))
                      :test #'string=))
         (octets (sb-ext:string-to-octets body :external-format :utf-8)))
    (multiple-value-call #'gate-answer
      (konbini.lib.http:run-request-stages
       (gate-application-stages subject)
       (konbini.lib.http:make-request-head
        :content-length (length octets) :content-type "application/json" :idempotency-key key)
       :found
       :route route
       :request (list :method :post :path (concatenate 'string *mount* "/saved-items")
                      :path-parameters '() :query '() :headers '())
       :operation-stages (gate-operation-stages client operation-id wrap)
       :max-body-bytes 100000
       :read-chunk (lambda () (prog1 octets (setf octets nil)))))))

(defun gate-build-request (client operation-id subject kind)
  "The body of a request. The refused one asks for a title that is taken."
  (declare (ignore operation-id))
  (let ((title (format nil "~(~A~) of ~A" kind subject)))
    (when (eq :refused kind)
      (create-item! (client-service client) subject *id-1* title nil *at*))
    (format nil "{\"title\":~S,\"note\":\"é\"}" title)))

(defun gate-cleanup (client)
  "The service has no maintenance worker: a keyed creation removes the expired records."
  (gate-send client "archives.saveItem" +fixture-subject-id+ "cleanup"
             "{\"title\":\"cleanup\"}" #'identity))

(defun gate-adapter ()
  (konbini.lib.idempotency.conformance:make-idempotency-adapter
   :manifests (list (konbini.service.fake-akaibu.http:fake-akaibu-manifest)
                    (konbini.service.fake-akaibu.http:fake-akaibu-administration-manifest))
   :registry (fake-akaibu-registry)
   :operations (list (konbini.lib.idempotency.conformance:make-keyed-operation
                      ;; it always makes an item, so no success of it changes nothing
                      "archives.saveItem" :replay :first-answer :without '(:no-op)))
   :call-with-service #'gate-call-with-service
   :subjects (constantly (list +fixture-subject-id+ "00000000-0000-7000-8000-000000000009"))
   :build-request #'gate-build-request
   :send #'gate-send
   :cleanup #'gate-cleanup))

(konbini.lib.test-support:define-conformance-run
    (konbini.lib.idempotency.conformance:idempotency-gate)
  :service "fakeakaibu" :adapter-label "service" :adapter (gate-adapter))

;; What the run leaves out by a statement of the adapter. A line more is an assertion less.
(define-test gate-what-the-run-leaves-out
  (is equal '(("archives.saveItem" :no-op))
      (konbini.lib.idempotency.conformance:idempotency-waivers (gate-adapter))))

(define-test gate-the-service-runs-the-group-once
  (is equal '(("fakeakaibu" "idempotency-gate" "service"))
      (mapcar (lambda (run)
                (list (konbini.lib.test-support:conformance-assignment-service run)
                      (konbini.lib.test-support:conformance-assignment-group run)
                      (konbini.lib.test-support:conformance-assignment-adapter run)))
              (konbini.lib.test-support:conformance-runs
               "KONBINI.SERVICE.FAKE-AKAIBU.TESTS"))))
