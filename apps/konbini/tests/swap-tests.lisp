;;;; A capability does not show who provides it (ADR 0003, "Enforcement and
;;;; verification" and AC 3; ADR 0001, "Enforcement and verification"; Phase 2
;;;; plan, WP22): a provider named akaibu binds /api/v1/archives and nothing a
;;;; client reads says so, and another provider in fake-akaibu's place changes
;;;; no route and no octet of the document.

(in-package #:konbini.app.tests)

;;; The provider named akaibu. Provisional until Phase 4 gives the real Akaibu,
;;; whose own service identifier this stands in for.

(defun sw-answer! (recorder port method target expected &key headers body)
  "Send one request of the fixture subject, require EXPECTED and that it holds to the
document; the response's headers."
  (multiple-value-bind (status operation findings response-headers)
      (ct-send! recorder port method target :headers (cons (ct-authorization) headers)
                                                :body body)
    (declare (ignore operation))
    (is eql expected status "~A ~A" method target)
    (is equal '() (ct-findings-text findings) "~A ~A" method target)
    response-headers))

(defun sw-archives-answers! (recorder port)
  "Successes and refusals of the archives, those of routing included."
  (let* ((items "/api/v1/archives/items")
         (absent (concatenate 'string items "/" +ct-full-item-id+))
         (created (sw-answer! recorder port :post items 201
                              :headers (ct-post-headers) :body "{\"title\":\"one\"}"))
         (item (cdr (assoc "location" created :test #'string=)))
         (tag (cdr (assoc "etag" created :test #'string=))))
    (sw-answer! recorder port :get items 200)
    (sw-answer! recorder port :head items 200)
    (sw-answer! recorder port :get item 200)
    (sw-answer! recorder port :get item 304 :headers (list (cons "If-None-Match" tag)))
    (sw-answer! recorder port :get absent 404)
    (sw-answer! recorder port :get "/api/v1/archives/nothing" 404)
    (sw-answer! recorder port :delete items 405)
    (sw-answer! recorder port :get items 406 :headers (list (cons "Accept" "text/html")))
    (sw-answer! recorder port :post items 409
                :headers (ct-post-headers) :body "{\"title\":\"one\"}")
    (sw-answer! recorder port :put item 412
                :headers (ct-post-headers (cons "If-Match" "\"stale\""))
                :body "{\"title\":\"uno\"}")
    (sw-answer! recorder port :post items 422 :headers (ct-post-headers) :body "{\"title\":\"\"}")
    (sw-answer! recorder port :put item 428 :headers (ct-post-headers) :body "{\"title\":\"uno\"}")))

(defun sw-akaibu-pool (application)
  (konbini.service.fake-akaibu::%pool (spine-service application "akaibu")))

(define-test a-provider-named-akaibu-serves-the-archives-without-saying-so
  (multiple-value-bind (on-event events) (bz-events-recorder)
    (let ((recorder nil))
      (sw-call-with-profile
       (sw-renamed-profile :akaibu) "akaibu"
       (lambda (application port directory)
         ;; the provider is there, under its name
         (true (typep (spine-service application "akaibu") 'konbini.service.fake-akaibu:fake-akaibu))
         (false (spine-service application "fake-akaibu"))
         (setf recorder (make-ct-recorder :document (ct-document port)))
         (is equal '() (sw-surface-leaks application port))
         (ct-operational! recorder port)
         (sw-archives-answers! recorder port)
         (bz-shorten! application "akaibu")
         (bz-call-holding-write!
          (concatenate 'string directory "akaibu.db")
          (lambda ()
            (sw-answer! recorder port :post "/api/v1/archives/items" 503
                        :headers (ct-post-headers) :body "{\"title\":\"busy\"}")))
         ;; its one connection taken: not ready
         (konbini.lib.sqlite:with-pooled-connection (connection (sw-akaibu-pool application))
           (declare (ignore connection))
           (sw-answer! recorder port :get "/health/ready" 503)))
       :pairs '(("akaibu.database.pool-size" . "1")
                ("akaibu.database.checkout-timeout-ms" . "200")
                ("akaibu.database.readiness-timeout-ms" . "200"))
       :on-event on-event)
      ;; one of two connections lost: degraded
      (sw-call-with-profile
       (sw-renamed-profile :akaibu) "akaibu"
       (lambda (application port directory)
         (declare (ignore directory))
         (rd-lose-connection! (sw-akaibu-pool application))
         (multiple-value-bind (status operation findings headers octets)
             (ct-send! recorder port :get "/health/ready")
           (declare (ignore operation headers))
           (is eql 200 status)
           (is equal '() (ct-findings-text findings))
           (is eq :true (oa-at (konbini.lib.json:parse-json octets) "degraded"))))
       :pairs '(("akaibu.database.pool-size" . "2")))
      (is equal '() (ns-distinct (ct-recorder-leaks recorder)))
      ;; the log, which is no public artifact, does name it
      (true (find "akaibu" (bz-events-of events "request_busy")
                  :key (lambda (event) (second (member "service" (cddr event) :test #'equal)))
                  :test #'equal)
            "~S" (funcall events)))))

;;; The swap

(defun sw-surface (profile archives-name)
  "Three values of PROFILE as served: the (METHOD TEMPLATE) of its routes, the
octets of its document, and the body of GET /api/v1/archives/items."
  (let (routes document list-body)
    (sw-call-with-profile
     profile archives-name
     (lambda (application port directory)
       (declare (ignore directory))
       (setf routes (sw-routes application)
             document (sw-served-document port))
       (multiple-value-bind (status headers body)
           (hc-parse-response
            (hc-exchange port (ct-request-text :get "/api/v1/archives/items"
                                               (list (ct-authorization)) nil)
                         :timeout 30))
         (declare (ignore headers))
         (is eql 200 status)
         (setf list-body body))))
    (values routes document list-body)))

(defun sw-differences (profile archives-name)
  "What PROFILE, as served, changes of the full profile's surface: a list of
:ROUTES and :DOCUMENT, and the body of its list."
  (multiple-value-bind (routes document)
      (sw-surface (konbini.app.full:make-full-profile) "fake-akaibu")
    (multiple-value-bind (other-routes other-document body) (sw-surface profile archives-name)
      (values (append (if (equal routes other-routes) '() '(:routes))
                      (if (equalp document other-document) '() '(:document)))
              body))))

(define-test another-service-identifier-changes-no-route-and-no-octet-of-the-document
  (is equal '() (sw-differences (sw-renamed-profile :akaibu) "akaibu")))

(define-test another-provider-of-the-archives-changes-no-route-and-no-octet-of-the-document
  (multiple-value-bind (differences body) (sw-differences (sw-vault-profile) nil)
    (is equal '() differences)
    ;; and it is the other provider that answers
    (true (search "from the vault" body) "~A" body)))

(define-test a-provider-that-changes-one-path-changes-the-routes-and-the-document
  (is equal '(:routes :document)
      (sw-differences (sw-vault-profile :paths '(("/items/{item_id}" . "/things/{item_id}")))
                      nil)))
