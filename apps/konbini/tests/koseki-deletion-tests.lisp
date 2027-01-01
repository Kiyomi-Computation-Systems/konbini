(in-package #:konbini.app.tests)

;;;; Asking for a deletion, reading and resuming one over HTTP (Phase 3 plan, WP34 and WP35):
;;;; services/koseki/src/http/own-deletion-route.lisp and deletion-routes.lisp. The helpers are prefixed
;;;; KSX-.

(defparameter *ksx-headers*
  (list (cons "Accept" "application/json"))
  "What each request of this file sends beside its credential.")

(define-test an-own-deletion-clears-the-cookie-and-says-no-location
  ;; ADR 0014, "The 202 of POST /me/deletion carries the operation's identifier in its body and no
  ;; Location"; ADR 0012 AC 2. THE DEFECT TO PLANT: a Location
  (ks-call-with-application
   (lambda (application port events path)
     (declare (ignore events))
     (let ((credential (ks-add-session! application path)))
       (declare (ignore credential))
       (kss-execute! path "INSERT INTO password_credentials (subject, phc, version) VALUES (?, ?, 1)"
                     +ks-subject+ (ksx-phc application))
       (let ((session (ks-session-headers port "hana")))
         (multiple-value-bind (status headers body)
             (ks-request port :post "/api/v1/accounts/me/deletion"
                         :headers (append *ksx-headers* session)
                         :body (format nil "{\"current_password\":\"~A\"}" *ks-password*))
           (is eql 202 status)
           (true (search "Max-Age=0" (or (cdr (assoc "set-cookie" headers :test #'string=)) "")))
           (false (assoc "location" headers :test #'string=))
           (true (search "operation_id" body)))
         (is eql 401 (values (ks-request port :get "/api/v1/accounts/me" :headers session))))))))

(defun ksx-phc (application)
  "The hash of *KS-PASSWORD* by the service of APPLICATION."
  (konbini.service.koseki:with-hash-slot
      (slot (konbini.service.koseki:koseki-password-hasher (spine-service application "koseki")))
    (konbini.service.koseki:hash-password slot (konbini.service.koseki:make-password *ks-password*))))

(define-test every-documented-answer-of-the-deletions-is-given-and-no-other
  ;; ADR 0008, "coverage gate". WP34 and WP35 send a request for each entry, as
  ;; EVERY-DOCUMENTED-ANSWER-OF-THE-AUDIT-EVENTS-IS-GIVEN-AND-NO-OTHER does, after which the ledger lacks
  ;; nothing. THE DEFECT TO PLANT: a status left out here
  (let ((recorder nil)
        (pointers (ksl-owned-pointers
                   'every-documented-answer-of-the-deletions-is-given-and-no-other)))
    (ks-call-with-application
     (lambda (application port events path)
       (declare (ignore application events path))
       (setf recorder (make-ct-recorder :document (ct-document port)))
       (is = 59 (length (ks-ledger-findings recorder pointers)))))
    (is equal '() (ks-ledger-findings recorder pointers))))
