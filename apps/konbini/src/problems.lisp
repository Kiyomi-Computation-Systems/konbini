;;;; The application's problem catalog (ADR 0003, "Client and server errors";
;;;; Phase 2, decision 11): plain data, read by READ-PROBLEM-CATALOG at startup
;;;; step 2, before anything listens.

(in-package #:konbini.app)

(defun %problem-entry (code status title detail)
  (list :type (concatenate 'string +problem-type-prefix+ (substitute #\- #\_ code))
        :code code :status status :title title :detail detail))

(defun application-problems ()
  "The application's problem catalog as plain data, a fresh list: the shared
mappings of ADR 0003 and the three codes decision 11 adds."
  (mapcar
   (lambda (row) (apply #'%problem-entry row))
   '(("malformed_request" 400 "Malformed request" "The request could not be read.")
     ("insecure_transport" 403 "Insecure transport"
      "The request must use an encrypted connection.")
     ("unauthorized" 401 "Unauthorized" "Authentication is missing or not valid.")
     ("forbidden" 403 "Forbidden" "The request is not permitted.")
     ("not_found" 404 "Not found" "The route or resource does not exist.")
     ("method_not_allowed" 405 "Method not allowed" "The path does not support the method.")
     ("not_acceptable" 406 "Not acceptable" "No supported representation is acceptable.")
     ("conflict" 409 "Conflict" "The request conflicts with the current state.")
     ("idempotency_key_reused" 409 "Idempotency key reused"
      "The idempotency key was used for a different request.")
     ("precondition_failed" 412 "Precondition failed" "The resource validator is stale.")
     ("payload_too_large" 413 "Payload too large" "The request body is over the limit.")
     ("unsupported_media_type" 415 "Unsupported media type"
      "The request media type is not supported.")
     ("validation_error" 422 "Validation error" "The input breaks the operation's rules.")
     ("invalid_cursor" 422 "Invalid cursor" "The cursor is not valid.")
     ("precondition_required" 428 "Precondition required" "If-Match is required.")
     ("rate_limited" 429 "Rate limited" "A request limit was exceeded.")
     ("request_header_fields_too_large" 431 "Request header fields too large"
      "The request line and headers are over the limit.")
     ("internal_error" 500 "Internal error" "The server could not handle the request.")
     ("upstream_failure" 502 "Upstream failure" "A provider returned an invalid response.")
     ("service_unavailable" 503 "Service unavailable"
      "The server cannot handle the request now."))))

(defun %application-problem-statuses ()
  "The codes the application answers with itself, each with its status. The
library checks its own (+REQUIRED-PROBLEMS+); a catalog that lacks one of
these, or gives it another status, fails the start."
  '(("malformed_request" . 400) ("unauthorized" . 401) ("insecure_transport" . 403)
    ("not_found" . 404) ("method_not_allowed" . 405) ("payload_too_large" . 413)
    ("rate_limited" . 429) ("request_header_fields_too_large" . 431)
    ("internal_error" . 500) ("service_unavailable" . 503)))

(defun %wrong-problem (catalog)
  "What is wrong with CATALOG's entries for the codes the application answers
with, as a report, or NIL."
  (nlet next ((rest (%application-problem-statuses)))
    (if (endp rest)
        nil
        (destructuring-bind (code . status) (first rest)
          (let ((entry (find-catalog-entry catalog code)))
            (cond ((null entry) (format nil "the catalog has no problem ~A" code))
                  ((/= status (entry-status entry))
                   (format nil "the problem ~A has not the status ~D" code status))
                  (t (next (cdr rest)))))))))

(defun read-application-catalog (problems)
  "The PROBLEM-CATALOG of PROBLEMS, plain data, and NIL; or NIL and a report
of why it is refused: the library refuses it, or it lacks a code the
application answers with, or gives one another status."
  (handler-case
      (let* ((catalog (read-problem-catalog problems))
             (wrong (%wrong-problem catalog)))
        (if wrong
            (values nil wrong)
            (values catalog nil)))
    (catalog-invalid (condition)
      (values nil (princ-to-string condition)))))
