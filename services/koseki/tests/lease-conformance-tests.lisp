(in-package #:konbini.service.koseki.tests)

;;;; The runs of the two groups of konbini.lib.leases/conformance over the deletion operation (ADR 0018,
;;;; "Which service runs which group": koseki, LEASE-TOKEN-EXPIRY-DRAIN and LEASE-ATTEMPTS-BACKOFF,
;;;; "deletion operation"). WP35 and WP37 write the adapter here, with MAKE-LEASE-ADAPTER over
;;;; src/deletion-leases.lisp and :STATING '(:ONE-HELD-LEASE), and the two DEFINE-CONFORMANCE-RUN forms.
;;;; COMPLETE of the adapter acknowledges whoever is left and then calls FINALIZE-DELETION!; so that the
;;;; finalization itself refuses a stale token is for deletion-finalization-tests.lisp.

(define-test the-service-runs-both-lease-groups-for-the-deletion-operation
  ;; Until both runs are here `make lint` has the finding conformance-run/suite-not-run, and the list of
  ;; pending runs has two lines for koseki.
  ;; THE DEFECT TO PLANT: every expiry free, and a step that does not ask for the time
  (is equal '(("koseki" "lease-token-expiry-drain" "deletion operation"))
      (conforming-runs "lease-token-expiry-drain"))
  (is equal '(("koseki" "lease-attempts-backoff" "deletion operation"))
      (conforming-runs "lease-attempts-backoff")))
