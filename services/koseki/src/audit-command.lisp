(in-package #:konbini.service.koseki)

;;;; The operator command audit (the verification plan, "Read-only durable invariant verifier"). Shell.

(defun %log-finding! (service finding)
  "The event of FINDING, as AUDIT-DATABASE! describes it."
  (let ((subjects (remove-if-not #'uuidv7? (finding-subjects finding))))
    (multiple-value-bind (level code)
        (ecase (finding-severity finding)
          (:violation (values :error "invariant_violated"))
          (:warning (values :warn "invariant_warning")))
      (apply #'log-service-event! service level code
             "invariant" (finding-name finding)
             "count" (finding-count finding)
             (and subjects (list "subjects" (%joined-names subjects)))))))

(defun audit-database! (service connection)
  "The operator command audit. SERVICE is constructed and not started; CONNECTION refuses writes and
is in a read transaction, so the command runs beside serve. It takes no option. It logs, in this
order:

- for each of INVARIANT-FINDINGS, :ERROR \"invariant_violated\" or, for a warning, :WARN
  \"invariant_warning\", with the fields invariant (its name), count (rows) and subjects, at most five
  identifiers joined by a comma, left out when there is none. A text that is not a canonical UUIDv7 is
  left out too, since a damaged column may hold a login name;
- always, :INFO \"audit_completed\", with checks, violations and warnings, three counts of checks.

:DONE without a violation, warnings or not; else (values :REFUSED \"invariants_violated\"), which the
application ends with status 1.

This function alone decides the lines and the outcome: the owner has not yet answered question 2 of
the plan, and it follows the recommended answer A."
  (%require-unprinted service 'koseki)
  (let* ((findings (invariant-findings connection))
         (violations (count :violation findings :key #'finding-severity)))
    (dolist (finding findings)
      (%log-finding! service finding))
    (log-service-event! service :info "audit_completed"
                        "checks" (length *koseki-invariants*)
                        "violations" violations
                        "warnings" (- (length findings) violations))
    (if (zerop violations)
        :done
        (values :refused "invariants_violated"))))
