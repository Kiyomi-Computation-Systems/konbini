;;;; Readiness and the internal health report (ADR 0007, "Liveness,
;;;; readiness, and degradation"). Shell code: it reads the application's
;;;; state and clock and calls SERVICE-HEALTH of each enabled service.

(in-package #:konbini.app)

(defun %readiness-budget-ms (application)
  "application.health.readiness-budget-ms of APPLICATION."
  (konbini.lib.config:config-value (application-runtime-configuration application)
                                   "application.health.readiness-budget-ms"))

(defun %ask-health (entry context)
  "Ask the service ENTRY for its health with CONTEXT: (READY? DEGRADED? REASONS)
as a fresh list, or NIL when SERVICE-HEALTH signals an ERROR or answers what is
not a HEALTH. No lock is held."
  (handler-case
      (let ((health (konbini.lib.lifecycle:service-health (service-runtime-service entry)
                                                          context)))
        (list (konbini.lib.lifecycle:health-ready? health)
              (konbini.lib.lifecycle:health-degraded? health)
              (copy-list (konbini.lib.lifecycle:health-reasons health))))
    (error () nil)))

(defun application-readiness (application)
  "The readiness of APPLICATION, one of :READY, :DEGRADED and :NOT-READY: what
GET /health/ready answers through READINESS-RESPONSE. Safe from any thread;
it holds no lock of the application while a service is asked.

:NOT-READY unless the application is :RUNNING: so it is before APP-04, and
from the moment APP-09 or APP-10 is applied.

In :RUNNING the request gets one deadline: the application's clock now plus
application.health.readiness-budget-ms. Each service of the registry, in the
order of construction, is then asked with SERVICE-HEALTH and an
OPERATION-CONTEXT of that deadline and that clock (its stop request is never
set), so each service receives what is left of the budget. The answer is
:NOT-READY, and no later service is asked, as soon as

- the deadline has been reached before a service's turn, or is found reached
  after its answer;
- a service's lifecycle state is not :RUNNING;
- a service answers a HEALTH that is not READY?;
- a service's SERVICE-HEALTH signals an ERROR (nothing else is handled).

Otherwise the application's state is read once more, and the answer is
:NOT-READY when it is no longer :RUNNING: an answer begun before a shutdown
never says ready after it. Else it is :DEGRADED when at least one service's
HEALTH is DEGRADED?, and :READY when none is. With :DEGRADED there is a second
value, for the log: a list of (NAME . REASONS), one for each service that is
degraded, in the order they were asked. A disabled service is not in the registry and is
never asked. With no service at all a running application is :READY.

The first value is all that GET /health/ready tells a client: no name, reason
or state."
  (check-type application application-runtime)
  (if (not (eq :running (application-state application)))
      :not-ready
      (let* ((clock (application-runtime-clock application))
             (deadline-ms (+ (funcall clock) (%readiness-budget-ms application)))
             (context (konbini.lib.lifecycle:make-operation-context
                       :deadline-ms deadline-ms :clock clock)))
        (nlet ask ((entries (application-services application)) (degraded '()))
          (cond ((endp entries)
                 ;; The services took time to answer: a shutdown that began
                 ;; meanwhile decides.
                 (cond ((not (eq :running (application-state application))) :not-ready)
                       (degraded (values :degraded (reverse degraded)))
                       (t :ready)))
                ((>= (funcall clock) deadline-ms) :not-ready)
                ((not (eq :running (%service-state (first entries)))) :not-ready)
                (t
                 (let ((answer (%ask-health (first entries) context)))
                   (cond ((or (null answer) (not (first answer))) :not-ready)
                         ((>= (funcall clock) deadline-ms) :not-ready)
                         (t (ask (rest entries)
                                 (if (second answer)
                                     (cons (cons (service-runtime-name (first entries))
                                                 (third answer))
                                           degraded)
                                     degraded)))))))))))

(defun application-health-report (application)
  "The internal health report of APPLICATION: a fresh list with one property
list for each service of the registry, in the order of construction, for
logs and for an operator, never for a public response:

  (:kind :service :name NAME :state STATE :impact :required
   :ready? BOOLEAN :degraded? BOOLEAN :reasons KEYWORDS :checked-at-ms TIME)

NAME is the service's name, STATE its lifecycle state, TIME the application's
clock when the service was asked. A service that is :RUNNING is asked with
SERVICE-HEALTH under one readiness budget for the whole report, as
APPLICATION-READINESS does; REASONS is a fresh list of its HEALTH-REASONS. A
service in another state is not asked: READY? and DEGRADED? are NIL and
REASONS is (:NOT-RUNNING). A SERVICE-HEALTH that signals an ERROR gives
READY? NIL and REASONS (:HEALTH-CHECK-FAILED); one whose turn comes after the
budget is spent is not asked and gives (:BUDGET-EXHAUSTED). It holds only
names, states and reason keywords: no path, value or condition. Safe from any
thread."
  (check-type application application-runtime)
  (let* ((clock (application-runtime-clock application))
         (deadline-ms (+ (funcall clock) (%readiness-budget-ms application)))
         (context (konbini.lib.lifecycle:make-operation-context
                   :deadline-ms deadline-ms :clock clock)))
    (mapcar (lambda (entry)
              (let* ((now (funcall clock))
                     (state (%service-state entry))
                     (answer (cond ((not (eq :running state)) (list nil nil '(:not-running)))
                                   ((>= now deadline-ms) (list nil nil '(:budget-exhausted)))
                                   (t (or (%ask-health entry context)
                                          (list nil nil '(:health-check-failed)))))))
                (destructuring-bind (ready? degraded? reasons) answer
                  (list :kind :service :name (service-runtime-name entry) :state state
                        :impact :required :ready? ready? :degraded? degraded?
                        :reasons reasons :checked-at-ms now))))
            (application-services application))))
