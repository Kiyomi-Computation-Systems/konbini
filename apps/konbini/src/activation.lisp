;;;; The activation plan (ADR 0002, "Activation rules") and the start order
;;;; (ADR 0007, startup step 2). Pure.

(in-package #:konbini.app)

(defstruct (activation-plan (:constructor %make-activation-plan) (:copier nil))
  "Which services of a profile are enabled. ENABLED holds their
SERVICE-SPECs in start order; DISABLED the others in profile order."
  (profile nil :read-only t)
  (enabled '() :read-only t :type list)
  (disabled '() :read-only t :type list))

;;; The rules

(defun %settings? (object)
  "True when OBJECT is a proper list of (NAME . ENABLED?) pairs, NAME a string."
  (and (listp object)
       (nlet scan ((rest object))
         (cond ((null rest) t)
               ((and (consp rest) (consp (car rest)) (stringp (car (car rest))))
                (scan (cdr rest)))
               (t nil)))))

(defun %effective-states (services settings)
  "A table from service id to enabled?: the defaults of SERVICES, then each
setting of SETTINGS in order, so the last wins. A setting that names no
service changes nothing."
  (let ((states (make-hash-table :test 'eq))
        (by-name (make-hash-table :test 'equal)))
    (mapc (lambda (spec)
            (setf (gethash (service-spec-name spec) by-name) spec)
            (setf (gethash (service-spec-id spec) states)
                  (service-spec-default-enabled? spec)))
          services)
    (mapc (lambda (setting)
            (let ((spec (gethash (car setting) by-name)))
              (when spec
                (setf (gethash (service-spec-id spec) states) (and (cdr setting) t)))))
          settings)
    states))

(defun %check-settings! (services settings)
  "Rule 3, then rule 4, over SETTINGS for SERVICES."
  (let ((names (make-hash-table :test 'equal))
        (disabling (make-hash-table :test 'equal)))
    (mapc (lambda (spec) (setf (gethash (service-spec-name spec) names) t)) services)
    (let ((unknown (find-if-not (lambda (setting) (gethash (car setting) names)) settings)))
      (when unknown
        (error 'activation-invalid :reason :unknown-service :name (car unknown))))
    (mapc (lambda (setting)
            (unless (cdr setting) (setf (gethash (car setting) disabling) t)))
          settings)
    (let ((required (find-if (lambda (spec)
                               (and (service-spec-required? spec)
                                    (gethash (service-spec-name spec) disabling)))
                             services)))
      (when required
        (error 'activation-invalid :reason :required-disabled
                                   :name (service-spec-name required))))))

(defun %check-dependencies! (enabled states)
  "ACTIVATION-INVALID :DEPENDENCY-DISABLED at the first of ENABLED, in profile
order, that depends on a service STATES says is disabled."
  (let ((broken (find-if (lambda (spec)
                           (notevery (lambda (dependency) (gethash dependency states))
                                     (service-spec-depends-on spec)))
                         enabled)))
    (when broken
      (error 'activation-invalid :reason :dependency-disabled
                                 :name (service-spec-name broken)))))

(defun %start-order (enabled)
  "ENABLED, in profile order, in start order: repeatedly the first service
whose dependencies are all taken."
  (let ((taken (make-hash-table :test 'eq)))
    (nlet next ((remaining enabled) (order '()))
      (if (endp remaining)
          (nreverse order)
          (let ((ready (find-if (lambda (spec)
                                  (every (lambda (dependency) (gethash dependency taken))
                                         (service-spec-depends-on spec)))
                                remaining)))
            (unless ready
              (error 'profile-invalid :reason :dependency-cycle
                                      :service (service-spec-id (car remaining))))
            (setf (gethash (service-spec-id ready) taken) t)
            (next (remove ready remaining :test #'eq) (cons ready order)))))))

(defun make-activation-plan (profile settings)
  "The ACTIVATION-PLAN of PROFILE under SETTINGS, a list of
(NAME . ENABLED?) pairs, the explicit enable and disable settings, with NAME
a service name as a string and ENABLED? a generalized boolean.

The rules of ADR 0002, in this order:

1. start with the profile's default-enabled services;
2. apply each setting to the service it names;
3. a setting that names no service of the profile is ACTIVATION-INVALID
   :UNKNOWN-SERVICE with that name (the first such in SETTINGS order);
4. a setting that disables a required service is ACTIVATION-INVALID
   :REQUIRED-DISABLED with that name (the first such in profile order).

Rule 3 is tested before rule 4. Then, from ADR 0007 step 2: an enabled
service that depends on a disabled one is ACTIVATION-INVALID
:DEPENDENCY-DISABLED with the enabled service's name (the first such in
profile order). A setting that enables an optional service that is not
default-enabled enables it. Two settings for one name: the last wins.

ENABLED is in start order: a service comes after every service it depends
on, and among services that may come next the one earlier in the profile
comes first (the stable profile-order tie breaker). The same profile and
settings always give the same order.

TYPE-ERROR for a PROFILE that is not a profile or SETTINGS that is not a
list of such pairs."
  (check-type profile profile)
  (check-type settings (satisfies %settings?))
  (let* ((services (profile-services profile))
         (states (%effective-states services settings)))
    (%check-settings! services settings)
    (let ((enabled (remove-if-not (lambda (spec) (gethash (service-spec-id spec) states))
                                  services)))
      (%check-dependencies! enabled states)
      (%make-activation-plan
       :profile profile
       :enabled (%start-order enabled)
       :disabled (remove-if (lambda (spec) (gethash (service-spec-id spec) states))
                            services)))))

(defun configuration-settings (profile configuration)
  "The settings MAKE-ACTIVATION-PLAN takes, read from CONFIGURATION, an
EFFECTIVE-CONFIG assembled for PROFILE: one pair for each service of the
profile, in profile order, with the value of its SERVICE-ENABLED-KEY."
  (check-type profile profile)
  (mapcar (lambda (spec)
            (cons (service-spec-name spec)
                  (konbini.lib.config:config-true?
                   configuration (service-enabled-key (service-spec-name spec)))))
          (profile-services profile)))

(defun plan-enabled? (plan id)
  "True when the service with ID is enabled in PLAN."
  (check-type plan activation-plan)
  (check-type id keyword)
  (and (find id (activation-plan-enabled plan) :key #'service-spec-id :test #'eq) t))

(defun plan-lock-names (plan)
  "The names of the services whose database lock the application takes
under PLAN, in profile order: every enabled service that owns a database
(Phase 1 plan, decision 10) and every deletion participant of the profile, enabled or
not (ADR 0005, \"Who takes the lock\"; ADR 0007, startup step 2): its data
can be purged while it is disabled."
  (check-type plan activation-plan)
  (let ((enabled (make-hash-table :test 'eq)))
    (mapc (lambda (spec) (setf (gethash (service-spec-id spec) enabled) t))
          (activation-plan-enabled plan))
    (mapcar #'service-spec-name
            (remove-if-not (lambda (spec)
                             (or (service-spec-deletion-participant spec)
                                 (and (gethash (service-spec-id spec) enabled)
                                      (service-spec-database? spec))))
                           (profile-services (activation-plan-profile plan))))))

(defun plan-authenticating-service (plan)
  "The SERVICE-SPEC of the one service enabled in PLAN that authenticates for the
application (:AUTHENTICATOR of MAKE-SERVICE-SPEC), or NIL when none does. Two or
more are a MULTIPLE-AUTHENTICATORS with their names in start order."
  (check-type plan activation-plan)
  (let ((claimants (remove-if-not #'service-spec-authenticator (activation-plan-enabled plan))))
    (when (rest claimants)
      (error 'multiple-authenticators :services (mapcar #'service-spec-name claimants)))
    (first claimants)))
