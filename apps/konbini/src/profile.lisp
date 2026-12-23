;;;; The profile value (ADR 0002, "Static closure"): ordered data that says
;;;; which services an executable compiles in. Pure: making a profile
;;;; changes no registry, and nothing here runs when a system loads.

(in-package #:konbini.app)

(defstruct (service-spec (:constructor %make-service-spec) (:copier nil))
  "One compiled-in service of a profile. See MAKE-SERVICE-SPEC."
  (id nil :read-only t :type keyword)
  (required? nil :read-only t :type boolean)
  (default-enabled? t :read-only t :type boolean)
  (constructor #'identity :read-only t :type function)
  (route-provider nil :read-only t :type (or null function))
  (database? nil :read-only t :type boolean)
  (migration-registry nil :read-only t :type (or null function))
  (depends-on '() :read-only t :type list)
  (declarations '() :read-only t :type list)
  (rules '() :read-only t :type list)
  (stall-thresholds-seconds '() :read-only t :type list))

;;; The name grammar

(defun %name-character-ok? (character previous)
  "True when CHARACTER may follow PREVIOUS, the character before it or NIL at
the start, in a service name: a letter at the start, afterwards a letter, a
digit or a hyphen that does not follow another hyphen."
  (cond ((null previous) (char<= #\a character #\z))
        ((char= character #\-) (char/= previous #\-))
        (t (or (char<= #\a character #\z) (char<= #\0 character #\9)))))

(defun %service-name? (name)
  "True when NAME, a string already downcased, is lowercase letters, digits
and single hyphens, begins with a letter and does not end in a hyphen."
  (let ((length (length name)))
    (and (plusp length)
         (char/= (char name (1- length)) #\-)
         (nlet scan ((index 0) (previous nil))
           (cond ((= index length) t)
                 ((%name-character-ok? (char name index) previous)
                  (scan (1+ index) (char name index)))
                 (t nil))))))

(defun %service-id? (object)
  "True when OBJECT is a keyword whose downcased name is a valid service name."
  (and (keywordp object) (%service-name? (string-downcase (symbol-name object)))))

(defun %keyword-list? (object)
  "True when OBJECT is a proper list of keywords."
  (and (listp object)
       (nlet scan ((rest object))
         (cond ((null rest) t)
               ((and (consp rest) (keywordp (car rest))) (scan (cdr rest)))
               (t nil)))))

(defun %positive-integer-list? (object)
  "True when OBJECT is a proper list of positive integers."
  (and (listp object)
       (nlet scan ((rest object))
         (cond ((null rest) t)
               ((and (consp rest) (typep (car rest) '(integer 1))) (scan (cdr rest)))
               (t nil)))))

(defun make-service-spec (&key id required? (default-enabled? t) constructor route-provider
                            database? migration-registry (depends-on '()) (declarations '()) (rules '())
                            (stall-thresholds-seconds '()))
  "The specification of one compiled-in service.

- ID: a keyword whose name, downcased, is the service's name: lowercase
  letters, digits and single hyphens, beginning with a letter (for example
  :SPINE-STORE, name \"spine-store\"). The name is the configuration owner
  and the first segment of the service's keys.
- REQUIRED?: the service cannot be disabled (activation rule 4).
- DEFAULT-ENABLED?: it is enabled unless a setting says otherwise.
- CONSTRUCTOR: a function called as
  (funcall constructor :name NAME :configuration SLICE :process-generation G
                       :clock CLOCK :worker-settings SETTINGS :jitter JITTER
                       :report-worker-event REPORT)
  where
  - NAME is the service's name, SLICE its CONFIG-SLICE and G the process
    generation;
  - CLOCK is the application's clock: the function MAKE-APPLICATION was
    given, a function of no arguments returning monotonic milliseconds;
  - SETTINGS is a fresh property list (:RESTART-MAX N :RESTART-WINDOW-SECONDS N
    :CANCEL-WAIT-MS N) of the configuration keys
    application.worker.restart-max, application.worker.restart-window-seconds
    and application.worker.cancel-wait-ms, for the service's supervisor;
  - JITTER is a function of no arguments returning a real number from 0
    up to but not including 1, for restart backoff;
  - REPORT is a function of three arguments, (EVENT WORKER-NAME CRITICAL?),
    safe to call from any thread, that reports a worker event of this
    service to the application. EVENT is :WORKER-FAILURE or :WORKER-TERMINAL
    (a worker that exhausted its restart budget, or stayed stalled for the
    cancel wait); WORKER-NAME is a string and CRITICAL? is true when the
    worker is readiness-critical. It calls REPORT-WORKER-EVENT! for this
    application and service, and returns no value.
  It returns the service value, on which the methods of the lifecycle
  protocol are defined, and has no side effect (ADR 0007, MAKE-SERVICE). It
  must accept other keyword arguments (&allow-other-keys): later work
  packages pass more.
- ROUTE-PROVIDER: a function of one argument or NIL. START-APPLICATION!
  calls it once, in startup step 6 after the initial readiness report, in
  construction order, with the value the service's constructor returned. It
  returns the service's routes, a list of (METHOD PATH HANDLER) with relative
  paths, for MAKE-ROUTE-TABLE; they are served under /api/<service name>. A
  provider that signals an ERROR, or whose routes MAKE-ROUTE-TABLE refuses,
  fails the start with \"routes_invalid\" against the service. A disabled
  service's provider is never called.
- DATABASE?: the service owns a database and so declares the database keys.
- MIGRATION-REGISTRY: a function of no arguments that returns the
  KONBINI.LIB.SQLITE registry of the service's database, or NIL. The
  operator commands (RUN-OPERATOR-COMMAND!) call it; `serve` does not: a
  service checks its own history in its preflight. A service with a database
  and no registry function has no operator command.
- DEPENDS-ON: the ids of the services that must be started before this one.
  An ordering edge only (ADR 0007, startup step 2).
- DECLARATIONS and RULES: the key declarations and cross-key rules the
  service owns besides the database keys, as lists; both are copied.
- STALL-THRESHOLDS-SECONDS: a list of positive integers, one for each worker
  the service declares: the number of seconds without a heartbeat after which
  that worker counts as stalled. The list is copied. The largest one over
  all the services of a profile is what the restart-window rule takes
  (ASSEMBLE-PROFILE-CONFIGURATION); the default is the empty list.

Anything of another type is a TYPE-ERROR, a DEPENDS-ON that is not a list of
keywords included. The booleans are taken as generalized booleans."
  (check-type id (satisfies %service-id?))
  (check-type constructor function)
  (check-type route-provider (or null function))
  (check-type migration-registry (or null function))
  (check-type depends-on (satisfies %keyword-list?))
  (check-type declarations list)
  (check-type rules list)
  (check-type stall-thresholds-seconds (satisfies %positive-integer-list?))
  (%make-service-spec :id id
                      :required? (and required? t)
                      :default-enabled? (and default-enabled? t)
                      :constructor constructor
                      :route-provider route-provider
                      :database? (and database? t)
                      :migration-registry migration-registry
                      :depends-on (copy-list depends-on)
                      :declarations (copy-list declarations)
                      :rules (copy-list rules)
                      :stall-thresholds-seconds (copy-list stall-thresholds-seconds)))

(defun service-spec-name (spec)
  "The name of SPEC's service: the name of its id, downcased."
  (check-type spec service-spec)
  (string-downcase (symbol-name (service-spec-id spec))))

(defstruct (profile (:constructor %make-profile) (:copier nil))
  "A build profile: its ID and its SERVICES, in profile order."
  (id nil :read-only t :type keyword)
  (services '() :read-only t :type list))

;;; Validation

(defun %service-spec-list? (object)
  "True when OBJECT is a proper list of SERVICE-SPECs."
  (and (listp object)
       (nlet scan ((rest object))
         (cond ((null rest) t)
               ((and (consp rest) (service-spec-p (car rest))) (scan (cdr rest)))
               (t nil)))))

(defun %duplicate-service (services)
  "The first of SERVICES whose id an earlier one has, or NIL."
  (let ((seen (make-hash-table :test 'eq)))
    (find-if (lambda (spec)
               (prog1 (gethash (service-spec-id spec) seen)
                 (setf (gethash (service-spec-id spec) seen) t)))
             services)))

(defun %on-cycle? (spec by-id)
  "True when SPEC can reach itself through the dependencies in BY-ID, a table
from id to spec of every service of the profile."
  (let ((visited (make-hash-table :test 'eq))
        (id (service-spec-id spec)))
    (nlet walk ((stack (service-spec-depends-on spec)))
      (cond ((endp stack) nil)
            ((eq (car stack) id) t)
            ((gethash (car stack) visited) (walk (cdr stack)))
            (t (setf (gethash (car stack) visited) t)
               (walk (append (service-spec-depends-on (gethash (car stack) by-id))
                             (cdr stack))))))))

(defun %profile-fault (services)
  "Two values, the reason and the id of the first service at fault, of the
first reason that holds over SERVICES, in the order MAKE-PROFILE documents;
NIL when the profile is valid."
  (let ((by-id (make-hash-table :test 'eq))
        (required (make-hash-table :test 'eq)))
    (flet ((fault (reason spec)
             (when spec
               (return-from %profile-fault (values reason (service-spec-id spec))))))
      (fault :duplicate-service (%duplicate-service services))
      (mapc (lambda (spec)
              (setf (gethash (service-spec-id spec) by-id) spec)
              (setf (gethash (service-spec-id spec) required) (service-spec-required? spec)))
            services)
      (fault :self-dependency
             (find-if (lambda (spec)
                        (member (service-spec-id spec) (service-spec-depends-on spec) :test #'eq))
                      services))
      (fault :unknown-dependency
             (find-if (lambda (spec)
                        (notevery (lambda (dependency) (gethash dependency by-id))
                                  (service-spec-depends-on spec)))
                      services))
      (fault :dependency-cycle
             (find-if (lambda (spec) (%on-cycle? spec by-id)) services))
      (fault :required-not-default-enabled
             (find-if (lambda (spec)
                        (and (service-spec-required? spec)
                             (not (service-spec-default-enabled? spec))))
                      services))
      (fault :required-depends-on-optional
             (find-if (lambda (spec)
                        (and (service-spec-required? spec)
                             (notevery (lambda (dependency) (gethash dependency required))
                                       (service-spec-depends-on spec))))
                      services))
      nil)))

(defun make-profile (&key id services)
  "The profile ID, a keyword, with SERVICES, a list of SERVICE-SPECs whose
order is the profile order; the list is copied. A TYPE-ERROR for another
type. PROFILE-INVALID, naming the first service in profile order at fault,
when:

- two services have one id (:DUPLICATE-SERVICE, at the second);
- a service depends on itself (:SELF-DEPENDENCY);
- a service depends on an id that is not in the profile
  (:UNKNOWN-DEPENDENCY);
- the dependencies form a cycle (:DEPENDENCY-CYCLE, at the first service in
  profile order that is on a cycle);
- a required service is not default-enabled
  (:REQUIRED-NOT-DEFAULT-ENABLED);
- a required service depends on a service that is not required
  (:REQUIRED-DEPENDS-ON-OPTIONAL): disabling the optional one would leave no
  valid activation.

The reasons are tested in that order, each over the whole profile before
the next. A profile with no service is valid."
  (check-type id keyword)
  (check-type services (satisfies %service-spec-list?))
  (multiple-value-bind (reason service) (%profile-fault services)
    (when reason
      (error 'profile-invalid :reason reason :service service)))
  (%make-profile :id id :services (copy-list services)))

(defun profile-service (profile id)
  "The SERVICE-SPEC with ID in PROFILE, or NIL."
  (check-type profile profile)
  (find id (profile-services profile) :key #'service-spec-id :test #'eq))

(defun profile-configured-services (profile)
  "The services of PROFILE as the CONFIGURED-SERVICEs that configuration
assembly takes, in profile order."
  (check-type profile profile)
  (mapcar (lambda (spec)
            (make-configured-service :name (service-spec-name spec)
                                     :required? (service-spec-required? spec)
                                     :default-enabled? (service-spec-default-enabled? spec)
                                     :database? (service-spec-database? spec)))
          (profile-services profile)))

(defun assemble-profile-configuration (profile &key reader resolver)
  "ASSEMBLE-APPLICATION-CONFIGURATION for PROFILE: its configured services,
with the DECLARATIONS and RULES of every service spec as the service
declarations and rules. The restart-window rule takes the largest of
the stall thresholds that the profile's services declare, 0 when there is
none. READER and RESOLVER are passed on. Signals what that function
signals."
  (check-type profile profile)
  (let ((services (profile-services profile)))
    (assemble-application-configuration
     (profile-configured-services profile)
     :reader reader
     :resolver resolver
     :service-declarations (mappend #'service-spec-declarations services)
     :service-rules (mappend #'service-spec-rules services)
     :stall-threshold-seconds (reduce #'max (mappend #'service-spec-stall-thresholds-seconds
                                                      services)
                                      :initial-value 0))))
