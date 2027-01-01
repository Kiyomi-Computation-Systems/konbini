(in-package #:konbini.app.tests)

;;; Helpers

(defun spec (id &rest arguments)
  "A service spec of ID, with ARGUMENTS and a constructor."
  (apply #'make-service-spec :id id :constructor (constantly nil) arguments))

(defun capability (id &optional (mount (format nil "/api/v1/~(~A~)" id)))
  "A capability spec of ID, with the default mount MOUNT and an empty manifest."
  (make-test-capability :id id :default-mount mount
                        :manifest (lambda () (list :operations '()))))

(defun assembly-problems (profile &rest arguments)
  "Each problem of the INVALID-CONFIGURATION that assembling PROFILE with
ARGUMENTS signals, as (CLASS . NAMES), or :ASSEMBLED."
  (handler-case (progn (apply #'st-assemble-profile-configuration profile arguments) :assembled)
    (invalid-configuration (condition)
      (mapcar (lambda (problem)
                (cons (config-problem-class problem) (config-problem-names problem)))
              (invalid-configuration-problems condition)))))

(defun fault-of (&rest specs)
  "(REASON SERVICE) of the PROFILE-INVALID that making a profile of SPECS
signals, or :VALID."
  (handler-case (progn (make-profile :id :test :services specs) :valid)
    (profile-invalid (condition)
      (list (profile-invalid-reason condition) (profile-invalid-service condition)))))

(defun ids-of (profile)
  "The ids of PROFILE's services, in order."
  (mapcar #'service-spec-id (profile-services profile)))

;;; The name grammar

(define-test service-ids-accept-the-grammar
  (is string= "spine-store" (service-spec-name (spec :spine-store)))
  (is string= "a" (service-spec-name (spec :a)))
  (is string= "a1-b2" (service-spec-name (spec :a1-b2)))
  ;; the rule is on the downcased name
  (is string= "spine" (service-spec-name (spec :|Spine|))))

(define-test service-ids-refuse-what-the-grammar-refuses
  (mapc (lambda (id) (fail (spec id) type-error))
        (list :a_b :1a :-a :a- :a--b :|| :|a b| :|a.b|)))

;;; Type errors

(define-test make-service-spec-checks-every-type
  (fail (make-service-spec :id "a" :constructor (constantly nil)) type-error)
  (fail (make-service-spec :id nil :constructor (constantly nil)) type-error)
  (fail (make-service-spec :id 'a :constructor (constantly nil)) type-error)
  (fail (make-service-spec :id :a) type-error)
  (fail (make-service-spec :id :a :constructor 'identity) type-error)
  (fail (make-service-spec :id :a :constructor (constantly nil) :capabilities 'identity)
        type-error)
  (fail (make-service-spec :id :a :constructor (constantly nil) :capabilities '(:b)) type-error)
  (fail (make-service-spec :id :a :constructor (constantly nil) :depends-on :b) type-error)
  (fail (make-service-spec :id :a :constructor (constantly nil) :depends-on '("b")) type-error)
  (fail (make-service-spec :id :a :constructor (constantly nil) :depends-on '(b)) type-error)
  (fail (make-service-spec :id :a :constructor (constantly nil) :depends-on '(:b . :c))
        type-error)
  (fail (make-service-spec :id :a :constructor (constantly nil) :declarations :x) type-error)
  (fail (make-service-spec :id :a :constructor (constantly nil) :rules 3) type-error)
  (fail (service-spec-name "a") type-error))

(define-test make-service-spec-refuses-an-authenticator-of-an-optional-service
  ;; ADR 0007: the service that authenticates is "a required lifecycle dependency of
  ;; the application request edge". An optional one could be disabled, and every
  ;; credential would then be denied by an application that says it is ready.
  (dolist (required '(nil t))
    (let ((made (handler-case (make-service-spec :id :a :required? required
                                                 :constructor (constantly nil)
                                                 :authenticator #'identity)
                  (service-spec-invalid (condition) condition))))
      (if required
          (is eq #'identity (service-spec-authenticator made))
          (progn
            (of-type service-spec-invalid made)
            (when (typep made 'service-spec-invalid)
              (is eq :optional-authenticator (service-spec-invalid-reason made))
              (is eq :a (service-spec-invalid-service made)))))))
  (is eq nil (service-spec-authenticator (spec :a))))

(define-test make-service-spec-takes-booleans-as-generalized-and-holds-the-fields
  (let* ((capability (capability :a))
         (made (make-service-spec :id :a :required? 1 :default-enabled? nil
                                  :constructor (constantly nil) :capabilities (list capability)
                                  :database? :yes :depends-on '(:b))))
    (is eq t (service-spec-required? made))
    (is eq nil (service-spec-default-enabled? made))
    (is eq t (service-spec-database? made))
    (is equal (list capability) (service-spec-capabilities made))
    (is equal '(:b) (service-spec-depends-on made))
    (is equal '() (service-spec-declarations made))
    (is equal '() (service-spec-rules made))
    (true (service-spec-default-enabled? (spec :c)))))

(define-test make-service-spec-copies-its-lists
  (let* ((depends (list :b))
         (declarations (list 1))
         (rules (list 2))
         (made (make-service-spec :id :a :constructor (constantly nil) :depends-on depends
                                  :declarations declarations :rules rules)))
    (setf (first depends) :z (first declarations) 9 (first rules) 9)
    (is equal '(:b) (service-spec-depends-on made))
    (is equal '(1) (service-spec-declarations made))
    (is equal '(2) (service-spec-rules made))))

(define-test make-profile-checks-its-types
  (fail (make-profile :id "x" :services '()) type-error)
  (fail (make-profile :services '()) type-error)
  (fail (make-profile :id :x :services :a) type-error)
  (fail (make-profile :id :x :services '(:a)) type-error)
  (fail (make-profile :id :x :services (cons (spec :a) :b)) type-error)
  (fail (profile-service nil :a) type-error)
  (fail (profile-configured-services nil) type-error)
  (fail (st-assemble-profile-configuration nil) type-error))

;;; The deletion keys (ADR 0002, "Deletion participants"; Phase 3 plan, WP33)

(defun participant-arguments (&rest without)
  "The arguments that make a service a deletion participant, without the keys WITHOUT."
  (apply
   #'alexandria:remove-from-plist
   (list :database? t :migration-registry (constantly nil)
         :deletion-participant "archives" :deletion-purge (constantly nil)
         :deletion-receipts (constantly nil) :deletion-subjects (constantly nil))
   without))

(defun participant-refusal (&rest without)
  "(REASON SERVICE) of the refusal when the profile of one participant without the
arguments WITHOUT is made, or :VALID."
  (handler-case
      (progn (make-profile :id :test
                           :services (list (apply #'spec :a
                                                  (apply #'participant-arguments without))))
             :valid)
    (service-spec-invalid (condition)
      (list (service-spec-invalid-reason condition) (service-spec-invalid-service condition)))))

(define-test a-participant-without-one-of-its-three-operations-is-refused-as-the-profile-is-built
  (is eq :valid (participant-refusal))
  (is equal '(:participant-without-purge :a) (participant-refusal :deletion-purge))
  (is equal '(:participant-without-receipts :a) (participant-refusal :deletion-receipts))
  (is equal '(:participant-without-subjects :a) (participant-refusal :deletion-subjects))
  (is equal '(:participant-without-database :a) (participant-refusal :database?))
  (is equal '(:participant-without-database :a) (participant-refusal :migration-registry))
  ;; a service that is none needs no operation
  (is eq :valid (participant-refusal :deletion-participant :deletion-purge :deletion-receipts
                                     :deletion-subjects)))

(define-test two-participants-of-one-identifier-are-refused-as-the-profile-is-built
  (flet ((participant (id identifier)
           (apply #'spec id :deletion-participant identifier
                  (participant-arguments :deletion-participant))))
    (is eq :valid (fault-of (participant :a "archives") (participant :b "reader")))
    (is equal '(:duplicate-participant :c)
        (fault-of (participant :a "archives") (spec :b) (participant :c "archives")))
    (handler-case (progn (make-profile :id :test
                                       :services (list (participant :a "archives")
                                                       (participant :b "archives")))
                         (true nil "made"))
      (profile-invalid (condition)
        (is equal "archives" (profile-invalid-participant condition))
        (true (search "archives" (princ-to-string condition)))))
    (handler-case (make-profile :id :test :services (list (spec :a) (spec :a)))
      (profile-invalid (condition)
        (false (profile-invalid-participant condition))))))

(define-test a-participant-is-read-from-its-specification
  (let* ((identifier (copy-seq "archives"))
         (purge (lambda ())) (receipts (lambda ())) (subjects (lambda ()))
         (made (spec :a :database? t :migration-registry (constantly nil)
                        :deletion-participant identifier :deletion-purge purge
                        :deletion-receipts receipts :deletion-subjects subjects)))
    (setf (char identifier 0) #\x)
    (is equal "archives" (service-spec-deletion-participant made))
    (is eq purge (service-spec-deletion-purge made))
    (is eq receipts (service-spec-deletion-receipts made))
    (is eq subjects (service-spec-deletion-subjects made)))
  (is eq nil (service-spec-deletion-participant (spec :a)))
  (dolist (arguments '((:deletion-participant :archives) (:deletion-participant "")
                       (:deletion-participant "Archives") (:deletion-participant "a b")
                       (:deletion-purge purge) (:deletion-receipts "f")
                       (:deletion-subjects 1)))
    (fail (apply #'spec :a arguments) type-error)))

;;; The reconciliation port (ADR 0002, "exactly the five operations"; WP38)

(defun reconciliation-port ()
  "A port whose operations answer nothing."
  (mappend (lambda (key) (list key (constantly nil))) +reconciliation-operations+))

(defun reconciler-arguments (&rest without)
  "The arguments that give a service the port, without the keys WITHOUT."
  (apply #'alexandria:remove-from-plist
         (list :required? t :database? t :migration-registry (constantly nil)
               :reconciliation (reconciliation-port) :after-reconciliation (constantly nil))
         without))

(define-test the-port-has-the-five-operations-of-the-record-and-no-other
  ;; WATCHED: a port of four, and one of six, taken
  (is equal '(:list-tombstones :list-pending-deletions :readmit-account-deletion :record-tombstone
              :unknown-subjects)
      +reconciliation-operations+)
  (let ((reconciler (profile-reconciler (konbini.app.full:make-full-profile))))
    (is eq :koseki (service-spec-id reconciler))
    (is equal +reconciliation-operations+
        (mapcar #'car (alexandria:plist-alist (service-spec-reconciliation reconciler))))
    (true (functionp (service-spec-after-reconciliation reconciler))))
  (is eq nil (profile-reconciler (make-profile :id :p :services (list (spec :a)))))
  (dolist (port (list (cddr (reconciliation-port)) :port '(:list-tombstones)
                      (list* :another (constantly nil) (reconciliation-port))
                      (list* :list-tombstones "f" (cddr (reconciliation-port)))))
    (fail (apply #'spec :a :reconciliation port (reconciler-arguments :reconciliation))
          type-error)))

(define-test a-port-goes-with-a-required-service-that-has-a-database
  (flet ((refusal (&rest without)
           (handler-case (progn (apply #'spec :a (apply #'reconciler-arguments without)) :valid)
             (service-spec-invalid (condition) (service-spec-invalid-reason condition)))))
    (is eq :valid (refusal))
    (is eq :valid (refusal :after-reconciliation))
    (is eq :optional-reconciliation (refusal :required?))
    (is eq :reconciliation-without-database (refusal :database?))
    (is eq :reconciliation-without-database (refusal :migration-registry))
    (is eq :after-reconciliation-without-port (refusal :reconciliation))))

(define-test one-service-has-the-port-and-every-other-starts-after-it
  ;; ADR 0007: "Koseki is always first in this order". WATCHED: only a direct dependency counted
  (flet ((reconciler (id) (apply #'spec id (reconciler-arguments))))
    (is equal '(:duplicate-reconciliation :c)
        (fault-of (reconciler :a) (spec :b :depends-on '(:a)) (reconciler :c)))
    (is equal '(:started-before-reconciliation :b)
        (fault-of (spec :c :depends-on '(:a)) (spec :b) (reconciler :a)))
    (is eq :valid (fault-of (spec :c :depends-on '(:b)) (spec :b :depends-on '(:a))
                            (reconciler :a)))
    (is eq :valid (fault-of (spec :c) (spec :b)))))

;;; The profile

(define-test an-empty-profile-is-valid
  (let ((profile (make-profile :id :empty :services '())))
    (is eq :empty (profile-id profile))
    (is equal '() (profile-services profile))
    (is equal '() (profile-configured-services profile))
    (is eq nil (profile-service profile :a))))

(define-test make-profile-lists-services-in-order-and-finds-them
  (let ((profile (make-profile :id :p :services (list (spec :b) (spec :a :depends-on '(:b))))))
    (is equal '(:b :a) (ids-of profile))
    (is eq :a (service-spec-id (profile-service profile :a)))
    (is eq nil (profile-service profile :nope))))

(define-test make-profile-copies-the-list
  (let* ((services (list (spec :a) (spec :b)))
         (profile (make-profile :id :p :services services)))
    (setf (first services) (spec :z))
    (is equal '(:a :b) (ids-of profile))))

(define-test profile-configured-services-follow-the-specs
  (let ((profile (make-profile
                  :id :p
                  :services (list (spec :spine-store :required? t :database? t)
                                  (spec :spine-echo :default-enabled? nil)))))
    (is equal '(("spine-store" t t t) ("spine-echo" nil nil nil))
        (mapcar (lambda (service)
                  (list (configured-service-name service)
                        (configured-service-required? service)
                        (configured-service-default-enabled? service)
                        (configured-service-database? service)))
                (profile-configured-services profile)))))

;;; Faults, one reason each

(define-test profile-fault-duplicate-service-is-at-the-second
  (is equal '(:duplicate-service :a) (fault-of (spec :a) (spec :b) (spec :a)))
  (is equal '(:duplicate-service :b) (fault-of (spec :a) (spec :b) (spec :b) (spec :a))))

(define-test profile-fault-self-dependency
  (is equal '(:self-dependency :b) (fault-of (spec :a) (spec :b :depends-on '(:a :b)))))

(define-test profile-fault-unknown-dependency
  (is equal '(:unknown-dependency :b) (fault-of (spec :a) (spec :b :depends-on '(:zzz)))))

(define-test profile-fault-cycles-of-two-and-three
  (is equal '(:dependency-cycle :a)
      (fault-of (spec :a :depends-on '(:b)) (spec :b :depends-on '(:a))))
  (is equal '(:dependency-cycle :a)
      (fault-of (spec :a :depends-on '(:b)) (spec :b :depends-on '(:c))
                (spec :c :depends-on '(:a))))
  ;; the first service in profile order that is on the cycle, whatever the edges' direction
  (is equal '(:dependency-cycle :a)
      (fault-of (spec :a :depends-on '(:c)) (spec :b :depends-on '(:a))
                (spec :c :depends-on '(:b)))))

(define-test profile-fault-cycle-need-not-include-the-first-service
  (is equal '(:dependency-cycle :c)
      (fault-of (spec :a) (spec :b :depends-on '(:a))
                (spec :c :depends-on '(:d)) (spec :d :depends-on '(:c)))))

(define-test profile-fault-a-service-that-only-depends-on-a-cycle-is-not-the-fault
  (is equal '(:dependency-cycle :b)
      (fault-of (spec :a :depends-on '(:b)) (spec :b :depends-on '(:c))
                (spec :c :depends-on '(:b)))))

(define-test profile-fault-diamonds-are-not-cycles
  (is eq :valid (fault-of (spec :a) (spec :b :depends-on '(:a)) (spec :c :depends-on '(:a))
                          (spec :d :depends-on '(:b :c)))))

(define-test profile-fault-required-not-default-enabled
  (is equal '(:required-not-default-enabled :b)
      (fault-of (spec :a) (spec :b :required? t :default-enabled? nil))))

(define-test profile-fault-required-depends-on-optional
  (is equal '(:required-depends-on-optional :b)
      (fault-of (spec :a) (spec :b :required? t :depends-on '(:a))))
  (is eq :valid (fault-of (spec :a :required? t) (spec :b :required? t :depends-on '(:a)))))

;;; Operator commands (ADR 0014, "First administrator"; MD-LIF-104)

(defun command (id &rest arguments)
  "An operator command of ID that does nothing."
  (apply #'make-operator-command :id id :description "nothing"
                                 :function (constantly :done) arguments))

(defun commanded (id &rest commands)
  "A service spec of ID with a database and COMMANDS."
  (spec id :database? t :migration-registry (constantly nil) :commands commands))

(define-test profile-fault-two-commands-of-one-name
  ;; a command line names no service, so one name is one command
  (is equal '(:duplicate-command :b)
      (fault-of (commanded :a (command :x) (command :y)) (commanded :b (command :y))))
  (is equal '(:duplicate-command :a) (fault-of (commanded :a (command :x) (command :x))))
  (is eq :valid (fault-of (commanded :a (command :x)) (commanded :b (command :y)))))

(define-test profile-fault-a-command-with-a-name-of-the-applications
  (dolist (id '(:serve :migrate :verify-db :backup :restore :effective-config :help :version))
    (is equal '(:reserved-command :b)
        (fault-of (commanded :a (command :x)) (commanded :b (command :y) (command id)))
        "~S" id)))

(define-test make-service-spec-refuses-commands-without-a-database
  (flet ((made (&rest arguments)
           (handler-case (progn (apply #'spec :a arguments) :made)
             (service-spec-invalid (condition)
               (list (service-spec-invalid-reason condition)
                     (service-spec-invalid-service condition))))))
    (let ((commands (list (command :x))))
      (is equal '(:commands-without-database :a) (made :commands commands))
      (is equal '(:commands-without-database :a) (made :commands commands :database? t))
      (is equal '(:commands-without-database :a)
          (made :commands commands :migration-registry (constantly nil)))
      (is eq :made (made :commands commands :database? t :migration-registry (constantly nil)))
      (is eq :made (made :commands '()))
      (fail (made :commands '(:x)) type-error))))

(define-test make-operator-command-checks-its-types-and-holds-its-fields
  (let* ((option (make-command-option :id :login-name :placeholder "NAME" :required? 1))
         (secret (make-command-option :id :password-ref :secret? 1))
         (made (command :create-admin :options (list option secret) :writes? 1)))
    (is equal "create-admin" (operator-command-name made))
    (is eq t (operator-command-writes? made))
    (is eq nil (operator-command-writes? (command :x)))
    (is equal (list option secret) (operator-command-options made))
    (is equal '("login-name" "NAME" t nil)
        (list (command-option-name option) (command-option-placeholder option)
              (command-option-required? option) (command-option-secret? option)))
    (is equal '("password-ref" "VALUE" nil t)
        (list (command-option-name secret) (command-option-placeholder secret)
              (command-option-required? secret) (command-option-secret? secret)))
    (fail (command :x :options (list option option)) type-error)
    (fail (command :x :options option) type-error))
  (dolist (id '("x" :a_b :a- :|Ab| nil))
    (fail (command id) type-error)
    (fail (make-command-option :id id) type-error))
  (fail (make-command-option :id :a :placeholder "") type-error)
  (fail (make-operator-command :id :a :description (format nil "a~%b") :function #'list)
      type-error)
  (fail (make-operator-command :id :a :description "a" :function 'list) type-error))

;;; Capabilities

(define-test profile-fault-duplicate-capability-is-at-the-service-of-the-second
  "ADR 0003, mount validation rule 9: a capability has one provider."
  (is equal '(:duplicate-capability :b)
      (fault-of (spec :a :capabilities (list (capability :x)))
                (spec :b :capabilities (list (capability :x)))))
  (is equal '(:duplicate-capability :a)
      (fault-of (spec :a :capabilities (list (capability :x) (capability :x)))))
  (is eq :valid (fault-of (spec :a :capabilities (list (capability :x)))
                          (spec :b :capabilities (list (capability :y))))))

(define-test profile-fault-the-administration-capability-is-no-services
  "ADR 0003, \"Administration namespace\": the application provides it."
  (is equal '(:reserved-capability :b)
      (fault-of (spec :a :capabilities (list (capability :x)))
                (spec :b :capabilities (list (capability :y) (capability :admin)))))
  ;; a capability twice comes first
  (is equal '(:duplicate-capability :b)
      (fault-of (spec :a :capabilities (list (capability :admin)))
                (spec :b :capabilities (list (capability :admin))))))

(define-test make-capability-spec-checks-its-types-and-holds-its-fields
  (let* ((manifest (lambda () (list :operations '())))
         (made (make-capability-spec :id :spine-echo :default-mount "/api/v1/e"
                                     :manifest manifest :fragment #'vector)))
    (is eq :spine-echo (capability-spec-id made))
    (is string= "spine-echo" (capability-spec-name made))
    (is string= "/api/v1/e" (capability-spec-default-mount made))
    (is eq manifest (capability-spec-manifest made))
    (is eq #'vector (capability-spec-fragment made))
    (is eq nil (capability-spec-administration made)))
  (let* ((group (make-administration-group :manifest #'list :fragment #'vector))
         (made (make-capability-spec :id :a :default-mount "/m" :manifest #'identity
                                     :fragment #'identity :administration group)))
    (is eq group (capability-spec-administration made))
    (is eq #'list (administration-group-manifest group))
    (is eq #'vector (administration-group-fragment group)))
  ;; both of a group's functions, or no group
  (fail (make-administration-group :manifest #'list) type-error)
  (fail (make-administration-group :fragment #'list) type-error)
  (fail (make-capability-spec :id :a :default-mount "/m" :manifest #'identity :fragment #'identity
                              :administration #'identity)
        type-error)
  (dolist (id (list "a" nil 'a :|a b| :a_b :|a| :-a :a-))
    (fail (make-capability-spec :id id :default-mount "/m" :manifest #'identity :fragment #'identity)
          type-error))
  (fail (make-capability-spec :id :a :default-mount :m :manifest #'identity :fragment #'identity)
        type-error)
  (fail (make-capability-spec :id :a :default-mount "/m" :manifest 'identity :fragment #'identity)
        type-error)
  (fail (make-capability-spec :id :a :default-mount "/m" :manifest #'identity :fragment 'identity)
        type-error)
  (fail (make-capability-spec :id :a :default-mount "/m" :manifest #'identity) type-error))

(define-test the-mount-key-of-a-capability-is-declared-and-defaults-to-its-mount
  "ADR 0009: the application declares application.capability.<name>.mount, a
string, for each capability of the profile."
  (let* ((profile (make-profile
                   :id :p
                   :services (list (spec :spine-echo
                                         :capabilities (list (capability :spine-echo
                                                                         "/api/v1/echo"))))))
         (config (st-assemble-profile-configuration profile :reader (lambda () (quote ()))))
         (key "application.capability.spine-echo.mount"))
    (is string= "application.capability.spine-echo.mount" (capability-mount-key "spine-echo"))
    (is string= "/api/v1/echo" (config-value config key))
    (let ((declaration (find key (capability-declarations (profile-service profile :spine-echo))
                             :key #'declaration-key :test #'string=)))
      (is string= "application" (declaration-owner declaration))
      (is string= "KONBINI_APPLICATION_CAPABILITY_SPINE_ECHO_MOUNT"
          (konbini.lib.config:declaration-environment-name declaration))
      (is equal :string (konbini.lib.config:declaration-type declaration)))
    (is string= "/api/v1/set"
        (config-value (st-assemble-profile-configuration
                       profile
                       :reader (lambda ()
                                 (list (cons "KONBINI_APPLICATION_CAPABILITY_SPINE_ECHO_MOUNT"
                                             "/api/v1/set"))))
                      key))))

(define-test the-mount-key-of-a-disabled-service-is-inapplicable
  (let ((profile (make-profile
                  :id :p
                  :services (list (spec :spine-echo
                                        :capabilities (list (capability :spine-echo)))))))
    (is equal :assembled
        (assembly-problems
         profile :reader (lambda () (list (cons "KONBINI_APPLICATION_CAPABILITY_SPINE_ECHO_MOUNT"
                                                "/api/v1/x")))))
    (true (consp (assembly-problems
                  profile :reader (lambda ()
                                    (list (cons "KONBINI_APPLICATION_SERVICE_SPINE_ECHO_ENABLED"
                                                "false")
                                          (cons "KONBINI_APPLICATION_CAPABILITY_SPINE_ECHO_MOUNT"
                                                "/api/v1/x"))))))))

;;; The order of the reasons

(define-test profile-reasons-are-tested-in-the-stated-order
  ;; duplicate before self-dependency (the self-dependent service is first)
  (is equal '(:duplicate-service :b)
      (fault-of (spec :a :depends-on '(:a)) (spec :b) (spec :b)))
  ;; self-dependency before unknown
  (is equal '(:self-dependency :b)
      (fault-of (spec :a :depends-on '(:zzz)) (spec :b :depends-on '(:b))))
  ;; unknown before cycle
  (is equal '(:unknown-dependency :c)
      (fault-of (spec :a :depends-on '(:b)) (spec :b :depends-on '(:a))
                (spec :c :depends-on '(:zzz))))
  ;; cycle before required-not-default-enabled
  (is equal '(:dependency-cycle :b)
      (fault-of (spec :a :required? t :default-enabled? nil)
                (spec :b :depends-on '(:c)) (spec :c :depends-on '(:b))))
  ;; required-not-default-enabled before required-depends-on-optional
  (is equal '(:required-not-default-enabled :b)
      (fault-of (spec :o) (spec :a :required? t :depends-on '(:o))
                (spec :b :required? t :default-enabled? nil))))

;;; Assembly

(define-test assemble-profile-configuration-uses-each-specs-declarations-and-rules
  (let* ((own (konbini.lib.config:make-declaration
               "spine-echo.volume" :owner "spine-echo" :type '(:integer 1 10) :default 3
               :applicable? (constantly t)))
         (profile (make-profile
                   :id :p
                   :services (list (spec :spine-store :required? t :database? t)
                                   (spec :spine-echo :declarations (list own)))))
         (config (st-assemble-profile-configuration
                  profile
                  :reader (reader-of +store-path+ '("KONBINI_SPINE_ECHO_VOLUME" . "7")))))
    (is = 7 (config-value config "spine-echo.volume"))
    (is string= "/data/store.db" (config-value config "spine-store.database.path"))
    (is eq :true (config-value config "application.service.spine-echo.enabled"))))

(define-test assemble-profile-configuration-applies-the-specs-rules
  (let* ((own (konbini.lib.config:make-declaration
               "spine-echo.volume" :owner "spine-echo" :type '(:integer 1 10) :default 3
               :applicable? (constantly t)))
         (rule (konbini.lib.config:make-rule '("spine-echo.volume") (lambda (v) (< v 5))))
         (profile (make-profile
                   :id :p :services (list (spec :spine-echo :declarations (list own)
                                                            :rules (list rule))))))
    (is equal '((:conflict "spine-echo.volume"))
        (assembly-problems profile :reader (reader-of '("KONBINI_SPINE_ECHO_VOLUME" . "7"))))
    (is eq :assembled
        (assembly-problems profile :reader (reader-of '("KONBINI_SPINE_ECHO_VOLUME" . "4"))))))

(define-test assemble-profile-configuration-signals-what-assembly-signals-for-unknown-keys
  (let ((profile (make-profile :id :p :services (list (spec :spine-echo)))))
    (is equal '((:unknown-variable "KONBINI_SPINE_ECHO_NOPE"))
        (assembly-problems profile :reader (reader-of '("KONBINI_SPINE_ECHO_NOPE" . "1"))))))

;;; The stall thresholds of the workers a service declares

(defun window-reader (window)
  "A reader that sets the restart window to WINDOW seconds."
  (reader-of (cons "KONBINI_APPLICATION_WORKER_RESTART_WINDOW_SECONDS"
                   (format nil "~D" window))))

(defparameter +window-conflict+
  '((:conflict "application.worker.restart-window-seconds"
     "application.worker.restart-max" "application.worker.cancel-wait-ms"))
  "The problem of a restart window that is too short.")

(defun window-conflict (name)
  "The restart-window failure that the threshold of the service NAME makes."
  (list (append (first +window-conflict+)
                (list (format nil "application.service.~A.enabled" name)))))

(define-test a-service-spec-declares-the-stall-thresholds-of-its-workers
  (is equal '() (service-spec-stall-thresholds-seconds (spec :a)))
  (let* ((thresholds (list 30 3000))
         (made (spec :a :stall-thresholds-seconds thresholds)))
    (is equal '(30 3000) (service-spec-stall-thresholds-seconds made))
    (setf (first thresholds) 1)
    (is equal '(30 3000) (service-spec-stall-thresholds-seconds made))))

(define-test a-service-spec-checks-its-stall-thresholds
  (mapc (lambda (thresholds)
          (fail (spec :a :stall-thresholds-seconds thresholds) type-error))
        (list 5 '(0) '(-1) '(1.5) '("30") '(30 :x) '(30 . 40) :none)))

(define-test the-largest-stall-threshold-of-the-profile-reaches-the-restart-window-rule
  ;; 5 restarts times (3000 + 10 + 60) is 15350: the window must exceed it
  (let ((profile (make-profile :id :p
                               :services (list (spec :a :stall-thresholds-seconds '(40 3000 20))
                                               (spec :b :stall-thresholds-seconds '(100))
                                               (spec :c)))))
    (is equal (window-conflict "a") (assembly-problems profile :reader (reader-of)))
    (is equal (window-conflict "a") (assembly-problems profile :reader (window-reader 15350)))
    (is eq :assembled (assembly-problems profile :reader (window-reader 15351)))))

(define-test the-largest-threshold-is-taken-over-every-service-not-summed-or-first
  (let ((profile (make-profile :id :p
                               :services (list (spec :a :stall-thresholds-seconds '(100))
                                               (spec :b :stall-thresholds-seconds '(3000))
                                               (spec :c :stall-thresholds-seconds '(200))))))
    (is equal (window-conflict "b") (assembly-problems profile :reader (reader-of)))
    (is eq :assembled (assembly-problems profile :reader (window-reader 15351)))
    ;; 5 * (100 + 10 + 60) = 850 would not conflict with the default window
    (let ((small (make-profile :id :p :services (list (spec :a :stall-thresholds-seconds '(100))))))
      (is eq :assembled (assembly-problems small :reader (reader-of)))
      (is equal (window-conflict "a") (assembly-problems small :reader (window-reader 850)))
      (is eq :assembled (assembly-problems small :reader (window-reader 851))))))

(define-test a-profile-without-workers-has-no-stall-threshold
  (let ((profile (make-profile :id :p :services (list (spec :a) (spec :b)))))
    ;; 5 * (0 + 10 + 60) = 350
    (is eq :assembled (assembly-problems profile :reader (window-reader 351)))
    (is equal +window-conflict+ (assembly-problems profile :reader (window-reader 350))))
  (is eq :assembled (assembly-problems (make-profile :id :p :services '())
                                       :reader (window-reader 351))))

;;; CD-09 (MD-LIF-52): ADR 0007's rule reads the enabled services

(define-test a-disabled-services-stall-threshold-is-not-in-the-restart-window-rule
  ;; 5 restarts times (100 + 10 + 60) is 850; with 3000 in place of 100 it is
  ;; 15350.  :a is enabled, :b has the largest threshold and is turned off or on.
  (flet ((problems (b-default window &optional b-setting)
           (assembly-problems
            (make-profile :id :p
                          :services (list (spec :a :stall-thresholds-seconds '(100))
                                          (spec :b :default-enabled? b-default
                                                   :stall-thresholds-seconds '(3000))))
            :reader (lambda ()
                      (append (list (cons "KONBINI_APPLICATION_WORKER_RESTART_WINDOW_SECONDS"
                                          (princ-to-string window)))
                              (when b-setting
                                (list (cons "KONBINI_APPLICATION_SERVICE_B_ENABLED"
                                            b-setting))))))))
    ;; disabled by a setting, and by default
    (is equal :assembled (problems t 851 "false"))
    (is equal :assembled (problems nil 851))
    (is equal (window-conflict "a") (problems t 850 "false"))
    ;; enabled by default, and by a setting
    (is equal (window-conflict "b") (problems t 15350))
    (is equal :assembled (problems t 15351))
    (is equal (window-conflict "b") (problems nil 15350 "true"))
    (is equal :assembled (problems nil 15351 "true"))))

(define-test a-restart-window-failure-names-the-enable-key-of-each-service-too-long-for-it
  ;; 850 is what :a needs, 15350 what :b needs; each enabled service whose
  ;; threshold the window cannot hold is named, and the others are not
  (let ((profile (make-profile :id :p
                               :services (list (spec :a :stall-thresholds-seconds '(100))
                                               (spec :b :stall-thresholds-seconds '(3000))))))
    (is equal (window-conflict "b") (assembly-problems profile :reader (window-reader 851)))
    (is equal (append (window-conflict "a") (window-conflict "b"))
        (assembly-problems profile :reader (window-reader 850)))))

(defun lease-profile (&rest thresholds)
  "A profile of the service a, whose key a.lease-seconds is one of its stall thresholds and
THRESHOLDS are the others."
  (make-profile
   :id :p
   :services (list (spec :a :declarations
                            (list (konbini.lib.config:make-declaration
                                   "a.lease-seconds" :owner "a" :type '(:integer 60 3600)
                                   :default 300
                                   :applicable? (lambda (activation)
                                                  (service-enabled? activation "a"))))
                            :stall-thresholds-seconds (append thresholds
                                                              '("a.lease-seconds"))))))

(define-test a-stall-threshold-that-is-a-key-is-held-to-the-window-and-is-named
  ;; ADR 0009 AC 8, ADR 0012 AC 31: 5 restarts times (3600 + 10 + 60) is 18350, and with
  ;; the default of 300 it is 1850
  (flet ((problems (window lease &rest pairs)
           (assembly-problems
            (lease-profile)
            :reader (lambda ()
                      (append (funcall (window-reader window))
                              (and lease (list (cons "KONBINI_A_LEASE_SECONDS" lease)))
                              pairs)))))
    (let ((conflict (list (append (first (window-conflict "a")) (list "a.lease-seconds")))))
      (is eq :assembled (problems 1851 nil))
      (is equal conflict (problems 1850 nil))
      (is equal conflict (problems 1851 "301"))
      (is eq :assembled (problems 18351 "3600"))
      (is equal conflict (problems 18350 "3600"))
      ;; the worker of a service that is off does not run
      (is eq :assembled (problems 351 nil '("KONBINI_APPLICATION_SERVICE_A_ENABLED" . "false")))
      ;; a number beside it is judged by itself
      (is equal (window-conflict "a")
          (assembly-problems (lease-profile 3000) :reader (window-reader 15350)))
      (is eq :assembled (assembly-problems (lease-profile 3000) :reader (window-reader 15351))))))

(define-test a-malformed-enable-key-does-not-hide-another-services-window-conflict
  (let* ((profile (make-profile :id :p
                                :services (list (spec :a :stall-thresholds-seconds '(100))
                                                (spec :b :stall-thresholds-seconds '(3000)))))
         (problems (assembly-problems
                    profile
                    :reader (reader-of '("KONBINI_APPLICATION_SERVICE_A_ENABLED" . "perhaps")))))
    (true (member (first (window-conflict "b")) problems :test #'equal))
    (true (find "application.service.a.enabled" (remove :conflict problems :key #'first)
                :key #'second :test #'equal))))
