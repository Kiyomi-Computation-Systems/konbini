(in-package #:konbini.app.tests)

(defun plan-test-profile ()
  "A profile with a required store and an optional echo."
  (make-profile
   :id :plan-test
   :services (list (make-service-spec :id :spine-store :required? t :default-enabled? t
                                      :constructor (constantly nil) :database? t)
                   (make-service-spec :id :spine-echo :required? nil :default-enabled? t
                                      :constructor (constantly nil)))))

;; The package's first test (Phase 1 plan, WP7, "Starts with"): settings that
;; disable the required store fixture must not yield an activation plan
;; (ADR 0002, activation rule 4).
(define-test disabling-a-required-service-yields-no-plan
  (let ((outcome (handler-case
                     (progn (make-activation-plan (plan-test-profile)
                                                  '(("spine-store" . nil)))
                            :a-plan)
                   (activation-invalid (condition)
                     (list (activation-invalid-reason condition)
                           (activation-invalid-name condition))))))
    (is equal '(:required-disabled "spine-store") outcome)))

;;; Helpers

(defun profile-of (&rest specs)
  "A profile of SPECS."
  (make-profile :id :test :services specs))

(defun plan-fault (profile settings)
  "(REASON NAME) of the ACTIVATION-INVALID that planning PROFILE under SETTINGS
signals, or :A-PLAN."
  (handler-case (progn (make-activation-plan profile settings) :a-plan)
    (activation-invalid (condition)
      (list (activation-invalid-reason condition) (activation-invalid-name condition)))))

(defun enabled-ids (profile settings)
  "The ids of the enabled services of the plan of PROFILE under SETTINGS, in start order."
  (mapcar #'service-spec-id (activation-plan-enabled (make-activation-plan profile settings))))

(defun disabled-ids (profile settings)
  "The ids of the disabled services of the plan of PROFILE under SETTINGS."
  (mapcar #'service-spec-id (activation-plan-disabled (make-activation-plan profile settings))))

;;; Types

(define-test make-activation-plan-checks-its-types
  (fail (make-activation-plan nil '()) type-error)
  (fail (make-activation-plan (plan-test-profile) :nope) type-error)
  (fail (make-activation-plan (plan-test-profile) '(:spine-echo)) type-error)
  (fail (make-activation-plan (plan-test-profile) '((:spine-echo . nil))) type-error)
  (fail (make-activation-plan (plan-test-profile) '(("spine-echo" . nil) "x")) type-error)
  (fail (make-activation-plan (plan-test-profile) '(("a" . nil) . :tail)) type-error)
  (fail (plan-enabled? nil :a) type-error)
  (fail (plan-lock-names nil) type-error)
  (fail (configuration-settings nil nil) type-error))

;;; The rules

(define-test rule-1-and-2-defaults-and-settings
  (let ((profile (profile-of (spec :a) (spec :b :default-enabled? nil) (spec :c))))
    (is equal '(:a :c) (enabled-ids profile '()))
    (is equal '(:b) (disabled-ids profile '()))
    ;; a setting enables an optional service that is not default-enabled
    (is equal '(:a :b :c) (enabled-ids profile '(("b" . t))))
    (is equal '() (disabled-ids profile '(("b" . t))))
    ;; a setting disables an optional default-enabled service
    (is equal '(:a) (enabled-ids profile '(("c" . nil))))
    (is equal '(:b :c) (disabled-ids profile '(("c" . nil))))
    ;; generalized booleans
    (is equal '(:a :b :c) (enabled-ids profile '(("b" . 1))))))

(define-test last-setting-wins
  (let ((profile (profile-of (spec :a) (spec :b))))
    (is equal '(:a) (enabled-ids profile '(("b" . nil) ("b" . t) ("b" . nil))))
    (is equal '(:a :b) (enabled-ids profile '(("b" . nil) ("b" . t))))))

(define-test the-plan-keeps-its-profile
  (let ((profile (plan-test-profile)))
    (is eq profile (activation-plan-profile (make-activation-plan profile '())))))

(define-test rule-3-unknown-service
  (let ((profile (profile-of (spec :a) (spec :b))))
    (is equal '(:unknown-service "zzz") (plan-fault profile '(("zzz" . t))))
    (is equal '(:unknown-service "first") (plan-fault profile '(("a" . t) ("first" . nil)
                                                                ("second" . nil))))
    ;; the name is the downcased one, spelled exactly
    (is equal '(:unknown-service "A") (plan-fault profile '(("A" . t))))))

(define-test rule-4-required-disabled
  (let ((profile (profile-of (spec :a :required? t) (spec :b :required? t) (spec :c))))
    (is equal '(:required-disabled "a") (plan-fault profile '(("a" . nil))))
    ;; the first in profile order, not in settings order
    (is equal '(:required-disabled "a") (plan-fault profile '(("b" . nil) ("a" . nil))))
    ;; enabling a required service is not a fault
    (is eq :a-plan (plan-fault profile '(("a" . t) ("c" . nil))))))

(define-test rule-3-is-tested-before-rule-4
  (let ((profile (profile-of (spec :a :required? t))))
    (is equal '(:unknown-service "zzz") (plan-fault profile '(("a" . nil) ("zzz" . nil))))
    (is equal '(:unknown-service "zzz") (plan-fault profile '(("zzz" . nil) ("a" . nil))))))

(define-test rule-4-is-tested-before-dependency-disabled
  (let ((profile (profile-of (spec :a) (spec :b :required? t))))
    (is equal '(:required-disabled "b") (plan-fault profile '(("b" . nil))))))

(define-test dependency-disabled-names-the-enabled-service
  (let ((profile (profile-of (spec :a) (spec :b :depends-on '(:a)) (spec :c :depends-on '(:b)))))
    (is equal '(:dependency-disabled "b") (plan-fault profile '(("a" . nil))))
    ;; disabling both leaves c enabled, depending on disabled b
    (is equal '(:dependency-disabled "c") (plan-fault profile '(("a" . nil) ("b" . nil))))
    (is eq :a-plan (plan-fault profile '(("a" . nil) ("b" . nil) ("c" . nil))))
    ;; a default-disabled dependency
    (is equal '(:dependency-disabled "x")
        (plan-fault (profile-of (spec :y :default-enabled? nil) (spec :x :depends-on '(:y))) '()))))

;;; The start order

(define-test start-order-diamond
  (let ((profile (profile-of (spec :d :depends-on '(:b :c)) (spec :b :depends-on '(:a))
                             (spec :c :depends-on '(:a)) (spec :a))))
    (is equal '(:a :b :c :d) (enabled-ids profile '()))))

(define-test start-order-chain-in-reverse-profile-order
  (let ((profile (profile-of (spec :c :depends-on '(:b)) (spec :b :depends-on '(:a)) (spec :a))))
    (is equal '(:a :b :c) (enabled-ids profile '()))))

(define-test start-order-independent-services-keep-profile-order
  (let ((profile (profile-of (spec :z) (spec :m) (spec :a))))
    (is equal '(:z :m :a) (enabled-ids profile '()))
    (is equal '(:z :a) (enabled-ids profile '(("m" . nil))))))

(define-test start-order-ties-break-by-profile-order-not-by-name
  ;; after :a, both :z (profile 1) and :b (profile 2) are ready: :z first
  (let ((profile (profile-of (spec :z :depends-on '(:a)) (spec :b :depends-on '(:a)) (spec :a))))
    (is equal '(:a :z :b) (enabled-ids profile '()))))

(define-test start-order-takes-the-earliest-ready-service-again-after-each-step
  ;; :c is ready only after :a; :b depends on :c; :d is independent but later
  (let ((profile (profile-of (spec :b :depends-on '(:c)) (spec :c :depends-on '(:a))
                             (spec :d) (spec :a))))
    (is equal '(:d :a :c :b) (enabled-ids profile '()))))

(define-test an-empty-profile-has-an-empty-plan
  (let ((plan (make-activation-plan (make-profile :id :e :services '()) '())))
    (is equal '() (activation-plan-enabled plan))
    (is equal '() (activation-plan-disabled plan))
    (is equal '() (plan-lock-names plan))))

(define-test an-impossible-order-is-a-profile-invalid-never-a-silent-plan
  ;; MAKE-PROFILE refuses a cycle; a profile built around it is still refused.
  (let ((profile (konbini.app::%make-profile
                  :id :bad :services (list (spec :a :depends-on '(:b))
                                           (spec :b :depends-on '(:a))))))
    (fail (make-activation-plan profile '()) profile-invalid)))

;;; The order as a property

;; A case is a list of 21 draws: the service count N (0 to 8); a priority
;; (0 to 9) for each of 8 slots; a row of 8 edge bits for each of 8 slots; and
;; four masks of 8 bits: the states the case wants, the default states, the
;; settings to omit when the wanted state is the default, and the settings
;; that get a contradicting setting before them. An edge from i to j is
;; allowed only when j's priority is below i's, so no profile has a cycle,
;; while the profile order is unrelated to the dependency order.

(defun gen-activation-case ()
  "The generator of the cases described above."
  (apply #'gen-tuple
         (gen-integer 0 8)
         (append (make-list 8 :initial-element (gen-integer 0 9))
                 (make-list 8 :initial-element (gen-integer 0 255))
                 (make-list 4 :initial-element (gen-integer 0 255)))))

(defun service-id-of (index)
  "The id of the INDEXth generated service."
  (intern (format nil "S~D" index) :keyword))

(defun bit-set? (mask index)
  "True when bit INDEX of MASK is set."
  (logbitp index mask))

(defun case-dependencies (count priorities rows)
  "A list, one entry per service, of the indices that service depends on."
  (mapcar (lambda (index)
            (remove-if-not (lambda (other)
                             (and (< other count)
                                  (/= other index)
                                  (bit-set? (nth index rows) other)
                                  (< (nth other priorities) (nth index priorities))))
                           (alexandria:iota count)))
          (alexandria:iota count)))

(defun case-wanted-states (count dependencies wanted)
  "The state of each service: wanted, and every dependency in that state."
  (let ((memo (make-hash-table)))
    (labels ((state (index)
               (multiple-value-bind (known found?) (gethash index memo)
                 (if found?
                     known
                     (setf (gethash index memo)
                           (and (bit-set? wanted index)
                                (every #'state (nth index dependencies))))))))
      (mapcar #'state (alexandria:iota count)))))

(defun case-settings (count states defaults omit prelude)
  "Valid settings that give STATES from DEFAULTS: one setting for each service
unless it is omitted and already as wanted; some preceded by an opposite one."
  (mappend (lambda (index state)
             (let ((name (string-downcase (symbol-name (service-id-of index)))))
               (cond ((and (bit-set? omit index) (eq state (bit-set? defaults index))) '())
                     ((bit-set? prelude index) (list (cons name (not state)) (cons name state)))
                     (t (list (cons name state))))))
           (alexandria:iota count) states))

(defun reference-order (specs)
  "SPECS, enabled ones in profile order, in the order of the naive rule: keep
taking the first one whose dependencies are all taken."
  (let ((taken '()))
    (serapeum:nlet next ((remaining specs))
      (if (endp remaining)
          (reverse taken)
          (let ((ready (find-if (lambda (spec)
                                  (subsetp (service-spec-depends-on spec) taken))
                                remaining)))
            (push (service-spec-id ready) taken)
            (next (remove ready remaining)))))))

(define-test start-order-property
  (let ((with-edges 0) (with-disabled 0) (cases 0))
    (true (check-property
           "the start order is the stable topological order of the enabled services"
           (gen-activation-case)
           (lambda (case)
             (destructuring-bind (count &rest draws) case
               (let* ((priorities (subseq draws 0 8))
                      (rows (subseq draws 8 16))
                      (masks (subseq draws 16))
                      (dependencies (case-dependencies count priorities rows))
                      (states (case-wanted-states count dependencies (first masks)))
                      (settings (case-settings count states (second masks) (third masks)
                                               (fourth masks)))
                      (specs (mapcar (lambda (index deps)
                                       (spec (service-id-of index)
                                             :default-enabled? (bit-set? (second masks) index)
                                             :depends-on (mapcar #'service-id-of deps)))
                                     (alexandria:iota count) dependencies))
                      (profile (make-profile :id :random :services specs))
                      (order (enabled-ids profile settings))
                      (position-of (lambda (id) (position id order))))
                 (incf cases)
                 (when (some #'identity dependencies) (incf with-edges))
                 (when (notevery #'identity states) (incf with-disabled))
                 (and
                  ;; (a) exactly the enabled services, none twice
                  (equal (sort (copy-list order) #'string<)
                         (sort (mapcar #'service-id-of
                                       (remove-if-not (lambda (index) (nth index states))
                                                      (alexandria:iota count)))
                               #'string<))
                  ;; (b) after every dependency
                  (every (lambda (spec)
                           (or (not (member (service-spec-id spec) order))
                               (every (lambda (dependency)
                                        (< (funcall position-of dependency)
                                           (funcall position-of (service-spec-id spec))))
                                      (service-spec-depends-on spec))))
                         specs)
                  ;; (c) the naive reference
                  (equal order
                         (reference-order (remove-if-not
                                           (lambda (spec) (member (service-spec-id spec) order))
                                           specs)))
                  ;; (d) deterministic
                  (equal order (enabled-ids profile settings)))))))
          "the property failed")
    (true (>= with-edges 20) "only ~D of ~D cases had a dependency edge" with-edges cases)
    (true (>= with-disabled 20) "only ~D of ~D cases had a disabled service"
          with-disabled cases)))

;;; Through a real configuration

(defun lock-profile ()
  "A required store with a database, an optional cache with one that is off by
default, and an optional echo without one."
  (profile-of (spec :spine-store :required? t :database? t)
              (spec :spine-cache :default-enabled? nil :database? t)
              (spec :spine-echo)))

(defparameter +lock-variables+
  '(("KONBINI_SPINE_STORE_DATABASE_PATH" . "/data/store.db")
    ("KONBINI_SPINE_CACHE_DATABASE_PATH" . "/data/cache.db"))
  "The required variables of (LOCK-PROFILE).")

(defun lock-configuration (&rest pairs)
  "The configuration of (LOCK-PROFILE) with the variables PAIRS set."
  (st-assemble-profile-configuration
   (lock-profile) :reader (lambda () (append +lock-variables+ pairs))))

(defun lock-plan (&rest pairs)
  "The plan of (LOCK-PROFILE) under the configuration with PAIRS set."
  (let ((configuration (apply #'lock-configuration pairs)))
    (make-activation-plan (lock-profile) (configuration-settings (lock-profile) configuration))))

(define-test configuration-settings-has-one-pair-per-service-in-profile-order
  (is equal '(("spine-store" . t) ("spine-cache" . nil) ("spine-echo" . t))
      (configuration-settings (lock-profile) (lock-configuration)))
  (is equal '(("spine-store" . t) ("spine-cache" . t) ("spine-echo" . nil))
      (configuration-settings
       (lock-profile)
       (lock-configuration '("KONBINI_APPLICATION_SERVICE_SPINE_CACHE_ENABLED" . "true")
                           '("KONBINI_APPLICATION_SERVICE_SPINE_ECHO_ENABLED" . "false")))))

(define-test plan-lock-names-lists-enabled-services-with-a-database
  ;; the cache is off: it has a database but is not locked; the echo has none
  (is equal '("spine-store") (plan-lock-names (lock-plan)))
  (is equal '("spine-store" "spine-cache")
      (plan-lock-names
       (lock-plan '("KONBINI_APPLICATION_SERVICE_SPINE_CACHE_ENABLED" . "true"))))
  (is equal '("spine-store")
      (plan-lock-names
       (lock-plan '("KONBINI_APPLICATION_SERVICE_SPINE_ECHO_ENABLED" . "false")))))

(define-test plan-lock-names-are-in-profile-order-not-start-order
  (let ((plan (make-activation-plan
               (profile-of (spec :late :database? t :depends-on '(:early))
                           (spec :early :database? t))
               '())))
    (is equal '(:early :late) (mapcar #'service-spec-id (activation-plan-enabled plan)))
    (is equal '("late" "early") (plan-lock-names plan))))

(define-test plan-lock-names-has-every-deletion-participant-enabled-or-not
  (let ((profile (profile-of (spec :a :database? t)
                             (apply #'spec :b (participant-arguments))
                             (spec :c :database? t))))
    (is equal '("a" "b" "c") (plan-lock-names (make-activation-plan profile '())))
    ;; both are off, and c is no participant
    (is equal '("a" "b")
        (plan-lock-names (make-activation-plan profile '(("b" . nil) ("c" . nil)))))
    (is equal '(:b) (mapcar #'service-spec-id (profile-participants profile)))))

(define-test plan-enabled?-follows-the-plan
  (let ((plan (lock-plan)))
    (true (plan-enabled? plan :spine-store))
    (false (plan-enabled? plan :spine-cache))
    (true (plan-enabled? plan :spine-echo))
    (false (plan-enabled? plan :unknown))
    (fail (plan-enabled? plan "spine-store") type-error)))

(define-test a-required-service-disabled-in-configuration-is-refused-by-the-assembly
  (is equal '((:conflict "application.service.spine-store.enabled"))
      (assembly-problems (lock-profile)
                         :reader (lambda ()
                                   (append +lock-variables+
                                           '(("KONBINI_APPLICATION_SERVICE_SPINE_STORE_ENABLED"
                                              . "false")))))))

(define-test a-required-service-disabled-in-settings-is-refused-by-the-plan-alone
  (is equal '(:required-disabled "spine-store")
      (plan-fault (lock-profile) '(("spine-store" . nil) ("spine-cache" . nil)))))
