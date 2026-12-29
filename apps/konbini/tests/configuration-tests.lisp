(in-package #:konbini.app.tests)

;;; Helpers

(defun echo ()
  "An optional service without a database, enabled by default."
  (make-configured-service :name "spine-echo"))

(defun store ()
  "A required service with a database."
  (make-configured-service :name "spine-store" :required? t :database? t))

(defun reader-of (&rest pairs)
  "A reader that returns PAIRS, (NAME . VALUE), and an unrelated variable."
  (lambda () (append (st-with-origin pairs) '(("PATH" . "/bin")))))

(defparameter +store-path+ '("KONBINI_SPINE_STORE_DATABASE_PATH" . "/data/store.db")
  "The one required variable of the services (STORE) and (ECHO).")

(defparameter +origin+ '("KONBINI_APPLICATION_PUBLIC_ORIGIN" . "https://konbini.example")
  "The one required variable of the application.")

(defun problems-of (services &rest arguments)
  "The problems of the INVALID-CONFIGURATION that assembling SERVICES
signals, each as (CLASS . NAMES), or :ASSEMBLED when it returns."
  (handler-case (progn (apply #'assemble-application-configuration services arguments)
                       :assembled)
    (invalid-configuration (condition)
      (mapcar (lambda (problem)
                (cons (config-problem-class problem) (config-problem-names problem)))
              (invalid-configuration-problems condition)))))

;;; The first test: the drain rule names both keys

(define-test drain-too-close-to-grace-is-a-conflict-naming-both-keys
  (is equal '((:conflict "application.shutdown.request-drain-ms"
               "application.shutdown.grace-ms"))
      (problems-of (list (echo) (store))
                   :reader (reader-of '("KONBINI_APPLICATION_SHUTDOWN_GRACE_MS" . "5000")
                                      '("KONBINI_APPLICATION_SHUTDOWN_REQUEST_DRAIN_MS" . "4500")
                                      +store-path+))))

;;; More helpers

(defun db-service (name &key (default-enabled? nil) required?)
  "A service called NAME with a database."
  (make-configured-service :name name :database? t :required? required?
                           :default-enabled? default-enabled?))

(defun config-of (services &rest arguments)
  "The effective configuration of SERVICES, assembled with ARGUMENTS."
  (apply #'assemble-application-configuration services arguments))

(defun with-store (&rest pairs)
  "A reader of PAIRS and the path of (STORE)."
  (apply #'reader-of +store-path+ pairs))

(defun problems-with (&rest pairs)
  "The problems of (ECHO) and (STORE) with the variables PAIRS set."
  (problems-of (list (echo) (store)) :reader (apply #'with-store pairs)))

(defun value-with (key &rest pairs)
  "The value of KEY for (ECHO) and (STORE) with the variables PAIRS set."
  (config-value (config-of (list (echo) (store)) :reader (apply #'with-store pairs)) key))

(defun environment-variable-of (key)
  "The environment variable of KEY."
  (konbini.lib.config:environment-name key))

(defun text (number)
  "NUMBER as decimal text."
  (format nil "~D" number))

;;; The declared keys

(defparameter +application-keys+
  '("application.cursor-key-ref"
    "application.health.readiness-budget-ms"
    "application.listener.address"
    "application.listener.io-timeout-seconds"
    "application.listener.max-threads"
    "application.listener.port"
    "application.log.level"
    "application.proxy.trusted-addresses"
    "application.public-origin"
    "application.rate-limit.requests-per-minute"
    "application.request.max-body-bytes"
    "application.request.max-in-flight"
    "application.runtime.heap-mb"
    "application.shutdown.grace-ms"
    "application.shutdown.request-drain-ms"
    "application.startup.deadline-ms"
    "application.transport.allow-insecure"
    "application.worker.cancel-wait-ms"
    "application.worker.max-free-recoveries"
    "application.worker.restart-max"
    "application.worker.restart-window-seconds")
  "The keys of the table in the docstring of APPLICATION-DECLARATIONS.")

(define-test application-declares-exactly-its-table-and-one-enable-key-per-service
  (is equal (sort (append (copy-list +application-keys+)
                          (list "application.service.spine-echo.enabled"
                                "application.service.spine-store.enabled"))
                  #'string<)
      (sort (mapcar #'declaration-key (application-declarations (list (echo) (store))))
            #'string<))
  (is equal +application-keys+
      (sort (mapcar #'declaration-key (application-declarations '())) #'string<))
  (true (every (lambda (declaration) (string= "application" (declaration-owner declaration)))
               (application-declarations (list (echo) (store))))))

(define-test service-enabled-key-is-under-application-service
  (is string= "application.service.spine-echo.enabled" (service-enabled-key "spine-echo"))
  (fail (service-enabled-key 'spine-echo) type-error))

(define-test database-declares-four-keys-owned-by-the-service
  (is equal '("spine-store.database.checkout-timeout-ms" "spine-store.database.path"
              "spine-store.database.pool-size" "spine-store.database.readiness-timeout-ms")
      (sort (mapcar #'declaration-key (database-declarations (store))) #'string<))
  (true (every (lambda (declaration) (string= "spine-store" (declaration-owner declaration)))
               (database-declarations (store))))
  (is equal '() (database-declarations (echo)))
  (is equal '() (database-rules (echo)))
  (is = 1 (length (database-rules (store)))))

;;; Defaults

(define-test every-default-is-the-recorded-one
  (let ((config (config-of (list (echo) (store)) :reader (with-store))))
    (is equal '(("application.health.readiness-budget-ms" . 2000)
                ("application.listener.address" . "0.0.0.0")
                ("application.listener.io-timeout-seconds" . 20)
                ("application.listener.max-threads" . 64)
                ("application.listener.port" . 5000)
                ("application.log.level" . "info")
                ("application.proxy.trusted-addresses" . "none")
                ("application.public-origin" . "https://konbini.example")
                ("application.rate-limit.requests-per-minute" . 600)
                ("application.request.max-body-bytes" . 1048576)
                ("application.request.max-in-flight" . 56)
                ("application.runtime.heap-mb" . 1024)
                ("application.service.spine-echo.enabled" . :true)
                ("application.service.spine-store.enabled" . :true)
                ("application.shutdown.grace-ms" . 30000)
                ("application.shutdown.request-drain-ms" . 20000)
                ("application.startup.deadline-ms" . 60000)
                ("application.transport.allow-insecure" . :false)
                ("application.worker.cancel-wait-ms" . 10000)
                ("application.worker.max-free-recoveries" . 2)
                ("application.worker.restart-max" . 5)
                ("application.worker.restart-window-seconds" . 3600))
        (config-slice config "application"))
    (is equal '(("spine-store.database.checkout-timeout-ms" . 10000)
                ("spine-store.database.path" . "/data/store.db")
                ("spine-store.database.pool-size" . 6)
                ("spine-store.database.readiness-timeout-ms" . 2000))
        (config-slice config "spine-store"))
    (is equal '() (config-slice config "spine-echo"))))

;;; The integer keys, through their environment variables

(defparameter +integer-keys+
  '(("KONBINI_APPLICATION_LISTENER_PORT" "application.listener.port" 1 65535)
    ("KONBINI_APPLICATION_LISTENER_MAX_THREADS" "application.listener.max-threads" 4 512)
    ("KONBINI_APPLICATION_LISTENER_IO_TIMEOUT_SECONDS"
     "application.listener.io-timeout-seconds" 1 300)
    ("KONBINI_APPLICATION_RUNTIME_HEAP_MB" "application.runtime.heap-mb" 256 16384)
    ("KONBINI_APPLICATION_STARTUP_DEADLINE_MS" "application.startup.deadline-ms" 1000 600000)
    ("KONBINI_APPLICATION_SHUTDOWN_GRACE_MS" "application.shutdown.grace-ms" 1000 120000)
    ("KONBINI_APPLICATION_SHUTDOWN_REQUEST_DRAIN_MS"
     "application.shutdown.request-drain-ms" 0 119000)
    ("KONBINI_APPLICATION_REQUEST_MAX_IN_FLIGHT" "application.request.max-in-flight" 1 511)
    ("KONBINI_APPLICATION_REQUEST_MAX_BODY_BYTES" "application.request.max-body-bytes"
     1024 16777216)
    ("KONBINI_APPLICATION_RATE_LIMIT_REQUESTS_PER_MINUTE"
     "application.rate-limit.requests-per-minute" 60 60000)
    ("KONBINI_APPLICATION_HEALTH_READINESS_BUDGET_MS"
     "application.health.readiness-budget-ms" 100 5000)
    ("KONBINI_APPLICATION_WORKER_CANCEL_WAIT_MS" "application.worker.cancel-wait-ms" 1000 60000)
    ("KONBINI_APPLICATION_WORKER_MAX_FREE_RECOVERIES"
     "application.worker.max-free-recoveries" 1 10)
    ("KONBINI_APPLICATION_WORKER_RESTART_MAX" "application.worker.restart-max" 1 100)
    ("KONBINI_APPLICATION_WORKER_RESTART_WINDOW_SECONDS"
     "application.worker.restart-window-seconds" 60 86400)
    ("KONBINI_SPINE_STORE_DATABASE_POOL_SIZE" "spine-store.database.pool-size" 1 64)
    ("KONBINI_SPINE_STORE_DATABASE_CHECKOUT_TIMEOUT_MS"
     "spine-store.database.checkout-timeout-ms" 1 30000)
    ("KONBINI_SPINE_STORE_DATABASE_READINESS_TIMEOUT_MS"
     "spine-store.database.readiness-timeout-ms" 1 5000))
  "Each integer key as (VARIABLE KEY MINIMUM MAXIMUM).")

(defun integer-outcome (variable key value)
  "What setting VARIABLE to VALUE does to KEY: :ACCEPTED when the value is
read, :CONFLICT when only a cross-key rule refuses it, the problems when it
is malformed or anything else."
  (let ((problems (problems-with (cons variable (text value)))))
    (cond ((eq problems :assembled)
           (if (eql value (value-with key (cons variable (text value))))
               :accepted
               :wrong-value))
          ((every (lambda (problem) (eq :conflict (first problem))) problems) :conflict)
          (t problems))))

(define-test every-integer-key-is-bound-and-ranged-at-its-edges
  (dolist (row +integer-keys+)
    (destructuring-bind (variable key minimum maximum) row
      (let ((malformed (list (list :malformed key))))
        (is equal malformed (problems-with (cons variable (text (1- minimum)))))
        (is equal malformed (problems-with (cons variable (text (1+ maximum)))))
        (true (member (integer-outcome variable key minimum) '(:accepted :conflict)))
        (true (member (integer-outcome variable key maximum) '(:accepted :conflict)))))))

(define-test integer-keys-that-no-rule-touches-read-their-edges
  (dolist (row +integer-keys+)
    (destructuring-bind (variable key minimum maximum) row
      (unless (member key '("application.shutdown.grace-ms"
                            "application.shutdown.request-drain-ms"
                            "application.request.max-in-flight"
                            "application.worker.restart-max"
                            "application.worker.restart-window-seconds"
                            "spine-store.database.checkout-timeout-ms")
                      :test #'string=)
        (is eq :accepted (integer-outcome variable key minimum))
        (is eq :accepted (integer-outcome variable key maximum))))))

(define-test the-readiness-budget-reads-both-edges-and-refuses-the-next-integers
  ;; Phase 1 plan, work package 10: integer 100 to 5000, default 2000.
  (let ((variable "KONBINI_APPLICATION_HEALTH_READINESS_BUDGET_MS")
        (key "application.health.readiness-budget-ms"))
    (is eql 100 (value-with key (cons variable "100")))
    (is eql 5000 (value-with key (cons variable "5000")))
    (is equal (list (list :malformed key)) (problems-with (cons variable "99")))
    (is equal (list (list :malformed key)) (problems-with (cons variable "5001")))
    (is equal (list (list :malformed key)) (problems-with (cons variable "0")))
    (is equal (list (list :malformed key)) (problems-with (cons variable "-1")))))

(define-test integer-variable-text-must-be-canonical
  (dolist (bad '("" " 5000" "5000 " "+5000" "05000" "5e3" "five"))
    (is equal '((:malformed "application.listener.port"))
        (problems-with (cons "KONBINI_APPLICATION_LISTENER_PORT" bad)))))

;; The four names are those of konbini.lib.logging:level-name; work package 7,
;; which gives the application its sink, checks the two lists against each other.
(define-test the-log-level-is-one-of-four-names
  (dolist (level '("debug" "info" "warn" "error"))
    (is string= level (value-with "application.log.level"
                                  (cons "KONBINI_APPLICATION_LOG_LEVEL" level))))
  (dolist (bad '("" "INFO" "warning" "trace" "info " "0"))
    (is equal '((:malformed "application.log.level"))
        (problems-with (cons "KONBINI_APPLICATION_LOG_LEVEL" bad)))))

(define-test the-listener-address-is-an-ip-address
  (is string= "::1" (value-with "application.listener.address"
                                '("KONBINI_APPLICATION_LISTENER_ADDRESS" . "::1")))
  (is string= "127.0.0.1" (value-with "application.listener.address"
                                      '("KONBINI_APPLICATION_LISTENER_ADDRESS" . "127.0.0.1")))
  (is equal '((:malformed "application.listener.address"))
      (problems-with '("KONBINI_APPLICATION_LISTENER_ADDRESS" . "localhost"))))

(define-test the-listener-address-may-be-any-ip-address
  "ADR 0015: \"an IP address\", with no exclusion."
  (dolist (text '("::" "::1" "0.0.0.0"))
    (is string= text
        (value-with "application.listener.address"
                    (cons "KONBINI_APPLICATION_LISTENER_ADDRESS" text)))))

;;; max-in-flight

(define-test max-in-flight-default-follows-max-threads
  (dolist (row '((64 56) (4 1) (9 1) (10 2) (512 504) (8 1)))
    (destructuring-bind (threads expected) row
      (is = expected
          (value-with "application.request.max-in-flight"
                      (cons "KONBINI_APPLICATION_LISTENER_MAX_THREADS" (text threads)))))))

(define-test max-in-flight-at-or-above-max-threads-is-a-conflict
  (let ((conflict '((:conflict "application.request.max-in-flight"
                     "application.listener.max-threads"))))
    (is equal conflict (problems-with '("KONBINI_APPLICATION_REQUEST_MAX_IN_FLIGHT" . "64")))
    (is equal conflict (problems-with '("KONBINI_APPLICATION_REQUEST_MAX_IN_FLIGHT" . "65")))
    (is = 63 (value-with "application.request.max-in-flight"
                         '("KONBINI_APPLICATION_REQUEST_MAX_IN_FLIGHT" . "63")))
    (is equal conflict
        (problems-with '("KONBINI_APPLICATION_REQUEST_MAX_IN_FLIGHT" . "10")
                       '("KONBINI_APPLICATION_LISTENER_MAX_THREADS" . "10")))))

;;; The drain rule (ADR 0007, AC 15)

(define-test drain-must-be-at-least-one-second-below-grace
  (let ((conflict '((:conflict "application.shutdown.request-drain-ms"
                     "application.shutdown.grace-ms"))))
    (flet ((try (grace drain)
             (problems-with (cons "KONBINI_APPLICATION_SHUTDOWN_GRACE_MS" (text grace))
                            (cons "KONBINI_APPLICATION_SHUTDOWN_REQUEST_DRAIN_MS" (text drain)))))
      (is eq :assembled (try 5000 4000))
      (is equal conflict (try 5000 4001))
      (is equal conflict (try 5000 5000))
      (is eq :assembled (try 1000 0))
      (is equal conflict (try 1000 1))
      (is eq :assembled (try 120000 119000))
      (is equal conflict (try 30000 29001))
      (is eq :assembled (try 30000 29000)))))

;;; The restart-window rule (ADR 0007, AC 29)

(defun window-problems (window cancel-wait-ms &rest arguments)
  "The problems of assembling (ECHO) and (STORE) with the restart window
WINDOW and the cancel wait CANCEL-WAIT-MS, and ARGUMENTS for the assembly."
  (apply #'problems-of (list (echo) (store))
         :reader (with-store
                     (cons "KONBINI_APPLICATION_WORKER_RESTART_WINDOW_SECONDS" (text window))
                   (cons "KONBINI_APPLICATION_WORKER_CANCEL_WAIT_MS" (text cancel-wait-ms)))
         arguments))

(define-test the-defaults-satisfy-the-restart-window-rule
  (is eq :assembled
      (window-problems 3600 10000 :stall-threshold-seconds 360
                                  :stall-threshold-name "shimbun.fetch.lease-seconds"))
  (is eq :assembled (problems-of (list (echo) (store)) :reader (with-store)
                                                       :stall-threshold-seconds 360)))

(define-test the-restart-window-must-exceed-the-product
  ;; 5 x (360 + 10 + 60) = 2150
  (let ((conflict '((:conflict "application.worker.restart-window-seconds"
                     "application.worker.restart-max"
                     "application.worker.cancel-wait-ms"))))
    (is equal conflict (window-problems 2150 10000 :stall-threshold-seconds 360))
    (is equal conflict (window-problems 2149 10000 :stall-threshold-seconds 360))
    (is eq :assembled (window-problems 2151 10000 :stall-threshold-seconds 360))))

(define-test cancel-wait-rounds-up-to-whole-seconds
  ;; 10001 ms counts as 11 s: 5 x (360 + 11 + 60) = 2155
  (is eq :assembled (window-problems 2155 10000 :stall-threshold-seconds 360))
  (is equal '((:conflict "application.worker.restart-window-seconds"
               "application.worker.restart-max" "application.worker.cancel-wait-ms"))
      (window-problems 2155 10001 :stall-threshold-seconds 360))
  (is eq :assembled (window-problems 2156 10001 :stall-threshold-seconds 360))
  ;; 1000 ms is 1 s, 1999 ms is 2 s
  (is eq :assembled (window-problems 306 1000 :stall-threshold-seconds 0))
  (is equal '((:conflict "application.worker.restart-window-seconds"
               "application.worker.restart-max" "application.worker.cancel-wait-ms"))
      (window-problems 310 1999 :stall-threshold-seconds 0)))

(define-test the-backoff-cap-of-sixty-seconds-is-part-of-the-product
  ;; 5 x (0 + 1 + 60) = 305
  (is equal '((:conflict "application.worker.restart-window-seconds"
               "application.worker.restart-max" "application.worker.cancel-wait-ms"))
      (window-problems 305 1000))
  (is eq :assembled (window-problems 306 1000)))

(define-test the-restart-window-failure-names-the-threshold-when-given
  (is equal '((:conflict "application.worker.restart-window-seconds"
               "application.worker.restart-max" "application.worker.cancel-wait-ms"
               "shimbun.fetch.lease-seconds"))
      (window-problems 2150 10000 :stall-threshold-seconds 360
                                  :stall-threshold-name "shimbun.fetch.lease-seconds"))
  (is equal '((:conflict "application.worker.restart-window-seconds"
               "application.worker.restart-max" "application.worker.cancel-wait-ms"))
      (window-problems 2150 10000 :stall-threshold-seconds 360)))

(define-test the-restart-max-multiplies-the-sum
  ;; 6 x 430 = 2580
  (flet ((try (window)
           (problems-of (list (echo) (store))
                        :reader (with-store
                                    '("KONBINI_APPLICATION_WORKER_RESTART_MAX" . "6")
                                  (cons "KONBINI_APPLICATION_WORKER_RESTART_WINDOW_SECONDS"
                                        (text window)))
                        :stall-threshold-seconds 360)))
    (is eq :assembled (try 2581))
    (is = 1 (length (try 2580)))))

(define-test free-recoveries-of-zero-is-refused
  (is equal '((:malformed "application.worker.max-free-recoveries"))
      (problems-with '("KONBINI_APPLICATION_WORKER_MAX_FREE_RECOVERIES" . "0")))
  (is = 1 (value-with "application.worker.max-free-recoveries"
                      '("KONBINI_APPLICATION_WORKER_MAX_FREE_RECOVERIES" . "1"))))

;;; The enable key

(defun flagged (name default-enabled? &key required?)
  "A service without a database with the profile flag DEFAULT-ENABLED?."
  (make-configured-service :name name :default-enabled? default-enabled?
                           :required? required?))

(define-test the-enable-key-defaults-to-the-service-flag
  (let ((config (config-of (list (flagged "alpha" t) (flagged "beta" nil)) :reader (reader-of))))
    (is eq :true (config-value config "application.service.alpha.enabled"))
    (is eq :false (config-value config "application.service.beta.enabled"))))

(define-test the-enable-variable-overrides-the-flag
  (let ((config (config-of (list (flagged "alpha" t) (flagged "beta" nil))
                           :reader (reader-of
                                    '("KONBINI_APPLICATION_SERVICE_ALPHA_ENABLED" . "false")
                                    '("KONBINI_APPLICATION_SERVICE_BETA_ENABLED" . "true")))))
    (is eq :false (config-value config "application.service.alpha.enabled"))
    (is eq :true (config-value config "application.service.beta.enabled"))
    (is equal '("alpha" "beta") (activation-compiled-in (config-context config)))
    (is equal '("beta") (activation-enabled (config-context config))))
  (is equal '((:malformed "application.service.alpha.enabled"))
      (problems-of (list (flagged "alpha" t))
                   :reader (reader-of '("KONBINI_APPLICATION_SERVICE_ALPHA_ENABLED" . "yes")))))

(define-test a-malformed-enable-variable-is-reported-for-its-key
  (dolist (name '("spine-echo" "spine-store"))
    (let ((variable (environment-variable-of (service-enabled-key name))))
      (dolist (text '("yes" "TRUE" "1" "" " true"))
        (true (member (list :malformed (service-enabled-key name))
                      (problems-with (cons variable text))
                      :test #'equal)
              "~A=~S" variable text)))))

(define-test a-required-service-may-not-be-disabled
  (is equal '((:conflict "application.service.spine-store.enabled"))
      (problems-with '("KONBINI_APPLICATION_SERVICE_SPINE_STORE_ENABLED" . "false")))
  (is eq :assembled (problems-with '("KONBINI_APPLICATION_SERVICE_SPINE_STORE_ENABLED" . "true")))
  (is eq :assembled (problems-with '("KONBINI_APPLICATION_SERVICE_SPINE_ECHO_ENABLED" . "false"))))

(define-test an-optional-service-may-be-disabled-and-a-required-one-flagged-off-conflicts
  (is eq :assembled (problems-of (list (flagged "alpha" nil)) :reader (reader-of)))
  (is equal '((:conflict "application.service.alpha.enabled"))
      (problems-of (list (flagged "alpha" nil :required? t)) :reader (reader-of))))

(define-test an-enable-variable-for-a-service-not-compiled-in-is-unknown
  (is equal '((:unknown-variable "KONBINI_APPLICATION_SERVICE_OTHER_ENABLED"))
      (problems-with '("KONBINI_APPLICATION_SERVICE_OTHER_ENABLED" . "true"))))

;;; Database keys (ADR 0009, AC 6)

(defun optional-db-problems (&rest pairs)
  "The problems of a disabled optional service with a database, with PAIRS."
  (problems-of (list (db-service "spine-db")) :reader (apply #'reader-of pairs)))

(defparameter +db-path+ '("KONBINI_SPINE_DB_DATABASE_PATH" . "/data/db.db")
  "The path variable of the service called spine-db.")

(define-test a-disabled-optional-service-requires-its-database-path
  (is equal '((:missing-required "spine-db.database.path")) (optional-db-problems)))

(define-test a-disabled-optional-service-accepts-its-path-alone
  (let ((config (config-of (list (db-service "spine-db")) :reader (reader-of +db-path+))))
    (true (config-applicable? config "spine-db.database.path"))
    (false (config-applicable? config "spine-db.database.pool-size"))
    (false (config-applicable? config "spine-db.database.checkout-timeout-ms"))
    (false (config-applicable? config "spine-db.database.readiness-timeout-ms"))
    (is equal '(("spine-db.database.path" . "/data/db.db")) (config-slice config "spine-db"))))

(define-test a-disabled-optional-service-rejects-its-other-database-keys
  (dolist (suffix '(("POOL_SIZE" "pool-size" "4")
                    ("CHECKOUT_TIMEOUT_MS" "checkout-timeout-ms" "100")
                    ("READINESS_TIMEOUT_MS" "readiness-timeout-ms" "100")))
    (destructuring-bind (name key value) suffix
      (is equal (list (list :inapplicable (concatenate 'string "spine-db.database." key)))
          (optional-db-problems +db-path+
                                (cons (concatenate 'string "KONBINI_SPINE_DB_DATABASE_" name)
                                      value))))))

(define-test an-enabled-service-has-all-four-database-keys-with-defaults
  (let ((config (config-of (list (db-service "spine-db"))
                           :reader (reader-of +db-path+
                                              '("KONBINI_APPLICATION_SERVICE_SPINE_DB_ENABLED"
                                                . "true")))))
    (is equal '(("spine-db.database.checkout-timeout-ms" . 10000)
                ("spine-db.database.path" . "/data/db.db")
                ("spine-db.database.pool-size" . 6)
                ("spine-db.database.readiness-timeout-ms" . 2000))
        (config-slice config "spine-db"))))

(define-test readiness-above-checkout-is-a-conflict-naming-readiness-first
  (flet ((try (readiness checkout)
           (problems-with
            (cons "KONBINI_SPINE_STORE_DATABASE_READINESS_TIMEOUT_MS" (text readiness))
            (cons "KONBINI_SPINE_STORE_DATABASE_CHECKOUT_TIMEOUT_MS" (text checkout)))))
    (is equal '((:conflict "spine-store.database.readiness-timeout-ms"
                 "spine-store.database.checkout-timeout-ms"))
        (try 101 100))
    (is eq :assembled (try 100 100))
    (is eq :assembled (try 99 100))))

(define-test a-disabled-service-skips-the-database-rule
  (is equal '((:inapplicable "spine-db.database.checkout-timeout-ms")
              (:inapplicable "spine-db.database.readiness-timeout-ms"))
      (optional-db-problems +db-path+
                            '("KONBINI_SPINE_DB_DATABASE_READINESS_TIMEOUT_MS" . "200")
                            '("KONBINI_SPINE_DB_DATABASE_CHECKOUT_TIMEOUT_MS" . "100"))))

(define-test a-relative-database-path-is-malformed
  (is equal '((:malformed "spine-store.database.path"))
      (problems-of (list (echo) (store))
                   :reader (reader-of '("KONBINI_SPINE_STORE_DATABASE_PATH" . "data/store.db")))))

(define-test a-missing-path-of-a-required-service-is-missing-required
  (is equal '((:missing-required "spine-store.database.path"))
      (problems-of (list (echo) (store)) :reader (reader-of))))

;;; The context and the slices

(define-test activation-context-lists-names-in-profile-order
  (let ((activation (activation-context
                     (list (flagged "gamma" t) (flagged "alpha" t) (flagged "beta" t))
                     (lambda (key)
                       (if (string= key (service-enabled-key "beta")) :false :true)))))
    (is equal '("gamma" "alpha" "beta") (activation-compiled-in activation))
    (is equal '("gamma" "alpha") (activation-enabled activation))
    (true (service-enabled? activation "alpha"))
    (false (service-enabled? activation "beta"))
    (false (service-enabled? activation "delta"))))

(define-test the-configuration-carries-its-activation-as-context
  (let ((config (config-of (list (echo) (flagged "off" nil) (store))
                           :reader (with-store))))
    (is equal '("spine-echo" "off" "spine-store")
        (activation-compiled-in (config-context config)))
    (is equal '("spine-echo" "spine-store") (activation-enabled (config-context config)))))

(define-test the-application-slice-holds-only-application-keys
  (let ((slice (config-slice (config-of (list (echo) (store)) :reader (with-store))
                             "application")))
    (is equal 22 (length slice))
    (true (every (lambda (pair) (eql 0 (search "application." (car pair)))) slice))))

(define-test an-unknown-owner-has-an-empty-slice
  (is equal '() (config-slice (config-of (list (echo) (store)) :reader (with-store))
                              "nobody")))

;;; Service declarations and rules

(defun greeting-declaration (service)
  "A declaration of SERVICE.greeting that applies when SERVICE is enabled."
  (konbini.lib.config:make-declaration
   (concatenate 'string service ".greeting") :owner service :type :string :default "hi"
   :applicable? (lambda (activation) (service-enabled? activation service))))

(defun greeting-rule (service)
  "A rule over SERVICE.greeting: it is not \"bad\"."
  (konbini.lib.config:make-rule (list (concatenate 'string service ".greeting"))
                                (lambda (greeting) (string/= greeting "bad"))))

(define-test service-declarations-take-part-when-their-service-is-enabled
  (let ((config (config-of (list (echo)) :reader (reader-of)
                                          :service-declarations (list (greeting-declaration
                                                                       "spine-echo")))))
    (is equal '(("spine-echo.greeting" . "hi")) (config-slice config "spine-echo")))
  (let ((config (config-of (list (flagged "spine-echo" nil)) :reader (reader-of)
                           :service-declarations (list (greeting-declaration "spine-echo")))))
    (is equal '() (config-slice config "spine-echo"))
    (false (config-applicable? config "spine-echo.greeting")))
  (is equal '((:inapplicable "spine-echo.greeting"))
      (problems-of (list (flagged "spine-echo" nil))
                   :reader (reader-of '("KONBINI_SPINE_ECHO_GREETING" . "yo"))
                   :service-declarations (list (greeting-declaration "spine-echo")))))

(define-test service-rules-take-part
  (is equal '((:conflict "spine-echo.greeting"))
      (problems-of (list (echo)) :reader (reader-of '("KONBINI_SPINE_ECHO_GREETING" . "bad"))
                                 :service-declarations (list (greeting-declaration "spine-echo"))
                                 :service-rules (list (greeting-rule "spine-echo"))))
  (is eq :assembled
      (problems-of (list (echo)) :reader (reader-of '("KONBINI_SPINE_ECHO_GREETING" . "ok"))
                                 :service-declarations (list (greeting-declaration "spine-echo"))
                                 :service-rules (list (greeting-rule "spine-echo"))))
  (is eq :assembled
      (problems-of (list (flagged "spine-echo" nil)) :reader (reader-of)
                   :service-declarations (list (greeting-declaration "spine-echo"))
                   :service-rules (list (greeting-rule "spine-echo")))))

;;; No service name is baked in

(define-test any-service-name-works-akaibu-included
  (let* ((akaibu (db-service "akaibu" :default-enabled? t))
         (config (config-of (list akaibu)
                            :reader (reader-of '("KONBINI_AKAIBU_DATABASE_PATH" . "/data/a.db")
                                               '("KONBINI_AKAIBU_DATABASE_POOL_SIZE" . "9")))))
    (is eq :true (config-value config "application.service.akaibu.enabled"))
    (is equal '(("akaibu.database.checkout-timeout-ms" . 10000)
                ("akaibu.database.path" . "/data/a.db")
                ("akaibu.database.pool-size" . 9)
                ("akaibu.database.readiness-timeout-ms" . 2000))
        (config-slice config "akaibu"))
    (is equal '("akaibu") (activation-enabled (config-context config)))
    (is equal '((:unknown-variable "KONBINI_SPINE_STORE_DATABASE_PATH"))
        (problems-of (list akaibu)
                     :reader (reader-of '("KONBINI_AKAIBU_DATABASE_PATH" . "/data/a.db")
                                        +store-path+)))))

;;; The public origin and the cursor key (WP4). Helpers ORG- and CK-.

(defun org-problems (&rest pairs)
  "The problems of (ECHO) and (STORE) with the variables PAIRS and the store's
path, and no origin unless PAIRS gives one."
  (problems-of (list (echo) (store))
               :reader (lambda () (cons +store-path+ pairs))))

(defun org-problems-of (origin)
  (org-problems (cons "KONBINI_APPLICATION_PUBLIC_ORIGIN" origin)))

(define-test public-origin-is-required-in-every-profile
  (is equal '((:missing-required "application.public-origin")) (org-problems))
  (is equal '((:missing-required "application.public-origin"))
      (problems-of '() :reader (constantly '()))))

(define-test public-origin-takes-one-https-origin
  (dolist (origin '("https://konbini.example" "https://konbini.example:8443"
                    "https://localhost" "https://10.0.0.5:4430" "https://[::1]:8443"
                    "https://a-b.c1.example" "https://1.a.example" "https://a.x0"))
    (is eq :assembled (org-problems-of origin) "~A" origin)))

(define-test public-origin-refuses-what-is-not-one-https-origin
  (dolist (origin '("http://konbini.example" "http://localhost" "konbini.example" "https://"
                    "https://konbini.example/" "https://konbini.example/app"
                    "https://konbini.example?a=1" "https://konbini.example#a"
                    "https://user@konbini.example" "https://user:pw@konbini.example"
                    "https://konbini.example:" "https://konbini.example:0"
                    "https://konbini.example:65536" "https://konbini.example:080"
                    "https://konbini.example:443" "https://10.0.0.5:443" "https://[::1]:443"
                    "https://konbini.example:8a" "https://Konbini.example" "HTTPS://konbini.example"
                    "https://konbini.example " "https://a b" "https://-a.example" "https://a-.example"
                    "https://a..example" "https://.example" "https://example." "https://[::1"
                    "https://[nope]" "https://::1" "https://256.0.0.1"
                    "https://a.example,https://b.example" "https://[ABCD::1]"
                    "https://foo.1" "https://a.example.123" "https://0x7f" "https://a.0x1f"
                    "https://0x7f.0.0.1"))
    (is equal '((:malformed "application.public-origin")) (org-problems-of origin) "~A" origin)))

(defun org-name (&rest label-lengths)
  "An origin whose host has a label of each of LABEL-LENGTHS."
  (format nil "https://~{~A~^.~}"
          (mapcar (lambda (length) (make-string length :initial-element #\a)) label-lengths)))

(define-test public-origin-holds-a-label-to-63-octets
  (is eq :assembled (org-problems-of (org-name 63 3)))
  (is equal '((:malformed "application.public-origin")) (org-problems-of (org-name 64 3))))

(define-test public-origin-holds-a-host-name-to-253-octets
  ;; 63 + 63 + 63 + 61 and three dots are 253
  (is eq :assembled (org-problems-of (org-name 63 63 63 61)))
  (is equal '((:malformed "application.public-origin"))
      (org-problems-of (org-name 63 63 63 62))))

(define-test cursor-key-decodes-all-32-octets
  (is equalp (coerce (append (alexandria:iota 31) (list 255)) '(vector (unsigned-byte 8)))
      (cursor-key-octets
       "000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1eff")))

(defun ck-assemble (secret)
  "The problems of (STORE) with the cursor key reference env:K and the secret
SECRET, or the value of the key when there is none."
  (problems-of (list (store))
               :reader (reader-of +store-path+ +origin+
                                  '("KONBINI_APPLICATION_CURSOR_KEY_REF" . "env:K"))
               :resolver (constantly secret)))

(define-test cursor-key-reference-is-optional
  (let ((config (config-of (list (store)) :reader (reader-of +store-path+ +origin+))))
    (is eq nil (config-value config "application.cursor-key-ref"))))

(define-test cursor-key-takes-64-lowercase-hexadecimal-digits-and-nothing-else
  (let ((good (make-string 64 :initial-element #\a)))
    (is eq :assembled (ck-assemble good))
    (dolist (secret (list (subseq good 1) (concatenate 'string good "a")
                          (string-upcase good) (concatenate 'string (subseq good 1) "g")
                          "short"))
      (is equal '((:invalid-secret "application.cursor-key-ref")) (ck-assemble secret)))))

(define-test cursor-key-reference-is-a-secret-in-the-report
  (let* ((good (make-string 64 :initial-element #\a))
         (config (config-of (list (store))
                            :reader (reader-of +store-path+ +origin+
                                               '("KONBINI_APPLICATION_CURSOR_KEY_REF" . "env:K"))
                            :resolver (constantly good)))
         (row (find "application.cursor-key-ref" (effective-config-report config)
                    :key #'konbini.lib.config:report-row-key :test #'string=)))
    (is string= "<redacted>" (konbini.lib.config:report-row-value row))))
