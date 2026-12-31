;;;; The application's configuration (ADR 0009): the keys the application
;;;; owns, the database keys every service with a database declares, the
;;;; cross-key rules, and the assembly. Nothing here reads the environment:
;;;; the caller supplies the reader and the resolver. See the docstrings
;;;; for the contract.

(in-package #:konbini.app)

(defstruct (configured-service (:copier nil))
  "What configuration needs to know of one compiled-in service: its NAME,
which is its configuration owner and the first segment of its keys; whether
the profile marks it REQUIRED?; whether it is DEFAULT-ENABLED?; and whether
it owns a DATABASE? and so declares the database keys of ADR 0005."
  (name "" :read-only t :type string)
  (required? nil :read-only t :type boolean)
  (default-enabled? t :read-only t :type boolean)
  (database? nil :read-only t :type boolean))

(defun service-enabled-key (name)
  "The key that enables or disables the service NAME:
application.service.<name>.enabled (Phase 1 plan, decision 7)."
  (check-type name string)
  (concatenate 'string "application.service." name ".enabled"))

(defun application-integer (key minimum maximum &key (default nil default?) default-function)
  "The declaration of KEY, owned by the application, an integer from MINIMUM
to MAXIMUM with DEFAULT or DEFAULT-FUNCTION."
  (if default?
      (make-declaration key :owner "application" :type (list :integer minimum maximum)
                            :default default :applicable? (constantly t))
      (make-declaration key :owner "application" :type (list :integer minimum maximum)
                            :default-function default-function :applicable? (constantly t))))

(defun default-max-in-flight (lookup)
  "The default of application.request.max-in-flight, given LOOKUP: eight
below application.listener.max-threads and at least 1 (ADR 0015)."
  (max 1 (- (funcall lookup "application.listener.max-threads") 8)))

(defun %origin-label? (label)
  "True when LABEL is a label of a lowercase DNS name."
  (and (<= 1 (length label) 63)
       (char/= #\- (char label 0))
       (char/= #\- (char label (1- (length label))))
       (every (lambda (character)
                (find character "abcdefghijklmnopqrstuvwxyz0123456789-"))
              label)))

(defun %numeric-label? (label)
  "True when a browser reads a host that ends in LABEL as an IPv4 address: it
is all digits or begins 0x."
  (or (every (lambda (character) (find character "0123456789")) label)
      (alexandria:starts-with-subseq "0x" label)))

(defun %origin-host? (host)
  "True when HOST is a lowercase DNS name of at most 253 octets whose last
label is not numeric, or a dotted IPv4 address."
  (let ((labels (uiop:split-string host :separator ".")))
    (and (<= (length host) 253)
         (every #'%origin-label? labels)
         (or (not (%numeric-label? (car (last labels))))
             (and (every (lambda (character) (find character "0123456789.")) host)
                  (konbini.lib.config:parse-config-value :ip-address host)
                  t)))))

(defun %origin-port? (text)
  "True when TEXT, what follows the host of an origin, is empty or a colon and
a port from 1 to 65535 other than 443. A browser leaves the port of https out
of Origin, so an origin that spells it could never equal one a browser sends."
  (or (string= text "")
      (and (char= #\: (char text 0))
           (let ((port (konbini.lib.config:parse-config-value '(:integer 1 65535)
                                                              (subseq text 1))))
             (and port (/= port 443))))))

(defun public-origin? (text)
  "True when TEXT is one https origin in the lowercase form a browser sends in
Origin (ADR 0014): \"https://\", a DNS name, an IPv4 address or an IPv6 address
in brackets, and an optional port; no path, not even a slash, no query,
fragment or user information. A host name is one a browser would not rewrite
as an IPv4 address. An IPv6 literal must be written in its shortest lowercase
form; only the lowercase is checked."
  (check-type text string)
  (and (> (length text) 8)
       (string= "https://" text :end2 8)
       (notany #'upper-case-p text)
       (let ((authority (subseq text 8)))
         (if (char= #\[ (char authority 0))
             (let ((close (position #\] authority)))
               (and close
                    (let ((address (subseq authority 1 close)))
                      (and (find #\: address)
                           (konbini.lib.config:parse-config-value :ip-address address)
                           t))
                    (%origin-port? (subseq authority (1+ close)))))
             (let ((colon (or (position #\: authority) (length authority))))
               (and (plusp colon)
                    (%origin-host? (subseq authority 0 colon))
                    (%origin-port? (subseq authority colon))))))))

(defun application-declarations (services)
  "The declarations the application owns, for a profile that compiles in
SERVICES, a list of CONFIGURED-SERVICEs. Every one has owner
\"application\" and always applies. They are the keys of ADR 0003,
ADR 0007, ADR 0014 and ADR 0015 and of the Phase 1 plan's decisions 7 and 8 and of its work package 10 (the
readiness budget, which bounds one answer of GET /health/ready, ADR 0007):

| Key | Type | Default |
| application.listener.address | IP address | 0.0.0.0 |
| application.listener.port | integer 1 to 65535 | 5000 |
| application.log.level | debug, info, warn or error | info |
| application.public-origin | PUBLIC-ORIGIN? | required |
| application.cursor-key-ref | secret reference to SECRET-KEY-TEXT? | unset |
| application.proxy.trusted-addresses | PARSE-TRUSTED-ADDRESSES's text | none |
| application.transport.allow-insecure | boolean | false |
| application.listener.max-threads | integer 4 to 512 | 64 |
| application.listener.io-timeout-seconds | integer 1 to 300 | 20 |
| application.runtime.heap-mb | integer 256 to 16384 | 1024 |
| application.startup.deadline-ms | integer 1000 to 600000 | 60000 |
| application.shutdown.grace-ms | integer 1000 to 120000 | 30000 |
| application.shutdown.request-drain-ms | integer 0 to 119000 | 20000 |
| application.request.max-in-flight | integer 1 to 511 | max-threads minus 8, at least 1 |
| application.request.max-body-bytes | integer 1024 to 16777216 | 1048576 |
| application.rate-limit.requests-per-minute | integer 60 to 60000 | 600 |
| application.health.readiness-budget-ms | integer 100 to 5000 | 2000 |
| application.worker.cancel-wait-ms | integer 1000 to 60000 | 10000 |
| application.worker.max-free-recoveries | integer 1 to 10 | 2 |
| application.worker.restart-max | integer 1 to 100 | 5 |
| application.worker.restart-window-seconds | integer 60 to 86400 | 3600 |

and, for each of SERVICES, the boolean key SERVICE-ENABLED-KEY of its name,
whose default is the service's DEFAULT-ENABLED? flag."
  (check-type services list)
  (append
   (list
    (application-integer "application.listener.port" 1 65535 :default 5000)
    (application-integer "application.listener.max-threads" 4 512 :default 64)
    (application-integer "application.listener.io-timeout-seconds" 1 300 :default 20)
    (application-integer "application.runtime.heap-mb" 256 16384 :default 1024)
    (application-integer "application.startup.deadline-ms" 1000 600000 :default 60000)
    (application-integer "application.shutdown.grace-ms" 1000 120000 :default 30000)
    (application-integer "application.shutdown.request-drain-ms" 0 119000 :default 20000)
    (application-integer "application.request.max-in-flight" 1 511
                         :default-function #'default-max-in-flight)
    (application-integer "application.health.readiness-budget-ms" 100 5000 :default 2000)
    (application-integer "application.request.max-body-bytes" 1024 16777216 :default 1048576)
    (application-integer "application.rate-limit.requests-per-minute" 60 60000 :default 600)
    (application-integer "application.worker.cancel-wait-ms" 1000 60000 :default 10000)
    (application-integer "application.worker.max-free-recoveries" 1 10 :default 2)
    (application-integer "application.worker.restart-max" 1 100 :default 5)
    (application-integer "application.worker.restart-window-seconds" 60 86400 :default 3600)
    (make-declaration "application.log.level" :owner "application"
                                              :type '(:enumeration "debug" "info" "warn" "error")
                                              :default "info"
                                              :applicable? (constantly t))
    (make-declaration "application.listener.address" :owner "application"
                                                     :type :ip-address :default "0.0.0.0"
                                                     :applicable? (constantly t))
    (make-declaration "application.public-origin"
                      :owner "application" :type :string
                      :validator #'public-origin?
                      :applicable? (constantly t))
    ;; Unset: each start makes its own key, and a cursor dies with it.
    (make-declaration "application.cursor-key-ref"
                      :owner "application" :type :secret-reference
                      :optional? t :secret-validator #'secret-key-text?
                      :applicable? (constantly t))
    ;; "none" is the empty list: a string value is never empty.
    (make-declaration "application.proxy.trusted-addresses"
                      :owner "application" :type :string :default "none"
                      :validator (lambda (text) (and (parse-trusted-addresses text) t))
                      :applicable? (constantly t))
    (make-declaration "application.transport.allow-insecure"
                      :owner "application" :type :boolean :default :false
                      :applicable? (constantly t)))
   (mapcar (lambda (service)
             (make-declaration (service-enabled-key (configured-service-name service))
                               :owner "application" :type :boolean
                               :default (if (configured-service-default-enabled? service)
                                            :true
                                            :false)
                               :applicable? (constantly t)))
           services)))

(defun database-path-key (name)
  "The key of the database path of the service NAME, a string: <name>.database.path."
  (check-type name string)
  (concatenate 'string name ".database.path"))

(defun database-declarations (service)
  "The four database declarations of SERVICE, a CONFIGURED-SERVICE with a
database (ADR 0005), owned by the service and keyed under its name:

| Key | Type | Default | Applies |
| <name>.database.path | absolute pathname | none | whenever compiled in |
| <name>.database.pool-size | integer 1 to 64 | 6 | when the service is enabled |
| <name>.database.checkout-timeout-ms | integer 1 to 30000 | 10000 | when enabled |
| <name>.database.readiness-timeout-ms | integer 1 to 5000 | 2000 | when enabled |

The context their APPLICABLE? functions receive is an ACTIVATION. The path
applies while the service is disabled (ADR 0009, \"Ownership and
applicability\"); the empty list for a service without a database."
  (check-type service configured-service)
  (if (configured-service-database? service)
      (let ((name (configured-service-name service)))
        (flet ((declare-key (suffix type default applies-when-enabled?)
                 (apply #'make-declaration (concatenate 'string name ".database." suffix)
                        :owner name :type type
                        :applicable? (if applies-when-enabled?
                                         (lambda (activation) (service-enabled? activation name))
                                         (constantly t))
                        (if default (list :default default) '()))))
          (list (declare-key "path" :absolute-pathname nil nil)
                (declare-key "pool-size" '(:integer 1 64) 6 t)
                (declare-key "checkout-timeout-ms" '(:integer 1 30000) 10000 t)
                (declare-key "readiness-timeout-ms" '(:integer 1 5000) 2000 t))))
      '()))

(defun %window-rules (stall-threshold-seconds service-stall-thresholds stall-threshold-name)
  "The restart-window rules of APPLICATION-RULES: one over
STALL-THRESHOLD-SECONDS, which no enable key turns off, and one for each
entry of SERVICE-STALL-THRESHOLDS, which holds while the service is disabled.
So a failure names the enable key of each enabled service whose threshold the
window cannot hold, and an enable key that does not parse leaves the other
services' rules to be judged."
  (let ((keys (list "application.worker.restart-window-seconds"
                    "application.worker.restart-max"
                    "application.worker.cancel-wait-ms")))
    (flet ((holds? (window restart-max cancel-wait-ms threshold)
             (> window (* restart-max (+ threshold (ceiling cancel-wait-ms 1000) 60)))))
      (cons (make-rule keys
                       (lambda (window restart-max cancel-wait-ms)
                         (holds? window restart-max cancel-wait-ms stall-threshold-seconds))
                       :names (if stall-threshold-name
                                  (append keys (list stall-threshold-name))
                                  keys))
            (mapcar (lambda (entry)
                      (destructuring-bind (name . threshold) entry
                        (if (stringp threshold)
                            (make-rule (append keys (list (service-enabled-key name) threshold))
                                       (lambda (window restart-max cancel-wait-ms enabled
                                                seconds)
                                         (or (not (eq enabled :true))
                                             (holds? window restart-max cancel-wait-ms
                                                     seconds))))
                            (make-rule (append keys (list (service-enabled-key name)))
                                       (lambda (window restart-max cancel-wait-ms enabled)
                                         (or (not (eq enabled :true))
                                             (holds? window restart-max cancel-wait-ms
                                                     threshold)))))))
                    service-stall-thresholds)))))

(defun application-rules (services &key (stall-threshold-seconds 0) stall-threshold-name
                                        (service-stall-thresholds '()))
  "The cross-key rules of the application's own keys, for a profile that
compiles in SERVICES:

- application.shutdown.request-drain-ms is at least 1000 below
  application.shutdown.grace-ms; a failure names both, the drain key first
  (ADR 0007, AC 15);
- application.request.max-in-flight is below
  application.listener.max-threads; a failure names both, the in-flight key
  first;
- application.worker.restart-window-seconds is greater than
  application.worker.restart-max times the sum of STALL-THRESHOLD-SECONDS,
  application.worker.cancel-wait-ms rounded up to whole seconds, and 60; a
  failure names the window key, the restart-max key and the cancel-wait key
  (ADR 0007, AC 29). The thresholds are those of the workers of the enabled
  services. STALL-THRESHOLD-SECONDS, 0 when not given, is one that no enable
  key turns off, and its failure names STALL-THRESHOLD-NAME too when that is
  given. SERVICE-STALL-THRESHOLDS is a list of (SERVICE-NAME . THRESHOLD), where a
  service may have several and THRESHOLD is a number of seconds, or a string, the
  integer key that holds it: a service that is enabled and whose threshold the
  window cannot hold is a failure that names its enable key too, and the
  threshold's key after it;
- for each required service, its enable key is not false; a failure names
  that key (ADR 0002, activation rule 4)."
  (check-type services list)
  (check-type stall-threshold-seconds (integer 0))
  (check-type stall-threshold-name (or null string))
  (check-type service-stall-thresholds list)
  (append
   (list
    (make-rule '("application.shutdown.request-drain-ms" "application.shutdown.grace-ms")
               (lambda (drain grace) (<= drain (- grace 1000))))
    (make-rule '("application.request.max-in-flight" "application.listener.max-threads")
               (lambda (in-flight max-threads) (< in-flight max-threads))))
   (%window-rules stall-threshold-seconds service-stall-thresholds stall-threshold-name)
   (mapcar (lambda (service)
             (let ((key (service-enabled-key (configured-service-name service))))
               (make-rule (list key) (lambda (enabled) (not (eq enabled :false))))))
           (remove-if-not #'configured-service-required? services))))

(defun database-rules (service)
  "The cross-key rule of SERVICE's database keys: the readiness timeout is
no greater than the checkout timeout; a failure names both, the readiness
key first (ADR 0005). The empty list for a service without a database."
  (check-type service configured-service)
  (if (configured-service-database? service)
      (let ((name (configured-service-name service)))
        (list (make-rule (list (concatenate 'string name ".database.readiness-timeout-ms")
                               (concatenate 'string name ".database.checkout-timeout-ms"))
                         #'<=)))
      '()))

(defstruct (activation (:copier nil))
  "The activation plan as configuration sees it (ADR 0002, \"Activation
rules\"): the names of the services COMPILED-IN and of those ENABLED, each
a list of strings in the profile's order."
  (compiled-in '() :read-only t :type list)
  (enabled '() :read-only t :type list))

(defun service-enabled? (activation name)
  "True when the service NAME is enabled in ACTIVATION."
  (check-type activation activation)
  (check-type name string)
  (and (member name (activation-enabled activation) :test #'string=) t))

(defun activation-context (services lookup)
  "The ACTIVATION of SERVICES, given LOOKUP, the lookup function that
ASSEMBLE-CONFIGURATION passes to a context function: a service is enabled
when its enable key's value is :TRUE. A required service whose key is false
is still listed as disabled here; the rule of APPLICATION-RULES refuses the
configuration."
  (check-type services list)
  (check-type lookup function)
  (make-activation
   :compiled-in (mapcar #'configured-service-name services)
   :enabled (mapcar #'configured-service-name
                    (remove-if-not (lambda (service)
                                     (eq :true (funcall lookup (service-enabled-key
                                                                (configured-service-name
                                                                 service)))))
                                   services))))

(defun assemble-application-configuration
    (services &key reader resolver (service-declarations '()) (service-rules '())
                (stall-threshold-seconds 0) stall-threshold-name
                (service-stall-thresholds '()))
  "The effective configuration of the application and of SERVICES, a list of
CONFIGURED-SERVICEs: APPLICATION-DECLARATIONS, the DATABASE-DECLARATIONS of
each service, and SERVICE-DECLARATIONS, the other declarations the services
own; APPLICATION-RULES, each service's DATABASE-RULES, and SERVICE-RULES;
with ACTIVATION-CONTEXT as the context. READER and RESOLVER are as
ASSEMBLE-CONFIGURATION takes them. Signals what ASSEMBLE-CONFIGURATION
signals."
  (check-type services list)
  (check-type service-declarations list)
  (check-type service-rules list)
  (assemble-configuration
   (append (application-declarations services)
           (mappend #'database-declarations services)
           service-declarations)
   :reader reader
   :resolver resolver
   :rules (append (application-rules services
                                     :stall-threshold-seconds stall-threshold-seconds
                                     :stall-threshold-name stall-threshold-name
                                     :service-stall-thresholds service-stall-thresholds)
                  (mappend #'database-rules services)
                  service-rules)
   :context-function (lambda (lookup) (activation-context services lookup))))
