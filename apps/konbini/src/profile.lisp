;;;; The profile value (ADR 0002, "Static closure"): ordered data that says
;;;; which services an executable compiles in. Pure: making a profile
;;;; changes no registry, and nothing here runs when a system loads.

(in-package #:konbini.app)

;;; The capabilities of a service (ADR 0003, "Public mount"; ADR 0001, "Public
;;; mount")

(alexandria:define-constant +administration-capability+ :admin
  :documentation "The capability the application itself provides, which collects the
ADMINISTRATION-GROUPs of the enabled services. It is enabled when there is one.")

(alexandria:define-constant +administration-default-mount+ "/api/v1/admin"
  :test #'string=
  :documentation "Its public mount unless the configuration says another (ADR
0003, \"Initial default mounts\").")

(defstruct (administration-group (:constructor %make-administration-group (manifest fragment))
                                 (:copier nil)
                                 (:predicate administration-group?))
  "The administrative operations a service contributes for one capability. See
MAKE-ADMINISTRATION-GROUP."
  (manifest nil :read-only t :type function)
  (fragment nil :read-only t :type function))

(defun make-administration-group (&key manifest fragment)
  "The group that a capability contributes to the application's administration
capability (ADR 0003, \"Administration namespace\"), for :ADMINISTRATION of
MAKE-CAPABILITY-SPEC. MANIFEST and FRAGMENT are functions as that function takes
them, and are called when it calls the capability's own:

- MANIFEST answers the administrative manifest. Its operations have the kind
  :ADMINISTRATION and a policy that requires the permission :ADMIN, and no other is
  taken; the ordinary manifest takes none of that kind.
- FRAGMENT answers the administrative fragment (ADR 0008). It has the capability's
  own identifier. Its components and operation identifiers have the capability's
  prefix and are no key and no identifier of the ordinary fragment, whose components
  it may refer to; its tags are its own.

The paths of both are relative to the group: the administration mount, a slash and
the capability's name. Anything of another type is a TYPE-ERROR."
  (check-type manifest function)
  (check-type fragment function)
  (%make-administration-group manifest fragment))

(defstruct (capability-spec (:constructor %make-capability-spec) (:copier nil)
                            (:predicate capability-spec?))
  "One capability a service provides, and the public mount it has unless the
configuration says another. See MAKE-CAPABILITY-SPEC."
  (id nil :read-only t :type keyword)
  (default-mount "" :read-only t :type string)
  (manifest nil :read-only t :type function)
  (fragment nil :read-only t :type function)
  (administration nil :read-only t :type (or null administration-group)))

(defun %capability-id? (object)
  "True when OBJECT is a keyword whose downcased name is lowercase letters, digits
and single hyphens, beginning with a letter and not ending in a hyphen: it is
an identifier prefix (ADR 0008) and a segment of a configuration key."
  (and (keywordp object)
       (%service-name? (string-downcase (symbol-name object)))
       (string= (symbol-name object) (string-upcase (symbol-name object)))))

(defun make-capability-spec (&key id default-mount manifest fragment administration)
  "The specification of one capability.

- ID: a keyword whose name, in uppercase as the reader makes it, is the
  capability's name in lowercase letters, digits and single hyphens, beginning
  with a letter: :SPINE-ECHO is \"spine-echo\". The name is the prefix of the
  operation identifiers of the capability's manifest and a segment of its
  configuration key (CAPABILITY-MOUNT-KEY).
- DEFAULT-MOUNT: a string, the capability's public mount unless the
  configuration says another. It is not looked at here: startup step 2
  validates the mount that is in force (ADR 0003, \"Mount validation\").
- MANIFEST: a function of no argument that answers the provider's route
  manifest, as the plain data KONBINI.LIB.HTTP:READ-ROUTE-MANIFEST reads
  (ADR 0003, \"Provider route validation\"). The application calls it once,
  at startup step 2, and only for a capability of an enabled service.
- FRAGMENT: a function of no argument that answers the provider's OpenAPI
  fragment (ADR 0008) as JSON octets, as EMBEDDED-DOCUMENT of
  KONBINI.LIB.OPENAPI gives them. It is called at startup step 2 for a
  capability of an enabled service, and by CHECK-PROFILE-DOCUMENTS, at build
  time, for every capability of a profile. Required.
- ADMINISTRATION: NIL, or an ADMINISTRATION-GROUP: the administrative operations
  of the capability, mounted below the administration mount under the capability's
  name. They are the service's own like the ordinary ones: its value, its private
  value and its problem codes. A disabled service contributes no group.

A capability belongs to one service, and no two capabilities of a profile have
one id (MAKE-PROFILE). Anything of another type is a TYPE-ERROR."
  (check-type id (satisfies %capability-id?))
  (check-type default-mount string)
  (check-type manifest function)
  (check-type fragment function)
  (check-type administration (or null administration-group))
  (%make-capability-spec :id id :default-mount (copy-seq default-mount) :manifest manifest
                         :fragment fragment :administration administration))

(defun capability-spec-name (capability)
  "The name of CAPABILITY: its id's name, downcased."
  (check-type capability capability-spec)
  (string-downcase (symbol-name (capability-spec-id capability))))

(defun capability-mount-key (name)
  "The key that sets the public mount of the capability NAME:
application.capability.<name>.mount (ADR 0003, \"Mount configuration\"). Its
environment variable is KONBINI_APPLICATION_CAPABILITY_<NAME>_MOUNT."
  (check-type name string)
  (concatenate 'string "application.capability." name ".mount"))

(defun administration-mount-key ()
  "CAPABILITY-MOUNT-KEY of the administration capability. The name is written out: one
made from the constant keyword can fail its type check in an executable (FL-OAS-04)."
  (capability-mount-key "admin"))

;;; The operator commands of a service (ADR 0014, "First administrator"; ADR
;;; 0005, "Operator command lock")

(alexandria:define-constant +application-command-names+
    '("serve" "migrate" "verify-db" "backup" "restore"
      "purge-unknown-subjects" "effective-config" "help" "version")
  :test #'equal
  :documentation "The names no command of a service may have: the application's own
commands, and the two words of its options --help and --version.")

(defstruct (command-option (:constructor %make-command-option) (:copier nil)
                           (:predicate command-option?))
  "One valued option of an operator command. See MAKE-COMMAND-OPTION."
  (id nil :read-only t :type keyword)
  (placeholder "" :read-only t :type string)
  (required? nil :read-only t :type boolean)
  (secret? nil :read-only t :type boolean))

(defun %one-line? (object)
  "True when OBJECT is a string that is not empty, of printable ASCII."
  (and (stringp object)
       (plusp (length object))
       (every (lambda (character) (<= 32 (char-code character) 126)) object)))

(defun make-command-option (&key id (placeholder "VALUE") required? secret?)
  "An option of an operator command, given as --NAME VALUE.

- ID: a keyword as a capability's (MAKE-CAPABILITY-SPEC): :LOGIN-NAME is the option
  --login-name, and the keyword argument the command's function gets its value as.
- PLACEHOLDER: the word that stands for the value in the help.
- REQUIRED?: a command line without the option is a usage error.
- SECRET?: the value is a secret reference, env:NAME or file:/absolute/path (ADR
  0009). Anything else is a usage error, so that a literal secret is refused before
  anything runs; the function gets the resolved secret as a
  KONBINI.LIB.CONFIG:SECRET-HANDLE.

Anything of another type is a TYPE-ERROR."
  (check-type id (satisfies %capability-id?))
  (check-type placeholder (satisfies %one-line?))
  (%make-command-option :id id :placeholder (copy-seq placeholder)
                        :required? (and required? t) :secret? (and secret? t)))

(defun command-option-name (option)
  "The name of OPTION, without its two hyphens."
  (check-type option command-option)
  (string-downcase (symbol-name (command-option-id option))))

(defstruct (operator-command (:constructor %make-operator-command) (:copier nil)
                             (:predicate operator-command?))
  "One operator command of a service. See MAKE-OPERATOR-COMMAND."
  (id nil :read-only t :type keyword)
  (options '() :read-only t :type list)
  (description "" :read-only t :type string)
  (writes? nil :read-only t :type boolean)
  (function #'identity :read-only t :type function))

(defun %option-list? (object)
  "True when OBJECT is a proper list of COMMAND-OPTIONs, no two of one id."
  (and (alexandria:proper-list-p object)
       (every #'command-option? object)
       (alexandria:setp object :key #'command-option-id)))

(defun make-operator-command (&key id (options '()) description writes? function)
  "An operator command of a service, for :COMMANDS of MAKE-SERVICE-SPEC, given on the
command line as its name and its options, with no service named.

- ID: a keyword as a capability's: :CREATE-ADMIN is the command create-admin.
- OPTIONS: a list of COMMAND-OPTIONs with different ids, in the help's order.
- DESCRIPTION: one line of printable ASCII, for the help.
- WRITES?: the command writes the service's database. The application then takes the
  database lock, without waiting, before anything is opened (ADR 0005). A command that
  only reads takes none and runs beside `serve`: its function is called inside a read
  transaction, a snapshot of the database, in which a statement that writes is a
  KONBINI.LIB.SQLITE:CONNECTION-MISUSE and the command fails with \"database_error\".
- FUNCTION: called as (apply FUNCTION SERVICE CONNECTION OPTIONS), where
  - SERVICE is the value the service's CONSTRUCTOR returned, given what `serve` gives
    it, and not started: it has its configuration, clock, random source and log
    function, and no pool. It is constructed whole, not its store alone;
  - CONNECTION is an open connection on the service's database, whose migration history
    is current. The application closes it;
  - OPTIONS is a property list from the ID of each option given to its value: a string
    that is not empty, or the SECRET-HANDLE of a SECRET? option.
  It answers :DONE; or (values :REFUSED REASON), when it wrote nothing, with REASON a
  fixed word that KONBINI.LIB.LOGGING:EVENT-CODE? takes, such as
  \"login_name_conflict\", never a value it was given and none of the application's own
  reasons (+COMMAND-REASONS+). It reports its result with the log function: an event is
  what a command prints. See RUN-OPERATOR-COMMAND! for what becomes of another answer
  and of an ERROR.

There is no transaction around the function of a command that writes. It must do its
work in one transaction of its own: a :REFUSED, or an ERROR, after a write that has
committed by itself leaves that write in the database. A function that commits and then
fails to report it (standard output is closed, an ERROR after the commit, a signal) is
reported as a failure though the write happened. So it logs its result right after the
commit, with nothing between the two, where it can.

Anything of another type is a TYPE-ERROR."
  (check-type id (satisfies %capability-id?))
  (check-type options (satisfies %option-list?))
  (check-type description (satisfies %one-line?))
  (check-type function function)
  (%make-operator-command :id id :options (copy-list options)
                          :description (copy-seq description)
                          :writes? (and writes? t) :function function))

(defun operator-command-name (command)
  "The name of COMMAND: its id's name, downcased."
  (check-type command operator-command)
  (string-downcase (symbol-name (operator-command-id command))))

(defun %operator-command-list? (object)
  "True when OBJECT is a proper list of OPERATOR-COMMANDs."
  (and (alexandria:proper-list-p object) (every #'operator-command? object)))

(alexandria:define-constant +reconciliation-operations+
    '(:list-tombstones :list-pending-deletions :readmit-account-deletion :record-tombstone
      :unknown-subjects)
  :test #'equal
  :documentation "The keys of :RECONCILIATION of MAKE-SERVICE-SPEC: the five operations of the
reconciliation port and no other (ADR 0002; ADR 0012, \"Tombstone authority and reconciliation\"), in
the order of ADR 0012.")

(defun %reconciliation-port? (object)
  "True when OBJECT is a property list of a function for each of +RECONCILIATION-OPERATIONS+, each
once, and of nothing else."
  (and (alexandria:proper-list-p object)
       (= (* 2 (length +reconciliation-operations+)) (length object))
       (every (lambda (key) (functionp (getf object key))) +reconciliation-operations+)))

(defstruct (service-spec (:constructor %make-service-spec) (:copier nil))
  "One compiled-in service of a profile. See MAKE-SERVICE-SPEC."
  (id nil :read-only t :type keyword)
  (required? nil :read-only t :type boolean)
  (default-enabled? t :read-only t :type boolean)
  (constructor #'identity :read-only t :type function)
  (capabilities '() :read-only t :type list)
  (authenticator nil :read-only t :type (or null function))
  (database? nil :read-only t :type boolean)
  (migration-registry nil :read-only t :type (or null function))
  (depends-on '() :read-only t :type list)
  (declarations '() :read-only t :type list)
  (rules '() :read-only t :type list)
  (stall-thresholds-seconds '() :read-only t :type list)
  (commands '() :read-only t :type list)
  (deletion-participant nil :read-only t :type (or null string))
  (deletion-purge nil :read-only t :type (or null function))
  (deletion-receipts nil :read-only t :type (or null function))
  (deletion-subjects nil :read-only t :type (or null function))
  (reconciliation '() :read-only t :type list)
  (after-reconciliation nil :read-only t :type (or null function)))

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

(defun %stall-threshold-list? (object)
  "True when OBJECT is a proper list of positive integers and of strings that have the dot
of a configuration key."
  (and (alexandria:proper-list-p object)
       (every (lambda (threshold)
                (or (typep threshold '(integer 1))
                    (and (stringp threshold) (find #\. threshold))))
              object)))

(defun %participant-identifier? (object)
  "True when OBJECT is a string of the grammar of a service name."
  (and (stringp object) (%service-name? object)))

(defun %capability-spec-list? (object)
  "True when OBJECT is a proper list of CAPABILITY-SPECs."
  (and (listp object)
       (nlet scan ((rest object))
         (cond ((null rest) t)
               ((and (consp rest) (capability-spec? (car rest))) (scan (cdr rest)))
               (t nil)))))

(defun make-service-spec (&key id required? (default-enabled? t) constructor capabilities
                            authenticator
                            database? migration-registry (depends-on '()) (declarations '()) (rules '())
                            (stall-thresholds-seconds '()) (commands '())
                            deletion-participant deletion-purge deletion-receipts
                            deletion-subjects (reconciliation '()) after-reconciliation)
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
                       :report-worker-event REPORT :wall-clock WALL-CLOCK
                       :random-octets RANDOM-OCTETS :log-event LOG-EVENT
                       :claims-open? CLAIMS-OPEN?
                       :deletion-participants IDENTIFIERS :purge-participant PORT)
  where
  - NAME is the service's name, SLICE its CONFIG-SLICE and G the process
    generation;
  - CLOCK is the application's clock: the function MAKE-APPLICATION was
    given, a function of no arguments returning monotonic milliseconds;
  - SETTINGS is a fresh property list (:RESTART-MAX N :RESTART-WINDOW-SECONDS N
    :CANCEL-WAIT-MS N :MAX-FREE-RECOVERIES N) of the configuration keys
    application.worker.restart-max, application.worker.restart-window-seconds
    and application.worker.cancel-wait-ms, for the service's supervisor, and
    application.worker.max-free-recoveries, for the policy of its leases;
  - JITTER is a function of no arguments returning a real number from 0
    up to but not including 1, for restart backoff;
  - REPORT is a function of three arguments, (EVENT WORKER-NAME CRITICAL?),
    safe to call from any thread, that reports a worker event of this
    service to the application. EVENT is :WORKER-FAILURE or :WORKER-TERMINAL
    (a worker that exhausted its restart budget, or stayed stalled for the
    cancel wait); WORKER-NAME is a string and CRITICAL? is true when the
    worker is readiness-critical. It calls REPORT-WORKER-EVENT! for this
    application and service, and returns no value.
    The reason a supervisor knows is carried into the log only when REPORT is
    called on the supervisor's thread, inside its ON-EVENT (passing REPORT as
    ON-EVENT does that). A report made later or from another thread carries
    none;
  - WALL-CLOCK is the application's wall clock, a function of no arguments
    returning Unix milliseconds, the one handler factories are given;
  - RANDOM-OCTETS is the application's function from a count, 1 to 4096, to
    that many octets from the system's random source. It can signal
    KONBINI.LIB.RANDOM:RANDOM-SOURCE-UNAVAILABLE;
  - LOG-EVENT is a function of one argument, a KONBINI.LIB.LOGGING event made
    with MAKE-EVENT, that writes it to the application's log with this
    service's name as the field \"service\", replacing any the event has. The
    line carries the log's time, not the event's. It returns no value. The
    service must never put revealed secret text in an event: only a secret
    handle is refused. An event whose code is one of the application's own
    (+APPLICATION-EVENT-CODES+) is an EVENT-CODE-RESERVED, and is not logged;
  - CLAIMS-OPEN? is the work-claim gate (ADR 0007, \"Drain and leased work\"), a function
    of no arguments, safe to call from any thread: true from the moment the application is
    :RUNNING until its shutdown begins, and false before, after, and for an operator
    command. A worker asks it before each claim, and before each further call that a claim
    makes outside its service, and starts none while it is false. A claim that passed it
    just before it closed is work in progress, which the drain waits for or fences;
  - IDENTIFIERS are the deletion participants of the profile, enabled or not, a fresh list
    of strings, ascending (PARTICIPANT-IDENTIFIERS), and PORT is the function by which a
    service's worker has one of them purged (MAKE-PARTICIPANT-PORT). Every service is given
    both; the one that coordinates deletions uses them (ADR 0001, ADR 0012).
  It returns the service value, on which the methods of the lifecycle
  protocol are defined, and has no side effect (ADR 0007, MAKE-SERVICE). It
  must accept other keyword arguments (&allow-other-keys): later work
  packages pass more.
- CAPABILITIES: a list of CAPABILITY-SPECs, the capabilities the service
  provides; the list is copied. The application mounts them (ADR 0003): at
  startup step 2 it validates the configured mounts and reads each manifest,
  and at step 6 it calls each operation's handler factory once, in
  construction order, as (funcall FACTORY SERVICE CONTEXT), where SERVICE is
  the value the constructor returned and CONTEXT is a property list that can
  grow, now:
    :URL-BUILDER  a function of a path below the capability's mount, or for an
                  operation of its administration group below the group, a string
                  that begins with \"/\", that answers the absolute path with
                  what it is below in front;
    :CURSOR-KEY   the KONBINI.LIB.HTTP:CURSOR-KEY of this start;
    :WALL-CLOCK   a function of no arguments returning Unix milliseconds, for
                  the issue time and the expiry of a cursor.
  A factory answers an OPERATION-STAGES
  (KONBINI.LIB.HTTP:MAKE-OPERATION-STAGES) whose handler is called as
  (funcall HANDLER CONTEXT REQUEST INPUT), with the ticket of its budget besides
  when the operation declares one, and with the private value of the session last
  when its stages were made with :PRIVATE-VALUE? (see AUTHENTICATOR), and answers a response as plain
  data, (STATUS HEADERS BODY) with a status from 200 to 399, or a refusal
  (KONBINI.LIB.HTTP:MAKE-REFUSAL or OUTCOME-REFUSAL), which the application
  answers as a Problem. A factory that signals an ERROR, or
  answers no operation stages, or some whose budget is not what the manifest
  declares, fails the start with \"routes_invalid\" against the service. The capabilities of a disabled service are not mounted, and
  their factories are never called.
- AUTHENTICATOR: NIL, or a function by which the service says that it
  authenticates for the whole application (ADR 0004: one service does). It is
  called once as (funcall AUTHENTICATOR SERVICE), with the value the constructor
  returned, right after that service has started, and answers the function
  that is asked about every request of an authenticated operation of every
  service, from any thread, as (funcall F CREDENTIALS). CREDENTIALS is a property list,
  now:
    :METHOD          the request's method, a keyword, so that it can hold a session
                     on a method other than GET and HEAD to its CSRF token;
    :AUTHORIZATION, :COOKIE, :X-CSRF-TOKEN
                     the headers of those names, a string or NIL, which no
                     handler is given;
    :REQUEST-ID      the request's identifier, for the context;
    :CLIENT-ADDRESS  the address the transport stage decided, or NIL.
  It answers (values :pass CONTEXT PRIVATE), CONTEXT a
  KONBINI.LIB.IDENTITY:REQUEST-CONTEXT and PRIVATE any value or NIL, or
  \(values :refuse REFUSAL) with the code unauthorized or forbidden. PRIVATE reaches
  only the handlers of this service's own operations whose stages ask for it
  (:PRIVATE-VALUE? of KONBINI.LIB.HTTP:MAKE-OPERATION-STAGES); one of another
  service that asks refuses the start (\"routes_invalid\"). The CONTEXT must have the
  request's identifier, and the REFUSAL its code alone: no issue, member, Allow
  or Retry-After. Any other answer is a failure of this service, 500. The application checks Origin itself, after this
  function. An ERROR it signals is answered 503 or 500 and reported against this
  service (see %ASK-SERVICE).
  Two enabled services that have one refuse the start (\"authenticators_invalid\");
  a function that signals, or answers no function, fails it
  (\"authenticator_failed\"). The service must be REQUIRED? (ADR 0007: it is \"a
  required lifecycle dependency of the application request edge\"): an optional one
  could be disabled, and is a SERVICE-SPEC-INVALID. A profile in which no enabled service has one denies
  every credential.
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
- STALL-THRESHOLDS-SECONDS: a list with one element for each worker the service
  declares: the number of seconds without a heartbeat after which that worker counts
  as stalled, a positive integer, or the name of the configuration key that holds
  it, a string. The key is a positive integer of whole seconds among the service's
  DECLARATIONS, which applies while the service is enabled (ADR 0009, for
  \"koseki.deletion.lease-seconds\"). The list is copied. The restart window must
  hold the threshold of every worker of the enabled services
  (ASSEMBLE-PROFILE-CONFIGURATION); the default is the empty list.
- COMMANDS: a list of OPERATOR-COMMANDs, the operator commands of the service besides
  those the application has for every database; the list is copied. The help of every
  build that compiles the service in lists them. The service needs a DATABASE? and a
  MIGRATION-REGISTRY. Their names are the profile's to judge (MAKE-PROFILE).
- DELETION-PARTICIPANT: NIL, or the stable identifier under which the service takes
  part in account deletion (ADR 0002, \"Deletion participants\"; ADR 0012), a string of
  the grammar of a service name, such as \"archives\". It is the domain's name and not the
  implementation's: Koseki stores it, so another implementation of the domain keeps it.
  Give one for a service that holds data of a subject; it then needs a DATABASE?, a
  MIGRATION-REGISTRY and the three functions that follow. The application takes the
  service's database lock while it is disabled too (PLAN-LOCK-NAMES).
- DELETION-PURGE, DELETION-RECEIPTS, DELETION-SUBJECTS: the participant's operations.
  Each is given an open connection on the service's database, whose migration history is
  current, on which no transaction is open, and which the application closes; and nothing
  else of the service, since a disabled one is not constructed (CALL-WITH-DELETION-OPENING):
    (funcall PURGE CONNECTION :subject SUBJECT :operation OPERATION) removes every row of
      SUBJECT and writes the receipt in one write transaction of its own, and answers the
      two values of KONBINI.LIB.DELETION:PURGE-SUBJECT!;
    (funcall RECEIPTS CONNECTION) answers every receipt, as
      KONBINI.LIB.DELETION:DELETION-RECEIPTS does;
    (funcall SUBJECTS CONNECTION) answers every subject that holds a row besides a receipt,
      as KONBINI.LIB.DELETION:DATA-SUBJECTS does.
- RECONCILIATION: the empty list, or the reconciliation port of the service that holds the
  tombstones (ADR 0012, \"Tombstone authority and reconciliation\"): a property list of exactly
  +RECONCILIATION-OPERATIONS+, each a function called as (funcall F SERVICE CONNECTION ...),
  where SERVICE is the value the CONSTRUCTOR returned, started or not, and CONNECTION an open
  connection on its database, whose history is current, with no transaction open, which the
  application closes:
    (funcall LIST-TOMBSTONES SERVICE CONNECTION) answers every (SUBJECT . OPERATION);
    (funcall LIST-PENDING-DELETIONS SERVICE CONNECTION) answers every deletion that is not
      completed as (SUBJECT OPERATION PARTICIPANT...), with the participants whose
      acknowledgement it records;
    (funcall READMIT-ACCOUNT-DELETION SERVICE CONNECTION :subject SUBJECT) answers :READMITTED,
      :ALREADY-DELETING or :NO-ACCOUNT;
    (funcall RECORD-TOMBSTONE SERVICE CONNECTION :subject SUBJECT :operation OPERATION), OPERATION
      NIL for a new one, answers :RECORDED, :ALREADY-RECORDED or :HAS-ACCOUNT, and the operation;
    (funcall UNKNOWN-SUBJECTS SERVICE CONNECTION SUBJECTS) answers those without an account and
      without a tombstone.
  Each that writes does it in one transaction of its own. The application runs the pass
  (RECONCILE-DELETIONS!) at a start, right after this service has started and before any other
  starts, and in `purge-unknown-subjects`. The service must be REQUIRED? and needs a DATABASE? and a
  MIGRATION-REGISTRY, and every other service of the profile must depend on it (MAKE-PROFILE).
- AFTER-RECONCILIATION: NIL, or a function that a start calls once as (funcall F SERVICE CONNECTION)
  when the pass went through, before any other service starts: for what the service looks at only when
  a deletion re-admitted by the pass is seen (ADR 0007). Its answer is not read, and an ERROR of it fails
  the start as one of the pass does. Only with RECONCILIATION.

Anything of another type is a TYPE-ERROR, a DEPENDS-ON that is not a list of
keywords included; an AUTHENTICATOR without REQUIRED? is a SERVICE-SPEC-INVALID
\(:OPTIONAL-AUTHENTICATOR), and so are COMMANDS without a database or a registry
\(:COMMANDS-WITHOUT-DATABASE), and a DELETION-PARTICIPANT without DELETION-PURGE,
DELETION-RECEIPTS or DELETION-SUBJECTS (:PARTICIPANT-WITHOUT-PURGE, -RECEIPTS and -SUBJECTS,
the first that is missing) or without a database or a registry
\(:PARTICIPANT-WITHOUT-DATABASE), a RECONCILIATION without REQUIRED? (:OPTIONAL-RECONCILIATION)
or without a database or a registry (:RECONCILIATION-WITHOUT-DATABASE), and an
AFTER-RECONCILIATION without one (:AFTER-RECONCILIATION-WITHOUT-PORT). The booleans are taken as generalized booleans."
  (check-type id (satisfies %service-id?))
  (check-type constructor function)
  (check-type capabilities (satisfies %capability-spec-list?))
  (check-type authenticator (or null function))
  (check-type migration-registry (or null function))
  (check-type depends-on (satisfies %keyword-list?))
  (check-type declarations list)
  (check-type rules list)
  (check-type stall-thresholds-seconds (satisfies %stall-threshold-list?))
  (check-type commands (satisfies %operator-command-list?))
  (check-type deletion-participant (or null (satisfies %participant-identifier?)))
  (check-type deletion-purge (or null function))
  (check-type deletion-receipts (or null function))
  (check-type deletion-subjects (or null function))
  (check-type reconciliation (or null (satisfies %reconciliation-port?)))
  (check-type after-reconciliation (or null function))
  (when (and authenticator (not required?))
    (error 'service-spec-invalid :reason :optional-authenticator :service id))
  (when (and commands (not (and database? migration-registry)))
    (error 'service-spec-invalid :reason :commands-without-database :service id))
  (when deletion-participant
    (let ((reason (cond ((not deletion-purge) :participant-without-purge)
                        ((not deletion-receipts) :participant-without-receipts)
                        ((not deletion-subjects) :participant-without-subjects)
                        ((not (and database? migration-registry))
                         :participant-without-database))))
      (when reason
        (error 'service-spec-invalid :reason reason :service id))))
  (let ((reason (cond ((and after-reconciliation (not reconciliation))
                       :after-reconciliation-without-port)
                      ((not reconciliation) nil)
                      ((not required?) :optional-reconciliation)
                      ((not (and database? migration-registry)) :reconciliation-without-database))))
    (when reason
      (error 'service-spec-invalid :reason reason :service id)))
  (%make-service-spec :id id
                      :required? (and required? t)
                      :default-enabled? (and default-enabled? t)
                      :constructor constructor
                      :capabilities (copy-list capabilities)
                      :authenticator authenticator
                      :database? (and database? t)
                      :migration-registry migration-registry
                      :depends-on (copy-list depends-on)
                      :declarations (copy-list declarations)
                      :rules (copy-list rules)
                      :stall-thresholds-seconds (copy-list stall-thresholds-seconds)
                      :commands (copy-list commands)
                      :deletion-participant (and deletion-participant
                                                 (copy-seq deletion-participant))
                      :deletion-purge deletion-purge
                      :deletion-receipts deletion-receipts
                      :deletion-subjects deletion-subjects
                      :reconciliation (copy-list reconciliation)
                      :after-reconciliation after-reconciliation))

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

(defun %duplicate-capability-service (services)
  "The first of SERVICES that has a capability whose id an earlier capability
has, in the same service or an earlier one, or NIL."
  (let ((seen (make-hash-table :test 'eq)))
    (find-if (lambda (spec)
               (some (lambda (capability)
                       (prog1 (gethash (capability-spec-id capability) seen)
                         (setf (gethash (capability-spec-id capability) seen) t)))
                     (service-spec-capabilities spec)))
             services)))

(defun %duplicate-command-service (services)
  "The first of SERVICES that has an operator command whose name an earlier command
has, in the same service or an earlier one, or NIL."
  (let ((seen (make-hash-table :test 'equal)))
    (find-if (lambda (spec)
               (some (lambda (command)
                       (prog1 (gethash (operator-command-name command) seen)
                         (setf (gethash (operator-command-name command) seen) t)))
                     (service-spec-commands spec)))
             services)))

(defun %duplicate-participant-service (services)
  "The first of SERVICES whose deletion participant identifier an earlier one has, or NIL."
  (let ((seen (make-hash-table :test 'equal)))
    (find-if (lambda (spec)
               (let ((identifier (service-spec-deletion-participant spec)))
                 (and identifier
                      (prog1 (gethash identifier seen)
                        (setf (gethash identifier seen) t)))))
             services)))

(defun %contributing? (spec)
  "True when a capability of SPEC, a SERVICE-SPEC, contributes a group to the
administration capability."
  (and (some #'capability-spec-administration (service-spec-capabilities spec)) t))

(defun %depends-on? (spec id by-id)
  "True when SPEC can reach the service ID through the dependencies in BY-ID, a table
from id to spec of every service of the profile."
  (let ((visited (make-hash-table :test 'eq)))
    (nlet walk ((stack (service-spec-depends-on spec)))
      (cond ((endp stack) nil)
            ((eq (car stack) id) t)
            ((gethash (car stack) visited) (walk (cdr stack)))
            (t (setf (gethash (car stack) visited) t)
               (walk (append (service-spec-depends-on (gethash (car stack) by-id))
                             (cdr stack))))))))

(defun %on-cycle? (spec by-id)
  "True when SPEC can reach itself, as %DEPENDS-ON? does."
  (%depends-on? spec (service-spec-id spec) by-id))

(defun %started-before-reconciliation (services by-id)
  "The first of SERVICES that could start before the one that has a reconciliation port, or NIL."
  (let ((reconciler (find-if #'service-spec-reconciliation services)))
    (and reconciler
         (find-if-not (lambda (spec)
                        (or (eq spec reconciler)
                            (%depends-on? spec (service-spec-id reconciler) by-id)))
                      services))))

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
      (fault :duplicate-capability (%duplicate-capability-service services))
      (fault :reserved-capability
             (find-if (lambda (spec)
                        (find +administration-capability+ (service-spec-capabilities spec)
                              :key #'capability-spec-id))
                      services))
      (fault :duplicate-command (%duplicate-command-service services))
      (fault :reserved-command
             (find-if (lambda (spec)
                        (intersection +application-command-names+
                                      (mapcar #'operator-command-name
                                              (service-spec-commands spec))
                                      :test #'string=))
                      services))
      (fault :duplicate-participant (%duplicate-participant-service services))
      (fault :duplicate-reconciliation
             (second (remove-if-not #'service-spec-reconciliation services)))
      (fault :started-before-reconciliation (%started-before-reconciliation services by-id))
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
  valid activation;
- two capabilities, in one service or two, have one id
  (:DUPLICATE-CAPABILITY, at the service of the second): a capability has one
  provider (ADR 0003, mount validation rule 9);
- a service has the capability :ADMIN (:RESERVED-CAPABILITY): the application
  provides it (ADR 0003, \"Administration namespace\"), and a service contributes
  an ADMINISTRATION-GROUP;
- two operator commands, in one service or two, have one name
  (:DUPLICATE-COMMAND, at the service of the second): a command line names no
  service (ADR 0014; MD-LIF-104);
- an operator command of a service has a name of the application's
  (:RESERVED-COMMAND, +APPLICATION-COMMAND-NAMES+);
- two services have one deletion participant identifier (:DUPLICATE-PARTICIPANT, at
  the second, with the identifier): it is what a deletion records an acknowledgement
  under (ADR 0012, \"Participants\");
- two services have a reconciliation port (:DUPLICATE-RECONCILIATION, at the second): one
  service holds the tombstones;
- a service does not depend, directly or through others, on the one that has the port
  (:STARTED-BEFORE-RECONCILIATION): it could start before the pass (ADR 0007, \"Koseki is
  always first\").

The reasons are tested in that order, each over the whole profile before
the next. A profile with no service is valid."
  (check-type id keyword)
  (check-type services (satisfies %service-spec-list?))
  (multiple-value-bind (reason service) (%profile-fault services)
    (when reason
      (error 'profile-invalid
             :reason reason :service service
             :participant (and (eq reason :duplicate-participant)
                               (service-spec-deletion-participant
                                (find service services :key #'service-spec-id))))))
  (%make-profile :id id :services (copy-list services)))

(defun profile-service (profile id)
  "The SERVICE-SPEC with ID in PROFILE, or NIL."
  (check-type profile profile)
  (find id (profile-services profile) :key #'service-spec-id :test #'eq))

(defun profile-participants (profile)
  "The services of PROFILE that are deletion participants (:DELETION-PARTICIPANT of
MAKE-SERVICE-SPEC), in profile order, enabled or not: ADR 0002, \"The composition shell
derives the deletion-participant port from the profile's compiled-in services\"."
  (check-type profile profile)
  (remove-if-not #'service-spec-deletion-participant (profile-services profile)))

(defun profile-reconciler (profile)
  "The one SERVICE-SPEC of PROFILE that has a reconciliation port (:RECONCILIATION of
MAKE-SERVICE-SPEC), or NIL."
  (check-type profile profile)
  (find-if #'service-spec-reconciliation (profile-services profile)))

(defun profile-commands (profile)
  "The operator commands of the services of PROFILE, in profile order, each as
\(SERVICE-SPEC . OPERATOR-COMMAND)."
  (check-type profile profile)
  (mappend (lambda (spec)
             (mapcar (lambda (command) (cons spec command)) (service-spec-commands spec)))
           (profile-services profile)))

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

(defun capability-declarations (spec)
  "The declarations of the capabilities of SPEC, a SERVICE-SPEC: for each, the
key CAPABILITY-MOUNT-KEY of its name, owned by the application (ADR 0009,
\"Ownership and applicability\": the application owns the public-mount inputs),
a string whose default is the capability's default mount. It applies while
SPEC's service is enabled: a disabled capability rejects its owned
configuration and is not mounted (ADR 0003, \"Disabled and absent
capabilities\"). The value is not checked here: startup step 2 validates it."
  (check-type spec service-spec)
  (let ((owner (service-spec-name spec)))
    (mapcar (lambda (capability)
              (make-declaration (capability-mount-key (capability-spec-name capability))
                                :owner "application" :type :string
                                :default (capability-spec-default-mount capability)
                                :applicable? (lambda (activation)
                                               (service-enabled? activation owner))))
            (service-spec-capabilities spec))))

(defun administration-declarations (profile)
  "The declaration of the mount key of the administration capability, in a list, like
those of CAPABILITY-DECLARATIONS; the empty list when no service of PROFILE
contributes a group. It applies while a service that does is enabled."
  (check-type profile profile)
  (let ((contributors (mapcar #'service-spec-name
                              (remove-if-not #'%contributing? (profile-services profile)))))
    (and contributors
         (list (make-declaration (administration-mount-key)
                                 :owner "application" :type :string
                                 :default +administration-default-mount+
                                 :applicable? (lambda (activation)
                                                (some (lambda (name)
                                                        (service-enabled? activation name))
                                                      contributors)))))))

(defun assemble-profile-configuration (profile &key reader resolver)
  "ASSEMBLE-APPLICATION-CONFIGURATION for PROFILE: its configured services,
with the DECLARATIONS and RULES of every service spec as the service
declarations and rules, and the mount key of every capability of the profile
(CAPABILITY-DECLARATIONS, ADMINISTRATION-DECLARATIONS). The restart window must hold
every stall threshold that the profile's enabled services declare, those a
configuration key holds included (ADR 0007; APPLICATION-RULES). READER and RESOLVER are
passed on. Signals what that function signals."
  (check-type profile profile)
  (let ((services (profile-services profile)))
    (assemble-application-configuration
     (profile-configured-services profile)
     :reader reader
     :resolver resolver
     :service-declarations (append (mappend #'service-spec-declarations services)
                                   (mappend #'capability-declarations services)
                                   (administration-declarations profile))
     :service-rules (mappend #'service-spec-rules services)
     :service-stall-thresholds
     (mappend (lambda (spec)
                (multiple-value-bind (keys seconds)
                    (partition #'stringp (service-spec-stall-thresholds-seconds spec))
                  (mapcar (lambda (threshold) (cons (service-spec-name spec) threshold))
                          (if seconds
                              (cons (reduce #'max seconds) keys)
                              keys))))
              services))))
