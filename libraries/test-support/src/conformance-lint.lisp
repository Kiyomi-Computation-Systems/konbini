(in-package #:konbini.lib.test-support)

(defstruct (service-conformance (:copier nil) (:predicate service-conformance?))
  "What the conformance lint knows of one service under services/. Immutable.
SERVICE is its name, \"akaibu\". SUITES-DEPENDED-ON is an alist from the name
of each /conformance system its /tests system depends on to the groups of
that suite, each group a cons (NAME . CASE-NAMES). SUITES-OF-CONSUMED-LIBRARIES
is an alist of the same shape for the /conformance system of each library the
service consumes. RUNS are the CONFORMANCE-RUNs that loading its /tests system
made, wherever they are. TEST-PACKAGE is the name the service's test package
must have, the /tests system's name in upper case with each slash a dot, such as
KONBINI.SERVICE.AKAIBU.TESTS, or NIL when the service has no /tests system."
  (service "" :read-only t :type string)
  (suites-depended-on '() :read-only t :type list)
  (suites-of-consumed-libraries '() :read-only t :type list)
  (runs '() :read-only t :type list)
  (test-package nil :read-only t :type (or null string)))

(defun %run-lint-finding (service rule subject message)
  "A LINT-FINDING of RULE about SUBJECT in the service SERVICE."
  (make-lint-finding :file (format nil "services/~A" service) :rule rule :subject subject
                     :message message))

(defun %distinct-pairs (pairs)
  "PAIRS, a list of conses, each once and in order."
  (let ((seen (make-hash-table :test 'equal)))
    (remove-if (lambda (pair)
                 (prog1 (gethash pair seen)
                   (setf (gethash pair seen) t)))
               pairs)))

(defun %run-pair (run)
  "The cons (GROUP . ADAPTER) of RUN, a CONFORMANCE-RUN."
  (cons (conformance-run-group run) (conformance-run-adapter run)))

(defun %genuine-of-suite? (run suite)
  "True when RUN, a CONFORMANCE-RUN, is a run of a group of SUITE, an entry of
a suite alist: a group of the run's name whose case names equal the run's, in
order."
  (some (lambda (group)
          (and (string= (car group) (conformance-run-group run))
               (equal (cdr group) (conformance-run-case-names run))))
        (cdr suite)))

(defun %lint-keyed (key finding)
  "The cons (KEY . FINDING)."
  (cons key finding))

(defun %fulfilled-pairs (service)
  "The conses (GROUP . ADAPTER) of the runs of SERVICE, a SERVICE-CONFORMANCE,
that count as assigned runs: genuine, in the service's test package and
labelled for the service."
  (let ((name (service-conformance-service service))
        (test-package (service-conformance-test-package service))
        (depended (service-conformance-suites-depended-on service)))
    (mapcar #'%run-pair
            (remove-if-not
             (lambda (run)
               (and test-package
                    (string= test-package (conformance-run-package-name run))
                    (string= name (conformance-run-service run))
                    (some (lambda (suite) (%genuine-of-suite? run suite)) depended)))
             (service-conformance-runs service)))))

(defun %service-lint-keyed-findings (service rows pending)
  "The findings about SERVICE, a SERVICE-CONFORMANCE, given ROWS, the
assignments of the service, and PENDING, its CONFORMANCE-PENDINGs, as conses
(KEY . FINDING): KEY is the list (RULE GROUP ADAPTER DETAIL) of strings that
orders them."
  (let* ((name (service-conformance-service service))
         (test-package (service-conformance-test-package service))
         (runs (service-conformance-runs service))
         (depended (service-conformance-suites-depended-on service))
         (consumed (service-conformance-suites-of-consumed-libraries service))
         (assigned (%distinct-pairs (mapcar (lambda (row)
                                              (cons (conformance-assignment-group row)
                                                    (conformance-assignment-adapter row)))
                                            rows)))
         (run-pairs (%distinct-pairs (mapcar #'%run-pair runs)))
         (covered (append (%fulfilled-pairs service)
                          (mapcar (lambda (entry)
                                    (cons (conformance-pending-group entry)
                                          (conformance-pending-adapter entry)))
                                  pending))))
    (labels ((genuine? (run)
               (some (lambda (suite) (%genuine-of-suite? run suite)) depended))
             (subject (pair) (format nil "~A/~A" (car pair) (cdr pair)))
             (where (run) (format nil "~A|~A" (conformance-run-package-name run)
                                  (conformance-run-service run)))
             (finding (rule pair detail message)
               (%lint-keyed (list (concatenate 'string "conformance-run/" rule)
                                  (car pair) (cdr pair) detail)
                            (%run-lint-finding name (concatenate 'string "conformance-run/" rule)
                                               (subject pair) message)))
             (per-run (rule predicate control)
               (mapcar (lambda (run)
                         (finding rule (%run-pair run) (where run)
                                  (format nil control (subject (%run-pair run))
                                          (conformance-run-package-name run)
                                          (conformance-run-service run))))
                       (remove-if-not predicate runs)))
             (suite-finding (rule suite message)
               (%lint-keyed (list (concatenate 'string "conformance-run/" rule) (car suite) "" "")
                            (%run-lint-finding name (concatenate 'string "conformance-run/" rule)
                                               (car suite) message)))
             (named-groups? (suite) (cdr suite)))
      (append
       (mapcar (lambda (pair)
                 (finding "missing" pair ""
                          (format nil "the assignment gives the service the run ~A, and its test ~
                                       package has no run of the suite's group for it"
                                  (subject pair))))
               (remove-if (lambda (pair) (member pair covered :test #'equal)) assigned))
       (mapcar (lambda (pair)
                 (finding "unassigned" pair ""
                          (format nil "the /tests system creates the run ~A, and the assignment ~
                                       does not give the service it"
                                  (subject pair))))
               (remove-if (lambda (pair) (member pair assigned :test #'equal)) run-pairs))
       (per-run "not-the-suites-group" (lambda (run) (not (genuine? run)))
                "the run ~A in ~A for ~A is not of a group of a suite the /tests system depends on")
       (mapcar (lambda (pair)
                 (finding "repeated" pair ""
                          (format nil "the run ~A is created more than once" (subject pair))))
               (remove-if-not (lambda (pair)
                                (< 1 (count pair runs :test #'equal :key #'%run-pair)))
                              run-pairs))
       (per-run "wrong-service" (lambda (run) (string/= name (conformance-run-service run)))
                "the run ~A in ~A is labelled for the service ~A")
       (per-run "wrong-package"
                (lambda (run) (not (equal test-package (conformance-run-package-name run))))
                "the run ~A is in the package ~A, not in the test package")
       (mapcar (lambda (suite)
                 (suite-finding "suite-not-run" suite
                                (format nil "the /tests system depends on ~A and creates no run ~
                                             of any of its groups"
                                        (car suite))))
               (remove-if-not (lambda (suite)
                                (and (named-groups? suite)
                                     (notany (lambda (run) (%genuine-of-suite? run suite)) runs)))
                              depended))
       (mapcar (lambda (suite)
                 (suite-finding "no-assignment" suite
                                (format nil "the service consumes a library whose suite is ~A, ~
                                             and the assignment gives the service no group of it"
                                        (car suite))))
               (remove-if-not
                (lambda (suite)
                  (and (named-groups? suite)
                       (notany (lambda (group)
                                 (some (lambda (pair) (string= (car group) (car pair))) assigned))
                               (cdr suite))))
                consumed))
       (%duplicate-group-findings name depended consumed)))))

(defun %duplicate-group-findings (name depended consumed)
  "The findings, as conses (KEY . FINDING), of the service NAME for each group
name that two different suites among DEPENDED and CONSUMED share."
  (let ((owners (make-hash-table :test 'equal))
        (seen (make-hash-table :test 'equal)))
    (dolist (suite (append depended consumed))
      (unless (gethash (car suite) seen)
        (setf (gethash (car suite) seen) t)
        (dolist (group (cdr suite))
          (push (car suite) (gethash (car group) owners)))))
    (let ((shared (remove-if-not (lambda (group) (< 1 (length (gethash group owners))))
                                 (alexandria:hash-table-keys owners))))
      (mapcar (lambda (group)
                (%lint-keyed (list "conformance-suite/duplicate-group" group "" "")
                             (%run-lint-finding
                              name "conformance-suite/duplicate-group" group
                              (format nil "the suites ~{~A~^ and ~} both have a group of this name"
                                      (sort (copy-list (gethash group owners)) #'string<)))))
              shared))))

(defun %lint-key< (left right)
  "True when LEFT, a list of strings, sorts before RIGHT, the same length."
  (cond ((endp left) nil)
        ((string< (first left) (first right)) t)
        ((string= (first left) (first right)) (%lint-key< (rest left) (rest right)))
        (t nil)))

(defun %pending-findings (entries assignments services)
  "The findings on ENTRIES, CONFORMANCE-PENDINGs, against ASSIGNMENTS and
SERVICES, in order of service, rule, group and adapter."
  (let ((assigned (make-hash-table :test 'equal))
        (fulfilled (make-hash-table :test 'equal)))
    (dolist (row assignments)
      (setf (gethash (list (conformance-assignment-service row) (conformance-assignment-group row)
                           (conformance-assignment-adapter row))
                     assigned)
            t))
    (dolist (service services)
      (setf (gethash (service-conformance-service service) fulfilled)
            (%fulfilled-pairs service)))
    (flet ((entry-findings (entry)
             (let ((service (conformance-pending-service entry))
                   (group (conformance-pending-group entry))
                   (adapter (conformance-pending-adapter entry)))
               (flet ((finding (rule message)
                        (%lint-keyed
                         (list service rule group adapter)
                         (make-lint-finding
                          :file +conformance-pending-path+ :line (conformance-pending-line entry)
                          :rule rule :subject (format nil "~A/~A/~A" service group adapter)
                          :message (format nil "~A/~A/~A, pending for ~A: ~A" service group adapter
                                           (conformance-pending-work-package entry) message)))))
                 (multiple-value-bind (pairs service?) (gethash service fulfilled)
                   (append
                    (and (not (gethash (list service group adapter) assigned))
                         (list (finding "conformance-pending/unassigned"
                                        "the assignment does not give the service this run")))
                    (and (not service?)
                         (list (finding "conformance-pending/no-service"
                                        "no system under services/ is of this service")))
                    (and (member (cons group adapter) pairs :test #'equal)
                         (list (finding "conformance-pending/stale"
                                        "the run exists, so remove this line")))))))))
      (mapcar #'cdr (stable-sort (mappend #'entry-findings entries) #'%lint-key< :key #'car)))))

(defun conformance-lint-findings (assignments services &key (pending nil pending-given?))
  "The findings of the conformance lint (ADR 0002, \"Conformance checks\",
bullets 2 and 4; ADR 0018, AC 7), a fresh list of LINT-FINDINGs, on
ASSIGNMENTS, the CONFORMANCE-ASSIGNMENTs of READ-CONFORMANCE-GROUPS, and
SERVICES, a list of SERVICE-CONFORMANCEs, one for each service under
services/. PENDING is the text of the list of pending runs
(+CONFORMANCE-PENDING-PATH+), or NIL when the file is absent; when it is not
given the list is empty. It is pure and changes no argument. Each service is
judged alone and each rule independently of the others. A run is genuine when
its group is a group of a suite the service's /tests system depends on, with
the same case names in the same order.

- conformance-run/missing: a group and adapter that the assignment gives the
  service and that has no genuine run in the service's test package labelled
  for the service, unless the list of pending runs names it;
- conformance-run/unassigned: a run whose group and adapter the assignment
  does not give the service, whether its group or only its adapter label is
  wrong;
- conformance-run/not-the-suites-group: a run that is not genuine, such as one
  of a group of the suite's name that its own code made, with or without the
  dependency;
- conformance-run/repeated: more than one run of a group and adapter;
- conformance-run/wrong-service: a run labelled for another service;
- conformance-run/wrong-package: a run in another package than the test
  package;
- conformance-run/suite-not-run: the /tests system depends on a suite and
  creates no genuine run of any group of it; a suite with no groups is never
  not run;
- conformance-run/no-assignment: the service consumes a library with a
  /conformance system and the assignment has no row for the service that
  names a group of that suite; a row of another service does not count;
- conformance-suite/duplicate-group: two suites among those the service depends
  on or consumes have a group of one name.

A pending run silences conformance-run/missing for its service, group and
adapter, and no other rule. The list itself gives these findings, besides those
on its form (READ-CONFORMANCE-PENDING):

- conformance-pending/absent: the file is absent;
- conformance-pending/unassigned: a line whose service, group and adapter are
  no row of the assignment;
- conformance-pending/no-service: a line for a service that is not among
  SERVICES;
- conformance-pending/stale: a line whose run exists, as conformance-run/missing
  would count it.

The findings on the services come first, in a fixed order: by service, then
rule, then group (the suite for suite-not-run and no-assignment), then adapter.
Those on the form of the list follow by line, then those on its lines by
service, rule, group and adapter.

Limits. A service that consumes a library with a suite and runs none of its
groups cannot say so: ADR 0002's alternative, that the assignment records that
the service runs none of the groups, has no form in the assignment's file, so
such a service needs a row. A suite's CONFORMANCE-GROUPS is its own word and is
checked against nothing. \"Every test of a run is defined\" is met by one
Parachute test for each run, whose case names equal the group's: the lint does
not look inside the test. A service of ASSIGNMENTS that is not among SERVICES
is no finding: in Phase 2 no service exists yet, and the assignment names all
four."
  (check-type assignments list)
  (check-type services list)
  (check-type pending (or null string))
  (multiple-value-bind (entries form-findings)
      (cond (pending (read-conformance-pending +conformance-pending-path+ pending))
            (pending-given?
             (values '()
                     (list (make-lint-finding
                            :file +conformance-pending-path+ :rule "conformance-pending/absent"
                            :message "the conformance lint reads this file, and it is absent"))))
            (t (values '() '())))
    (let ((keyed (mappend
                  (lambda (service)
                    (let ((name (service-conformance-service service)))
                      (mapcar (lambda (entry) (cons (cons name (car entry)) (cdr entry)))
                              (%service-lint-keyed-findings
                               service
                               (remove-if-not (lambda (row)
                                                (string= name (conformance-assignment-service row)))
                                              assignments)
                               (remove-if-not (lambda (entry)
                                                (string= name (conformance-pending-service entry)))
                                              entries)))))
                  services)))
      (append (mapcar #'cdr (stable-sort (copy-list keyed) #'%lint-key< :key #'car))
              form-findings
              (%pending-findings entries assignments services)))))

;;; The shell: the facts of the services under services/

(defstruct (lint-service-plan (:copier nil))
  "What the systems of one service under services/ say, before any is loaded:
its SERVICE name, its TESTS system's name or NIL, the /conformance systems
that system DEPENDS-ON, and the /conformance systems of the CONSUMED
libraries, each a list of names."
  (service "" :read-only t :type string)
  (tests nil :read-only t :type (or null string))
  (depends-on '() :read-only t :type list)
  (consumed '() :read-only t :type list))

(defun %sorted-names (names)
  "NAMES, a list of strings, each once and sorted, in a fresh list."
  (sort (remove-duplicates (copy-list names) :test #'string=) #'string<))

(defun %lint-service-plans (facts root)
  "A LINT-SERVICE-PLAN for each service whose systems FACTS, a list of
SYSTEM-FACTs, define in a file below services/ of ROOT, a truename, sorted by
service. A system named for a service that a file elsewhere defines is not
judged: the layout check reports it. A service consumes a library when its
primary system or its /http system depends on the library's primary system
(%SERVICE-CONSUMES?). It is pure."
  (let* ((table (%dependencies-by-name facts))
         (names (mapcar #'system-fact-name facts))
         (services (merge-pathnames "services/" root))
         (prefix "konbini.service."))
    (flet ((library-suites (library)
             (remove-if-not (lambda (name)
                              (multiple-value-bind (kind primary) (system-family name)
                                (and (eq kind :library) (string= primary library)
                                     (%conformance-system? name))))
                            names)))
      (mapcar
       (lambda (primary)
         (let* ((tests (concatenate 'string primary "/tests"))
                (tests? (member tests names :test #'string=))
                (libraries (remove-if-not
                            (lambda (dependency)
                              (eq :library (system-family dependency)))
                            (append (gethash primary table)
                                    (gethash (concatenate 'string primary "/http") table)))))
           (make-lint-service-plan
            :service (subseq primary (length prefix))
            :tests (and tests? tests)
            :depends-on (%sorted-names (remove-if-not #'%conformance-system?
                                                      (gethash tests table)))
            :consumed (%sorted-names
                       (mappend #'library-suites
                                (%sorted-names (mapcar (lambda (dependency)
                                                         (nth-value 1 (system-family dependency)))
                                                       libraries)))))))
       (%sorted-names
        (mapcar (lambda (fact) (nth-value 1 (system-family (system-fact-name fact))))
                (remove-if-not (lambda (fact)
                                 (and (eq :service (system-family (system-fact-name fact)))
                                      (uiop:subpathp (system-fact-file fact) services)))
                               facts)))))))

;;; The shell: the fresh process

(defun %conformance-probe-command (tooling output tests suites definition-files)
  "The command line that runs scripts/conformance-probe.lisp of the repository
at TOOLING on the system TESTS (a name, or \"-\" for none) and the /conformance
systems SUITES, writing to OUTPUT, after it loads DEFINITION-FILES."
  (append (list (uiop:native-namestring (merge-pathnames "scripts/sbcl-sealed.sh" tooling))
                "--non-interactive"
                "--load" (uiop:native-namestring
                          (merge-pathnames "scripts/conformance-probe.lisp" tooling))
                "--end-toplevel-options" (uiop:native-namestring output) tests)
          suites
          (and definition-files
               (cons "--" (mapcar #'uiop:native-namestring definition-files)))))

(defun %probe-conformance-plist (plist)
  "The three values of PLIST, what the probe wrote: the suites as a list of
lists (SYSTEM (GROUP-NAME CASE-NAME ...) ...), the invalid suites as lists
(SYSTEM REASON), and the runs as CONFORMANCE-RUNs."
  (ematch plist
    ((list :suites (and suites (type list)) :invalid (and invalid (type list))
           :runs (and runs (type list)))
     (values (mapcar (lambda (suite)
                       (ematch suite
                         ((cons (and system (type string)) groups)
                          (cons system (mapcar #'probe-strings groups)))))
                     suites)
             (mapcar #'probe-strings invalid)
             (mapcar (lambda (run)
                       (ematch run
                         ((list (and service (type string)) (and group (type string))
                                (and adapter (type string)) (and package (type string))
                                (and cases (type list)))
                          (make-conformance-run :service service :group group :adapter adapter
                                                :package-name package
                                                :case-names (probe-strings cases)))))
                     runs)))))

(defun %probe-failure-reason (status time-limit)
  "Why a probe gave no plist: STATUS is its exit status, or NIL when it was
killed after TIME-LIMIT seconds."
  (cond ((null status)
         (format nil "killed when it passed its time limit of ~D seconds" time-limit))
        ((zerop status) "it exited 0 but wrote no plist")
        (t (format nil "status ~D" status))))

(defun %observe-conformance! (tooling name tests suites definition-files)
  "Start a fresh sealed SBCL that loads TESTS, the /tests system of the service
NAME or NIL, and the /conformance systems SUITES, as scripts/
conformance-probe.lisp describes, with the scripts of the repository at TOOLING.
Return its plist, or NIL after printing to *ERROR-OUTPUT* what it printed
when it did not succeed or was killed at +PROBE-TIME-LIMIT+ seconds."
  (uiop:with-temporary-file (:pathname output)
    (uiop:with-temporary-file (:pathname errors)
      (uiop:with-temporary-file (:pathname printed)
        (let* ((process (uiop:launch-program
                         (%conformance-probe-command tooling output (or tests "-") suites
                                                     definition-files)
                         :input nil
                         :output printed :if-output-exists :supersede
                         :error-output errors :if-error-output-exists :supersede))
               (status (wait-or-kill! process +probe-time-limit+))
               (plist (and status (zerop status) (read-probe-output output))))
          (cond (plist plist)
                (t (format *error-output* "~&conformance-probe: services/~A: ~A~%" name
                           (%probe-failure-reason status +probe-time-limit+))
                   (pass-on-probe-file! "its standard output" printed "conformance-probe")
                   (pass-on-probe-file! "its standard error" errors "conformance-probe")
                   nil)))))))

(defun %invalid-suite-finding (service entry)
  "A LINT-FINDING in the service SERVICE for ENTRY, a list (SYSTEM REASON) that
the probe wrote: the suite SYSTEM does not name its groups."
  (ematch entry
    ((list system reason)
     (%run-lint-finding service "conformance-suite/invalid" system
                        (format nil "the suite ~A does not name its groups: ~A" system reason)))))

(defun %test-package-name (tests)
  "The name of the test package of the /tests system TESTS: its name in upper
case with each slash a dot, or NIL when TESTS is NIL."
  (and tests (substitute #\. #\/ (string-upcase tests))))

(defun %service-conformance-and-findings! (plan tooling definition-files)
  "Two values for PLAN, a LINT-SERVICE-PLAN: its SERVICE-CONFORMANCE, and the
findings about its suites that are invalid; or NIL when the probe failed."
  (let ((suites (%sorted-names (append (lint-service-plan-depends-on plan)
                                       (lint-service-plan-consumed plan))))
        (service (lint-service-plan-service plan))
        (tests (lint-service-plan-tests plan)))
    (if (and (null suites) (null tests))
        (values (make-service-conformance :service service) '())
        (let ((plist (%observe-conformance! tooling service tests suites definition-files)))
          (and plist
               (multiple-value-bind (groups invalid runs) (%probe-conformance-plist plist)
                 (flet ((suites-with-groups (names)
                          (mapcar (lambda (name)
                                    (cons name (cdr (assoc name groups :test #'string=))))
                                  names)))
                   (values (make-service-conformance
                            :service service
                            :suites-depended-on (suites-with-groups
                                                 (lint-service-plan-depends-on plan))
                            :suites-of-consumed-libraries (suites-with-groups
                                                           (lint-service-plan-consumed plan))
                            :runs runs
                            :test-package (%test-package-name tests))
                           (mapcar (lambda (entry) (%invalid-suite-finding service entry))
                                   invalid)))))))))

(defun conformance-lint-command! (root &key tooling)
  "Run the conformance lint (ADR 0002, \"Conformance checks\", bullets 2 and 4)
on the services under services/ of ROOT, a directory pathname, and return the
process exit status: 0 when there is no finding; otherwise 1, after printing
each finding, one line each, to *ERROR-OUTPUT*.

For each service whose systems a definition file below services/ of ROOT
defines, it reads the systems' dependencies (SYSTEM-FACTS, as the boundary
checks do) and starts a fresh sealed SBCL, as OBSERVE-LOAD! does, running
scripts/conformance-probe.lisp. That process loads each /conformance system
concerned, which the service's /tests system depends on or a library the
service consumes has, and asks its groups with their case names (SUITE-GROUPS);
loads the service's /tests system; and reports every run that load added, in
whatever package (CONFORMANCE-RUN-RECORDS). A system defined elsewhere than
under services/ is not judged, and neither are library tests, fixtures or fake
providers. The assignment is the file at +CONFORMANCE-GROUPS-PATH+ under ROOT;
the findings on its form (READ-CONFORMANCE-GROUPS) are printed and fail the
command, and so does an absent file when a service is judged. The list of
pending runs is the file at +CONFORMANCE-PENDING-PATH+ under ROOT; it is read
and judged whether or not there is a service, and an absent one fails the
command. When the lint passes with pending runs, the line it prints says how
many.

TOOLING is the repository whose scripts run the process: ROOT by default. A
ROOT that is a fixture tree gives the repository as TOOLING, and its
definition files are then passed to the process, which would not find them in
the source registry.

With no service to judge and no finding on the pending list it prints
\"conformance lint: no service to judge\", as it does on the repository in
Phase 2. A probe that fails or a suite that does not name its groups is a
failure too.

Limits: see CONFORMANCE-LINT-FINDINGS. The lint judges the runs of the /tests
system's load, so a run made by a function that a test calls when it runs is
not seen; and a service with a consuming library and no row needs one, since
the assignment's file cannot say that a service runs none of a suite."
  (check-type root pathname)
  (check-type tooling (or null pathname))
  (let* ((root (uiop:truenamize root))
         (tooling (if tooling (uiop:truenamize tooling) root))
         (facts (system-facts root))
         (plans (%lint-service-plans facts root))
         (definition-files (and (not (equal root tooling)) (definition-files root)))
         (groups-file (probe-file (merge-pathnames +conformance-groups-path+ root)))
         (pending-file (probe-file (merge-pathnames +conformance-pending-path+ root)))
         (pending (and pending-file (uiop:read-file-string pending-file))))
    (labels ((report (findings)
               (dolist (finding findings)
                 (format *error-output* "~&~A~%" (lint-finding-text finding))))
             (fail-with (findings)
               (report findings)
               (format *error-output* "~&conformance lint: ~D finding~:P~%" (length findings))
               1))
      (cond
        ((null plans)
         (let ((findings (conformance-lint-findings
                          (if groups-file
                              (values (read-conformance-groups
                                       +conformance-groups-path+
                                       (uiop:read-file-string groups-file)))
                              '())
                          '() :pending pending)))
           (cond (findings (fail-with findings))
                 (t (format t "~&conformance lint: no service to judge~%")
                    0))))
        ((null groups-file)
         (format *error-output* "~&conformance lint: ~A is absent under ~A~%"
                 +conformance-groups-path+ root)
         1)
        (t
         (multiple-value-bind (assignments form-findings)
             (read-conformance-groups +conformance-groups-path+
                                      (uiop:read-file-string groups-file))
           (let ((results (mapcar (lambda (plan)
                                    (multiple-value-list
                                     (%service-conformance-and-findings! plan tooling
                                                                         definition-files)))
                                  plans)))
             (cond
               ((some (lambda (result) (null (first result))) results)
                (report form-findings)
                (format *error-output* "~&conformance lint: a probe failed~%")
                1)
               (t
                (let ((findings (append form-findings
                                        (mappend #'second results)
                                        (conformance-lint-findings
                                         assignments (mapcar #'first results)
                                         :pending pending))))
                  (cond (findings (fail-with findings))
                        (t (format t "~&conformance lint: no finding in ~D service~:P~
                                      ~[~:;, ~:*~D run~:P pending~]~%"
                                   (length plans)
                                   (length (read-conformance-pending +conformance-pending-path+
                                                                     pending)))
                           0))))))))))))
