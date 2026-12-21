;;;; The boundary checks behind `make check-boundaries` (ADR 0002,
;;;; "Enforcement and verification"; ADR 0001, "Enforcement and
;;;; verification"). This file holds the facts and the pure decisions over
;;;; them. boundary-probe.lisp reads the facts from ASDF and from fresh
;;;; sealed SBCL processes.

(in-package #:konbini.lib.test-support)

(defstruct (system-fact (:copier nil))
  "What ASDF says of one project system: its NAME, the definition FILE that
defines it, the names of the systems it DEPENDS-ON directly (build-time
dependencies included), and the pathname of every source file among its
components, COMPONENT-FILES."
  (name "" :read-only t :type string)
  (file nil :read-only t :type pathname)
  (depends-on '() :read-only t :type list)
  (component-files '() :read-only t :type list))

(defstruct (package-fact (:copier nil))
  "A package that loading one system created: its NAME, the names of the
packages it USES, the names of the home packages of the symbols it imports
(IMPORTS-FROM), and the names of the home packages of the symbols it exports
(EXPORTS-FROM). Each list holds a name once. COMMON-LISP is listed like any
other package."
  (name "" :read-only t :type string)
  (uses '() :read-only t :type list)
  (imports-from '() :read-only t :type list)
  (exports-from '() :read-only t :type list))

(defstruct (load-observation (:copier nil))
  "What a fresh sealed SBCL saw when it loaded the dependencies of SYSTEM,
took a snapshot, and then loaded SYSTEM itself (MODE :LOAD) or loaded it and
ran its test operation (MODE :TEST).

STATUS is the exit status of that process, 0 when the load or the tests
succeeded. LOADED-SYSTEMS names every project system loaded in the process
afterwards, SYSTEM included. PACKAGES is a PACKAGE-FACT for each package the
step after the snapshot created. THREADS names each thread that step left
running, DESCRIPTORS describes each file descriptor it left open, and
CHANGED-GLOBALS names, as \"PACKAGE::SYMBOL\", each global variable of a
project package that existed at the snapshot and whose value or contents
the step changed."
  (system "" :read-only t :type string)
  (mode :load :read-only t :type (member :load :test))
  (status 0 :read-only t :type integer)
  (loaded-systems '() :read-only t :type list)
  (packages '() :read-only t :type list)
  (threads '() :read-only t :type list)
  (descriptors '() :read-only t :type list)
  (changed-globals '() :read-only t :type list))

(defstruct (boundary-finding (:copier nil))
  "One broken boundary rule: the RULE, a keyword; the SUBJECT, the name of
the system or definition file that broke it; and the DETAIL, a string that
says what was found."
  (rule nil :read-only t :type keyword)
  (subject "" :read-only t :type string)
  (detail "" :read-only t :type string))

(defun %boundary-finding (rule subject detail)
  "A BOUNDARY-FINDING of RULE about SUBJECT, with DETAIL."
  (make-boundary-finding :rule rule :subject subject :detail detail))

(defun %word? (text)
  "True when TEXT is one or more lowercase ASCII letters, digits and
hyphens."
  (and (plusp (length text))
       (every (lambda (char)
                (or (char<= #\a char #\z) (char<= #\0 char #\9) (char= char #\-)))
              text)))

(defun %split-system-name (name)
  "NAME split at its first slash: the primary system name and the facet,
or NIL when there is no slash."
  (let ((slash (position #\/ name)))
    (if slash
        (values (subseq name 0 slash) (subseq name (1+ slash)))
        (values name nil))))

(defun %owner-of-primary (primary)
  "The owner kind of the primary system name PRIMARY, or NIL when it is
outside the naming grammar."
  (flet ((prefixed-word? (prefix)
           (and (> (length primary) (length prefix))
                (string= prefix primary :end2 (length prefix))
                (%word? (subseq primary (length prefix))))))
    (cond ((string= primary "konbini.product") :product)
          ((string= primary "konbini.app") :application)
          ((prefixed-word? "konbini.service.") :service)
          ((prefixed-word? "konbini.lib.") :library))))

(defun system-family (name)
  "The family of the project system NAME, as three values: the kind of its
owner, one of :PRODUCT, :APPLICATION, :SERVICE and :LIBRARY, or NIL when
NAME is not in the naming grammar of ADR 0002; the name of its primary
system; and its facet, the text after the slash, or NIL."
  (check-type name string)
  (multiple-value-bind (primary facet) (%split-system-name name)
    (values (%owner-of-primary primary) primary facet)))

(defun %package-owner (package-name)
  "The owner of the package named PACKAGE-NAME, found by its name prefix, as
two values: the owner kind and the lowercase primary system name, or NIL
and NIL when no project owner's name is a prefix."
  (let ((name (string-downcase package-name)))
    (flet ((below? (prefix)
             (and (>= (length name) (length prefix))
                  (string= prefix name :end2 (length prefix))
                  (or (= (length name) (length prefix))
                      (char= (char name (length prefix)) #\.))))
           (word-owner (prefix kind)
             (when (and (> (length name) (length prefix))
                        (string= prefix name :end2 (length prefix)))
               (let* ((end (or (position #\. name :start (length prefix)) (length name)))
                      (word (subseq name (length prefix) end)))
                 (when (%word? word)
                   (values kind (subseq name 0 end)))))))
      (cond ((below? "konbini.app") (values :application "konbini.app"))
            ((below? "konbini.product") (values :product "konbini.product"))
            (t (multiple-value-bind (kind primary) (word-owner "konbini.service." :service)
                 (if kind
                     (values kind primary)
                     (word-owner "konbini.lib." :library))))))))

(defun %belongs-to? (package-name primary)
  "True when the package named PACKAGE-NAME is PRIMARY or below it, with the
names compared without regard to case."
  (let ((length (length primary)))
    (and (>= (length package-name) length)
         (string-equal primary package-name :end2 length)
         (or (= (length package-name) length)
             (char= (char package-name length) #\.)))))

(defun %directory-of (file)
  "The directory that holds FILE, as a pathname."
  (make-pathname :name nil :type nil :version nil :defaults file))

(defun %directory-below (root &rest parts)
  "The directory ROOT/PARTS..., where each of PARTS is a directory name."
  (make-pathname :directory (append (pathname-directory root) parts)
                 :name nil :type nil :version nil :defaults root))

(defun %same-path? (a b)
  "True when the pathnames A and B print the same."
  (string= (namestring a) (namestring b)))

(defun %konbini-fact? (fact)
  "True when the system of FACT has a name that starts with konbini."
  (let ((name (system-fact-name fact)))
    (and (> (length name) 8) (string= "konbini." name :end2 8))))

(defun %primary-fact? (fact)
  "True when the system of FACT is a primary system, a name without a slash."
  (not (find #\/ (system-fact-name fact))))

(defun %implied-location (kind primary root)
  "Where the definition file of the primary system PRIMARY of owner KIND
must be: a file for the product, a directory for every other kind, or NIL
for a name outside the grammar."
  (case kind
    (:product (make-pathname :name "konbini.product" :type "asd" :version nil
                             :defaults (%directory-below root)))
    (:application (%directory-below root "apps" "konbini"))
    (:service (%directory-below root "services" (subseq primary (length "konbini.service."))))
    (:library (%directory-below root "libraries" (subseq primary (length "konbini.lib."))))))

(defun %placed? (fact root)
  "True when the primary system of FACT has its definition file where its
name implies."
  (multiple-value-bind (kind primary) (system-family (system-fact-name fact))
    (let ((location (%implied-location kind primary root))
          (file (system-fact-file fact)))
      (and location
           (if (eq kind :product)
               (%same-path? file location)
               (%same-path? (%directory-of file) location))))))

(defun %asd-basename-findings (facts definition-files)
  "The :ASD-BASENAME findings of DEFINITION-FILES given FACTS."
  (let ((defined (make-hash-table :test 'equal)))
    (dolist (fact facts)
      (when (%primary-fact? fact)
        (setf (gethash (cons (namestring (system-fact-file fact)) (system-fact-name fact))
                       defined)
              t)))
    (mappend (lambda (file)
               (unless (gethash (cons (namestring file) (or (pathname-name file) ""))
                                defined)
                 (list (%boundary-finding :asd-basename (namestring file)
                                 "defines no primary system named like the file"))))
             definition-files)))

(defun %secondary-file-findings (facts)
  "The :SECONDARY-FILE findings of FACTS."
  (mappend (lambda (fact)
             (let ((primary (%split-system-name (system-fact-name fact))))
               (unless (equal primary (pathname-name (system-fact-file fact)))
                 (list (%boundary-finding :secondary-file (system-fact-name fact)
                                 (format nil "defined in ~A, not in ~A.asd"
                                         (namestring (system-fact-file fact)) primary))))))
           facts))

(defun %owner-directory-findings (facts root)
  "The :OWNER-DIRECTORY findings of the primary systems among FACTS."
  (let* ((primaries (remove-if-not #'%primary-fact? facts))
         (owner-directories
           (mappend (lambda (fact)
                      (multiple-value-bind (kind primary) (system-family (system-fact-name fact))
                        (when (and kind (not (eq kind :product)) (%placed? fact root))
                          (list (%implied-location kind primary root)))))
                    primaries)))
    (mappend
     (lambda (fact)
       (multiple-value-bind (kind primary) (system-family (system-fact-name fact))
         (unless (or (%placed? fact root)
                     (and kind
                          (some (lambda (owner-directory)
                                  (uiop:subpathp (system-fact-file fact)
                                                 (%directory-below owner-directory
                                                                   "tests" "fixtures")))
                                owner-directories)))
           (list (%boundary-finding :owner-directory (system-fact-name fact)
                           (format nil "defined in ~A, not where ~A implies"
                                   (namestring (system-fact-file fact)) primary))))))
     primaries)))

(defun %component-escape-findings (facts)
  "The :COMPONENT-ESCAPE findings of FACTS."
  (mappend (lambda (fact)
             (let ((directory (%directory-of (system-fact-file fact))))
               (mappend (lambda (component)
                          (unless (uiop:subpathp component directory)
                            (list (%boundary-finding :component-escape (system-fact-name fact)
                                            (format nil "component ~A is outside ~A"
                                                    (namestring component)
                                                    (namestring directory))))))
                        (system-fact-component-files fact))))
           facts))

(defun %component-in-another-owner-findings (facts)
  "The :COMPONENT-IN-ANOTHER-OWNER findings of FACTS: a component of a
system that lies under the directory of the definition file of another
primary system, where that directory is below the system's own. A fixture
nested below an owner's directory is the case: the owner's
:COMPONENT-ESCAPE rule cannot see that it took a fixture's file."
  (let ((owners (mapcar (lambda (fact)
                          (cons (system-fact-name fact) (%directory-of (system-fact-file fact))))
                        (remove-if-not #'%primary-fact? facts))))
    (mappend
     (lambda (fact)
       (let* ((directory (%directory-of (system-fact-file fact)))
              (primary (%split-system-name (system-fact-name fact)))
              (nested (remove-if-not (lambda (owner)
                                       (and (string/= (car owner) primary)
                                            (uiop:subpathp (cdr owner) directory)
                                            (not (%same-path? (cdr owner) directory))))
                                     owners)))
         (mappend (lambda (component)
                    (let ((owner (find-if (lambda (owner) (uiop:subpathp component (cdr owner)))
                                          nested)))
                      (when owner
                        (list (%boundary-finding
                               :component-in-another-owner (system-fact-name fact)
                               (format nil "component ~A lies under ~A, the directory of ~A"
                                       (namestring component) (namestring (cdr owner))
                                       (car owner)))))))
                  (system-fact-component-files fact))))
     facts)))

(defun %root-source-findings (facts root)
  "The :ROOT-SOURCE findings of FACTS."
  (mappend (lambda (fact)
             (when (and (system-fact-component-files fact)
                        (%same-path? (%directory-of (system-fact-file fact)) root))
               (list (%boundary-finding :root-source (system-fact-name fact)
                               "a system defined in the repository root has components"))))
           facts))

(defun layout-findings (facts definition-files root)
  "The BOUNDARY-FINDINGs of ADR 0002's layout and naming checks among
FACTS, a list of SYSTEM-FACTs, given DEFINITION-FILES, the pathname of
every project .asd file, and ROOT, the repository's directory."
  (check-type facts list)
  (check-type definition-files list)
  (check-type root pathname)
  (let ((judged (remove-if-not #'%konbini-fact? facts)))
    (append (%asd-basename-findings judged definition-files)
            (%secondary-file-findings judged)
            (%owner-directory-findings judged root)
            (%component-escape-findings judged)
            (%component-in-another-owner-findings judged)
            (%root-source-findings judged root))))

(defun %dependency-rule (kind primary dependency-kind dependency-primary)
  "The rule broken when a system of owner KIND and primary name PRIMARY
depends on a system of DEPENDENCY-KIND and DEPENDENCY-PRIMARY, or NIL."
  (case kind
    (:service (case dependency-kind
                (:service (unless (string= primary dependency-primary) :sibling-service))
                ((:application :product) :service-depends-on-application)))
    (:library (case dependency-kind
                ((:service :application :product) :library-depends-upward)))))

(defun dependency-findings (facts)
  "The BOUNDARY-FINDINGs of the dependency rules that the declared
dependencies of FACTS, a list of SYSTEM-FACTs, break. Each dependency must
be a system name, as SYSTEM-FACTS gives it: anything else is refused."
  (check-type facts list)
  (mappend
   (lambda (fact)
     (multiple-value-bind (kind primary) (system-family (system-fact-name fact))
       (mappend (lambda (dependency)
                  (check-type dependency string)
                  (multiple-value-bind (dependency-kind dependency-primary)
                      (system-family dependency)
                    (let ((rule (%dependency-rule kind primary dependency-kind
                                                  dependency-primary)))
                      (when rule
                        (list (%boundary-finding rule (system-fact-name fact)
                                        (format nil "depends on ~A" dependency)))))))
                (system-fact-depends-on fact))))
   facts))

(defun aggregation-findings (facts aggregated)
  "The BOUNDARY-FINDINGs of the aggregation rule among FACTS, a list of
SYSTEM-FACTs, given AGGREGATED, the names of the systems whose test
operation the product test aggregate runs. Every /tests system of the
application, a service or a library must be among them, or `make test`
never runs it (ADR 0002, \"Test systems and aggregation\")."
  (check-type facts list)
  (check-type aggregated list)
  (let ((aggregated? (make-hash-table :test 'equal))
        (reported? (make-hash-table :test 'equal)))
    (dolist (name aggregated)
      (setf (gethash name aggregated?) t))
    (mappend (lambda (fact)
               (let ((name (system-fact-name fact)))
                 (multiple-value-bind (kind primary facet) (system-family name)
                   (declare (ignore primary))
                   (when (and (member kind '(:application :service :library))
                              (equal facet "tests")
                              (not (gethash name aggregated?))
                              (not (gethash name reported?)))
                     (setf (gethash name reported?) t)
                     (list (%boundary-finding
                            :test-system-not-aggregated name
                            "the product test aggregate does not run its tests"))))))
             facts)))

(defun load-plan (facts)
  "The systems of FACTS, a list of SYSTEM-FACTs, to observe in a fresh
process, as a list of (NAME MODE) lists in the order of FACTS: every
service, library and application system, in mode :TEST for a service's
tests system and :LOAD otherwise. A process loads a system by its name, so
a name that two facts share is listed once, where it first appears."
  (check-type facts list)
  (let ((planned (make-hash-table :test 'equal)))
    (mappend (lambda (fact)
               (let ((name (system-fact-name fact)))
                 (multiple-value-bind (kind primary facet) (system-family name)
                   (declare (ignore primary))
                   (when (and (member kind '(:service :library :application))
                              (not (gethash name planned)))
                     (setf (gethash name planned) t)
                     (list (list name
                                 (if (and (eq kind :service) (equal facet "tests"))
                                     :test
                                     :load)))))))
             facts)))

(defun %foreign-package-owner? (kind primary package-name)
  "True when a system of owner KIND and primary name PRIMARY may not use or
import from the package named PACKAGE-NAME."
  (multiple-value-bind (owner-kind owner-primary) (%package-owner package-name)
    (case kind
      (:service (case owner-kind
                  (:service (string/= owner-primary primary))
                  ((:application :product) t)))
      (:library (member owner-kind '(:service :application :product))))))

(defun %other-project-owner? (primary package-name)
  "True when the package named PACKAGE-NAME belongs to a project owner, the
product, the application, a service or a library, other than the primary
system PRIMARY. COMMON-LISP and third-party packages belong to none."
  (multiple-value-bind (owner-kind owner-primary) (%package-owner package-name)
    (and owner-kind (not (string-equal owner-primary primary)))))

(defun %package-findings (observation kind primary facet package)
  "The findings of one PACKAGE-FACT of OBSERVATION, whose system has owner
KIND, primary name PRIMARY and FACET."
  (let ((system (load-observation-system observation))
        (name (package-fact-name package)))
    (append
     (unless (%belongs-to? name primary)
       (list (%boundary-finding :package-name system
                       (format nil "package ~A is not named below ~A" name primary))))
     (when (and (equal facet "tests")
                (not (and (>= (length name) 6)
                          (string-equal ".tests" name :start2 (- (length name) 6)))))
       (list (%boundary-finding :test-package-name system
                       (format nil "test package ~A does not end in .TESTS" name))))
     (mappend (lambda (foreign)
                (when (%foreign-package-owner? kind primary foreign)
                  (list (%boundary-finding :foreign-import system
                                  (format nil "package ~A uses or imports from ~A"
                                          name foreign)))))
              (remove-duplicates (append (package-fact-uses package)
                                         (package-fact-imports-from package))
                                 :test #'string=))
     (mappend (lambda (foreign)
                (when (%other-project-owner? primary foreign)
                  (list (%boundary-finding :foreign-export system
                                  (format nil "package ~A exports symbols of ~A"
                                          name foreign)))))
              (package-fact-exports-from package)))))

(defun %loaded-system-findings (observation kind primary)
  "The :LOADS-APPLICATION and :LOADS-SIBLING-SERVICE findings of
OBSERVATION, whose system has owner KIND and primary name PRIMARY."
  (let ((system (load-observation-system observation)))
    (mappend
     (lambda (loaded)
       (multiple-value-bind (loaded-kind loaded-primary) (system-family loaded)
         (cond ((and (member kind '(:service :library))
                     (member loaded-kind '(:application :product)))
                (list (%boundary-finding :loads-application system
                                (format nil "loading it loads ~A" loaded))))
               ((and (eq loaded-kind :service)
                     (or (eq kind :library)
                         (and (eq kind :service) (string/= loaded-primary primary))))
                (list (%boundary-finding :loads-sibling-service system
                                (format nil "loading it loads ~A" loaded)))))))
     (load-observation-loaded-systems observation))))

(defun %side-effect-findings (observation)
  "The :STARTS-THREAD, :OPENS-DESCRIPTOR and :CHANGES-GLOBAL findings of
OBSERVATION."
  (let ((system (load-observation-system observation)))
    (append
     (mapcar (lambda (thread)
               (%boundary-finding :starts-thread system
                                  (format nil "left thread ~A running" thread)))
             (load-observation-threads observation))
     (mapcar (lambda (descriptor)
               (%boundary-finding :opens-descriptor system
                         (format nil "left descriptor ~A open" descriptor)))
             (load-observation-descriptors observation))
     (mapcar (lambda (variable)
               (%boundary-finding :changes-global system (format nil "changed ~A" variable)))
             (load-observation-changed-globals observation)))))

(defun load-findings (observation)
  "The BOUNDARY-FINDINGs that OBSERVATION, a LOAD-OBSERVATION, shows."
  (check-type observation load-observation)
  (if (/= 0 (load-observation-status observation))
      (list (%boundary-finding :load-failed (load-observation-system observation)
                      (format nil "exit status ~D" (load-observation-status observation))))
      (multiple-value-bind (kind primary facet)
          (system-family (load-observation-system observation))
        (append (%loaded-system-findings observation kind primary)
                (when (eq (load-observation-mode observation) :load)
                  (%side-effect-findings observation))
                (mappend (lambda (package)
                           (%package-findings observation kind primary facet package))
                         (load-observation-packages observation))))))

(defun boundary-finding-text (finding)
  "FINDING as one line of text: its rule, its subject and its detail."
  (check-type finding boundary-finding)
  (format nil "~(~A~): ~A: ~A"
          (boundary-finding-rule finding)
          (boundary-finding-subject finding)
          (boundary-finding-detail finding)))
