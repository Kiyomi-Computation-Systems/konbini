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

(alexandria:define-constant +conformance-may-depend-on+
    '("konbini.lib.sqlite" "parachute" "konbini.lib.test-support")
  :test #'equal
  :documentation "The systems any /conformance system may depend on, beside
its own library (ADR 0002, \"Dependency rules\").")

(defun %conformance-facet? (facet)
  "True when FACET, the text after a system name's first slash or NIL, names
a conformance suite: conformance itself, or a system below it."
  (and facet
       (or (string= facet "conformance")
           (and (> (length facet) 12)
                (string= "conformance/" facet :end2 12)))))

(defun %conformance-system? (name)
  "True when NAME is a /conformance system of some owner."
  (%conformance-facet? (nth-value 2 (system-family name))))

(defun %service-consumes? (primary library dependencies-by-name)
  "True when the service PRIMARY or its /http system names LIBRARY, a
primary system name, in DEPENDENCIES-BY-NAME, a table from a system name to
the names it depends on."
  (flet ((names-library? (system)
           (find library (gethash system dependencies-by-name) :test #'string=)))
    (or (names-library? primary)
        (names-library? (concatenate 'string primary "/http")))))

(defun %conformance-rule (name dependency dependencies-by-name)
  "The /conformance rule broken when the system NAME depends on DEPENDENCY,
or NIL (ADR 0002, \"Dependency rules\"):

- a /conformance system depends only on +CONFORMANCE-MAY-DEPEND-ON+ and,
  when its owner is a library, on that library's primary system;
- only a /tests system depends on a /conformance system;
- a service's /tests system depends on the suite of a library only when the
  service consumes that library, and any other /tests system only on the
  suite of its own owner, when that owner is a library."
  (multiple-value-bind (kind primary facet) (system-family name)
    (cond ((%conformance-facet? facet)
           (unless (or (and (eq kind :library) (string= dependency primary))
                       (find dependency +conformance-may-depend-on+ :test #'string=))
             :conformance-depends-outside))
          ((not (%conformance-system? dependency)) nil)
          ((not (equal facet "tests")) :conformance-used-outside-tests)
          (t (let ((library (nth-value 1 (system-family dependency))))
               (unless (if (eq kind :service)
                           (%service-consumes? primary library dependencies-by-name)
                           (and (eq kind :library) (string= library primary)))
                 :conformance-not-consumed))))))

(defun %fixture-rule (name dependency)
  "The rule broken when the system NAME depends on DEPENDENCY, or NIL: only
a /tests system depends on a /fixture system. A /fixture system holds values
for tests and is in no build profile, so product code that names one fails
to build; this rule says so before a build does (Phase 2 plan, WP5)."
  (when (and (equal (nth-value 2 (system-family dependency)) "fixture")
             (not (equal (nth-value 2 (system-family name)) "tests")))
    :fixture-used-outside-tests))

(defun %dependencies-by-name (facts)
  "A table from the name of each of FACTS to the names it depends on. A name
that several facts share, a system defined in two files, maps to what any
of them names."
  (let ((table (make-hash-table :test 'equal)))
    (dolist (fact facts table)
      (setf (gethash (system-fact-name fact) table)
            (append (system-fact-depends-on fact)
                    (gethash (system-fact-name fact) table))))))

(defun dependency-findings (facts)
  "The BOUNDARY-FINDINGs of the dependency rules that the declared
dependencies of FACTS, a list of SYSTEM-FACTs, break. Each dependency must
be a system name, as SYSTEM-FACTS gives it: anything else is refused. One
dependency can break an owner rule, a /conformance rule and the /fixture
rule; each is reported."
  (check-type facts list)
  (let ((dependencies-by-name (%dependencies-by-name facts)))
    (mappend
     (lambda (fact)
       (let ((name (system-fact-name fact)))
         (multiple-value-bind (kind primary) (system-family name)
           (mappend
            (lambda (dependency)
              (check-type dependency string)
              (multiple-value-bind (dependency-kind dependency-primary)
                  (system-family dependency)
                (mapcar (lambda (rule)
                          (%boundary-finding rule name
                                             (format nil "depends on ~A" dependency)))
                        (remove nil
                                (list (%dependency-rule kind primary dependency-kind
                                                        dependency-primary)
                                      (%conformance-rule name dependency
                                                         dependencies-by-name)
                                      (%fixture-rule name dependency))))))
            (system-fact-depends-on fact)))))
     facts)))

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

(alexandria:define-constant +libyaml-system+ "cl-libyaml"
  :test #'equal
  :documentation "The system that binds libyaml. A library of the build and the tests, never
of the image (ADR 0008 reads the sources at build time; Phase 2 plan,
decision 17).")

(defun %application-binary? (name)
  "True when NAME is the application's system or one of its profiles: what a
built executable holds. Its tests system is not."
  (multiple-value-bind (kind primary facet) (system-family name)
    (declare (ignore primary))
    (and (eq kind :application) (not (equal facet "tests")))))

(defun %way-to (target name dependencies-of seen)
  "The names on a way from the system NAME to TARGET, NAME left out and TARGET
last, by DEPENDENCIES-OF, a function of a name; or NIL when there is none.
SEEN is a table of the names already searched, which this adds to."
  (nlet next ((remaining (funcall dependencies-of name)))
    (if (endp remaining)
        nil
        (let ((dependency (first remaining)))
          (cond ((string= dependency target) (list dependency))
                ((gethash dependency seen) (next (rest remaining)))
                (t (setf (gethash dependency seen) t)
                   (let ((way (%way-to target dependency dependencies-of seen)))
                     (if way
                         (cons dependency way)
                         (next (rest remaining))))))))))

(defun binary-findings (facts external-dependencies)
  "The BOUNDARY-FINDINGs of the rule that the binary holds no source reader:
no application or profile system among FACTS, a list of SYSTEM-FACTs, reaches
cl-libyaml through the systems it depends on, however many stand between
(:BINARY-REACHES-LIBYAML). EXTERNAL-DEPENDENCIES is a function of the name of
a system that no fact describes, which answers the names it depends on."
  (check-type facts list)
  (check-type external-dependencies function)
  (let ((by-name (%dependencies-by-name facts)))
    (flet ((dependencies-of (name)
             (multiple-value-bind (known present?) (gethash name by-name)
               (if present? known (funcall external-dependencies name)))))
      (mappend (lambda (name)
                 (when (%application-binary? name)
                   (let ((way (%way-to +libyaml-system+ name #'dependencies-of
                                       (make-hash-table :test 'equal))))
                     (when way
                       (list (%boundary-finding
                              :binary-reaches-libyaml name
                              (format nil "its dependencies reach cl-libyaml~@[ through ~{~A~^, ~}~]"
                                      (butlast way))))))))
               (remove-duplicates (mapcar #'system-fact-name facts) :test #'string=
                                                                    :from-end t)))))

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

(defun %suite-may-use? (primary package-name)
  "True when the /conformance system of the library PRIMARY may use or import
from the package named PACKAGE-NAME: COMMON-LISP, PARACHUTE, and the
packages of its own library and of the project systems in
+CONFORMANCE-MAY-DEPEND-ON+."
  (or (find package-name '("COMMON-LISP" "PARACHUTE") :test #'string=)
      (%belongs-to? package-name primary)
      (%belongs-to? package-name "konbini.lib.sqlite")
      (%belongs-to? package-name "konbini.lib.test-support")))

(defun %identity-import-rule (primary facet package-name)
  "The rule a system of primary name PRIMARY and FACET breaks when one of
its packages uses or imports from the package named PACKAGE-NAME, or NIL
(ADR 0004, \"Decision\": only Koseki constructs a request context; \"Tests
may use a fixture constructor\"). The identity library holds both
constructors and is judged for neither."
  (cond ((string-equal primary "konbini.lib.identity") nil)
        ((string= package-name "KONBINI.LIB.IDENTITY.CONSTRUCTOR")
         (unless (string-equal primary "konbini.service.koseki")
           :identity-constructor-import))
        ((string= package-name "KONBINI.LIB.IDENTITY.FIXTURE")
         (unless (equal facet "tests")
           :identity-fixture-import))))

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
                (let ((detail (format nil "package ~A uses or imports from ~A"
                                      name foreign)))
                  (append
                   (when (%foreign-package-owner? kind primary foreign)
                     (list (%boundary-finding :foreign-import system detail)))
                   (when (and (%conformance-facet? facet)
                              (not (%suite-may-use? primary foreign)))
                     (list (%boundary-finding :conformance-import system detail)))
                   (let ((rule (%identity-import-rule primary facet foreign)))
                     (when rule (list (%boundary-finding rule system detail)))))))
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
