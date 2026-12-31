(in-package #:konbini.lib.test-support.tests)

;;; The pure decisions of the boundary checks, over system, package and load
;;; facts built by hand. Nothing here reads ASDF or the disk.

(defun fact (name file &key depends-on component-files)
  "A SYSTEM-FACT for NAME defined in FILE, a namestring."
  (make-system-fact :name name :file (pathname file)
                    :depends-on depends-on
                    :component-files (mapcar #'pathname component-files)))

(defun rules-of (findings)
  "The rule keywords of FINDINGS, in order."
  (mapcar #'boundary-finding-rule findings))

(defun findings-of (findings)
  "FINDINGS as (RULE SUBJECT) lists."
  (mapcar (lambda (finding)
            (list (boundary-finding-rule finding) (boundary-finding-subject finding)))
          findings))

(defun only (rule findings)
  "The (RULE SUBJECT) lists of the FINDINGS of RULE."
  (remove-if-not (lambda (finding) (eq rule (first finding))) (findings-of findings)))

(defparameter *root* #p"/repo/" "The repository directory of the tests below.")

(defun layout (&rest facts)
  "The layout findings of FACTS, with every fact's file a definition file."
  (layout-findings facts
                   (remove-duplicates (mapcar #'system-fact-file facts) :test #'equal)
                   *root*))

;;; SYSTEM-FAMILY

(define-test system-family-reads-the-naming-grammar
  (flet ((family (name) (multiple-value-list (system-family name))))
    (is equal '(:product "konbini.product" nil) (family "konbini.product"))
    (is equal '(:product "konbini.product" "tests") (family "konbini.product/tests"))
    (is equal '(:application "konbini.app" "full") (family "konbini.app/full"))
    (is equal '(:application "konbini.app" nil) (family "konbini.app"))
    (is equal '(:service "konbini.service.alpha-2" "http") (family "konbini.service.alpha-2/http"))
    (is equal '(:library "konbini.lib.test-support" nil) (family "konbini.lib.test-support"))
    (is equal '(:library "konbini.lib.x1" "conformance") (family "konbini.lib.x1/conformance"))))

(define-test system-family-rejects-names-outside-the-grammar
  (flet ((kind (name) (system-family name)))
    (is eq nil (kind "alexandria"))
    (is eq nil (kind "konbini"))
    (is eq nil (kind "konbini/tests"))
    (is eq nil (kind "konbini.rogue"))
    (is eq nil (kind "konbini.service.a.b"))
    (is eq nil (kind "konbini.service."))
    (is eq nil (kind "konbini.service"))
    (is eq nil (kind "konbini.lib.Upper"))
    (is eq nil (kind "konbini.lib.under_score"))
    (is eq nil (kind "konbini.app.extra"))
    (is eq nil (kind "konbini.product.x"))
    (is equal '(nil "konbini.rogue" "tests")
        (multiple-value-list (system-family "konbini.rogue/tests")))))

;;; DEPENDENCY-FINDINGS

(defun dependencies (name &rest depends-on)
  "The dependency findings of one fact NAME with DEPENDS-ON, as (RULE SUBJECT)."
  (findings-of (dependency-findings (list (fact name "/repo/x/x.asd" :depends-on depends-on)))))

(define-test a-tests-system-outside-the-aggregate-is-found
  (let ((facts (list (fact "konbini.product/tests" "/repo/konbini.product.asd")
                     (fact "konbini.app/tests" "/repo/apps/konbini/konbini.app.asd")
                     (fact "konbini.app/spine" "/repo/apps/konbini/konbini.app.asd")
                     (fact "konbini.service.alpha" "/repo/services/alpha/konbini.service.alpha.asd")
                     (fact "konbini.service.alpha/tests"
                           "/repo/services/alpha/konbini.service.alpha.asd")
                     (fact "konbini.lib.beta/tests" "/repo/libraries/beta/konbini.lib.beta.asd")
                     (fact "konbini.lib.beta/conformance"
                           "/repo/libraries/beta/konbini.lib.beta.asd")
                     ;; Defined twice: reported once.
                     (fact "konbini.lib.beta/tests" "/repo/libraries/other/other.asd")
                     (fact "alexandria/tests" "/repo/ocicl/alexandria/alexandria.asd"))))
    (is equal '()
        (aggregation-findings facts '("konbini.app/tests" "konbini.service.alpha/tests"
                                      "konbini.lib.beta/tests")))
    (is equal '((:test-system-not-aggregated "konbini.service.alpha/tests")
                (:test-system-not-aggregated "konbini.lib.beta/tests"))
        (findings-of (aggregation-findings facts '("konbini.app/tests"))))
    ;; A name that merely contains an aggregated name is not aggregated.
    (is equal '((:test-system-not-aggregated "konbini.app/tests"))
        (findings-of (aggregation-findings
                      (list (fact "konbini.app/tests" "/repo/apps/konbini/konbini.app.asd"))
                      '("konbini.app/tests-extra" "konbini.app"))))))

(define-test a-service-facet-depending-on-a-sibling-service-is-found
  (let ((findings (dependency-findings
                   (list (fact "konbini.service.alpha/http"
                               "/repo/services/alpha/konbini.service.alpha.asd"
                               :depends-on '("konbini.service.beta"))
                         (fact "konbini.service.beta"
                               "/repo/services/beta/konbini.service.beta.asd")))))
    (is equal '(:sibling-service) (rules-of findings))
    (is equal "konbini.service.alpha/http" (boundary-finding-subject (first findings)))
    (is equal "depends on konbini.service.beta" (boundary-finding-detail (first findings)))))

(define-test a-sibling-facet-is-a-sibling-service
  (is equal '((:sibling-service "konbini.service.alpha"))
      (dependencies "konbini.service.alpha" "konbini.service.beta/http"))
  ;; A prefix of the name is not the same service.
  (is equal '((:sibling-service "konbini.service.alpha"))
      (dependencies "konbini.service.alpha" "konbini.service.alpha-2")))

(define-test a-service-may-depend-on-itself-libraries-and-foreign-systems
  (is equal '()
      (dependencies "konbini.service.alpha/http"
                    "konbini.service.alpha" "konbini.service.alpha/tests"
                    "konbini.lib.config" "konbini.lib.config/tests" "alexandria"
                    "parachute" "konbini.rogue")))

(define-test a-service-may-not-depend-on-the-application-or-the-product
  (is equal '((:service-depends-on-application "konbini.service.alpha/tests")
              (:service-depends-on-application "konbini.service.alpha/tests")
              (:service-depends-on-application "konbini.service.alpha/tests")
              (:service-depends-on-application "konbini.service.alpha/tests"))
      (dependencies "konbini.service.alpha/tests"
                    "konbini.app" "konbini.app/full" "konbini.product" "konbini.product/tests")))

(define-test a-library-may-not-depend-upward
  (is equal '((:library-depends-upward "konbini.lib.config/tests")
              (:library-depends-upward "konbini.lib.config/tests")
              (:library-depends-upward "konbini.lib.config/tests")
              (:library-depends-upward "konbini.lib.config/tests"))
      (dependencies "konbini.lib.config/tests"
                    "konbini.service.alpha/http" "konbini.app/full" "konbini.product"
                    "konbini.service.alpha")))

(define-test a-library-may-depend-on-libraries-and-foreign-systems
  (is equal '()
      (dependencies "konbini.lib.config"
                    "konbini.lib.other" "konbini.lib.test-support" "serapeum"
                    "konbini.lib.config/tests")))

(define-test the-application-may-depend-on-services-and-libraries
  (is equal '()
      (dependencies "konbini.app/full"
                    "konbini.service.alpha" "konbini.service.beta/http" "konbini.lib.config")))

(define-test dependency-findings-refuse-a-dependency-that-is-not-a-name
  ;; SYSTEM-FACTS gives names only, so anything else is a broken fact, not
  ;; a dependency to pass over.
  (fail (dependencies "konbini.service.alpha" '(:version "konbini.service.beta" "1"))
      'type-error))

;;; The /conformance rules (ADR 0002, "Dependency rules" and
;;; "Dependency-boundary checks", bullets 4 and 5).

(defun conformance-findings-of (&rest facts)
  "The dependency findings of FACTS about /conformance systems, as (RULE
SUBJECT) lists. Each fact is a list of a system name and its dependencies."
  (remove-if-not
   (lambda (finding)
     (member (first finding)
             '(:conformance-depends-outside :conformance-used-outside-tests
               :conformance-not-consumed)))
   (findings-of
    (dependency-findings
     (mapcar (lambda (entry)
               (fact (first entry) "/repo/x/x.asd" :depends-on (rest entry)))
             facts)))))

(define-test a-conformance-system-may-depend-on-four-systems-only
  (is equal '()
      (conformance-findings-of
       '("konbini.lib.http/conformance"
         "konbini.lib.http" "konbini.lib.sqlite" "parachute" "konbini.lib.test-support")))
  (is equal '((:conformance-depends-outside "konbini.lib.http/conformance"))
      (conformance-findings-of
       '("konbini.lib.http/conformance" "konbini.service.alpha")))
  (is equal '((:conformance-depends-outside "konbini.lib.http/conformance"))
      (conformance-findings-of
       '("konbini.lib.http/conformance" "konbini.app")))
  ;; Another library, an agreed utility, another suite, and a facet of its
  ;; own library or of an allowed one are all outside the four.
  (let ((findings (dependency-findings
                   (list (fact "konbini.lib.http/conformance" "/repo/x/x.asd"
                               :depends-on
                               '("konbini.lib.config" "alexandria" "serapeum" "trivia"
                                 "konbini.lib.leases/conformance" "konbini.lib.http/tests"
                                 "konbini.lib.sqlite/tests"
                                 "konbini.lib.test-support/tests"))))))
    (is equal '(:conformance-depends-outside :conformance-depends-outside
                :conformance-depends-outside :conformance-depends-outside
                :conformance-depends-outside :conformance-depends-outside
                :conformance-depends-outside :conformance-depends-outside)
        (rules-of findings))
    (is equal '("depends on konbini.lib.config" "depends on alexandria"
                "depends on serapeum" "depends on trivia"
                "depends on konbini.lib.leases/conformance"
                "depends on konbini.lib.http/tests" "depends on konbini.lib.sqlite/tests"
                "depends on konbini.lib.test-support/tests")
        (mapcar #'boundary-finding-detail findings)))
  ;; What its own library depends on is not thereby allowed to the suite.
  (is equal '((:conformance-depends-outside "konbini.lib.http/conformance"))
      (conformance-findings-of
       '("konbini.lib.http" "konbini.lib.json")
       '("konbini.lib.http/conformance" "konbini.lib.http" "konbini.lib.json"))))

(define-test a-suite-that-depends-upward-breaks-two-rules
  (is equal '((:library-depends-upward "konbini.lib.http/conformance")
              (:conformance-depends-outside "konbini.lib.http/conformance"))
      (dependencies "konbini.lib.http/conformance" "konbini.service.alpha")))

(define-test a-suite-below-conformance-is-a-suite
  (is equal '((:conformance-depends-outside "konbini.lib.http/conformance/extra")
              (:conformance-used-outside-tests "konbini.service.alpha"))
      (conformance-findings-of
       '("konbini.lib.http/conformance/extra" "alexandria")
       '("konbini.service.alpha" "konbini.lib.http/conformance/extra")))
  ;; A facet that only starts with the word is some other system.
  (is equal '()
      (conformance-findings-of
       '("konbini.lib.http/conformance-2" "alexandria")
       '("konbini.service.alpha" "konbini.lib.http/conformance-2"))))

(define-test only-a-library-has-a-suite-that-may-depend-on-its-owner
  ;; ADR 0002, "Dependency-boundary checks", bullet 4: no /conformance
  ;; system depends on a service or on the application.
  (is equal '((:conformance-depends-outside "konbini.service.alpha/conformance")
              (:conformance-depends-outside "konbini.app/conformance")
              (:conformance-depends-outside "konbini.product/conformance"))
      (conformance-findings-of
       '("konbini.service.alpha/conformance" "konbini.service.alpha")
       '("konbini.app/conformance" "konbini.app")
       '("konbini.product/conformance" "konbini.product")))
  ;; And only a library's tests have an own suite to depend on.
  (is equal '((:conformance-not-consumed "konbini.app/tests")
              (:conformance-not-consumed "konbini.product/tests"))
      (conformance-findings-of
       '("konbini.app/tests" "konbini.app/conformance")
       '("konbini.product/tests" "konbini.product/conformance"))))

(define-test the-detail-of-a-conformance-finding-names-the-dependency
  (let ((findings (dependency-findings
                   (list (fact "konbini.lib.http/conformance" "/repo/x/x.asd"
                               :depends-on '("konbini.lib.config/tests"))))))
    (is equal '(:conformance-depends-outside) (rules-of findings))
    (is equal "depends on konbini.lib.config/tests"
        (boundary-finding-detail (first findings)))))

(define-test only-a-tests-system-may-depend-on-a-conformance-system
  ;; A primary, a service's /http, the application, a profile and the
  ;; product are each refused.
  (is equal '((:conformance-used-outside-tests "konbini.service.alpha")
              (:conformance-used-outside-tests "konbini.service.alpha/http")
              (:conformance-used-outside-tests "konbini.lib.config")
              (:conformance-used-outside-tests "konbini.app")
              (:conformance-used-outside-tests "konbini.app/full")
              (:conformance-used-outside-tests "konbini.product"))
      (conformance-findings-of
       '("konbini.service.alpha" "konbini.lib.http" "konbini.lib.http/conformance")
       '("konbini.service.alpha/http" "konbini.lib.http/conformance")
       '("konbini.lib.config" "konbini.lib.http/conformance")
       '("konbini.app" "konbini.lib.http/conformance")
       '("konbini.app/full" "konbini.lib.http/conformance")
       '("konbini.product" "konbini.lib.http/conformance")))
  ;; A facet whose name only starts with "tests", or spells it otherwise, is
  ;; not a /tests system; nor is /standalone, though the service consumes.
  (is equal '((:conformance-used-outside-tests "konbini.service.alpha/tests-extra")
              (:conformance-used-outside-tests "konbini.service.alpha/TESTS")
              (:conformance-used-outside-tests "konbini.service.alpha/standalone"))
      (conformance-findings-of
       '("konbini.service.alpha" "konbini.lib.http")
       '("konbini.service.alpha/tests-extra" "konbini.lib.http/conformance")
       '("konbini.service.alpha/TESTS" "konbini.lib.http/conformance")
       '("konbini.service.alpha/standalone" "konbini.lib.http/conformance"))))

(define-test a-services-tests-may-depend-on-the-suite-of-a-library-it-consumes
  ;; Named by the primary.
  (is equal '()
      (conformance-findings-of
       '("konbini.service.alpha" "konbini.lib.http")
       '("konbini.service.alpha/tests" "konbini.lib.http/conformance")))
  ;; Named by /http only.
  (is equal '()
      (conformance-findings-of
       '("konbini.service.alpha")
       '("konbini.service.alpha/http" "konbini.lib.http")
       '("konbini.service.alpha/tests" "konbini.lib.http/conformance")))
  ;; Named by nothing of the service, by its tests alone, by a sibling, or
  ;; only as a facet: not consumed.
  (is equal '((:conformance-not-consumed "konbini.service.alpha/tests"))
      (conformance-findings-of
       '("konbini.service.alpha" "konbini.lib.config")
       '("konbini.service.alpha/tests" "konbini.lib.http/conformance")))
  (is equal '((:conformance-not-consumed "konbini.service.alpha/tests"))
      (conformance-findings-of
       '("konbini.service.alpha")
       '("konbini.service.alpha/tests" "konbini.lib.http" "konbini.lib.http/conformance")))
  (is equal '((:conformance-not-consumed "konbini.service.alpha/tests"))
      (conformance-findings-of
       '("konbini.service.alpha")
       '("konbini.service.beta" "konbini.lib.http")
       '("konbini.service.alpha/tests" "konbini.lib.http/conformance")))
  (is equal '((:conformance-not-consumed "konbini.service.alpha/tests"))
      (conformance-findings-of
       '("konbini.service.alpha" "konbini.lib.http/tests")
       '("konbini.service.alpha/tests" "konbini.lib.http/conformance")))
  ;; /standalone does not make the service a consumer.
  (is equal '((:conformance-not-consumed "konbini.service.alpha/tests"))
      (conformance-findings-of
       '("konbini.service.alpha")
       '("konbini.service.alpha/standalone" "konbini.lib.http")
       '("konbini.service.alpha/tests" "konbini.lib.http/conformance")))
  ;; A system defined twice consumes what either definition names, in
  ;; either order.
  (is equal '()
      (conformance-findings-of
       '("konbini.service.alpha" "konbini.lib.http")
       '("konbini.service.alpha")
       '("konbini.service.alpha/tests" "konbini.lib.http/conformance")))
  (is equal '()
      (conformance-findings-of
       '("konbini.service.alpha")
       '("konbini.service.alpha" "konbini.lib.http")
       '("konbini.service.alpha/tests" "konbini.lib.http/conformance")))
  ;; A service whose primary has no fact consumes nothing.
  (is equal '((:conformance-not-consumed "konbini.service.alpha/tests"))
      (conformance-findings-of
       '("konbini.service.alpha/tests" "konbini.lib.http/conformance"))))

(define-test other-tests-systems-may-depend-on-their-own-suite-only
  (is equal '()
      (conformance-findings-of
       '("konbini.lib.http/tests" "konbini.lib.http" "konbini.lib.http/conformance")))
  (is equal '((:conformance-not-consumed "konbini.lib.config/tests")
              (:conformance-not-consumed "konbini.app/tests")
              (:conformance-not-consumed "konbini.product/tests"))
      (conformance-findings-of
       '("konbini.lib.config" "konbini.lib.http")
       '("konbini.lib.config/tests" "konbini.lib.http/conformance")
       '("konbini.app" "konbini.lib.http")
       '("konbini.app/tests" "konbini.lib.http/conformance")
       '("konbini.product/tests" "konbini.lib.http/conformance"))))

;;; LOAD-PLAN

(define-test load-plan-lists-services-libraries-and-the-application-in-order
  (is equal '(("konbini.lib.config" :load)
              ("konbini.service.alpha" :load)
              ("konbini.service.alpha/tests" :test)
              ("konbini.lib.config/tests" :load)
              ("konbini.app/full" :load)
              ("konbini.app" :load))
      (load-plan (list (fact "konbini.product" "/repo/konbini.product.asd")
                       (fact "konbini.lib.config" "/repo/libraries/config/c.asd")
                       (fact "konbini.service.alpha" "/repo/services/alpha/a.asd")
                       (fact "konbini.service.alpha/tests" "/repo/services/alpha/a.asd")
                       (fact "konbini.rogue" "/repo/rogue.asd")
                       (fact "konbini.product/tests" "/repo/konbini.product.asd")
                       (fact "konbini.lib.config/tests" "/repo/libraries/config/c.asd")
                       (fact "alexandria" "/repo/ocicl/a.asd")
                       (fact "konbini.app/full" "/repo/apps/konbini/a.asd")
                       (fact "konbini.app" "/repo/apps/konbini/a.asd")))))

(define-test load-plan-lists-a-system-defined-twice-once
  ;; A process loads a system by its name, so a second definition of it
  ;; adds nothing to observe.
  (is equal '(("konbini.service.alpha/http" :load) ("konbini.lib.config" :load))
      (load-plan (list (fact "konbini.service.alpha/http" "/repo/services/alpha/a.asd")
                       (fact "konbini.service.alpha/http" "/repo/services/stray/s.asd")
                       (fact "konbini.lib.config" "/repo/libraries/config/c.asd")))))

;;; LAYOUT-FINDINGS

(defparameter *alpha* "/repo/services/alpha/konbini.service.alpha.asd")

(define-test a-definition-file-must-define-the-system-it-is-named-for
  (is equal '((:asd-basename "/repo/services/alpha/konbini.service.alpha.asd"))
      (only :asd-basename
            (layout-findings (list (fact "konbini.service.beta" *alpha*))
                             (list (pathname *alpha*)) *root*)))
  (is equal '((:asd-basename "/repo/services/alpha/konbini.service.alpha.asd"))
      (findings-of (layout-findings '() (list (pathname *alpha*)) *root*)))
  ;; A secondary system of that name does not count as the primary.
  (is equal '((:asd-basename "/repo/services/alpha/konbini.service.alpha.asd"))
      (only :asd-basename
            (layout-findings (list (fact "konbini.service.alpha/http" *alpha*))
                             (list (pathname *alpha*)) *root*)))
  ;; The primary system must be defined in that very file.
  (is equal '((:asd-basename "/repo/services/alpha/konbini.service.alpha.asd"))
      (only :asd-basename
            (layout-findings (list (fact "konbini.service.alpha" "/repo/services/alpha/other.asd"))
                             (list (pathname *alpha*)) *root*)))
  (is equal '() (rules-of (layout-findings (list (fact "konbini.service.alpha" *alpha*))
                                           (list (pathname *alpha*)) *root*))))

(define-test a-system-must-be-defined-in-its-primary-systems-file
  (is equal '((:secondary-file "konbini.service.alpha/http"))
      (only :secondary-file
            (layout (fact "konbini.service.alpha" *alpha*)
                    (fact "konbini.service.alpha/http" "/repo/services/alpha/http.asd"))))
  (is equal '((:secondary-file "konbini.service.alpha"))
      (only :secondary-file
            (layout (fact "konbini.service.alpha" "/repo/services/alpha/other.asd"))))
  (is equal '() (findings-of (layout (fact "konbini.service.alpha" *alpha*)
                                     (fact "konbini.service.alpha/http" *alpha*)))))

(define-test a-primary-system-must-live-under-the-owner-its-name-implies
  (is equal '((:owner-directory "konbini.service.alpha"))
      (findings-of (layout (fact "konbini.service.alpha"
                                 "/repo/libraries/alpha/konbini.service.alpha.asd"))))
  (is equal '((:owner-directory "konbini.service.alpha"))
      (findings-of (layout (fact "konbini.service.alpha"
                                 "/repo/services/alpha/sub/konbini.service.alpha.asd"))))
  (is equal '((:owner-directory "konbini.lib.config"))
      (findings-of (layout (fact "konbini.lib.config"
                                 "/repo/services/config/konbini.lib.config.asd"))))
  (is equal '((:owner-directory "konbini.app"))
      (findings-of (layout (fact "konbini.app" "/repo/apps/other/konbini.app.asd"))))
  (is equal '((:owner-directory "konbini.product"))
      (findings-of (layout (fact "konbini.product" "/repo/sub/konbini.product.asd"))))
  ;; A slash-qualified system is not judged here; only its primary is.
  (is equal '()
      (only :owner-directory (layout (fact "konbini.service.alpha/http" *alpha*)))))

(define-test a-name-outside-the-grammar-never-has-a-place
  (is equal '((:owner-directory "konbini.rogue"))
      (findings-of (layout (fact "konbini.rogue" "/repo/konbini.rogue.asd"))))
  (is equal '((:owner-directory "konbini.service.a.b"))
      (findings-of (layout (fact "konbini.service.a.b"
                                 "/repo/services/a.b/konbini.service.a.b.asd")))))

(defparameter *app* (fact "konbini.app" "/repo/apps/konbini/konbini.app.asd")
  "The application, correctly placed.")

(define-test a-fixture-under-an-owners-tests-fixtures-is-exempt-from-the-placement-rule
  (is equal '()
      (findings-of
       (layout *app*
               (fact "konbini.service.spine-store"
                     "/repo/apps/konbini/tests/fixtures/spine-store/konbini.service.spine-store.asd"))))
  (is equal '()
      (findings-of
       (layout (fact "konbini.lib.test-support"
                     "/repo/libraries/test-support/konbini.lib.test-support.asd")
               (fact "konbini.lib.unwired"
                     "/repo/libraries/test-support/tests/fixtures/konbini.lib.unwired.asd"))))
  ;; At any depth below fixtures/.
  (is equal '()
      (findings-of
       (layout *app*
               (fact "konbini.service.deep"
                     "/repo/apps/konbini/tests/fixtures/a/b/konbini.service.deep.asd")))))

(define-test the-fixture-exemption-has-edges
  ;; Under tests/ but not tests/fixtures/.
  (is equal '((:owner-directory "konbini.service.spine-store"))
      (findings-of
       (layout *app*
               (fact "konbini.service.spine-store"
                     "/repo/apps/konbini/tests/spine-store/konbini.service.spine-store.asd"))))
  ;; Under fixtures/ of a directory no primary system owns.
  (is equal '((:owner-directory "konbini.service.spine-store"))
      (findings-of
       (layout *app*
               (fact "konbini.service.spine-store"
                     "/repo/apps/other/tests/fixtures/spine-store/konbini.service.spine-store.asd"))))
  ;; Under fixtures/ of an owner that is itself misplaced.
  (is equal '((:owner-directory "konbini.app")
              (:owner-directory "konbini.service.spine-store"))
      (findings-of
       (layout (fact "konbini.app" "/repo/apps/other/konbini.app.asd")
               (fact "konbini.service.spine-store"
                     "/repo/apps/other/tests/fixtures/s/konbini.service.spine-store.asd"))))
  ;; Under fixtures/ of the implied directory of a misplaced owner.
  (is equal '((:owner-directory "konbini.app")
              (:owner-directory "konbini.service.spine-store"))
      (findings-of
       (layout (fact "konbini.app" "/repo/apps/konbini/sub/konbini.app.asd")
               (fact "konbini.service.spine-store"
                     "/repo/apps/konbini/tests/fixtures/s/konbini.service.spine-store.asd"))))
  ;; A name outside the grammar is never exempt.
  (is equal '((:owner-directory "konbini.rogue"))
      (findings-of
       (layout *app* (fact "konbini.rogue"
                           "/repo/apps/konbini/tests/fixtures/konbini.rogue.asd"))))
  ;; fixtures/ must follow tests/ directly.
  (is equal '((:owner-directory "konbini.service.x"))
      (findings-of
       (layout *app* (fact "konbini.service.x"
                           "/repo/apps/konbini/fixtures/konbini.service.x.asd")))))

(define-test the-exemption-is-from-no-other-rule
  (is equal '((:asd-basename "/repo/apps/konbini/tests/fixtures/x/wrong.asd")
              (:secondary-file "konbini.service.x"))
      (findings-of
       (layout-findings
        (list *app* (fact "konbini.service.x" "/repo/apps/konbini/tests/fixtures/x/wrong.asd"))
        (list #p"/repo/apps/konbini/konbini.app.asd"
              #p"/repo/apps/konbini/tests/fixtures/x/wrong.asd")
        *root*)))
  (is equal '((:component-escape "konbini.service.x"))
      (findings-of
       (layout *app*
               (fact "konbini.service.x"
                     "/repo/apps/konbini/tests/fixtures/x/konbini.service.x.asd"
                     :component-files '("/repo/apps/konbini/src/x.lisp"))))))

(define-test a-component-must-stay-under-its-definition-files-directory
  (let ((findings (layout (fact "konbini.service.alpha" *alpha*
                                :component-files '("/repo/services/alpha/src/a.lisp"
                                                   "/repo/services/beta/src/b.lisp")))))
    (is equal '((:component-escape "konbini.service.alpha")) (findings-of findings))
    (true (search "/repo/services/beta/src/b.lisp" (boundary-finding-detail (first findings)))))
  ;; A shared prefix is not containment.
  (is equal '((:component-escape "konbini.service.alpha"))
      (findings-of (layout (fact "konbini.service.alpha" *alpha*
                                 :component-files '("/repo/services/alpha-2/x.lisp")))))
  ;; A slash-qualified system is judged too.
  (is equal '((:component-escape "konbini.service.alpha/http"))
      (findings-of (layout (fact "konbini.service.alpha" *alpha*)
                           (fact "konbini.service.alpha/http" *alpha*
                                 :component-files '("/repo/services/beta/http.lisp")))))
  (is equal '()
      (findings-of (layout (fact "konbini.service.alpha" *alpha*
                                 :component-files '("/repo/services/alpha/x.lisp"
                                                    "/repo/services/alpha/a/b/y.lisp"))))))

(defparameter *echo*
  (fact "konbini.service.spine-echo"
        "/repo/apps/konbini/tests/fixtures/spine-echo/konbini.service.spine-echo.asd"
        :component-files '("/repo/apps/konbini/tests/fixtures/spine-echo/src/package.lisp"))
  "A fixture service nested below the application's directory, taking its own file.")

(define-test a-component-may-not-lie-in-a-nested-owners-directory
  (let ((findings (layout (fact "konbini.app" "/repo/apps/konbini/konbini.app.asd"
                                :component-files
                                '("/repo/apps/konbini/src/package.lisp"
                                  "/repo/apps/konbini/tests/fixtures/spine-echo/src/helper.lisp"))
                          *echo*)))
    (is equal '((:component-in-another-owner "konbini.app")) (findings-of findings))
    (true (search "/repo/apps/konbini/tests/fixtures/spine-echo/src/helper.lisp"
                  (boundary-finding-detail (first findings))))
    (true (search "konbini.service.spine-echo" (boundary-finding-detail (first findings)))))
  ;; A slash-qualified system is judged too.
  (is equal '((:component-in-another-owner "konbini.app/tests"))
      (findings-of (layout *app*
                           (fact "konbini.app/tests" "/repo/apps/konbini/konbini.app.asd"
                                 :component-files
                                 '("/repo/apps/konbini/tests/fixtures/spine-echo/tests/t.lisp"))
                           *echo*)))
  ;; The application's own tests directory is not another owner's.
  (is equal '()
      (findings-of (layout *app*
                           (fact "konbini.app/tests" "/repo/apps/konbini/konbini.app.asd"
                                 :component-files '("/repo/apps/konbini/tests/package.lisp"))
                           *echo*)))
  ;; A fixture's own files are its own.
  (is equal '() (findings-of (layout *app* *echo*))))

(define-test a-system-defined-in-the-root-has-no-components
  (is equal '((:root-source "konbini.product"))
      (findings-of (layout (fact "konbini.product" "/repo/konbini.product.asd"
                                 :component-files '("/repo/konbini.product.lisp")))))
  (is equal '()
      (findings-of (layout (fact "konbini.product" "/repo/konbini.product.asd"
                                 :depends-on '("konbini.app"))
                           (fact "konbini.product/tests" "/repo/konbini.product.asd"))))
  ;; A system outside the root may have components.
  (is equal '()
      (findings-of (layout (fact "konbini.service.alpha" *alpha*
                                 :component-files '("/repo/services/alpha/x.lisp"))))))

(define-test layout-judges-only-systems-named-konbini
  (is equal '()
      (findings-of (layout-findings
                    (list (fact "alexandria" "/repo/ocicl/x/other.asd"
                                :component-files '("/elsewhere/a.lisp")))
                    '() *root*))))

;;; LOAD-FINDINGS

(defun observation (system &rest args &key (status 0) loaded packages &allow-other-keys)
  "A LOAD-OBSERVATION of SYSTEM; LOADED defaults to SYSTEM alone."
  (declare (ignore status packages))
  (apply #'make-load-observation :system system
         :loaded-systems (or loaded (list system))
         (alexandria:remove-from-plist args :loaded)))

(defun pkg (name &key uses imports exports)
  "A PACKAGE-FACT."
  (make-package-fact :name name :uses uses :imports-from imports :exports-from exports))

(defun load-rules (observation)
  "The load findings of OBSERVATION as (RULE SUBJECT) lists, without their
details."
  (findings-of (load-findings observation)))

(define-test a-failed-load-reports-only-that
  (is equal '((:load-failed "konbini.service.alpha"))
      (load-rules (observation "konbini.service.alpha" :status 1
                               :loaded '("konbini.service.alpha" "konbini.app")
                               :threads '("w") :descriptors '("3")
                               :changed-globals '("A::B")
                               :packages (list (pkg "WRONG"))))))

(define-test a-clean-observation-has-no-finding
  (is equal '()
      (load-rules (observation "konbini.service.alpha/http"
                               :loaded '("konbini.service.alpha/http" "konbini.service.alpha"
                                         "konbini.lib.config")
                               :packages (list (pkg "KONBINI.SERVICE.ALPHA.HTTP"
                                                    :uses '("COMMON-LISP" "KONBINI.LIB.CONFIG"
                                                            "KONBINI.SERVICE.ALPHA")
                                                    :imports '("ALEXANDRIA" "KONBINI.SERVICE.ALPHA")
                                                    :exports '("KONBINI.SERVICE.ALPHA.HTTP")))))))

(define-test a-service-may-not-load-the-application-or-a-sibling
  (is equal '((:loads-application "konbini.service.alpha")
              (:loads-application "konbini.service.alpha")
              (:loads-sibling-service "konbini.service.alpha"))
      (load-rules (observation "konbini.service.alpha"
                               :loaded '("konbini.service.alpha" "konbini.app/full"
                                         "konbini.product" "konbini.service.beta/http"))))
  ;; Its own facets and its libraries are fine.
  (is equal '()
      (load-rules (observation "konbini.service.alpha"
                               :loaded '("konbini.service.alpha" "konbini.service.alpha/http"
                                         "konbini.lib.config")))))

(define-test a-library-may-not-load-a-service-or-the-application
  (is equal '((:loads-sibling-service "konbini.lib.config")
              (:loads-application "konbini.lib.config"))
      (load-rules (observation "konbini.lib.config"
                               :loaded '("konbini.lib.config" "konbini.service.alpha"
                                         "konbini.app"))))
  (is equal '()
      (load-rules (observation "konbini.lib.config"
                               :loaded '("konbini.lib.config" "konbini.lib.other")))))

(define-test the-application-may-load-anything
  (is equal '()
      (load-rules (observation "konbini.app/full"
                               :loaded '("konbini.app/full" "konbini.service.alpha"
                                         "konbini.service.beta")))))

(define-test a-load-may-not-leave-threads-descriptors-or-changed-globals
  (is equal '((:starts-thread "konbini.lib.config")
              (:starts-thread "konbini.lib.config")
              (:opens-descriptor "konbini.lib.config")
              (:changes-global "konbini.lib.config")
              (:changes-global "konbini.lib.config"))
      (load-rules (observation "konbini.lib.config"
                               :threads '("a" "b") :descriptors '("fd 5")
                               :changed-globals '("KONBINI.LIB.CONFIG::*A*" "COMMON-LISP::*B*")))))

(define-test a-load-may-not-open-a-foreign-library
  (is equal '((:opens-foreign-library "konbini.lib.config")
              (:opens-foreign-library "konbini.lib.config"))
      (load-rules (observation "konbini.lib.config"
                               :foreign-libraries '("liba.so" "libb.so"))))
  (is equal '()
      (load-rules (observation "konbini.service.alpha/tests" :mode :test
                               :foreign-libraries '("liba.so")))))

(define-test the-test-mode-does-not-judge-threads-descriptors-or-globals
  (is equal '()
      (load-rules (observation "konbini.service.alpha/tests" :mode :test
                               :threads '("a") :descriptors '("fd 5")
                               :changed-globals '("X::*Y*"))))
  ;; But it judges what it loaded.
  (is equal '((:loads-application "konbini.service.alpha/tests"))
      (load-rules (observation "konbini.service.alpha/tests" :mode :test
                               :loaded '("konbini.service.alpha/tests" "konbini.app")))))

(define-test a-package-must-be-named-below-its-owner
  (is equal '((:package-name "konbini.service.alpha"))
      (load-rules (observation "konbini.service.alpha"
                               :packages (list (pkg "KONBINI.SERVICE.ALPHA-2")))))
  (is equal '((:package-name "konbini.service.alpha"))
      (load-rules (observation "konbini.service.alpha"
                               :packages (list (pkg "KONBINI.SERVICE.ALPHAX")))))
  (is equal '((:package-name "konbini.service.alpha"))
      (load-rules (observation "konbini.service.alpha"
                               :packages (list (pkg "ALPHA")))))
  ;; Case is ignored.
  (is equal '()
      (load-rules (observation "konbini.service.alpha"
                               :packages (list (pkg "konbini.Service.ALPHA")
                                               (pkg "KONBINI.SERVICE.ALPHA.STORE"))))))

(define-test the-package-of-a-tests-system-must-end-in-tests
  (is equal '((:test-package-name "konbini.service.alpha/tests"))
      (load-rules (observation "konbini.service.alpha/tests" :mode :test
                               :packages (list (pkg "KONBINI.SERVICE.ALPHA.TESTING")))))
  (is equal '((:test-package-name "konbini.service.alpha/tests"))
      (load-rules (observation "konbini.service.alpha/tests" :mode :test
                               :packages (list (pkg "KONBINI.SERVICE.ALPHA")))))
  ;; .TESTS must be the end of the name, not anywhere in it.
  (is equal '((:test-package-name "konbini.service.alpha/tests"))
      (load-rules (observation "konbini.service.alpha/tests" :mode :test
                               :packages (list (pkg "KONBINI.SERVICE.ALPHA.TESTS.SUPPORT")))))
  (is equal '()
      (load-rules (observation "konbini.service.alpha/tests" :mode :test
                               :packages (list (pkg "KONBINI.SERVICE.ALPHA.tests")))))
  ;; Only a tests facet is judged.
  (is equal '()
      (load-rules (observation "konbini.service.alpha/http"
                               :packages (list (pkg "KONBINI.SERVICE.ALPHA.HTTP"))))))

(define-test a-service-package-may-not-use-or-import-from-a-forbidden-owner
  (flet ((findings (&key uses imports)
           (load-rules (observation "konbini.service.alpha"
                                    :packages (list (pkg "KONBINI.SERVICE.ALPHA"
                                                         :uses uses :imports imports))))))
    (is equal '((:foreign-import "konbini.service.alpha"))
        (findings :uses '("KONBINI.SERVICE.BETA.STORE")))
    (is equal '((:foreign-import "konbini.service.alpha"))
        (findings :imports '("KONBINI.SERVICE.BETA")))
    (is equal '((:foreign-import "konbini.service.alpha"))
        (findings :uses '("KONBINI.APP")))
    (is equal '((:foreign-import "konbini.service.alpha"))
        (findings :imports '("KONBINI.PRODUCT.X")))
    ;; Once per package, even if both used and imported.
    (is equal '((:foreign-import "konbini.service.alpha"))
        (findings :uses '("KONBINI.APP") :imports '("KONBINI.APP")))
    (is equal '()
        (findings :uses '("COMMON-LISP" "KONBINI.LIB.CONFIG" "KONBINI.SERVICE.ALPHA.STORE"
                          "KONBINI.APPLE" "KONBINI.PRODUCTION")
                  :imports '("ALEXANDRIA" "KONBINI.SERVICE.ALPHA")))
    ;; "konbini.service.alpha-2" is another service, not a prefix match.
    (is equal '((:foreign-import "konbini.service.alpha"))
        (findings :uses '("KONBINI.SERVICE.ALPHA-2")))))

(define-test a-library-package-may-not-use-a-service-the-application-or-the-product
  (flet ((findings (&rest uses)
           (load-rules (observation "konbini.lib.config"
                                    :packages (list (pkg "KONBINI.LIB.CONFIG" :uses uses))))))
    (is equal '((:foreign-import "konbini.lib.config"))
        (findings "KONBINI.SERVICE.ALPHA"))
    (is equal '((:foreign-import "konbini.lib.config")) (findings "KONBINI.APP.X"))
    (is equal '((:foreign-import "konbini.lib.config")) (findings "KONBINI.PRODUCT"))
    (is equal '() (findings "KONBINI.LIB.OTHER" "COMMON-LISP" "KONBINI.LIBRARY"))))

(define-test the-application-package-is-not-judged-for-imports
  (is equal '()
      (load-rules (observation "konbini.app"
                               :packages (list (pkg "KONBINI.APP"
                                                    :uses '("KONBINI.SERVICE.ALPHA"
                                                            "KONBINI.LIB.CONFIG")))))))

(define-test a-suite-package-uses-and-imports-from-its-allowed-systems-only
  ;; ADR 0002, "Dependency rules": a suite's dependencies are its library,
  ;; konbini.lib.sqlite, Parachute and konbini.lib.test-support. A package
  ;; that test-support happens to load is not thereby the suite's to use.
  (flet ((findings (&key uses imports)
           (only :conformance-import
                 (load-findings
                  (observation "konbini.lib.http/conformance"
                               :packages (list (pkg "KONBINI.LIB.HTTP.CONFORMANCE"
                                                    :uses uses :imports imports)))))))
    (is equal '()
        (findings :uses '("COMMON-LISP" "KONBINI.LIB.HTTP")
                  :imports '("PARACHUTE" "KONBINI.LIB.HTTP.WIRE" "KONBINI.LIB.SQLITE"
                             "KONBINI.LIB.TEST-SUPPORT")))
    (is equal '((:conformance-import "konbini.lib.http/conformance")
                (:conformance-import "konbini.lib.http/conformance")
                (:conformance-import "konbini.lib.http/conformance")
                (:conformance-import "konbini.lib.http/conformance"))
        (findings :uses '("ALEXANDRIA" "KONBINI.LIB.CONFIG")
                  :imports '("SERAPEUM/ITER" "TRIVIA.LEVEL2")))
    ;; A name that only starts like an allowed one is another package.
    (is equal '((:conformance-import "konbini.lib.http/conformance")
                (:conformance-import "konbini.lib.http/conformance"))
        (findings :imports '("KONBINI.LIB.HTTP-EXTRA" "PARACHUTE-EXTRAS"))))
  (let ((finding (first (load-findings
                         (observation "konbini.lib.http/conformance/extra"
                                      :packages (list (pkg "KONBINI.LIB.HTTP.CONFORMANCE.EXTRA"
                                                           :imports '("ALEXANDRIA"))))))))
    (is eq :conformance-import (boundary-finding-rule finding))
    (is equal "package KONBINI.LIB.HTTP.CONFORMANCE.EXTRA uses or imports from ALEXANDRIA"
        (boundary-finding-detail finding)))
  ;; Any other system of the library may use them.
  (is equal '()
      (load-rules (observation "konbini.lib.http/tests"
                               :packages (list (pkg "KONBINI.LIB.HTTP.TESTS"
                                                    :uses '("ALEXANDRIA")))))))

;;; A /fixture system: values for tests, in no build profile.

(defun fixture-findings-of (&rest facts)
  "The :FIXTURE-USED-OUTSIDE-TESTS findings of FACTS, as (RULE SUBJECT)
lists. Each fact is a list of a system name and its dependencies."
  (remove-if-not
   (lambda (finding) (eq (first finding) :fixture-used-outside-tests))
   (findings-of
    (dependency-findings
     (mapcar (lambda (entry)
               (fact (first entry) "/repo/x/x.asd" :depends-on (rest entry)))
             facts)))))

(define-test only-a-tests-system-depends-on-a-fixture-system
  ;; Product code that named a fixture system would carry it into a
  ;; released image.
  (is equal '((:fixture-used-outside-tests "konbini.service.akaibu")
              (:fixture-used-outside-tests "konbini.service.akaibu/http")
              (:fixture-used-outside-tests "konbini.lib.http")
              (:fixture-used-outside-tests "konbini.app")
              (:fixture-used-outside-tests "konbini.app/full")
              (:fixture-used-outside-tests "konbini.lib.identity")
              (:fixture-used-outside-tests "konbini.lib.http/conformance")
              (:fixture-used-outside-tests "konbini.service.akaibu/tests-extra")
              (:fixture-used-outside-tests "konbini.service.akaibu/tests/extra"))
      (fixture-findings-of
       '("konbini.service.akaibu" "konbini.lib.identity/fixture")
       '("konbini.service.akaibu/http" "konbini.lib.identity/fixture")
       '("konbini.lib.http" "konbini.lib.identity/fixture")
       '("konbini.app" "konbini.lib.identity/fixture")
       '("konbini.app/full" "konbini.lib.identity/fixture")
       '("konbini.lib.identity" "konbini.lib.identity/fixture")
       '("konbini.lib.http/conformance" "konbini.lib.identity/fixture")
       '("konbini.service.akaibu/tests-extra" "konbini.lib.identity/fixture")
       '("konbini.service.akaibu/tests/extra" "konbini.lib.identity/fixture")))
  (is equal '()
      (fixture-findings-of
       '("konbini.service.akaibu/tests" "konbini.lib.identity/fixture")
       '("konbini.app/tests" "konbini.lib.identity/fixture")
       '("konbini.lib.identity/tests" "konbini.lib.identity/fixture")
       '("konbini.lib.http/tests" "konbini.lib.identity/fixture")
       ;; The fixture system itself depends on its library.
       '("konbini.lib.identity/fixture" "konbini.lib.identity")
       ;; A name that only resembles the facet is another system.
       '("konbini.service.akaibu" "konbini.lib.identity/fixtures")
       '("konbini.service.akaibu" "konbini.lib.fixture")))
  (let ((finding (first (dependency-findings
                         (list (fact "konbini.app" "/repo/x/x.asd"
                                     :depends-on '("konbini.lib.identity/fixture")))))))
    (is eq :fixture-used-outside-tests (boundary-finding-rule finding))
    (is equal "depends on konbini.lib.identity/fixture" (boundary-finding-detail finding))))

;;; A library that depends on nothing (ADR 0018, "konbini.lib.leases")

(define-test the-leases-library-depends-on-nothing
  (flet ((found (name &rest depends-on)
           (remove :library-depends-on-something (apply #'dependencies name depends-on)
                   :key #'first :test-not #'eq))
         (weakly (name &rest reaches)
           (findings-of (dependency-findings
                         (list (make-system-fact :name name :file #p"/repo/x/x.asd"
                                                 :reaches reaches))))))
    (dolist (dependency '("konbini.lib.sqlite" "konbini.lib.logging" "konbini.lib.json"
                          "serapeum" "sb-posix"))
      (is equal '((:library-depends-on-something "konbini.lib.leases"))
          (found "konbini.lib.leases" dependency))
      (is equal '((:library-depends-on-something "konbini.lib.leases"))
          (weakly "konbini.lib.leases" dependency))
      ;; a system of its own that is not for tests is held to it too
      (is equal '((:library-depends-on-something "konbini.lib.leases/extra"))
          (found "konbini.lib.leases/extra" "konbini.lib.leases" dependency)))
    (is equal '() (found "konbini.lib.leases"))
    (is equal '() (found "konbini.lib.leases/tests" "konbini.lib.leases" "parachute"
                         "konbini.lib.test-support"))
    (is equal '() (found "konbini.lib.leases/conformance" "konbini.lib.leases"
                         "konbini.lib.sqlite"))
    ;; no other library is
    (is equal '() (found "konbini.lib.idempotency" "konbini.lib.sqlite")))
  (is equal "depends on serapeum"
      (boundary-finding-detail
       (first (dependency-findings (list (fact "konbini.lib.leases" "/repo/x/x.asd"
                                               :depends-on '("serapeum"))))))))

;;; The libraries that own a table (ADR 0018, "The migration fragments and ADR 0001")

(define-test the-libraries-that-own-a-table-depend-on-little-of-the-project
  (flet ((found (name &rest depends-on)
           (remove :library-depends-on-project (apply #'dependencies name depends-on)
                   :key #'first :test-not #'eq)))
    (dolist (library '("konbini.lib.deletion" "konbini.lib.idempotency"))
      (let ((finding (list (list :library-depends-on-project library))))
        (dolist (dependency '("konbini.lib.http" "konbini.lib.http/extra" "konbini.lib.logging"
                              "konbini.lib.sqlite/extra" "konbini.app"))
          (is equal finding (found library "konbini.lib.sqlite" dependency) "~A" dependency)
          (is equal finding
              (findings-of (remove :library-depends-on-project
                                   (dependency-findings
                                    (list (make-system-fact :name library :file #p"/repo/x/x.asd"
                                                            :reaches (list dependency))))
                                   :key #'boundary-finding-rule :test-not #'eq))
              "~A" dependency)))
      ;; what each may name, and what is not the project's
      (is equal '() (found library "konbini.lib.sqlite" "serapeum" "ironclad/digest/sha256"))
      (is equal '() (found (concatenate 'string library "/tests") library "konbini.lib.http"))
      (is equal '() (found (concatenate 'string library "/conformance") library
                           "konbini.lib.test-support"))
      ;; a system of its own that is not for tests is held to it too
      (is equal (list (list :library-depends-on-project (concatenate 'string library "/extra")))
          (found (concatenate 'string library "/extra") library "konbini.lib.http")))
    ;; the key's form is the idempotency library's alone
    (is equal '() (found "konbini.lib.idempotency" "konbini.lib.http/idempotency-key"))
    (is equal '((:library-depends-on-project "konbini.lib.deletion"))
        (found "konbini.lib.deletion" "konbini.lib.http/idempotency-key"))
    (is equal '((:library-depends-on-project "konbini.lib.deletion"))
        (found "konbini.lib.deletion" "konbini.lib.idempotency"))
    ;; no other library is held to it
    (is equal '() (found "konbini.lib.openapi" "konbini.lib.http"))))

;;; The request-context constructors (ADR 0004, "Decision" and "Identity
;;; configuration and trust boundaries").

(defun identity-import-findings (system package &key uses imports)
  "The rules of the identity findings when SYSTEM's PACKAGE uses USES and
imports from IMPORTS."
  (mapcar #'boundary-finding-rule
          (remove-if-not (lambda (finding)
                           (member (boundary-finding-rule finding)
                                   '(:identity-constructor-import :identity-fixture-import)))
                         (load-findings
                          (observation system
                                       :packages (list (pkg package :uses uses
                                                                    :imports imports)))))))

(define-test only-koseki-and-the-identity-library-reach-the-context-constructor
  ;; A check that read the used packages only would let a provider import
  ;; the constructor, which is how a package normally takes one symbol.
  (is equal '(:identity-constructor-import)
      (identity-import-findings "konbini.service.akaibu" "KONBINI.SERVICE.AKAIBU"
                                :imports '("KONBINI.LIB.IDENTITY.CONSTRUCTOR")))
  (is equal '(:identity-constructor-import)
      (identity-import-findings "konbini.service.akaibu" "KONBINI.SERVICE.AKAIBU"
                                :uses '("KONBINI.LIB.IDENTITY.CONSTRUCTOR")))
  ;; Once for a package that does both.
  (is equal '(:identity-constructor-import)
      (identity-import-findings "konbini.service.akaibu/http" "KONBINI.SERVICE.AKAIBU.HTTP"
                                :uses '("KONBINI.LIB.IDENTITY.CONSTRUCTOR")
                                :imports '("KONBINI.LIB.IDENTITY.CONSTRUCTOR")))
  ;; The application, another library, and a test system that is not
  ;; Koseki's are refused too: a test takes the fixture constructor.
  (is equal '(:identity-constructor-import)
      (identity-import-findings "konbini.app" "KONBINI.APP"
                                :imports '("KONBINI.LIB.IDENTITY.CONSTRUCTOR")))
  (is equal '(:identity-constructor-import)
      (identity-import-findings "konbini.lib.http" "KONBINI.LIB.HTTP"
                                :imports '("KONBINI.LIB.IDENTITY.CONSTRUCTOR")))
  (is equal '(:identity-constructor-import)
      (identity-import-findings "konbini.service.akaibu/tests" "KONBINI.SERVICE.AKAIBU.TESTS"
                                :imports '("KONBINI.LIB.IDENTITY.CONSTRUCTOR")))
  ;; A service whose name only starts like Koseki's is another service.
  (is equal '(:identity-constructor-import)
      (identity-import-findings "konbini.service.koseki-2" "KONBINI.SERVICE.KOSEKI-2"
                                :imports '("KONBINI.LIB.IDENTITY.CONSTRUCTOR")))
  (is equal '()
      (identity-import-findings "konbini.service.koseki" "KONBINI.SERVICE.KOSEKI"
                                :imports '("KONBINI.LIB.IDENTITY.CONSTRUCTOR")))
  (is equal '()
      (identity-import-findings "konbini.service.koseki/http" "KONBINI.SERVICE.KOSEKI.HTTP"
                                :uses '("KONBINI.LIB.IDENTITY.CONSTRUCTOR")))
  (is equal '()
      (identity-import-findings "konbini.lib.identity/tests" "KONBINI.LIB.IDENTITY.TESTS"
                                :imports '("KONBINI.LIB.IDENTITY.CONSTRUCTOR")))
  ;; The fixture that authenticates in the full profile, and no other fixture.
  (is equal '()
      (identity-import-findings "konbini.service.fake-koseki/http"
                                "KONBINI.SERVICE.FAKE-KOSEKI.HTTP"
                                :imports '("KONBINI.LIB.IDENTITY.CONSTRUCTOR")))
  (is equal '(:identity-constructor-import)
      (identity-import-findings "konbini.service.fake-akaibu/http"
                                "KONBINI.SERVICE.FAKE-AKAIBU.HTTP"
                                :imports '("KONBINI.LIB.IDENTITY.CONSTRUCTOR")))
  ;; the exact name, and none that begins with it
  (is equal '(:identity-constructor-import)
      (identity-import-findings "konbini.service.fake-koseki-2"
                                "KONBINI.SERVICE.FAKE-KOSEKI-2"
                                :imports '("KONBINI.LIB.IDENTITY.CONSTRUCTOR")))
  ;; The package of the type and the policies is anyone's to use.
  (is equal '()
      (identity-import-findings "konbini.service.akaibu" "KONBINI.SERVICE.AKAIBU"
                                :uses '("KONBINI.LIB.IDENTITY")
                                :imports '("KONBINI.LIB.IDENTITY.CONSTRUCTORS")))
  (let ((finding (find :identity-constructor-import
                       (load-findings
                        (observation "konbini.service.akaibu"
                                     :packages (list (pkg "KONBINI.SERVICE.AKAIBU"
                                                          :imports '("KONBINI.LIB.IDENTITY.CONSTRUCTOR")))))
                       :key #'boundary-finding-rule)))
    (is equal "konbini.service.akaibu" (boundary-finding-subject finding))
    (is equal "package KONBINI.SERVICE.AKAIBU uses or imports from KONBINI.LIB.IDENTITY.CONSTRUCTOR"
        (boundary-finding-detail finding))))

(define-test only-test-systems-reach-the-fixture-context-constructor
  (is equal '(:identity-fixture-import)
      (identity-import-findings "konbini.service.akaibu" "KONBINI.SERVICE.AKAIBU"
                                :imports '("KONBINI.LIB.IDENTITY.FIXTURE")))
  (is equal '(:identity-fixture-import)
      (identity-import-findings "konbini.service.akaibu/http" "KONBINI.SERVICE.AKAIBU.HTTP"
                                :uses '("KONBINI.LIB.IDENTITY.FIXTURE")))
  (is equal '(:identity-fixture-import)
      (identity-import-findings "konbini.app" "KONBINI.APP"
                                :imports '("KONBINI.LIB.IDENTITY.FIXTURE")))
  ;; Koseki's product code makes real contexts, not fixture ones.
  (is equal '(:identity-fixture-import)
      (identity-import-findings "konbini.service.koseki" "KONBINI.SERVICE.KOSEKI"
                                :imports '("KONBINI.LIB.IDENTITY.FIXTURE")))
  ;; A system beside or below /tests is not the /tests system.
  (is equal '(:identity-fixture-import)
      (identity-import-findings "konbini.service.akaibu/tests-extra"
                                "KONBINI.SERVICE.AKAIBU.TESTS-EXTRA"
                                :imports '("KONBINI.LIB.IDENTITY.FIXTURE")))
  (is equal '(:identity-fixture-import)
      (identity-import-findings "konbini.service.akaibu/tests/extra"
                                "KONBINI.SERVICE.AKAIBU.TESTS.EXTRA"
                                :imports '("KONBINI.LIB.IDENTITY.FIXTURE")))
  ;; A library whose name only starts like the identity library's is
  ;; another library.
  (is equal '(:identity-constructor-import :identity-fixture-import)
      (identity-import-findings "konbini.lib.identity-extra" "KONBINI.LIB.IDENTITY-EXTRA"
                                :imports '("KONBINI.LIB.IDENTITY.CONSTRUCTOR"
                                           "KONBINI.LIB.IDENTITY.FIXTURE")))
  ;; The fixture system takes the constructor.
  (is equal '()
      (identity-import-findings "konbini.lib.identity/fixture" "KONBINI.LIB.IDENTITY.FIXTURE"
                                :imports '("KONBINI.LIB.IDENTITY.CONSTRUCTOR")))
  (is equal '()
      (identity-import-findings "konbini.service.akaibu/tests" "KONBINI.SERVICE.AKAIBU.TESTS"
                                :imports '("KONBINI.LIB.IDENTITY.FIXTURE")))
  (is equal '()
      (identity-import-findings "konbini.app/tests" "KONBINI.APP.TESTS"
                                :uses '("KONBINI.LIB.IDENTITY.FIXTURE")))
  (is equal '()
      (identity-import-findings "konbini.lib.identity" "KONBINI.LIB.IDENTITY.FIXTURE"
                                :imports '("KONBINI.LIB.IDENTITY.CONSTRUCTOR"
                                           "KONBINI.LIB.IDENTITY.FIXTURE")))
  ;; Both at once are two findings.
  (is equal '(:identity-constructor-import :identity-fixture-import)
      (identity-import-findings "konbini.service.akaibu" "KONBINI.SERVICE.AKAIBU"
                                :imports '("KONBINI.LIB.IDENTITY.CONSTRUCTOR"
                                           "KONBINI.LIB.IDENTITY.FIXTURE"))))

(define-test a-package-may-not-export-symbols-of-another-project-owner
  (flet ((findings (system package &rest exports)
           (load-rules (observation system :packages (list (pkg package :exports exports))))))
    (is equal '((:foreign-export "konbini.service.alpha"))
        (findings "konbini.service.alpha" "KONBINI.SERVICE.ALPHA"
                  "KONBINI.SERVICE.ALPHA" "KONBINI.LIB.CONFIG"))
    (is equal '((:foreign-export "konbini.service.alpha"))
        (findings "konbini.service.alpha" "KONBINI.SERVICE.ALPHA" "KONBINI.SERVICE.ALPHA-2"))
    (is equal '((:foreign-export "konbini.service.alpha/http"))
        (findings "konbini.service.alpha/http" "KONBINI.SERVICE.ALPHA.HTTP" "KONBINI.APP"))
    (is equal '((:foreign-export "konbini.lib.config"))
        (findings "konbini.lib.config" "KONBINI.LIB.CONFIG" "KONBINI.PRODUCT.X"))
    (is equal '((:foreign-export "konbini.app"))
        (findings "konbini.app" "KONBINI.APP" "KONBINI.SERVICE.ALPHA"))
    ;; Its owner's own packages, and packages of no project owner, are fine:
    ;; re-exporting COMMON-LISP or a library's symbols breaks no boundary.
    (is equal '()
        (findings "konbini.service.alpha" "KONBINI.SERVICE.ALPHA"
                  "KONBINI.SERVICE.ALPHA" "KONBINI.SERVICE.ALPHA.STORE"
                  "COMMON-LISP" "ALEXANDRIA" "SERAPEUM" "KONBINI.APPLE" "KONBINI.ROGUE"))
    (is equal '()
        (findings "konbini.app/tests" "KONBINI.APP.TESTS" "KONBINI.APP" "PARACHUTE"))))

;;; A whole healthy tree

(define-test a-healthy-tree-yields-no-finding
  (let* ((facts
           (list
            (fact "konbini.product" "/repo/konbini.product.asd"
                  :depends-on '("konbini.app/full"))
            (fact "konbini.product/tests" "/repo/konbini.product.asd"
                  :depends-on '("konbini.app/tests"))
            (fact "konbini.app" "/repo/apps/konbini/konbini.app.asd"
                  :depends-on '("konbini.lib.config" "konbini.service.alpha")
                  :component-files '("/repo/apps/konbini/src/app.lisp"))
            (fact "konbini.app/full" "/repo/apps/konbini/konbini.app.asd"
                  :depends-on '("konbini.app" "konbini.service.alpha/http"))
            (fact "konbini.app/tests" "/repo/apps/konbini/konbini.app.asd"
                  :depends-on '("konbini.app" "parachute"))
            (fact "konbini.service.spine-store"
                  "/repo/apps/konbini/tests/fixtures/spine-store/konbini.service.spine-store.asd"
                  :depends-on '("konbini.lib.config")
                  :component-files
                  '("/repo/apps/konbini/tests/fixtures/spine-store/src/store.lisp"))
            (fact "konbini.service.spine-echo"
                  "/repo/apps/konbini/tests/fixtures/spine-echo/konbini.service.spine-echo.asd"
                  :depends-on '("konbini.lib.config"))
            (fact "konbini.service.alpha" *alpha*
                  :depends-on '("alexandria" "konbini.lib.config")
                  :component-files '("/repo/services/alpha/src/a.lisp"))
            (fact "konbini.service.alpha/http" *alpha*
                  :depends-on '("konbini.service.alpha"))
            (fact "konbini.service.alpha/tests" *alpha*
                  :depends-on '("konbini.service.alpha/http" "parachute"))
            (fact "konbini.lib.config" "/repo/libraries/config/konbini.lib.config.asd"
                  :depends-on '("alexandria")
                  :component-files '("/repo/libraries/config/src/c.lisp"))
            (fact "konbini.lib.config/tests" "/repo/libraries/config/konbini.lib.config.asd"
                  :depends-on '("konbini.lib.config" "konbini.lib.test-support"))
            (fact "konbini.lib.test-support"
                  "/repo/libraries/test-support/konbini.lib.test-support.asd")
            (fact "konbini.lib.test-support/tests"
                  "/repo/libraries/test-support/konbini.lib.test-support.asd"
                  :depends-on '("konbini.lib.test-support" "parachute"))
            (fact "konbini.lib.unwired"
                  "/repo/libraries/test-support/tests/fixtures/konbini.lib.unwired.asd")))
         (files (remove-duplicates (mapcar #'system-fact-file facts) :test #'equal)))
    (is equal '() (findings-of (layout-findings facts files *root*)))
    (is equal '() (findings-of (dependency-findings facts)))
    (is = 13 (length (load-plan facts)))
    (is equal '("konbini.service.alpha/tests" :test)
        (find "konbini.service.alpha/tests" (load-plan facts) :key #'first :test #'string=))))

(define-test boundary-finding-text-is-one-line
  (is equal "sibling-service: a: depends on b"
      (boundary-finding-text (make-boundary-finding :rule :sibling-service :subject "a"
                                                    :detail "depends on b"))))

;;; The source reader stays out of the binary (Phase 2 plan, decision 17): no
;;; application or profile system reaches cl-libyaml.

(defun binary-findings-of (facts &optional (external (constantly '())))
  "The (RULE SUBJECT) lists of the binary findings of FACTS, each a list
(NAME DEPENDENCY...)."
  (findings-of
   (binary-findings (mapcar (lambda (entry)
                              (fact (first entry) "/repo/x/x.asd" :depends-on (rest entry)))
                            facts)
                    external)))

(define-test an-application-that-reaches-cl-libyaml-is-found
  (is equal '((:binary-reaches-libyaml "konbini.app"))
      (binary-findings-of '(("konbini.app" "cl-libyaml"))))
  (is equal '((:binary-reaches-libyaml "konbini.app/full"))
      (binary-findings-of '(("konbini.app/full" "konbini.lib.openapi/source")
                            ("konbini.lib.openapi/source" "cffi" "cl-libyaml"))))
  ;; through several project systems, and through one that is not the project's
  (is equal '((:binary-reaches-libyaml "konbini.app"))
      (binary-findings-of '(("konbini.app" "konbini.lib.a")
                            ("konbini.lib.a" "konbini.lib.b")
                            ("konbini.lib.b" "cl-libyaml"))))
  (is equal '((:binary-reaches-libyaml "konbini.app"))
      (binary-findings-of '(("konbini.app" "third-party"))
                          (lambda (name)
                            (if (string= name "third-party") '("cl-libyaml") '()))))
  (let ((finding (first (binary-findings (list (fact "konbini.app" "/repo/x/x.asd"
                                                     :depends-on '("konbini.lib.a"))
                                               (fact "konbini.lib.a" "/repo/x/x.asd"
                                                     :depends-on '("cl-libyaml")))
                                         (constantly '())))))
    (is equal "its dependencies reach cl-libyaml through konbini.lib.a"
        (boundary-finding-detail finding))))

(define-test what-is-no-part-of-a-binary-may-reach-cl-libyaml
  (is equal '()
      (binary-findings-of '(("konbini.app/tests" "cl-libyaml")
                            ("konbini.lib.openapi/source" "cl-libyaml")
                            ("konbini.lib.openapi/tests" "konbini.lib.openapi/source")
                            ("konbini.app" "konbini.lib.openapi")
                            ("konbini.lib.openapi" "konbini.lib.json"))))
  ;; a cycle of dependencies ends
  (is equal '()
      (binary-findings-of '(("konbini.app" "konbini.lib.a")
                            ("konbini.lib.a" "konbini.app")))))

(define-test a-dependency-already-searched-does-not-end-the-search-of-its-siblings
  ;; konbini.lib.c is searched under konbini.lib.a; under konbini.lib.b it is
  ;; met again, with the way to cl-libyaml after it.
  (is equal '((:binary-reaches-libyaml "konbini.app"))
      (binary-findings-of '(("konbini.app" "konbini.lib.a" "konbini.lib.b")
                            ("konbini.lib.a" "konbini.lib.c")
                            ("konbini.lib.c")
                            ("konbini.lib.b" "konbini.lib.c" "cl-libyaml")))))

;;; The dependency closure of a binary (ADR 0002, "Dependency-boundary
;;; checks"; CD-05): what a profile or a /standalone system builds holds no
;;; /tests, /fixture or /conformance system and no Parachute.

(defun closure-facts (entries)
  "The facts of ENTRIES, each a list (NAME DEPENDS-ON REACHES)."
  (mapcar (lambda (entry)
            (destructuring-bind (name &optional depends-on reaches) entry
              (make-system-fact :name name :file #p"/repo/x/x.asd"
                                :depends-on depends-on :reaches reaches)))
          entries))

(defun closure-findings-of (entries &optional (external (constantly '())))
  (findings-of (closure-findings (closure-facts entries) external)))

(define-test a-binary-whose-closure-holds-test-code-is-found
  (dolist (name '("konbini.service.a/tests" "konbini.lib.b/fixture" "konbini.lib.b/conformance"
                  "konbini.lib.b/conformance/extra" "parachute"))
    (is equal '((:closure-holds-test-code "konbini.app/full"))
        (closure-findings-of `(("konbini.app/full" ("konbini.service.a"))
                               ("konbini.service.a" ("konbini.lib.b"))
                               ("konbini.lib.b" (,name))))))
  ;; a /standalone system is a binary too, and the application itself
  (is equal '((:closure-holds-test-code "konbini.app"))
      (closure-findings-of '(("konbini.app" ("konbini.lib.b/fixture")))))
  (is equal '((:closure-holds-test-code "konbini.service.a/standalone"))
      (closure-findings-of '(("konbini.service.a/standalone" ("parachute"))))))

(define-test the-closure-follows-what-the-facts-reach-and-other-systems
  ;; REACHES holds the weak and :IN-ORDER-TO dependencies; a system that is
  ;; not the project's is asked about.
  (is equal '((:closure-holds-test-code "konbini.app/full"))
      (closure-findings-of '(("konbini.app/full" () ("konbini.lib.b/fixture")))))
  (is equal '((:closure-holds-test-code "konbini.app/full"))
      (closure-findings-of '(("konbini.app/full" ("third-party")))
                           (lambda (name)
                             (if (string= name "third-party") '("parachute") '()))))
  (let ((finding (first (closure-findings
                         (closure-facts '(("konbini.app/full" ("konbini.lib.a"))
                                          ("konbini.lib.a" ("konbini.lib.b/fixture"))))
                         (constantly '())))))
    (is equal "its closure holds konbini.lib.b/fixture through konbini.lib.a"
        (and finding (boundary-finding-detail finding)))))

(define-test a-closure-without-test-code-is-not-found-for-where-its-systems-live
  ;; The fakes of the profiles live under tests/fixtures/ (decision 22 of the
  ;; Phase 2 plan) and are judged by name alone; a cycle ends; test systems,
  ;; libraries and services are not binaries.
  (is equal '()
      (closure-findings-of
       '(("konbini.app/full" ("konbini.service.fake-x" "konbini.service.fake-x/http"))
         ("konbini.service.fake-x" ("konbini.lib.a"))
         ("konbini.service.fake-x/http" ("konbini.service.fake-x"))
         ("konbini.lib.a" ("konbini.app/full"))
         ("konbini.app/tests" ("parachute" "konbini.lib.b/fixture"))
         ("konbini.service.fake-x/tests" ("parachute"))))))

;;; Every compiled provider is represented (ADR 0002, "Profile and activation
;;; checks"; CD-01), and loading one changes no router ("Load-side-effect
;;; checks"; CD-02).

(defun profile-findings-of (closure packages &key build-only (status 0) changes)
  "The (RULE SUBJECT) lists of one profile konbini.app/probe, whose system
depends on CLOSURE and whose capabilities' manifests are in PACKAGES."
  (findings-of
   (profile-findings
    (closure-facts `(("konbini.app/probe" ,closure)))
    (list (make-profile-declaration :system "konbini.app/probe" :package "X" :factory "Y"
                                    :build-only build-only))
    (list (make-profile-observation :system "konbini.app/probe" :status status
                                    :manifest-packages packages :router-changes changes))
    (constantly '()))))

(define-test a-compiled-http-system-that-no-capability-names-is-found
  (is equal '((:provider-not-represented "konbini.app/probe"))
      (profile-findings-of '("konbini.service.a/http") '()))
  ;; The match is by the whole system name: a capability that names the
  ;; primary system, or another system of the service, does not stand for
  ;; its /http system.
  (is equal '((:provider-not-represented "konbini.app/probe"))
      (profile-findings-of '("konbini.service.a" "konbini.service.a/http")
                           '("KONBINI.SERVICE.A")))
  (is equal '((:provider-not-represented "konbini.app/probe"))
      (profile-findings-of '("konbini.service.a/http") '("KONBINI.SERVICE.A.ADMIN-HTTP")))
  (is equal '((:provider-not-represented "konbini.app/probe"))
      (profile-findings-of '("konbini.service.a/http" "konbini.service.b/http")
                           '("KONBINI.SERVICE.A.HTTP")))
  (is equal '()
      (profile-findings-of '("konbini.service.a/http") '("KONBINI.SERVICE.A.HTTP")))
  (is equal '()
      (profile-findings-of '("konbini.service.a/http") '("KONBINI.SERVICE.A.HTTP.ROUTES"))))

(define-test a-build-only-provider-is-marked-and-a-stale-mark-is-found
  (is equal '()
      (profile-findings-of '("konbini.service.a/http") '()
                           :build-only '("konbini.service.a/http")))
  (is equal '((:build-only-marker-stale "konbini.app/probe"))
      (profile-findings-of '() '() :build-only '("konbini.service.a/http")))
  (is equal '((:build-only-marker-stale "konbini.app/probe"))
      (profile-findings-of '("konbini.service.a/http") '("KONBINI.SERVICE.A.HTTP")
                           :build-only '("konbini.service.a/http"))))

(define-test a-load-that-changes-what-a-router-reads-is-found
  (is equal '((:load-changes-router "konbini.app/probe"))
      (profile-findings-of '() '() :changes '(("konbini.service.a/http" "KONBINI.APP::X value"))))
  (is equal '((:load-failed "konbini.app/probe"))
      (profile-findings-of '("konbini.service.a/http") '() :status 1)))

(define-test a-profile-system-without-a-declaration-is-found
  (is equal '((:profile-not-declared "konbini.app/extra"))
      (findings-of (profile-findings (closure-facts '(("konbini.app") ("konbini.app/extra")
                                                      ("konbini.app/tests")))
                                     '() '() (constantly '())))))

(define-test a-weak-dependency-of-the-project-on-cl-libyaml-is-found
  (is equal '((:binary-reaches-libyaml "konbini.app/full"))
      (findings-of (binary-findings (closure-facts '(("konbini.app/full" () ("cl-libyaml"))))
                                    (constantly '())))))

(define-test every-http-facet-of-a-service-is-a-provider
  (dolist (facet '("http-admin" "http/admin"))
    (let ((name (concatenate 'string "konbini.service.a/" facet)))
      (is equal '((:provider-not-represented "konbini.app/probe"))
          (profile-findings-of (list name) '()))
      ;; Naming its /http sibling does not stand for it.
      (is equal '((:provider-not-represented "konbini.app/probe"))
          (profile-findings-of (list name "konbini.service.a/http")
                               '("KONBINI.SERVICE.A.HTTP")))))
  (is equal '()
      (profile-findings-of '("konbini.service.a/http-admin") '("KONBINI.SERVICE.A.HTTP-ADMIN")))
  (is equal '()
      (profile-findings-of '("konbini.service.a/http/admin") '("KONBINI.SERVICE.A.HTTP.ADMIN")))
  ;; No facet of its own: a package below .HTTP belongs to /http.
  (is equal '()
      (profile-findings-of '("konbini.service.a/http") '("KONBINI.SERVICE.A.HTTP.ADMIN")))
  ;; A facet that only starts with the letters is none.
  (is equal '()
      (profile-findings-of '("konbini.service.a/httpd") '())))

(define-test a-project-system-name-is-all-lower-case
  (dolist (name '("konbini.service.a/Tests" "Konbini.service.a"))
    (is equal (list (list :system-name-case name))
        (only :system-name-case
              (layout (fact name "/repo/services/a/konbini.service.a.asd")))))
  (is equal '()
      (only :system-name-case
            (layout (fact "konbini.service.a/tests" "/repo/services/a/konbini.service.a.asd")))))

;;; A provider supplies a manifest and owns no route or listener (ADR 0003,
;;; acceptance criterion 5): no service system names the server or the router.

(defun server-findings-of (entries)
  "The :SERVICE-DEPENDS-ON-SERVER findings of the facts ENTRIES, as for
CLOSURE-FACTS."
  (only :service-depends-on-server (dependency-findings (closure-facts entries))))

(define-test a-service-may-not-depend-on-the-server-or-the-router
  (dolist (server '("hunchentoot" "ningle" "myway" "clack" "clack-handler-hunchentoot" "clack/util"
                    "lack" "lack-component" "lack/request"))
    (dolist (name '("konbini.service.a" "konbini.service.a/http" "konbini.service.a/standalone"))
      (is equal (list (list :service-depends-on-server name))
          (server-findings-of (list (list name (list server)))))
      ;; a weak or an :IN-ORDER-TO edge too
      (is equal (list (list :service-depends-on-server name))
          (server-findings-of (list (list name '() (list server))))))))

(define-test only-a-service-that-names-the-server-itself-is-found
  ;; Test systems, libraries and the application may; a service reaches
  ;; Ningle through konbini.lib.http; and other names are no server.
  (is equal '()
      (server-findings-of '(("konbini.service.a/tests" ("hunchentoot" "clack"))
                            ("konbini.service.a/fixture" ("ningle"))
                            ("konbini.service.a/conformance" ("lack"))
                            ("konbini.lib.http" ("ningle" "lack-component" "myway"))
                            ("konbini.app" ("hunchentoot" "clack-handler-hunchentoot"))
                            ("konbini.service.a/http" ("konbini.lib.http"))
                            ("konbini.service.a" ("clackety" "lacquer" "hunchentoot-errors"))))))
