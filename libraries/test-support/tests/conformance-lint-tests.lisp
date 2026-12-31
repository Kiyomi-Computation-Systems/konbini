(in-package #:konbini.lib.test-support.tests)

;;;; The conformance lint (Phase 2 plan, WP10; ADR 0002, "Conformance
;;;; checks", bullets 2 and 4; ADR 0018, AC 7). The pure core is tested on
;;;; values; the shell on temporary fixture trees at the end of the file.
;;;; Helpers of this file are prefixed LINT-.

(defun lint-row (service group adapter)
  "One row of the assignment."
  (make-conformance-assignment :service service :group group :adapter adapter))

(defun lint-summary (findings)
  "FINDINGS as a list of (FILE RULE SUBJECT) lists, in their order."
  (mapcar (lambda (finding)
            (list (lint-finding-file finding) (lint-finding-rule finding)
                  (lint-finding-subject finding)))
          findings))

;;; The pure core

(defun lint-run (service group adapter &key (package "KONBINI.SERVICE.AKAIBU.TESTS")
                                         (cases '("holds")))
  "A CONFORMANCE-RUN of SERVICE, GROUP and ADAPTER in PACKAGE, with CASES."
  (make-conformance-run :service service :group group :adapter adapter
                        :package-name package :case-names cases))

(defun lint-suite (system &rest groups)
  "A suite as an alist entry: SYSTEM and its groups, each a list (NAME CASE...)."
  (cons system groups))

(defun lint-service (service &key depended consumed runs
                               (test-package "KONBINI.SERVICE.AKAIBU.TESTS"))
  "A SERVICE-CONFORMANCE of SERVICE; RUNS are CONFORMANCE-RUNs."
  (make-service-conformance
   :service service :suites-depended-on depended :suites-of-consumed-libraries consumed
   :runs runs :test-package test-package))

(defun lint-http-suite (&rest groups)
  (apply #'lint-suite "konbini.lib.http/conformance"
         (or groups (list (list "request-stage-order" "holds")))))

(defun lint-akaibu-run (group adapter &rest options)
  (apply #'lint-run "akaibu" group adapter options))

(defun lint-rules (findings)
  "FINDINGS as a list of (FILE RULE SUBJECT) lists, in their order."
  (lint-summary findings))

(define-test lint-an-assigned-run-the-service-does-not-create-is-a-finding
  ;; The starting test of WP10.
  (is equal '(("services/akaibu" "conformance-run/missing" "request-stage-order/service"))
      (lint-summary
       (conformance-lint-findings
        (list (lint-row "akaibu" "request-stage-order" "service"))
        (list (lint-service "akaibu"))))))

(define-test lint-a-service-that-runs-everything-it-is-assigned-has-no-finding
  (let ((suite (lint-http-suite '("request-stage-order" "holds")
                                '("deletion-participant" "holds"))))
    (is equal '()
        (lint-summary
         (conformance-lint-findings
          (list (lint-row "akaibu" "request-stage-order" "service")
                (lint-row "akaibu" "deletion-participant" "service"))
          (list (lint-service "akaibu" :depended (list suite) :consumed (list suite)
                                       :runs (list (lint-akaibu-run "deletion-participant"
                                                                    "service")
                                                   (lint-akaibu-run "request-stage-order"
                                                                    "service")))))))))

(define-test lint-a-run-of-the-right-group-under-the-wrong-label-is-not-the-assigned-run
  ;; The watched failure of the plan: a lint that compares groups and not
  ;; adapters takes this run for the assigned one.
  (is equal '(("services/akaibu" "conformance-run/missing" "request-stage-order/service")
              ("services/akaibu" "conformance-run/unassigned" "request-stage-order/wrong label"))
      (lint-summary
       (conformance-lint-findings
        (list (lint-row "akaibu" "request-stage-order" "service"))
        (list (lint-service "akaibu" :depended (list (lint-http-suite))
                                     :runs (list (lint-akaibu-run "request-stage-order"
                                                                  "wrong label"))))))))

(define-test lint-a-run-of-a-group-the-assignment-does-not-give-the-service-is-unassigned
  (is equal '(("services/akaibu" "conformance-run/unassigned" "idempotency-gate/service"))
      (lint-summary
       (conformance-lint-findings
        (list (lint-row "akaibu" "request-stage-order" "service")
              (lint-row "koseki" "idempotency-gate" "service"))
        (list (lint-service
               "akaibu"
               :depended (list (lint-http-suite '("request-stage-order" "holds")
                                                '("idempotency-gate" "holds")))
               :runs (list (lint-akaibu-run "idempotency-gate" "service")
                           (lint-akaibu-run "request-stage-order" "service"))))))))

(define-test lint-a-suite-the-tests-depend-on-and-never-run-is-a-finding
  (is equal '(("services/akaibu" "conformance-run/suite-not-run" "konbini.lib.http/conformance"))
      (lint-summary
       (conformance-lint-findings
        (list (lint-row "akaibu" "deletion-participant" "service"))
        (list (lint-service
               "akaibu"
               :depended (list (lint-http-suite)
                               (lint-suite "other" '("deletion-participant" "holds")))
               :runs (list (lint-akaibu-run "deletion-participant" "service")))))))
  (is equal '()
      (lint-summary
       (conformance-lint-findings
        (list (lint-row "akaibu" "request-stage-order" "service"))
        (list (lint-service "akaibu" :depended (list (lint-http-suite))
                                     :runs (list (lint-akaibu-run "request-stage-order"
                                                                  "service"))))))))

(define-test lint-one-genuine-run-of-any-group-of-the-suite-is-enough-for-suite-not-run
  (is equal '()
      (lint-summary
       (conformance-lint-findings
        (list (lint-row "akaibu" "b" "service"))
        (list (lint-service "akaibu"
                            :depended (list (lint-suite "suite" '("a" "holds") '("b" "holds")))
                            :runs (list (lint-akaibu-run "b" "service"))))))))

(define-test lint-a-suite-with-no-groups-is-never-not-run-and-never-wants-an-assignment
  (is equal '()
      (lint-summary
       (conformance-lint-findings
        '()
        (list (lint-service "akaibu" :depended (list (lint-suite "empty"))
                                     :consumed (list (lint-suite "empty"))))))))

(define-test lint-a-consumed-library-with-no-row-for-the-service-is-a-finding
  (is equal '(("services/akaibu" "conformance-run/no-assignment" "konbini.lib.http/conformance"))
      (lint-summary
       (conformance-lint-findings
        '()
        (list (lint-service "akaibu" :consumed (list (lint-http-suite)))))))
  (is equal '()
      (lint-summary
       (conformance-lint-findings
        (list (lint-row "akaibu" "request-stage-order" "service"))
        (list (lint-service "akaibu" :consumed (list (lint-http-suite))
                                     :depended (list (lint-http-suite))
                                     :runs (list (lint-akaibu-run "request-stage-order"
                                                                  "service"))))))))

(define-test lint-the-row-of-another-service-does-not-satisfy-no-assignment
  (is equal '(("services/akaibu" "conformance-run/no-assignment" "konbini.lib.http/conformance"))
      (lint-summary
       (conformance-lint-findings
        (list (lint-row "koseki" "request-stage-order" "service"))
        (list (lint-service "akaibu" :consumed (list (lint-http-suite))))))))

(define-test lint-a-row-naming-a-group-of-another-suite-does-not-satisfy-no-assignment
  (is equal '(("services/akaibu" "conformance-run/missing" "deletion-participant/service")
              ("services/akaibu" "conformance-run/no-assignment" "konbini.lib.http/conformance"))
      (lint-summary
       (conformance-lint-findings
        (list (lint-row "akaibu" "deletion-participant" "service"))
        (list (lint-service "akaibu" :consumed (list (lint-http-suite))))))))

(define-test lint-a-run-of-another-suites-group-does-not-satisfy-suite-not-run
  (is equal '(("services/akaibu" "conformance-run/suite-not-run" "suite-one"))
      (lint-summary
       (conformance-lint-findings
        (list (lint-row "akaibu" "other-group" "service"))
        (list (lint-service "akaibu"
                            :depended (list (lint-suite "suite-one" '("one-group" "holds"))
                                            (lint-suite "suite-two" '("other-group" "holds")))
                            :runs (list (lint-akaibu-run "other-group" "service"))))))))

(define-test lint-a-homemade-group-of-the-suites-name-is-not-the-suites-group
  ;; The group's name is the suite's and its cases are not. The run is not
  ;; genuine: it is no run of the assigned group, and no run of the suite.
  (is equal '(("services/akaibu" "conformance-run/missing" "request-stage-order/service")
              ("services/akaibu" "conformance-run/not-the-suites-group"
               "request-stage-order/service")
              ("services/akaibu" "conformance-run/suite-not-run" "konbini.lib.http/conformance"))
      (lint-summary
       (conformance-lint-findings
        (list (lint-row "akaibu" "request-stage-order" "service"))
        (list (lint-service "akaibu" :depended (list (lint-http-suite))
                                     :runs (list (lint-akaibu-run "request-stage-order" "service"
                                                                  :cases '("my own case"))))))))
  ;; the same cases in another order are another group
  (is equal '("conformance-run/missing" "conformance-run/not-the-suites-group"
              "conformance-run/suite-not-run")
      (mapcar #'second
              (lint-summary
               (conformance-lint-findings
                (list (lint-row "akaibu" "request-stage-order" "service"))
                (list (lint-service
                       "akaibu"
                       :depended (list (lint-http-suite '("request-stage-order" "a" "b")))
                       :runs (list (lint-akaibu-run "request-stage-order" "service"
                                                    :cases '("b" "a"))))))))))

(define-test lint-a-homemade-group-without-the-suite-dependency-is-not-the-suites-group
  (is equal '(("services/akaibu" "conformance-run/missing" "request-stage-order/service")
              ("services/akaibu" "conformance-run/not-the-suites-group"
               "request-stage-order/service"))
      (lint-summary
       (conformance-lint-findings
        (list (lint-row "akaibu" "request-stage-order" "service"))
        (list (lint-service "akaibu" :runs (list (lint-akaibu-run "request-stage-order"
                                                                  "service"))))))))

(define-test lint-a-run-twice-is-repeated
  (is equal '(("services/akaibu" "conformance-run/repeated" "request-stage-order/service")
              ("services/akaibu" "conformance-run/wrong-package" "request-stage-order/service"))
      (lint-summary
       (conformance-lint-findings
        (list (lint-row "akaibu" "request-stage-order" "service"))
        (list (lint-service
               "akaibu" :depended (list (lint-http-suite))
                        :runs (list (lint-akaibu-run "request-stage-order" "service")
                                    (lint-akaibu-run "request-stage-order" "service"
                                                     :package "ELSEWHERE")))))))
  (is equal '(("services/akaibu" "conformance-run/repeated" "request-stage-order/service")
              ("services/akaibu" "conformance-run/wrong-service" "request-stage-order/service"))
      (lint-summary
       (conformance-lint-findings
        (list (lint-row "akaibu" "request-stage-order" "service"))
        (list (lint-service
               "akaibu" :depended (list (lint-http-suite))
                        :runs (list (lint-akaibu-run "request-stage-order" "service")
                                    (lint-run "koseki" "request-stage-order" "service"))))))))

(define-test lint-a-run-labelled-for-another-service-is-wrong-service-and-not-the-assigned-run
  (is equal '(("services/akaibu" "conformance-run/missing" "request-stage-order/service")
              ("services/akaibu" "conformance-run/wrong-service" "request-stage-order/service"))
      (lint-summary
       (conformance-lint-findings
        (list (lint-row "akaibu" "request-stage-order" "service"))
        (list (lint-service "akaibu" :depended (list (lint-http-suite))
                                     :runs (list (lint-run "koseki" "request-stage-order"
                                                           "service"))))))))

(define-test lint-a-run-in-another-package-is-wrong-package-and-not-the-assigned-run
  (is equal '(("services/akaibu" "conformance-run/missing" "request-stage-order/service")
              ("services/akaibu" "conformance-run/wrong-package" "request-stage-order/service"))
      (lint-summary
       (conformance-lint-findings
        (list (lint-row "akaibu" "request-stage-order" "service"))
        (list (lint-service "akaibu" :depended (list (lint-http-suite))
                                     :runs (list (lint-akaibu-run
                                                  "request-stage-order" "service"
                                                  :package "COMMON-LISP-USER"))))))))

(define-test lint-two-suites-that-share-a-group-name-are-a-finding
  (is equal '(("services/akaibu" "conformance-suite/duplicate-group" "shared"))
      (lint-summary
       (conformance-lint-findings
        (list (lint-row "akaibu" "shared" "service"))
        (list (lint-service "akaibu"
                            :depended (list (lint-suite "one" '("shared" "holds")))
                            :consumed (list (lint-suite "two" '("shared" "holds")))
                            :runs (list (lint-akaibu-run "shared" "service"))))))))

(define-test lint-one-suite-named-twice-does-not-duplicate-its-groups
  (is equal '()
      (lint-summary
       (conformance-lint-findings
        (list (lint-row "akaibu" "request-stage-order" "service"))
        (list (lint-service "akaibu" :depended (list (lint-http-suite))
                                     :consumed (list (lint-http-suite))
                                     :runs (list (lint-akaibu-run "request-stage-order"
                                                                  "service"))))))))

(define-test lint-a-service-of-the-assignment-that-is-not-among-the-services-is-no-finding
  ;; Phase 2: no service exists yet, and the assignment names four.
  (is equal '()
      (lint-summary
       (conformance-lint-findings
        (list (lint-row "koseki" "request-stage-order" "service")
              (lint-row "tenki" "idempotency-gate" "service"))
        '())))
  (is equal '()
      (lint-summary
       (conformance-lint-findings
        (list (lint-row "koseki" "request-stage-order" "service"))
        (list (lint-service "akaibu"))))))

(define-test lint-the-rules-are-independent-of-each-other
  (is equal '(("services/akaibu" "conformance-run/missing" "deletion-participant/service")
              ("services/akaibu" "conformance-run/missing" "request-stage-order/service")
              ("services/akaibu" "conformance-run/no-assignment" "consumed")
              ("services/akaibu" "conformance-run/not-the-suites-group" "stray-group/service")
              ("services/akaibu" "conformance-run/not-the-suites-group" "stray-group/service")
              ("services/akaibu" "conformance-run/repeated" "stray-group/service")
              ("services/akaibu" "conformance-run/suite-not-run" "depended")
              ("services/akaibu" "conformance-run/unassigned" "stray-group/service")
              ("services/akaibu" "conformance-run/wrong-package" "stray-group/service")
              ("services/akaibu" "conformance-run/wrong-service" "stray-group/service")
              ("services/akaibu" "conformance-suite/duplicate-group" "shared"))
      (lint-summary
       (conformance-lint-findings
        (list (lint-row "akaibu" "deletion-participant" "service")
              (lint-row "akaibu" "request-stage-order" "service"))
        (list (lint-service
               "akaibu"
               :depended (list (lint-suite "depended" '("request-stage-order" "holds")
                                           '("shared" "holds")))
               :consumed (list (lint-suite "consumed" '("never-assigned" "holds")
                                           '("shared" "holds")))
               :runs (list (lint-akaibu-run "stray-group" "service" :package "ELSEWHERE")
                           (lint-run "koseki" "stray-group" "service"))))))))

(define-test lint-findings-come-in-order-whatever-the-order-of-the-input
  (let* ((assignments (list (lint-row "tenki" "a" "x") (lint-row "akaibu" "b" "y")
                            (lint-row "akaibu" "a" "z") (lint-row "akaibu" "a" "y")))
         (services (list (lint-service "tenki" :runs (list (lint-run "tenki" "c" "x")))
                         (lint-service "akaibu" :runs (list (lint-akaibu-run "c" "w")
                                                            (lint-akaibu-run "b" "y2")))
                         (lint-service "koseki" :runs (list (lint-run "koseki" "c" "w")))))
         (expected (lint-summary (conformance-lint-findings assignments services))))
    (is equal '("conformance-run/missing" "conformance-run/missing" "conformance-run/missing"
                "conformance-run/not-the-suites-group" "conformance-run/not-the-suites-group"
                "conformance-run/unassigned" "conformance-run/unassigned"
                "conformance-run/not-the-suites-group" "conformance-run/unassigned"
                "conformance-run/missing" "conformance-run/not-the-suites-group"
                "conformance-run/unassigned")
        (mapcar #'second expected))
    (is equal (list "services/akaibu" "services/akaibu" "services/akaibu" "services/akaibu"
                    "services/akaibu" "services/akaibu" "services/akaibu"
                    "services/koseki" "services/koseki"
                    "services/tenki" "services/tenki" "services/tenki")
        (mapcar #'first expected))
    (is equal expected
        (lint-summary (conformance-lint-findings (reverse assignments) (reverse services))))
    (is equal expected
        (lint-summary (conformance-lint-findings
                       (list (second assignments) (fourth assignments)
                             (first assignments) (third assignments))
                       (list (second services) (third services) (first services)))))))

(define-test lint-it-changes-nothing-it-was-given
  (let* ((assignments (list (lint-row "akaibu" "b" "y") (lint-row "akaibu" "a" "y")))
         (services (list (lint-service "tenki")
                         (lint-service "akaibu" :runs (list (lint-akaibu-run "c" "w")))))
         (assignments-before (copy-list assignments))
         (services-before (copy-list services)))
    (conformance-lint-findings assignments services)
    (is equal assignments-before assignments)
    (is equal services-before services)))

(define-test lint-a-finding-prints-the-service-the-rule-and-the-run
  (let ((text (lint-finding-text
               (first (conformance-lint-findings
                       (list (lint-row "akaibu" "request-stage-order" "service"))
                       (list (lint-service "akaibu")))))))
    (true (search "services/akaibu: conformance-run/missing:" text))
    (true (search "request-stage-order" text))
    (true (search "service" text))))

;;; The list of pending runs (Phase 3 plan, WP2 and decision 3)

(defun lint-pending-line (service group adapter &optional (work-package "WP27"))
  "A line of the list of pending runs."
  (format nil "~A~C~A~C~A~C~A" service #\Tab group #\Tab adapter #\Tab work-package))

(defun lint-pending-text (&rest lines)
  "The text of a list of pending runs: its header and LINES."
  (format nil "service~Cgroup~Cadapter~Cpackage~%~{~A~%~}" #\Tab #\Tab #\Tab lines))

(defparameter *lint-pending-path* ".plans/verification/conformance-pending.tsv")

(defun lint-pending-summary (rows services &rest lines)
  "The summary of the findings on SERVICES, given the assignment ROWS and the
list of pending runs of LINES."
  (lint-summary
   (conformance-lint-findings rows services :pending (apply #'lint-pending-text lines))))

(define-test lint-a-pending-run-that-is-missing-is-no-finding
  (let ((rows (list (lint-row "akaibu" "request-stage-order" "service"))))
    (is equal '()
        (lint-pending-summary rows (list (lint-service "akaibu"))
                              (lint-pending-line "akaibu" "request-stage-order" "service")))
    (is equal '(("services/akaibu" "conformance-run/missing" "request-stage-order/service"))
        (lint-pending-summary rows (list (lint-service "akaibu"))))))

(define-test lint-a-pending-entry-covers-only-its-own-service-group-and-adapter
  (let ((rows (list (lint-row "akaibu" "a" "x") (lint-row "akaibu" "a" "y")
                    (lint-row "akaibu" "b" "x") (lint-row "koseki" "a" "x"))))
    (is equal '(("services/akaibu" "conformance-run/missing" "a/y")
                ("services/akaibu" "conformance-run/missing" "b/x")
                ("services/koseki" "conformance-run/missing" "a/x"))
        (lint-pending-summary rows (list (lint-service "akaibu") (lint-service "koseki"))
                              (lint-pending-line "akaibu" "a" "x")))))

(define-test lint-a-pending-entry-whose-run-exists-is-stale
  (is equal (list (list *lint-pending-path* "conformance-pending/stale"
                        "akaibu/request-stage-order/service"))
      (lint-pending-summary
       (list (lint-row "akaibu" "request-stage-order" "service"))
       (list (lint-service "akaibu" :depended (list (lint-http-suite))
                                    :runs (list (lint-akaibu-run "request-stage-order"
                                                                 "service"))))
       (lint-pending-line "akaibu" "request-stage-order" "service"))))

(define-test lint-a-run-under-one-adapter-does-not-make-anothers-entry-stale
  (is equal '()
      (lint-pending-summary
       (list (lint-row "akaibu" "a" "x") (lint-row "akaibu" "a" "y"))
       (list (lint-service "akaibu" :depended (list (lint-suite "suite" '("a" "holds")))
                                    :runs (list (lint-akaibu-run "a" "x"))))
       (lint-pending-line "akaibu" "a" "y"))))

(define-test lint-the-package-of-a-pending-run-names-a-work-package
  (flet ((rules (work-package)
           (mapcar #'second
                   (lint-pending-summary
                    (list (lint-row "akaibu" "a" "x")) (list (lint-service "akaibu"))
                    (lint-pending-line "akaibu" "a" "x" work-package)))))
    (dolist (good '("WP1" "WP19" "WP19a" "WP27z"))
      (is equal '() (rules good)))
    (dolist (bad '(" " "WP" "27" "wp27" "Wp27" "WPa" "WP27A" "WP27ab" "WP 27" "WP27 " " WP27"
                   "WP2a7"))
      (is equal '("conformance-run/missing" "conformance-pending/shape") (rules bad)))))

(define-test lint-a-pending-entry-the-assignment-does-not-name-is-unassigned
  (is equal (list (list *lint-pending-path* "conformance-pending/unassigned" "akaibu/a/other")
                  (list *lint-pending-path* "conformance-pending/unassigned" "akaibu/other/x")
                  (list *lint-pending-path* "conformance-pending/unassigned" "tenki/a/x"))
      (lint-pending-summary
       (list (lint-row "akaibu" "a" "x") (lint-row "koseki" "a" "x"))
       (list (lint-service "akaibu") (lint-service "koseki") (lint-service "tenki"))
       (lint-pending-line "tenki" "a" "x")
       (lint-pending-line "akaibu" "other" "x")
       (lint-pending-line "akaibu" "a" "other")
       (lint-pending-line "akaibu" "a" "x")
       (lint-pending-line "koseki" "a" "x"))))

(define-test lint-a-pending-entry-for-a-service-that-has-no-system-is-a-finding
  (is equal (list (list *lint-pending-path* "conformance-pending/no-service" "koseki/a/x"))
      (lint-pending-summary (list (lint-row "koseki" "a" "x")) '()
                            (lint-pending-line "koseki" "a" "x"))))

(define-test lint-a-pending-entry-silences-no-other-rule
  ;; a run the assignment does not give, listed as pending too
  (is equal (list '("services/akaibu" "conformance-run/unassigned" "request-stage-order/service")
                  (list *lint-pending-path* "conformance-pending/stale"
                        "akaibu/request-stage-order/service")
                  (list *lint-pending-path* "conformance-pending/unassigned"
                        "akaibu/request-stage-order/service"))
      (lint-pending-summary
       '()
       (list (lint-service "akaibu" :depended (list (lint-http-suite))
                                    :runs (list (lint-akaibu-run "request-stage-order" "service"))))
       (lint-pending-line "akaibu" "request-stage-order" "service")))
  ;; a run of a homemade group under the pending name
  (is equal '(("services/akaibu" "conformance-run/not-the-suites-group"
               "request-stage-order/service")
              ("services/akaibu" "conformance-run/suite-not-run" "konbini.lib.http/conformance"))
      (lint-pending-summary
       (list (lint-row "akaibu" "request-stage-order" "service"))
       (list (lint-service "akaibu" :depended (list (lint-http-suite))
                                    :runs (list (lint-akaibu-run "request-stage-order" "service"
                                                                 :cases '("my own case")))))
       (lint-pending-line "akaibu" "request-stage-order" "service")))
  ;; a genuine run in another package: still wrong, and no run that makes the entry stale
  (is equal '(("services/akaibu" "conformance-run/wrong-package" "request-stage-order/service"))
      (lint-pending-summary
       (list (lint-row "akaibu" "request-stage-order" "service"))
       (list (lint-service "akaibu" :depended (list (lint-http-suite))
                                    :runs (list (lint-akaibu-run "request-stage-order" "service"
                                                                 :package "ELSEWHERE"))))
       (lint-pending-line "akaibu" "request-stage-order" "service"))))

(define-test lint-the-form-of-the-list-of-pending-runs
  (flet ((run (text)
           (mapcar (lambda (finding)
                     (list (lint-finding-rule finding) (lint-finding-line finding)))
                   (conformance-lint-findings
                    (list (lint-row "akaibu" "a" "x"))
                    (list (lint-service "akaibu"))
                    :pending text)))
         (line (&rest fields)
           (format nil (concatenate 'string "~{~A~^" (string #\Tab) "~}") fields)))
    (let ((missing '("conformance-run/missing" nil))
          (entry (lint-pending-line "akaibu" "a" "x")))
      (is equal (list missing '("conformance-pending/absent" nil)) (run nil))
      (is equal (list missing '("conformance-pending/header" 1))
          (run (format nil "service~Cgroup~Cadapter~%~A~%" #\Tab #\Tab entry)))
      (is equal (list missing '("conformance-pending/header" nil)) (run ""))
      (is equal (list missing '("conformance-pending/shape" 2))
          (run (lint-pending-text (line "akaibu" "a" "x"))))
      (is equal (list missing '("conformance-pending/shape" 2))
          (run (lint-pending-text (line "akaibu" "a" "x" "WP27" "more"))))
      (is equal (list missing '("conformance-pending/shape" 2))
          (run (lint-pending-text (line "akaibu" "a" "x" ""))))
      ;; the same run twice, though for another package: the first line counts
      (is equal '(("conformance-pending/duplicate" 3))
          (run (lint-pending-text entry (lint-pending-line "akaibu" "a" "x" "WP30")))))))

;;; The shell, on temporary fixture trees
;;;
;;; Each tree is written into a temporary directory as boundary-probe-tests.lisp
;;; does, and never under the real services/. It holds the fixture library
;;; konbini.lib.probe-lib, whose /conformance system has the groups
;;; request-stage-order and idempotency-gate, a /tests system of its own that
;;; makes a run for the service "fixture", and the service akaibu (the
;;; assignment accepts only the four real service names), whose /tests system
;;; has one test package, KONBINI.SERVICE.AKAIBU.TESTS, and one file.

(defun lint-file-names (count)
  "The names f1 to fCOUNT, strings."
  (mapcar (lambda (number) (format nil "f~D" number)) (alexandria:iota count :start 1)))

(defun lint-row-line (service group adapter)
  (format nil "~A~C~A~C~A" service #\Tab group #\Tab adapter))

(defun lint-suite-files (library group-names &key broken?)
  "The files of the library konbini.lib.LIBRARY, whose /conformance system names
GROUP-NAMES, strings. When BROKEN? the suite file signals an error when loaded."
  (flet ((path (file) (format nil "libraries/~A/~A" library file)))
    (list (cons (path (format nil "konbini.lib.~A.asd" library))
                (format nil "(defsystem \"konbini.lib.~A\" :components ((:file \"lib\")))
(defsystem \"konbini.lib.~A/conformance\"
  :depends-on (\"konbini.lib.~A\" \"konbini.lib.test-support\")
  :pathname \"conformance/\" :components ((:file \"suite\")))
(defsystem \"konbini.lib.~A/tests\"
  :depends-on (\"konbini.lib.~A/conformance\" \"konbini.lib.test-support\" \"parachute\")
  :pathname \"tests/\" :components ((:file \"run\")))"
                        library library library library library))
          (cons (path "lib.lisp")
                (format nil "(defpackage #:konbini.lib.~A (:use #:common-lisp))" library))
          (cons (path "conformance/suite.lisp")
                (format nil "(defpackage #:konbini.lib.~A.conformance
  (:use #:common-lisp) (:export #:conformance-groups))
(in-package #:konbini.lib.~A.conformance)
~:[~;(error \"the suite cannot load\")~%~](defun conformance-groups ()
  (flet ((holds (adapter) (declare (ignore adapter)) '()))
    (list ~{(konbini.lib.test-support:make-conformance-group
           ~S \"A group.\" (list (cons \"holds\" #'holds)))~^~%          ~})))"
                        library library broken? group-names))
          (cons (path "tests/run.lisp")
                (format nil "(defpackage #:konbini.lib.~A.tests (:use #:common-lisp))
(in-package #:konbini.lib.~A.tests)
(konbini.lib.test-support:define-conformance-run
    (first (konbini.lib.~A.conformance:conformance-groups))
  :service \"fixture\" :adapter-label \"service\" :adapter nil)"
                        library library library)))))

(defun lint-group-form (library group homemade?)
  "The text of the form that makes the group GROUP: the suite's own, of the
library LIBRARY, or one of the service's making with the suite's name."
  (if homemade?
      (format nil "(konbini.lib.test-support:make-conformance-group ~S \"homemade\"
    (list (cons \"my own case\" (lambda (adapter) (declare (ignore adapter)) '()))))" group)
      (format nil "(find ~S (konbini.lib.~A.conformance:conformance-groups)
        :key #'konbini.lib.test-support:conformance-group-name :test #'string=)"
              group library)))

(defun lint-tests-text (service runs)
  "The text of the test file of SERVICE, which makes RUNS: lists (GROUP LABEL
&key RUN-SERVICE PACKAGE HOMEMADE? LIBRARY). PACKAGE is NIL for the test package,
\"CL-USER\" or a name for the second package of the service."
  (with-output-to-string (out)
    (format out "(defpackage #:konbini.service.~A.tests (:use #:common-lisp))
(defpackage #:konbini.service.~A.second (:use #:common-lisp))~%" service service)
    (dolist (run runs)
      (destructuring-bind (group label &key (run-service service) package homemade?
                                         (library "probe-lib"))
          run
        (format out "(in-package #:~A)~%(konbini.lib.test-support:define-conformance-run
    ~A
  :service ~S :adapter-label ~S :adapter nil)~%"
                (cond ((null package) (format nil "konbini.service.~A.tests" service))
                      ((string= package "CL-USER") "common-lisp-user")
                      (t (format nil "konbini.service.~A.second" service)))
                (lint-group-form library group homemade?) run-service label)))))

(defun lint-service-files (service &key runs (tests? t) (depends-on-suite? t) (consumes? t)
                                     http-only? library-tests? (other-library nil)
                                     (directory (format nil "services/~A/" service))
                                     broken-tests?)
  "The files of the service SERVICE of a fixture tree. RUNS are the runs of its
/tests system, as LINT-TESTS-TEXT reads them. TESTS? is whether it has a /tests
system, DEPENDS-ON-SUITE? whether that system depends on the suite, CONSUMES?
whether the service depends on the library, HTTP-ONLY? whether only its /http
system does. LIBRARY-TESTS? makes the /tests system depend on the library's own
/tests system. OTHER-LIBRARY is NIL, :CONSUMED or :UNCONSUMED: a second library
with a suite of the group other-group. DIRECTORY holds the definition file."
  (let* ((libraries (append (and consumes? '("probe-lib"))
                            (and (eq other-library :consumed) '("probe-other"))))
         (names (lambda (list) (mapcar (lambda (library) (format nil "konbini.lib.~A" library))
                                       list))))
    (list (cons (format nil "~Akonbini.service.~A.asd" directory service)
                (with-output-to-string (out)
                  (format out "(defsystem \"konbini.service.~A\" :depends-on ~S
  :components ((:file \"service\")))~%"
                          service (and (not http-only?) (funcall names libraries)))
                  (when http-only?
                    (format out "(defsystem \"konbini.service.~A/http\" :depends-on ~S
  :components ((:file \"http\")))~%"
                            service (funcall names libraries)))
                  (when tests?
                    (format out "(defsystem \"konbini.service.~A/tests\"
  :depends-on (~{~S~^ ~})
  :pathname \"tests/\" :components ((:file \"all\")))~%"
                            service
                            (append (list (format nil "konbini.service.~A" service)
                                          "konbini.lib.test-support" "parachute")
                                    (and depends-on-suite?
                                         (mapcar (lambda (library)
                                                   (format nil "konbini.lib.~A/conformance"
                                                           library))
                                                 libraries))
                                    (and library-tests? '("konbini.lib.probe-lib/tests")))))))
          (cons (format nil "~Aservice.lisp" directory)
                (format nil "(defpackage #:konbini.service.~A (:use #:common-lisp))" service))
          (cons (format nil "~Ahttp.lisp" directory)
                (format nil "(defpackage #:konbini.service.~A.http (:use #:common-lisp))" service))
          (cons (format nil "~Atests/all.lisp" directory)
                (if broken-tests?
                    "(this is (not balanced"
                    (lint-tests-text service runs))))))

(defun lint-tree (&rest options &key rows (groups-text nil groups-text?) other-library
                                  broken-suite? extra-files pending &allow-other-keys)
  "The files of a fixture tree: the library, the service akaibu as
LINT-SERVICE-FILES reads OPTIONS, EXTRA-FILES, and the assignment, made of ROWS,
the lines after its header, or GROUPS-TEXT, its whole text, or none when that is
:ABSENT. PENDING is the lines of the list of pending runs after its header, or
:ABSENT for no such file."
  (append (lint-suite-files "probe-lib" '("request-stage-order" "idempotency-gate")
                            :broken? broken-suite?)
          (and other-library (lint-suite-files "probe-other" '("other-group")))
          (apply #'lint-service-files "akaibu"
                 :other-library other-library
                 (alexandria:remove-from-plist options :rows :groups-text :other-library
                                                       :broken-suite? :extra-files
                                                       :pending))
          extra-files
          (and (not (eq pending :absent))
               (list (cons *lint-pending-path* (apply #'lint-pending-text pending))))
          (cond ((not groups-text?)
                 (list (cons ".plans/verification/conformance-groups.tsv"
                             (format nil "service~Cgroup~Cadapter~%~{~A~%~}" #\Tab #\Tab rows))))
                ((eq groups-text :absent) '())
                (t (list (cons ".plans/verification/conformance-groups.tsv" groups-text))))))

(defun lint-run-tree (files)
  "Run the lint command on the tree FILES, with the scripts of this repository,
as three values: its exit status, what it printed to standard output, and what
it printed to standard error."
  (let* ((out (make-string-output-stream))
         (err (make-string-output-stream))
         (status (call-with-probe-fixtures
                  files
                  (lambda (directory)
                    (let ((*standard-output* out)
                          (*error-output* err))
                      (conformance-lint-command! directory :tooling (repository-root)))))))
    (values status (get-output-stream-string out) (get-output-stream-string err))))

(defun lint-tree-rules (files &optional (service "akaibu"))
  "The exit status of the lint on FILES and the rule of each finding about
SERVICE it prints, in order, as two values."
  (multiple-value-bind (status out err) (lint-run-tree files)
    (declare (ignore out))
    (let ((prefix (format nil "services/~A: " service)))
      (values status
              (mapcar (lambda (line)
                        (let ((start (length prefix)))
                          (subseq line start (position #\: line :start start))))
                      (remove-if-not (lambda (line) (eql 0 (search prefix line)))
                                     (uiop:split-string err :separator '(#\Newline))))))))

(defparameter *lint-both-rows*
  (list (lint-row-line "akaibu" "request-stage-order" "service")
        (lint-row-line "akaibu" "idempotency-gate" "service"))
  "The assignment of the fixture service: both groups of the library's suite.")

(defparameter *lint-rso* '("request-stage-order" "service")
  "A run of the suite's group request-stage-order for the adapter service.")

(defparameter *lint-gate* '("idempotency-gate" "service"))

(define-test lint-tree-a-service-that-leaves-out-an-assigned-run-is-rejected
  ;; ADR 0002, "Conformance checks": the first negative rehearsal.
  (multiple-value-bind (status rules)
      (lint-tree-rules (lint-tree :rows *lint-both-rows* :runs (list *lint-rso*)))
    (is = 1 status)
    (is equal '("conformance-run/missing") rules)))

(define-test lint-tree-a-service-that-depends-on-a-suite-and-passes-no-adapter-is-rejected
  ;; The second rehearsal.
  (multiple-value-bind (status rules)
      (lint-tree-rules (lint-tree :rows *lint-both-rows* :runs '()))
    (is = 1 status)
    (is equal '("conformance-run/missing" "conformance-run/missing"
                "conformance-run/suite-not-run")
        rules)))

(define-test lint-tree-a-service-that-runs-a-group-it-is-not-assigned-is-rejected
  ;; The third rehearsal.
  (multiple-value-bind (status rules)
      (lint-tree-rules
       (lint-tree :rows (list (first *lint-both-rows*)) :runs (list *lint-rso* *lint-gate*)))
    (is = 1 status)
    (is equal '("conformance-run/unassigned") rules)))

(define-test lint-tree-a-service-that-consumes-a-library-with-no-assignment-is-rejected
  ;; The fourth rehearsal: the assignment has no entry for the service.
  (multiple-value-bind (status rules)
      (lint-tree-rules
       (lint-tree :rows (list (lint-row-line "koseki" "request-stage-order" "service"))
                  :tests? nil))
    (is = 1 status)
    (is equal '("conformance-run/no-assignment") rules)))

(define-test lint-tree-a-run-of-the-right-group-under-the-wrong-label-is-rejected
  (multiple-value-bind (status rules)
      (lint-tree-rules
       (lint-tree :rows (list (first *lint-both-rows*))
                  :runs '(("request-stage-order" "wrong label"))))
    (is = 1 status)
    (is equal '("conformance-run/missing" "conformance-run/unassigned") rules)))

(define-test lint-tree-a-conforming-service-has-no-finding
  ;; One test package holds the runs. The tree also has a /tests system of the
  ;; library, which the service's /tests system depends on and which makes a run
  ;; for the service "fixture": that run is older than the load and no finding.
  (multiple-value-bind (status out err)
      (lint-run-tree (lint-tree :rows *lint-both-rows* :runs (list *lint-rso* *lint-gate*)
                                :library-tests? t))
    (is = 0 status)
    (is string= "" err)
    (is string= (format nil "conformance lint: no finding in 1 service~%") out)))

(define-test lint-tree-a-second-library-the-service-does-not-consume-is-not-consumed
  (multiple-value-bind (status out err)
      (lint-run-tree (lint-tree :rows *lint-both-rows* :runs (list *lint-rso* *lint-gate*)
                                :other-library :unconsumed))
    (is = 0 status)
    (is string= "" err)
    (is string= (format nil "conformance lint: no finding in 1 service~%") out)))

(define-test lint-tree-each-suite-has-its-own-groups
  (multiple-value-bind (status out err)
      (lint-run-tree
       (lint-tree :rows (append *lint-both-rows*
                                (list (lint-row-line "akaibu" "other-group" "service")))
                  :runs (list *lint-rso* *lint-gate*
                              '("other-group" "service" :library "probe-other"))
                  :other-library :consumed))
    (is = 0 status)
    (is string= "" err)
    (is string= (format nil "conformance lint: no finding in 1 service~%") out)))

(define-test lint-tree-a-library-that-only-the-http-system-consumes-is-consumed
  (multiple-value-bind (status rules)
      (lint-tree-rules
       (lint-tree :rows (list (lint-row-line "koseki" "request-stage-order" "service"))
                  :tests? nil :http-only? t))
    (is = 1 status)
    (is equal '("conformance-run/no-assignment") rules)))

(define-test lint-tree-a-system-named-for-a-service-outside-services-is-not-judged
  (multiple-value-bind (status out err)
      (lint-run-tree
       (lint-tree :rows (list (first *lint-both-rows*)) :directory "libraries/akaibu/"))
    (is = 0 status)
    (is string= "" err)
    (is string= (format nil "conformance lint: no service to judge~%") out)))

(define-test lint-tree-a-homemade-group-without-the-suite-dependency-is-rejected
  ;; The tests system depends on no suite and the service on no library, so the
  ;; probe has no suite to ask: it must still report the run.
  (multiple-value-bind (status rules)
      (lint-tree-rules
       (lint-tree :rows (list (first *lint-both-rows*))
                  :runs '(("request-stage-order" "service" :homemade? t))
                  :depends-on-suite? nil :consumes? nil))
    (is = 1 status)
    (is equal '("conformance-run/missing" "conformance-run/not-the-suites-group") rules)))

(define-test lint-tree-a-homemade-group-with-the-suite-dependency-is-rejected
  (multiple-value-bind (status rules)
      (lint-tree-rules
       (lint-tree :rows (list (first *lint-both-rows*))
                  :runs '(("request-stage-order" "service" :homemade? t))))
    (is = 1 status)
    (is equal '("conformance-run/missing" "conformance-run/not-the-suites-group"
                "conformance-run/suite-not-run")
        rules)))

(define-test lint-tree-a-run-in-cl-user-is-rejected
  (multiple-value-bind (status rules)
      (lint-tree-rules
       (lint-tree :rows (list (first *lint-both-rows*))
                  :runs '(("request-stage-order" "service" :package "CL-USER"))))
    (is = 1 status)
    (is equal '("conformance-run/missing" "conformance-run/wrong-package") rules)))

(define-test lint-tree-a-run-in-a-second-package-is-rejected
  (multiple-value-bind (status rules)
      (lint-tree-rules
       (lint-tree :rows *lint-both-rows*
                  :runs (list *lint-rso* '("idempotency-gate" "service" :package "SECOND"))))
    (is = 1 status)
    (is equal '("conformance-run/missing" "conformance-run/wrong-package") rules)))

(define-test lint-tree-the-same-run-in-two-packages-is-repeated-and-in-the-wrong-package
  (multiple-value-bind (status rules)
      (lint-tree-rules
       (lint-tree :rows (list (first *lint-both-rows*))
                  :runs (list *lint-rso* '("request-stage-order" "service" :package "SECOND"))))
    (is = 1 status)
    (is equal '("conformance-run/repeated" "conformance-run/wrong-package") rules)))

(define-test lint-tree-the-same-run-under-two-service-labels-is-repeated-and-the-wrong-service
  (multiple-value-bind (status rules)
      (lint-tree-rules
       (lint-tree :rows (list (first *lint-both-rows*))
                  :runs (list *lint-rso* '("request-stage-order" "service" :run-service "koseki"))))
    (is = 1 status)
    (is equal '("conformance-run/repeated" "conformance-run/wrong-service") rules)))

(define-test lint-tree-a-run-labelled-for-another-service-is-rejected
  (multiple-value-bind (status rules)
      (lint-tree-rules
       (lint-tree :rows (list (first *lint-both-rows*))
                  :runs '(("request-stage-order" "service" :run-service "koseki"))))
    (is = 1 status)
    (is equal '("conformance-run/missing" "conformance-run/wrong-service") rules)))

(define-test lint-tree-a-tests-system-that-cannot-load-fails-the-command-and-says-so
  (multiple-value-bind (status out err)
      (lint-run-tree (lint-tree :rows (list (first *lint-both-rows*)) :broken-tests? t))
    (declare (ignore out))
    (is = 1 status)
    (true (search "conformance-probe: services/akaibu: status 1" err))
    (true (search "loading the tests system konbini.service.akaibu/tests" err))
    (true (search "conformance-probe: its standard error:" err))
    (false (search "boundary-probe" err))))

(define-test lint-tree-a-suite-that-cannot-load-fails-the-command-and-names-the-suite
  (multiple-value-bind (status out err)
      (lint-run-tree (lint-tree :rows (list (first *lint-both-rows*)) :tests? nil
                                :broken-suite? t))
    (declare (ignore out))
    (is = 1 status)
    (true (search "loading the suite konbini.lib.probe-lib/conformance" err))
    (true (search "a probe failed" err))))

(define-test lint-tree-one-failing-probe-fails-the-command-though-another-service-passes
  (multiple-value-bind (status out err)
      (lint-run-tree
       (append (lint-tree :rows (list (first *lint-both-rows*)
                                      (lint-row-line "koseki" "request-stage-order" "service"))
                          :broken-tests? t
                          :extra-files (lint-service-files
                                        "koseki"
                                        :runs '(("request-stage-order" "service"))))))
    (declare (ignore out))
    (is = 1 status)
    (true (search "a probe failed" err))))

(define-test lint-tree-a-suite-that-does-not-name-its-groups-is-a-finding
  (multiple-value-bind (status out err)
      (lint-run-tree
       (mapcar (lambda (file)
                 (if (search "suite.lisp" (car file))
                     (let* ((text (cdr file))
                            (export-text "(:export #:conformance-groups)")
                            (export (search export-text text)))
                       (cons (car file)
                             (concatenate 'string (subseq text 0 export)
                                          (subseq text (+ export (length export-text))))))
                     file))
               (lint-tree :rows (list (first *lint-both-rows*)) :tests? nil)))
    (declare (ignore out))
    (is = 1 status)
    (true (search "services/akaibu: conformance-suite/invalid:" err))
    (true (search "no-groups-function" err))
    (true (search "konbini.lib.probe-lib/conformance" err))))

(define-test lint-tree-a-malformed-assignment-fails-the-command
  (flet ((run (text)
           (multiple-value-bind (status out err)
               (lint-run-tree (lint-tree :groups-text text :runs (list *lint-rso*)))
             (declare (ignore out))
             (values status err))))
    (multiple-value-bind (status err)
        (run (format nil "service~Cgroup~%akaibu~Crequest-stage-order~Cservice~%"
                     #\Tab #\Tab #\Tab))
      (is = 1 status)
      (true (search "conformance-groups/header" err)))
    (multiple-value-bind (status err)
        (run (format nil "service~Cgroup~Cadapter~%akaibu~Crequest-stage-order~Cservice~Cextra~%"
                     #\Tab #\Tab #\Tab #\Tab #\Tab))
      (is = 1 status)
      (true (search "conformance-groups/shape" err)))))

(define-test lint-tree-an-absent-assignment-fails-the-command-when-a-service-is-judged
  (multiple-value-bind (status out err)
      (lint-run-tree (lint-tree :groups-text :absent :runs (list *lint-rso*)))
    (declare (ignore out))
    (is = 1 status)
    (true (search "conformance-groups.tsv is absent" err))))

(define-test lint-tree-a-missing-run-declared-pending-passes-and-undeclared-fails
  ;; The starting test of WP2.
  (multiple-value-bind (status out err)
      (lint-run-tree (lint-tree :rows *lint-both-rows* :runs (list *lint-rso*)
                                :pending (list (lint-pending-line "akaibu" "idempotency-gate"
                                                                  "service"))))
    (is = 0 status)
    (is string= "" err)
    (is string= (format nil "conformance lint: no finding in 1 service, 1 run pending~%") out))
  (multiple-value-bind (status rules)
      (lint-tree-rules (lint-tree :rows *lint-both-rows* :runs (list *lint-rso*)))
    (is = 1 status)
    (is equal '("conformance-run/missing") rules)))

(define-test lint-tree-the-count-is-of-pending-runs-and-not-of-services
  (multiple-value-bind (status out err)
      (lint-run-tree
       (lint-tree :rows (append *lint-both-rows*
                                (list (lint-row-line "akaibu" "idempotency-gate" "second")))
                  :runs (list *lint-rso*)
                  :pending (list (lint-pending-line "akaibu" "idempotency-gate" "service")
                                 (lint-pending-line "akaibu" "idempotency-gate" "second"))))
    (is = 0 status)
    (is string= "" err)
    (is string= (format nil "conformance lint: no finding in 1 service, 2 runs pending~%") out)))

(define-test lint-tree-a-run-that-exists-and-is-still-listed-pending-is-rejected
  (multiple-value-bind (status out err)
      (lint-run-tree (lint-tree :rows (list (first *lint-both-rows*)) :runs (list *lint-rso*)
                                :pending (list (lint-pending-line "akaibu" "request-stage-order"
                                                                  "service"))))
    (declare (ignore out))
    (is = 1 status)
    (true (search (format nil "~A:2: conformance-pending/stale:" *lint-pending-path*) err))))

(define-test lint-tree-an-absent-list-of-pending-runs-fails-the-command
  (dolist (files (list (lint-tree :rows (list (first *lint-both-rows*)) :runs (list *lint-rso*)
                                  :pending :absent)
                       ;; with no service to judge
                       (list (cons "README" "no service"))))
    (multiple-value-bind (status out err) (lint-run-tree files)
      (declare (ignore out))
      (is = 1 status)
      (true (search "conformance-pending/absent" err)))))

(define-test lint-tree-a-pending-entry-with-no-service-to-judge-fails-the-command
  (multiple-value-bind (status out err)
      (lint-run-tree
       (list (cons *lint-pending-path*
                   (lint-pending-text (lint-pending-line "koseki" "request-stage-order"
                                                         "service")))))
    (is = 1 status)
    (is string= "" out)
    (true (search "conformance-pending/no-service" err))))

(define-test lint-the-real-repository-has-one-service-to-judge
  ;; Koseki, with the runs of its suites that are still pending. Each package that runs one changes the
  ;; count.
  (let ((out (make-string-output-stream)))
    (is = 0 (let ((*standard-output* out))
              (conformance-lint-command! (repository-root))))
    (is string= (format nil "conformance lint: no finding in 1 service, 2 runs pending~%")
        (get-output-stream-string out))))

(define-test lint-a-probe-that-gave-no-plist-is-explained-with-its-status-or-its-time-limit
  (let ((killed (konbini.lib.test-support::%probe-failure-reason nil 120)))
    (true (search "killed" killed))
    (true (search "120 seconds" killed)))
  (true (search "status 3" (konbini.lib.test-support::%probe-failure-reason 3 120)))
  (true (search "wrote no plist" (konbini.lib.test-support::%probe-failure-reason 0 120))))
