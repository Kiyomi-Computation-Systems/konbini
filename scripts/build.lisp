;;; The build entry point: `make build PROFILE=...` loads this file through
;;; `scripts/sbcl-sealed.sh --production`, which sets the production
;;; compiler policy, the build's own fasl cache and the heap size that the
;;; executable keeps (ADR 0015, "Heap size" and "Compiler policy and core
;;; options"). The one argument after --end-toplevel-options is the profile
;;; name.
;;;
;;; It loads the profile's system, checks what it loaded, and saves a
;;; standalone executable whose toplevel is Konbini's own command line (ADR
;;; 0002, "Standalone image"). The executable needs no source, no ASDF
;;; configuration and no compiler to start; the native libraries are the
;;; packaging's part.
(load (merge-pathnames "profiles.lisp" (or *load-truename* *default-pathname-defaults*)))

(in-package #:konbini.build)

(defun fail! (control &rest arguments)
  "Say why the build stops and exit with status 1."
  (format *error-output* "~&build: ~?~%" control arguments)
  (uiop:quit 1))

(defparameter *test-only-facets* '("tests" "fixture" "conformance")
  "The facets, the first part of a system name after its slash, of the systems
only test code may load. `make check-boundaries` refuses them in a closure it
reads from declarations; a test holds its list equal to this one.")

(defun test-only-facet? (name)
  "True when the facet of the system name NAME is one of *TEST-ONLY-FACETS*."
  (let ((slash (position #\/ name)))
    (and slash
         (member (subseq name (1+ slash) (position #\/ name :start (1+ slash)))
                 *test-only-facets* :test #'string=)
         t)))

(defun loaded-test-systems ()
  "The names of the loaded systems that only test code may load (ADR 0002,
\"Dependency-boundary checks\"), however they came to be loaded: by a
declaration, a :PERFORM method or a call in code."
  (remove-if-not (lambda (name)
                   (or (string= name "parachute")
                       (uiop:string-prefix-p "konbini.lib.test-support" name)
                       (test-only-facet? name)))
                 (asdf:already-loaded-systems)))

(multiple-value-bind (name entry more) (selected-profile-entry "build" :optional 1)
  (destructuring-bind (&key system factory artifact &allow-other-keys
                       &aux (revision (or (first more) "unknown")))
      entry
    (unless (equal (uiop:getenv "SEALED_POLICY") "production")
      (fail! "not started by scripts/sbcl-sealed.sh --production"))
    (unless (= 1024 (floor (sb-ext:dynamic-space-size) (* 1024 1024)))
      (fail! "the heap is ~D MiB, not the 1024 MiB the executable must keep"
             (floor (sb-ext:dynamic-space-size) (* 1024 1024))))
    ;; speed 3 makes SBCL explain every optimization it could not do.
    (handler-bind ((sb-ext:compiler-note #'muffle-warning))
      (asdf:load-system system))
    (let ((test-systems (loaded-test-systems)))
      (when (or test-systems (find-package "PARACHUTE"))
        (fail! "the closure of ~A holds test code: ~{~A~^, ~}" system
               (or test-systems '("the PARACHUTE package")))))
    ;; Every fragment compiled in is checked, those of services that a
    ;; deployment may leave disabled too (ADR 0008; the plan's WP19).
    (handler-case
        (uiop:symbol-call "KONBINI.APP" "CHECK-PROFILE-DOCUMENTS"
                          (uiop:symbol-call (first factory) (second factory)))
      (error (condition)
        (fail! "~A" (let ((*print-pretty* nil)) (princ-to-string condition)))))
    ;; What is compiled in is what `make openapi-sources` last wrote. A fasl
    ;; cache can hold older octets when the generated JSON changed and its
    ;; YAML did not (a change to the reader, the checks or the script): the
    ;; systems name the YAML, not the JSON, as what they depend on.
    (let ((stale (stale-document (uiop:symbol-call (first factory) (second factory)) entry)))
      (when stale
        (fail! "the OpenAPI document compiled in for ~A is not one that `make openapi-sources` ~
                wrote: remove build/cache and build again"
               stale)))
    ;; The executable reports the name the profile that was built gives
    ;; itself, and that is the name the table has for it.
    (let* ((built-name (string-downcase
                        (uiop:symbol-call "KONBINI.APP" "PROFILE-ID"
                                          (uiop:symbol-call (first factory) (second factory)))))
           (facts (uiop:symbol-call "KONBINI.APP" "MAKE-BUILD-FACTS"
                                    :version (build-version)
                                    :profile built-name
                                    :revision revision
                                    :profile-factory
                                    (fdefinition (uiop:find-symbol* (second factory)
                                                                    (first factory)))))
           (path (merge-pathnames artifact (repository-root))))
      (unless (string= name built-name)
        (fail! "the factory of ~A makes the profile ~A" name built-name))
      (ensure-directories-exist path)
      ;; The executable starts without ASDF's configuration: nothing in it
      ;; can go looking for a system.
      (asdf:clear-configuration)
      (format t "~&build: ~A (profile ~A)~%" (namestring path) name)
      (finish-output)
      (sb-ext:save-lisp-and-die path
                                :executable t
                                :save-runtime-options :accept-runtime-options
                                :toplevel (uiop:symbol-call "KONBINI.APP" "MAKE-TOPLEVEL" facts)))))
