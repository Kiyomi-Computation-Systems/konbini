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

(defun loaded-test-systems ()
  "The names of the loaded systems that only test code may load (ADR 0002,
\"Dependency-boundary checks\")."
  (remove-if-not (lambda (name)
                   (or (string= name "parachute")
                       (uiop:string-prefix-p "konbini.lib.test-support" name)
                       (uiop:string-suffix-p name "/tests")))
                 (asdf:already-loaded-systems)))

(defun file-octets (path)
  "The octets of the file PATH."
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence octets in)
      octets)))

(defun compiled-in-documents (profile)
  "The OpenAPI documents compiled into the systems of PROFILE, each as (NAME .
OCTETS): the application's base and the fragment of every capability."
  (cons (cons "the application"
              (uiop:symbol-call "KONBINI.APP" "APPLICATION-BASE-DOCUMENT"))
        (uiop:symbol-call
         "ALEXANDRIA" "MAPPEND"
         (lambda (service)
           (mapcar (lambda (capability)
                     (cons (uiop:symbol-call "KONBINI.APP" "CAPABILITY-SPEC-NAME" capability)
                           (funcall (uiop:symbol-call "KONBINI.APP" "CAPABILITY-SPEC-FRAGMENT"
                                                      capability))))
                   (uiop:symbol-call "KONBINI.APP" "SERVICE-SPEC-CAPABILITIES" service)))
         (uiop:symbol-call "KONBINI.APP" "PROFILE-SERVICES" profile))))

(multiple-value-bind (name entry more) (selected-profile-entry "build" :optional 1)
  (destructuring-bind (&key system factory artifact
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
    (let ((generated (mapcar #'file-octets
                             (uiop:directory-files
                              (merge-pathnames "build/openapi/" (repository-root))
                              (make-pathname :directory '(:relative :wild-inferiors)
                                             :name :wild :type "json")))))
      (dolist (document (compiled-in-documents (uiop:symbol-call (first factory) (second factory))))
        (unless (member (cdr document) generated :test #'equalp)
          (fail! "the OpenAPI document compiled in for ~A is not one that `make openapi-sources` ~
                  wrote: remove build/cache and build again"
                 (car document)))))
    ;; The executable reports the name the profile that was built gives
    ;; itself, and that is the name the table has for it.
    (let* ((built-name (string-downcase
                        (uiop:symbol-call "KONBINI.APP" "PROFILE-ID"
                                          (uiop:symbol-call (first factory) (second factory)))))
           (facts (uiop:symbol-call "KONBINI.APP" "MAKE-BUILD-FACTS"
                                    :version
                                    ;; There is no release yet, so every
                                    ;; build says it is not one. The release
                                    ;; package adds the switch that drops
                                    ;; the suffix.
                                    (concatenate
                                     'string
                                     (asdf:component-version
                                      (asdf:find-system "konbini.app"))
                                     "-dev")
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
