;;; The build profiles: the one table that maps a profile name, as `make
;;; build PROFILE=...` and `make repl PROFILE=...` give it, to the ASDF
;;; system, the profile factory and the artifact (ADR 0002, "Profile
;;; selection"). scripts/build.lisp and scripts/repl.lisp load this file.
;;;
;;; A name reaches this file as a command-line argument and is only ever
;;; compared with the names below: it is never read as Lisp.
;;; scripts/checked-name.sh holds the same allowlist and refuses another
;;; name before SBCL starts.
;;;
;;; `spine` is the test-artifact profile of the Phase 1 plan. `full` is the
;;; production composition of ADR 0002; until Phases 3 to 6 its four providers
;;; are fakes and it is not released (Phase 2 plan, decision 22).

(defpackage #:konbini.build
  (:use #:common-lisp)
  (:export #:profile-entry #:selected-profile-entry #:repository-root
           #:profile-names #:build-version #:stale-document))

(in-package #:konbini.build)

(defparameter *profiles*
  '(("spine" :system "konbini.app/spine"
             :factory ("KONBINI.APP.SPINE" "MAKE-SPINE-PROFILE")
             :artifact "build/konbini-spine"
             ;; Operations allowed no response of their own (Phase 2 plan,
             ;; decision 28): each exhausts the stack or the heap, so the
             ;; process ends before it answers, and a documented success would
             ;; be untrue.
             :own-response-exempt ("spine-echo.exhaust" "spine-echo.exhaustHeap"
                                   "spine-echo.exhaustHeapSlowly")
             ;; The source of each capability's fragment, from the repository
             ;; root; a source is also named in the Makefile's OPENAPI_SOURCES.
             ;; "admin/" and a name is that of its administration group.
             :fragment-sources
             (("spine-store" . "apps/konbini/tests/fixtures/spine-store/openapi.yaml")
              ("spine-echo" . "apps/konbini/tests/fixtures/spine-echo/openapi.yaml")))
    ;; The four fake providers of the Phase 2 plan's WP21: not a released
    ;; profile (decision 22).
    ("full" :system "konbini.app/full"
            :factory ("KONBINI.APP.FULL" "MAKE-FULL-PROFILE")
            :artifact "build/konbini-full"
            :fragment-sources
            (("accounts" . "apps/konbini/tests/fixtures/fake-koseki/openapi.yaml")
             ("archives" . "apps/konbini/tests/fixtures/fake-akaibu/openapi.yaml")
             ("reader" . "apps/konbini/tests/fixtures/fake-shimbun/openapi.yaml")
             ("admin/accounts"
              . "apps/konbini/tests/fixtures/fake-koseki/administration.yaml")
             ("admin/archives"
              . "apps/konbini/tests/fixtures/fake-akaibu/administration.yaml")
             ("weather" . "apps/konbini/tests/fixtures/fake-tenki/openapi.yaml"))))
  "Profile name, then the system that holds the profile, the package and
name of its factory function, the executable's path under the repository root,
the operation identifiers `make check-openapi` allows no response of their own,
and for each capability name the path of its fragment's source. An entry may
also hold :BUILD-ONLY, the /http systems it compiles in on purpose without a
capability, which `make check-boundaries` otherwise reports (ADR 0002,
\"Profile and activation checks\"). No profile has one.")

(defparameter *repository-root*
  (uiop:pathname-parent-directory-pathname
   (uiop:pathname-directory-pathname (or *load-truename* *default-pathname-defaults*)))
  "The repository root: the directory above the one that holds this file.")

(defun repository-root ()
  "The repository root, whatever the working directory is."
  *repository-root*)

(defun profile-entry (name)
  "The property list of the profile NAME, a string, or NIL."
  (rest (assoc name *profiles* :test #'string=)))

(defun profile-names ()
  "The names of the profiles, a fresh list."
  (mapcar #'first *profiles*))

(defun build-version ()
  "The version a build of today says it is: there is no release yet, so every
build says it is not one. The release package adds the switch that drops the
suffix."
  (concatenate 'string (asdf:component-version (asdf:find-system "konbini.app")) "-dev"))

(defun selected-profile-entry (program &key (optional 0))
  "The name and the property list of the profile the command line names,
and the arguments after the name. The command line must hold an allowlisted
name and at most OPTIONAL more arguments; otherwise say so as PROGRAM and
exit with status 2."
  (let* ((arguments (uiop:command-line-arguments))
         (name (first arguments))
         (entry (and name (<= (length (rest arguments)) optional) (profile-entry name))))
    (unless entry
      (format *error-output* "~&~A: PROFILE must be one of: ~{~A~^, ~}~
                              ~[~:;, followed by at most ~:*~D more argument~:P~]~%"
              program (mapcar #'first *profiles*) optional)
      (uiop:quit 2))
    (values name entry (rest arguments))))

(defun file-octets (path)
  "The octets of the file PATH."
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence octets in)
      octets)))

(defun compiled-in-documents (profile)
  "The OpenAPI documents compiled into the systems of PROFILE, each as (NAME .
OCTETS): the application's base, the fragment of every capability and, as
admin/<capability>, that of every administration group."
  (cons (cons "the application"
              (uiop:symbol-call "KONBINI.APP" "APPLICATION-BASE-DOCUMENT"))
        (uiop:symbol-call
         "ALEXANDRIA" "MAPPEND"
         (lambda (service)
           (uiop:symbol-call
            "ALEXANDRIA" "MAPPEND"
            (lambda (capability)
              (let ((name (uiop:symbol-call "KONBINI.APP" "CAPABILITY-SPEC-NAME" capability))
                    (group (uiop:symbol-call "KONBINI.APP" "CAPABILITY-SPEC-ADMINISTRATION"
                                             capability)))
                (cons (cons name (funcall (uiop:symbol-call
                                           "KONBINI.APP" "CAPABILITY-SPEC-FRAGMENT" capability)))
                      (and group
                           (list (cons (concatenate 'string "admin/" name)
                                       (funcall (uiop:symbol-call
                                                 "KONBINI.APP" "ADMINISTRATION-GROUP-FRAGMENT"
                                                 group))))))))
            (uiop:symbol-call "KONBINI.APP" "SERVICE-SPEC-CAPABILITIES" service)))
         (uiop:symbol-call "KONBINI.APP" "PROFILE-SERVICES" profile))))

(defun generated-file (source root)
  "The file `make openapi-sources` writes under ROOT for SOURCE, a path from
the repository root."
  (merge-pathnames (uiop:symbol-call "KONBINI.LIB.OPENAPI" "GENERATED-DOCUMENT-PATH" source)
                   root))

(defun stale-document (profile entry &optional (root (repository-root)))
  "The name of the first OpenAPI document compiled into the systems of
PROFILE, of the table entry ENTRY, whose octets are not those of the file
`make openapi-sources` wrote for its own source under ROOT, or NIL. A document
whose source ENTRY does not name, or whose file is not there, is stale. A fasl
cache can hold older octets when the generated JSON changed and its YAML did
not (a change to the reader, the checks or the script): the systems name the
YAML, not the JSON, as what they depend on."
  (let ((sources (cons (cons "the application" "apps/konbini/openapi/base.yaml")
                       (getf entry :fragment-sources))))
    (car (find-if-not
          (lambda (document)
            (let* ((source (cdr (assoc (car document) sources :test #'string=)))
                   (file (and source (generated-file source root))))
              (and file
                   (uiop:file-exists-p file)
                   (equalp (cdr document) (file-octets file)))))
          (compiled-in-documents profile)))))
