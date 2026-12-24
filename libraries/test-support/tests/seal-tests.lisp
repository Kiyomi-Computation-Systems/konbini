(in-package #:konbini.lib.test-support.tests)

;;; SEAL-VIOLATIONS decides, from system names and the files they resolved
;;; to, whether dependency resolution stayed inside the roots of ADR 0002.
;;; SYSTEM-CLOSURE reads those names and files from ASDF.

(defparameter *test-seal-roots*
  (make-seal-roots :project (list #p"/repo/apps/" #p"/repo/services/" #p"/repo/libraries/")
                   :project-files (list #p"/repo/konbini.product.asd")
                   :vendor #p"/repo/ocicl/"
                   :implementation #p"/gnu/store/abc-sbcl/lib/sbcl/")
  "The roots of a repository at /repo, for the tests below.")

(defun violation-reasons (&rest entries)
  "The (NAME . REASON) pairs SEAL-VIOLATIONS reports for ENTRIES, each a
list of a system name and the file it resolved to or NIL."
  (mapcar (lambda (violation)
            (cons (seal-violation-system violation) (seal-violation-reason violation)))
          (seal-violations (mapcar (lambda (entry)
                                     (make-resolved-system :name (first entry)
                                                           :file (second entry)))
                                   entries)
                           *test-seal-roots*)))

(define-test seal-accepts-the-allowed-roots
  (is equal '()
      (violation-reasons
       '("konbini.product" #p"/repo/konbini.product.asd")
       '("konbini.lib.config" #p"/repo/libraries/config/konbini.lib.config.asd")
       '("konbini.lib.config/tests" #p"/repo/libraries/config/konbini.lib.config.asd")
       '("konbini.service.akaibu/http" #p"/repo/services/akaibu/konbini.service.akaibu.asd")
       '("konbini.app/full" #p"/repo/apps/konbini/konbini.app.asd")
       '("alexandria" #p"/repo/ocicl/alexandria-1/alexandria.asd")
       '("sb-posix" #p"/gnu/store/abc-sbcl/lib/sbcl/contrib/sb-posix.asd")
       '("asdf" nil)
       '("uiop" nil))))

(define-test seal-rejects-a-dependency-outside-every-root
  (is equal '(("alexandria" . :outside-allowed-roots))
      (violation-reasons '("alexandria" #p"/home/dev/quicklisp/dists/alexandria/alexandria.asd")))
  (is equal '(("rogue" . :outside-allowed-roots))
      (violation-reasons '("rogue" #p"/repo/plans/rogue.asd")))
  ;; A path that merely starts with the same characters is not inside.
  (is equal '(("rogue" . :outside-allowed-roots))
      (violation-reasons '("rogue" #p"/repo/ocicl-other/rogue.asd"))))

(define-test seal-rejects-a-project-system-from-the-vendor-tree-or-a-host
  (is equal '(("konbini.lib.config" . :project-system-outside-project))
      (violation-reasons '("konbini.lib.config" #p"/repo/ocicl/konbini/konbini.lib.config.asd")))
  (is equal '(("konbini.lib.config" . :project-system-outside-project))
      (violation-reasons '("konbini.lib.config" #p"/home/dev/other/konbini.lib.config.asd")))
  ;; The repository root is not a recursive root: only the product file.
  (is equal '(("konbini.rogue" . :project-system-outside-project))
      (violation-reasons '("konbini.rogue" #p"/repo/konbini.rogue.asd"))))

(define-test seal-rejects-a-foreign-system-inside-the-project
  (is equal '(("helper" . :foreign-system-inside-project))
      (violation-reasons '("helper" #p"/repo/libraries/config/helper.asd"))))

(define-test seal-rejects-the-reserved-names
  (is equal '(("konbini" . :reserved-name))
      (violation-reasons '("konbini" #p"/repo/ocicl/konbini/konbini.asd")))
  (is equal '(("konbini/tests" . :reserved-name))
      (violation-reasons '("konbini/tests" #p"/repo/libraries/x/konbini.asd"))))

(define-test seal-rejects-a-system-that-did-not-resolve
  (is equal '(("serapeum" . :not-found))
      (violation-reasons '("serapeum" nil)))
  (is equal '(("konbini.lib.config" . :not-found))
      (violation-reasons '("konbini.lib.config" nil)))
  ;; An SBCL contrib resolves to a file like any other system. A name that
  ;; only looks like one, and resolved to nothing, is a typo.
  (is equal '(("sb-posx" . :not-found))
      (violation-reasons '("sb-posx" nil)))
  ;; SBCL's own name does not excuse a file from somewhere else.
  (is equal '(("sb-posix" . :outside-allowed-roots))
      (violation-reasons '("sb-posix" #p"/home/dev/contrib/sb-posix.asd"))))

(define-test repository-seal-roots-are-the-roots-of-adr-0002
  (uiop:with-temporary-file (:pathname marker)
    (let* ((root (uiop:pathname-directory-pathname (truename marker)))
           (roots (repository-seal-roots root)))
      (is equal (list (merge-pathnames "apps/" root)
                      (merge-pathnames "services/" root)
                      (merge-pathnames "libraries/" root))
          (seal-roots-project roots))
      (is equal (list (merge-pathnames "konbini.product.asd" root))
          (seal-roots-project-files roots))
      (is equal (merge-pathnames "ocicl/" root) (seal-roots-vendor roots))
      (is equal (truename (uiop:lisp-implementation-directory))
          (seal-roots-implementation roots)))))

(defun call-with-scratch-repository (files function)
  "Call FUNCTION with the root of a fresh temporary directory that holds
FILES, a list of (RELATIVE-PATH . CONTENT) pairs of strings, then delete the
directory."
  (let ((root (uiop:ensure-directory-pathname
               (uiop:run-program '("mktemp" "-d") :output '(:string :stripped t)))))
    (unwind-protect
         (progn
           (dolist (file files)
             (let ((path (merge-pathnames (car file) root)))
               (ensure-directories-exist path)
               (alexandria:write-string-into-file (cdr file) path)))
           (funcall function (truename root)))
      (uiop:delete-directory-tree root :validate (constantly t))
      ;; Forget the systems the scratch files defined: their files are gone.
      (dolist (name (asdf:registered-systems))
        (when (search "scratch" name)
          (asdf:clear-system name))))))

(defun command-result (command root)
  "The exit status COMMAND, a function of a repository root, returns for
ROOT, and what it printed to *ERROR-OUTPUT*, as two values."
  (let* ((errors (make-string-output-stream))
         (status (let ((*standard-output* (make-broadcast-stream))
                       (*error-output* errors))
                   (funcall command root))))
    (values status (get-output-stream-string errors))))

(define-test verify-sealed-command-passes-a-sealed-repository
  (call-with-scratch-repository
   '(("libraries/a/konbini.lib.scratch-sealed.asd"
      . "(defsystem \"konbini.lib.scratch-sealed\" :depends-on (\"alexandria\" \"sb-posix\"))"))
   (lambda (root)
     ;; alexandria resolves from the real vendor tree, which is not this
     ;; scratch repository's: that is the violation a wrong root must show.
     (multiple-value-bind (status errors) (command-result #'verify-sealed-command! root)
       (is = 1 status)
       (true (search "alexandria: outside-allowed-roots" errors))
       (false (search "konbini.lib.scratch-sealed:" errors))
       (false (search "sb-posix" errors))))))

(define-test verify-sealed-command-fails-on-each-kind-of-leak
  (call-with-scratch-repository
   '(("libraries/a/konbini.lib.scratch-leaky.asd"
      . "(defsystem \"konbini.lib.scratch-leaky\" :depends-on (\"scratch-no-such-library\" \"sb-posx\"))")
     ("services/b/scratch-foreign.asd" . "(defsystem \"scratch-foreign\")"))
   (lambda (root)
     (multiple-value-bind (status errors) (command-result #'verify-sealed-command! root)
       (is = 1 status)
       (true (search "scratch-no-such-library: not-found" errors))
       (true (search "sb-posx: not-found" errors))
       (true (search "scratch-foreign: foreign-system-inside-project" errors))))))

(define-test verify-sealed-command-fails-when-it-finds-no-system
  (call-with-scratch-repository
   '(("plans/readme.txt" . "nothing to check"))
   (lambda (root)
     (multiple-value-bind (status errors) (command-result #'verify-sealed-command! root)
       (is = 1 status)
       (true (search "found no project system" errors))))))

(define-test verify-sealed-command-passes-a-system-without-dependencies
  (call-with-scratch-repository
   '(("apps/a/konbini.scratch-alone.asd" . "(defsystem \"konbini.scratch-alone\")"))
   (lambda (root)
     (is = 0 (command-result #'verify-sealed-command! root)))))

(define-test seal-reports-every-violation-in-order
  (is equal '(("a" . :outside-allowed-roots) ("konbini" . :reserved-name))
      (violation-reasons '("a" #p"/elsewhere/a.asd")
                         '("alexandria" #p"/repo/ocicl/alexandria-1/alexandria.asd")
                         '("konbini" #p"/elsewhere/konbini.asd"))))

(define-test dependency-names-reads-every-form-of-dependency
  (is equal '("a") (dependency-names "a"))
  (is equal '("a") (dependency-names '(:version "a" "1.2")))
  (is equal '("sb-posix") (dependency-names '(:require "sb-posix")))
  (is equal '("a") (dependency-names '(:feature :sbcl "a")))
  (is equal '("a") (dependency-names '(:feature :sbcl (:version "a" "1"))))
  (is equal '() (dependency-names '(:feature :no-such-feature-anywhere "a")))
  (is equal '("a") (dependency-names :a)))

(defun closure-names (system)
  "The names in SYSTEM-CLOSURE of SYSTEM."
  (mapcar #'resolved-system-name (system-closure (list system))))

(define-test system-closure-follows-dependencies-transitively
  (let ((names (closure-names "konbini.lib.test-support/tests")))
    (true (member "konbini.lib.test-support/tests" names :test #'string=))
    (true (member "konbini.lib.test-support" names :test #'string=))
    (true (member "parachute" names :test #'string=))
    ;; Reached only through a dependency of a dependency.
    (true (member "documentation-utils" names :test #'string=))
    (is = (length names) (length (remove-duplicates names :test #'string=)))))

(define-test system-closure-records-a-missing-system-without-a-file
  (let ((entries (system-closure (list "konbini.lib.no-such-system"))))
    (is = 1 (length entries))
    (false (resolved-system-file (first entries)))))

(define-test a-secondary-system-with-no-file-of-its-own-has-its-primary-s
  ;; What SBCL's bundled ASDF gives for a system a package-inferred system
  ;; makes, such as ningle/main: a system that records no source file.
  (let ((part (make-instance 'asdf:system :name "konbini.lib.test-support/a-part-with-no-file"))
        (orphan (make-instance 'asdf:system :name "konbini.lib.no-such-system/a-part")))
    (false (asdf:system-source-file part))
    (is equal (uiop:truenamize (asdf:system-source-file
                                (asdf:find-system "konbini.lib.test-support")))
        (system-definition-file part))
    (false (system-definition-file orphan))
    (is equal (system-definition-file (asdf:find-system "konbini.lib.test-support"))
        (system-definition-file (asdf:find-system "konbini.lib.test-support/tests")))))

(define-test the-running-image-is-sealed
  ;; The real thing: this system's own closure, against the real roots.
  (let* ((root (uiop:pathname-parent-directory-pathname
                (uiop:pathname-parent-directory-pathname
                 (asdf:system-source-directory "konbini.lib.test-support"))))
         (violations (seal-violations
                      (system-closure (list "konbini.lib.test-support/tests"))
                      (repository-seal-roots root))))
    (is equal '() violations)))
