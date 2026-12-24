(in-package #:konbini.lib.test-support)

;;;; The seal check behind `make verify-sealed` (ADR 0002, "Sealed source
;;;; registry"). SEAL-VIOLATIONS is the pure decision: given the systems a
;;;; dependency closure names and the files they resolved to, which broke
;;;; the seal. SYSTEM-CLOSURE and PROJECT-SYSTEM-NAMES read those facts from
;;;; ASDF.

(defstruct (seal-roots (:copier nil))
  "Where a system may resolve from. PROJECT is the list of directories
searched recursively for project systems, PROJECT-FILES the list of the
project's definition files that sit outside them, VENDOR the directory of
the vendored libraries, and IMPLEMENTATION the directory of the Lisp
implementation's own systems, or NIL when it is not known."
  (project '() :read-only t :type list)
  (project-files '() :read-only t :type list)
  (vendor nil :read-only t :type pathname)
  (implementation nil :read-only t :type (or null pathname)))

(defun repository-seal-roots (root)
  "The seal roots of the repository at ROOT, a directory pathname: the roots
scripts/sbcl-sealed.sh gives ASDF, and the running SBCL's own directory.
Symbolic links are resolved, as they are in the files ASDF reports."
  (check-type root pathname)
  (let ((root (uiop:truenamize root))
        (implementation (uiop:lisp-implementation-directory)))
    (make-seal-roots
     :project (mapcar (lambda (directory) (merge-pathnames directory root))
                      '("apps/" "services/" "libraries/"))
     :project-files (list (merge-pathnames "konbini.product.asd" root))
     :vendor (merge-pathnames "ocicl/" root)
     :implementation (and implementation (uiop:truenamize implementation)))))

(defstruct (resolved-system (:copier nil))
  "A system NAME and the definition FILE it resolved to, or NIL when it has
none: a system that was not found, or one the implementation provides
without a definition file."
  (name "" :read-only t :type string)
  (file nil :read-only t :type (or null pathname)))

(defstruct (seal-violation (:copier nil))
  "A SYSTEM that broke the seal, the FILE it resolved to or NIL, and the
REASON, one of :RESERVED-NAME, :NOT-FOUND, :OUTSIDE-ALLOWED-ROOTS,
:PROJECT-SYSTEM-OUTSIDE-PROJECT and :FOREIGN-SYSTEM-INSIDE-PROJECT."
  (system "" :read-only t :type string)
  (file nil :read-only t :type (or null pathname))
  (reason nil :read-only t :type keyword))

(defun implementation-system? (name)
  "True when NAME names a system SBCL itself provides: ASDF, UIOP or a
contrib, whose names all begin sb-."
  (or (member (asdf:primary-system-name name) '("asdf" "uiop") :test #'string=)
      (uiop:string-prefix-p "sb-" name)))

(defun violation-reason (name file roots)
  "The reason the system NAME, resolved to FILE or NIL, breaks the seal of
ROOTS, or NIL when it does not."
  (let ((primary (asdf:primary-system-name name)))
    (flet ((under? (directory) (and directory (uiop:subpathp file directory)))
           (in-project? ()
             (or (some (lambda (directory) (uiop:subpathp file directory))
                       (seal-roots-project roots))
                 (member file (seal-roots-project-files roots) :test #'equal))))
      (cond ((string= primary "konbini") :reserved-name)
            ((null file)
             ;; ASDF and UIOP are part of the image and have no file. A
             ;; contrib has one, so a file-less sb- name is a typo.
             (if (member primary '("asdf" "uiop") :test #'string=) nil :not-found))
            ((uiop:string-prefix-p "konbini." name)
             (if (in-project?) nil :project-system-outside-project))
            ((in-project?) :foreign-system-inside-project)
            ((under? (seal-roots-vendor roots)) nil)
            ((and (implementation-system? name)
                  (under? (seal-roots-implementation roots)))
             nil)
            (t :outside-allowed-roots)))))

(defun seal-violations (systems roots)
  "The SEAL-VIOLATIONs among SYSTEMS, a list of RESOLVED-SYSTEMs, judged
against ROOTS, a SEAL-ROOTS, in the order of SYSTEMS; the empty list when
the seal holds. The rules, from ADR 0002:

- the bare name konbini and its secondary systems are reserved;
- a system must resolve to a file, unless it is ASDF or UIOP;
- a konbini.* system resolves from a project root, never from the vendor
  tree or anywhere else;
- nothing but konbini.* systems lives in a project root; and
- every other system resolves from the vendor tree, or is SBCL's own."
  (check-type systems list)
  (check-type roots seal-roots)
  (mappend (lambda (system)
             (let ((reason (violation-reason (resolved-system-name system)
                                              (resolved-system-file system)
                                              roots)))
               (and reason
                    (list (make-seal-violation :system (resolved-system-name system)
                                               :file (resolved-system-file system)
                                               :reason reason)))))
           systems))

(defun dependency-names (dependency)
  "The list of system names DEPENDENCY, one entry of an ASDF :DEPENDS-ON
list, asks for in this image: a name, (:VERSION name version),
(:REQUIRE name), or (:FEATURE expression dependency), which asks for
nothing when the feature expression is false. A dependency that a false
feature guards is therefore not checked on this platform."
  (check-type dependency (or string symbol cons))
  (ematch dependency
    ((type string) (list dependency))
    ((type symbol) (list (string-downcase dependency)))
    ((list* :version name _) (dependency-names name))
    ((list :require name) (dependency-names name))
    ((list :feature expression inner)
     (if (uiop:featurep expression) (dependency-names inner) '()))))

(defun find-system-quietly (name)
  "The ASDF system called NAME, or NIL when there is none or its definition
does not load."
  (handler-case (asdf:find-system name nil)
    (asdf:system-definition-error () nil)))

(defun direct-dependencies (system)
  "The names of the systems SYSTEM, an ASDF system, depends on directly,
build-time dependencies included."
  (mappend #'dependency-names
           (append (asdf:system-defsystem-depends-on system)
                   (asdf:system-depends-on system))))

(defun system-definition-file (system)
  "The truename of the file that defines SYSTEM, an ASDF system, or NIL when
it has none. A secondary system that records no file of its own is defined
by its primary system's file: the ASDF that SBCL bundles (3.3.1) records
none for a system that a package-inferred system makes from a source file,
such as ningle/main, where a later ASDF records the primary's."
  (check-type system asdf:system)
  (let* ((name (asdf:component-name system))
         (primary (asdf:primary-system-name name))
         (file (or (asdf:system-source-file system)
                   (and (string/= primary name)
                        (let ((owner (find-system-quietly primary)))
                          (and owner (asdf:system-source-file owner)))))))
    (and file (uiop:truenamize file))))

(defun system-closure (names)
  "A RESOLVED-SYSTEM for each system in NAMES, a list of system names, and
for every system they depend on, directly or not, each once. A system that
cannot be found is listed without a file."
  (check-type names list)
  (let ((seen (make-hash-table :test 'equal)))
    (labels ((visit (name resolved)
               (if (gethash name seen)
                   resolved
                   (let ((system (find-system-quietly name)))
                     (setf (gethash name seen) t)
                     (reduce (lambda (resolved dependency) (visit dependency resolved))
                             (if system (direct-dependencies system) '())
                             :initial-value
                             (cons (make-resolved-system
                                    :name name
                                    :file (and system (system-definition-file system)))
                                   resolved))))))
      (nreverse (reduce (lambda (resolved name) (visit name resolved))
                        names :initial-value '())))))

(defun project-system-names (roots)
  "The names of every system that the definition files of ROOTS, a
SEAL-ROOTS, define: the .asd files under its project directories and its
project files. Loads each definition file."
  (check-type roots seal-roots)
  (let ((files (append (remove-if-not #'probe-file (seal-roots-project-files roots))
                       (mappend (lambda (directory)
                                  (directory (merge-pathnames "**/*.asd" directory)))
                                (seal-roots-project roots)))))
    (dolist (file files)
      (asdf:load-asd file))
    (let ((defined (make-hash-table :test 'equal)))
      (dolist (file files)
        (setf (gethash (namestring file) defined) t))
      ;; REGISTERED-SYSTEM does not search: a system registered earlier from
      ;; a file that has since gone is passed over, not looked for again.
      (sort (remove-if-not (lambda (name)
                             (let* ((system (asdf:registered-system name))
                                    (file (and system (asdf:system-source-file system))))
                               (and file (gethash (namestring file) defined))))
                           (asdf:registered-systems))
            #'string<))))

(defun verify-sealed-command! (root)
  "Check that every project system of the repository at ROOT, a directory
pathname, and everything it depends on, resolves inside the seal. Return the
process exit status: 0 when it does, otherwise 1 after printing each
violation to *ERROR-OUTPUT*."
  (check-type root pathname)
  (let* ((roots (repository-seal-roots root))
         (names (project-system-names roots))
         (closure (system-closure names))
         (violations (seal-violations closure roots)))
    (dolist (violation violations)
      (format *error-output* "~&verify-sealed: ~A: ~(~A~)~@[ (~A)~]~%"
              (seal-violation-system violation)
              (seal-violation-reason violation)
              (seal-violation-file violation)))
    (cond (violations 1)
          ((endp names)
           (format *error-output* "~&verify-sealed: found no project system under ~A~%" root)
           1)
          (t (format t "~&verify-sealed: ~D project system~:P and ~D dependenc~:@P resolve inside the seal~%"
                     (length names) (- (length closure) (length names)))
             0))))
