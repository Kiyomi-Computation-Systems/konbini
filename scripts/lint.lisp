;;; The lint entry point: `make lint` loads this file under the
;;; development compiler policy. It runs three lints and exits 0 only when
;;; all pass:
;;;
;;; - the keyword-LOOP lint, on the project's Lisp: the repository is the
;;;   directory above this file's;
;;; - the model and traceability lint of the verification plan's "Layer 0",
;;;   on the source documents, the coverage manifest, the copy of ADR
;;;   0018's assignment and the verification plan, under the repository;
;;; - the conformance lint (ADR 0002, "Conformance checks"), on the services
;;;   under services/ of the repository: each must run the groups the
;;;   assignment gives it, except the runs that
;;;   .plans/verification/conformance-pending.tsv lists as pending. That list
;;;   is judged too, and its absence is a finding. It starts a fresh process
;;;   for each service. With no service and nothing pending it says so and
;;;   passes, as it does until Phase 3.
;;;
;;; One argument after --end-toplevel-options, a directory, points the model
;;; lint at the files under that directory instead, at the same paths:
;;; scripts/tests/model-lint-test.sh gives it a fixture tree. The argument
;;; arrives as data and is never read as Lisp. More than one is a usage
;;; error, exit status 2. Then the model lint does not read the repository's
;;; systems either (the tests the manifest names, names defined twice), and
;;; the conformance lint does not run.
;;;
;;; Two arguments, --conformance and a directory, aim the conformance lint, and
;;; only it, at the services under that directory, with the scripts of this
;;; repository: scripts/tests/conformance-lint-test.sh gives it a fixture tree.
;;; The other lints read the repository, so the exit status shows that this
;;; script takes the conformance lint's status into account.
(asdf:load-system "konbini.lib.test-support")

(defun directory-argument (text)
  "TEXT, a command-line argument, as an absolute directory pathname."
  (uiop:ensure-absolute-pathname (uiop:parse-native-namestring text :ensure-directory t)
                                 (uiop:getcwd)))

(let* ((repository (uiop:pathname-parent-directory-pathname
                    (uiop:pathname-directory-pathname *load-truename*)))
       (arguments (uiop:command-line-arguments))
       (conformance? (and (= 2 (length arguments)) (string= "--conformance" (first arguments)))))
  (uiop:quit
   (if (and (rest arguments) (not conformance?))
       (progn
         (format *error-output* "~&usage: lint [DIRECTORY]~%  DIRECTORY holds the files the model lint reads; the repository by default.~%")
         2)
       (let ((models (if (and arguments (not conformance?))
                         (directory-argument (first arguments))
                         repository)))
         ;; Every lint runs and prints, whatever the first one finds.
         (max (konbini.lib.test-support:lint-command! repository)
              (konbini.lib.test-support:model-lint-command!
               models :repository (and (or conformance? (null arguments)) repository))
              (cond (conformance?
                     (konbini.lib.test-support:conformance-lint-command!
                      (directory-argument (second arguments)) :tooling repository))
                    (arguments 0)
                    (t (konbini.lib.test-support:conformance-lint-command! repository))))))))
