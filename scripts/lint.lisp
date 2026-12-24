;;; The lint entry point: `make lint` loads this file under the
;;; development compiler policy. It runs two lints and exits 0 only when
;;; both pass:
;;;
;;; - the keyword-LOOP lint, on the project's Lisp: the repository is the
;;;   directory above this file's;
;;; - the model and traceability lint of the verification plan's "Layer 0",
;;;   on the source documents, the coverage manifest, the copy of ADR
;;;   0018's assignment and the verification plan, under the repository.
;;;
;;; One argument after --end-toplevel-options, a directory, points the model
;;; lint at the files under that directory instead, at the same paths:
;;; scripts/tests/model-lint-test.sh gives it a fixture tree. The argument
;;; arrives as data and is never read as Lisp. More than one is a usage
;;; error, exit status 2. Then the model lint does not read the repository's
;;; systems either (the tests the manifest names, names defined twice).
(asdf:load-system "konbini.lib.test-support")

(let ((repository (uiop:pathname-parent-directory-pathname
                   (uiop:pathname-directory-pathname *load-truename*)))
      (arguments (uiop:command-line-arguments)))
  (uiop:quit
   (if (rest arguments)
       (progn
         (format *error-output* "~&usage: lint [DIRECTORY]~%  DIRECTORY holds the files the model lint reads; the repository by default.~%")
         2)
       (let ((models (if arguments
                         (uiop:ensure-absolute-pathname
                          (uiop:parse-native-namestring (first arguments) :ensure-directory t)
                          (uiop:getcwd))
                         repository)))
         ;; Both lints run and print, whatever the first one finds.
         (max (konbini.lib.test-support:lint-command! repository)
              (konbini.lib.test-support:model-lint-command! models :repository (and (null arguments) repository)))))))
