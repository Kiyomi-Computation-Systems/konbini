;;; `make check-openapi` loads this file through scripts/sbcl-sealed.sh (ADR
;;; 0008, "Validation, artifacts, and publication"; Phase 2 plan, decisions 25
;;; to 29). For each profile of scripts/profiles.lisp and every legal enablement
;;; of it, it composes the document and holds it to the rules of a published
;;; one. Each fault is one line that names the profile, the enabled services,
;;; the reason, the pointer and the detail; any ends the run with status 1.
;;;
;;; `--profile-names` prints the names of the profile table, one a line, and
;;; does nothing else: scripts/tests/profile-names-test.sh holds the shell's
;;; allowlist to them.
;;;
;;; The tests of this script give it, after --end-toplevel-options, `--root
;;; DIR`, to look for the generated documents under DIR/build/openapi/, and
;;; `--base FILE`, a base document to hold to the rules in place of the one
;;; compiled in.
(load (merge-pathnames "profiles.lisp" (or *load-truename* *default-pathname-defaults*)))

(in-package #:konbini.build)

(defun fault-line (profile-name fault)
  "The line that reports FAULT, a publication fault of PROFILE-NAME."
  (flet ((part (reader) (uiop:symbol-call "KONBINI.APP" reader fault)))
    (format nil "check-openapi: profile ~A, enabled ~:[(any)~;~:*~{~A~^,~}~]: ~(~A~) at ~S~@[: ~A~]"
            profile-name
            (part "PUBLICATION-FAULT-ENABLED")
            (part "PUBLICATION-FAULT-REASON")
            (part "PUBLICATION-FAULT-POINTER")
            (part "PUBLICATION-FAULT-DETAIL"))))

(defun option (name)
  "The argument after NAME on the command line, or NIL."
  (second (member name (uiop:command-line-arguments) :test #'string=)))

(defun check-profile (name)
  "The number of faults of the profile NAME, each reported on a line."
  (destructuring-bind (&key system factory own-response-exempt &allow-other-keys)
      (profile-entry name)
    (asdf:load-system system)
    (let ((stale (stale-document
                  (uiop:symbol-call (first factory) (second factory))
                  (profile-entry name)
                  (if (option "--root")
                      (uiop:ensure-directory-pathname (option "--root"))
                      (repository-root)))))
      (when stale
        (format *error-output* "~&check-openapi: profile ~A: the OpenAPI document compiled in ~
                                for ~A is not one that `make openapi-sources` wrote: remove ~
                                the fasl cache and run again~%"
                name stale)
        (uiop:quit 1)))
    (let ((faults (apply #'uiop:symbol-call
                         "KONBINI.APP" "PROFILE-PUBLICATION-FAULTS"
                         (uiop:symbol-call (first factory) (second factory))
                         (build-version)
                         :own-response-exempt own-response-exempt
                         (if (option "--base")
                             (list :base (file-octets (option "--base")))
                             '()))))
      (mapc (lambda (fault) (format *error-output* "~&~A~%" (fault-line name fault))) faults)
      (length faults))))

(when (member "--profile-names" (uiop:command-line-arguments) :test #'string=)
  (format t "~{~A~%~}" (profile-names))
  (finish-output)
  (uiop:quit 0))

(let ((faults (reduce #'+ (mapcar #'check-profile (profile-names)))))
  (format t "~&check-openapi: ~D fault~:P~%" faults)
  (finish-output)
  (uiop:quit (if (zerop faults) 0 1)))
