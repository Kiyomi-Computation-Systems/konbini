;;; `make openapi PROFILE=...` loads this file through scripts/sbcl-sealed.sh
;;; (ADR 0008, "Validation, artifacts, and publication"). The one argument after
;;; --end-toplevel-options is the profile name.
;;;
;;; It composes the document of the profile's default activation at the default
;;; mounts, with the version a build says, and writes it to
;;; build/openapi/openapi.json as its canonical octets, and its digest,
;;; "sha256:" and 64 hexadecimal digits and a newline, to
;;; build/openapi/openapi.json.sha256.
(load (merge-pathnames "profiles.lisp" (or *load-truename* *default-pathname-defaults*)))

(in-package #:konbini.build)

(multiple-value-bind (name entry) (selected-profile-entry "openapi")
  (destructuring-bind (&key system factory &allow-other-keys) entry
    (asdf:load-system system)
    (let ((stale (stale-document (uiop:symbol-call (first factory) (second factory)) entry)))
      (when stale
        (format *error-output* "~&openapi: the OpenAPI document compiled in for ~A is not one ~
                                that `make openapi-sources` wrote: remove the fasl cache and ~
                                run again~%"
                stale)
        (uiop:quit 1)))
    (let* ((profile (uiop:symbol-call (first factory) (second factory)))
           (enabled (mapcar (lambda (spec) (uiop:symbol-call "KONBINI.APP" "SERVICE-SPEC-ID" spec))
                            (remove-if-not
                             (lambda (spec)
                               (uiop:symbol-call "KONBINI.APP" "SERVICE-SPEC-DEFAULT-ENABLED?" spec))
                             (uiop:symbol-call "KONBINI.APP" "PROFILE-SERVICES" profile))))
           (document (uiop:symbol-call "KONBINI.APP" "COMPOSE-PROFILE-DOCUMENT"
                                       profile enabled (build-version)))
           (text (uiop:symbol-call "KONBINI.LIB.OPENAPI" "CANONICAL-JSON" document))
           (path (merge-pathnames "build/openapi/openapi.json" (repository-root))))
      (ensure-directories-exist path)
      (with-open-file (out path :direction :output :if-exists :supersede
                                :external-format :utf-8)
        (write-string text out))
      (with-open-file (out (merge-pathnames "build/openapi/openapi.json.sha256" (repository-root))
                           :direction :output :if-exists :supersede)
        (write-line (uiop:symbol-call "KONBINI.LIB.OPENAPI" "CANONICAL-DIGEST" document) out))
      (format t "~&openapi: ~A (profile ~A)~%" (namestring path) name))))
