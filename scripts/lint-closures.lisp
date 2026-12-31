;;; `make lint` loads this file through scripts/sbcl-sealed.sh before scripts/lint.lisp. It
;;; compiles what the conformance lint's probes will load: every system NAME/conformance of a
;;; library and NAME/tests of a service. A probe is killed after +probe-time-limit+, and
;;; Koseki's closure alone takes long to compile (MD-LIF-92); this step has no limit. It judges
;;; nothing: a system that does not load ends it, and `make lint`, with the error.

(let ((root (uiop:pathname-parent-directory-pathname
             (uiop:pathname-directory-pathname *load-truename*))))
  (flet ((load-facets! (pattern facet)
           (dolist (file (directory (merge-pathnames pattern root)))
             (let ((name (concatenate 'string (pathname-name file) facet)))
               (when (asdf:find-system name nil)
                 (asdf:load-system name))))))
    (load-facets! "libraries/*/konbini.lib.*.asd" "/conformance")
    (load-facets! "services/*/konbini.service.*.asd" "/tests")))
