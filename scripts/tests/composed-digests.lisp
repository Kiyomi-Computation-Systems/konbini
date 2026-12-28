;;;; For full-test.sh: one line for each legal enablement of the full profile,
;;;; "AKAIBU SHIMBUN TENKI DIGEST", each of the first three true or false, and
;;;; the last the digest of the document composed for it (ADR 0008).
;;;; fake-koseki is required, so it is in each.
;;;;
;;;;   scripts/sbcl-sealed.sh --non-interactive --load THIS-FILE
(asdf:load-system "konbini.app/full")

(dolist (akaibu '(t nil))
  (dolist (shimbun '(t nil))
    (dolist (tenki '(t nil))
      (format t "~(~A ~A ~A~) ~A~%"
              (if akaibu "true" "false") (if shimbun "true" "false") (if tenki "true" "false")
              (konbini.lib.openapi:canonical-digest
               (konbini.app::compose-profile-document
                (konbini.app.full:make-full-profile)
                (append '(:fake-koseki)
                        (when akaibu '(:fake-akaibu))
                        (when shimbun '(:fake-shimbun))
                        (when tenki '(:fake-tenki)))
                "0.0.0-dev"))))))
