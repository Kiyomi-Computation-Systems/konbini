;;;; The four faults that the predecessor is said to have met in Dexador
;;;; (QUESTION.org, "Why these candidates"), for the version the predecessor pins and
;;;; for the current one: each with Dexador alone, called with the predecessor's
;;;; arguments, and then with the adapter.
;;;;
;;;; "Called with the predecessor's arguments" is: a GET that follows no redirect, takes
;;;; text where the response is text, and has a limit for the connection and one for each
;;;; read. Each version is dexador-faults-child.lisp in a process of its own. No verdict:
;;;; the four are findings. The judged probes ran with the current version.
;;;;
;;;; Both versions run over the cl+ssl, usocket and fast-http that this project pins,
;;;; which are newer than the predecessor's.

(in-package #:fetch-client)

(defun run-version! (version)
  (flet ((path (name) (namestring (merge-pathnames name *spike-directory*))))
    (let ((output (make-string-output-stream)))
      (sb-ext:run-program (path "../../scripts/sbcl-sealed.sh")
                          (list "--non-interactive" "--load" (path "probes/common.lisp")
                                "--load" (path "probes/dexador-faults-child.lisp"))
                          :environment (cons (format nil "SPIKE_DEXADOR=~A" version)
                                             (remove-if (lambda (entry)
                                                          (uiop:string-prefix-p "SPIKE_DEXADOR=" entry))
                                                        (sb-ext:posix-environ)))
                          :input nil :output output :error :output)
      (section (format nil "~:(~A~)'s version" version))
      (write-string (without-paths (get-output-stream-string output)))
      (finish-output))))

(mapc #'run-version! '("predecessor" "current"))
