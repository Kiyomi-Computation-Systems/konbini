;;;; make spike NAME=platform-facts
;;;;
;;;; Runs each probe in its own sealed SBCL process and saves what it prints
;;;; to out/<probe>.<machine>.txt. RESULT.org quotes those files. Set PROBE to
;;;; run one probe and see its output directly:
;;;;
;;;;   scripts/guix-env sh -c 'PROBE=jzon make spike NAME=platform-facts'

(require "asdf")
(asdf:load-system "serapeum")

(defparameter *here* (uiop:pathname-directory-pathname *load-truename*))
(defparameter *root* (uiop:pathname-parent-directory-pathname
                      (uiop:pathname-parent-directory-pathname *here*)))

(defparameter *probes*
  '("tail-calls" "jzon" "hunchentoot" "shutdown" "sqlite" "interrupt"
    "file-lock" "argon2"))

(defun probe-command (probe)
  (list (namestring (merge-pathnames "scripts/sbcl-sealed.sh" *root*))
        "--non-interactive"
        "--load" (namestring (merge-pathnames "probes/common.lisp" *here*))
        "--load" (namestring (merge-pathnames (format nil "probes/~A.lisp" probe) *here*))))

(defun run-probe (probe)
  (let ((out (merge-pathnames (format nil "out/~A.~(~A~).txt" probe (machine-type)) *here*)))
    (ensure-directories-exist out)
    (format t "~&probe ~A ... " probe)
    (finish-output)
    (multiple-value-bind (output error-output status)
        (uiop:run-program (probe-command probe)
                          :output :string :error-output :output
                          :ignore-error-status t :input nil)
      (declare (ignore error-output))
      (with-open-file (stream out :direction :output :if-exists :supersede)
        (format stream "$ scripts/sbcl-sealed.sh --non-interactive --load probes/common.lisp --load probes/~A.lisp~%" probe)
        (write-string output stream)
        (format stream "~&[exit status ~D]~%" status))
      (format t "exit ~D, ~D verdict line~:P -> ~A~%" status
              (count-if (lambda (line) (uiop:string-prefix-p "VERDICT" line))
                        (uiop:split-string output :separator '(#\Newline)))
              (enough-namestring out *root*))
      status)))

(let ((one (uiop:getenv "PROBE")))
  (if (and one (string/= one ""))
      (uiop:quit
       (nth-value 2 (uiop:run-program (probe-command one)
                                      :output :interactive :error-output :interactive
                                      :ignore-error-status t :input nil)))
      (uiop:quit (if (every #'zerop (mapcar #'run-probe *probes*)) 0 1))))
