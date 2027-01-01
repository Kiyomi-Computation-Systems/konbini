;;;; From the root of the checkout:
;;;;
;;;;   spikes/fetch-client/env make spike NAME=fetch-client
;;;;
;;;; spikes/fetch-client/env is scripts/guix-env with curl added. Each probe
;;;; runs in its own sealed SBCL process under `timeout', and what it prints is
;;;; saved to out/<probe>.<machine>.txt as it is printed. RESULT.org quotes
;;;; those files. The run ends with a table of all fourteen cases and a list of
;;;; the probes that did not end well, and it fails unless every case passed and
;;;; that list is empty. Set PROBE to run one probe and see
;;;; its output directly, saving nothing:
;;;;
;;;;   spikes/fetch-client/env sh -c 'PROBE=close-delimited make spike NAME=fetch-client'

(require "asdf")
;;; CFFI is for the probes: compiled here, its compiler output stays out of theirs.
(mapc #'asdf:load-system '("serapeum" "cffi"))

(defparameter *here* (uiop:pathname-directory-pathname *load-truename*))
(defparameter *root* (uiop:pathname-parent-directory-pathname
                      (uiop:pathname-parent-directory-pathname *here*)))

(defparameter *cases*
  '((1 . "chosen address") (2 . "chosen address with TLS") (3 . "silent TLS peer")
    (4 . "silent or dripping peer") (5 . "body delimited by close")
    (6 . "compressed bomb") (7 . "plain body past the limit") (8 . "redirect")
    (9 . "refused schemes") (10 . "proxy variables") (11 . "cancellation")
    (12 . "condition in a callback") (13 . "two workers, 1,000 requests each")
    (14 . "version report"))
  "The cases of QUESTION.org. Nothing takes one off this list.")

;;; Every file in probes/ is a probe, so a builder adds one file and edits
;;; none. The exceptions: common.lisp, and <name>-child.lisp, which a probe
;;; starts itself.
(defparameter *probes*
  (sort (remove-if (lambda (name)
                     (or (string= "common" name) (uiop:string-suffix-p name "-child")))
                   (mapcar #'pathname-name
                           (directory (merge-pathnames "probes/*.lisp" *here*))))
        #'string<))

;;; A probe that hangs is a result too. Each probe gets this long, and its
;;; output goes to the file as it is printed, so what it said before it hung
;;; is kept. `timeout' is coreutils; it exits 124 when the limit passes.
(defparameter *probe-seconds* 180)

(defun probe-command (probe)
  (list "timeout" "-k" "5" (princ-to-string *probe-seconds*)
        (namestring (merge-pathnames "scripts/sbcl-sealed.sh" *root*))
        "--non-interactive"
        "--load" (namestring (merge-pathnames "probes/common.lisp" *here*))
        "--load" (namestring (merge-pathnames (format nil "probes/~A.lisp" probe) *here*))))

(defstruct verdict
  (number nil :read-only t) (passed? nil :read-only t)
  (why nil :read-only t) (probe nil :read-only t))

(defun parse-verdict (line probe status)
  "The verdict on LINE, or NIL. A pass from a probe that did not end well is
not a pass."
  (let* ((first-bar (and (uiop:string-prefix-p "VERDICT " line) (position #\| line)))
         (second-bar (and first-bar (position #\| line :start (1+ first-bar)))))
    (when second-bar
      (let ((why (string-trim " " (subseq line (1+ second-bar)))))
        (make-verdict
         :number (parse-integer line :start 8 :end first-bar :junk-allowed t)
         :passed? (and (zerop status)
                       (string= "pass" (string-trim " " (subseq line (1+ first-bar) second-bar))))
         :why (if (zerop status)
                  why
                  (format nil "~A [the probe exited ~D]" why status))
         :probe probe)))))

(defun ending (status)
  "What exit STATUS of `timeout' means. 137 is a kill: the time limit's second
blow, or one from outside."
  (case status
    (124 (format nil "stopped after ~D seconds" *probe-seconds*))
    (137 "killed")
    (t (format nil "exit ~D" status))))

(defstruct probe-run
  (probe nil :read-only t) (status nil :read-only t) (verdicts nil :read-only t))

(defun hide-checkout! (file)
  "Write <checkout>/ for the path of this checkout in FILE: it names a person's
home directory, and the repository is public."
  (let ((text (serapeum:string-replace-all (namestring *root*) (uiop:read-file-string file)
                                           "<checkout>/")))
    (with-open-file (stream file :direction :output :if-exists :supersede)
      (write-string text stream))))

(defun run-probe (probe)
  "Run PROBE, save its output, and return its PROBE-RUN."
  (let ((out (merge-pathnames (format nil "out/~A.~(~A~).txt" probe (machine-type)) *here*)))
    (ensure-directories-exist out)
    (format t "~&probe ~A ... " probe)
    (finish-output)
    (with-open-file (stream out :direction :output :if-exists :supersede)
      (format stream "$ scripts/sbcl-sealed.sh --non-interactive --load probes/common.lisp --load probes/~A.lisp~%" probe))
    (let ((status (nth-value 2 (uiop:run-program (probe-command probe)
                                                 :output out :if-output-exists :append
                                                 :error-output :output
                                                 :ignore-error-status t :input nil))))
      (with-open-file (stream out :direction :output :if-exists :append)
        (when (member status '(124 137))
          (format stream "~&[~A]~%" (ending status)))
        (format stream "~&[exit status ~D]~%" status))
      (hide-checkout! out)
      (let ((verdicts (remove nil (mapcar (lambda (line) (parse-verdict line probe status))
                                          (uiop:read-file-lines out)))))
        (format t "exit ~D, ~D verdict line~:P -> ~A~%" status (length verdicts)
                (enough-namestring out *root*))
        (finish-output)
        (make-probe-run :probe probe :status status :verdicts verdicts)))))

(defun case-status (verdicts)
  (cond ((null verdicts) :no-verdict)
        ((every #'verdict-passed? verdicts) :pass)
        (t :fail)))

(defun cases-without-verdict (statuses)
  "The numbers of the cases whose status is :NO-VERDICT."
  (remove nil (mapcar (lambda (entry status) (and (eq :no-verdict status) (car entry)))
                      *cases* statuses)))

(defun print-table (verdicts)
  "The table, and the count of cases that did not pass."
  (let ((statuses
          (mapcar (lambda (entry)
                    (destructuring-bind (number . title) entry
                      (let* ((own (remove number verdicts :key #'verdict-number :test-not #'eql))
                             (status (case-status own)))
                        (format t "~&| ~2D | ~32A | ~10A |~{ ~A~^;~} |~%" number title
                                (ecase status
                                  (:pass "pass") (:fail "FAIL") (:no-verdict "NO VERDICT"))
                                (mapcar (lambda (verdict)
                                          (format nil "~A: ~:[FAILED: ~;~]~A" (verdict-probe verdict)
                                                  (verdict-passed? verdict) (verdict-why verdict)))
                                        own))
                        status)))
                  *cases*)))
    (format t "~&~D pass, ~D fail, ~D without a verdict~@[: cases ~{~D~^, ~}~]~%"
            (count :pass statuses) (count :fail statuses) (count :no-verdict statuses)
            (cases-without-verdict statuses))
    (count :pass statuses :test-not #'eq)))

(defun print-bad-endings (runs)
  "Name the probes that did not exit with 0, verdicts or none, and count them."
  (let ((bad (remove 0 runs :key #'probe-run-status :test #'eql)))
    (format t "~&probes that exited non-zero or were stopped: ~:[none~;~:*~{~A~^, ~}~]~%"
            (mapcar (lambda (run)
                      (format nil "~A (~A, ~D verdict line~:P)" (probe-run-probe run)
                              (ending (probe-run-status run))
                              (length (probe-run-verdicts run))))
                    bad))
    (length bad)))

(let ((one (uiop:getenv "PROBE")))
  (if (and one (string/= one ""))
      (uiop:quit
       (nth-value 2 (uiop:run-program (probe-command one)
                                      :output :interactive :error-output :interactive
                                      :ignore-error-status t :input nil)))
      (let ((runs (mapcar #'run-probe *probes*)))
        (format t "~&~%| case | what | verdict | why |~%")
        (let ((not-passed (print-table (alexandria:mappend #'probe-run-verdicts runs)))
              (bad (print-bad-endings runs)))
          (uiop:quit (if (= 0 not-passed bad) 0 1))))))
