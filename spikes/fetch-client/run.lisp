;;;; From the root of the checkout:
;;;;
;;;;   spikes/fetch-client/env make spike NAME=fetch-client
;;;;
;;;; spikes/fetch-client/env is scripts/guix-env with curl added. Each probe
;;;; runs in its own sealed SBCL process under `timeout', and what it prints is
;;;; saved to out/<probe>.<machine>.txt as it is printed. RESULT.org quotes
;;;; those files. The run ends with a table of all fourteen cases and a list of
;;;; the probes that did not end well, and it fails unless every case passed and
;;;; that list is empty. A case may have verdicts from several probes: it passes
;;;; only when every probe named for it below gave one and all of them pass. Set PROBE to run one probe and see
;;;; its output directly, saving nothing:
;;;;
;;;;   spikes/fetch-client/env sh -c 'PROBE=close-delimited make spike NAME=fetch-client'
;;;;
;;;; SPIKE_CLIENT names the client: curl, when it is not set, drakma or dexador. Both
;;;; forms take it. What the probes print for the last two is saved to
;;;; out/<client>/<probe>.<machine>.txt, and COMPARISON.org quotes those files:
;;;;
;;;;   spikes/fetch-client/env sh -c 'SPIKE_CLIENT=drakma make spike NAME=fetch-client'

(require "asdf")
(require "sb-posix")
;;; CFFI is for the probes: compiled here, its compiler output stays out of theirs.
(mapc #'asdf:load-system '("serapeum" "cffi"))

(defparameter *here* (uiop:pathname-directory-pathname *load-truename*))
(defparameter *root* (uiop:pathname-parent-directory-pathname
                      (uiop:pathname-parent-directory-pathname *here*)))

(defparameter *client*
  (let ((name (uiop:getenv "SPIKE_CLIENT")))
    (cond ((member name '(nil "" "curl") :test #'equal) "curl")
          ((member name '("drakma" "dexador") :test #'string=) name)
          (t (format t "SPIKE_CLIENT is ~A, not curl, drakma or dexador.~%" name)
             (uiop:quit 2)))))

(defun curl? () (string= "curl" *client*))

(defparameter *curl-only*
  '(("version" . "asks libcurl for its version: lisp-version asks the client")
    ("callback-condition" . "C calls nothing of a client in Lisp: lisp-interrupt")
    ("callback-unwind" . "the same")
    ("drakma-chosen-address" . "the first look at Drakma, without the adapter")
    ("drakma-chosen-address-tls" . "the same")
    ("drakma-silent-tls" . "the same"))
  "Probes with nothing to ask of a client in Lisp, and why.")

(defun skip-reason (probe)
  "Why PROBE is not run for this client, or NIL."
  (cond ((curl?)
         (and (or (uiop:string-prefix-p "lisp-" probe) (string= "dexador-faults" probe))
              "for a client in Lisp"))
        ((and (string= "dexador-faults" probe) (string/= "dexador" *client*))
         "about Dexador")
        (t (cdr (assoc probe *curl-only* :test #'string=)))))

(defparameter *cases*
  '((1 "chosen address" "chosen-address" "url-and-netrc")
    (2 "chosen address with TLS" "chosen-address-tls" "trust-env")
    (3 "silent TLS peer" "silent-tls")
    (4 "silent or dripping peer" "silent-plain")
    (5 "body delimited by close" "close-delimited")
    (6 "compressed bomb" "gzip-bomb")
    (7 "plain body past the limit" "plain-limit" "trailers" "wire-octets")
    (8 "redirect" "redirect")
    (9 "refused schemes" "schemes")
    (10 "proxy variables" "proxy-env")
    (11 "cancellation" "cancel")
    (12 "condition in a callback" "callback-condition" "callback-unwind")
    (13 "two workers, 1,000 requests each" "two-workers")
    (14 "version report" "version"))
  "The cases of QUESTION.org: the number, the title, and the probes that must each
give a verdict on it, so that one that stops early and quietly is noticed. Nothing
takes a case off this list. A probe not named here may give a verdict too.")

(defun cases-of-client ()
  "The same cases. For a client in Lisp, 12 and 14 have probes that ask the same of it,
and 1 and 7 one more each."
  (if (curl?)
      *cases*
      (mapcar (lambda (entry)
                (destructuring-bind (number title . required) entry
                  (case number
                    (1 (list* number title "lisp-reconnect" required))
                    (7 (list* number title "heads-and-chunks" required))
                    (12 (list number "condition or interrupt in the hop" "lisp-interrupt"))
                    (14 (list number title "lisp-version"))
                    (t entry))))
              *cases*)))

;;; Every file in probes/ is a probe, so a builder adds one file and edits
;;; none. The exceptions: common.lisp, and <name>-child.lisp, which a probe
;;; starts itself.
(defparameter *all-probes*
  (sort (remove-if (lambda (name)
                     (or (string= "common" name) (uiop:string-suffix-p name "-child")))
                   (mapcar #'pathname-name
                           (directory (merge-pathnames "probes/*.lisp" *here*))))
        #'string<))

(defparameter *probes* (remove-if #'skip-reason *all-probes*))

(defun print-skipped ()
  (format t "~&probes not run for ~A:~%" *client*)
  (dolist (probe (remove-if-not #'skip-reason *all-probes*))
    (format t "  ~A (~A)~%" probe (skip-reason probe))))

;;; Scratch files, throwaway private keys among them, live under out/tmp/. A probe
;;; deletes its own; those of one that was killed go with the directory the runner
;;; made for the run. A whole run also starts from nothing. One probe alone leaves
;;; the rest of out/tmp/ be: another may be running.
(defparameter *all-scratch* (merge-pathnames "out/tmp/" *here*))

(defun delete-scratch! (directory)
  (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))

(defun make-run-scratch! ()
  "A directory for the probes of this run, which they find in SPIKE_SCRATCH."
  (ensure-directories-exist *all-scratch*)
  (let ((directory (sb-posix:mkdtemp (namestring (merge-pathnames "run-XXXXXX" *all-scratch*)))))
    (sb-posix:setenv "SPIKE_SCRATCH" directory 1)
    (uiop:ensure-directory-pathname directory)))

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
  (let ((out (merge-pathnames (format nil "out/~:[~A/~;~*~]~A.~(~A~).txt"
                                      (curl?) *client* probe (machine-type)) *here*)))
    (ensure-directories-exist out)
    (format t "~&probe ~A ... " probe)
    (finish-output)
    (with-open-file (stream out :direction :output :if-exists :supersede)
      (format stream "$ ~:[SPIKE_CLIENT=~A ~;~*~]scripts/sbcl-sealed.sh --non-interactive --load probes/common.lisp --load probes/~A.lisp~%"
              (curl?) *client* probe)
      (unless (curl?)
        (format stream "[~A. Where a label below says curl, it is the client or its adapter; a handle is a socket or a TLS context. libcurl is loaded and not called.]~%"
                *client*)))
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

(defun case-status (verdicts required)
  "REQUIRED are the probes that must have given one of VERDICTS."
  (cond ((notevery #'verdict-passed? verdicts) :fail)
        ((set-difference required (mapcar #'verdict-probe verdicts) :test #'string=)
         :no-verdict)
        (t :pass)))

(defun cases-without-verdict (statuses)
  "The numbers of the cases whose status is :NO-VERDICT."
  (remove nil (mapcar (lambda (entry status) (and (eq :no-verdict status) (car entry)))
                      (cases-of-client) statuses)))

(defun print-table (verdicts)
  "The table, and the count of cases that did not pass."
  (let ((statuses
          (mapcar (lambda (entry)
                    (destructuring-bind (number title . required) entry
                      (let* ((own (remove number verdicts :key #'verdict-number :test-not #'eql))
                             (status (case-status own required))
                             (silent (set-difference required (mapcar #'verdict-probe own)
                                                     :test #'string=)))
                        (format t "~&| ~2D | ~32A | ~10A |~{ ~A~^;~}~@[ nothing from ~{~A~^, ~}~] |~%"
                                number title
                                (ecase status
                                  (:pass "pass") (:fail "FAIL") (:no-verdict "NO VERDICT"))
                                (mapcar (lambda (verdict)
                                          (format nil "~A: ~:[FAILED: ~;~]~A" (verdict-probe verdict)
                                                  (verdict-passed? verdict) (verdict-why verdict)))
                                        own)
                                silent)
                        status)))
                  (cases-of-client))))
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
      (let ((scratch (make-run-scratch!)))
        (uiop:quit
         (unwind-protect
              (nth-value 2 (uiop:run-program (probe-command one)
                                             :output :interactive :error-output :interactive
                                             :ignore-error-status t :input nil))
           (delete-scratch! scratch))))
      (let ((runs (progn
                    (delete-scratch! *all-scratch*)
                    (make-run-scratch!)
                    (unwind-protect (mapcar #'run-probe *probes*)
                      (delete-scratch! *all-scratch*)))))
        (format t "~&~%client: ~A~%| case | what | verdict | why |~%" *client*)
        (let ((not-passed (print-table (alexandria:mappend #'probe-run-verdicts runs)))
              (bad (print-bad-endings runs)))
          (print-skipped)
          (uiop:quit (if (= 0 not-passed bad) 0 1))))))
