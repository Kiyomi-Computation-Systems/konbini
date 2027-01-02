;;;; Case 12, second half: what happens when a non-local exit does unwind
;;;; through curl_easy_perform or curl_multi_perform, which is shown and not judged;
;;;; and that an interrupt does not, which is: a thread terminated at any moment of a
;;;; whole FETCH-ONE-HOP, and a SIGINT, must leave no descriptor, handle or foreign
;;;; memory. The verdict of case 12 is this one and callback-condition.lisp's.
;;;;
;;;; Each scenario is callback-unwind-child.lisp in a process of its own, under
;;;; a time limit, because it may crash or hang. This process only starts them,
;;;; repeats what they print, and sums up.
;;;;
;;;; A name that ends in -multi performs the hop's own way. Of those, the
;;;; terminate- and sigint- scenarios must leave nothing behind, because
;;;; interrupts are taken between two calls of curl only. The last lines say so.
;;;;
;;;; SCENARIO=<name> runs one of them alone.
;;;;
;;;; To watch the verdict fail: SPIKE_BREAK=interrupts has the children take interrupts
;;;; at any time, as SBCL does by itself.

(in-package #:fetch-client)

(defparameter *scenarios*
  '(("write" . "a condition unwinds from the write callback, 200 times")
    ("write-multi" . "the same, through curl_multi_perform")
    ("header" . "a condition unwinds from the header callback, 200 times")
    ("header-multi" . "the same, through curl_multi_perform")
    ("progress" . "a condition unwinds from the progress callback, 200 times")
    ("progress-multi" . "the same, through curl_multi_perform")
    ("reuse" . "the same easy handle is used again after an unwind")
    ("terminate-waiting" . "terminate-thread while curl waits for a silent peer, 50 times")
    ("terminate-receiving" . "terminate-thread while curl receives at full speed, 50 times")
    ("terminate-waiting-multi"
     . "terminate-thread at any moment of the real hop, a silent peer, 50 times")
    ("terminate-receiving-multi"
     . "terminate-thread at any moment of the real hop, a body at full speed, 50 times")
    ("terminate-handshake-multi"
     . "terminate-thread at any moment of the real hop, TLS handshake unanswered, 50 times")
    ("terminate-deferred" . "terminate-thread with interrupts deferred around curl_easy_perform")
    ("sigint" . "SIGINT to the main thread while curl waits")
    ("sigint-multi" . "the same, the hop's own way")
    ("stack-handled" . "stack exhaustion in the write callback, handled outside the hop")
    ("stack-handled-multi" . "the same, through curl_multi_perform")
    ("stack-unhandled" . "stack exhaustion in the write callback, not handled")
    ("unhandled" . "(error c) in the write callback, C not an ERROR, not handled")))

(defparameter *scenario-seconds* 40)

(defun child-command (scenario)
  (flet ((path (name) (namestring (merge-pathnames name *spike-directory*))))
    (list "timeout" "-k" "2" (princ-to-string *scenario-seconds*)
          (path "../../scripts/sbcl-sealed.sh") "--non-interactive"
          "--load" (path "probes/common.lisp")
          "--load" (path "probes/callback-unwind-child.lisp")
          "--end-toplevel-options" scenario)))

(defun without-directory (line)
  "LINE, with the path of this checkout shortened."
  (serapeum:string-replace-all (namestring *spike-directory*) line ""))

(defun print-output! (lines)
  "LINES, as far as a backtrace. It would be long and name this checkout."
  (let ((end (or (position-if (lambda (line) (uiop:string-prefix-p "Backtrace for" line)) lines)
                 (length lines))))
    (format t "~&~{~A~%~}" (mapcar #'without-directory (subseq lines 0 end)))
    (when (< end (length lines))
      (format t "   [a backtrace of ~D lines, left out]~%" (- (length lines) end)))
    (finish-output)))

(defun output-file (scenario)
  (scratch-file (format nil "~A.txt" scenario)))

(defun run-scenario! (scenario)
  "Run SCENARIO, keep what it prints, and return its exit status."
  (nth-value 2 (uiop:run-program (child-command scenario)
                                 :output (output-file scenario) :error-output :output
                                 :input nil :ignore-error-status t)))

(defun run-together! (scenarios)
  "Their exit statuses. They run four at a time, to fit the probe's time limit;
each counts only what its own process holds."
  (scratch-directory)                   ; made here once, not by four threads
  (alexandria:mappend
   (lambda (batch)
     (mapcar #'sb-thread:join-thread
             (mapcar (lambda (scenario)
                       (sb-thread:make-thread #'run-scenario! :arguments (list scenario)))
                     batch)))
   (serapeum:batches scenarios 4)))

(defun report! (scenario title status)
  "Print what SCENARIO printed, and return how it ended."
  (section (format nil "~A: ~A" scenario title))
  (let ((lines (uiop:read-file-lines (output-file scenario))))
    (print-output! lines)
    (observe "exit status" status)
    (cond ((member status '(124 137)) :hung)
          ((and (zerop status) (member "END" lines :test #'string=)) :survived)
          (t (list :died status)))))

(defun samples (scenario)
  "The samples SCENARIO printed, as property lists, in order. A sample may take
several lines."
  (let ((text (uiop:read-file-string (output-file scenario))))
    (serapeum:nlet next ((start 0) (samples '()))
      (let ((found (search "(:DESCRIPTORS" text :start2 start)))
        (if found
            (multiple-value-bind (sample end)
                (let ((*read-eval* nil)) (read-from-string text t nil :start found))
              (next end (cons sample samples)))
            (nreverse samples))))))

(defun threads-in-transfer (scenario)
  "How many of the threads that SCENARIO terminated had made a multi handle by then,
or NIL when it says nothing of it."
  (let* ((mark "had made a multi handle by then: ")
         (text (uiop:read-file-string (output-file scenario)))
         (at (search mark text)))
    (and at (parse-integer text :start (+ at (length mark)) :junk-allowed t))))

(defun growth (scenario)
  "What SCENARIO held more at its last sample than at its first."
  (let* ((samples (samples scenario))
         (before (first samples))
         (after (car (last samples))))
    (flet ((more (key) (- (getf after key) (getf before key))))
      (if (rest samples)
          (list :descriptors (more :descriptors) :malloc (more :malloc-in-use)
                :easy-handles (- (more :handles-created) (more :cleanup-returned))
                :multi-handles (- (more :multis-created) (more :multis-freed))
                :performs-left-by-unwinding (- (more :performs-entered)
                                               (more :performs-returned)))
          :no-two-samples))))

(defun nothing-left? (scenario)
  "True when SCENARIO ended with what it began with. Malloc's count moves by a
few hundred octets with what threads cache; one lost handle is over 20,000."
  (let ((growth (growth scenario)))
    (and (listp growth)
         (zerop (getf growth :descriptors))
         (zerop (getf growth :easy-handles))
         (zerop (getf growth :multi-handles))
         (zerop (getf growth :performs-left-by-unwinding))
         (< (getf growth :malloc) 4096))))

(let* ((only (uiop:getenv "SCENARIO"))
       (chosen (if only
                   (remove only *scenarios* :key #'car :test-not #'string=)
                   *scenarios*))
       (statuses (run-together! (mapcar #'car chosen)))
       (endings (mapcar (lambda (entry status) (report! (car entry) (cdr entry) status))
                        chosen statuses)))
  (section "summary: how the process of each scenario ended, and what it held more at its end")
  (mapc (lambda (entry ending) (observe (car entry) (list ending (growth (car entry)))))
        chosen endings)
  (section "conclusion")
  (let* ((interrupted (remove-if-not (lambda (name)
                                       (and (uiop:string-suffix-p name "-multi")
                                            (or (uiop:string-prefix-p "terminate-" name)
                                                (uiop:string-prefix-p "sigint-" name))))
                                     (mapcar #'car chosen)))
         (leaky (remove-if #'nothing-left? interrupted))
         ;; Most threads must have been terminated while curl held something.
         (idle (remove-if (lambda (name)
                            (let ((count (threads-in-transfer name)))
                              (or (null count) (> count 25))))
                          interrupted))
         (missing (remove-if (lambda (name) (member name interrupted :test #'string=))
                             '("terminate-waiting-multi" "terminate-receiving-multi"
                               "terminate-handshake-multi" "sigint-multi"))))
    (verdict 12
             (if (or leaky idle missing) :fail :pass)
             (if (or leaky idle missing)
                 (format nil "~@[an interrupt mid-hop left something, or died: ~{~A~^, ~}; ~]~@[too few threads were in a transfer: ~{~A~^, ~}; ~]~@[not run: ~{~A~^, ~}~]"
                         leaky idle missing)
                 "a thread terminated at any moment of a hop, 50 times each with a silent peer, a body at full speed and a TLS handshake unanswered, leaves nothing, nor does a SIGINT"))))
