;;;; An advisory lock on a file beside the database (ADR 0005, "Database
;;;; lock"): taken, refused to a second process without waiting, released
;;;; when the holder is killed with SIGKILL, and what a second use inside the
;;;; holding process does. Two containers sharing a volume: see image/.

(load (merge-pathnames "lock-lib.lisp" (uiop:pathname-directory-pathname *load-truename*)))
(in-package #:platform-facts)

(section (format nil "Advisory file lock (~A)" (machine)))
(defparameter *directory* (scratch-directory "file-lock"))
(observe "filesystem of the scratch directory"
         (string-trim '(#\Newline)
                      (uiop:run-program (list "sh" "-c" (format nil "df -T ~A | tail -n 1" (namestring *directory*)))
                                        :output :string :ignore-error-status t)))

(defun launch-child (path kind hold)
  (uiop:launch-program
   (list (namestring (merge-pathnames "../../../scripts/sbcl-sealed.sh" (probe-directory)))
         "--non-interactive" "--load"
         (namestring (merge-pathnames "lock-child.lisp" (probe-directory))))
   :output :stream :error-output :output :input nil
   :environment (list* (format nil "PROBE_LOCK_PATH=~A" path)
                       (format nil "PROBE_LOCK_KIND=~(~A~)" kind)
                       (format nil "PROBE_LOCK_HOLD=~D" hold)
                       (sb-ext:posix-environ))))

(defun lock-line (process)
  "The child's line that says whether it got the lock."
  (serapeum:nlet next ()
    (let ((line (read-line (uiop:process-info-output process) nil nil)))
      (cond ((null line) :no-lock-line)
            ((uiop:string-prefix-p "lock:" line) line)
            (t (next))))))

(defun attempt (path kind)
  "A child that tries the lock and exits. Its line and its exit status."
  (let* ((child (launch-child path kind 0))
         (line (lock-line child)))
    (list line (uiop:wait-process child))))

(defun locked? (attempt) (eql 0 (second attempt)))

(defun probe-kind (kind)
  (section (format nil "~(~A~): two processes" kind))
  (let* ((path (namestring (merge-pathnames (format nil "probe.db.~(~A~).lock" kind) *directory*)))
         (holder (launch-child path kind 60))
         (holder-line (observe "holder" (lock-line holder)))
         (second-attempt (observe "a second process while the holder lives (line, exit status)"
                                  (attempt path kind))))
    (declare (ignorable holder-line))
    (sb-posix:kill (uiop:process-info-pid holder) sb-posix:sigkill)
    (observe "holder's exit status after SIGKILL" (uiop:wait-process holder))
    (let ((after-kill (observe "a process after the holder was killed" (attempt path kind))))
      (observe "lock file size in bytes" (with-open-file (stream path) (file-length stream)))
      (section (format nil "~(~A~): a second use inside the holding process" kind))
      (let* ((fd-1 (platform-facts.lock:open-lock-file path))
             (first-lock (observe "this process takes the lock" (platform-facts.lock:try-lock fd-1 kind)))
             (fd-2 (platform-facts.lock:open-lock-file path))
             (again (observe "the same process, a second descriptor, tries again"
                             (platform-facts.lock:try-lock fd-2 kind)))
             (while-both (observe "another process meanwhile" (attempt path kind))))
        (declare (ignorable first-lock))
        (sb-posix:close fd-2)
        (let ((after-close (observe "another process after the second descriptor was closed (the first is still open)"
                                    (attempt path kind))))
          (sb-posix:close fd-1)
          (list :kind kind
                :refused-while-held? (not (locked? second-attempt))
                :refusal second-attempt
                :free-after-kill? (locked? after-kill)
                :second-use-in-process again
                :held-against-others? (not (locked? while-both))
                :survives-closing-another-descriptor? (not (locked? after-close))))))))

(defparameter *lockf* (probe-kind :lockf))
(defparameter *flock* (probe-kind :flock))

(section "Verdicts")
(dolist (result (list *lockf* *flock*))
  (let ((kind (getf result :kind)))
    (verdict (format nil "file lock (~(~A~)): refused to a second process at once" kind)
             (if (getf result :refused-while-held?) :confirmed :refuted)
             (princ-to-string (first (getf result :refusal))))
    (verdict (format nil "file lock (~(~A~)): released when the holder is killed with SIGKILL" kind)
             (if (getf result :free-after-kill?) :confirmed :refuted))
    (verdict (format nil "file lock (~(~A~)): the holding process keeps it whatever else it does with the file" kind)
             (if (getf result :survives-closing-another-descriptor?) :confirmed :refuted)
             (format nil "a second attempt inside the process gave ~S; after closing that second descriptor, another process ~:[took the lock~;was still refused~]"
                     (getf result :second-use-in-process)
                     (getf result :survives-closing-another-descriptor?)))))
(verdict "adr 0005: the lock can be implemented with sb-posix alone"
         (if (and (getf *lockf* :refused-while-held?) (getf *lockf* :free-after-kill?))
             :confirmed :refuted)
         "sb-posix:lockf gives a POSIX record lock; sb-posix has no flock(2), which this probe reached through sb-alien")

(finish)
