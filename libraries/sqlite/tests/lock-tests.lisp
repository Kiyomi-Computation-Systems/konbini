(in-package #:konbini.lib.sqlite.tests)

;;;; The database lock: in-process tests, and process tests that start a
;;;; fresh sealed SBCL as the other process (flock is per open file
;;;; description, so only another process can hold a lock against us).

;;; Helpers

(defun file-size-of (name)
  "The size in bytes of the file NAME, or NIL when it does not exist."
  (with-open-file (stream name :element-type '(unsigned-byte 8) :if-does-not-exist nil)
    (and stream (file-length stream))))

(defun file-mode-of (name)
  "The permission bits of the file NAME."
  (multiple-value-bind (ok device inode mode) (sb-unix:unix-stat name)
    (declare (ignore device inode))
    (and ok (logand mode #o777))))

(defun descriptor-targets (&optional (process-directory "/proc/self/fd/"))
  "An alist of (descriptor . target name) for the open descriptors below 256
of the process whose /proc fd directory is PROCESS-DIRECTORY."
  (remove nil (mapcar (lambda (descriptor)
                        (let ((target (sb-unix:unix-readlink
                                       (format nil "~A~D" process-directory descriptor))))
                          (and target (cons descriptor target))))
                      (alexandria:iota 256))))

(defun descriptors-at (name &optional (process-directory "/proc/self/fd/"))
  "The descriptors of that process whose target is the file NAME."
  (mapcar #'car (remove name (descriptor-targets process-directory)
                        :key #'cdr :test-not #'string=)))

(defun resolved-directory-name (directory)
  "The native name of the truename of DIRECTORY, ending in a slash."
  (sb-ext:native-namestring (truename (sb-ext:parse-native-namestring
                                       directory nil *default-pathname-defaults*
                                       :as-directory t))))

(defun lock-outcome (database-path)
  "The lock acquire gives for DATABASE-PATH, or the condition it signals."
  (handler-case (acquire-database-lock! database-path)
    (database-error (condition) condition)))

(defun make-symlink! (target link)
  "symlink(2): LINK becomes a symbolic link to TARGET."
  (sb-alien:alien-funcall
   (sb-alien:extern-alien "symlink" (function sb-alien:int sb-alien:c-string sb-alien:c-string))
   target link))

(defun change-mode! (name mode)
  "chmod(2) of NAME to MODE."
  (sb-alien:alien-funcall
   (sb-alien:extern-alien "chmod" (function sb-alien:int sb-alien:c-string sb-alien:unsigned-int))
   name mode))

(defun terminate-process! (pid)
  "kill(2) of PID with SIGTERM."
  (sb-alien:alien-funcall
   (sb-alien:extern-alien "kill" (function sb-alien:int sb-alien:int sb-alien:int))
   pid 15))

;;; In-process tests

(define-test lock-the-directory-of-a-database-is-writable-when-it-is-one-and-lets-files-in
  (with-temporary-directory (directory)
    (flet ((writable? (name)
             (konbini.lib.sqlite:database-directory-writable?
              (concatenate 'string directory name))))
      (true (writable? "app.db"))
      (is equal '() (uiop:directory-files directory) "nothing is made")
      (false (writable? "absent/app.db"))
      (with-open-file (out (concatenate 'string directory "file") :direction :output)
        (write-line "x" out))
      (false (writable? "file/app.db"))
      (ensure-directories-exist (concatenate 'string directory "inner/"))
      (let ((inner (concatenate 'string directory "inner")))
        (unwind-protect
             (dolist (row '((#o700 t) (#o500 nil) (#o600 nil)))
               (change-mode! inner (first row))
               (is eq (second row) (writable? "inner/app.db") "mode ~O" (first row)))
          (change-mode! inner #o700))))
    (fail (konbini.lib.sqlite:database-directory-writable? "app.db") type-error)))

(define-test lock-a-database-file-is-absent-only-when-that-can-be-told
  (with-temporary-directory (directory)
    (flet ((absent? (name)
             (konbini.lib.sqlite:database-file-absent? (concatenate 'string directory name))))
      (true (absent? "app.db"))
      (true (absent? "none/app.db"))
      (ensure-directories-exist (concatenate 'string directory "inner/"))
      (dolist (name '("file" "inner/app.db"))
        (with-open-file (out (concatenate 'string directory name) :direction :output)
          (write-line "x" out)))
      (false (absent? "file"))
      (true (absent? "file/app.db"))
      (let ((inner (concatenate 'string directory "inner")))
        (unwind-protect
             (dolist (row '((#o500 nil t) (#o000 nil nil)))
               (change-mode! inner (first row))
               (is eq (second row) (absent? "inner/app.db") "mode ~O" (first row))
               (is eq (third row) (absent? "inner/none.db") "mode ~O" (first row)))
          (change-mode! inner #o700))))
    (fail (konbini.lib.sqlite:database-file-absent? "app.db") type-error)))

(define-test lock-file-name-appends-lock
  (is string= "/a/b/notes.db.lock" (database-lock-file-name "/a/b/notes.db"))
  (is string= ".lock" (database-lock-file-name "")))

(define-test lock-creates-an-empty-file-and-leaves-it
  (with-temporary-directory (directory)
    (let* ((path (concatenate 'string directory "app.db"))
           (lock-file (concatenate 'string directory "app.db.lock"))
           (lock (acquire-database-lock! path)))
      (true (typep lock 'database-lock))
      (is string= path (database-lock-path lock))
      (is eql 0 (file-size-of lock-file))
      (is eql #o600 (file-mode-of lock-file))
      (false (probe-file path) "the database file was created")
      (acquire-database-lock! path)
      (is eql 0 (file-size-of lock-file))
      (true (probe-file lock-file))
      (false (probe-file path)))))

(define-test a-second-call-returns-the-same-lock-and-opens-nothing
  (with-temporary-directory (directory)
    (let* ((path (concatenate 'string directory "app.db"))
           (lock-file (concatenate 'string (resolved-directory-name directory) "app.db.lock"))
           (first (acquire-database-lock! path)))
      (is = 1 (length (descriptors-at lock-file)))
      (true (eq first (acquire-database-lock! path)))
      (true (eq first (acquire-database-lock! (copy-seq path))))
      (is = 1 (length (descriptors-at lock-file)) "the lock file was opened again")
      ;; Another database in the same directory is another lock.
      (let ((other (acquire-database-lock! (concatenate 'string directory "other.db"))))
        (false (eq first other))))))

(define-test two-spellings-of-a-directory-are-one-lock
  (with-temporary-directory (directory)
    (let* ((real (concatenate 'string directory "real/"))
           (link (concatenate 'string directory "link")))
      (ensure-directories-exist real)
      (is eql 0 (make-symlink! (string-right-trim "/" real) link))
      (let* ((a (acquire-database-lock! (concatenate 'string real "app.db")))
             (b (acquire-database-lock! (concatenate 'string directory "real/./app.db")))
             (c (acquire-database-lock! (concatenate 'string link "/app.db")))
             (d (acquire-database-lock! (concatenate 'string directory "./real//app.db"))))
        (true (eq a b))
        (true (eq a c))
        (true (eq a d))
        (is = 1 (length (descriptors-at (concatenate 'string (resolved-directory-name real)
                                                     "app.db.lock"))))))))

(define-test the-lock-of-an-absent-directory-is-unavailable
  (with-temporary-directory (directory)
    (let ((outcome (lock-outcome (concatenate 'string directory "missing/app.db"))))
      (true (typep outcome 'database-lock-unavailable))
      (when (typep outcome 'database-lock-unavailable)
        (is = sb-unix:enoent (database-lock-unavailable-errno outcome))
        (true (search "missing" (princ-to-string outcome)))))
    (false (probe-file (concatenate 'string directory "missing/")))))

(define-test the-lock-in-an-unwritable-directory-is-unavailable
  (if (zerop (sb-unix:unix-getuid))
      (format t "~&SKIPPED: running as root, a directory cannot be made unwritable.~%")
      (with-temporary-directory (directory)
        (let ((locked (concatenate 'string directory "ro/")))
          (ensure-directories-exist locked)
          (is eql 0 (change-mode! (string-right-trim "/" locked) #o500))
          (unwind-protect
               (let ((outcome (lock-outcome (concatenate 'string locked "app.db"))))
                 (true (typep outcome 'database-lock-unavailable))
                 (when (typep outcome 'database-lock-unavailable)
                   (is = 13 (database-lock-unavailable-errno outcome)))
                 (false (probe-file (concatenate 'string locked "app.db.lock"))))
            (change-mode! (string-right-trim "/" locked) #o700))))))

(define-test eight-threads-get-the-same-lock
  (with-temporary-directory (directory)
    (let* ((path (concatenate 'string directory "app.db"))
           (lock-file (concatenate 'string (resolved-directory-name directory) "app.db.lock"))
           (start (sb-thread:make-semaphore))
           (threads (mapcar (lambda (index)
                              (declare (ignore index))
                              (sb-thread:make-thread
                               (lambda ()
                                 (wait-for start)
                                 (acquire-database-lock! path))))
                            (alexandria:iota 8))))
      (sb-thread:signal-semaphore start 8)
      (let ((locks (mapcar (lambda (thread) (join-within thread "a lock thread" nil)) threads)))
        (true (every (lambda (lock) (eq lock (first locks))) locks))
        (true (typep (first locks) 'database-lock))
        (is = 1 (length (descriptors-at lock-file)))))))

(defun descriptor-flags (descriptor)
  "fcntl(descriptor, F_GETFD)."
  (sb-alien:alien-funcall
   (sb-alien:extern-alien "fcntl" (function sb-alien:int sb-alien:int sb-alien:int))
   descriptor 1))

(define-test the-lock-descriptor-is-close-on-exec
  (with-temporary-directory (directory)
    (acquire-database-lock! (concatenate 'string directory "app.db"))
    (let ((descriptors (descriptors-at (concatenate 'string (resolved-directory-name directory)
                                                    "app.db.lock"))))
      (is = 1 (length descriptors))
      (is = 1 (logand 1 (descriptor-flags (first descriptors))))
      ;; The check can fail: an ordinary descriptor does not have the flag.
      (with-open-file (stream (concatenate 'string directory "plain") :direction :output)
        (is = 0 (logand 1 (descriptor-flags (sb-sys:fd-stream-fd stream))))))))

;;; Process tests

(defconstant +child-time-limit+ 120 "Seconds to wait for a line from a child.")

(defun repository-file (relative-name)
  "The native name of RELATIVE-NAME under the repository root."
  (sb-ext:native-namestring
   (merge-pathnames relative-name
                    (merge-pathnames "../../" (asdf:system-source-directory "konbini.lib.sqlite")))))

(defun start-lock-child! (database-path)
  "Start a fresh sealed SBCL that loads tests/lock-child.lisp and tries the
lock of DATABASE-PATH. Its standard error is merged into its output."
  (sb-ext:run-program
   (repository-file "scripts/sbcl-sealed.sh")
   (list "--non-interactive"
         "--load" (sb-ext:native-namestring
                   (merge-pathnames "lock-child.lisp"
                                    (asdf:system-relative-pathname "konbini.lib.sqlite" "tests/")))
         "--end-toplevel-options" database-path)
   :search nil :wait nil :input :stream :output :stream :error :output
   :environment (sb-ext:posix-environ)))

(defun child-verdict (process)
  "The line, held or refused, that the child PROCESS prints. Fail with what
the child printed when it ends or the time limit passes first."
  (let ((stream (sb-ext:process-output process))
        (deadline (+ (get-internal-real-time) (* +child-time-limit+ internal-time-units-per-second))))
    (labels ((next (printed)
               (cond ((listen stream)
                      (let ((line (read-line stream nil nil)))
                        (cond ((null line) (finish printed "the child ended without a verdict"))
                              ((member line '("held" "refused") :test #'string=) line)
                              (t (next (cons line printed))))))
                     ((not (sb-ext:process-alive-p process))
                      (if (listen stream)
                          (next printed)
                          (finish printed "the child ended without a verdict")))
                     ((>= (get-internal-real-time) deadline)
                      (finish printed "the child gave no verdict within the time limit"))
                     (t (sb-sys:wait-until-fd-usable (sb-sys:fd-stream-fd stream) :input 1/4)
                        (next printed))))
             (finish (printed why)
               (error "~A; it printed:~%~{~A~%~}" why (reverse printed))))
      (next '()))))

(defun stop-child! (process)
  "Let PROCESS go: kill it when alive, reap it and close its streams."
  (when (sb-ext:process-alive-p process)
    (sb-ext:process-kill process 9))
  (sb-ext:process-wait process)
  (sb-ext:process-close process))

(defmacro with-lock-child ((process database-path) &body body)
  "BODY with PROCESS a lock child for DATABASE-PATH, always reaped."
  `(let ((,process (start-lock-child! ,database-path)))
     (unwind-protect (progn ,@body)
       (stop-child! ,process))))

(define-test process-a-lock-held-by-a-child-is-held
  (with-temporary-directory (directory)
    (let ((path (concatenate 'string directory "app.db")))
      (with-lock-child (child path)
        (is string= "held" (child-verdict child))
        (let ((outcome (lock-outcome path)))
          (true (typep outcome 'database-lock-held))
          (when (typep outcome 'database-lock-held)
            (is string= path (database-error-path outcome))
            (true (search path (princ-to-string outcome))))
          ;; The refused attempt left no descriptor behind.
          (is = 0 (length (descriptors-at (concatenate 'string (resolved-directory-name directory)
                                                       "app.db.lock")))))))))

(define-test process-a-killed-holder-leaves-the-lock-free
  (with-temporary-directory (directory)
    (let ((path (concatenate 'string directory "app.db"))
          (lock-file (concatenate 'string directory "app.db.lock")))
      (with-lock-child (child path)
        (is string= "held" (child-verdict child))
        (sb-ext:process-kill child 9)
        (sb-ext:process-wait child))
      (let ((lock (lock-outcome path)))
        (true (typep lock 'database-lock) "~A" lock))
      (is eql 0 (file-size-of lock-file))
      (true (probe-file lock-file)))))

(define-test process-a-lock-held-by-this-process-is-refused-to-a-child
  (with-temporary-directory (directory)
    (let ((path (concatenate 'string directory "app.db")))
      (acquire-database-lock! path)
      (with-lock-child (child path)
        (is string= "refused" (child-verdict child))))))

(defun system-call! (command)
  "Run COMMAND with system(3), a fork of this process that keeps every
descriptor that is not close-on-exec, as RUN-PROGRAM does not."
  (sb-alien:alien-funcall
   (sb-alien:extern-alien "system" (function sb-alien:int sb-alien:c-string))
   command))

(defun wait-for-process-name (pid name)
  "Wait up to ten seconds until /proc/PID/comm is NAME; true when it is."
  (serapeum:nlet poll ((attempts 100))
    (cond ((with-open-file (stream (format nil "/proc/~D/comm" pid) :if-does-not-exist nil)
             (and stream (equal (read-line stream nil nil) name)))
           t)
          ((zerop attempts) nil)
          (t (sleep 1/10) (poll (1- attempts))))))

(define-test process-a-child-of-the-holder-does-not-inherit-the-lock
  (with-temporary-directory (directory)
    (let* ((path (concatenate 'string directory "app.db"))
           (lock-file (concatenate 'string (resolved-directory-name directory) "app.db.lock"))
           (pid-file (concatenate 'string directory "pid"))
           (pid nil))
      (acquire-database-lock! path)
      (is = 1 (length (descriptors-at lock-file)))
      (unwind-protect
           (progn
             (is eql 0 (system-call! (format nil "sleep 30 </dev/null >/dev/null 2>&1 & echo $! > '~A'"
                                             pid-file)))
             (setf pid (with-open-file (stream pid-file) (parse-integer (read-line stream))))
             (true (wait-for-process-name pid "sleep") "the sleeper did not start")
             (let ((targets (descriptor-targets (format nil "/proc/~D/fd/" pid))))
               (true targets "cannot read /proc/~D/fd" pid)
               (is equal '() (descriptors-at lock-file (format nil "/proc/~D/fd/" pid))))
             ;; And the lock is still refused to another process.
             (with-lock-child (child path)
               (is string= "refused" (child-verdict child))))
        (when pid (terminate-process! pid))))))

;;; The path rules

(define-test a-relative-database-path-is-a-type-error-and-opens-nothing
  ;; A regression of the check would make a lock file in the working directory:
  ;; remove every file this test could have made, but only those it did make.
  (let* ((lock-files '("konbini-relative-lock-test.db.lock" ".lock"))
         (before (remove-if-not #'sb-unix:unix-lstat lock-files)))
    (unwind-protect
         (progn
           (fail (acquire-database-lock! "konbini-relative-lock-test.db") 'type-error)
           (fail (acquire-database-lock! "./konbini-relative-lock-test.db") 'type-error)
           (fail (acquire-database-lock! "") 'type-error)
           (is equal '() (set-difference (remove-if-not #'sb-unix:unix-lstat lock-files) before
                                         :test #'string=)
               "no lock file landed in the current directory"))
      (dolist (name (set-difference lock-files before :test #'string=))
        (when (sb-unix:unix-lstat name)
          (sb-unix:unix-unlink name))))))

(define-test a-regular-file-where-the-directory-should-be-is-enotdir
  (with-temporary-directory (directory)
    (write-octets! (concatenate 'string directory "plainfile") (octet-vector 1 2 3))
    (let ((outcome (lock-outcome (concatenate 'string directory "plainfile/app.db"))))
      (true (typep outcome 'database-lock-unavailable))
      (when (typep outcome 'database-lock-unavailable)
        (is = 20 (database-lock-unavailable-errno outcome))))
    (is equal '("plainfile") (directory-names directory) "no lock file was made")
    (is equalp (octet-vector 1 2 3) (read-octets (concatenate 'string directory "plainfile")))))

(define-test a-database-path-that-is-a-symbolic-link-is-eloop
  (with-temporary-directory (directory)
    (let ((real (concatenate 'string directory "app.db"))
          (alias (concatenate 'string directory "alias.db"))
          (dangling (concatenate 'string directory "dangling.db")))
      (write-octets! real (octet-vector))
      (is eql 0 (make-symlink! real alias))
      (is eql 0 (make-symlink! (concatenate 'string directory "nowhere.db") dangling))
      (dolist (path (list alias dangling))
        (let ((outcome (lock-outcome path)))
          (true (typep outcome 'database-lock-unavailable) "~A" path)
          (when (typep outcome 'database-lock-unavailable)
            (is = 40 (database-lock-unavailable-errno outcome))
            (is string= path (database-error-path outcome)))))
      (dolist (name '("alias.db.lock" "dangling.db.lock" "app.db.lock"))
        (false (sb-unix:unix-lstat (concatenate 'string directory name))
               "~A was made" name)))))

(define-test an-absent-database-file-is-still-lockable
  (with-temporary-directory (directory)
    (let ((outcome (lock-outcome (concatenate 'string directory "new.db"))))
      (true (typep outcome 'database-lock))
      (is equal '("new.db.lock") (directory-names directory)))))
