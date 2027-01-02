;;;; Loaded before every probe of the fetch-client spike: the binding, the
;;;; hop, the server kit, and the words a probe reports in. GUIDE.org explains
;;;; them. Spike code: read it, never reuse it (spikes/README.org).

(asdf:load-system "serapeum")
(require "sb-posix")

(defpackage #:fetch-client
  (:use #:cl))
(in-package #:fetch-client)

(defparameter *spike-directory*
  (uiop:pathname-parent-directory-pathname
   (uiop:pathname-directory-pathname *load-truename*)))

;;; Reporting

(defun section (title)
  (format t "~&~%== ~A~%" title)
  (finish-output))

(defvar *scratch* nil "The directory SCRATCH-DIRECTORY made, or NIL.")

(defun without-paths (text)
  "TEXT with <scratch>/ and <spike>/ for the two directories whose paths name this
machine: the output is saved in a public repository."
  (let ((shorter (if *scratch*
                     (serapeum:string-replace-all (namestring *scratch*) text "<scratch>/")
                     text)))
    (serapeum:string-replace-all (namestring *spike-directory*) shorter "<spike>/")))

(defun observe (label value)
  "Print one observation and return VALUE."
  (write-string (without-paths (format nil "   ~A: ~S~%" label value)))
  (finish-output)
  value)

(defun verdict (case-number status why)
  "Print the line the runner counts. STATUS is :PASS or :FAIL. A probe may give
several for one case; one failure fails the case."
  (check-type case-number (integer 1 14))
  (check-type status (member :pass :fail))
  (format t "~&VERDICT ~D | ~(~A~) | ~A~%" case-number status
          (substitute #\Space #\Newline (without-paths why)))
  (finish-output)
  status)

;;; Time

(defun seconds-since (start)
  (/ (- (get-internal-real-time) start) (float internal-time-units-per-second 1d0)))

(defmacro timed (&body body)
  "Two values: the first value of BODY, and the seconds it took."
  (let ((start (gensym "START")) (value (gensym "VALUE")))
    `(let* ((,start (get-internal-real-time))
            (,value (progn ,@body)))
       (values ,value (seconds-since ,start)))))

(defun wait-until (predicate &key (timeout 10) (step 0.02))
  "Poll PREDICATE until it is true or TIMEOUT seconds pass. Returns its value."
  (let ((start (get-internal-real-time)))
    (serapeum:nlet poll ()
      (let ((value (funcall predicate)))
        (cond (value value)
              ((> (seconds-since start) timeout) nil)
              (t (sleep step) (poll)))))))

;;; This process

(defun open-descriptors ()
  "How many file descriptors this process has open, less the one that reading
the list takes."
  (1- (length (directory "/proc/self/fd/*" :resolve-symlinks nil))))

(defun status-field (name)
  "A field of /proc/self/status in KiB, such as VmRSS."
  (with-open-file (stream "/proc/self/status")
    (serapeum:nlet next ()
      (let ((line (read-line stream nil nil)))
        (cond ((null line) nil)
              ((uiop:string-prefix-p (format nil "~A:" name) line)
               (parse-integer line :start (1+ (length name)) :junk-allowed t))
              (t (next)))))))

(defun peak-memory ()
  "The most resident memory this process has had, in KiB (VmHWM)."
  (status-field "VmHWM"))

(defun reset-peak-memory! ()
  "Set the peak back to what is resident now, and return it in KiB."
  (with-open-file (stream "/proc/self/clear_refs" :direction :output :if-exists :append)
    (write-string "5" stream))
  (peak-memory))

;;; The transport. SPIKE_CLIENT is read here and nowhere else.

(defparameter *client*
  (let ((name (or (uiop:getenv "SPIKE_CLIENT") "")))
    (cond ((member name '("" "curl") :test #'string=) :curl)
          ((string= name "drakma") :drakma)
          ((string= name "dexador") :dexador)
          (t (format t "SPIKE_CLIENT is ~S; it may be curl, drakma or dexador~%" name)
             (uiop:quit 2))))
  "The client under FETCH-ONE-HOP.")

(defun curl? () (eq :curl *client*))

(defvar *spoiled* '()
  "For the probes: keywords, each a rule that the adapter of a client in Lisp is to
leave out, to see a verdict fail. The curl hop has *TWEAK*.")

(defun spoiled? (rule) (and (member rule *spoiled*) t))

(defun client-directories (directory names instead)
  "The restored directory of each of NAMES, or NIL in its place. INSTEAD is a list of
a name and the directory to find that one in."
  (mapcar (lambda (name)
            (first (directory
                    (merge-pathnames
                     (format nil "../../.guix-env/~A/ocicl/~A-*/"
                             (or (cdr (assoc name instead :test #'string=)) directory) name)
                     *spike-directory*))))
          names))

(defvar *client-directories* '() "Where the systems the project does not pin came from.")

(defun load-client! (system directory names &key instead)
  "Load SYSTEM, with NAMES, which ocicl.csv does not pin, from .guix-env/DIRECTORY/.
They are restored there by hand (COMPARISON.org says how). When one is missing, say so
and end the process with status 0, so that the probe prints no verdict and is not taken
for a crash. Everything else is what ocicl.csv pins."
  (setf *client-directories* (client-directories directory names instead))
  (when (member nil *client-directories*)
    (section system)
    (observe system (format nil "not run: ~A is not restored under .guix-env/~A/ (COMPARISON.org says how)"
                            system directory))
    (uiop:quit 0))
  (asdf:initialize-source-registry
   `(:source-registry
     ,@(mapcar (lambda (found) (list :directory found)) *client-directories*)
     :inherit-configuration))
  (let ((*standard-output* (make-broadcast-stream))
        (*error-output* (make-broadcast-stream)))
    (handler-bind ((warning #'muffle-warning))
      (asdf:load-system system))))

(load (merge-pathnames "binding.lisp" *spike-directory*))
(load (merge-pathnames "hop.lisp" *spike-directory*))
(unless (curl?)
  (fmakunbound 'fetch-one-hop))         ; the adapter defines its own
(ecase *client*
  (:curl nil)
  ;; One compilation unit: the two files of an adapter call each other.
  (:drakma (with-compilation-unit ()
             (load (merge-pathnames "drakma-hop.lisp" *spike-directory*))))
  (:dexador (with-compilation-unit ()
              (load (merge-pathnames "dexador-hop.lisp" *spike-directory*)))))
(load (merge-pathnames "servers.lisp" *spike-directory*))

;;; Foreign memory

(defun number-after (mark text)
  "The number in the first size=\"N\" after the last MARK in TEXT."
  (let ((size (search "size=\"" text :start2 (search mark text :from-end t))))
    (parse-integer text :start (+ size 6) :junk-allowed t)))

(defun malloc-report ()
  "What glibc's malloc_info writes: an XML text, its totals last."
  (cffi:with-foreign-objects ((text :pointer) (size :size))
    (let ((stream (cffi:foreign-funcall "open_memstream" :pointer text :pointer size :pointer)))
      (cffi:foreign-funcall "malloc_info" :int 0 :pointer stream :int)
      (cffi:foreign-funcall "fclose" :pointer stream :int)
      (let ((pointer (cffi:mem-ref text :pointer)))
        (prog1 (cffi:foreign-string-to-lisp pointer)
          (cffi:foreign-funcall "free" :pointer pointer :void))))))

(defun malloc-in-use ()
  "Octets malloc has handed out and not had back, over all arenas. What a thread
keeps in its own small cache counts as handed out."
  (let ((report (malloc-report)))
    (- (+ (number-after "<system type=\"current\"" report)
          (number-after "<total type=\"mmap\"" report))
       (number-after "<total type=\"fast\"" report)
       (number-after "<total type=\"rest\"" report))))
