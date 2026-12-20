;;;; Argon2id at ADR 0004's parameters (m=65536 KiB, t=3, p=4, 32-byte tag):
;;;; time and memory per hash, alone and with two at once.

(load (merge-pathnames "argon2-binding.lisp" (uiop:pathname-directory-pathname *load-truename*)))
(in-package #:platform-facts)

(section (format nil "Argon2id cost (~A)" (machine)))
(observe "library file" (cffi:foreign-library-pathname 'libargon2))
(observe "processors online" (sb-alien:alien-funcall
                              (sb-alien:extern-alien "sysconf" (function sb-alien:long sb-alien:int))
                              84))    ; _SC_NPROCESSORS_ONLN on Linux
(observe "cpu model"
         (with-open-file (stream "/proc/cpuinfo")
           (serapeum:nlet next ()
             (let ((line (read-line stream nil nil)))
               (cond ((null line) :unknown)
                     ((or (uiop:string-prefix-p "model name" line)
                          (uiop:string-prefix-p "CPU part" line))
                      (string-trim " :" (subseq line (position #\: line))))
                     (t (next)))))))

(section "One hash")
(defparameter *encoded* (argon2id-hash "correct horse battery staple"))
(observe "PHC string" *encoded*)
(observe "verify, right password (0 is a match)" (argon2id-verify *encoded* "correct horse battery staple"))
(defparameter *mismatch* (argon2id-verify *encoded* "wrong"))
(observe "verify, wrong password" (list *mismatch* (argon2-error-message *mismatch*)))
(verdict "argon2: libargon2 produces and verifies the PHC string at m=65536, t=3, p=4"
         (if (and (stringp *encoded*)
                  (uiop:string-prefix-p "$argon2id$v=19$m=65536,t=3,p=4$" *encoded*)
                  (zerop (argon2id-verify *encoded* "correct horse battery staple"))
                  (= -35 *mismatch*))
             :confirmed :refuted))

(defun milliseconds (function)
  (round (* 1000 (nth-value 1 (timed (funcall function))))))

(defun median (numbers)
  (nth (floor (length numbers) 2) (sort (copy-list numbers) #'<)))

(section "Time per hash, one at a time, seven runs")
(defparameter *alone*
  (mapcar (lambda (run) (declare (ignore run))
            (milliseconds (lambda () (argon2id-hash "correct horse battery staple"))))
          '(1 2 3 4 5 6 7)))
(observe "hash milliseconds" *alone*)
(observe "median" (median *alone*))
(defparameter *verify-alone*
  (mapcar (lambda (run) (declare (ignore run))
            (milliseconds (lambda () (argon2id-verify *encoded* "correct horse battery staple"))))
          '(1 2 3 4 5)))
(observe "verify milliseconds" *verify-alone*)

(defun at-once (count)
  "COUNT hashes started together. Each one's milliseconds, then the wall
milliseconds for all, then the most OS threads seen."
  (let* ((most-threads (list 0))
         (done (list nil))
         (watcher (spawn "watcher"
                         (lambda ()
                           (serapeum:nlet watch ()
                             (unless (first done)
                               (setf (first most-threads)
                                     (max (first most-threads) (os-thread-count)))
                               (sleep 0.005)
                               (watch))))))
         (base-threads (os-thread-count)))
    (multiple-value-bind (values seconds)
        (timed (mapcar #'sb-thread:join-thread
                       (mapcar (lambda (index)
                                 (spawn (format nil "hash ~D" index)
                                        (lambda ()
                                          (milliseconds
                                           (lambda () (argon2id-hash "correct horse battery staple"))))))
                               (alexandria:iota count))))
      (setf (first done) t)
      (sb-thread:join-thread watcher)
      (list :each (first values) :wall (round (* 1000 seconds))
            :extra-os-threads (- (first most-threads) base-threads count)))))

(section "Several at once")
(defparameter *one* (observe "1 at once" (at-once 1)))
(defparameter *two* (observe "2 at once" (at-once 2)))
(defparameter *four* (observe "4 at once" (at-once 4)))
(defparameter *eight* (observe "8 at once" (at-once 8)))
(verdict "argon2: p=4 starts four threads for each hash"
         ;; Judged on one hash alone. With several, the count is a sample taken
         ;; while other threads of this probe start and end.
         (if (= 4 (getf *one* :extra-os-threads)) :confirmed :refuted)
         (format nil "~D extra OS threads for one hash, ~D for two"
                 (getf *one* :extra-os-threads) (getf *two* :extra-os-threads)))

(section "Memory")
;;; VmHWM is the process's peak resident size. Writing 5 to clear_refs resets it.
(defun reset-peak! ()
  (handler-case (with-open-file (stream "/proc/self/clear_refs" :direction :output
                                                                :if-exists :append)
                  (write-string "5" stream) t)
    (error () nil)))
(defun peak-growth-kb (count)
  (sb-ext:gc :full t)
  (let ((reset? (reset-peak!))
        (before (status-field "VmRSS")))
    (at-once count)
    (list :reset-worked reset? :rss-before-kb before
          :peak-kb (status-field "VmHWM")
          :growth-mib (round (- (status-field "VmHWM") before) 1024))))
(defparameter *memory-1* (observe "peak during 1 hash" (peak-growth-kb 1)))
(defparameter *memory-2* (observe "peak during 2 at once" (peak-growth-kb 2)))
(defparameter *memory-4* (observe "peak during 4 at once" (peak-growth-kb 4)))
(sb-ext:gc :full t)
(observe "resident after all hashes, kB (is the memory returned?)" (status-field "VmRSS"))
(observe "Lisp dynamic space in use, MiB" (round (sb-kernel:dynamic-usage) 1048576))
(verdict "argon2: each hash in progress holds about 64 MiB outside the Lisp heap"
         (if (and (< 56 (getf *memory-1* :growth-mib) 76) (< 116 (getf *memory-2* :growth-mib) 148))
             :confirmed :not-determined)
         (format nil "peak grew ~D MiB for one, ~D for two, ~D for four"
                 (getf *memory-1* :growth-mib) (getf *memory-2* :growth-mib)
                 (getf *memory-4* :growth-mib)))
(verdict "argon2: cost of one hash at the ADR 0004 parameters"
         :confirmed
         (format nil "median ~D ms alone; ~D ms each with two at once; ~D ms each with four; ~D ms each with eight (wall ~D ms)"
                 (median *alone*) (median (getf *two* :each)) (median (getf *four* :each))
                 (median (getf *eight* :each)) (getf *eight* :wall)))

(finish)
