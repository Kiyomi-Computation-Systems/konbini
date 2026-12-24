(in-package #:konbini.lib.sqlite)

;;;; The runtime floor (ADR 0005, "Decision", last paragraph).

(cffi:defcfun ("sqlite3_libversion" %sqlite3-libversion) :string)

(defun %split-version (version)
  "The list of the decimal groups of VERSION as integers, or NIL when VERSION
is not digit groups joined by single dots."
  (nlet next ((start 0) (groups '()))
    (let* ((dot (position #\. version :start start))
           (end (or dot (length version))))
      (if (and (< start end)
               (every (lambda (character) (char<= #\0 character #\9))
                      (subseq version start end)))
          (let ((groups (cons (parse-integer version :start start :end end) groups)))
            (if dot
                (next (1+ dot) groups)
                (nreverse groups)))
          nil))))

(defun sqlite-version-supported? (version)
  "True when VERSION, a string as sqlite3_libversion gives it, names a
release with the WAL-reset fix: 3.51.3 or newer, 3.50.7 or newer in 3.50,
3.44.6 or newer in 3.44. A major version above 3 is supported. VERSION is
three or more groups of decimal digits joined by single dots; anything
else, a non-string included, is not supported. Pure. scripts/doctor.sh
holds the same rule for the shell."
  (and (stringp version)
       (let ((groups (%split-version version)))
         (and (>= (length groups) 3)
              (destructuring-bind (major minor patch &rest rest) groups
                (declare (ignore rest))
                (cond ((> major 3) t)
                      ((< major 3) nil)
                      ((> minor 51) t)
                      ((= minor 51) (>= patch 3))
                      ((= minor 50) (>= patch 7))
                      ((= minor 44) (>= patch 6))
                      (t nil)))))))

(defvar *version-source* '%sqlite3-libversion
  "The function LOADED-SQLITE-VERSION asks. A test binds it to report another
version to its own thread; nothing sets it.")

(defun loaded-sqlite-version ()
  "The version string of the SQLite library loaded into this process, asked
of the library itself (sqlite3_libversion), never of an executable."
  (funcall *version-source*))

(defun check-sqlite-runtime! (&optional (version (loaded-sqlite-version)))
  "Signal SQLITE-RUNTIME-UNSUPPORTED, with the version, unless VERSION is
supported. Return VERSION."
  (unless (sqlite-version-supported? version)
    (error 'sqlite-runtime-unsupported :version version))
  version)
