;;; The child side of the load-side-effect checks behind `make
;;; check-boundaries` (ADR 0002, "Load-side-effect checks" and
;;; "Dependency-boundary checks"). OBSERVE-LOAD! in konbini.lib.test-support
;;; starts a fresh sealed SBCL that loads this file:
;;;
;;;   scripts/sbcl-sealed.sh --non-interactive --load scripts/boundary-probe.lisp \
;;;     --end-toplevel-options SYSTEM MODE OUTPUT [DEFINITION-FILE...]
;;;
;;; MODE is load or test. The probe loads each DEFINITION-FILE, for systems
;;; outside the source registry; then every dependency of SYSTEM; takes a
;;; snapshot; and then loads SYSTEM (MODE load) or loads it and runs its
;;; test operation (MODE test). It writes what that step
;;; left behind to OUTPUT, as one plist:
;;;
;;;   (:loaded-systems (NAME ...)
;;;    :packages ((:name NAME :uses (NAME ...) :imports-from (NAME ...)
;;;                :exports-from (NAME ...)) ...)
;;;    :threads (NAME ...)
;;;    :descriptors (TARGET ...)
;;;    :changed-globals ("PACKAGE::SYMBOL" ...))
;;;
;;; The exit status is 0 when the step succeeded and 1 when it signalled an
;;; error. It is 2, and nothing is written, when the command line is wrong,
;;; something before the snapshot did not load, or the open descriptors
;;; cannot be listed. Each failure is explained on standard error.
;;;
;;; The probe uses nothing but Common Lisp, ASDF, UIOP and SBCL itself: no
;;; project system or library is loaded before the snapshot unless SYSTEM
;;; needs it. The arguments arrive as strings and are never read as Lisp.

(defpackage #:boundary-probe
  (:documentation "The child side of the boundary checks: see the head of
scripts/boundary-probe.lisp. Its name does not begin KONBINI., so its own
symbols are never taken for project globals.")
  (:use #:common-lisp))

(in-package #:boundary-probe)

(defun project-package? (package)
  "True when the name of PACKAGE begins KONBINI., the prefix of every
project package (ADR 0002, \"Package names\")."
  (let ((name (package-name package)))
    (and name (uiop:string-prefix-p "KONBINI." name))))

(defun distinct-names (names)
  "NAMES, a list of strings, each once and sorted, in a fresh list: NAMES
itself is left as it was."
  (sort (copy-list (remove-duplicates names :test #'string=)) #'string<))

(defun new-items (before after test)
  "The elements of AFTER that are not in BEFORE, compared with TEST, EQ or
EQUAL, in the order of AFTER."
  (let ((seen (make-hash-table :test test)))
    (dolist (item before)
      (setf (gethash item seen) t))
    (remove-if (lambda (item) (gethash item seen)) after)))

(defun append-map (function list)
  "The lists FUNCTION returns for each element of LIST, appended. It stands
in for Alexandria's MAPPEND, which the probe does not load."
  (reduce (lambda (element appended) (append (funcall function element) appended))
          list :from-end t :initial-value '()))

(defun package-symbols (package &key externals-only?)
  "A fresh list of the symbols accessible in PACKAGE, or of its external
symbols only when EXTERNALS-ONLY? is true."
  (let ((symbols (make-array 64 :adjustable t :fill-pointer 0)))
    (if externals-only?
        (do-external-symbols (symbol package)
          (vector-push-extend symbol symbols))
        (do-symbols (symbol package)
          (vector-push-extend symbol symbols)))
    (coerce symbols 'list)))

;;; Descriptors

(defparameter *descriptor-directory* #p"/proc/self/fd/"
  "The directory that lists the open file descriptors of this process.")

(define-condition descriptors-unlisted (error)
  ((directory :initarg :directory :reader descriptors-unlisted-directory))
  (:report (lambda (condition stream)
             (format stream "cannot list the open descriptors in ~A"
                     (descriptors-unlisted-directory condition))))
  (:documentation "The directory of open descriptors could not be listed. A
process always has some open, so an empty listing is a failure too: it must
never be taken for a load that opened none."))

(defun descriptor-entries (directory)
  "The entries of DIRECTORY, which lists this process's open descriptors.
Signal DESCRIPTORS-UNLISTED when it cannot be listed or lists none."
  (let ((entries (handler-case (directory (merge-pathnames "*" directory) :resolve-symlinks nil)
                   (file-error () '()))))
    (or entries (error 'descriptors-unlisted :directory (namestring directory)))))

(defun open-descriptors ()
  "Each file descriptor open in this process, as a (NUMBER . TARGET) pair of
strings: its entry in *DESCRIPTOR-DIRECTORY* and the target of that link.
Listing the directory opens a descriptor of its own, but it is closed again
before any link is read, so its link no longer reads and it is left out."
  (let ((directory *descriptor-directory*))
    (remove nil
            (mapcar (lambda (entry)
                      (let* ((number (string-right-trim "/" (enough-namestring entry directory)))
                             (target (sb-unix:unix-readlink
                                      (concatenate 'string (namestring directory) number))))
                        (and target (cons number target))))
                    (descriptor-entries directory)))))

;;; Threads

(defun running-threads ()
  "The live threads of this process, except SBCL's own ephemeral service
threads, such as the finalizer thread."
  (remove-if (lambda (thread)
               (or (not (sb-thread:thread-alive-p thread))
                   (sb-thread:thread-ephemeral-p thread)))
             (sb-thread:list-all-threads)))

(defun thread-label (thread)
  "The name of THREAD, or a stand-in when it has none."
  (or (sb-thread:thread-name thread) "(an unnamed thread)"))

;;; Globals

(defun cheap-size (value)
  "A size of VALUE that is cheap to take: the count of a hash table, the
length of a proper list or of a vector, or NIL for anything else, a
circular or dotted list included."
  (typecase value
    (hash-table (hash-table-count value))
    (list (handler-case (list-length value)
            (type-error () nil)))
    (vector (length value))
    (t nil)))

(defstruct (global-state (:copier nil))
  "The state of the global variable SYMBOL: whether it is BOUND?, its VALUE
when it is, and the CHEAP-SIZE of that value."
  (symbol nil :read-only t :type symbol)
  (bound? nil :read-only t)
  (value nil :read-only t)
  (size nil :read-only t))

(defun state-of (symbol)
  "The GLOBAL-STATE of the global variable SYMBOL now."
  (if (boundp symbol)
      (make-global-state :symbol symbol :bound? t :value (symbol-value symbol)
                         :size (cheap-size (symbol-value symbol)))
      (make-global-state :symbol symbol)))

(defun project-global-states ()
  "The GLOBAL-STATE of every symbol whose home is a project package and that
names no constant. A symbol that is unbound now is included: binding it
later changes it."
  (append-map
   (lambda (package)
     (mapcar #'state-of
             (remove-if-not (lambda (symbol)
                              (and (eq (symbol-package symbol) package)
                                   (not (constantp symbol))))
                            (package-symbols package))))
   (remove-if-not #'project-package? (list-all-packages))))

(defun changed? (before)
  "True when the global of BEFORE, a GLOBAL-STATE, has been bound or unbound
since, or holds a value that is not EQ to the one it held or whose
CHEAP-SIZE differs."
  (let ((now (state-of (global-state-symbol before))))
    (or (not (eq (global-state-bound? before) (global-state-bound? now)))
        (and (global-state-bound? now)
             (or (not (eq (global-state-value before) (global-state-value now)))
                 (not (eql (global-state-size before) (global-state-size now))))))))

(defun global-label (symbol)
  "SYMBOL as PACKAGE::NAME."
  (format nil "~A::~A" (package-name (symbol-package symbol)) (symbol-name symbol)))

;;; Packages

(defun home-names (symbols)
  "The names of the home packages of SYMBOLS, each once and in order. A
symbol without a home package has none to name."
  (distinct-names (mapcar #'package-name (remove nil (mapcar #'symbol-package symbols)))))

(defun imported-symbols (package)
  "The symbols present in PACKAGE whose home is another package."
  (remove-if-not (lambda (symbol)
                   (and (not (eq (symbol-package symbol) package))
                        (member (nth-value 1 (find-symbol (symbol-name symbol) package))
                                '(:internal :external))))
                 (package-symbols package)))

(defun package-description (package)
  "The plist that describes PACKAGE: its name, the packages it uses, the
home packages of the symbols it imports and of those it exports."
  (list :name (package-name package)
        :uses (distinct-names (mapcar #'package-name (package-use-list package)))
        :imports-from (home-names (imported-symbols package))
        :exports-from (home-names (package-symbols package :externals-only? t))))

;;; The observation

(defstruct (snapshot (:copier nil))
  "What the process holds before the step: its PACKAGES, THREADS,
DESCRIPTORS and the GLOBALS of the project packages."
  (packages '() :read-only t :type list)
  (threads '() :read-only t :type list)
  (descriptors '() :read-only t :type list)
  (globals '() :read-only t :type list))

(defun take-snapshot ()
  "A SNAPSHOT of the process now. The descriptors are read first, before
anything else this function does could open one."
  (let ((descriptors (open-descriptors)))
    (make-snapshot :packages (list-all-packages)
                   :threads (running-threads)
                   :descriptors descriptors
                   :globals (project-global-states))))

(defun observation (snapshot)
  "The plist of what changed since SNAPSHOT. The descriptors are read first,
before anything else this function does could open one."
  (let ((descriptors (new-items (snapshot-descriptors snapshot) (open-descriptors) 'equal)))
    (list :loaded-systems (distinct-names
                           (remove-if-not (lambda (name) (uiop:string-prefix-p "konbini." name))
                                          (asdf:already-loaded-systems)))
          :packages (mapcar #'package-description
                            (sort (new-items (snapshot-packages snapshot) (list-all-packages) 'eq)
                                  #'string< :key #'package-name))
          :threads (distinct-names
                    (mapcar #'thread-label
                            (new-items (snapshot-threads snapshot) (running-threads) 'eq)))
          :descriptors (sort (mapcar #'cdr descriptors) #'string<)
          :changed-globals (distinct-names
                            (mapcar (lambda (state) (global-label (global-state-symbol state)))
                                    (remove-if-not #'changed? (snapshot-globals snapshot)))))))

(defun write-observation! (plist output)
  "Write PLIST readably to the file OUTPUT."
  (with-open-file (stream output :direction :output
                                 :if-exists :supersede :if-does-not-exist :create)
    (with-standard-io-syntax
      (prin1 plist stream)
      (terpri stream))))

;;; The steps

(defun prepare! (system definition-files)
  "Load each of DEFINITION-FILES, then every dependency of SYSTEM. Return
true when that worked; otherwise print why to *ERROR-OUTPUT* and return
false. ASDF's PREPARE-OP on a system loads its dependencies and none of its
own files."
  (handler-case
      (progn
        (dolist (file definition-files)
          (asdf:load-asd (uiop:parse-native-namestring file)))
        (asdf:operate 'asdf:prepare-op system)
        t)
    (error (condition)
      (format *error-output* "~&boundary-probe: before the snapshot, ~A: ~A~%" system condition)
      nil)))

;;; The step runs with :FORCE-NOT T, which tells ASDF to take every action
;;; of every system but SYSTEM itself as done, so nothing of a dependency
;;; runs again after the snapshot. Without it, each ASDF:OPERATE plans the
;;; dependencies anew, and a dependency's load can be planned again although
;;; PREPARE! has just done it: ASDF takes a load for done only while the
;;; fasl it loaded still has the date it had then. Serapeum breaks that.
;;; serapeum/iter and serapeum/defining-types both take unlocked.lisp, so
;;; they write the same fasl. When the cache holds fasls whose dates
;;; straddle a second, PREPARE! compiles again: it loads the first system's
;;; unlocked.fasl, then writes it anew for the second. The step then loaded
;;; unlocked.fasl again, and every serapeum and konbini.lib.test-support
;;; file after it, so their DEFPARAMETERs ran again and showed as changed
;;; globals of the observed system (seen as KONBINI.LIB.TEST-SUPPORT::
;;; *TEXT-ALPHABETS* for konbini.app/tests on a cold cache, in about half of
;;; the runs).
(defun run-step! (system mode)
  "Load SYSTEM (MODE :LOAD), or load it and run its test operation (MODE
:TEST), with every other system's actions taken as done. Return 0 when
that succeeded, or 1 after printing the error to *ERROR-OUTPUT*."
  (handler-case
      (progn
        (ecase mode
          (:load (asdf:load-system system :force-not t))
          (:test (asdf:load-system system :force-not t)
                 (asdf:test-system system :force-not t)))
        0)
    (error (condition)
      (format *error-output* "~&boundary-probe: ~A: ~A~%" system condition)
      1)))

(defun observe! (system mode output definition-files)
  "Prepare SYSTEM, take a snapshot, run the step of MODE, and write what
changed to OUTPUT. Return the exit status: 2, with nothing written, when
the open descriptors cannot be listed."
  (if (prepare! system definition-files)
      (handler-case
          (let* ((snapshot (take-snapshot))
                 (status (run-step! system mode)))
            (write-observation! (observation snapshot) output)
            status)
        (descriptors-unlisted (condition)
          (format *error-output* "~&boundary-probe: ~A: ~A~%" system condition)
          2))
      2))

(defun probe! (arguments)
  "Run the probe that ARGUMENTS, the command line, asks for. Return the exit
status."
  (if (and (consp arguments) (consp (rest arguments)) (consp (rest (rest arguments)))
           (member (second arguments) '("load" "test") :test #'string=))
      (destructuring-bind (system mode output &rest definition-files) arguments
        (observe! system (if (string= mode "test") :test :load)
                  (uiop:parse-native-namestring output) definition-files))
      (progn
        (format *error-output*
                "~&usage: boundary-probe SYSTEM (load|test) OUTPUT [DEFINITION-FILE...]~%")
        2)))

(let ((status (probe! (uiop:command-line-arguments))))
  (finish-output *standard-output*)
  (finish-output *error-output*)
  ;; Exit without unwinding: a thread the step left running was observed
  ;; already, and must not hold up the exit.
  (sb-ext:exit :code status :abort t))
