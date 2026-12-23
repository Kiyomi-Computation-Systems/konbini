;;;; The process edge of `serve` (ADR 0015, "Heap size", "Garbage
;;;; collection", "Failing safely" and "Randomness and encoding"): the
;;;; streams, the random state, the heap check, the collector's hook and what
;;;; the process does when a thread fails. Shell code.

(in-package #:konbini.app)

;;; Streams and the random state

(defun %wall-clock-ms ()
  "Milliseconds since 1970-01-01T00:00:00Z."
  (multiple-value-bind (seconds microseconds) (sb-ext:get-time-of-day)
    (+ (* 1000 seconds) (floor microseconds 1000))))

(defun make-utf-8-output-stream (descriptor name)
  "A fresh character output stream on the file descriptor DESCRIPTOR, named
NAME, line-buffered and encoding UTF-8 whatever the default external format
and the locale are."
  (check-type descriptor (integer 0))
  (check-type name string)
  (sb-sys:make-fd-stream descriptor :name name :output t :buffering :line
                                    :external-format :utf-8))

(defun use-utf-8-streams! ()
  "Make UTF-8 the default external format of the process, and make its
standard output and standard error fresh UTF-8 streams (ADR 0015: \"log lines
do not depend on the container's locale\"). It changes global state: only the
toplevel of the executable calls it, once, before anything is written. Return
no value."
  (setf sb-ext:*default-external-format* :utf-8)
  (setf sb-sys:*stdout* (make-utf-8-output-stream 1 "standard output")
        sb-sys:*stderr* (make-utf-8-output-stream 2 "standard error"))
  (values))

(defun fresh-random-state (random-octets)
  "A random state seeded from the 32 octets that RANDOM-OCTETS, a function of
a count, returns for 32. Equal octets give equal states."
  (check-type random-octets function)
  (let ((octets (funcall random-octets 32)))
    (check-type octets (vector (unsigned-byte 8)))
    (sb-ext:seed-random-state
     (reduce (lambda (number octet) (+ (* 256 number) octet)) octets :initial-value 0))))

(defun reseed-random-state! (&optional (random-octets #'konbini.lib.random:random-octets))
  "Give *RANDOM-STATE* a fresh state from the operating system's random
source: a saved core starts with the state it was saved with (ADR 0015). It
is for uses that are not security-relevant; nothing security-relevant reads
*RANDOM-STATE*. It sets the global value: only the toplevel calls it. Return
no value."
  (setf *random-state* (fresh-random-state random-octets))
  (values))

;;; The heap check

(defun running-heap-mb (&optional (bytes (sb-ext:dynamic-space-size)))
  "BYTES, the size of the dynamic space, in whole MiB."
  (check-type bytes (integer 0))
  (floor bytes (* 1024 1024)))

(defun heap-mismatch? (configured-mb running-bytes)
  "True when CONFIGURED-MB, the value of application.runtime.heap-mb, is not
the size in MiB of a dynamic space of RUNNING-BYTES bytes (ADR 0015: \"a
bypassed launcher cannot run with a silently different heap\")."
  (check-type configured-mb (integer 1))
  (/= configured-mb (running-heap-mb running-bytes)))

;;; The collector's hook. SBCL 2.6.4 runs the hooks on its finalizer thread,
;;; some time after the collection, and traps an error in one with a warning
;;; of its own. The hook logs nothing: it records, and an ordinary thread
;;; logs (the Phase 1 plan, notes from WP5).

(defstruct (gc-box (:constructor make-gc-box (&optional (seen-ms 0))) (:copier nil)
                   (:predicate gc-box?))
  "What the collector's hook recorded. MAKE-GC-BOX takes the collector's
cumulative time, in milliseconds, at the moment the box is made."
  (seen-ms 0 :type (integer 0))
  (pending '()))

(defun note-collection! (box total-ms heap-bytes time-ms)
  "Record in BOX what the hook saw at TIME-MS on the wall clock: the
collector's cumulative time, TOTAL-MS milliseconds, and HEAP-BYTES bytes in
use. The pause recorded is TOTAL-MS less the cumulative time of the record
before it: the time of every collection since that record, which is one
collection unless two ended before the hook ran once. It takes no lock and
logs nothing. Return no value."
  (check-type box gc-box)
  (check-type total-ms (integer 0))
  (check-type heap-bytes (integer 0))
  (check-type time-ms integer)
  (let* ((seen (gc-box-seen-ms box))
         (entry (list time-ms (max 0 (- total-ms seen)) heap-bytes)))
    (setf (gc-box-seen-ms box) (max seen total-ms))
    (sb-ext:atomic-push entry (gc-box-pending box)))
  (values))

(defun take-collections! (box)
  "The collections recorded in BOX and not yet taken, oldest first, each a
list (TIME-MS PAUSE-MS HEAP-BYTES); BOX then holds none."
  (check-type box gc-box)
  (nlet take ()
    (let ((pending (gc-box-pending box)))
      (if (eq pending (sb-ext:compare-and-swap (gc-box-pending box) pending '()))
          (reverse pending)
          (take)))))

(defun gc-total-ms ()
  "The collector's cumulative real time in this process, in milliseconds."
  (floor (* 1000 sb-ext:*gc-real-time*) internal-time-units-per-second))

(defun install-gc-hook! (box)
  "Add to SB-EXT:*AFTER-GC-HOOKS* a function that calls NOTE-COLLECTION! on
BOX after every collection, with the collector's cumulative time, the bytes
in use and the wall clock. It changes global state: `serve` in the executable
calls it once. Return no value."
  (check-type box gc-box)
  (push (lambda ()
          (note-collection! box (gc-total-ms) (sb-kernel:dynamic-usage) (%wall-clock-ms)))
        sb-ext:*after-gc-hooks*)
  (values))

(defun log-collections! (box sink)
  "Take the collections of BOX and write to SINK the event of each that
KONBINI.LIB.LOGGING:GC-EVENT gives one for: \"gc_pause\" with \"pause_ms\"
and \"heap_bytes\", for a pause above the threshold. The event is at :INFO
and its time is the sink's, when it is logged: a sink whose minimum level is
above :INFO writes none. Called by an ordinary thread, never by the hook.
Return no value."
  (check-type box gc-box)
  (check-type sink konbini.lib.logging:sink)
  (dolist (collection (take-collections! box))
    (ematch collection
      ((list time-ms pause-ms heap-bytes)
       (when (konbini.lib.logging:gc-event time-ms pause-ms heap-bytes)
        (konbini.lib.logging:log-event! sink :info "gc_pause"
                                        "pause_ms" pause-ms "heap_bytes" heap-bytes)))))
  (values))

(defun process-observations (writer)
  "The internal observations of the process (ADR 0015, \"Garbage
collection\"), a property list: :GC-TIME-MS, the collector's cumulative time;
:HEAP-BYTES, the bytes of the heap in use now; :DROPPED-LINES, the lines
WRITER, the log's stream writer, dropped."
  (check-type writer konbini.lib.logging:stream-writer)
  (list :gc-time-ms (gc-total-ms)
        :heap-bytes (sb-kernel:dynamic-usage)
        :dropped-lines (konbini.lib.logging:stream-writer-dropped-lines writer)))

;;; A thread that fails. With the debugger disabled SBCL would print a
;;; backtrace, with the arguments of every frame, and exit. The failure hook
;;; replaces that: one JSON line on standard error that holds no argument
;;; value, then either the end of the process or, for an ERROR in a thread
;;; that is not the one running `serve`, a coordinated shutdown (owner
;;; decisions of 2026-12-22; failure ledger, FL-APP-04).

(defstruct (failure-box (:constructor make-failure-box ()) (:copier nil)
                        (:predicate failure-box?))
  "The count of threads that reached the failure hook, and
COORDINATORS, set by ARM-FAILURE-BOX!: the threads that carry a shutdown out,
whose own failure ends the process."
  (count 0 :type sb-ext:word)
  (coordinators '() :type list))

(defun note-failure! (box)
  "Add one to BOX's count, atomically. Return no value."
  (check-type box failure-box)
  (sb-ext:atomic-incf (failure-box-count box))
  (values))

(defun failures-noted (box)
  "The count of BOX."
  (check-type box failure-box)
  (failure-box-count box))

(defun arm-failure-box! (box threads)
  "From now on a failed thread that is not one of THREADS leaves the shutdown
to whoever reads BOX's count: THREADS are the threads that carry a shutdown
out (the one running `serve` and its relay). Return no value."
  (check-type box failure-box)
  (check-type threads list)
  (setf (failure-box-coordinators box) (copy-list threads))
  (values))

(defun disarm-failure-box! (box)
  "From now on every failed thread ends the process. Return no value."
  (check-type box failure-box)
  (setf (failure-box-coordinators box) '())
  (values))

(defun failure-action (condition thread coordinators)
  "What the process does when CONDITION reaches the top of THREAD unhandled:
:SHUTDOWN, a coordinated shutdown, when CONDITION is an ERROR, COORDINATORS
(the threads that would carry the shutdown out) is not empty and THREAD is not
one of them; :EXIT, the end of the process at once, otherwise. A storage
condition is never an ERROR: it always ends the process (ADR 0015)."
  (check-type condition condition)
  (check-type coordinators list)
  (if (and (typep condition 'error)
           coordinators
           (not (member thread coordinators)))
      :shutdown
      :exit))

(defconstant +failure-frames+ 16
  "How many frames a failure line names at most.")

(defun %above-the-debugger (names)
  "NAMES, frame names innermost first, without the frames of the failure
hook and of the call that reached it: what follows the first INVOKE-DEBUGGER
among the first eight, or NAMES when there is none."
  (let ((position (position "INVOKE-DEBUGGER" names :test #'string= :end (min 8 (length names)))))
    (if position (nthcdr (1+ position) names) names)))

(defun failure-frames ()
  "The names of the functions on the calling thread's stack, innermost first,
each printed as a string, at most +FAILURE-FRAMES+ of them. Called inside
the failure hook, the frames of the hook and of INVOKE-DEBUGGER are left
out, so the first name is the function that signalled (ERROR, as a rule). No
argument of any frame is read."
  (let ((names '()))
    (sb-debug:map-backtrace
     (lambda (frame)
       (push (prin1-to-string (sb-di:debug-fun-name (sb-di:frame-debug-fun frame))) names))
     :count (+ 8 +failure-frames+))
    (let ((kept (%above-the-debugger (nreverse names))))
      (subseq kept 0 (min +failure-frames+ (length kept))))))

(defun failure-thread-name (name)
  "NAME, a thread's name or NIL, as a failure line gives it: \"\" for NIL;
\"hunchentoot-worker\" for a request thread of Hunchentoot, whose name ends
with the address and port of the client; otherwise NAME, cut after 64
characters. A thread of Konbini's is never named after anything a client or
a user supplied."
  (check-type name (or null string))
  (let ((prefix "hunchentoot-worker"))
    (cond ((null name) "")
          ((and (>= (length name) (length prefix))
                (string= prefix name :end2 (length prefix)))
           prefix)
          (t (subseq name 0 (min 64 (length name)))))))

(defun failure-line (time-ms code condition thread-name frames)
  "The JSON line of a failure: the event CODE at level error, at TIME-MS,
with the fields \"condition\" (the name of CONDITION's type), \"thread\"
(THREAD-NAME) and \"frames\" (FRAMES joined by \" < \"). Nothing of the
condition but its type's name is in it: not its report, which can quote what
a client sent."
  (check-type time-ms integer)
  (check-type code string)
  (check-type condition condition)
  (check-type thread-name string)
  (check-type frames list)
  (konbini.lib.logging:encode-event
   (konbini.lib.logging:make-event
    time-ms :error code
    (list (cons "condition" (symbol-name (type-of condition)))
          (cons "thread" thread-name)
          (cons "frames" (format nil "~{~A~^ < ~}" frames))))))

(defun %write-descriptor-2! (line)
  "Write LINE and a line feed to file descriptor 2 in one write, through no
stream and under no lock: the failed thread may hold any of them."
  (let ((octets (sb-ext:string-to-octets (format nil "~A~%" line) :external-format :utf-8)))
    (sb-sys:with-pinned-objects (octets)
      (sb-unix:unix-write 2 octets 0 (length octets))))
  (values))

(defun make-failure-hook (box &key (write #'%write-descriptor-2!)
                                (exit (lambda () (sb-ext:exit :code 1 :abort t)))
                                (abort #'sb-thread:abort-thread)
                                (clock #'%wall-clock-ms))
  "A function for SB-EXT:*INVOKE-DEBUGGER-HOOK*: of a condition and the old
hook. On the thread where the condition was not handled it

1. makes EXIT what happens to any condition that nothing handles from here
   on, on this thread: SBCL calls a hook with the hook unbound, so a failure
   of the hook itself (no room left to build its line, a write that fails)
   would otherwise reach the debugger and wait there. Such a failure ends
   the process with no line;
2. calls NOTE-FAILURE! on BOX, before it looks at the coordinators: a count
   `serve` reads after it disarmed the box is then never one short;
3. takes FAILURE-ACTION of the condition, the thread and BOX's coordinators;
4. calls WRITE on one FAILURE-LINE: the event \"thread_failed\" for
   :SHUTDOWN and \"process_failed\" for :EXIT, with FAILURE-THREAD-NAME of
   the thread's name. The frames are named for an ERROR only: after a storage
   condition nothing more is asked of the thread than the line;
5. for :SHUTDOWN, ABORT, which ends the thread and unwinds it; for :EXIT,
   EXIT, which ends the process with status 1, unwinding nothing and waiting
   for no thread: no cleanup form of any thread runs.

WRITE, EXIT, ABORT and CLOCK are replaced by tests."
  (check-type box failure-box)
  (check-type write function)
  (check-type exit function)
  (check-type abort function)
  (check-type clock function)
  (lambda (condition old-hook)
    (declare (ignore old-hook))
    (let ((sb-ext:*invoke-debugger-hook* (lambda (inner-condition inner-hook)
                                           (declare (ignore inner-condition inner-hook))
                                           (funcall exit))))
      (note-failure! box)
      (let* ((thread sb-thread:*current-thread*)
             (action (failure-action condition thread (failure-box-coordinators box))))
        (funcall write
                 (failure-line (funcall clock)
                               (ecase action
                                 (:shutdown "thread_failed")
                                 (:exit "process_failed"))
                               condition
                               (failure-thread-name (sb-thread:thread-name thread))
                               (if (typep condition 'error) (failure-frames) '())))
        (ecase action
          (:shutdown (funcall abort))
          (:exit (funcall exit)))))))

(defun install-failure-hook! (box)
  "Make MAKE-FAILURE-HOOK of BOX the process's SB-EXT:*INVOKE-DEBUGGER-HOOK*.
It changes global state: the toplevel of the executable calls it, right after
it disabled the debugger. Return no value."
  (check-type box failure-box)
  (setf sb-ext:*invoke-debugger-hook* (make-failure-hook box))
  (values))
