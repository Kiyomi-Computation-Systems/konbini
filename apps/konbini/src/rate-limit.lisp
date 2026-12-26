;;;; The rate limit of one subject (ADR 0003, "Request limits"; Phase 2,
;;;; decision 15: a fixed window of 60 seconds for each subject). A window
;;;; starts with a subject's first counted request and ends 60 seconds later.
;;;; The state is in the process and is lost at a restart.
;;;;
;;;; RATE-DECISION is pure: a window in, the decision and the window out. The
;;;; limiter around it is shell code: a table of windows under a mutex.

(in-package #:konbini.app)

(defconstant +rate-window-ms+ 60000
  "The length of a window, in milliseconds.")

(defstruct (rate-window (:copier nil) (:constructor %make-rate-window (start-ms count)))
  "One subject's window: when it began, on the application's monotonic clock,
and the requests counted in it."
  (start-ms 0 :read-only t :type integer)
  (count 1 :read-only t :type (integer 1)))

(defun %window-ended? (window now-ms)
  "True when WINDOW is over at NOW-MS."
  (>= (- now-ms (rate-window-start-ms window)) +rate-window-ms+))

(defun rate-decision (window now-ms limit)
  "What a request at NOW-MS, monotonic milliseconds, does to WINDOW, its
subject's RATE-WINDOW or NIL, under LIMIT requests a window. Three values:

- true and the window that counts the request, when it is admitted: a new one
  when WINDOW is NIL or over;
- NIL, WINDOW itself and the whole seconds until it ends, rounded up, at
  least 1 and at most 60, when LIMIT requests are counted already."
  (check-type window (or null rate-window))
  (check-type now-ms integer)
  (check-type limit (integer 1))
  (cond ((or (null window) (%window-ended? window now-ms))
         (values t (%make-rate-window now-ms 1) nil))
        ((< (rate-window-count window) limit)
         (values t (%make-rate-window (rate-window-start-ms window)
                                      (1+ (rate-window-count window)))
                 nil))
        (t
         (values nil window
                 ;; A clock read before another thread started the window
                 ;; is before its start: the answer is still 1 to 60.
                 (min (/ +rate-window-ms+ 1000)
                      (max 1 (ceiling (- (+ (rate-window-start-ms window) +rate-window-ms+)
                                         now-ms)
                                      1000)))))))

(defstruct (rate-limiter (:copier nil) (:constructor %make-rate-limiter (limit))
                         (:conc-name %limiter-) (:predicate rate-limiter?))
  "The windows of the subjects of one application. Use the exported functions;
the table and SWEPT-MS change only under the mutex."
  (limit 1 :read-only t :type (integer 1))
  (mutex (sb-thread:make-mutex :name "rate limiter") :read-only t)
  (windows (make-hash-table :test 'equal) :read-only t)
  ;; When ended windows were last dropped, or NIL before the first request.
  (swept-ms nil :type (or null integer)))

(defun make-rate-limiter (limit)
  "A limiter of LIMIT requests a window for each subject
(application.rate-limit.requests-per-minute)."
  (check-type limit (integer 1))
  (%make-rate-limiter limit))

(defun %sweep-windows! (limiter now-ms)
  "Drop the ended windows, at most once in a window's length, so that the table
holds only subjects seen in the last two. The caller holds the mutex."
  (let ((swept (%limiter-swept-ms limiter))
        (windows (%limiter-windows limiter)))
    (cond ((null swept) (setf (%limiter-swept-ms limiter) now-ms))
          ((>= (- now-ms swept) +rate-window-ms+)
           (maphash (lambda (subject window)
                      (when (%window-ended? window now-ms)
                        (remhash subject windows)))
                    windows)
           (setf (%limiter-swept-ms limiter) now-ms)))))

(defun take-rate-slot! (limiter subject now-ms)
  "Count a request of SUBJECT, a string, at NOW-MS in LIMITER. NIL when it is
admitted; else the whole seconds until the subject's window ends, and nothing
is counted. Safe from any thread."
  (check-type limiter rate-limiter)
  (check-type subject string)
  (check-type now-ms integer)
  (sb-thread:with-mutex ((%limiter-mutex limiter))
    (%sweep-windows! limiter now-ms)
    (multiple-value-bind (admitted? window retry-after)
        (rate-decision (gethash subject (%limiter-windows limiter)) now-ms
                       (%limiter-limit limiter))
      (when admitted?
        (setf (gethash subject (%limiter-windows limiter)) window))
      retry-after)))

(defun rate-limiter-size (limiter)
  "The number of subjects LIMITER holds a window for. Safe from any thread."
  (check-type limiter rate-limiter)
  (sb-thread:with-mutex ((%limiter-mutex limiter))
    (hash-table-count (%limiter-windows limiter))))
