(in-package #:konbini.service.koseki.tests)

;;;; A stand-in for libargon2 that hashes nothing and counts: its PHC strings are of the current
;;;; profile, and it verifies those it made itself in this process.

(defstruct (fake-argon2 (:constructor make-fake-argon2 (&key code before)) (:copier nil))
  "CODE, when given, is what every call returns as libargon2's code. BEFORE, when given, is a
function of :HASH or :VERIFY called at the start of each call, on the calling thread: the place
for a barrier. CALLS holds what was called, the latest first. Its slots change, which is the
point of the type; give it to one thread at a time, or read CALLS after the threads ended."
  (code nil :type (or null integer) :read-only t)
  (before nil :type (or null function) :read-only t)
  (calls '() :type list)
  (hashes (make-hash-table :test 'equal :synchronized t) :type hash-table :read-only t))

(defun note-fake-call! (fake call)
  (sb-ext:atomic-push call (fake-argon2-calls fake))
  (when (fake-argon2-before fake) (funcall (fake-argon2-before fake) call))
  (values))

(defun fake-argon2-value (fake)
  "FAKE as Koseki takes libargon2: the value MAKE-ARGON2 returns."
  (make-argon2
   :hash-function
   (lambda (password-octets salt time-cost memory-kib parallelism tag-octets)
     (note-fake-call! fake :hash)
     (if (fake-argon2-code fake)
         (values (fake-argon2-code fake) nil)
         (let ((phc (format nil "$argon2id$v=19$m=~D,t=~D,p=~D$~A$~A" memory-kib time-cost
                            parallelism (map 'string #'code-char (base64-text salt))
                            (map 'string #'code-char
                                 (base64-text (subseq (sha-256 (concatenate 'octets salt
                                                                            password-octets))
                                                      0 tag-octets))))))
           (setf (gethash phc (fake-argon2-hashes fake)) 
                 ;; a copy: those of a PASSWORD are zeros once it is wiped
                 (copy-seq (coerce password-octets 'octets)))
           (values 0 phc))))
   :verify-function
   (lambda (phc password-octets)
     (note-fake-call! fake :verify)
     (cond ((fake-argon2-code fake))
           ((equalp (gethash phc (fake-argon2-hashes fake)) password-octets) 0)
           (t -35)))))

;;; Threads, for the tests of what an interrupt and a termination do to a hash

(defparameter *fake-argon2-limit-seconds* 30
  "The longest wait for a state that another thread must reach. A test that waits this long has
failed; its length changes no verdict.")

(defun fake-argon2-reached? (semaphore)
  "True when SEMAPHORE is signalled within *FAKE-ARGON2-LIMIT-SECONDS*."
  (and (sb-thread:wait-on-semaphore semaphore :timeout *fake-argon2-limit-seconds*) t))

(defun fake-argon2-spawn (function)
  "A thread that calls FUNCTION; see FAKE-ARGON2-FINISH."
  (sb-thread:make-thread (lambda ()
                           (handler-case (multiple-value-list (funcall function))
                             (error (condition) (list :signalled (type-of condition)))))
                         :name "argon2 test"))

(defun fake-argon2-finish (thread)
  "What THREAD ended with: the list of its function's values, (:SIGNALLED TYPE), (:TERMINATED), or
(:TIMED-OUT)."
  (multiple-value-bind (outcome problem)
      (sb-thread:join-thread thread :default nil :timeout *fake-argon2-limit-seconds*)
    (case problem
      (:timeout (list :timed-out))
      (:abort (list :terminated))
      (t outcome))))
