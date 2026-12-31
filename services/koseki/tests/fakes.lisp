(in-package #:konbini.service.koseki.tests)

;;;; The fakes of the state model's handoff rules whose shape the records settle. The others
;;;; are built by the package that first needs one: the Phase 3 plan, WP19a.
;;;;
;;;; An identifier needs no fake: it is MAKE-UUIDV7 of the clock and ten octets of the entropy
;;;; (ADR 0015). A process generation is a string that SERVICE-OF passes.

(defstruct (fake-clock (:constructor make-fake-clock (now)) (:copier nil))
  "A clock that stands at NOW, a number of milliseconds, until ADVANCE-CLOCK! moves it. NOW
is mutable, which is the point of the type."
  (now 0 :type (integer 0)))

(defun clock-function (clock)
  "CLOCK as a service is given one, as its :WALL-CLOCK or its :CLOCK: a function of no
arguments that returns milliseconds."
  (lambda () (fake-clock-now clock)))

(defun advance-clock! (clock milliseconds)
  "Move CLOCK forward by MILLISECONDS. It never goes back. No value."
  (check-type milliseconds (integer 0))
  (incf (fake-clock-now clock) milliseconds)
  (values))

(defun make-fake-entropy (seed)
  "Entropy as a service is given it, its :RANDOM-OCTETS: a function of a count from 1 to 4096
that returns so many octets. SEED, an integer, fixes every octet it will ever return."
  (let ((source (make-random-source seed)))
    (lambda (count)
      (check-type count (integer 1 4096))
      (let ((octets (make-array count :element-type '(unsigned-byte 8))))
        (dotimes (index count octets)
          (setf (aref octets index) (draw-below source 256)))))))

(defstruct (log-recorder (:constructor make-log-recorder ()) (:copier nil))
  "The events given to its function, the latest first."
  (events '() :type list))

(defun recorder-function (recorder)
  "RECORDER as a service is given its log, its :LOG-EVENT: a function of one event that
returns no value. Anything but an event is CONTENT-UNSEARCHABLE: a CHECK-TYPE would print it."
  (lambda (event)
    (unless (typep event 'konbini.lib.logging:event)
      (refuse-content "log recorder" event))
    (push event (log-recorder-events recorder))
    (values)))

(defun recorded-events (recorder)
  "The events RECORDER was given, in order."
  (reverse (log-recorder-events recorder)))
