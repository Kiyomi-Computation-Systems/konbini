;;;; One scenario of callback-unwind.lisp, in a process of its own because it
;;;; may crash or hang. The scenario's name is the last command line argument.
;;;; Everything is printed as it happens, so what came before a crash is kept.
;;;; The last line of a scenario that reached its end begins with END.
;;;;
;;;; A name that ends in -MULTI performs the hop's own way, through a multi
;;;; handle; the others perform with curl_easy_perform, and take interrupts while
;;;; it runs.

(in-package #:fetch-client)

(define-condition planted-notice (condition) ()
  (:documentation "Not an ERROR, so the callbacks' handler lets it pass."))

;;; What is in use

(defvar *scenario* (car (last sb-ext:*posix-argv*)))
(defvar *way* (if (uiop:string-suffix-p *scenario* "-multi") :multi :easy))

(defvar *multis-created* (list 0))
(defvar *multis-cleaned* (list 0) "Those curl_multi_cleanup said it had freed.")
(defvar *created* (list 0))
(defvar *cleaned* (list 0))
(defvar *entered* (list 0) "Calls of the function that performs, one a turn for a multi handle.")
(defvar *returned* (list 0))
(defvar *inside-curl?* nil "True while the function that performs is on the stack.")

(sb-int:encapsulate '%easy-init 'count
                    (lambda (function)
                      (sb-ext:atomic-incf (car *created*))
                      (funcall function)))
(sb-int:encapsulate 'easy-cleanup! 'count
                    (lambda (function handle)
                      (funcall function handle)
                      (sb-ext:atomic-incf (car *cleaned*))))
(sb-int:encapsulate 'perform! 'count
                    (lambda (function handle)
                      (sb-ext:atomic-incf (car *entered*))
                      (let ((code (let ((*inside-curl?* t)) (funcall function handle))))
                        (sb-ext:atomic-incf (car *returned*))
                        code)))

(sb-int:encapsulate '%multi-perform 'count
                    (lambda (function multi running)
                      (sb-ext:atomic-incf (car *entered*))
                      (let ((code (let ((*inside-curl?* t))
                                    (funcall function multi running))))
                        (sb-ext:atomic-incf (car *returned*))
                        code)))
(sb-int:encapsulate '%multi-init 'count
                    (lambda (function)
                      (sb-ext:atomic-incf (car *multis-created*))
                      (funcall function)))
(sb-int:encapsulate 'multi-cleanup! 'count
                    (lambda (function multi)
                      (let ((code (funcall function multi)))
                        (when (zerop code)
                          (sb-ext:atomic-incf (car *multis-cleaned*)))
                        code)))

;;; PERFORM-HOP holds interrupts back with WITHOUT-INTERRUPTS. The break lets them in
;;; again where curl runs.
(when (equal "interrupts" (uiop:getenv "SPIKE_BREAK"))
  (sb-int:encapsulate 'multi-perform! 'break
                      (lambda (function multi)
                        (let ((sb-sys:*allow-with-interrupts* t))
                          (sb-sys:with-interrupts (funcall function multi))))))

(defun sample! (turn)
  (sb-ext:gc :full t)
  (observe (format nil "after ~D" turn)
           (list :descriptors (open-descriptors) :malloc-in-use (malloc-in-use)
                 :rss-kib (status-field "VmRSS")
                 :handles-created (car *created*) :cleanup-returned (car *cleaned*)
                 :multis-created (car *multis-created*) :multis-freed (car *multis-cleaned*)
                 :performs-entered (car *entered*) :performs-returned (car *returned*))))

(defun finish! ()
  (format t "~&END~%")
  (finish-output))

;;; Servers

(defun start-body-server! ()
  (start-scripted-server!
   `((:await-request)
     (:send ,(http-head "HTTP/1.1 200 OK" "Content-Length: 20000"))
     (:fill 20000 65))))

(defun start-silent-server! ()
  (start-scripted-server! '((:await-request) (:hold))))

(defun start-endless-server! ()
  (start-scripted-server!
   `((:await-request)
     (:send ,(http-head "HTTP/1.1 200 OK" "Content-Length: 4000000000"))
     (:fill 4000000000 65))))

(defun hop! (server &rest options)
  (apply #'fetch-one-hop "http://site.test/feed"
         (server-address server) (server-port server) :way *way* options))

(defun later-hop! (server)
  (let ((outcome (hop! server :deadline 5)))
    (observe "a later hop in this process"
             (if (answer-p outcome)
                 (list (answer-status outcome) (answer-octets outcome))
                 (list (failure-kind outcome) (failure-message outcome))))))

;;; A condition that unwinds from a callback to a handler outside the hop

(defvar *place* nil)

(defun plant! (place)
  (when (and (eq place *place*) *inside-curl?*)
    (signal 'planted-notice)))

(sb-int:encapsulate 'receive-header-line! 'plant
                    (lambda (function hop line)
                      (plant! :header)
                      (funcall function hop line)))
(sb-int:encapsulate 'cancelled? 'plant
                    (lambda (function flag)
                      (plant! :progress)
                      (funcall function flag)))

(defun unwind-repeatedly! (place)
  (with-server (server (start-body-server!))
    (later-hop! server)
    (sample! 0)
    (let ((unwound 0))
      (dotimes (index 200)
        (handler-case
            (let ((*place* place))
              (hop! server :flag (make-cancel-flag)
                           :on-chunk (lambda (octets)
                                       (declare (ignore octets))
                                       (plant! :write))))
          (planted-notice () (incf unwound)))
        (when (member (1+ index) '(1 50 100 150 200))
          (sample! (1+ index))))
      (observe "hops that unwound through the function that performs" unwound))
    (later-hop! server)
    (sample! "the later hop")))

;;; The same handle again after an unwind

(defun reuse-handle! ()
  (with-server (server (start-body-server!))
    (let* ((connect-to (slist-of-one (connect-to-entry (server-address server)
                                                       (server-port server))))
           (handle (easy-init!)))
      (cffi:with-foreign-object (error-buffer :char 256)
        (setf (cffi:mem-aref error-buffer :char 0) 0)
        (flet ((perform-with! (on-chunk)
                 (let ((*hop* (make-hop :limit 1000000 :on-chunk on-chunk)))
                   (handler-case
                       (let ((code (perform! handle)))
                         (list :code code (easy-strerror code) :octets (hop-octets *hop*)))
                     (planted-notice () :unwound)))))
          (let ((*hop* (make-hop :limit 1000000)))
            (set-transport-options! handle "http://site.test/feed" connect-to error-buffer
                                    :limit 1000000 :deadline 5))
          (observe "first transfer on the handle"
                   (perform-with! (lambda (octets)
                                    (declare (ignore octets))
                                    (signal 'planted-notice))))
          (observe "descriptors" (open-descriptors))
          (observe "second transfer on the same handle" (perform-with! nil))
          (observe "third transfer on the same handle" (perform-with! nil))
          (let ((*hop* (make-hop :limit 1000000)))
            (easy-cleanup! handle))
          (observe "descriptors after curl_easy_cleanup" (open-descriptors))))
      (slist-free-all! connect-to))
    (later-hop! server)))

;;; A thread terminated while C is on its stack

(defun terminate-repeatedly! (server turns)
  (with-server (body-server (start-body-server!))
    (later-hop! body-server)
    (sample! 0)
    (let ((endings '()) (slowest 0))
      (dotimes (index turns)
        (let* ((entered (car *entered*))
               (thread (sb-thread:make-thread (lambda () (hop! server :deadline 20
                                                                      :limit 4000000000
                                                                      :accept-encoding nil)))))
          (wait-until (lambda () (> (car *entered*) entered)) :step 0.001)
          (sleep (+ 0.05 (random 0.02)))
          (sb-thread:terminate-thread thread)
          (multiple-value-bind (ending seconds)
              (timed (sb-thread:join-thread thread :default :terminated :timeout 10))
            (pushnew (if (failure-p ending) (failure-kind ending) ending) endings)
            (setf slowest (max slowest seconds))))
        (when (member (1+ index) (list 1 (floor turns 2) turns))
          (sample! (1+ index))))
      (observe "how the threads ended" endings)
      (observe "the longest wait for a terminated thread, seconds" slowest)
      (observe "threads still alive" (length (sb-thread:list-all-threads))))
    (later-hop! body-server)))

;;; Threads terminated at any moment of a whole FETCH-ONE-HOP: before its first
;;; handle, while it makes or frees them, and in every phase of a transfer. Turn N
;;; is terminated 2N ms after its thread was made.

(defun terminate-hops! (scheme server turns)
  (flet ((whole-hop! ()
           (fetch-one-hop (format nil "~A://site.test/feed" scheme)
                          (server-address server) (server-port server)
                          :deadline 20 :limit 4000000000 :accept-encoding nil :way *way*)))
    (with-server (body-server (start-body-server!))
      (later-hop! body-server)
      ;; What a thread and a TLS library open once is opened before the count.
      (let ((thread (sb-thread:make-thread #'whole-hop!)))
        (sleep 0.5)
        (sb-thread:terminate-thread thread)
        (sb-thread:join-thread thread :default nil))
      (sample! 0)
      (let ((endings '()) (slowest 0) (multis (car *multis-created*)))
        (dotimes (index turns)
          (let ((thread (sb-thread:make-thread #'whole-hop!)))
            (sleep (* 0.002 index))
            (sb-thread:terminate-thread thread)
            (multiple-value-bind (ending seconds)
                (timed (sb-thread:join-thread thread :default :terminated :timeout 10))
              (pushnew (if (failure-p ending) (failure-kind ending) ending) endings)
              (setf slowest (max slowest seconds)))))
        (sample! turns)
        (observe "how the threads ended" endings)
        (observe "threads that had made a multi handle by then" (- (car *multis-created*) multis))
        (observe "the longest wait for a terminated thread, seconds" slowest)
        (observe "threads still alive" (length (sb-thread:list-all-threads))))
      (later-hop! body-server))))

;;; With curl_easy_perform and interrupts deferred while C runs

(defun terminate-deferred! ()
  (sb-int:encapsulate 'perform! 'defer
                      (lambda (function handle)
                        (sb-sys:without-interrupts (funcall function handle))))
  (with-server (body-server (start-body-server!))
    (with-server (server (start-silent-server!))
      (later-hop! body-server)
      (sample! 0)
      (dotimes (index 5)
        (let* ((flag (make-cancel-flag))
               (thread (sb-thread:make-thread
                        (lambda () (hop! server :deadline 20 :flag flag)))))
          (sleep 0.2)
          (sb-thread:terminate-thread thread)
          (let ((gc-seconds (nth-value 1 (timed (sb-ext:gc))))
                (alive? (progn (sleep 1.3) (sb-thread:thread-alive-p thread))))
            (cancel! flag)
            (multiple-value-bind (ending seconds)
                (timed (sb-thread:join-thread thread :default :terminated :timeout 10))
              (observe "terminated, then cancelled 1.3 s later"
                       (list :alive-until-cancelled alive? :ending ending
                             ;; Deferring interrupts must not hold up the collector.
                             :seconds-of-a-gc-meanwhile gc-seconds
                             :seconds-after-cancel seconds))))))
      (sample! 5)
      (later-hop! body-server))))

;;; SIGINT in the main thread, while C is on its stack

(defun interrupt-by-signal! ()
  (with-server (body-server (start-body-server!))
    (with-server (server (start-silent-server!))
      (later-hop! body-server)
      (sample! 0)
      (sb-thread:make-thread (lambda ()
                               (sleep 0.5)
                               (sb-posix:kill (sb-posix:getpid) sb-posix:sigint)))
      (multiple-value-bind (ending seconds)
          (timed (handler-case (hop! server :deadline 10)
                   (sb-sys:interactive-interrupt () :unwound-by-interactive-interrupt)))
        (observe "ending" (if (failure-p ending) (failure-kind ending) ending))
        (observe "seconds" seconds))
      (sample! 1)
      (later-hop! body-server))))

;;; Stack exhaustion in a callback

(defun descend (depth)
  (if (minusp depth) 0 (1+ (descend (1+ depth)))))

(defun exhaust-stack! (handled?)
  (with-server (server (start-body-server!))
    (later-hop! server)
    (sample! 0)
    (flet ((overflow! ()
             (hop! server :on-chunk (lambda (octets)
                                      (declare (ignore octets))
                                      (descend 0)))))
      (if handled?
          (dotimes (index 5)
            (observe "ending" (handler-case (overflow!)
                                (storage-condition (condition) (type-of condition)))))
          (overflow!)))
    (sample! 5)
    (later-hop! server)))

;;; ERROR called with a condition that is not an ERROR, and nobody handles it

(defun leave-unhandled! ()
  (with-server (server (start-body-server!))
    (later-hop! server)
    (hop! server :on-chunk (lambda (octets)
                             (declare (ignore octets))
                             (error 'planted-notice)))
    (later-hop! server)))

(serapeum:string-case *scenario*
  (("write" "write-multi") (unwind-repeatedly! :write))
  (("header" "header-multi") (unwind-repeatedly! :header))
  (("progress" "progress-multi") (unwind-repeatedly! :progress))
  ("reuse" (reuse-handle!))
  ("terminate-waiting" (with-server (server (start-silent-server!))
                         (terminate-repeatedly! server 50)))
  ("terminate-receiving" (with-server (server (start-endless-server!))
                           (terminate-repeatedly! server 50)))
  ("terminate-waiting-multi" (with-server (server (start-silent-server!))
                               (terminate-hops! "http" server 50)))
  ("terminate-receiving-multi" (with-server (server (start-endless-server!))
                                 (terminate-hops! "http" server 50)))
  ("terminate-handshake-multi" (with-server (server (start-silent-server!))
                                 (terminate-hops! "https" server 50)))
  ("terminate-deferred" (terminate-deferred!))
  (("sigint" "sigint-multi") (interrupt-by-signal!))
  (("stack-handled" "stack-handled-multi") (exhaust-stack! t))
  ("stack-unhandled" (exhaust-stack! nil))
  ("unhandled" (leave-unhandled!)))
(finish!)
