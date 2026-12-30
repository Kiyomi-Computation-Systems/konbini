;;;; A child process for scripts/tests/worker-storage-test.sh (Phase 1 plan,
;;;; WP9; ADR 0007 AC 6; ADR 0015, "Failing safely"). It starts the spine
;;;; application on a fresh database with the store's worker fault named by
;;;; the variable KONBINI_TEST_WORKER_FAULT, waits KONBINI_TEST_WAIT_SECONDS,
;;;; and, if the process is still alive then, stops the application and
;;;; exits with its exit status. It is test code: it may read the
;;;; environment. The same test against the built executable belongs to
;;;; WP11a.

(require "asdf")
(asdf:load-system "konbini.app/spine")

(defpackage #:konbini.app.tests.worker-probe
  (:use #:common-lisp))

(in-package #:konbini.app.tests.worker-probe)

(defun say (text)
  (format t "probe: ~A~%" text)
  (finish-output))

(defun free-port ()
  "A TCP port that was free a moment ago. The default port may be another process's."
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (unwind-protect
         (progn
           (sb-bsd-sockets:socket-bind socket #(127 0 0 1) 0)
           (nth-value 1 (sb-bsd-sockets:socket-name socket)))
      (sb-bsd-sockets:socket-close socket))))

(defun run! ()
  (let* ((fault (or (uiop:getenv "KONBINI_TEST_WORKER_FAULT") "none"))
         (wait (parse-integer (or (uiop:getenv "KONBINI_TEST_WAIT_SECONDS") "0")))
         (directory (ensure-directories-exist
                     (uiop:ensure-directory-pathname
                      (merge-pathnames (format nil "konbini-worker-probe-~36R-~36R/"
                                               (get-universal-time)
                                               (random (expt 36 8) (make-random-state t)))
                                       (uiop:temporary-directory)))))
         (path (concatenate 'string (sb-ext:native-namestring (truename directory)) "app.db"))
         (profile (konbini.app.spine:make-spine-profile)))
    (konbini.lib.sqlite:migrate-database!
     (konbini.lib.sqlite:acquire-database-lock! path)
     (konbini.service.spine-store:spine-store-registry)
     (constantly "2026-01-01T00:00:00Z") "test")
    (let* ((variables (list (cons (konbini.lib.config:environment-name
                                   "application.public-origin")
                                  "https://konbini.example")
                            (cons (konbini.lib.config:environment-name
                                   "application.listener.address")
                                  "127.0.0.1")
                            (cons (konbini.lib.config:environment-name
                                   "application.listener.port")
                                  (princ-to-string (free-port)))
                            (cons (konbini.lib.config:environment-name
                                   "spine-store.database.path")
                                  path)
                            (cons (konbini.lib.config:environment-name
                                   "spine-store.test.worker-fault")
                                  fault)))
           (application (konbini.app:make-application
                         profile
                         (konbini.app:assemble-profile-configuration
                          profile :reader (lambda () variables)))))
      (say (format nil "start ~(~A~)" (konbini.app:start-application! application)))
      (sleep wait)
      (say "alive after the wait")
      (konbini.app:stop-application! application)
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore)
      (say (format nil "exit ~D" (konbini.app:application-exit-status application)))
      (sb-ext:exit :code (konbini.app:application-exit-status application)))))

(run!)
