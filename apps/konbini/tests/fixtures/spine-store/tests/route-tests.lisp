(in-package #:konbini.service.spine-store.tests)

;;;; The store's route: a request that holds a connection of the request pool
;;;; (Phase 1 plan, WP10). The application's tests drive it through a
;;;; shutdown; here it is driven alone.

(defun rt-wait-until (predicate &optional (seconds 5))
  "Call PREDICATE every 5 ms until it is true or SECONDS have passed."
  (let ((deadline (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (do ((answer (funcall predicate) (funcall predicate)))
        ((or answer (>= (get-internal-real-time) deadline)) answer)
      (sleep 0.005))))

(defun rt-thread (thunk)
  "A thread whose value is THUNK's, or (:ERROR TYPE) when it signalled."
  (sb-thread:make-thread (lambda ()
                           (handler-case (funcall thunk)
                             (error (condition) (list :error (type-of condition)))))
                         :name "rt request"))

(defun rt-route-handler (store)
  "The handler of the store's first route, after checking the route's shape."
  (let ((routes (konbini.service.spine-store.http:make-spine-store-routes store)))
    (destructuring-bind ((method path handler) &rest others) routes
      (declare (ignore others))
      (assert (eq :get method))
      (assert (string= "/hold-connection" path))
      handler)))

(defmacro with-started-store ((store path &rest options) &body body)
  "BODY with STORE started on PATH, then settled and released."
  (let ((ledger (gensym "LEDGER")))
    `(let ((,store (store-at ,path ,@options))
           (,ledger (make-handle-ledger)))
       (start-service! ,store (open-context) ,ledger)
       (unwind-protect (progn ,@body)
         (release-held-connections! ,store)
         (settle! ,store)
         (release-handles! ,ledger)))))

(define-test route-the-store-supplies-two-relative-routes
  (with-temporary-directory (directory)
    (let* ((store (store-at (migrated-database directory)))
           (routes (konbini.service.spine-store.http:make-spine-store-routes store)))
      (is = 2 (length routes))
      (is eq :get (first (first routes)))
      (is string= "/hold-connection" (second (first routes)))
      (true (functionp (third (first routes))))
      (is eq :get (first (second routes)))
      (is string= "/arm-worker-fault" (second (second routes)))
      (is equal '(200 (:content-type "text/plain") "armed")
          (funcall (third (second routes)) '(:method :get)))
      ;; A fresh list on each call
      (false (eq routes (konbini.service.spine-store.http:make-spine-store-routes store))))))

(define-test route-a-held-request-holds-one-pool-connection-until-released
  (with-temporary-directory (directory)
    (with-started-store (store (migrated-database directory) :pool-size 2)
      (add-note! store "one")
      (let* ((pool (spine-store-pool store))
             (handler (rt-route-handler store))
             (thread (rt-thread (lambda () (funcall handler '(:method :get))))))
        (true (rt-wait-until (lambda () (= 1 (spine-store-held-connections store)))))
        (is = 1 (pool-idle-count pool) "one of the two connections is checked out")
        ;; It stays held
        (sleep 0.1)
        (is = 1 (spine-store-held-connections store))
        (true (sb-thread:thread-alive-p thread))
        ;; A note added meanwhile is seen by the second count on the held connection
        (add-note! store "two")
        (release-held-connections! store)
        (is equal '(200 (:content-type "text/plain") "2")
            (sb-thread:join-thread thread :default :timeout :timeout 5))
        (is = 0 (spine-store-held-connections store))
        (is = 2 (pool-idle-count pool) "the connection is back in the pool")))))

(define-test route-a-release-before-the-request-lets-it-through-at-once
  (with-temporary-directory (directory)
    (with-started-store (store (migrated-database directory))
      (release-held-connections! store)
      (is = 0 (hold-connection! store))
      (is = 0 (spine-store-held-connections store)))))

(define-test route-the-hold-ends-by-itself-after-the-configured-time
  (with-temporary-directory (directory)
    (with-started-store (store (migrated-database directory) :hold-connection-ms 150)
      (let ((begun (get-internal-real-time)))
        (is = 0 (hold-connection! store))
        (let ((elapsed-ms (/ (* 1000 (- (get-internal-real-time) begun))
                             internal-time-units-per-second)))
          (true (>= elapsed-ms 150))
          (true (< elapsed-ms 2000)))))))

(define-test route-with-no-configured-time-the-hold-does-not-end-by-itself
  (with-temporary-directory (directory)
    (with-started-store (store (migrated-database directory))
      (let ((thread (rt-thread (lambda () (hold-connection! store)))))
        (true (rt-wait-until (lambda () (= 1 (spine-store-held-connections store)))))
        (sleep 0.3)
        (true (sb-thread:thread-alive-p thread))
        (release-held-connections! store)
        (is eql 0 (sb-thread:join-thread thread :default :timeout :timeout 5))))))

(define-test route-holds-saturate-the-pool-and-health-reports-it
  ;; ADR 0007 AC 48 at the store: with every connection held by a request,
  ;; health answers promptly and unready, and a further request fails at the
  ;; checkout timeout without disturbing the held ones.
  (with-temporary-directory (directory)
    (with-started-store (store (migrated-database directory) :pool-size 1
                                                               :checkout-timeout-ms 200)
      (let ((holder (rt-thread (lambda () (hold-connection! store)))))
        (true (rt-wait-until (lambda () (= 1 (spine-store-held-connections store)))))
        (is equal '(:pool-saturated) (health-reasons (service-health store)))
        (let ((second (sb-thread:join-thread (rt-thread (lambda () (hold-connection! store)))
                                             :default :timeout :timeout 5)))
          (true (and (consp second) (eq :error (first second)))
                "the second request fails at the checkout timeout"))
        (is = 1 (spine-store-held-connections store))
        (release-held-connections! store)
        (is eql 0 (sb-thread:join-thread holder :default :timeout :timeout 5))
        (true (health-ready? (service-health store)))))))

(define-test route-the-held-count-is-restored-when-the-request-is-unwound
  (with-temporary-directory (directory)
    (with-started-store (store (migrated-database directory) :pool-size 2)
      (let* ((pool (spine-store-pool store))
             (tag (list :unwind))
             (thread (sb-thread:make-thread
                      (lambda () (catch tag (hold-connection! store)))
                      :name "rt unwound")))
        (true (rt-wait-until (lambda () (= 1 (spine-store-held-connections store)))))
        (sb-thread:interrupt-thread thread (lambda () (throw tag :unwound)))
        (is eq :unwound (sb-thread:join-thread thread :default :timeout :timeout 5))
        (is = 0 (spine-store-held-connections store))
        (is = 2 (pool-idle-count pool))))))

(define-test route-a-held-request-outlives-a-drain-and-a-closed-pool
  ;; ADR 0007: "an in-flight request's pool connection is never forcibly
  ;; closed beneath that request". The pool closed under a held request
  ;; leaves its connection usable until the request returns it.
  (with-temporary-directory (directory)
    (let* ((store (store-at (migrated-database directory)))
           (ledger (make-handle-ledger)))
      (start-service! store (open-context) ledger)
      (let ((thread (rt-thread (lambda () (hold-connection! store)))))
        (true (rt-wait-until (lambda () (= 1 (spine-store-held-connections store)))))
        (settle! store)
        (release-handles! ledger)
        (true (sb-thread:thread-alive-p thread))
        (release-held-connections! store)
        (is eql 0 (sb-thread:join-thread thread :default :timeout :timeout 5))
        (is = 0 (spine-store-held-connections store))))))

(define-test route-a-store-that-is-not-started-refuses-the-hold
  (with-temporary-directory (directory)
    (fail (hold-connection! (store-at (migrated-database directory))) spine-store-not-started)))

(define-test route-two-stores-hold-and-release-apart
  (with-temporary-directory (directory)
    (with-started-store (a (migrated-database directory "a.db") :name "store-a")
      (with-started-store (b (migrated-database directory "b.db") :name "store-b")
        (let ((thread-a (rt-thread (lambda () (hold-connection! a))))
              (thread-b (rt-thread (lambda () (hold-connection! b)))))
          (true (rt-wait-until (lambda () (and (= 1 (spine-store-held-connections a))
                                               (= 1 (spine-store-held-connections b))))))
          (release-held-connections! a)
          (is eql 0 (sb-thread:join-thread thread-a :default :timeout :timeout 5))
          (sleep 0.1)
          (true (sb-thread:thread-alive-p thread-b))
          (release-held-connections! b)
          (is eql 0 (sb-thread:join-thread thread-b :default :timeout :timeout 5)))))))
