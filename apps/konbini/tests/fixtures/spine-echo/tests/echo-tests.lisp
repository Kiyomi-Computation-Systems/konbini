(in-package #:konbini.service.spine-echo.tests)

(defun echo-named (&optional (name "spine-echo") (fail-step "none"))
  "An echo of NAME with FAIL-STEP."
  (make-spine-echo :name name :process-generation "generation-1"
                   :configuration (list (cons (concatenate 'string name ".test.fail-step")
                                              fail-step))))

(defun open-context ()
  "A context that neither aborts nor expires."
  (make-operation-context :deadline-ms 1000000 :clock (constantly 0)))

(defmacro signals-step ((step) form)
  "Assert that FORM signals SPINE-ECHO-FAULT for STEP."
  `(handler-case (progn ,form (true nil "no fault was signalled"))
     (spine-echo-fault (condition)
       (is equal ,step (spine-echo-fault-step condition)))))

(define-test the-service-defines-its-packages
  (true (find-package "KONBINI.SERVICE.SPINE-ECHO"))
  (true (find-package "KONBINI.SERVICE.SPINE-ECHO.HTTP")))

(define-test the-declaration-is-the-fixtures-own-key
  (let ((declarations (spine-echo-declarations "spine-echo")))
    (is equal '("spine-echo.test.fail-step" "spine-echo.test.hold-ms"
                "spine-echo.test.hold-heeds-cancel")
        (mapcar #'konbini.lib.config:declaration-key declarations))
    (dolist (declaration declarations)
      (is equal "spine-echo" (konbini.lib.config:declaration-owner declaration)))))

(define-test construction-has-no-side-effect
  (let ((echo (echo-named)))
    (is equal "spine-echo" (spine-echo-name echo))
    (is equal "generation-1" (spine-echo-process-generation echo))
    (false (spine-echo-started? echo))))

(define-test start-records-one-handle-whose-release-clears-the-flag
  (let ((echo (echo-named)) (ledger (make-handle-ledger)))
    (is eq nil (multiple-value-list (preflight-service! echo (open-context))))
    (is eq nil (multiple-value-list (start-service! echo (open-context) ledger)))
    (is equal '(:echo-state) (ledger-held-kinds ledger))
    (true (spine-echo-started? echo))
    (let ((health (service-health echo)))
      (true (health-ready? health))
      (is eq nil (health-reasons health)))
    (is eq nil (multiple-value-list (drain-service! echo)))
    (is eq nil (multiple-value-list (stop-service! echo (open-context))))
    (multiple-value-bind (failed late) (release-handles! ledger)
      (is eq nil failed)
      (is eq nil late))
    (false (spine-echo-started? echo))
    (is equal '(:not-started) (health-reasons (service-health echo)))))

(define-test an-unstarted-echo-is-not-ready
  (let ((health (service-health (echo-named))))
    (false (health-ready? health))
    (is equal '(:not-started) (health-reasons health))))

(define-test the-preflight-fault-signals
  (signals-step ("preflight") (preflight-service! (echo-named "spine-echo" "preflight")
                                                  (open-context))))

(define-test the-start-fault-signals-and-records-nothing
  (let ((echo (echo-named "spine-echo" "start")) (ledger (make-handle-ledger)))
    (signals-step ("start") (start-service! echo (open-context) ledger))
    (is eq nil (ledger-held-kinds ledger))
    (false (spine-echo-started? echo))))

(define-test the-health-fault-answers-not-ready
  (let ((echo (echo-named "spine-echo" "health")) (ledger (make-handle-ledger)))
    (start-service! echo (open-context) ledger)
    (let ((health (service-health echo)))
      (false (health-ready? health))
      (is equal '(:fault) (health-reasons health)))
    (release-handles! ledger)))

(define-test the-drain-and-stop-faults-signal
  (signals-step ("drain") (drain-service! (echo-named "spine-echo" "drain")))
  (signals-step ("stop") (stop-service! (echo-named "spine-echo" "stop") (open-context))))

(define-test an-aborted-operation-signals-before-the-work
  (let ((echo (echo-named)) (ledger (make-handle-ledger))
        (context (make-operation-context :deadline-ms 1 :clock (constantly 0)
                                         :stop-requested? (constantly t))))
    (fail (preflight-service! echo context) 'operation-aborted)
    (fail (start-service! echo context ledger) 'operation-aborted)
    (is eq nil (ledger-held-kinds ledger))))

(define-test two-instances-are-independent
  (let ((a (echo-named "spine-echo")) (b (echo-named "spine-echo"))
        (ledger-a (make-handle-ledger)) (ledger-b (make-handle-ledger)))
    (start-service! a (open-context) ledger-a)
    (start-service! b (open-context) ledger-b)
    (release-handles! ledger-a)
    (false (spine-echo-started? a))
    (true (spine-echo-started? b))
    (true (health-ready? (service-health b)))
    (release-handles! ledger-b)))

(define-test construction-accepts-keywords-added-later-and-ignores-them
  (let ((plain (echo-named))
        (extra (make-spine-echo :name "spine-echo" :process-generation "generation-1"
                                :configuration (list (cons "spine-echo.test.fail-step" "none"))
                                :listener :later :another 2))
        (ledger (make-handle-ledger)))
    (is equal (spine-echo-name plain) (spine-echo-name extra))
    (is equal (spine-echo-process-generation plain) (spine-echo-process-generation extra))
    (false (spine-echo-started? extra))
    (start-service! extra (open-context) ledger)
    (true (health-ready? (service-health extra)))
    (is equal '(:echo-state) (ledger-held-kinds ledger))
    (release-handles! ledger)))

;;; The routes

(defun hold-echo (&key (hold-ms 0) (heeds-cancel :true) (name "spine-echo"))
  "An echo of NAME with the hold keys HOLD-MS and HEEDS-CANCEL set."
  (make-spine-echo
   :name name :process-generation "generation-1"
   :configuration (list (cons (concatenate 'string name ".test.fail-step") "none")
                        (cons (concatenate 'string name ".test.hold-ms") hold-ms)
                        (cons (concatenate 'string name ".test.hold-heeds-cancel")
                              heeds-cancel))))

(defun manifest-handler (manifest service capability template)
  "A function of a request that runs the operation at TEMPLATE of MANIFEST, a
function of no argument, for SERVICE through the request stages of the
library, the way the application does, and answers the handler's response.
The operations are composed under the capability CAPABILITY, a keyword, at
the mount /api/v1/mount-test."
  (let* ((mount "/api/v1/mount-test")
         (table (konbini.lib.http:compose-route-table
                 (konbini.lib.http:validate-mounts (list (cons capability mount)))
                 (list (cons capability
                             (konbini.lib.http:read-route-manifest (funcall manifest)))))))
    (multiple-value-bind (answer route)
        (konbini.lib.http:find-route table :get (concatenate 'string mount template))
      (assert (eq :found answer))
      (let ((stages (funcall (konbini.lib.http:operation-handler-factory
                              (konbini.lib.http:route-operation route))
                             service (list :url-builder #'identity)))
            (application (konbini.lib.http:make-application-stages
                          :admit (lambda () (values :pass nil))
                          :transport (lambda () (values :pass nil))
                          :authenticate (lambda (route head connection)
                                          (declare (ignore route head connection))
                                          (values :pass t))
                          :rate-limit (lambda (context)
                                        (declare (ignore context))
                                        (values :pass nil)))))
        (lambda (request)
          (multiple-value-bind (outcome result)
              (konbini.lib.http:run-request-stages
               application (konbini.lib.http:make-request-head) answer
               :route route :request request :operation-stages stages :max-body-bytes 0)
            (assert (eq :handled outcome))
            result))))))

(defun route-handler (echo path)
  "A function of a request that runs the operation of ECHO at PATH."
  (manifest-handler #'spine-echo-manifest echo :spine-echo path))

(defun echo-request (path &optional (cancelled? (constantly nil)))
  "A request for PATH whose :CANCELLED? is CANCELLED?."
  (list :method :get :path path :query (list) :cancelled? cancelled?
        :path-parameters '()))

(defun call-route (echo path &optional (cancelled? (constantly nil)))
  "The response of the route of ECHO at PATH to a request."
  (funcall (route-handler echo path) (echo-request path cancelled?)))

(defun refused-code (answer)
  "The code of ANSWER when it is a refusal, else ANSWER."
  (if (konbini.lib.http:refusal? answer)
      (konbini.lib.http:refusal-code answer)
      answer))

(defun call-route-on-a-thread (echo path &optional (cancelled? (constantly nil)))
  "A thread that calls the route; JOIN-THREAD returns (RESPONSE MILLISECONDS)."
  (sb-thread:make-thread
   (lambda ()
     (let* ((start (get-internal-real-time))
            (response (handler-case (call-route echo path cancelled?)
                        (error (condition) (list :error (princ-to-string condition))))))
       (list response (floor (* 1000 (- (get-internal-real-time) start))
                             internal-time-units-per-second))))
   :name "echo route caller"))

(defun wait-for (predicate &optional (seconds 2))
  "True when PREDICATE becomes true within SECONDS, looking every 5 ms."
  (let ((deadline (+ (get-internal-real-time) (* seconds internal-time-units-per-second))))
    (do ((answer (funcall predicate) (funcall predicate)))
        ((or answer (>= (get-internal-real-time) deadline)) answer)
      (sleep 0.005))))

(defun join-within (thread &optional (seconds 2))
  "THREAD's value, or :TIMEOUT when it did not end in SECONDS; a thread that
did not end is terminated, so that a broken echo leaves no thread behind."
  (if (wait-for (lambda () (not (sb-thread:thread-alive-p thread))) seconds)
      (sb-thread:join-thread thread)
      (progn (sb-thread:terminate-thread thread)
             :timeout)))

(define-test echo-the-manifest-declares-one-operation-that-requires-authentication
  (let* ((data (spine-echo-manifest))
         (operations (getf data :operations))
         (manifest (konbini.lib.http:read-route-manifest data)))
    (is equal '("/ping" "/hold" "/exhaust" "/exhaust-heap" "/exhaust-heap-slowly"
                "/spawn-error" "/collect" "/submit" "/private")
        (mapcar (lambda (operation) (getf operation :template)) operations))
    (is equal '("spine-echo.ping" "spine-echo.hold" "spine-echo.exhaust"
                "spine-echo.exhaustHeap" "spine-echo.exhaustHeapSlowly"
                "spine-echo.spawnError" "spine-echo.collect" "spine-echo.submit"
                "spine-echo.private")
        (mapcar (lambda (operation) (getf operation :operation-id)) operations))
    (dolist (operation operations)
      (true (functionp (getf operation :handler-factory))))
    (is equal '(:get :get :get :get :get :get :get :post :post)
        (mapcar (lambda (operation) (getf operation :method)) operations))
    ;; the two POSTs take a JSON body; /private alone asks for a principal
    (is equal (append (make-list 7 :initial-element :none) '(:json :json))
        (mapcar #'konbini.lib.http:operation-body
                (konbini.lib.http:manifest-operations manifest)))
    (is equal (append (make-list 8 :initial-element :none) '(:required))
        (mapcar #'konbini.lib.http:operation-authentication
                (konbini.lib.http:manifest-operations manifest)))))

(define-test echo-the-manifest-is-plain-data-and-fresh-each-time
  (labels ((symbols (tree)
             (cond ((consp tree) (append (symbols (car tree)) (symbols (cdr tree))))
                   ((and tree (symbolp tree)) (list tree))
                   (t '()))))
    (is equal '() (remove-if-not (lambda (symbol)
                                   (eq (find-package "KONBINI.LIB.HTTP") (symbol-package symbol)))
                                 (symbols (spine-echo-manifest)))))
  (false (eq (spine-echo-manifest) (spine-echo-manifest))))

(defun call-route-bounded (echo path cancelled?)
  "The response of the route at PATH, called on a thread that is ended after
2 seconds, or :TIMEOUT."
  (first (join-within (call-route-on-a-thread echo path cancelled?))))

(define-test echo-ping-answers-pong-at-once
  (is equal '(200 (:content-type "text/plain") "pong") (call-route (echo-named) "/ping")))

(define-test echo-a-hold-released-from-another-thread-returns-held
  (let* ((echo (echo-named)) (thread (call-route-on-a-thread echo "/hold")))
    (true (wait-for (lambda () (= 1 (spine-echo-held-count echo)))))
    (sleep 0.05)
    (is = 1 (spine-echo-held-count echo))
    (is equal '() (multiple-value-list (release-held-requests! echo)))
    (is equal '(200 (:content-type "text/plain") "held") (first (join-within thread)))
    (is = 0 (spine-echo-held-count echo))))

(define-test echo-two-held-requests-are-both-counted-and-both-released
  (let* ((echo (echo-named))
         (a (call-route-on-a-thread echo "/hold")) (b (call-route-on-a-thread echo "/hold")))
    (true (wait-for (lambda () (= 2 (spine-echo-held-count echo)))))
    (release-held-requests! echo)
    (is equal 200 (first (first (join-within a))))
    (is equal 200 (first (first (join-within b))))
    (is = 0 (spine-echo-held-count echo))))

(define-test echo-a-request-that-leaves-lowers-the-count-by-one-only
  (let* ((cancelled? nil) (echo (hold-echo :heeds-cancel :true))
         (staying (call-route-on-a-thread echo "/hold"))
         (leaving (call-route-on-a-thread echo "/hold" (lambda () cancelled?))))
    (true (wait-for (lambda () (= 2 (spine-echo-held-count echo)))))
    (setf cancelled? t)
    (is equal "service_unavailable" (refused-code (first (join-within leaving))))
    (is = 1 (spine-echo-held-count echo))
    (release-held-requests! echo)
    (is = 200 (first (first (join-within staying))))
    (is = 0 (spine-echo-held-count echo))))

(define-test echo-a-release-before-the-request-returns-at-once-and-stays-open
  (let ((echo (echo-named)))
    (release-held-requests! echo)
    (dotimes (n 2)
      (let ((result (join-within (call-route-on-a-thread echo "/hold") 1)))
        (is equal '(200 (:content-type "text/plain") "held") (first result))
        (true (< (second result) 500))))
    (is = 0 (spine-echo-held-count echo))))

(define-test echo-an-unreleased-hold-keeps-waiting
  (let* ((echo (echo-named)) (thread (call-route-on-a-thread echo "/hold")))
    (true (wait-for (lambda () (= 1 (spine-echo-held-count echo)))))
    (sleep 0.2)
    (true (sb-thread:thread-alive-p thread))
    (is = 1 (spine-echo-held-count echo))
    (release-held-requests! echo)
    (join-within thread)))

(define-test echo-a-hold-with-hold-ms-returns-held-after-that-time
  (let* ((echo (hold-echo :hold-ms 150))
         (result (join-within (call-route-on-a-thread echo "/hold") 3)))
    (is equal '(200 (:content-type "text/plain") "held") (first result))
    (true (<= 150 (second result)))
    (true (< (second result) 1000))
    (is = 0 (spine-echo-held-count echo))))

(define-test echo-hold-ms-zero-means-no-time-limit
  (let* ((echo (hold-echo :hold-ms 0)) (thread (call-route-on-a-thread echo "/hold")))
    (true (wait-for (lambda () (= 1 (spine-echo-held-count echo)))))
    (sleep 0.2)
    (true (sb-thread:thread-alive-p thread))
    (release-held-requests! echo)
    (join-within thread)))

(define-test echo-a-hold-that-heeds-cancel-is-refused-when-cancelled
  (let* ((cancelled? nil) (echo (hold-echo :heeds-cancel :true))
         (thread (call-route-on-a-thread echo "/hold" (lambda () cancelled?))))
    (true (wait-for (lambda () (= 1 (spine-echo-held-count echo)))))
    (sleep 0.05)
    (true (sb-thread:thread-alive-p thread))
    (setf cancelled? t)
    (is equal "service_unavailable" (refused-code (first (join-within thread))))
    (is = 0 (spine-echo-held-count echo))))

(define-test echo-heeds-cancel-is-the-default-when-the-key-is-absent
  (let* ((echo (echo-named))
         (result (join-within (call-route-on-a-thread echo "/hold" (constantly t)) 1)))
    (is equal "service_unavailable" (refused-code (first result)))))

(define-test echo-a-hold-that-does-not-heed-cancel-returns-only-on-release
  (let* ((echo (hold-echo :heeds-cancel :false))
         (thread (call-route-on-a-thread echo "/hold" (constantly t))))
    (true (wait-for (lambda () (= 1 (spine-echo-held-count echo)))))
    (sleep 0.2)
    (true (sb-thread:thread-alive-p thread))
    (release-held-requests! echo)
    (is equal '(200 (:content-type "text/plain") "held") (first (join-within thread)))))

(define-test echo-a-release-wins-over-a-cancel-it-does-not-heed
  (let ((echo (hold-echo :heeds-cancel :false :hold-ms 100)))
    (is equal 200 (first (call-route-bounded echo "/hold" (constantly t))))))

(define-test echo-the-held-count-goes-back-to-zero-when-the-thread-is-unwound
  (let* ((echo (echo-named))
         (thread (sb-thread:make-thread
                  (lambda ()
                    (catch 'echo-unwound
                      (handler-case (progn (call-route echo "/hold") :returned)
                        (error () :errored))))
                  :name "echo unwound")))
    (true (wait-for (lambda () (= 1 (spine-echo-held-count echo)))))
    (sb-thread:interrupt-thread thread (lambda () (throw 'echo-unwound :unwound)))
    (is eq :unwound (join-within thread))
    (is = 0 (spine-echo-held-count echo))
    ;; The unwind did not release anyone else's hold or open the latch.
    (let ((later (call-route-on-a-thread echo "/hold")))
      (true (wait-for (lambda () (= 1 (spine-echo-held-count echo)))))
      (release-held-requests! echo)
      (join-within later))))

(define-test echo-the-held-count-goes-back-to-zero-when-the-handler-signals
  (let ((echo (echo-named)))
    (let ((result (join-within (call-route-on-a-thread
                                echo "/hold" (lambda () (error "the cancel function failed"))))))
      (is eq :error (first (first result))))
    (is = 0 (spine-echo-held-count echo))))

(define-test echo-two-echoes-are-independent
  (let* ((a (echo-named)) (b (echo-named))
         (thread-a (call-route-on-a-thread a "/hold"))
         (thread-b (call-route-on-a-thread b "/hold")))
    (true (wait-for (lambda () (and (= 1 (spine-echo-held-count a))
                                    (= 1 (spine-echo-held-count b))))))
    (release-held-requests! a)
    (is equal 200 (first (first (join-within thread-a))))
    (sleep 0.1)
    (true (sb-thread:thread-alive-p thread-b))
    (is = 1 (spine-echo-held-count b))
    ;; B's latch is still closed for a later request.
    (let ((later-b (call-route-on-a-thread b "/hold")))
      (true (wait-for (lambda () (= 2 (spine-echo-held-count b)))))
      (release-held-requests! b)
      (join-within thread-b)
      (join-within later-b))))

(define-test echo-the-hold-keys-have-declarations
  (let ((declarations (spine-echo-declarations "spine-echo")))
    (is equal '("spine-echo.test.fail-step" "spine-echo.test.hold-ms"
                "spine-echo.test.hold-heeds-cancel")
        (mapcar #'konbini.lib.config:declaration-key declarations))))

(define-test echo-the-hold-keys-are-read-from-an-assembled-configuration
  (flet ((echo-from (&rest variables)
           (let* ((config (konbini.lib.config:assemble-configuration
                           (spine-echo-declarations "spine-echo")
                           :reader (lambda () variables)))
                  (slice (konbini.lib.config:config-slice config "spine-echo")))
             (make-spine-echo :name "spine-echo" :process-generation "g" :configuration slice))))
    ;; Defaults: no time limit, cancel heeded.
    (let ((echo (echo-from)))
      (is equal "service_unavailable"
          (refused-code (call-route-bounded echo "/hold" (constantly t)))))
    (let ((echo (echo-from '("KONBINI_SPINE_ECHO_TEST_HOLD_MS" . "120")
                           '("KONBINI_SPINE_ECHO_TEST_HOLD_HEEDS_CANCEL" . "false"))))
      (is = 200 (first (call-route-bounded echo "/hold" (constantly t)))))
    (fail (echo-from '("KONBINI_SPINE_ECHO_TEST_HOLD_MS" . "600001"))
          'konbini.lib.config:invalid-configuration)))

(define-test echo-exhaust-is-in-the-manifest-and-is-not-called-here
  (true (functionp (route-handler (echo-named) "/exhaust"))))

(define-test echo-a-request-that-does-not-heed-cancellation-defers-an-interrupt-too
  ;; The process test of `serve` leans on this: such a request cannot be
  ;; unwound, so an exit that waited for it would be seen.
  (let* ((echo (hold-echo :heeds-cancel :false))
         (interrupted? nil)
         (thread (sb-thread:make-thread (lambda () (konbini.service.spine-echo:hold-request! echo (constantly t))))))
    (unwind-protect
         (progn
           (true (wait-for (lambda () (= 1 (spine-echo-held-count echo)))))
           (sb-thread:interrupt-thread thread (lambda () (setf interrupted? t)))
           (sleep 0.2)
           (false interrupted? "the interrupt waits")
           (true (sb-thread:thread-alive-p thread)))
      (release-held-requests! echo))
    (is eq :released (sb-thread:join-thread thread :default :timeout :timeout 5))
    (true (wait-for (lambda () interrupted?)) "and runs once the request has left")))

;;; The routes of work package 11a

(define-test echo-exhaust-heap-and-spawn-error-are-in-the-manifest-and-are-not-called-here
  ;; /exhaust-heap ends the process, and an unhandled error in a thread ends a
  ;; process whose debugger is disabled, as this test run is. The built
  ;; executable's process tests drive both.
  (dolist (path '("/exhaust-heap" "/exhaust-heap-slowly" "/spawn-error"))
    (true (functionp (route-handler (echo-named) path)))))

(define-test echo-collect-answers-collected-after-a-full-collection
  (is equal (list 200 '(:content-type "text/plain")
                  (format nil "collected~%"))
      (call-route (echo-named) "/collect")))
