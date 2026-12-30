(in-package #:konbini.lib.idempotency.tests)

;;;; The group IDEMPOTENCY-GATE of konbini.lib.idempotency/conformance (Phase 3
;;;; plan, WP15): one conforming service, and one broken one for each assertion.

(defun conformance-broken (id &rest defects)
  "What the group reports of the operation ID of a service with DEFECTS."
  (conformance-reported (conformance-adapter :ids (list id) :defects defects)))

;;; The starting test

(defparameter *conformance-inside* "the second look is inside the write transaction")

(define-test conformance-an-operation-that-skips-the-second-look-is-reported
  ;; the first request passed the gate, the second ran to its end, and the first goes on
  (is equal '("two first uses at once" "things.create: race-not-replayed")
      (first (conformance-broken "things.create" :skips-the-second-look)))
  ;; an operation without a rule that refuses the repeat is stopped by the store
  (is equal '("two first uses at once" "things.mint: race-not-replayed")
      (first (conformance-broken "things.mint" :skips-the-second-look)))
  (is equal (list *conformance-inside* "things.create: stored-without-look")
      (first (last (conformance-broken "things.create" :skips-the-second-look)))))

(define-test conformance-a-second-look-outside-the-transaction-is-reported
  (dolist (row '((:looks-outside "stored-without-look")
                 ;; it takes what it found into its transaction (R14)
                 (:looks-and-then-enters "stored-without-look")
                 (:looks-outside-and-catches "stored-without-look")
                 ;; another write transaction came first, after the gate or before it
                 (:writes-first "stored-without-look")
                 (:writes-before-the-gate "stored-without-look")
                 ;; it looks as it should, and stores in another transaction
                 ;; a record that the library's function did not store shows nothing
                 (:stores-by-itself "stored-without-look")
                 (:looks-in-another-transaction "looked-outside-transaction")
                 (:looks-in-a-transaction-that-goes-back "looked-outside-transaction")
                 (:looks-on-another-connection "looked-outside-transaction")))
    (dolist (id '("things.create" "things.mint" "things.report" "things.refresh"))
      (is equal (list (list *conformance-inside* (format nil "~A: ~A" id (second row))))
          (conformance-broken id (first row))
          "~A" row))))

(define-test conformance-an-early-look-beside-the-one-inside-is-allowed
  (is equal '() (conformance-failures (conformance-adapter :defects '(:looks-early-too))))
  ;; nor does a look after the store change the verdict
  (is equal '()
      (conformance-failures (conformance-adapter :defects '(:looks-again-after-it-stored)))))

(define-test conformance-the-mark-leaves-nothing-behind
  (let ((marks '()))
    (conformance-failures
     (conformance-adapter
      :defects '(:looks-again-after-it-stored)
      :call-with-service
      (lambda (path clock function)
        (flet ((count-marks! (service)
                 (let ((connection (conformance-service-connection service)))
                   (when (query-value connection "SELECT 1 FROM sqlite_schema
                                                  WHERE name = 'conformance_mark'")
                     (push (query-value connection "SELECT count(*) FROM conformance_mark")
                           marks)))))
          (multiple-value-prog1 (conformance-call-with-service path clock function)
            (conformance-call-with-service path clock #'count-marks!))))))
    ;; one for each operation, each empty when the service has committed and stopped
    (is equal '(0 0 0 0 0) marks)))

(define-test conformance-a-run-leaves-no-descriptor-open
  ;; `make test` runs every suite in one image, and a listener there dies when it is given
  ;; descriptor 1024. The lock of a database is never given back (ADR 0005), so the suite
  ;; has one database name for the image, and the first run takes its lock.
  (conformance-failures (conformance-adapter :ids '("things.create")))
  (flet ((growth (function)
           (let ((before (conformance-open-descriptors)))
             (funcall function)
             (- (conformance-open-descriptors) before))))
    (true (plusp (conformance-open-descriptors)))
    (is = 0 (growth (lambda () (conformance-failures (conformance-adapter)))))
    (dolist (defect *conformance-defects*)
      (is = 0 (growth (lambda ()
                        (conformance-failures (conformance-adapter :defects (list defect)))))
          "~S" defect))
    ;; a trial that is left while its service runs
    (is = 0 (growth (lambda ()
                      (catch 'conformance-gone
                        (conformance-failures
                         (conformance-adapter
                          :build-request (lambda (&rest arguments)
                                           (declare (ignore arguments))
                                           (throw 'conformance-gone nil))))))))))

(define-test conformance-the-library-is-left-as-it-was
  ;; the send leaves by a throw while the suite watches the library's functions
  (let ((sound (conformance-send '())) (thrown? nil))
    (catch 'conformance-gone
      (conformance-failures
       (konbini.lib.idempotency.conformance:make-idempotency-adapter
        :manifests (list (conformance-manifest '("things.create"))) :registry (fixture-registry)
        :operations (list (conformance-statement "things.create"))
        :call-with-service #'conformance-call-with-service
        :subjects (constantly '("s-1" "s-2")) :build-request #'conformance-build-request
        :cleanup (conformance-cleanup '())
        :send (lambda (service &rest arguments)
                (when (query-value (conformance-service-connection service)
                                   "SELECT 1 FROM sqlite_schema WHERE name = 'conformance_mark'")
                  (setf thrown? t)
                  (throw 'conformance-gone nil))
                (apply sound service arguments)))))
    (true thrown?))
  ;; a watched look or store would write to a table that is not here
  (with-connections (connection)
    (with-write-transaction (connection)
      (is eq :first-use (values (recheck-request connection (keyed-of) 5)))
      (store-response! connection (keyed-of) 5 (response-of "x")))
    (is = 1 (record-count connection))))

;;; The conforming service

(define-test conformance-the-conforming-service-has-no-findings
  (is equal '() (conformance-failures (conformance-adapter))))

(konbini.lib.test-support:define-conformance-run
    (konbini.lib.idempotency.conformance:idempotency-gate)
  :service "fixture" :adapter-label "service" :adapter (conformance-adapter))

;;; One broken service for each assertion

(define-test conformance-each-broken-service-is-reported-by-its-assertion
  (dolist (row '(("things.create" :stores-a-refusal
                  ("a refused request stores nothing" "things.create: refusal-stored"))
                 ("things.ensure" :forgets-a-no-op
                  ("a success that changes nothing is replayed" "things.ensure: no-record"))
                 ("things.create" :one-subject
                  ("a key belongs to its subject" "things.create: key-crosses-subjects"))
                 ("things.create" :ignores-the-request
                  ("a key used for another request is refused"
                   "things.create: reused-key-accepted")
                  ("a first use overtaken by another request"
                   "things.create: race-reuse-accepted"))
                 ("things.create" :uses-an-expired-record
                  ("the window boundary" "things.create: expired-record-used"))
                 ("things.create" :expires-early
                  ("the window boundary" "things.create: live-record-ignored"))
                 ("things.create" :never-removes
                  ("expired records are removed" "things.create: expired-record-kept"))
                 ("things.create" :removes-too-much
                  ("expired records are removed" "things.create: live-record-removed"))
                 ("things.create" :stores-two-records
                  ("two first uses at once" "things.create: record-count"))
                 ("things.create" :repeats-the-effect
                  ("two first uses at once" "things.create: repeated-effect"))
                 ("things.create" :repeats-the-effect-at-the-gate
                  ("a repeat is replayed" "things.create: repeated-effect"))
                 ;; the same number of rows, and another row
                 ("things.create" :updates-a-row-at-the-gate
                  ("a repeat is replayed" "things.create: repeated-effect"))
                 ("things.create" :stores-a-repeat
                  ("a repeat is replayed" "things.create: record-count"))
                 ("things.create" :changes-on-a-reuse
                  ("a key used for another request is refused"
                   "things.create: repeated-effect"))
                 ("things.create" :keeps-one-holder
                  ("a key belongs to its subject" "things.create: key-crosses-subjects"))
                 ("things.create" :leaves-the-expired-record
                  ("the window boundary" "things.create: record-count"))
                 ("things.create" :answers-a-reuse-inside
                  ("a first use overtaken by another request"
                   "things.create: race-reuse-accepted"))
                 ("things.create" :refuses-before-the-gate
                  ("a refused request stores nothing" "things.create: refused-before-gate"))
                 ;; no path has a second request, so the first is sent again at 24 hours
                 ("things.refresh" :uses-an-expired-record
                  ("the window boundary" "things.refresh: expired-record-used"))
                 ("things.refresh" :never-removes
                  ("expired records are removed" "things.refresh: expired-record-kept"))))
    (destructuring-bind (id defect &rest expected) row
      (is equal expected (conformance-broken id defect) "~A" defect))))

(define-test conformance-an-answer-that-is-not-the-stated-one-is-reported
  ;; each defect changes one part of the answer
  (dolist (row '(("things.create" :replays-another-status)
                 ("things.create" :replays-another-header)
                 ("things.create" :replays-another-body)
                 ("things.report" :replays-another-body)
                 ("things.mint" :replays-another-code)))
    (destructuring-bind (id defect) row
      (is equal (list (list "a repeat is replayed" (concatenate 'string id ": wrong-replay"))
                      (list "the window boundary"
                            (concatenate 'string id ": live-record-ignored"))
                      (list "two first uses at once"
                            (concatenate 'string id ": race-not-replayed")))
          (conformance-broken id defect) "~A" row)))
  ;; the statement is what is held, not "the same as the first": here the service is right
  ;; and the statement is wrong
  (is equal '("things.mint: wrong-replay")
      (rest (assoc "a repeat is replayed"
                   (conformance-reported
                    (conformance-adapter
                     :ids '("things.mint")
                     :operations (list (konbini.lib.idempotency.conformance:make-keyed-operation
                                        "things.mint" :replay :first-answer
                                                      :without '(:no-op)))))
                   :test #'string=))))

(define-test conformance-another-outcome-of-the-race-is-stated-apart
  (flet ((reported (concurrent)
           (conformance-reported
            (conformance-adapter
             :ids '("things.create")
             :operations (list (konbini.lib.idempotency.conformance:make-keyed-operation
                                "things.create" :replay :first-answer :concurrent concurrent
                                                :without '(:no-op)))))))
    (is equal '() (reported :first-answer))
    (is equal '("two first uses at once" "things.create: race-not-replayed")
        (first (reported '(:refused "already_active")))))
  ;; the outcome that is stated may be the loser's whatever the winner asked
  (flet ((reported (&rest concurrent)
           (conformance-reported
            (conformance-adapter
             :ids '("things.create") :defects '(:answers-a-reuse-inside)
             :operations (list (apply #'conformance-state "things.create"
                                      :replay :first-answer :without '(:no-op) concurrent))))))
    (is equal '("two first uses at once")
        (mapcar #'car (reported :concurrent '(:answered 201 () nil))))
    ;; but never the winner's own answer to another request
    (is equal '("a first use overtaken by another request")
        (mapcar #'car (reported :concurrent :first-answer)))))

(define-test conformance-every-operation-is-tried
  (is equal '(("a repeat is replayed" "things.mint: repeated-effect"))
      (conformance-reported
       (conformance-adapter :ids '("things.create" "things.mint") :broken-ids '("things.mint")
                            :defects '(:repeats-the-effect-at-the-gate)))))

;;; What an adapter leaves out by a statement

(defun conformance-waivers (adapter)
  (konbini.lib.idempotency.conformance:idempotency-waivers adapter))

(define-test conformance-the-waivers-are-listed
  (is equal '(("things.create" :no-op) ("things.mint" :no-op) ("things.report" :no-op)
              ("things.refresh" :no-op :second))
      (conformance-waivers (conformance-adapter)))
  (is equal '() (conformance-waivers (conformance-adapter :ids '("things.ensure"))))
  ;; the suite believes this statement, so the list is where the reader sees it
  (let ((adapter (conformance-adapter
                  :ids '("things.ensure") :defects '(:forgets-a-no-op)
                  :operations (list (conformance-state "things.ensure" :replay :first-answer
                                                                       :without '(:no-op))))))
    (is equal '() (conformance-failures adapter))
    (is equal '(("things.ensure" :no-op)) (conformance-waivers adapter))))

(define-test conformance-a-refusal-cannot-be-waived
  (fail (conformance-state "things.create" :replay :first-answer :without '(:refused))
      'type-error))

(define-test conformance-a-second-request-is-waived-for-an-operation-that-can-have-none
  ;; things.refresh is held by the conforming run
  (is equal '(("keyed operations" "things.mint: second-not-waivable"))
      (conformance-reported
       (conformance-adapter
        :ids '("things.mint")
        :operations (list (conformance-state
                           "things.mint" :without '(:second :no-op)
                           :replay '(:refused "credential_secret_not_replayable"))))))
  (flet ((reported (&rest request)
           (conformance-reported
            (conformance-adapter
             :ids '("things.refresh")
             :manifests (list (list :operations
                                    (list (list :operation-id "things.refresh"
                                                :request (list* :idempotency-key :accepted
                                                                request)))))))))
    (is equal '() (reported))
    (is equal '() (reported :body :none :validator :none :query '()))
    ;; each of these is in the digest, so two requests can differ in it
    (dolist (request '((:body :json) (:validator :required) (:query ("force"))))
      (is equal '(("keyed operations" "things.refresh: second-not-waivable"))
          (apply #'reported request) "~S" request))))

;;; A run that checks nothing is a finding

(define-test conformance-a-service-without-a-record-to-test-is-reported
  (let ((reported (conformance-broken "things.create" :stores-nothing)))
    (is equal '("a repeat is replayed" "a key used for another request is refused"
                "a key belongs to its subject" "the window boundary"
                "expired records are removed" "two first uses at once"
                "a first use overtaken by another request"
                "the second look is inside the write transaction")
        (mapcar #'car reported))
    (dolist (entry reported)
      (is equal '("things.create: no-record") (cdr entry) (car entry)))))

(define-test conformance-an-adapter-without-a-keyed-operation-is-reported
  (is equal '(("keyed operations" "service: no-keyed-operation"))
      (conformance-reported (conformance-adapter :ids '("things.list"))))
  (is equal '(("keyed operations" "service: no-keyed-operation"))
      (conformance-reported (conformance-adapter :manifests '() :operations '()))))

(define-test conformance-an-operation-that-is-not-stated-is-reported
  (is equal '(("keyed operations" "things.mint: not-stated"))
      (conformance-reported
       (conformance-adapter :ids '("things.create" "things.mint")
                            :operations (list (conformance-statement "things.create")))))
  (is equal '(("keyed operations" "things.mint: not-keyed" "things.create: stated-twice"))
      (conformance-reported
       (conformance-adapter :ids '("things.create")
                            :operations (mapcar #'conformance-statement
                                                '("things.create" "things.mint"
                                                  "things.create")))))
  (dolist (manifest '((:operation ()) (:operations 3) (:operations (3)) (:operations ((:method)))
                      (:operations ((:operation-id 3)))))
    (is equal '(("keyed operations" "service: bad-manifest"))
        (conformance-reported (conformance-adapter :manifests (list manifest) :operations '()))
        "~S" manifest)))

(define-test conformance-the-keyed-operations-of-every-manifest-are-found
  (is equal '(("keyed operations" "things.mint: not-stated"))
      (conformance-reported
       (conformance-adapter :manifests (mapcar (lambda (id) (conformance-manifest (list id)))
                                               '("things.create" "things.mint"))
                            :operations (list (conformance-statement "things.create"))))))

(define-test conformance-a-registry-without-the-table-is-reported
  (let ((reported (conformance-reported
                   (conformance-adapter
                    :ids '("things.create")
                    :registry (make-registry
                               "fixture"
                               (list (first (registry-migrations (fixture-registry)))))))))
    (is equal '("the record fragment" "service: fragment-fault" "service: no-table")
        (first reported))
    ;; every case that needs the table says so, and none passes
    (is = 9 (length (rest reported)))
    (dolist (entry (rest reported))
      (is equal '("things.create: no-table") (cdr entry) (car entry)))))

(define-test conformance-a-fragment-that-is-applied-wrongly-is-reported
  (let* ((migrations (registry-migrations (fixture-registry)))
         (statements (append (migration-statements (second migrations))
                             (list "CREATE TABLE more (x TEXT)")))
         (registry (make-registry
                    "fixture"
                    (list (first migrations)
                          (make-migration "0002-idempotency" statements
                                          (compute-migration-digest "0002-idempotency"
                                                                    statements))))))
    (is equal '(("the record fragment" "service: fragment-fault"))
        (conformance-reported (conformance-adapter :registry registry)))))

(define-test conformance-an-adapter-that-hides-what-is-tested-is-reported
  ;; the suite's gate is not used, so nobody came between
  (is equal '(("two first uses at once" "things.create: gate-not-wrapped")
              ("a first use overtaken by another request"
               "things.create: gate-not-wrapped"))
      (rest (conformance-broken "things.create" :ignores-the-wrapper)))
  (is equal '("a refused request stores nothing" "things.create: refused-before-gate")
      (first (conformance-broken "things.create" :ignores-the-wrapper)))
  (is equal '("two first uses at once" "things.create: gate-did-not-pass")
      (second (conformance-broken "things.create" :calls-the-gate-twice)))
  ;; a condition of the adapter names the operation, and never shows its report
  (is equal `(("expired records are removed"
               ,(format nil "things.create: signalled: a function of the adapter signalled ~A"
                        "RECORD-ALREADY-STORED")))
      (conformance-failures (conformance-adapter :ids '("things.create")
                                                 :defects '(:cannot-remove))))
  ;; another clock than the suite's
  (true (member "things.create: wrong-time"
                (assoc "a repeat is replayed"
                       (conformance-broken "things.create" :has-its-own-clock) :test #'string=)
                :test #'string=)))

(defun conformance-built (id kind-for)
  "What the group reports when the builder answers the request of the kind KIND-FOR gives."
  (conformance-reported
   (conformance-adapter
    :ids (list id)
    :build-request (lambda (service id subject kind)
                     (conformance-build-request service id subject (funcall kind-for kind))))))

(define-test conformance-a-builder-whose-requests-are-not-as-stated-is-reported
  (flet ((for (wanted given) (lambda (kind) (if (eq kind wanted) given kind))))
    (is equal '(("a refused request stores nothing" "things.create: not-refused"))
        (conformance-built "things.create" (for :refused :first)))
    (is equal '(("a success that changes nothing is replayed" "things.ensure: not-a-no-op"))
        (conformance-built "things.ensure" (for :no-op :first)))
    ;; the two requests are one: the reuse is a repeat
    (is equal '("a key used for another request is refused" "things.create: reused-key-accepted")
        (first (conformance-built "things.create" (for :second :first))))
    ;; the first changes nothing, so its repeated effect could not be seen
    (is equal '("a repeat is replayed" "things.ensure: no-effect")
        (first (conformance-built "things.ensure" (for :first :no-op))))
    (is equal '("a repeat is replayed" "things.create: not-a-success")
        (first (conformance-built "things.create" (for :first :refused))))))

(define-test conformance-an-adapter-without-two-subjects-is-reported
  (dolist (subjects '(("s-1" "s-1") ("s-1") () ("s-1" "s-2" "s-3") ("s-1" 2) "s-1"))
    (let ((reported (conformance-reported
                     (conformance-adapter :ids '("things.create")
                                          :subjects (constantly subjects)))))
      (is = 9 (length reported))
      (dolist (entry reported)
        (is equal '("things.create: not-two-subjects") (cdr entry) "~S" subjects)))))

;;; The group and its adapter

(define-test conformance-the-group-is-named-and-is-in-the-list-of-the-suite
  (is equal '("idempotency-gate")
      (mapcar #'konbini.lib.test-support:conformance-group-name
              (konbini.lib.idempotency.conformance:conformance-groups)))
  (is equal '("keyed operations" "the record fragment" "a repeat is replayed"
              "a success that changes nothing is replayed"
              "a key used for another request is refused" "a refused request stores nothing"
              "a key belongs to its subject" "the window boundary"
              "expired records are removed" "two first uses at once"
              "a first use overtaken by another request"
              "the second look is inside the write transaction")
      (konbini.lib.test-support:conformance-group-case-names
       (konbini.lib.idempotency.conformance:idempotency-gate)))
  (let ((text (substitute #\Space #\Newline
                          (konbini.lib.test-support:conformance-group-documentation
                           (konbini.lib.idempotency.conformance:idempotency-gate)))))
    (dolist (phrase '("cannot prove" "should take a key declares one"
                      "an operation of several transactions" "The suite never sleeps"
                      "RECHECK-REQUEST and STORE-RESPONSE!" "(idempotency-waivers adapter)"))
      (true (search phrase text) "The documentation lacks ~S." phrase))))

(define-test conformance-a-finding-shows-no-value-of-a-request
  (let ((text (format nil "~S" (mapcar (lambda (defect)
                                         (conformance-failures
                                          (conformance-adapter :ids '("things.create")
                                                               :defects (list defect))))
                                       '(:replays-another-status :one-subject :stores-nothing
                                         :skips-the-second-look)))))
    (true (search "things.create" text))
    (dolist (value '("first of" "second of" "s-1" "made "))
      (false (search value text) value))))

(define-test conformance-an-adapter-is-checked-when-it-is-made
  (flet ((make (&rest overrides)
           (apply #'konbini.lib.idempotency.conformance:make-idempotency-adapter
                  (append overrides
                          (list :manifests '() :registry (fixture-registry) :operations '()
                                :call-with-service #'identity :subjects #'identity
                                :build-request #'identity :send #'identity
                                :cleanup #'identity))))
         (state (&rest arguments)
           (apply #'konbini.lib.idempotency.conformance:make-keyed-operation arguments)))
    (true (konbini.lib.idempotency.conformance:idempotency-adapter? (make)))
    (dolist (name '(:manifests :registry :operations :call-with-service :subjects
                    :build-request :send :cleanup))
      (fail (make name 3) 'type-error))
    (fail (make :operations '("things.create")) 'type-error)
    (fail (make :manifests '(3)) 'type-error)
    (fail (state "things.create") 'type-error)
    (fail (state 3 :replay :first-answer) 'type-error)
    (dolist (replay '(nil :second-answer (:refused) (:refused 409) (:answered 409 () nil)
                      (:answered 200 (:a) nil) (:answered 200 () "text")))
      (fail (state "things.create" :replay replay) 'type-error))
    (fail (state "things.create" :replay :first-answer :concurrent :never) 'type-error)
    (fail (state "things.create" :replay :first-answer :without '(:first)) 'type-error)
    (fail (state "things.create" :replay :first-answer :without '(:no-op :no-op)) 'type-error)
    (true (state "things.create" :replay '(:answered 200 (:etag "\"a\"") nil)
                                 :without '(:no-op :second)))))
