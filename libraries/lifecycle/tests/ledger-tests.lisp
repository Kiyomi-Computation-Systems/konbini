(in-package #:konbini.lib.lifecycle.tests)

;;; The handle ledger: each handle released once, newest first.

(defun clock-reading (cell)
  "A clock that reads the car of the cons CELL."
  (lambda () (car cell)))

(defun recording-ledger (kinds log &key failing)
  "A ledger on which a handle of each of KINDS is recorded in order. Releasing
a handle pushes its kind onto the list held in the cons LOG; a kind in
FAILING then signals an ERROR."
  (let ((ledger (make-handle-ledger)))
    (dolist (kind kinds ledger)
      (let ((kind kind))
        (record-handle! ledger kind
                        (lambda ()
                          (push kind (car log))
                          (when (member kind failing)
                            (error "release of ~S failed" kind))))))))

(defun released-in-order (log)
  (reverse (car log)))

(define-condition test-serious-condition (serious-condition) ()
  (:documentation "A SERIOUS-CONDITION that is not an ERROR."))

(define-test a-new-ledger-is-empty
  (let ((ledger (make-handle-ledger)))
    (true (handle-ledger? ledger))
    (is equal '() (ledger-held-kinds ledger))
    (is equal '(() () ()) (multiple-value-list (release-handles! ledger)))
    (is equal '(() () ())
        (multiple-value-list
         (release-handles! ledger :clock (constantly 0) :deadline-ms 0)))))

(define-test held-kinds-are-in-recorded-order
  (let ((ledger (recording-ledger '(:a :b :c) (list '()))))
    (is equal '(:a :b :c) (ledger-held-kinds ledger))
    (record-handle! ledger :d (lambda ()))
    (is equal '(:a :b :c :d) (ledger-held-kinds ledger))))

(define-test the-held-kinds-list-is-fresh
  (let ((ledger (recording-ledger '(:a :b) (list '()))))
    (setf (first (ledger-held-kinds ledger)) :changed)
    (is equal '(:a :b) (ledger-held-kinds ledger))
    (false (eq (ledger-held-kinds ledger) (ledger-held-kinds ledger)))))

(define-test record-handle-returns-no-value
  (is = 0 (length (multiple-value-list
                   (record-handle! (make-handle-ledger) :a (lambda ()))))))

(define-test record-handle-rejects-wrong-types-and-records-nothing
  (let ((ledger (make-handle-ledger)))
    (fail (record-handle! ledger "pool" (lambda ())) type-error)
    (fail (record-handle! ledger nil (lambda ())) type-error)
    (fail (record-handle! ledger 'pool (lambda ())) type-error)
    (fail (record-handle! ledger :a nil) type-error)
    (fail (record-handle! ledger :a :b) type-error)
    (fail (record-handle! :not-a-ledger :a (lambda ())) type-error)
    (is equal '() (ledger-held-kinds ledger))))

(define-test handles-are-released-newest-first
  (let* ((log (list '()))
         (ledger (recording-ledger '(:a :b :c :d) log)))
    (multiple-value-bind (failed not-released) (release-handles! ledger)
      (is equal '() failed)
      (is equal '() not-released))
    (is equal '(:d :c :b :a) (released-in-order log))
    (is equal '() (ledger-held-kinds ledger))))

(define-test each-handle-is-released-once-over-two-calls
  (let* ((log (list '()))
         (ledger (recording-ledger '(:a :b :c) log)))
    (release-handles! ledger)
    (is equal '(() () ()) (multiple-value-list (release-handles! ledger)))
    (is equal '(:c :b :a) (released-in-order log))))

(define-test an-error-is-reported-and-the-rest-still-run
  (let* ((log (list '()))
         (ledger (recording-ledger '(:a :b :c :d :e) log :failing '(:d :b))))
    (multiple-value-bind (failed not-released) (release-handles! ledger)
      (is equal '(:d :b) failed)
      (is equal '() not-released))
    (is equal '(:e :d :c :b :a) (released-in-order log))
    (is equal '() (ledger-held-kinds ledger))))

(define-test a-failed-handle-is-not-retried
  (let* ((log (list '()))
         (ledger (recording-ledger '(:a :b) log :failing '(:b))))
    (release-handles! ledger)
    (is equal '(() () ()) (multiple-value-list (release-handles! ledger)))
    (is equal '(:b :a) (released-in-order log))))

(define-test a-release-that-is-not-an-error-propagates-and-is-not-retried
  (let ((log (list '()))
        (ledger (make-handle-ledger)))
    (flet ((record (kind &optional signals?)
             (record-handle! ledger kind
                             (lambda ()
                               (push kind (car log))
                               (when signals? (error 'test-serious-condition))))))
      (record :a)
      (record :b t)
      (record :c))
    (fail (release-handles! ledger) test-serious-condition)
    (is equal '(:c :b) (released-in-order log))
    (is equal '(:a) (ledger-held-kinds ledger))
    (is equal '(() () ()) (multiple-value-list (release-handles! ledger)))
    (is equal '(:c :b :a) (released-in-order log))))

(define-test a-release-that-re-enters-the-ledger-does-not-run-twice
  (let ((runs (make-hash-table))
        (ledger (make-handle-ledger)))
    (flet ((record (kind &optional nested?)
             (record-handle! ledger kind
                             (lambda ()
                               (incf (gethash kind runs 0))
                               (when nested? (release-handles! ledger))))))
      (record :a)
      (record :b)
      (record :c t))
    (release-handles! ledger)
    (is equal '(1 1 1) (mapcar (lambda (kind) (gethash kind runs 0)) '(:a :b :c)))
    (is equal '() (ledger-held-kinds ledger))))

(define-test duplicate-kinds-are-separate-handles
  (let* ((log (list '()))
         (ledger (make-handle-ledger))
         (runs 0))
    (dotimes (index 3)
      (let ((index index))
        (record-handle! ledger :x (lambda ()
                                    (incf runs)
                                    (push index (car log))
                                    (when (/= index 1) (error "failed"))))))
    (is equal '(:x :x :x) (ledger-held-kinds ledger))
    (is equal '((:x :x) () ()) (multiple-value-list (release-handles! ledger)))
    (is = 3 runs)
    (is equal '(0 1 2) (car log))))

(define-test the-deadline-stops-the-releases
  (let* ((time (list 0))
         (log (list '()))
         (ledger (make-handle-ledger)))
    (dolist (kind '(:a :b :c :d))
      (let ((kind kind))
        (record-handle! ledger kind
                        (lambda ()
                          (push kind (car log))
                          (when (eq kind :c) (setf (car time) 100))))))
    (multiple-value-bind (failed not-released)
        (release-handles! ledger :clock (clock-reading time) :deadline-ms 50)
      (is equal '() failed)
      (is equal '(:a :b) not-released))
    (is equal '(:d :c) (released-in-order log))
    (is equal '(:a :b) (ledger-held-kinds ledger))
    ;; Without a deadline the rest are released, newest first.
    (is equal '(() () ()) (multiple-value-list (release-handles! ledger)))
    (is equal '(:d :c :b :a) (released-in-order log))))

(define-test the-deadline-boundary-is-at-or-past
  (dolist (case '((49 (:b :a) ()) (50 () (:a :b)) (51 () (:a :b))))
    (destructuring-bind (now released not-released) case
      (let* ((log (list '()))
             (ledger (recording-ledger '(:a :b) log)))
        (multiple-value-bind (failed late)
            (release-handles! ledger :clock (constantly now) :deadline-ms 50)
          (is equal '() failed)
          (is equal not-released late))
        (is equal released (released-in-order log))))))

(define-test a-failure-before-the-deadline-and-a-deadline-after-it
  (let* ((time (list 0))
         (log (list '()))
         (ledger (make-handle-ledger)))
    (dolist (kind '(:a :b :c))
      (let ((kind kind))
        (record-handle! ledger kind
                        (lambda ()
                          (push kind (car log))
                          (incf (car time) 10)
                          (when (eq kind :c) (error "failed"))))))
    (is equal '((:c) (:a) ())
        (multiple-value-list
         (release-handles! ledger :clock (clock-reading time) :deadline-ms 20)))
    (is equal '(:a) (ledger-held-kinds ledger))))

(define-test clock-and-deadline-come-together-or-not-at-all
  (let* ((log (list '()))
         (ledger (recording-ledger '(:a) log)))
    (fail (release-handles! ledger :clock (constantly 0)) type-error)
    (fail (release-handles! ledger :deadline-ms 0) type-error)
    (fail (release-handles! ledger :clock (constantly 0) :deadline-ms 1.5) type-error)
    (fail (release-handles! ledger :clock 'not-a-function :deadline-ms 1) type-error)
    (fail (release-handles! :not-a-ledger) type-error)
    (is equal '() (released-in-order log))
    (is equal '(:a) (ledger-held-kinds ledger))))

;;; The property: any mix of failing handles, released in several calls.

(defvar *failing-cases-seen* 0
  "How many cases of the release property had at least one failing handle.")

(defun release-property-holds? (items)
  "ITEMS is (HANDLE-CODES CHUNK-SIZES). A handle fails when its code is 0.
Releases go in chunks, each bounded by a deadline that admits CHUNK-SIZE
releases, then one call without a deadline."
  (destructuring-bind (codes chunk-sizes) items
    (let* ((count (length codes))
           (kinds (kinds-of-count count))
           (log (list '()))
           (time (list 0))
           (failing (failing-kinds codes kinds))
           (ledger (make-handle-ledger))
           (failed-seen '()))
      (when failing (incf *failing-cases-seen*))
      (mapc (lambda (kind)
              (record-handle! ledger kind
                              (lambda ()
                                (push kind (car log))
                                (incf (car time))
                                (when (member kind failing) (error "failed")))))
            kinds)
      (dolist (size chunk-sizes)
        (multiple-value-bind (failed not-released)
            (release-handles! ledger :clock (clock-reading time)
                                     :deadline-ms (+ (car time) size))
          (setf failed-seen (append failed-seen failed))
          (unless (equal not-released (ledger-held-kinds ledger))
            (return-from release-property-holds? nil))))
      (setf failed-seen (append failed-seen (release-handles! ledger)))
      (and (equal (released-in-order log) (reverse kinds))
           (equal failed-seen (reverse failing))
           (null (ledger-held-kinds ledger))))))

(defun kinds-of-count (count)
  (mapcar (lambda (index) (intern (format nil "H~D" index) :keyword))
          (alexandria:iota count)))

(defun failing-kinds (codes kinds)
  "The kinds whose code is 0, in recorded order."
  (mapcan (lambda (code kind) (when (zerop code) (list kind))) codes kinds))

(define-test releasing-in-chunks-runs-each-handle-once-newest-first
  (setf *failing-cases-seen* 0)
  (true (check-property "ledger release in chunks"
                        (gen-tuple (gen-list (gen-integer 0 3) 12)
                                   (gen-list (gen-integer 0 6) 4))
                        #'release-property-holds?
                        :cases 150))
  (true (>= *failing-cases-seen* 50)
        "only ~D of 150 cases had a failing handle" *failing-cases-seen*))

;;; Several threads at once.

(define-test eight-threads-release-each-handle-once
  (let* ((count 200)
         (counts (make-array count :element-type 'sb-ext:word :initial-element 0))
         (ledger (make-handle-ledger))
         (start (sb-thread:make-semaphore)))
    (dotimes (index count)
      (let ((index index))
        (record-handle! ledger :h (lambda ()
                                    (sb-ext:atomic-incf (aref counts index))))))
    (let ((threads (mapcar (lambda (number)
                             (declare (ignore number))
                             (sb-thread:make-thread
                              (lambda ()
                                (sb-thread:wait-on-semaphore start)
                                (release-handles! ledger))))
                           (alexandria:iota 8))))
      (sb-thread:signal-semaphore start 8)
      (let ((unfinished
              (count-if-not
               (lambda (thread)
                 (not (eq :timeout (sb-thread:join-thread thread :timeout 30
                                                                 :default :timeout))))
               threads)))
        (is = 0 unfinished)
        (when (plusp unfinished)
          (dolist (thread threads)
            (when (sb-thread:thread-alive-p thread)
              (sb-thread:terminate-thread thread))))))
    (true (every (lambda (value) (= 1 value)) counts)
          "release counts: ~S" (coerce counts 'list))
    (is equal '() (ledger-held-kinds ledger))))

;;; Recording from several threads

(define-test eight-threads-recording-at-once-lose-no-handle
  (let* ((ledger (make-handle-ledger))
         (threads-count 8)
         (each 200)
         (releases (make-array (* threads-count each) :initial-element 0))
         (go (sb-thread:make-semaphore))
         (threads
           (mapcar (lambda (thread-index)
                     (sb-thread:make-thread
                      (lambda ()
                        (sb-thread:wait-on-semaphore go)
                        (dotimes (n each)
                          (let ((slot (+ (* thread-index each) n)))
                            (record-handle! ledger :h (lambda () (incf (aref releases slot)))))))
                      :name "ledger recorder"))
                   (alexandria:iota threads-count))))
    (sb-thread:signal-semaphore go threads-count)
    (dolist (thread threads)
      (true (not (eq :timeout (sb-thread:join-thread thread :timeout 20 :default :timeout)))
            "a recording thread did not finish"))
    (is = 1600 (length (ledger-held-kinds ledger)))
    (is equal '(() () ()) (multiple-value-list (release-handles! ledger)))
    (is equal '() (ledger-held-kinds ledger))
    (true (every (lambda (count) (= 1 count)) releases) "each release ran once")))

(define-test a-refused-release-keeps-its-handle-on-the-ledger
  ;; MD-LIF-32: a release function that cannot release yet, a connection
  ;; whose worker still runs, refuses with HANDLE-STILL-HELD.
  (let ((ledger (make-handle-ledger))
        (calls '())
        (refuse? t))
    (record-handle! ledger :pool (lambda () (push :pool calls)))
    (record-handle! ledger :worker-connection
                    (lambda ()
                      (push :worker-connection calls)
                      (when refuse?
                        (error 'konbini.lib.lifecycle:handle-still-held))))
    (record-handle! ledger :client (lambda () (push :client calls)))
    (is equal '(() () (:worker-connection)) (multiple-value-list (release-handles! ledger)))
    (is equal '(:pool :worker-connection :client) calls "each release ran once, newest first")
    (is equal '(:worker-connection) (ledger-held-kinds ledger))
    ;; A later call tries the refused handle again, and only that one.
    (setf refuse? nil)
    (is equal '(() () ()) (multiple-value-list (release-handles! ledger)))
    (is equal '(:worker-connection :pool :worker-connection :client) calls)
    (is equal '() (ledger-held-kinds ledger))))

(define-test a-refusal-and-an-error-and-a-late-handle-are-told-apart
  (let ((ledger (make-handle-ledger))
        (now 0))
    (record-handle! ledger :late (lambda () nil))
    (record-handle! ledger :slow (lambda () (setf now 10)))
    (record-handle! ledger :broken (lambda () (error 'type-error :datum 1 :expected-type 'string)))
    (record-handle! ledger :busy (lambda () (error 'konbini.lib.lifecycle:handle-still-held)))
    (is equal '((:broken) (:late) (:busy))
        (multiple-value-list (release-handles! ledger :clock (lambda () now) :deadline-ms 5)))
    (is equal '(:late :busy) (ledger-held-kinds ledger))))
