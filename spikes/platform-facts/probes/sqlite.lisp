;;;; SQLite through cl-sqlite: WAL, the pragmas of ADR 0005, BEGIN IMMEDIATE
;;;; under contention, the busy timeout, and one writer with several readers.

(asdf:load-system "sqlite")
(in-package #:platform-facts)

(section (format nil "SQLite through cl-sqlite (~A)" (machine)))

(defparameter *directory* (scratch-directory "sqlite"))
(defparameter *path* (namestring (merge-pathnames "probe.db" *directory*)))

(defun open-connection (&key (busy-timeout 5000) (configure? t))
  "A connection with the settings of ADR 0005's factory."
  (let ((db (sqlite:connect *path*)))
    (when configure?
      (sqlite:execute-single db "PRAGMA journal_mode=WAL")
      (sqlite:execute-non-query db "PRAGMA foreign_keys=ON")
      (sqlite:execute-non-query db (format nil "PRAGMA busy_timeout=~D" busy-timeout))
      (sqlite:execute-non-query db "PRAGMA synchronous=FULL"))
    db))

(defun pragma (db name) (sqlite:execute-single db (format nil "PRAGMA ~A" name)))

(defun outcome (function)
  "What FUNCTION returned, or the SQLite error it signalled."
  (handler-case (list :ok (funcall function))
    (sqlite:sqlite-error (condition)
      (list :error (sqlite:sqlite-error-code condition)
            (sqlite:sqlite-error-message condition)))))

(section "Library")
(defparameter *version* (let ((db (sqlite:connect ":memory:")))
                          (prog1 (sqlite:execute-single db "select sqlite_version()")
                            (sqlite:disconnect db))))
(observe "sqlite_version()" *version*)
(observe "library file" (cffi:foreign-library-pathname
                         (first (remove-if-not
                                 (lambda (library)
                                   (search "sqlite" (princ-to-string
                                                     (cffi:foreign-library-pathname library))))
                                 (cffi:list-foreign-libraries)))))
(observe "sqlite3_threadsafe()" (cffi:foreign-funcall "sqlite3_threadsafe" :int))
(defun version-supported? (version)
  "ADR 0005: 3.51.3 or newer, or 3.50.7 and later in 3.50, or 3.44.6 and later in 3.44."
  (destructuring-bind (major minor patch &rest more)
      (mapcar #'parse-integer (uiop:split-string version :separator "."))
    (declare (ignore more))
    (and (= major 3)
         (or (> minor 51) (and (= minor 51) (>= patch 3))
             (and (= minor 50) (>= patch 7))
             (and (= minor 44) (>= patch 6))))))
(verdict "sqlite: the loaded library has the WAL-reset fix that ADR 0005 requires"
         (if (version-supported? *version*) :confirmed :refuted)
         (format nil "version ~A" *version*))

(section "The four settings, on the connection that set them")
(defparameter *a* (sqlite:connect *path*))
(observe "PRAGMA journal_mode=WAL returns" (sqlite:execute-single *a* "PRAGMA journal_mode=WAL"))
(sqlite:execute-non-query *a* "PRAGMA foreign_keys=ON")
(sqlite:execute-non-query *a* "PRAGMA busy_timeout=5000")
(sqlite:execute-non-query *a* "PRAGMA synchronous=FULL")
(defparameter *settings*
  (mapcar (lambda (name) (list name (observe name (pragma *a* name))))
          '("journal_mode" "foreign_keys" "busy_timeout" "synchronous")))
(verdict "sqlite: journal_mode=WAL, foreign_keys=ON, busy_timeout=5000 and synchronous=FULL are set and read back"
         (if (equal *settings* '(("journal_mode" "wal") ("foreign_keys" 1)
                                 ("busy_timeout" 5000) ("synchronous" 2)))
             :confirmed :refuted))

(section "The same settings on a second connection that set nothing")
(defparameter *bare* (open-connection :configure? nil))
(defparameter *bare-settings*
  (mapcar (lambda (name) (list name (observe name (pragma *bare* name))))
          '("journal_mode" "foreign_keys" "busy_timeout" "synchronous")))
(sqlite:disconnect *bare*)
(verdict "sqlite: every connection must apply the settings itself"
         (if (equal (rest *bare-settings*) '(("foreign_keys" 0) ("busy_timeout" 0) ("synchronous" 2)))
             :confirmed :not-determined)
         "journal_mode is a property of the database file and persists; foreign_keys and busy_timeout are per connection and default to off and 0")

(section "Foreign keys are enforced")
(sqlite:execute-non-query *a* "create table parent (id integer primary key)")
(sqlite:execute-non-query *a* "create table child (id integer primary key, parent integer not null references parent(id))")
(sqlite:execute-non-query *a* "create table counter (n integer not null)")
(sqlite:execute-non-query *a* "insert into counter values (0)")
(defparameter *orphan*
  (observe "insert of a child with no parent"
           (handler-case (progn (sqlite:execute-non-query *a* "insert into child values (1, 99)") :ok)
             (sqlite:sqlite-constraint-error (condition)
               (list 'sqlite:sqlite-constraint-error (sqlite:sqlite-error-code condition)))
             (sqlite:sqlite-error (condition)
               (list 'sqlite:sqlite-error (sqlite:sqlite-error-code condition))))))
(verdict "sqlite: a foreign-key violation is a typed constraint error from cl-sqlite"
         (if (and (consp *orphan*) (eq (first *orphan*) 'sqlite:sqlite-constraint-error))
             :confirmed :refuted))

(section "BEGIN IMMEDIATE against a held write lock: the busy timeout")
(defun contend (busy-timeout &key release-after)
  "Connection A holds BEGIN IMMEDIATE. A second connection with BUSY-TIMEOUT
tries BEGIN IMMEDIATE. A commits after RELEASE-AFTER seconds, or only after
the attempt is over."
  (sqlite:execute-non-query *a* "BEGIN IMMEDIATE")
  (let* ((thread (spawn "contender"
                        (lambda ()
                          (let ((b (open-connection :busy-timeout busy-timeout)))
                            (multiple-value-bind (values seconds)
                                (timed (outcome (lambda ()
                                                  (sqlite:execute-non-query b "BEGIN IMMEDIATE")
                                                  (sqlite:execute-non-query b "COMMIT")
                                                  :began)))
                              (sqlite:disconnect b)
                              (list (first values) (/ (round seconds 0.01) 100.0)))))))
         (ignored (when release-after
                    (sleep release-after)
                    (sqlite:execute-non-query *a* "COMMIT")))
         (result (sb-thread:join-thread thread)))
    (declare (ignore ignored))
    (unless release-after (sqlite:execute-non-query *a* "COMMIT"))
    result))
(defparameter *busy-1000* (observe "busy_timeout 1000, lock never released (outcome, seconds)" (contend 1000)))
(defparameter *busy-0* (observe "busy_timeout 0, lock never released" (contend 0)))
(defparameter *busy-released* (observe "busy_timeout 5000, lock released after 0.5 s"
                                       (contend 5000 :release-after 0.5)))
(verdict "sqlite: BEGIN IMMEDIATE waits for a held write lock up to the busy timeout, then fails busy"
         (if (and (eq :error (first (first *busy-1000*))) (eq :busy (second (first *busy-1000*)))
                  (< 0.9 (second *busy-1000*) 1.6)
                  (< (second *busy-0*) 0.1)
                  (eq :ok (first (first *busy-released*))) (< 0.4 (second *busy-released*) 1.2))
             :confirmed :refuted)
         "and succeeds as soon as the holder commits")

(section "Why BEGIN IMMEDIATE: a deferred transaction that reads, then writes")
(defparameter *stale*
  (let ((b (open-connection :busy-timeout 2000)))
    (sqlite:execute-non-query b "BEGIN")
    (sqlite:execute-single b "select n from counter")
    ;; Another connection commits a write after B's snapshot was taken.
    (sqlite:execute-non-query *a* "update counter set n = n + 1")
    (multiple-value-bind (values seconds)
        (timed (outcome (lambda () (sqlite:execute-non-query b "update counter set n = n + 1"))))
      (sqlite:execute-non-query b "ROLLBACK")
      (sqlite:disconnect b)
      (list (first values) (/ (round seconds 0.01) 100.0)))))
(observe "the upgrade to a write (outcome, seconds; busy_timeout was 2000)" *stale*)
(verdict "sqlite: a read-to-write upgrade on a stale snapshot fails at once, whatever the busy timeout"
         (if (and (eq :error (first (first *stale*))) (< (second *stale*) 0.2)) :confirmed :refuted)
         (format nil "cl-sqlite reports code ~S; the extended code SQLITE_BUSY_SNAPSHOT is not surfaced"
                 (second (first *stale*))))

(section "One writer with an open write transaction, four readers")
(defparameter *readers*
  (progn
    (sqlite:execute-non-query *a* "BEGIN IMMEDIATE")
    (sqlite:execute-non-query *a* "update counter set n = 1000")
    (let ((threads
            (mapcar (lambda (index)
                      (spawn (format nil "reader ~D" index)
                             (lambda ()
                               (let ((r (open-connection)))
                                 (multiple-value-bind (values seconds)
                                     (timed (outcome (lambda ()
                                                       (sqlite:execute-single r "select n from counter"))))
                                   (sqlite:disconnect r)
                                   (list (first values) (/ (round seconds 0.01) 100.0)))))))
                    '(1 2 3 4))))
      (prog1 (mapcar #'sb-thread:join-thread threads)
        (sqlite:execute-non-query *a* "COMMIT")))))
(observe "each reader while the writer held its transaction (outcome, seconds)" *readers*)
(defparameter *after-commit*
  (let ((r (open-connection)))
    (prog1 (sqlite:execute-single r "select n from counter") (sqlite:disconnect r))))
(observe "a reader after the commit" *after-commit*)
(verdict "sqlite: readers are not blocked by a writer in WAL and see the last committed state"
         (if (and (every (lambda (reader) (and (equal (first reader) '(:ok 1)) (< (second reader) 0.5)))
                         *readers*)
                  (eql *after-commit* 1000))
             :confirmed :refuted))

(section "Files beside the database")
(observe "directory contents while a connection is open"
         (sort (mapcar #'file-namestring (uiop:directory-files *directory*)) #'string<))
(sqlite:disconnect *a*)
(observe "directory contents after the last connection closed"
         (sort (mapcar #'file-namestring (uiop:directory-files *directory*)) #'string<))

(finish)
