(in-package #:konbini.lib.sqlite.tests)

(define-condition test-abort (error) ())

(defun item-count (connection)
  (query-value connection "SELECT count(*) FROM items"))

(defun insert-item! (connection label)
  (execute! connection "INSERT INTO items (label) VALUES (?)" label))

(defmacro with-items-database ((path directory) &body body)
  `(let ((,path (make-database ,directory "tx.db" *items-schema*)))
     ,@body))

(defun clean? (connection)
  "True when CONNECTION is outside any transaction and holds no cursor."
  (and (not (connection-in-transaction? connection))
       (zerop (connection-busy-statement-count connection))
       (zerop (konbini.lib.sqlite::connection-transaction-depth connection))
       (null (konbini.lib.sqlite::connection-transaction-mode connection))))

(define-test a-write-transaction-commits-on-normal-return
  (with-temporary-directory (directory)
    (with-items-database (path directory)
      (with-connection (writer path :worker)
        (with-connection (reader path :worker)
          (is equal '(1 2 3)
              (multiple-value-list
               (with-write-transaction (writer)
                 (insert-item! writer "a")
                 (true (connection-in-transaction? writer))
                 (is = 0 (item-count reader) "uncommitted work is not visible")
                 (values 1 2 3))))
          (is = 1 (item-count reader))
          (true (clean? writer)))))))

(define-test a-read-transaction-returns-its-values-and-is-a-stable-snapshot
  (with-temporary-directory (directory)
    (with-items-database (path directory)
      (with-connection (writer path :worker)
        (with-connection (reader path :worker)
          (insert-item! writer "a")
          (is equal '(1 1 2)
              (with-read-transaction (reader)
                (let ((before (item-count reader)))
                  (insert-item! writer "b")
                  (list before (item-count reader) (item-count writer)))))
          (is = 2 (item-count reader))
          (true (clean? reader)))))))

(define-test a-read-transaction-refuses-a-write-before-it-is-stepped
  (with-temporary-directory (directory)
    (let ((path (make-database directory "rw.db" *items-schema*)))
      (with-connection (connection path :worker)
        (insert-item! connection "kept")
        (with-read-transaction (connection)
          (is = 1 (item-count connection) "a SELECT inside is fine")
          (dolist (sql '("INSERT INTO items (label) VALUES ('new')"
                         "UPDATE items SET qty = 5"
                         "DELETE FROM items"
                         "CREATE TABLE extra (x)"))
            (is eq :write-inside-read (reason-of (lambda () (execute! connection sql))) "~A" sql)
            (is eq :write-inside-read (reason-of (lambda () (query-rows connection sql)))))
          (is = 0 (connection-busy-statement-count connection))
          (with-read-transaction (connection)
            (is eq :write-inside-read
                (reason-of (lambda () (execute! connection "DELETE FROM items"))))
            (is = 1 (item-count connection)))
          (is = 1 (item-count connection)))
        (true (clean? connection))
        (is = 1 (item-count connection))
        (is equal '("kept") (mapcar #'first (query-rows connection "SELECT label FROM items")))
        (is equal '() (query-rows connection "SELECT name FROM sqlite_schema WHERE name = 'extra'"))
        (insert-item! connection "after")
        (is = 2 (item-count connection))))))

(define-test a-refused-write-in-a-read-transaction-releases-its-statement
  (with-temporary-directory (directory)
    (let ((path (make-database directory "rw2.db" *items-schema*)))
      (let ((connection (open-connection! path :worker)))
        (with-read-transaction (connection)
          (is eq :write-inside-read
              (reason-of (lambda () (execute! connection "INSERT INTO items (label) VALUES ('x')")))))
        (close-connection! connection)
        (false (connection-open? connection))
        (is equal '() (open-descriptors-of path))))))

;;; SQLite can end a transaction by itself.

(defparameter *conflict-schema*
  '("CREATE TABLE rb (id INTEGER PRIMARY KEY, v TEXT UNIQUE ON CONFLICT ROLLBACK)")
  "A table whose constraint violation rolls the whole transaction back.")

(defun insert-rb! (connection id v)
  (execute! connection "INSERT INTO rb (id, v) VALUES (?, ?)" id v))

(defun rb-count (connection)
  (query-value connection "SELECT count(*) FROM rb"))

(define-test a-statement-after-sqlite-ended-the-transaction-is-refused-and-nothing-survives
  (with-temporary-directory (directory)
    (let ((path (make-database directory "rb.db" *conflict-schema*)))
      (with-connection (connection path :worker)
        (is eq :transaction-ended
            (reason-of (lambda ()
                         (with-write-transaction (connection)
                           (insert-rb! connection 1 "a")
                           (handler-case (insert-rb! connection 2 "a")
                             (database-constraint-violation () nil))
                           (insert-rb! connection 101 "b")))))
        (is = 0 (rb-count connection))
        (true (clean? connection))
        (insert-rb! connection 5 "usable")
        (is = 1 (rb-count connection))))))

(define-test every-statement-function-and-nested-form-is-refused-after-sqlite-ended-the-transaction
  (with-temporary-directory (directory)
    (let ((path (make-database directory "rb2.db" *conflict-schema*))
          (reasons '()))
      (with-connection (connection path :worker)
        (is eq :transaction-ended
            (reason-of (lambda ()
                         (with-write-transaction (connection)
                           (insert-rb! connection 1 "a")
                           (handler-case (insert-rb! connection 2 "a")
                             (database-constraint-violation () nil))
                           (setf reasons
                                 (list (reason-of (lambda () (execute! connection "SELECT 1")))
                                       (reason-of (lambda () (query-rows connection "SELECT 1")))
                                       (reason-of (lambda () (query-value connection "SELECT 1")))
                                       (reason-of (lambda ()
                                                    (with-write-transaction (connection)
                                                      (insert-rb! connection 9 "z"))))
                                       (reason-of (lambda ()
                                                    (with-read-transaction (connection) nil)))))))))
        (is equal '(:transaction-ended :transaction-ended :transaction-ended
                    :transaction-ended :transaction-ended)
            reasons)
        (is = 0 (rb-count connection))
        (true (clean? connection))))))

(define-test a-form-whose-transaction-sqlite-ended-signals-at-its-end
  (with-temporary-directory (directory)
    (let ((path (make-database directory "rb3.db" *conflict-schema*)))
      (with-connection (connection path :worker)
        (is eq :transaction-ended
            (reason-of (lambda ()
                         (with-write-transaction (connection)
                           (insert-rb! connection 1 "a")
                           (handler-case (insert-rb! connection 2 "a")
                             (database-constraint-violation () nil))))))
        (is = 0 (rb-count connection))
        (true (clean? connection))
        (is eq :transaction-ended
            (reason-of (lambda ()
                         (with-read-transaction (connection)
                           (raw-execute connection "COMMIT")))))
        (true (clean? connection))))))

(define-test the-same-holds-inside-a-savepoint
  (with-temporary-directory (directory)
    (let ((path (make-database directory "rb4.db" *conflict-schema*)))
      (with-connection (connection path :worker)
        (is eq :transaction-ended
            (reason-of (lambda ()
                         (with-write-transaction (connection)
                           (insert-rb! connection 1 "a")
                           (with-write-transaction (connection)
                             (insert-rb! connection 2 "b")
                             (handler-case (insert-rb! connection 3 "a")
                               (database-constraint-violation () nil))
                             (insert-rb! connection 101 "c"))))))
        (is = 0 (rb-count connection))
        (true (clean? connection))
        (is eq :transaction-ended
            (reason-of (lambda ()
                         (with-write-transaction (connection)
                           (insert-rb! connection 1 "a")
                           (with-write-transaction (connection)
                             (handler-case (insert-rb! connection 3 "a")
                               (database-constraint-violation () nil)))))))
        (is = 0 (rb-count connection))
        (true (clean? connection))))))

(define-test a-transaction-that-sqlite-did-not-end-is-not-disturbed
  (with-temporary-directory (directory)
    (let ((path (make-database directory "rb5.db" *conflict-schema*)))
      (with-connection (connection path :worker)
        (with-write-transaction (connection)
          (insert-rb! connection 1 "a")
          (with-write-transaction (connection)
            (insert-rb! connection 2 "b")))
        (is = 2 (rb-count connection))
        (true (clean? connection))))))

(defmacro rollback-case (name (connection path) exit-form)
  `(define-test ,name
     (with-temporary-directory (directory)
       (with-items-database (,path directory)
         (with-connection (,connection ,path :worker)
           (insert-item! ,connection "kept")
           ,exit-form
           (is = 1 (item-count ,connection))
           (true (clean? ,connection))
           (with-connection (other ,path :worker)
             (is = 1 (item-count other))
             (insert-item! other "writable"))
           (insert-item! ,connection "again"))))))

(rollback-case a-write-transaction-rolls-back-on-a-condition (connection path)
  (fail (with-write-transaction (connection)
          (insert-item! connection "lost")
          (error 'test-abort))
        'test-abort))

(rollback-case a-write-transaction-rolls-back-on-return-from (connection path)
  (block exit
    (with-write-transaction (connection)
      (insert-item! connection "lost")
      (return-from exit :early))))

(rollback-case a-write-transaction-rolls-back-on-throw (connection path)
  (catch 'out
    (with-write-transaction (connection)
      (insert-item! connection "lost")
      (throw 'out :thrown))))

(rollback-case a-write-transaction-rolls-back-on-a-failing-statement (connection path)
  (fail (with-write-transaction (connection)
          (insert-item! connection "lost")
          (insert-item! connection "kept"))
        'database-constraint-violation))

(rollback-case a-read-transaction-leaves-clean-on-a-condition (connection path)
  (fail (with-read-transaction (connection)
          (item-count connection)
          (error 'test-abort))
        'test-abort))

(rollback-case a-read-transaction-leaves-clean-on-return-from (connection path)
  (block exit
    (with-read-transaction (connection)
      (return-from exit :early))))

(define-test a-nested-write-is-a-savepoint-whose-rollback-keeps-the-outer-work
  (with-temporary-directory (directory)
    (with-items-database (path directory)
      (with-connection (connection path :worker)
        (with-connection (other path :worker)
          (with-write-transaction (connection)
            (insert-item! connection "outer")
            (handler-case
                (with-write-transaction (connection)
                  (insert-item! connection "inner")
                  (is = 2 (item-count connection))
                  (error 'test-abort))
              (test-abort () nil))
            (is = 1 (item-count connection))
            (true (connection-in-transaction? connection))
            (is = 1 (konbini.lib.sqlite::connection-transaction-depth connection))
            (insert-item! connection "outer-two")
            (is = 0 (item-count other)))
          (is = 2 (item-count other))
          (is equal '("outer" "outer-two")
              (mapcar #'first (query-rows other "SELECT label FROM items ORDER BY id")))
          (true (clean? connection)))))))

(define-test a-nested-write-that-succeeds-goes-with-the-outer-transaction
  (with-temporary-directory (directory)
    (with-items-database (path directory)
      (with-connection (connection path :worker)
        (fail (with-write-transaction (connection)
                (with-write-transaction (connection)
                  (with-write-transaction (connection)
                    (insert-item! connection "deep")
                    (is = 3 (konbini.lib.sqlite::connection-transaction-depth connection)))
                  (insert-item! connection "inner"))
                (is = 2 (item-count connection))
                (error 'test-abort))
              'test-abort)
        (is = 0 (item-count connection))
        (true (clean? connection))))))

(define-test a-savepoint-is-released-so-the-name-is-free-again
  (with-temporary-directory (directory)
    (with-items-database (path directory)
      (with-connection (connection path :worker)
        (with-write-transaction (connection)
          (dotimes (i 3)
            (with-write-transaction (connection)
              (insert-item! connection (format nil "n~D" i))))
          (with-read-transaction (connection)
            (is = 3 (item-count connection)))
          (is = 1 (konbini.lib.sqlite::connection-transaction-depth connection)))
        (is = 3 (item-count connection))
        (true (clean? connection))))))

(define-test a-read-inside-a-write-is-a-savepoint
  (with-temporary-directory (directory)
    (with-items-database (path directory)
      (with-connection (connection path :worker)
        (with-write-transaction (connection)
          (insert-item! connection "w")
          (is = 1 (with-read-transaction (connection) (item-count connection)))
          (is eq :write (konbini.lib.sqlite::connection-transaction-mode connection))
          (with-write-transaction (connection) (insert-item! connection "w2")))
        (is = 2 (item-count connection))))))

(define-test a-write-inside-a-read-is-misuse-and-is-not-called
  (with-temporary-directory (directory)
    (with-items-database (path directory)
      (with-connection (connection path :worker)
        (let ((called? nil))
          (with-read-transaction (connection)
            (is eq :write-inside-read
                (reason-of (lambda ()
                             (with-write-transaction (connection)
                               (setf called? t)
                               (insert-item! connection "no")))))
            ;; the read transaction is still usable
            (is = 0 (item-count connection))
            (true (connection-in-transaction? connection))
            (with-read-transaction (connection)
              (is eq :write-inside-read
                  (reason-of (lambda () (with-write-transaction (connection) (setf called? t)))))))
          (false called?)
          (true (clean? connection))
          (is = 0 (item-count connection)))))))

(define-test begin-through-execute-is-refused-in-and-out-of-a-transaction
  (with-temporary-directory (directory)
    (with-items-database (path directory)
      (with-connection (connection path :worker)
        (is eq :transaction-statement (reason-of (lambda () (execute! connection "BEGIN"))))
        (false (connection-in-transaction? connection))
        (with-write-transaction (connection)
          (dolist (sql '("BEGIN" "COMMIT" "ROLLBACK" "SAVEPOINT x" "RELEASE x" "END"))
            (is eq :transaction-statement (reason-of (lambda () (execute! connection sql))) sql))
          (true (connection-in-transaction? connection))
          (insert-item! connection "still-here"))
        (is = 1 (item-count connection))
        (true (clean? connection))))))

(define-test a-transaction-form-on-a-closed-connection-is-misuse
  (with-temporary-directory (directory)
    (with-items-database (path directory)
      (let ((connection (open-connection! path :worker))
            (called? nil))
        (close-connection! connection)
        (is eq :closed (reason-of (lambda () (with-write-transaction (connection) (setf called? t)))))
        (is eq :closed (reason-of (lambda () (with-read-transaction (connection) (setf called? t)))))
        (false called?)))))

(define-test a-commit-that-fails-is-rolled-back-and-signalled
  (with-temporary-directory (directory)
    (let ((path (make-database
                 directory "deferred.db"
                 '("CREATE TABLE parent (id INTEGER PRIMARY KEY)"
                   "CREATE TABLE child (id INTEGER PRIMARY KEY, parent_id INTEGER REFERENCES parent (id) DEFERRABLE INITIALLY DEFERRED)"))))
      (with-connection (connection path :worker)
        (fail (with-write-transaction (connection)
                (execute! connection "INSERT INTO child (parent_id) VALUES (42)"))
              'database-constraint-violation)
        (true (clean? connection))
        (is = 0 (query-value connection "SELECT count(*) FROM child"))
        (execute! connection "INSERT INTO parent (id) VALUES (1)")))))

(define-test the-transaction-forms-take-a-function-too
  (with-temporary-directory (directory)
    (with-items-database (path directory)
      (with-connection (connection path :worker)
        (is equal '(:a)
            (multiple-value-list
             (call-with-write-transaction connection (lambda () (insert-item! connection "x") :a))))
        (is equal '(1 t)
            (multiple-value-list
             (call-with-read-transaction connection (lambda () (item-count connection)))))))))

(define-test a-condition-in-a-nested-read-inside-a-read-rolls-back-only-the-savepoint
  (with-temporary-directory (directory)
    (with-items-database (path directory)
      (with-connection (connection path :worker)
        (with-read-transaction (connection)
          (handler-case (with-read-transaction (connection) (error 'test-abort))
            (test-abort () nil))
          (is = 1 (konbini.lib.sqlite::connection-transaction-depth connection))
          (true (connection-in-transaction? connection)))
        (true (clean? connection))))))

(define-test a-savepoint-is-gone-once-its-form-has-ended
  (with-temporary-directory (directory)
    (with-items-database (path directory)
      (with-connection (connection path :worker)
        (with-write-transaction (connection)
          ;; after a success, the savepoint was released: RELEASE finds none
          (with-write-transaction (connection) (insert-item! connection "a"))
          (fail (raw-execute connection "RELEASE konbini_sp_2") 'sqlite:sqlite-error)
          ;; after a failure it was rolled back to and released too
          (handler-case (with-write-transaction (connection)
                          (insert-item! connection "b")
                          (error 'test-abort))
            (test-abort () nil))
          (fail (raw-execute connection "RELEASE konbini_sp_2") 'sqlite:sqlite-error)
          (is = 1 (item-count connection)))))))

(define-test a-write-transaction-never-reads-a-snapshot-another-writer-can-outdate
  ;; With BEGIN IMMEDIATE the other writer waits for this one; with a
  ;; deferred BEGIN it would commit between the read and the write, and the
  ;; write would fail with a stale snapshot.
  (with-temporary-directory (directory)
    (with-items-database (path directory)
      (with-connection (mine path :worker)
        (with-connection (other path :worker)
          (let ((other-thread nil))
            (with-write-transaction (mine)
              (let ((before (item-count mine)))
                (setf other-thread
                      (spawn (lambda ()
                               (with-write-transaction (other)
                                 (insert-item! other "other")))))
                (true (wait-until (lambda () (konbini.lib.sqlite::connection-user other))))
                (sleep 0.2)
                (insert-item! mine "mine")
                (is = 0 before)))
            (is equal '(:ok nil) (let ((result (finish other-thread)))
                                   (list (first result) (second result))))
            (is = 2 (item-count mine))))))))

(define-test a-leading-semicolon-cannot-commit-a-transaction-early
  (with-temporary-directory (directory)
    (with-items-database (path directory)
      (with-connection (connection path :worker)
        (handler-case
            (with-write-transaction (connection)
              (insert-item! connection "200")
              (is eq :transaction-statement
                  (reason-of (lambda () (execute! connection ";COMMIT"))))
              (insert-item! connection "201")
              (error 'test-abort))
          (test-abort () nil))
        (is = 0 (item-count connection))
        (true (clean? connection))))))

(define-test only-the-inside-of-a-write-transaction-is-one
  (with-temporary-directory (directory)
    (with-items-database (path directory)
      (let ((connection (open-connection! path :worker)))
        (flet ((write? () (connection-in-write-transaction? connection)))
          (false (write?))
          (with-read-transaction (connection) (false (write?)))
          (with-write-transaction (connection)
            (true (write?))
            (with-read-transaction (connection) (true (write?)))
            (with-write-transaction (connection) (true (write?)))
            (true (write?)))
          (false (write?))
          ;; SQLite ended it by itself: a statement now would commit alone
          (condition-of
           (lambda ()
             (with-write-transaction (connection)
               (raw-execute connection "ROLLBACK")
               (false (write?)))))
          (false (write?))
          (close-connection! connection)
          (is eq :closed (reason-of #'write?))))))
  (fail (connection-in-write-transaction? nil) type-error))

;;; The write-ahead log, emptied

(defun log-octets-of (path)
  "The length of the -wal of the database at PATH, 0 when there is none."
  (let ((log (concatenate 'string path "-wal")))
    (if (probe-file log)
        (with-open-file (stream log :element-type '(unsigned-byte 8)) (file-length stream))
        0)))

(define-test truncate-log-empties-the-log
  ;; FL-APP-26. WATCHED: PASSIVE in the place of TRUNCATE
  (with-temporary-directory (directory)
    (let ((path (filled-items-database directory :rows 5)))
      (with-connection (connection path :worker)
        (execute! connection "DELETE FROM items")
        (true (plusp (log-octets-of path)))
        (is eq :truncated (truncate-log! connection))
        (is = 0 (log-octets-of path))
        ;; and an empty one stays so
        (is eq :truncated (truncate-log! connection))))))

(define-test a-reader-in-a-transaction-leaves-the-log-busy-and-nothing-lost
  ;; It waits as long as the connection's busy timeout. WATCHED: :BUSY signalled
  (with-temporary-directory (directory)
    (let ((path (filled-items-database directory :rows 5)))
      (with-connection (connection path :worker)
        (with-connection (reader path :worker)
          (with-read-transaction (reader)
            (is = 5 (query-value reader "SELECT count(*) FROM items"))
            (execute! connection "DELETE FROM items WHERE id = 1")
            (is eq :busy (truncate-log! connection))
            (true (plusp (log-octets-of path)))
            (is = 5 (query-value reader "SELECT count(*) FROM items"))))
        (is = 4 (query-value connection "SELECT count(*) FROM items"))
        (is eq :truncated (truncate-log! connection))
        (is = 0 (log-octets-of path))
        (is = 4 (query-value connection "SELECT count(*) FROM items"))))))

(define-test truncate-log-is-refused-in-a-transaction-and-to-what-does-not-write
  ;; WATCHED: no look at the transaction; no look at the role
  (with-temporary-directory (directory)
    (let ((path (filled-items-database directory :rows 1)))
      (with-connection (connection path :worker)
        (with-write-transaction (connection)
          (is eq :in-transaction (reason-of (lambda () (truncate-log! connection)))))
        (with-read-transaction (connection)
          (is eq :in-transaction (reason-of (lambda () (truncate-log! connection))))))
      (dolist (role '(:verifier :backup :probe))
        (with-connection (connection path role)
          (is eq :role (reason-of (lambda () (truncate-log! connection))) "~A" role))))))
