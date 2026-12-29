(in-package #:konbini.app.tests)

;;;; The process edge of configuration (ADR 0009): the environment reader and
;;;; the secret resolver.

;;; Helpers

(defun call-with-environment-directory (function)
  "Call FUNCTION with the native namestring, ending in a slash, of a fresh
temporary directory, and remove the directory afterwards."
  (let ((directory (ensure-directories-exist
                    (uiop:ensure-directory-pathname
                     (merge-pathnames (format nil "konbini-environment-~36R-~36R/"
                                              (get-universal-time)
                                              (random (expt 36 8) (make-random-state t)))
                                      (uiop:temporary-directory))))))
    (unwind-protect (funcall function (sb-ext:native-namestring (truename directory)))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

(defun write-octets! (path octets)
  "Write the list or vector OCTETS to the file at the native namestring PATH."
  (with-open-file (stream (sb-ext:parse-native-namestring path)
                          :direction :output :if-exists :supersede
                          :element-type '(unsigned-byte 8))
    (write-sequence (coerce octets '(vector (unsigned-byte 8))) stream)))

(defun write-text! (path text)
  "Write TEXT to the file at PATH as UTF-8."
  (write-octets! path (sb-ext:string-to-octets text :external-format :utf-8)))

(defun file-reference (path)
  (konbini.lib.config:parse-secret-reference (concatenate 'string "file:" path)))

(defun env-reference (name)
  (konbini.lib.config:parse-secret-reference (concatenate 'string "env:" name)))

(defun secret-in-file (content)
  "What the file resolver answers for a file holding the string CONTENT."
  (call-with-environment-directory
   (lambda (directory)
     (let ((path (concatenate 'string directory "secret")))
       (write-text! path content)
       (funcall (make-secret-resolver) (file-reference path))))))

(defun env-counting-source (entries)
  "A source of ENTRIES and a function of no arguments for the number of calls."
  (let ((calls 0))
    (values (lambda () (incf calls) entries)
            (lambda () calls))))

;;; environment-pairs

(define-test environment-pairs-splits-at-the-first-equals-sign
  (is equal '(("A" . "b=c")) (environment-pairs '("A=b=c")))
  (is equal '(("A" . "=")) (environment-pairs '("A==")))
  (is equal '(("A" . "b")) (environment-pairs '("A=b"))))

(define-test environment-pairs-gives-an-empty-value
  (is equal '(("A" . "")) (environment-pairs '("A="))))

(define-test environment-pairs-leaves-out-entries-without-a-name-or-an-equals-sign
  (is equal '() (environment-pairs '("=x")))
  (is equal '() (environment-pairs '("novalue")))
  (is equal '() (environment-pairs '("")))
  (is equal '(("B" . "2")) (environment-pairs '("=x" "novalue" "B=2" ""))))

(define-test environment-pairs-keeps-duplicates-and-order
  (is equal '(("B" . "1") ("A" . "2") ("B" . "3"))
      (environment-pairs '("B=1" "A=2" "B=3"))))

(define-test environment-pairs-of-nothing-is-nothing
  (is eq nil (environment-pairs '())))

(define-test environment-pairs-shares-no-structure-with-the-input
  (let* ((entries (list (copy-seq "A=b") (copy-seq "C=d")))
         (pairs (environment-pairs entries)))
    (dolist (pair pairs)
      (dolist (entry entries)
        (false (eq (car pair) entry))
        (false (eq (cdr pair) entry))))
    ;; Changing the result leaves the input as it was.
    (setf (char (car (first pairs)) 0) #\Z
          (char (cdr (first pairs)) 0) #\Z)
    (is equal '("A=b" "C=d") entries)
    (false (eq pairs (environment-pairs entries)))
    (false (eq (cdr (first pairs)) (cdr (first (environment-pairs entries)))))))

(define-test environment-pairs-refuses-what-is-not-a-list-of-strings
  (fail (environment-pairs "A=b") 'type-error)
  (fail (environment-pairs '("A=b" 3)) 'type-error)
  (fail (environment-pairs '(nil)) 'type-error)
  (fail (environment-pairs '("A=b" . "C=d")) 'type-error))

;;; konbini-variables

(define-test konbini-variables-keeps-names-that-begin-konbini-underscore
  (is equal '(("KONBINI_A" . "1") ("KONBINI_" . "2"))
      (konbini-variables '(("PATH" . "/bin") ("KONBINI_A" . "1") ("HOME" . "/") ("KONBINI_" . "2")))))

(define-test konbini-variables-does-not-pass-a-name-that-merely-contains-konbini
  (is eq nil (konbini-variables '(("XKONBINI_A" . "1") ("MY_KONBINI_A" . "1") ("KONBINI" . "1")
                                  ("konbini_a" . "1") ("KONBINIA" . "1")))))

(define-test konbini-variables-keeps-duplicates-in-order-and-is-fresh
  (let* ((pairs (list (cons "KONBINI_A" "1") (cons "KONBINI_A" "2")))
         (result (konbini-variables pairs)))
    (is equal '(("KONBINI_A" . "1") ("KONBINI_A" . "2")) result)
    (false (eq pairs result))
    (is equal '(("KONBINI_A" . "1") ("KONBINI_A" . "2")) pairs)))

(define-test konbini-variables-refuses-what-is-not-a-list
  (fail (konbini-variables "KONBINI_A") 'type-error))

;;; make-environment-reader

(define-test environment-reader-answers-the-konbini-variables-of-its-source
  (let ((reader (make-environment-reader
                 (constantly '("PATH=/bin" "KONBINI_A=x=y" "KONBINI_B=" "XKONBINI_C=1" "junk")))))
    (is equal '(("KONBINI_A" . "x=y") ("KONBINI_B" . "")) (funcall reader))))

(define-test environment-reader-calls-its-source-on-every-call-and-not-when-made
  (multiple-value-bind (source calls) (env-counting-source '("KONBINI_A=1"))
    (let ((reader (make-environment-reader source)))
      (is = 0 (funcall calls))
      (funcall reader)
      (is = 1 (funcall calls))
      (funcall reader)
      (funcall reader)
      (is = 3 (funcall calls)))))

(define-test environment-reader-sees-a-source-that-changes
  (let* ((entries '("KONBINI_A=1"))
         (reader (make-environment-reader (lambda () entries))))
    (is equal '(("KONBINI_A" . "1")) (funcall reader))
    (setf entries '("KONBINI_A=2"))
    (is equal '(("KONBINI_A" . "2")) (funcall reader))))

(define-test environment-reader-returns-a-fresh-result-each-time
  (let ((reader (make-environment-reader (constantly '("KONBINI_A=1")))))
    (false (eq (funcall reader) (funcall reader)))
    (false (eq (cdr (first (funcall reader))) (cdr (first (funcall reader)))))))

(define-test environment-reader-of-the-process-environment-is-konbini-only
  (let ((variables (funcall (make-environment-reader))))
    (dolist (pair variables)
      (true (eql 0 (search "KONBINI_" (car pair)))))
    (is eq nil (find "PATH" variables :key #'car :test #'string=))))

(define-test environment-reader-refuses-a-source-that-is-not-a-function
  (fail (make-environment-reader "x") 'type-error))

;;; The env: resolver

(define-test env-resolver-reads-names-that-do-not-begin-konbini
  (let ((resolver (make-secret-resolver (constantly '("API_KEY=s3cret" "KONBINI_X=y")))))
    (is equal "s3cret" (funcall resolver (env-reference "API_KEY")))
    (is equal "y" (funcall resolver (env-reference "KONBINI_X")))))

(define-test env-resolver-takes-the-first-of-two-entries
  (let ((resolver (make-secret-resolver (constantly '("T=first" "T=second")))))
    (is equal "first" (funcall resolver (env-reference "T")))))

(define-test env-resolver-answers-nil-for-a-missing-name
  (let ((resolver (make-secret-resolver (constantly '("T=1" "NOVALUE" "=x")))))
    (is eq nil (funcall resolver (env-reference "ABSENT")))
    (is eq nil (funcall resolver (env-reference "NOVALUE")))
    (is eq nil (funcall resolver (env-reference "TT")))))

(define-test env-resolver-keeps-the-whole-value
  (let ((resolver (make-secret-resolver (constantly '("T=a=b " "E=")))))
    (is equal "a=b " (funcall resolver (env-reference "T")))
    (is equal "" (funcall resolver (env-reference "E")))))

(define-test env-resolver-calls-its-source-when-resolving-and-not-when-made
  (multiple-value-bind (source calls) (env-counting-source '("T=1"))
    (let ((resolver (make-secret-resolver source)))
      (is = 0 (funcall calls))
      (funcall resolver (env-reference "T"))
      (is = 1 (funcall calls))
      (funcall resolver (env-reference "T"))
      (is = 2 (funcall calls)))))

;;; The file: resolver

(define-test file-resolver-removes-one-trailing-newline
  (is equal "s3cret" (secret-in-file (format nil "s3cret~%"))))

(define-test file-resolver-removes-only-one-of-two-trailing-newlines
  (is equal (format nil "s3cret~%") (secret-in-file (format nil "s3cret~%~%"))))

(define-test file-resolver-keeps-content-without-a-trailing-newline
  (is equal "s3cret" (secret-in-file "s3cret")))

(define-test file-resolver-removes-the-line-feed-of-a-crlf-and-not-the-return
  (is equal (format nil "s3cret~C" #\Return)
      (secret-in-file (format nil "s3cret~C~C" #\Return #\Linefeed))))

(define-test file-resolver-keeps-other-whitespace
  (is equal "  s3cret" (secret-in-file (format nil "  s3cret~%")))
  (is equal (format nil "s3cret  ~C" #\Tab) (secret-in-file (format nil "s3cret  ~C~%" #\Tab)))
  (is equal "s3cret " (secret-in-file "s3cret ")))

(define-test file-resolver-keeps-an-inner-newline
  (is equal (format nil "a~%b") (secret-in-file (format nil "a~%b~%"))))

(define-test file-resolver-answers-an-empty-string-for-an-empty-file
  (is equal "" (secret-in-file "")))

(define-test file-resolver-answers-an-empty-string-for-a-file-of-one-newline
  (is equal "" (secret-in-file (string #\Newline))))

(define-test file-resolver-answers-a-fresh-string-each-time
  (call-with-environment-directory
   (lambda (directory)
     (let ((path (concatenate 'string directory "secret"))
           (resolver (make-secret-resolver)))
       (write-text! path "abc")
       (false (eq (funcall resolver (file-reference path))
                  (funcall resolver (file-reference path))))))))

(define-test file-resolver-reads-non-ascii-utf-8
  (let ((text (format nil "pässwörd-~C-~C" (code-char #x65E5) (code-char #x1F600))))
    (is equal text (secret-in-file (format nil "~A~%" text)))))

(define-test file-resolver-answers-nil-for-invalid-utf-8
  (call-with-environment-directory
   (lambda (directory)
     (let ((path (concatenate 'string directory "bad")))
       (write-octets! path '(#x61 #xFF #xFE #x62))
       (is eq nil (funcall (make-secret-resolver) (file-reference path)))
       (write-octets! path '(#x61 #xC3))
       (is eq nil (funcall (make-secret-resolver) (file-reference path)))))))

(define-test file-resolver-answers-nil-for-a-missing-file
  (call-with-environment-directory
   (lambda (directory)
     (is eq nil (funcall (make-secret-resolver)
                         (file-reference (concatenate 'string directory "absent")))))))

(define-test file-resolver-answers-nil-for-a-directory
  (call-with-environment-directory
   (lambda (directory)
     (let ((sub (concatenate 'string directory "sub")))
       (ensure-directories-exist (concatenate 'string sub "/"))
       (is eq nil (funcall (make-secret-resolver) (file-reference sub)))
       (is eq nil (funcall (make-secret-resolver)
                           (file-reference (string-right-trim "/" directory))))))))

(define-test file-resolver-answers-nil-for-an-unreadable-file
  (call-with-environment-directory
   (lambda (directory)
     (let ((path (concatenate 'string directory "locked")))
       (write-text! path "s3cret")
       (uiop:run-program (list "chmod" "000" path))
       (if (ignore-errors (with-open-file (stream (sb-ext:parse-native-namestring path)) stream t))
           ;; The container lets this process read a mode 000 file (it is
           ;; root), so there is no unreadable file to make.
           (true t)
           (is eq nil (funcall (make-secret-resolver) (file-reference path))))
       (uiop:run-program (list "chmod" "600" path))))))

(define-test file-resolver-takes-wildcard-characters-and-backslashes-literally
  (call-with-environment-directory
   (lambda (directory)
     (dolist (name '("a*b" "a?b" "a[1]b" "a\\b" "*" "[ab]" "a\\*b"))
       (let ((path (concatenate 'string directory name)))
         (write-text! path (concatenate 'string "content-of-" name (string #\Newline)))
         (is equal (concatenate 'string "content-of-" name)
             (funcall (make-secret-resolver) (file-reference path))))))))

(define-test file-resolver-does-not-read-a-file-a-wildcard-would-match
  (call-with-environment-directory
   (lambda (directory)
     (write-text! (concatenate 'string directory "aXb") "other")
     (is eq nil (funcall (make-secret-resolver)
                         (file-reference (concatenate 'string directory "a*b")))))))

(define-test file-resolver-never-calls-its-source
  (multiple-value-bind (source calls) (env-counting-source '("T=1"))
    (call-with-environment-directory
     (lambda (directory)
       (let ((path (concatenate 'string directory "secret")))
         (write-text! path "s")
         (funcall (make-secret-resolver source) (file-reference path))
         (is = 0 (funcall calls)))))))

(define-test secret-resolver-refuses-a-source-that-is-not-a-function
  (fail (make-secret-resolver 3) 'type-error))

;;; End to end through ASSEMBLE-CONFIGURATION

(define-test a-secret-reference-is-resolved-through-the-edge-and-never-reported
  (call-with-environment-directory
   (lambda (directory)
     (let* ((path (concatenate 'string directory "token"))
            (secret "hunter2-not-for-reports")
            (declarations
              (list (konbini.lib.config:make-declaration
                     "edge.token" :owner "edge" :type :secret-reference
                     :applicable? (constantly t))
                    (konbini.lib.config:make-declaration
                     "edge.other" :owner "edge" :type :secret-reference
                     :applicable? (constantly t))))
            (entries (list "PATH=/bin"
                           (concatenate 'string "KONBINI_EDGE_TOKEN=file:" path)
                           "KONBINI_EDGE_OTHER=env:EDGE_SECRET"
                           "EDGE_SECRET=from-the-environment"))
            (source (lambda () entries)))
       (write-text! path (format nil "~A~%" secret))
       (let* ((config (konbini.lib.config:assemble-configuration
                       declarations
                       :reader (make-environment-reader source)
                       :resolver (make-secret-resolver source)))
              (report (konbini.lib.config:effective-config-report config))
              (printed (with-output-to-string (stream)
                         (print config stream)
                         (dolist (row report)
                           (format stream "~S ~S ~S~%" (konbini.lib.config:report-row-key row)
                                   (konbini.lib.config:report-row-origin row)
                                   (konbini.lib.config:report-row-value row))))))
         (is equal secret (konbini.lib.config:reveal-secret
                           (konbini.lib.config:config-value config "edge.token")))
         (is equal "from-the-environment"
             (konbini.lib.config:reveal-secret
              (konbini.lib.config:config-value config "edge.other")))
         (is = 2 (length report))
         (false (search secret printed))
         (false (search "from-the-environment" printed))
         (false (search path printed))
         (true (search "<redacted>" (string-downcase printed))))))))

;;; A file: reference to something that is not a regular file (Phase 1
;;; plan, notes from WP10: a FIFO would block the configuration before any
;;; deadline).

(define-test file-resolver-answers-nil-for-a-fifo-without-waiting-for-a-writer
  (call-with-environment-directory
   (lambda (directory)
     (let ((path (concatenate 'string directory "fifo"))
           (resolver (make-secret-resolver (constantly '()))))
       (is = 0 (sb-alien:alien-funcall
                (sb-alien:extern-alien "mkfifo" (function sb-alien:int sb-alien:c-string
                                                          sb-alien:unsigned-int))
                path #o600))
       (let ((thread (sb-thread:make-thread
                      (lambda () (funcall resolver (file-reference path))))))
         (is eq nil (sb-thread:join-thread thread :default :blocked :timeout 5))
         ;; A reader that did block is let go, so the test leaves no thread.
         (when (sb-thread:thread-alive-p thread)
           (with-open-file (stream (sb-ext:parse-native-namestring path)
                                   :direction :output :if-exists :append)
             (write-line "x" stream))
           (sb-thread:join-thread thread :default nil :timeout 5)))))))

(define-test file-resolver-reads-a-regular-file-through-a-symbolic-link
  ;; a mounted secret is a symbolic link as a rule
  (call-with-environment-directory
   (lambda (directory)
     (let ((target (concatenate 'string directory "target"))
           (link (concatenate 'string directory "link")))
       (write-text! target (format nil "s3cret~%"))
       (is = 0 (sb-alien:alien-funcall
                (sb-alien:extern-alien "symlink" (function sb-alien:int sb-alien:c-string
                                                           sb-alien:c-string))
                target link))
       (is equal "s3cret" (funcall (make-secret-resolver (constantly '()))
                                   (file-reference link)))))))

(define-test file-resolver-answers-nil-for-a-device
  ;; readable, empty, and not a regular file
  (is eq nil (funcall (make-secret-resolver (constantly '())) (file-reference "/dev/null"))))

;;; The size limit of a secret (decision 11; CD-43). Helpers ENV-.

(defclass env-counting-stream (sb-gray:fundamental-binary-input-stream)
  ((size :initarg :size :reader env-stream-size)
   (consumed :initform 0 :accessor env-stream-consumed))
  (:documentation "A stream of SIZE octets of #\\a that counts what is read."))

(defmethod stream-element-type ((stream env-counting-stream))
  '(unsigned-byte 8))

(defmethod sb-gray:stream-read-byte ((stream env-counting-stream))
  (if (< (env-stream-consumed stream) (env-stream-size stream))
      (progn (incf (env-stream-consumed stream)) 97)
      :eof))

(defun env-refusal (thunk)
  "The SECRET-OVER-LIMIT that THUNK signals, or what it answers."
  (handler-case (funcall thunk)
    (konbini.lib.config:secret-over-limit (condition) condition)))

(define-test file-resolver-refuses-a-file-one-octet-over-its-limit
  (let ((refusal (env-refusal (lambda ()
                                (secret-in-file (make-string 4097 :initial-element #\a))))))
    (of-type konbini.lib.config:secret-over-limit refusal)
    (when (typep refusal 'konbini.lib.config:secret-over-limit)
      (is = 4096 (konbini.lib.config:secret-over-limit-limit refusal))
      (false (search "aaaa" (princ-to-string refusal))))))

(define-test file-resolver-reads-a-file-of-exactly-its-limit
  (is = 4096 (length (secret-in-file (make-string 4096 :initial-element #\a)))))

(define-test file-resolver-counts-octets-and-the-trailing-newline
  ;; 4096 characters of two octets each is over the limit
  (of-type konbini.lib.config:secret-over-limit
           (env-refusal (lambda () (secret-in-file (make-string 4096 :initial-element #\ä)))))
  (of-type konbini.lib.config:secret-over-limit
           (env-refusal (lambda () (secret-in-file (format nil "~A~%" (make-string 4096 :initial-element #\a)))))))

(define-test file-resolver-does-not-read-a-huge-file-whole
  (let* ((stream (make-instance 'env-counting-stream :size 1000000))
         (resolver (make-secret-resolver (constantly '())
                                         :open-file (lambda (path function)
                                                      (declare (ignore path))
                                                      (funcall function stream)))))
    (of-type konbini.lib.config:secret-over-limit
             (env-refusal (lambda () (funcall resolver (file-reference "/nowhere/secret")))))
    (true (<= (env-stream-consumed stream) 4097)
          "~D octets were read" (env-stream-consumed stream))))

(define-test env-resolver-refuses-a-value-over-its-limit
  (let ((resolver (make-secret-resolver
                   (constantly (list (format nil "T=~A" (make-string 4097 :initial-element #\a))
                                     (format nil "U=~A" (make-string 4096 :initial-element #\a)))))))
    (of-type konbini.lib.config:secret-over-limit
             (env-refusal (lambda () (funcall resolver (env-reference "T")))))
    (is = 4096 (length (funcall resolver (env-reference "U"))))))

(define-test env-resolver-counts-octets-and-not-characters
  (flet ((resolve (count)
           (funcall (make-secret-resolver
                     (constantly (list (format nil "T=~A"
                                               (make-string count :initial-element #\ä)))))
                    (env-reference "T"))))
    (is = 2048 (length (resolve 2048)))
    (of-type konbini.lib.config:secret-over-limit
             (env-refusal (lambda () (resolve 2049))))))
