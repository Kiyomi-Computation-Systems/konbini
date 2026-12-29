;;;; Tests of the README's generated variable list.

(in-package #:konbini.app.tests)

;;; Helpers

(defparameter +doc-begin+ "# BEGIN generated: konbini variables (make readme)")
(defparameter +doc-end+ "# END generated: konbini variables")

(defun doc-declaration (key type &rest arguments)
  "A public declaration of KEY and TYPE that always applies; ARGUMENTS are
more keyword arguments of MAKE-DECLARATION."
  (apply #'konbini.lib.config:make-declaration key :owner "application" :type type
         :applicable? (constantly t) arguments))

(defun doc-row (declaration)
  "The one row of DECLARATION."
  (first (variable-rows (list declaration))))

(defun doc-lines (text)
  "TEXT, a string or NIL, as a list of lines."
  (if (stringp text)
      (let ((lines (uiop:split-string text :separator '(#\Newline))))
        (if (string= "" (car (last lines))) (butlast lines) lines))
      '()))

(defun doc-readme-text ()
  "The text of the repository's README.org."
  (uiop:read-file-string (asdf:system-relative-pathname "konbini.app" "../../README.org")))

(defun doc-block-of (text)
  "The part of TEXT from the BEGIN marker line to the end of the END marker
line, or NIL."
  (let* ((begin (search +doc-begin+ text))
         (end (search +doc-end+ text)))
    (and begin end (< begin end)
         (subseq text begin (min (length text) (1+ (or (position #\Newline text :start end)
                                                       (1- (length text)))))))))

(defun doc-readme (&optional (middle "old text
"))
  "A README text with one marker pair around MIDDLE."
  (format nil "intro~%~A~%~A~A~%outro~%" +doc-begin+ middle +doc-end+))

;;; One row for each declaration, sorted

(define-test documentation-one-row-per-declaration
  (let ((declarations (application-declarations '())))
    (is = (length declarations) (length (variable-rows declarations)))
    (is = 4 (length (first (variable-rows declarations))))
    (true (every (lambda (row) (every #'stringp row)) (variable-rows declarations)))))

(define-test documentation-no-declarations-no-rows
  (is equal '() (variable-rows '())))

(define-test documentation-rows-sorted-by-environment-name
  (let* ((declarations (list (doc-declaration "zeta.key" :string :default "z")
                             (doc-declaration "alpha.key" :string :default "a")
                             (doc-declaration "mid.key" :string :default "m")))
         (names (mapcar #'first (variable-rows declarations))))
    (is = 3 (length names))
    (is equal (sort (copy-list names) #'string<) names)
    (is equal (mapcar #'konbini.lib.config:declaration-environment-name
                      (list (second declarations) (third declarations) (first declarations)))
        names)))

(define-test documentation-sorting-does-not-change-the-argument
  (let* ((declarations (list (doc-declaration "b.key" :string :default "b")
                             (doc-declaration "a.key" :string :default "a")))
         (copy (copy-list declarations)))
    (variable-rows declarations)
    (is equal copy declarations)))

(define-test documentation-row-names-variable-and-key
  (let ((row (doc-row (doc-declaration "application.listener.port" '(:integer 1 65535)
                                       :default 5000))))
    (is equal "KONBINI_APPLICATION_LISTENER_PORT" (first row))
    (is equal "application.listener.port" (second row))))

;;; Types in words

(define-test documentation-type-integer
  (is equal "integer 1024 to 65535"
      (third (doc-row (doc-declaration "a.key" '(:integer 1024 65535) :default 2000)))))

(define-test documentation-type-boolean
  (is equal "boolean" (third (doc-row (doc-declaration "a.key" :boolean :default :true)))))

(define-test documentation-type-string
  (is equal "string" (third (doc-row (doc-declaration "a.key" :string :default "x")))))

(define-test documentation-type-absolute-pathname
  (is equal "absolute path"
      (third (doc-row (doc-declaration "a.key" :absolute-pathname :default "/var/x")))))

(define-test documentation-type-ip-address
  (is equal "IP address"
      (third (doc-row (doc-declaration "a.key" :ip-address :default "0.0.0.0")))))

(define-test documentation-type-enumeration
  (is equal "one of debug, info, warn, error"
      (third (doc-row (doc-declaration "a.key" '(:enumeration "debug" "info" "warn" "error")
                                       :default "info")))))

(define-test documentation-type-secret-reference
  (is equal "secret reference (env:NAME or file:/absolute/path)"
      (third (doc-row (doc-declaration "a.key" :secret-reference)))))

;;; Defaults

(define-test documentation-default-literal-integer
  (is equal "5000"
      (fourth (doc-row (doc-declaration "a.key" '(:integer 1 65535) :default 5000)))))

(define-test documentation-default-literal-string
  (is equal "info"
      (fourth (doc-row (doc-declaration "a.key" '(:enumeration "debug" "info") :default "info")))))

(define-test documentation-default-boolean-as-written-in-the-environment
  (is equal "true" (fourth (doc-row (doc-declaration "a.key" :boolean :default :true))))
  (is equal "false" (fourth (doc-row (doc-declaration "b.key" :boolean :default :false)))))

(define-test documentation-default-required
  (is equal "required"
      (fourth (doc-row (doc-declaration "a.key" '(:integer 1 9))))))

(define-test documentation-default-computed
  (is equal "computed"
      (fourth (doc-row (doc-declaration "a.key" '(:integer 1 9)
                                        :default-function (constantly 3))))))

(define-test documentation-secret-reference-shows-no-default
  (let ((row (doc-row (doc-declaration "database.password" :secret-reference))))
    (is equal "required" (fourth row))
    (false (search "env:" (fourth row)))))

(define-test documentation-application-max-in-flight-is-computed
  (let ((row (find "KONBINI_APPLICATION_REQUEST_MAX_IN_FLIGHT" (variable-rows (application-declarations '()))
                   :key #'first :test #'equal)))
    (true row)
    (is equal "computed" (fourth row))))

;;; The table

(define-test documentation-table-shape
  (let* ((rows (variable-rows (list (doc-declaration "b.key" '(:integer 1 9) :default 2)
                                    (doc-declaration "a.key" :boolean :default :true))))
         (text (variable-table rows))
         (lines (doc-lines text)))
    (true (stringp text))
    (is = 4 (length lines))
    (is equal "| Variable | Key | Type | Default |" (first lines))
    (true (and (second lines)
               (char= #\| (char (second lines) 0))
               (every (lambda (character) (find character "|-+")) (second lines))))
    (is equal "| =KONBINI_A_KEY= | =a.key= | boolean | true |" (third lines))
    (is equal "| =KONBINI_B_KEY= | =b.key= | integer 1 to 9 | 2 |" (fourth lines))
    (is equal #\Newline (char text (1- (length text))))))

(define-test documentation-table-of-no-rows-is-header-and-rule
  (is = 2 (length (doc-lines (variable-table '())))))

(define-test documentation-table-escapes-a-bar-in-a-cell
  (let ((lines (doc-lines (variable-table '(("KONBINI_X" "x" "one of a|b, c" "d|e"))))))
    (is = 3 (length lines))
    (is equal "| =KONBINI_X= | =x= | one of a\\vert{}b, c | d\\vert{}e |" (third lines))))

;;; The block and its replacement

(define-test documentation-block-has-markers-and-table
  (let* ((declarations (application-declarations '()))
         (block (readme-variable-block declarations))
         (lines (doc-lines block)))
    (true (stringp block))
    (is equal +doc-begin+ (first lines))
    (is equal +doc-end+ (car (last lines)))
    (is equal (variable-table (variable-rows declarations))
        (format nil "~{~A~%~}" (butlast (rest lines))))
    (is equal #\Newline (char block (1- (length block))))))

(define-test documentation-replace-replaces-the-block
  (let* ((block (readme-variable-block (list (doc-declaration "a.key" :boolean :default :true))))
         (result (replace-readme-variable-block (doc-readme) block)))
    (true (stringp result))
    (is equal (format nil "intro~%~Aoutro~%" block) result)))

(define-test documentation-replace-is-idempotent
  (let* ((block (readme-variable-block (application-declarations '())))
         (once (replace-readme-variable-block (doc-readme) block)))
    (true (stringp once))
    (is equal once (replace-readme-variable-block once block))))

(define-test documentation-replace-missing-markers-is-nil
  (let ((block (readme-variable-block '())))
    (is equal nil (replace-readme-variable-block (format nil "intro~%") block))
    (is equal nil (replace-readme-variable-block (format nil "~A~%x~%" +doc-begin+) block))
    (is equal nil (replace-readme-variable-block (format nil "x~%~A~%" +doc-end+) block))))

(define-test documentation-replace-duplicated-markers-is-nil
  (let ((block (readme-variable-block '())))
    (is equal nil (replace-readme-variable-block
                   (format nil "~A~%~A~%~A~%~A~%" +doc-begin+ +doc-begin+ +doc-end+ +doc-end+) block))
    (is equal nil (replace-readme-variable-block
                   (concatenate 'string (doc-readme) (doc-readme)) block))))

(define-test documentation-replace-reversed-markers-is-nil
  (is equal nil (replace-readme-variable-block
                 (format nil "~A~%x~%~A~%" +doc-end+ +doc-begin+)
                 (readme-variable-block '()))))

;;; The real README

(define-test documentation-readme-block-matches-the-declarations
  (let* ((text (doc-readme-text))
         (expected (readme-variable-block (application-declarations '()))))
    (true (stringp expected))
    (is equal expected (doc-block-of text))
    (is equal text (replace-readme-variable-block text expected))))

(define-test documentation-readme-names-every-variable
  (let ((text (doc-readme-text)))
    (dolist (declaration (application-declarations '()))
      (true (search (konbini.lib.config:declaration-environment-name declaration) text)))))

(define-test documentation-an-unset-optional-key-and-the-cursor-key-say-what-happens
  (is equal "unset"
      (fourth (doc-row (konbini.lib.config:make-declaration
                        "a.key" :owner "a" :type :string :optional? t
                        :applicable? (constantly t)))))
  (is equal "a random key at each start"
      (fourth (find "application.cursor-key-ref"
                    (variable-rows (application-declarations '()))
                    :key #'second :test #'string=))))
