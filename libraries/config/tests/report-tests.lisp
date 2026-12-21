(in-package #:konbini.lib.config.tests)

(defun report-of (declarations &rest arguments)
  "The report of the configuration assembled from DECLARATIONS."
  (effective-config-report (apply #'assemble-configuration declarations arguments)))

(defun row-of (rows key)
  "The row of KEY in ROWS."
  (find key rows :key #'report-row-key :test #'string=))

(defun report-fixture ()
  "Declarations of every type and sensitivity, one inapplicable."
  (list (decl "zeta.port" :owner "zeta" :type '(:integer -5 99999) :default -3)
        (decl "alpha.flag" :owner "alpha" :type :boolean :default :false)
        (decl "alpha.enabled" :owner "alpha" :type :boolean :default :true)
        (decl "alpha.name" :owner "alpha" :type :string)
        (decl "alpha.addr" :owner "alpha" :type :ip-address :default "::1")
        (decl "alpha.root" :owner "alpha" :type :absolute-pathname :default "/srv/a")
        (decl "alpha.pass" :owner "alpha" :type :string :sensitivity :sensitive
                                       :default "hunter2-default")
        (decl "alpha.token" :owner "alpha" :type :secret-reference)
        (decl "alpha.off" :owner "alpha" :type :string :default "never"
                                      :applicable? (constantly nil))))

(defun report-fixture-reader ()
  "A reader for the fixture."
  (reader-of '("KONBINI_ALPHA_NAME" . "Name With Spaces")
             '("KONBINI_ALPHA_TOKEN" . "file:/run/secrets/DISTINCT-PAYLOAD")
             '("KONBINI_ZETA_PORT" . "443")))

(define-test report-has-a-row-for-every-declaration-sorted-by-key
  (let ((rows (report-of (report-fixture) :reader (report-fixture-reader)
                                          :resolver (constantly "resolved-secret-value"))))
    (is equal '("alpha.addr" "alpha.enabled" "alpha.flag" "alpha.name" "alpha.off" "alpha.pass"
                "alpha.root" "alpha.token" "zeta.port")
        (mapcar #'report-row-key rows))
    (true (every (lambda (row) (typep row 'report-row)) rows))))

(define-test report-rows-owner-origin-and-value
  (let ((rows (report-of (report-fixture) :reader (report-fixture-reader)
                                          :resolver (constantly "resolved-secret-value"))))
    (flet ((row (key) (row-of rows key)))
      (is string= "zeta" (report-row-owner (row "zeta.port")))
      (is eq :environment (report-row-origin (row "zeta.port")))
      (is string= "443" (report-row-value (row "zeta.port")))
      (is eq :environment (report-row-origin (row "alpha.name")))
      (is string= "Name With Spaces" (report-row-value (row "alpha.name")))
      (is eq :default (report-row-origin (row "alpha.flag")))
      (is string= "false" (report-row-value (row "alpha.flag")))
      (is string= "true" (report-row-value (row "alpha.enabled")))
      (is string= "::1" (report-row-value (row "alpha.addr")))
      (is string= "/srv/a" (report-row-value (row "alpha.root")))
      (true (every #'report-row-applicable? (remove "alpha.off" rows :key #'report-row-key
                                                                     :test #'string=))))))

(define-test report-integers-are-decimal-and-negative-numbers-keep-their-sign
  (let ((rows (report-of (report-fixture) :reader (report-fixture-reader)
                                          :resolver (constantly "s"))))
    (is string= "443" (report-row-value (row-of rows "zeta.port"))))
  (let ((rows (report-of (report-fixture) :reader (reader-of '("KONBINI_ALPHA_NAME" . "n")
                                                             '("KONBINI_ALPHA_TOKEN" . "env:T"))
                                          :resolver (constantly "s"))))
    (is string= "-3" (report-row-value (row-of rows "zeta.port")))
    (is eq :default (report-row-origin (row-of rows "zeta.port")))))

(define-test report-redacts-sensitive-and-secret-values
  (let ((rows (report-of (report-fixture) :reader (report-fixture-reader)
                                          :resolver (constantly "resolved-secret-value"))))
    (is string= +redacted+ (report-row-value (row-of rows "alpha.pass")))
    (is eq :default (report-row-origin (row-of rows "alpha.pass")))
    (is string= +redacted+ (report-row-value (row-of rows "alpha.token")))
    (is eq :environment (report-row-origin (row-of rows "alpha.token")))
    (let ((rows (report-of (report-fixture)
                           :reader (reader-of '("KONBINI_ALPHA_NAME" . "n")
                                              '("KONBINI_ALPHA_TOKEN" . "env:T")
                                              '("KONBINI_ALPHA_PASS" . "supplied-pass"))
                           :resolver (constantly "s"))))
      (is string= +redacted+ (report-row-value (row-of rows "alpha.pass")))
      (is eq :environment (report-row-origin (row-of rows "alpha.pass"))))))

(define-test report-never-shows-a-secret-reference-or-payload-or-secret
  (let ((rows (report-of (report-fixture) :reader (report-fixture-reader)
                                          :resolver (constantly "resolved-secret-value"))))
    (dolist (text (append (mapcar (lambda (row) (format nil "~S" row)) rows)
                          (mapcar #'report-row-value rows)))
      (false (contains? "DISTINCT-PAYLOAD" text) text)
      (false (contains? "resolved-secret-value" text) text)
      (false (contains? "hunter2-default" text) text)
      (false (contains? "/run/secrets" text) text))))

(define-test report-inapplicable-key
  (let ((row (row-of (report-of (report-fixture) :reader (report-fixture-reader)
                                                 :resolver (constantly "s"))
                     "alpha.off")))
    (false (report-row-applicable? row))
    (is eq :none (report-row-origin row))
    (is string= "" (report-row-value row))
    (is string= "alpha" (report-row-owner row))))

(define-test report-inapplicable-sensitive-and-secret-keys-are-empty-too
  (let ((rows (report-of (list (decl "a.k" :owner "a" :type :string
                                                       :sensitivity :sensitive
                                                       :applicable? (constantly nil))
                               (decl "a.t" :owner "a" :type :secret-reference
                                                       :applicable? (constantly nil)))
                         :reader (lambda () '()))))
    (dolist (row rows)
      (is string= "" (report-row-value row))
      (is eq :none (report-row-origin row)))))

(defun url-report-value (url)
  "The report value of a public string key whose value is URL."
  (report-row-value
   (first (report-of (list (decl "a.url" :owner "a" :type :string))
                     :reader (reader-of (cons "KONBINI_A_URL" url))))))

(define-test report-redacts-credentialed-urls
  (dolist (url '("https://user@host/path" "https://user:password@host/path"
                 "postgres://u:p@db.internal:5432/app" "ftp://anonymous@example.org"
                 "https://u:p@host" "HTTPS://U@HOST" "git+ssh://git@github.com/x/y.git"
                 "https://@host" "https://user@host?x=1" "https://a:b@[::1]:8080/"
                 "svn+x.y-z://u@h"
                 ;; credentials anywhere in the text, and connection strings
                 " https://u:p@host/" "proxy=https://u:p@host" "https://host,https://u:p@other"
                 "jdbc:postgresql://u:p@host/db" "//u:p@host" "//u@h" "1http://u@h"
                 "ht tp://u@h" "://u@h" "///u@h" "see https://u@host and more"
                 "host=db user=u password=hunter2" "Server=db;Password=hunter2;" "PWD=x"
                 "pwd=x" "a PassWord=x" "dbname=a;PwD=b"))
    (is string= +redacted+ (url-report-value url) url)))

(define-test report-leaves-near-misses-visible
  (dolist (url '("https://host/path" "https://host/a@b" "mailto:a@b" "https://host?x=a@b"
                 "https://host#a@b" "a@b" "https://host:8080/path" "plain text"
                 "user@host" "http:/u@h" "https:/u@host//"
                 "see https://host and @mention" "/data/passwords/file" "password" "pwd"
                 "passwords=" "my pass word" "https://host/ x@y" "//host /x@y"))
    (is string= url (url-report-value url) url)))

(define-test report-never-redacts-a-url-that-is-not-a-string-type
  (let ((rows (report-of (list (decl "a.addr" :owner "a" :type :ip-address
                                                          :default "10.1.2.3"))
                         :reader (lambda () '()))))
    (is string= "10.1.2.3" (report-row-value (first rows)))))

(define-test report-lists-each-declaration-once-for-an-empty-environment
  (is equal '() (report-of '() :reader (lambda () '())))
  (is = 3 (length (report-of (list (int-decl "a.x" :default 1) (int-decl "a.y" :default 1)
                                   (int-decl "a.z" :default 1))
                             :reader (lambda () '())))))

(define-test report-is-a-fresh-list
  (let* ((config (assemble-configuration
                  (list (int-decl "a.x" :default 1) (int-decl "a.y" :default 2))
                  :reader (lambda () '())))
         (damaged (effective-config-report config)))
    ;; a report that cached its list would show the damage to the next caller
    (setf (first damaged) :damaged (rest damaged) nil)
    (is equal '("a.x" "a.y") (mapcar #'report-row-key (effective-config-report config)))))

(define-test a-report-row-does-not-share-a-string-with-the-configuration
  (let* ((config (assemble-configuration (list (string-decl "a.x" :default "abc"))
                                         :reader (lambda () '())))
         (row (first (effective-config-report config))))
    (setf (char (report-row-value row) 0) #\Z)
    (is string= "abc" (config-value config "a.x"))
    (is string= "abc" (report-row-value (first (effective-config-report config))))))

(define-test report-shows-an-enumeration-value-as-its-text
  (let ((rows (report-of (list (decl "a.mode" :owner "a" :type '(:enumeration "one" "two")
                                              :default "one"))
                         :reader (constantly '(("KONBINI_A_MODE" . "two"))))))
    (is string= "two" (report-row-value (row-of rows "a.mode")))))
