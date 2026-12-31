(in-package #:konbini.lib.config.tests)

(defun parses? (type text)
  "True when TEXT is well formed as TYPE."
  (nth-value 1 (parse-config-value type text)))

(defun decl (key &rest arguments)
  "MAKE-DECLARATION of KEY and ARGUMENTS, applicable always unless ARGUMENTS
give :APPLICABLE?."
  (apply #'make-declaration key
         (if (member :applicable? arguments)
             arguments
             (list* :applicable? (constantly t) arguments))))

(defun contains? (needle text)
  "True when NEEDLE occurs in TEXT."
  (and (search needle text) t))

;;; environment-name

(define-test environment-name
  (is string= "KONBINI_APPLICATION_LISTENER_PORT"
      (environment-name "application.listener.port"))
  (is string= "KONBINI_A_B_C" (environment-name "a-b.c"))
  (is string= "KONBINI_A1" (environment-name "a1"))
  (is string= "KONBINI_X_Y_Z_W" (environment-name "x.y-z.w")))

(define-test environment-name-never-leaves-a-hyphen-or-dot
  (true (check-property
         "environment-name has only upper-case letters, digits and underscores"
         (gen-text 20)
         (lambda (text)
           (let ((name (environment-name text)))
             (and (eql 0 (search "KONBINI_" name))
                  (= (length name) (+ 8 (length text)))
                  (every (lambda (character)
                           (or (char= #\_ character)
                               (char<= #\0 character #\9)
                               (char<= #\A character #\Z)))
                         name)))))))

;;; integers

(defparameter +test-integer-type+ '(:integer -10 300))

(define-test integer-bounds
  (is equal '(-10 t) (multiple-value-list (parse-config-value +test-integer-type+ "-10")))
  (is equal '(300 t) (multiple-value-list (parse-config-value +test-integer-type+ "300")))
  (is equal '(0 t) (multiple-value-list (parse-config-value +test-integer-type+ "0")))
  (is equal '(nil nil) (multiple-value-list (parse-config-value +test-integer-type+ "-11")))
  (is equal '(nil nil) (multiple-value-list (parse-config-value +test-integer-type+ "301"))))

(define-test integer-bounds-property
  (true (check-property
         "integers at and around each bound"
         (gen-tuple (gen-integer -1000 1000) (gen-integer 0 1000) (gen-integer 0 3))
         (lambda (case)
           (destructuring-bind (minimum width offset) case
             (let* ((maximum (+ minimum width))
                    (type (list :integer minimum maximum))
                    (spell (lambda (n) (format nil "~D" n)))
                    (probe (ecase offset
                             (0 (1- minimum))
                             (1 minimum)
                             (2 maximum)
                             (3 (1+ maximum))))
                    (inside? (<= minimum probe maximum)))
               (and (eq inside? (parses? type (funcall spell probe)))
                    (or (not inside?)
                        (eql probe (parse-config-value type (funcall spell probe)))))))))))

(define-test integer-malformed-spellings
  (dolist (text '("+5" "05" " 5" "5 " "5.0" "1e3" "" "-0" "-" "--5" "0x5" "٣" "-05" "5_0" "00"))
    (false (parses? '(:integer -100 100) text) text))
  (true (parses? '(:integer -100 100) "0"))
  (true (parses? '(:integer -100 100) "-5")))

(define-test integer-huge-values
  (false (parses? '(:integer 1 65535) "99999999999999999999999999"))
  (true (parses? '(:integer 0 100000000000000000000000000) "99999999999999999999999999")))

;;; booleans

(define-test booleans
  (is equal '(:true t) (multiple-value-list (parse-config-value :boolean "true")))
  (is equal '(:false t) (multiple-value-list (parse-config-value :boolean "false")))
  (dolist (text '("TRUE" "True" "FALSE" "1" "0" "yes" "no" "" " true" "true " "t"))
    (is equal '(nil nil) (multiple-value-list (parse-config-value :boolean text)) text)))

;;; strings

(define-test strings
  (is equal '("hello world" t) (multiple-value-list (parse-config-value :string "hello world")))
  (is equal '(" padded " t) (multiple-value-list (parse-config-value :string " padded ")))
  (true (parses? :string "日本語"))
  (false (parses? :string ""))
  (dolist (text (list (format nil "a~Cb" #\Tab) (format nil "a~%b") (format nil "~Ca" (code-char 0))
                      (format nil "a~Cb" (code-char 31)) (string (code-char 127))
                      (string (code-char 133))))
    (false (parses? :string text)))
  ;; the edges of the control ranges: a space, and the first characters past C1
  (dolist (text (list "a b" (string (code-char 32)) (string (code-char 126))
                      (string (code-char 160))))
    (true (parses? :string text) "~S" text)))

;;; pathnames

(define-test absolute-pathnames
  (dolist (text '("/a" "/a/b" "/var/lib/konbini/db.sqlite" "/a.b/..c/.d" "/a b" "/a/b..c"))
    (true (parses? :absolute-pathname text) text))
  (dolist (text '("relative" "a/b" "" "/" "/a/../b" "/a/./b" "/a//b" "//a" "/a/" "/.." "/."
                  " /a" "/a " "./a"))
    (false (parses? :absolute-pathname text) text))
  (false (parses? :absolute-pathname (format nil "/a~Cb" #\Tab)))
  (false (parses? :absolute-pathname (format nil "/a~Cb" (code-char 31))))
  ;; no trailing whitespace of any kind, the no-break space and the ideographic space included
  (dolist (code '(32 9 #x85 #xA0 #x1680 #x2000 #x200A #x2028 #x202F #x205F #x3000))
    (false (parses? :absolute-pathname (format nil "/a~C" (code-char code)))
           (format nil "~X" code)))
  (true (parses? :absolute-pathname (format nil "/a~Cb" (code-char #xA0))))
  (false (parses? :absolute-pathname (format nil "/a~%"))))

;;; IP addresses

(define-test ipv4-addresses
  (dolist (text '("0.0.0.0" "127.0.0.1" "255.255.255.255" "10.0.0.10" "192.168.1.100"))
    (true (parses? :ip-address text) text))
  (dolist (text '("256.0.0.1" "1.2.3" "1.2.3.4.5" "01.2.3.4" "1.2.3.04" "1..3.4" "1.2.3."
                  ".1.2.3" "a.b.c.d" " 1.2.3.4" "1.2.3.4 " "1.2.3.-4" "1.2.3.1000" "+1.2.3.4"))
    (false (parses? :ip-address text) text)))

(define-test ipv6-addresses
  (dolist (text '("::" "::1" "1::" "2001:db8::1" "2001:0db8:0000:0000:0000:0000:0000:0001"
                  "1:2:3:4:5:6:7:8" "1:2:3:4:5:6:7::" "::2:3:4:5:6:7:8" "1::8" "FE80::ABCD"
                  "fe80:0:0:0:1:2:3:4" "1:2:3::4:5:6:7"))
    (true (parses? :ip-address text) text))
  (dolist (text '(":" ":::" "1:2:3:4:5:6:7" "1:2:3:4:5:6:7:8:9" "1:2:3:4:5:6:7:8::"
                  "::1:2:3:4:5:6:7:8"
                  "1::2::3" "12345::1" "g::1" "1:2:3:4:5:6:7:" ":1:2:3:4:5:6:7" "::ffff:1.2.3.4"
                  "fe80::1%eth0" " ::1" "::1 " "1:::2" "" "1:2" "::g" ":1::2" "1::2:"))
    (false (parses? :ip-address text) text))
  ;; only ASCII hexadecimal digits: fullwidth and Arabic-Indic digits are not
  (dolist (text (list (format nil "~C::1" (code-char #xFF11))
                      (format nil "::~C" (code-char #xFF11))
                      (format nil "1:2:3:4:5:6:7:~C" (code-char #xFF18))
                      (format nil "~C::" (code-char #x663))
                      (format nil "~C::1" (code-char #xFF21))))
    (false (parses? :ip-address text) text)))

;;; secret references

(define-test secret-reference-table
  (let ((env (parse-secret-reference "env:API_KEY"))
        (path (parse-secret-reference "file:/run/secrets/key")))
    (is eq :env (secret-reference-scheme env))
    (is string= "API_KEY" (secret-reference-payload env))
    (is eq :file (secret-reference-scheme path))
    (is string= "/run/secrets/key" (secret-reference-payload path)))
  (true (parse-secret-reference "env:_x1"))
  (dolist (text '("env:" "env:1X" "file:relative" "vault:x" " env:X" "env:X " "ENV:X" "" "env"
                  "file:" "file:/" "file:/a/" "file:/a/../b" "env:A-B" "env:A B" "file: /a"
                  "env :X" "Env:X" "file:/a b/" "FILE:/a"))
    (false (parse-secret-reference text) text)))

(define-test secret-reference-as-config-value
  (multiple-value-bind (value ok) (parse-config-value :secret-reference "env:TOKEN")
    (true ok)
    (is eq :env (secret-reference-scheme value))
    (is string= "TOKEN" (secret-reference-payload value)))
  (false (parses? :secret-reference "TOKEN"))
  ;; a variable name is ASCII letters, digits and underscores
  (dolist (text (list (format nil "env:~CX" (code-char #xE9))
                      (format nil "env:X~C" (code-char #xE9))
                      (format nil "env:~C" (code-char #xC9))
                      (format nil "env:X~C" (code-char #x663))
                      (format nil "env:~CX" (code-char #xFF21))))
    (false (parse-secret-reference text) text))
  (false (parses? :secret-reference "file:x")))

(defun print-forms (object)
  "A list of every way the tests print OBJECT."
  (list (prin1-to-string object)
        (princ-to-string object)
        (format nil "~S ~A" object object)
        (with-output-to-string (s) (describe object s))
        (let ((*print-readably* nil) (*print-pretty* t))
          (with-output-to-string (s) (prin1 object s)))
        (let ((*print-readably* nil) (*print-pretty* t))
          (with-output-to-string (s) (princ object s)))
        (let ((*print-pretty* nil) (*print-circle* t) (*print-escape* nil))
          (with-output-to-string (s) (write object :stream s)))
        (let ((*print-readably* t))
          (handler-case (prin1-to-string object)
            (print-not-readable () "")))
        (let ((*print-level* 0)) (prin1-to-string object))
        (let ((*print-array* t) (*print-length* nil) (*print-lines* nil))
          (format nil "~W" object))))

(define-test secret-handle-never-prints-the-secret
  (let* ((secret "tok-9Zq-distinct-secret")
         (handle (make-secret-handle secret)))
    (is string= secret (reveal-secret handle))
    (dolist (form (print-forms handle))
      (false (contains? secret form) form)
      (false (contains? "9Zq" form) form))
    (is string= "#<SECRET-HANDLE>" (prin1-to-string handle))
    (let ((*print-readably* nil) (*print-pretty* t))
      (is string= "#<SECRET-HANDLE>" (prin1-to-string handle)))))

(define-test secret-handle-holds-its-own-copy
  (let* ((secret (copy-seq "abcdef"))
         (handle (make-secret-handle secret)))
    (setf (char secret 0) #\Z)
    (is string= "abcdef" (reveal-secret handle))))

(define-test secret-handle-property
  (true (check-property
         "no print form of a handle holds its secret"
         (gen-text 24)
         (lambda (text)
           (let ((secret (concatenate 'string "Zq9tok-" text)))
             (and (string= secret (reveal-secret (make-secret-handle secret)))
                  (notany (lambda (form) (contains? secret form))
                          (print-forms (make-secret-handle secret)))))))))

(define-test secret-reference-never-prints-its-payload
  (dolist (text '("env:DISTINCT_PAYLOAD_NAME" "file:/run/distinct-payload/path"))
    (let ((reference (parse-secret-reference text)))
      (dolist (form (print-forms reference))
        (false (contains? "DISTINCT" form) form)
        (false (contains? "distinct" form) form)
        (false (contains? text form) form))
      (true (contains? (string-downcase (symbol-name (secret-reference-scheme reference)))
                       (prin1-to-string reference))))))

;;; immutability

(define-test parsing-a-string-type-returns-a-fresh-copy
  (dolist (row '((:string "some text") (:absolute-pathname "/some/path")
                 (:ip-address "10.1.2.3") (:ip-address "::1")))
    (destructuring-bind (type text) row
      (let* ((own (copy-seq text))
             (value (parse-config-value type own)))
        (is string= text value)
        (false (eq own value) text)
        (setf (char own 0) #\Z)
        (is string= text value)))))

(define-test a-secret-handle-gives-out-a-fresh-copy-each-time
  (let* ((handle (make-secret-handle "abcdef"))
         (first-copy (reveal-secret handle)))
    (setf (char first-copy 0) #\Z)
    (is string= "abcdef" (reveal-secret handle))
    (false (eq (reveal-secret handle) (reveal-secret handle)))))

;;; enumerations

(defparameter +test-enumeration+ '(:enumeration "debug" "info" "warn"))

(define-test an-enumeration-takes-exactly-its-listed-texts
  (dolist (text '("debug" "info" "warn"))
    (is equal (list text t)
        (multiple-value-list (parse-config-value +test-enumeration+ text))))
  (dolist (text '("" "INFO" "Info" " info" "info " "inf" "infos" "error" "debug,info"))
    (is equal '(nil nil)
        (multiple-value-list (parse-config-value +test-enumeration+ text)))))

(define-test an-enumeration-value-is-a-fresh-string
  (let* ((type (list :enumeration (copy-seq "debug") (copy-seq "info")))
         (text (copy-seq "info"))
         (value (parse-config-value type text)))
    (false (eq value text))
    (false (eq value (third type)))))

;;; secret keys

(define-test a-secret-key-decodes-all-32-octets
  (is equalp (coerce (append (alexandria:iota 31) (list 255)) '(vector (unsigned-byte 8)))
      (secret-key-octets
       "000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1eff")))

(define-test a-secret-key-is-64-lowercase-hexadecimal-digits-and-nothing-else
  (let ((good (make-string 64 :initial-element #\a)))
    (true (secret-key-text? good))
    (dolist (text (list (subseq good 1) (concatenate 'string good "a") (string-upcase good)
                        (concatenate 'string (subseq good 1) "g") "" "short" nil 64))
      (false (secret-key-text? text) "~S" text))))

(define-test a-refused-secret-key-is-not-printed
  (dolist (text (list (concatenate 'string "canary" (make-string 58 :initial-element #\a))
                      "canary"))
    (let ((report (handler-case (progn (secret-key-octets text) nil)
                    (secret-key-malformed (condition)
                      (with-standard-io-syntax
                        (let ((*print-readably* nil))
                          (format nil "~A ~S" condition condition)))))))
      (true report)
      (false (search "canary" report)))))
