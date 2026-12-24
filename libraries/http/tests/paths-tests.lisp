(in-package #:konbini.lib.http.tests)

;;;; Helpers of this file are prefixed PATHS-.

(defun paths-gen-segment ()
  "A generator of valid mount segments: one to eight of a to z and 0 to 9."
  (lambda (source)
    (coerce (funcall (gen-list (gen-choice "abcdefghijklmnopqrstuvwxyz0123456789") 7) source)
            'string)))

(defun paths-gen-mount-with-an-uppercase-letter ()
  "A generator of strings that are a valid mount but for one uppercase ASCII
letter put somewhere after the version root."
  (lambda (source)
    (let* ((segments (mapcar (lambda (segment) (concatenate 'string "a" segment))
                             (cons (funcall (paths-gen-segment) source)
                                   (funcall (gen-list (paths-gen-segment) 2) source))))
           (tail (format nil "~{/~A~}" segments))
           (position (funcall (gen-integer 1 (1- (length tail))) source))
           (letter (funcall (gen-choice "ABCDEFGHIJKLMNOPQRSTUVWXYZ") source)))
      (when (char= (char tail position) #\/)
        (setf position (1+ position)))
      (setf (char tail position) letter)
      (concatenate 'string "/api/v1" tail))))

(define-test every-mount-with-an-uppercase-letter-is-refused
  (true (check-property 'mount-with-an-uppercase-letter
                        (paths-gen-mount-with-an-uppercase-letter)
                        (lambda (mount) (eq :bad-segment (mount-fault mount)))
                        :cases 500)))

;;; Helpers

(defun paths-table-check (expected inputs)
  "Assert that MOUNT-FAULT answers EXPECTED for every one of INPUTS."
  (dolist (input inputs)
    (is eq expected (mount-fault input) "mount-fault of ~S" input)))

(defun paths-template-outcome (text)
  "The reason keyword of the TEMPLATE-INVALID that parsing TEXT signals,
:ACCEPTED when it parses, :TYPE-ERROR on a TYPE-ERROR."
  (handler-case (progn (parse-route-template text) :accepted)
    (template-invalid (condition) (template-invalid-reason condition))
    (type-error () :type-error)))

(defun paths-template-table-check (expected inputs)
  "Assert that parsing each of INPUTS gives the outcome EXPECTED."
  (dolist (input inputs)
    (is eq expected (paths-template-outcome input) "parse of ~S" input)))

(defun paths-mounts-outcome (bindings)
  "(REASON CAPABILITY OTHER) of the MOUNT-INVALID that validating BINDINGS
signals, :ACCEPTED when none, :TYPE-ERROR on a TYPE-ERROR."
  (handler-case (progn (validate-mounts bindings) :accepted)
    (mount-invalid (condition)
      (list (mount-invalid-reason condition)
            (mount-invalid-capability condition)
            (mount-invalid-other-capability condition)))
    (type-error () :type-error)))

(defun paths-chars (&rest codes)
  "A string of the characters with CODES."
  (map 'string #'code-char codes))

(defun paths-gen-word ()
  "A generator of one to six of a to z and 0 to 9."
  (lambda (source)
    (let ((characters (funcall (gen-list (gen-choice "abcdefghijklmnopqrstuvwxyz0123456789") 5)
                               source)))
      (coerce (cons (funcall (gen-choice "abcdefghijklmnopqrstuvwxyz0123456789") source)
                    characters)
              'string))))

(defun paths-gen-kebab ()
  "A generator of valid mount and literal segments: one to three words
joined by one or two hyphens."
  (lambda (source)
    (let ((words (cons (funcall (paths-gen-word) source)
                       (funcall (gen-list (paths-gen-word) 2) source))))
      (reduce (lambda (left right)
                (concatenate 'string left
                             (funcall (gen-choice '("-" "--")) source) right))
              words))))

(defun paths-gen-valid-mount ()
  "A generator of valid mounts: the version root and one to four kebab
segments."
  (lambda (source)
    (let ((segments (cons (funcall (paths-gen-kebab) source)
                          (funcall (gen-list (paths-gen-kebab) 3) source))))
      (format nil "/api/v1~{/~A~}" segments))))

(defun paths-insert (string position character)
  "STRING with CHARACTER inserted before POSITION, as a fresh string."
  (concatenate 'string (subseq string 0 position) (string character)
               (subseq string position)))

;;; mount-fault: literals

(define-test mount-fault-accepts-the-mounts-of-the-docstring
  (paths-table-check nil '("/api/v1/archives" "/api/v1/my-team/feed-reader2"
                           "/api/v1/a--b" "/api/v1/9" "/api/v1/a/b/c/d"
                           "/api/v1/x-y-z" "/api/v1/api/v1")))

(define-test mount-fault-accepts-strings-of-other-types
  (is eq nil (mount-fault (coerce "/api/v1/x" 'base-string)))
  (is eq nil (mount-fault (make-array 9 :element-type 'character :adjustable t
                                        :fill-pointer 9 :initial-contents "/api/v1/x")))
  (is eq :empty (mount-fault (make-array 5 :element-type 'character :adjustable t
                                           :fill-pointer 0 :initial-element #\a))))

(define-test mount-fault-not-a-string
  (paths-table-check :not-a-string
                     (list nil t :a 'api 1 1.5d0 #\/ '("/api/v1/x")
                           (vector #\/ #\a) (make-hash-table) #'car
                           (make-array 2 :element-type 'bit))))

(define-test mount-fault-empty-and-ascii-and-absolute
  (paths-table-check :empty '(""))
  (paths-table-check :not-ascii
                     (list (format nil "/api/v1/caf~C" (code-char 233))
                           (paths-chars 233) (paths-chars 128)
                           (format nil "~C?" (code-char 233))
                           (format nil "x~C" (code-char #x65E5))))
  (is eq nil (mount-fault "/api/v1/x"))
  (paths-table-check :not-absolute '("api/v1/x" "x" " /api/v1/x" "?" "a?#" "a%")))

(define-test mount-fault-query-fragment-percent-backslash
  (paths-table-check :query '("/api/v1/x?" "/?" "/api/v1/x?a=b" "/api/v1/x/?"
                              "/api/v1/x?#" "/api/v1/x#?" "/api/v1/x?%" "/api/v1/x?\\"
                              "/api/v1/{x}?" "/api/v1//?"))
  (paths-table-check :fragment '("/api/v1/x#" "/api/v1/x#a" "/api/v1/x#%" "/api/v1/x/#"
                                 "/api/v1/x#\\" "/api/v1/x#:"))
  (paths-table-check :percent-escape '("/api/v1/x%2f" "/api/v1/x%" "/api/v1/%41"
                                       "/api/v1/x%\\" "/api/v1/x%{"))
  (paths-table-check :backslash '("/api/v1\\x" "/api/v1/x\\" "/\\" "/api/v1/\\{"
                                  "/api/v1/x\\/")))

(define-test mount-fault-router-syntax
  (paths-table-check :router-syntax
                     '("/api/v1/{x}" "/api/v1/x{" "/api/v1/}" "/api/v1/:x" "/api/v1/x:"
                       "/api/v1/*" "/api/v1/x*" "/api/v1/{x}/" "/api/v1/:/"
                       "/api/v1//*" "/api/v1/./:" "/{")))

(define-test mount-fault-trailing-slash-empty-and-dot-segments
  (paths-table-check :trailing-slash '("/" "/api/v1/" "/api/v1/x/" "/api/v1//" "/api/v1/A/"
                                       "/api/v1/../" "/api/v1/x//" "//"))
  (paths-table-check :empty-segment '("/api/v1//x" "//api/v1/x" "/api//v1/x" "/api/v1//.."
                                      "/api/v1//A"))
  (paths-table-check :dot-segment '("/." "/.." "/api/v1/." "/api/v1/.." "/api/v1/./x"
                                    "/api/v1/x/../y" "/./v1/x" "/api/v1/A/.."
                                    "/api/v1/_/." "/../api/v1/x")))

(define-test mount-fault-bad-segment
  (paths-table-check :bad-segment
                     (list "/api/v1/A" "/api/v1/aB" "/api/v1/a_b" "/api/v1/_" "/api/v1/a b"
                           "/api/v1/ " "/api/v1/a.b" "/api/v1/.a" "/api/v1/a." "/api/v1/..."
                           "/api/v1/..x" "/api/v1/-x" "/api/v1/x-" "/api/v1/-" "/api/v1/--"
                           "/api/v1/x/-y" "/api/v1/x-/y" "/api/v1/a=b" "/api/v1/a,b"
                           "/api/v1/a;b" "/api/v1/a'b" "/api/v1/a~b" "/api/v1/a@b"
                           "/api/v1/a!b" "/api/v1/a+b" "/api/v1/a$b" "/api/v1/a&b"
                           "/api/v1/a(b" "/api/v1/a|b" "/api/v1/a^b" "/api/v1/a`b"
                           "/api/v1/a<b" "/api/v1/a[b" "/api/v1/a\"b"
                           (format nil "/api/v1/a~Cb" #\Tab)
                           (format nil "/api/v1/a~Cb" #\Newline)
                           (format nil "/api/v1/a~Cb" (code-char 0))
                           (format nil "/api/v1/a~Cb" (code-char 127))
                           (format nil "/api/v1/a~Cb" (code-char 31))
                           "/API/v1/x" "/api/V1/x" "/x_y/z" "/A")))

(define-test mount-fault-version-root
  (paths-table-check :outside-version-root
                     '("/x" "/api" "/api/v10/x" "/api/v1x" "/api/v2/x" "/v1/api/x" "/apix/v1/x"
                       "/api/x/v1" "/x/api/v1" "/api/v10" "/ap/v1/x" "/api/v/x" "/a/b/c"))
  (is eq :version-root-itself (mount-fault "/api/v1")))

(define-test mount-fault-pins-adjacent-pairs-of-the-order
  (is eq :not-ascii (mount-fault (format nil "x?~C" (code-char 233))))
  (is eq :not-absolute (mount-fault "x?"))
  (is eq :query (mount-fault "/a#?"))
  (is eq :fragment (mount-fault "/a%#"))
  (is eq :percent-escape (mount-fault "/a\\%"))
  (is eq :backslash (mount-fault "/a{\\"))
  (is eq :router-syntax (mount-fault "/a/{/"))
  (is eq :trailing-slash (mount-fault "/a//"))
  (is eq :empty-segment (mount-fault "/a//.."))
  (is eq :dot-segment (mount-fault "/A/.."))
  (is eq :bad-segment (mount-fault "/A/b"))
  (is eq :bad-segment (mount-fault "/API/v1/x"))
  (is eq :outside-version-root (mount-fault "/api/v10")))

(define-test mount-fault-changes-nothing-and-never-signals
  (let* ((text (copy-seq "/API/v1/x%"))
         (before (copy-seq text)))
    (is eq :percent-escape (mount-fault text))
    (is string= before text))
  (dolist (value (list nil 1 "" "/" (make-string 3 :initial-element (code-char 0))
                       (make-string 3 :initial-element (code-char #x1F4D3))))
    (mount-fault value)))

;;; mounts-overlap?

(define-test overlap-is-by-segment-not-by-string-prefix
  ;; The deliberate defect of the plan: a string prefix instead of a segment
  ;; prefix makes these collide.
  (is eq nil (mounts-overlap? "/api/v1/arch" "/api/v1/archives"))
  (is eq nil (mounts-overlap? "/api/v1/archives" "/api/v1/arch"))
  (is eq nil (mounts-overlap? "/api/v1/a" "/api/v1/a-b"))
  (is eq nil (mounts-overlap? "/api/v1/a/b" "/api/v1/a/bc"))
  (is eq t (mounts-overlap? "/api/v1/archives" "/api/v1/archives/old"))
  (is eq t (mounts-overlap? "/api/v1/archives/old" "/api/v1/archives")))

(define-test overlap-of-equal-and-ancestor-mounts
  (is eq t (mounts-overlap? "/api/v1/x" "/api/v1/x"))
  (is eq t (mounts-overlap? "/api/v1/x" "/api/v1/x/y/z"))
  (is eq t (mounts-overlap? "/api/v1/x/y/z" "/api/v1/x"))
  (is eq t (mounts-overlap? "/api/v1/x/y" "/api/v1/x/y/z"))
  (is eq nil (mounts-overlap? "/api/v1/x" "/api/v1/y"))
  (is eq nil (mounts-overlap? "/api/v1/x/y" "/api/v1/x/z"))
  (is eq nil (mounts-overlap? "/api/v1/x/y" "/api/v1/y/x")))

(define-test overlap-signals-type-error-for-non-strings
  (fail (mounts-overlap? nil "/api/v1/x") 'type-error)
  (fail (mounts-overlap? "/api/v1/x" nil) 'type-error)
  (fail (mounts-overlap? :a "/api/v1/x") 'type-error)
  (fail (mounts-overlap? "/api/v1/x" 1) 'type-error)
  (fail (mounts-overlap? 1 2) 'type-error))

;;; mount-fault: properties

(defparameter *paths-mount-insertions*
  (list (list #\? :query) (list #\# :fragment) (list #\% :percent-escape)
        (list #\\ :backslash) (list #\{ :router-syntax) (list #\} :router-syntax)
        (list #\: :router-syntax) (list #\* :router-syntax)
        (list (code-char 233) :not-ascii) (list (code-char #x1F4D3) :not-ascii)
        (list #\A :bad-segment) (list #\Z :bad-segment) (list #\_ :bad-segment)
        (list #\Space :bad-segment) (list #\Tab :bad-segment) (list #\Newline :bad-segment)
        (list (code-char 0) :bad-segment) (list (code-char 127) :bad-segment)
        (list #\. :bad-segment) (list #\, :bad-segment) (list #\= :bad-segment))
  "(CHARACTER REASON): inserting CHARACTER anywhere after the first slash
of a valid mount makes MOUNT-FAULT answer REASON. A slash and a hyphen are
left out: either can keep a mount valid.")

(define-test every-valid-mount-is-accepted
  (let ((hyphens 0) (deep 0) (digit-first 0) (double-hyphen 0))
    (true (check-property
           'valid-mounts-are-accepted (paths-gen-valid-mount)
           (lambda (mount)
             (when (find #\- mount :start 7) (incf hyphens))
             (when (search "--" mount) (incf double-hyphen))
             (when (> (count #\/ mount) 3) (incf deep))
             (when (digit-char-p (char mount 8)) (incf digit-first))
             (null (mount-fault mount)))
           :cases 400))
    (true (plusp hyphens))
    (true (plusp double-hyphen))
    (true (plusp deep))
    (true (plusp digit-first))))

(define-test a-valid-mount-with-one-rejected-character-is-refused-for-its-class
  (let ((reasons '()))
    (true (check-property
           'mount-with-one-rejected-character
           (gen-tuple (paths-gen-valid-mount)
                      (gen-choice *paths-mount-insertions*)
                      (gen-integer 0 1000))
           (lambda (tuple)
             (destructuring-bind (mount choice offset) tuple
               (let* ((position (+ 1 (mod offset (length mount))))
                      (broken (paths-insert mount position (first choice))))
                 (pushnew (second choice) reasons)
                 (eq (second choice) (mount-fault broken)))))
           :cases 1500))
    (dolist (reason '(:query :fragment :percent-escape :backslash :router-syntax
                      :not-ascii :bad-segment))
      (true (member reason reasons) "reason ~S was generated" reason))))

(define-test a-valid-mount-with-a-slash-inserted-is-never-accepted-unchanged
  ;; A slash inserted at the end, or doubled, is refused for a named reason.
  (true (check-property
         'mount-with-a-slash-inserted (paths-gen-valid-mount)
         (lambda (mount)
           (and (eq :trailing-slash (mount-fault (concatenate 'string mount "/")))
                (eq :empty-segment (mount-fault (concatenate 'string mount "//x")))
                (eq :empty-segment (mount-fault (paths-insert mount 8 #\/)))))
         :cases 200)))

;;; validate-mounts, mount-map-entries, mount-of

(define-test the-empty-bindings-give-an-empty-map
  (let ((map (validate-mounts '())))
    (true (mount-map? map))
    (is equal '() (mount-map-entries map))
    (is eq nil (mount-of map :akaibu))))

(define-test mount-map-predicate-is-true-only-for-maps
  (false (mount-map? nil))
  (false (mount-map? '()))
  (false (mount-map? "/api/v1/x"))
  (false (mount-map? (parse-route-template "/a")))
  (true (mount-map? (validate-mounts '((:a . "/api/v1/a"))))))

(define-test a-valid-map-lists-its-entries-in-name-order-and-answers-mount-of
  (let ((map (validate-mounts (list (cons :shimbun "/api/v1/feeds")
                                    (cons :akaibu "/api/v1/bookmarks")
                                    (cons :tenki "/api/v1/weather/now")
                                    (cons :koseki "/api/v1/accounts")))))
    (is equal '((:akaibu . "/api/v1/bookmarks") (:koseki . "/api/v1/accounts")
                (:shimbun . "/api/v1/feeds") (:tenki . "/api/v1/weather/now"))
        (mount-map-entries map))
    (is string= "/api/v1/feeds" (mount-of map :shimbun))
    (is string= "/api/v1/weather/now" (mount-of map :tenki))
    (is eq nil (mount-of map :nothing))))

(define-test the-entries-are-sorted-by-string-less-whatever-the-input-order
  (let ((bindings (list (cons :b "/api/v1/b") (cons :aa "/api/v1/aa") (cons :a "/api/v1/a")
                        (cons :a-b "/api/v1/ab") (cons :c "/api/v1/c"))))
    (is equal '(:a :a-b :aa :b :c)
        (mapcar #'car (mount-map-entries (validate-mounts bindings))))
    (is equal '(:a :a-b :aa :b :c)
        (mapcar #'car (mount-map-entries (validate-mounts (reverse bindings)))))))

(define-test a-map-is-independent-of-its-inputs-and-its-answers
  (let* ((text (copy-seq "/api/v1/feeds"))
         (bindings (list (cons :shimbun text)))
         (map (validate-mounts bindings)))
    (setf (char text 8) #\X)
    (setf (car bindings) (cons :other "/api/v1/other"))
    (is string= "/api/v1/feeds" (mount-of map :shimbun))
    (is equal '((:shimbun . "/api/v1/feeds")) (mount-map-entries map))
    (let ((answer (mount-of map :shimbun)))
      (setf (char answer 8) #\Y)
      (is string= "/api/v1/feeds" (mount-of map :shimbun))
      (false (eq answer (mount-of map :shimbun))))
    (let ((entries (mount-map-entries map)))
      (setf (cdr (first entries)) "/api/v1/changed")
      (setf (char (cdr (first (mount-map-entries map))) 8) #\Z)
      (setf (char (cdr (first (mount-map-entries map))) 9) #\Z)
      (is equal '((:shimbun . "/api/v1/feeds")) (mount-map-entries map))
      (false (eq (first entries) (first (mount-map-entries map))))
      (false (eq (cdr (first (mount-map-entries map)))
                 (cdr (first (mount-map-entries map))))))))

(define-test validate-mounts-signals-type-error-for-bad-bindings
  (let ((count 0))
    (dolist (bindings (list :a "x" 1 '(:a) '((:a . "/api/v1/a") . 3) (list 1) (list nil)
                            (list (cons "a" "/api/v1/a")) (list (cons nil "/api/v1/a"))
                            (list (cons 'a "/api/v1/a")) (list (cons 1 "/api/v1/a"))
                            (list (cons :a "/api/v1/a") :b)
                            (list (cons :a "/api/v1/a") nil)
                            (list (cons :a "/api/v1/a") (cons nil "bad"))))
      (incf count)
      (is eq :type-error (paths-mounts-outcome bindings) "bindings number ~D" count))))

(define-test validate-mounts-signals-type-error-for-circular-bindings
  (let ((circular (list (cons :a "/api/v1/a"))))
    (setf (cdr circular) circular)
    (true (eq :type-error (paths-mounts-outcome circular)))))

(define-test type-errors-win-over-mount-faults
  (is eq :type-error (paths-mounts-outcome (list (cons :a "bad") (cons "b" "bad"))))
  (is eq :type-error (paths-mounts-outcome (list (cons :a "bad") :b))))

(define-test the-accessors-signal-type-error-for-wrong-arguments
  (let ((map (validate-mounts '((:a . "/api/v1/a")))))
    (fail (mount-map-entries nil) 'type-error)
    (fail (mount-map-entries '((:a . "/api/v1/a"))) 'type-error)
    (fail (mount-of nil :a) 'type-error)
    (fail (mount-of '((:a . "/api/v1/a")) :a) 'type-error)
    (fail (mount-of map nil) 'type-error)
    (fail (mount-of map "a") 'type-error)
    (fail (mount-of map 'a) 'type-error)
    (fail (mount-of map 1) 'type-error)))

(define-test a-mount-fault-is-reported-with-its-reason-and-capability
  (is equal '(:version-root-itself :akaibu nil)
      (paths-mounts-outcome (list (cons :akaibu "/api/v1"))))
  (is equal '(:not-a-string :akaibu nil)
      (paths-mounts-outcome (list (cons :akaibu nil))))
  (is equal '(:query :b nil)
      (paths-mounts-outcome (list (cons :a "/api/v1/a") (cons :b "/api/v1/b?")))))

(define-test every-mount-fault-reason-passes-through-validate-mounts
  (dolist (case '((:empty . "") (:not-absolute . "x") (:query . "/api/v1/x?")
                  (:fragment . "/api/v1/x#") (:percent-escape . "/api/v1/x%")
                  (:backslash . "/api/v1/x\\") (:router-syntax . "/api/v1/{x}")
                  (:trailing-slash . "/api/v1/x/") (:empty-segment . "/api/v1//x")
                  (:dot-segment . "/api/v1/..") (:bad-segment . "/api/v1/X")
                  (:outside-version-root . "/x") (:version-root-itself . "/api/v1")))
    (is equal (list (car case) :a nil)
        (paths-mounts-outcome (list (cons :a (cdr case))))
        "reason ~S" (car case))))

(define-test a-capability-bound-twice-is-reported-first
  (is equal '(:duplicate-capability :a :a)
      (paths-mounts-outcome (list (cons :a "/api/v1/x") (cons :a "/api/v1/y"))))
  (is equal '(:duplicate-capability :a :a)
      (paths-mounts-outcome (list (cons :a "/api/v1/x") (cons :a "/api/v1/x"))))
  ;; Over a mount fault of another capability, and of the same one.
  (is equal '(:duplicate-capability :b :b)
      (paths-mounts-outcome (list (cons :a "bad") (cons :b "/api/v1/x") (cons :b "/api/v1/y"))))
  (is equal '(:duplicate-capability :b :b)
      (paths-mounts-outcome (list (cons :b "bad") (cons :b "worse"))))
  ;; Over a duplicate mount and an overlap.
  (is equal '(:duplicate-capability :c :c)
      (paths-mounts-outcome (list (cons :a "/api/v1/x") (cons :b "/api/v1/x")
                                  (cons :c "/api/v1/y") (cons :c "/api/v1/z")))))

(define-test among-several-capabilities-bound-twice-the-least-name-is-reported
  (is equal '(:duplicate-capability :b :b)
      (paths-mounts-outcome (list (cons :c "/api/v1/c") (cons :c "/api/v1/c2")
                                  (cons :b "/api/v1/b") (cons :b "/api/v1/b2"))))
  (is equal '(:duplicate-capability :b :b)
      (paths-mounts-outcome (list (cons :b "/api/v1/b") (cons :b "/api/v1/b2")
                                  (cons :c "/api/v1/c") (cons :c "/api/v1/c2")))))

(define-test the-first-mount-fault-by-capability-name-is-reported
  (is equal '(:fragment :a nil)
      (paths-mounts-outcome (list (cons :b "/api/v1/b?") (cons :a "/api/v1/a#"))))
  (is equal '(:fragment :a nil)
      (paths-mounts-outcome (list (cons :a "/api/v1/a#") (cons :b "/api/v1/b?"))))
  ;; A mount fault comes before a pair fault found among the other capabilities.
  (is equal '(:version-root-itself :c nil)
      (paths-mounts-outcome (list (cons :a "/api/v1/x") (cons :b "/api/v1/x")
                                  (cons :c "/api/v1")))))

(define-test two-capabilities-with-the-same-mount-are-a-duplicate
  (is equal '(:duplicate :a :b)
      (paths-mounts-outcome (list (cons :a "/api/v1/x") (cons :b "/api/v1/x"))))
  (is equal '(:duplicate :a :b)
      (paths-mounts-outcome (list (cons :b "/api/v1/x") (cons :a "/api/v1/x")))))

(define-test an-ancestor-mount-is-an-overlap-whichever-capability-holds-it
  (is equal '(:overlap :a :b)
      (paths-mounts-outcome (list (cons :a "/api/v1/archives") (cons :b "/api/v1/archives/old"))))
  (is equal '(:overlap :a :b)
      (paths-mounts-outcome (list (cons :a "/api/v1/archives/old") (cons :b "/api/v1/archives"))))
  (is equal '(:overlap :a :b)
      (paths-mounts-outcome (list (cons :b "/api/v1/archives") (cons :a "/api/v1/archives/old")))))

(define-test mounts-that-share_only-a-string-prefix-are-accepted
  (true (mount-map? (validate-mounts (list (cons :a "/api/v1/arch")
                                           (cons :b "/api/v1/archives")))))
  (true (mount-map? (validate-mounts (list (cons :a "/api/v1/x") (cons :b "/api/v1/x-y")
                                           (cons :c "/api/v1/xy"))))))

(define-test pairs-are-looked-at-in-name-order-with-the-least-other-capability
  ;; (a b) overlap comes before (a c) duplicate.
  (is equal '(:overlap :a :b)
      (paths-mounts-outcome (list (cons :c "/api/v1/p") (cons :b "/api/v1/p/q")
                                  (cons :a "/api/v1/p"))))
  ;; (a c) is the first pair that breaks a rule.
  (is equal '(:duplicate :a :c)
      (paths-mounts-outcome (list (cons :d "/api/v1/q/r") (cons :c "/api/v1/p")
                                  (cons :b "/api/v1/q") (cons :a "/api/v1/p"))))
  ;; With a clean, the first pair is (b d).
  (is equal '(:overlap :b :d)
      (paths-mounts-outcome (list (cons :d "/api/v1/q/r") (cons :c "/api/v1/s")
                                  (cons :b "/api/v1/q") (cons :a "/api/v1/p"))))
  ;; A pair of the least capability is looked at before a later one, even
  ;; when the later pair's other capability has a lesser name than another's.
  (is equal '(:duplicate :a :d)
      (paths-mounts-outcome (list (cons :b "/api/v1/m") (cons :c "/api/v1/m")
                                  (cons :a "/api/v1/k") (cons :d "/api/v1/k")))))

(define-test the-map-copies-its-mounts-when-the-bindings-are-shared-strings
  (let* ((shared (copy-seq "/api/v1/x"))
         (map (validate-mounts (list (cons :a shared)))))
    (setf (char shared 8) #\Q)
    (is string= "/api/v1/x" (mount-of map :a))))

;;; validate-mounts: properties

(defparameter *paths-capabilities* #(:a :b :c :d :e))

(defparameter *paths-mount-pool*
  #("/api/v1/x" "/api/v1/x/y" "/api/v1/xa" "/api/v1/z" "/api/v1" "x?" "/api/v1/z/w"))

(defun paths-gen-binding-items ()
  "A generator of lists of up to six (CAPABILITY MOUNT KEY) from small
pools, so that duplicates, overlaps and faults are common; KEY orders a
permutation."
  (gen-list (lambda (source)
              (list (funcall (gen-choice *paths-capabilities*) source)
                    (funcall (gen-choice *paths-mount-pool*) source)
                    (funcall (gen-integer 0 100) source)))
            6))

(defun paths-items-bindings (items)
  "The bindings that the ITEMS, a list of lists (CAPABILITY MOUNT KEY), spell."
  (mapcar (lambda (item) (cons (first item) (copy-seq (second item)))) items))

(define-test validate-mounts-gives-the-same-condition-whatever-the-order
  (let ((counts (make-hash-table :test 'eq)))
    (true (check-property
           'validate-mounts-order-independence
           (paths-gen-binding-items)
           (lambda (items)
             (let* ((permuted (stable-sort (copy-list items) #'< :key #'third))
                    (outcome (paths-mounts-outcome (paths-items-bindings items))))
               (incf (gethash (if (consp outcome) (first outcome) outcome) counts 0))
               (and (equal outcome (paths-mounts-outcome (paths-items-bindings permuted)))
                    (equal outcome (paths-mounts-outcome
                                    (paths-items-bindings (reverse items))))
                    (or (consp outcome)
                        (equal (mount-map-entries (validate-mounts (paths-items-bindings items)))
                               (sort (paths-items-bindings items) #'string< :key #'car))))))
           :cases 1500))
    (dolist (kind '(:accepted :duplicate-capability :duplicate :overlap :not-absolute
                    :version-root-itself))
      (true (plusp (gethash kind counts 0)) "outcome ~S was generated" kind))))

;;; Route templates: literals

(define-test parse-route-template-accepts-the-templates-of-the-docstring
  (paths-template-table-check :accepted
                              '("/bookmarks" "/bookmarks/{bookmark_id}" "/sessions/current"
                                "/locations/{location_id}/forecast" "/a" "/{a}" "/a-b/c--d"
                                "/{a}/{b}" "/api" "/api/{v1}" "/{api}/v1" "/v1/api" "/9"
                                "/{a_1}" "/{sha256}" "/api/v2/x" "/x/api/v1")))

(define-test parse-route-template-signals-type-error-for-non-strings
  (paths-template-table-check :type-error (list nil t :a 1 #\/ '("/a") (vector #\/ #\a))))

(define-test template-empty-ascii-and-leading-slash
  (paths-template-table-check :empty '(""))
  (paths-template-table-check :not-ascii
                              (list (paths-chars 233) (format nil "/caf~C" (code-char 233))
                                    (format nil "a?~C" (code-char 233))
                                    (format nil "~C/" (code-char #x65E5))))
  (paths-template-table-check :no-leading-slash '("a" "a/b" "{a}" " /a" "?" "a?#" "*" "a*")))

(define-test template-query-fragment-percent-backslash-wildcard
  (paths-template-table-check :query '("/a?" "/?" "/a?b=c" "/a/?" "/a?#" "/a#?" "/a?*" "/{a}?"))
  (paths-template-table-check :fragment '("/a#" "/a#%" "/a#\\" "/a#*" "/a/#"))
  (paths-template-table-check :percent-escape '("/a%2f" "/a%" "/a%\\" "/a%*" "/a/%"))
  (paths-template-table-check :backslash '("/a\\" "/\\" "/a\\*" "/a\\/"))
  (paths-template-table-check :wildcard '("/a*" "/*" "/a/*" "/a/*/" "/a//*" "/*/b" "/{a}*"
                                          "/a*b")))

(define-test template-trailing-slash-empty-and-dot-segments
  (paths-template-table-check :trailing-slash '("/" "/a/" "/a//" "//" "/{a}/" "/a/../"
                                                "/A/"))
  (paths-template-table-check :empty-segment '("//a" "/a//b" "//.." "/{//}" "/a//{"))
  (paths-template-table-check :dot-segment '("/." "/.." "/a/." "/a/.." "/a/./b" "/{/.." "/A/.."
                                             "/./a" "/../a" "/{a}/.")))

(define-test template-bad-parameter
  (paths-template-table-check :bad-parameter
                              '("/{}" "/{a" "/a}" "/a{b}" "/{a}{b}" "/{bookmarkId}" "/{a-b}"
                                "/{{a}}" "/{a}}" "/{{a}" "/{" "/}" "/{ }" "/{a b}"
                                "/{_a}" "/{a_}" "/{a__b}" "/{1a}" "/{A}" "/{a}x" "/x{a}"
                                "/{a.b}" "/a/{a:b}" "/{a}/{" "/{a}/x}" "/{{}}" "/}{")))

(define-test template-duplicate-parameter
  (paths-template-table-check :duplicate-parameter
                              '("/{a}/{a}" "/{a}/x/{a}" "/{a_1}/{b}/{a_1}" "/x/{a}/y/{a}"
                                "/{a}/{a}/Bad" "/{a}/{a}/{x" "/api/v1/{a}/{a}")))

(define-test template-bad-literal
  (paths-template-table-check :bad-literal
                              '("/A" "/aB" "/a_b" "/_" "/a:b" "/:a" "/a.b" "/.a" "/a." "/..." "/..x"
                                "/-a" "/a-" "/-" "/--" "/a/-b" "/a-/b" "/a b" "/ " "/a,b" "/a=b"
                                "/a'b" "/a@b" "/Bad/{a}x" "/x/Bad")))

(define-test template-control-characters-are-bad-literals
  (dolist (code '(0 9 10 13 31 127))
    (is eq :bad-literal (paths-template-outcome (format nil "/a~Cb" (code-char code)))
        "code ~D" code)))

(define-test template-includes-version-root
  (paths-template-table-check :includes-version-root
                              '("/api/v1" "/api/v1/x" "/api/v1/{a}" "/api/v1/x/y")))

(define-test template-orders-faults-per-segment-from-the-left
  (is eq :bad-literal (paths-template-outcome "/Bad/{a}x"))
  (is eq :bad-parameter (paths-template-outcome "/{a}x/Bad"))
  (is eq :duplicate-parameter (paths-template-outcome "/{a}/{a}/Bad"))
  (is eq :bad-literal (paths-template-outcome "/{a}/Bad/{a}"))
  (is eq :bad-literal (paths-template-outcome "/Bad/{a}/{a}"))
  (is eq :bad-parameter (paths-template-outcome "/x/{a}b/{a}/{a}"))
  (is eq :bad-literal (paths-template-outcome "/api/v1/A"))
  (is eq :bad-parameter (paths-template-outcome "/api/v1/{A}"))
  (is eq :duplicate-parameter (paths-template-outcome "/api/v1/{a}/{a}"))
  (is eq :includes-version-root (paths-template-outcome "/api/v1/{a}")))

(define-test template-orders-whole-string-faults-as-documented
  (is eq :not-ascii (paths-template-outcome (format nil "x?~C" (code-char 233))))
  (is eq :no-leading-slash (paths-template-outcome "x?"))
  (is eq :query (paths-template-outcome "/a#?"))
  (is eq :fragment (paths-template-outcome "/a%#"))
  (is eq :percent-escape (paths-template-outcome "/a\\%"))
  (is eq :backslash (paths-template-outcome "/a*\\"))
  (is eq :wildcard (paths-template-outcome "/a*/"))
  (is eq :trailing-slash (paths-template-outcome "/a//"))
  (is eq :empty-segment (paths-template-outcome "/a//.."))
  (is eq :dot-segment (paths-template-outcome "/{/.."))
  (is eq :bad-parameter (paths-template-outcome "/{a/A")))

;;; Route templates: accessors

(define-test template-accessors-answer-the-docstring-examples
  (let ((template (parse-route-template "/locations/{location_id}/forecast")))
    (true (route-template? template))
    (is string= "/locations/{location_id}/forecast" (template-string template))
    (is equal '("locations" (:parameter "location_id") "forecast") (template-segments template))
    (is equal '("location_id") (template-parameter-names template))
    (is string= "/locations/{}/forecast" (template-structural-key template)))
  (let ((template (parse-route-template "/bookmarks/{bookmark_id}")))
    (is string= "/bookmarks/{}" (template-structural-key template)))
  (let ((template (parse-route-template "/sessions/current")))
    (is equal '() (template-parameter-names template))
    (is string= "/sessions/current" (template-structural-key template))))

(define-test template-predicate-is-true-only-for-templates
  (false (route-template? nil))
  (false (route-template? "/a"))
  (false (route-template? (validate-mounts '()))))

(define-test structural-keys-erase-names-and-keep-the-shape
  (flet ((key (text) (template-structural-key (parse-route-template text))))
    (is string= (key "/a/{x}") (key "/a/{y}"))
    (is string= (key "/{a}/{b}") (key "/{b}/{a}"))
    (is string= (key "/{a}/{b}") (key "/{x_1}/{y_2}"))
    (is string= "/{}/{}" (key "/{a}/{b}"))
    (false (string= (key "/a/b") (key "/a/{b}")))
    (false (string= (key "/a/{b}") (key "/{a}/b")))
    (false (string= (key "/a/{b}") (key "/a/{b}/c")))
    (false (string= (key "/a") (key "/b")))
    (false (string= (key "/{a}") (key "/a")))))

(define-test template-accessors-return-fresh-values
  (let* ((text (copy-seq "/a/{b_c}/d"))
         (template (parse-route-template text)))
    (setf (char text 1) #\Z)
    (is string= "/a/{b_c}/d" (template-string template))
    (let ((string (template-string template)))
      (setf (char string 1) #\Q)
      (is string= "/a/{b_c}/d" (template-string template)))
    (let ((segments (template-segments template)))
      (setf (char (first segments) 0) #\Q)
      (setf (char (second (second segments)) 0) #\Q)
      (setf (second (second segments)) "zzz")
      (setf (second segments) :gone)
      (is equal '("a" (:parameter "b_c") "d") (template-segments template))
      (false (eq (second (template-segments template)) (second (template-segments template))))
      (false (eq (first (template-segments template)) (first (template-segments template))))
      (false (eq (second (second (template-segments template)))
                 (second (second (template-segments template))))))
    (let ((names (template-parameter-names template)))
      (setf (char (first names) 0) #\Q)
      (is equal '("b_c") (template-parameter-names template))
      (false (eq (first names) (first (template-parameter-names template)))))
    (let ((key (template-structural-key template)))
      (setf (char key 1) #\Q)
      (is string= "/a/{}/d" (template-structural-key template)))))

(define-test template-accessors-signal-type-error-for-other-values
  (dolist (value (list nil "/a" :a 1 (validate-mounts '()) '("a")))
    (fail (template-string value) 'type-error)
    (fail (template-segments value) 'type-error)
    (fail (template-parameter-names value) 'type-error)
    (fail (template-structural-key value) 'type-error)))

;;; Route templates: properties

(defun paths-gen-template-specs ()
  "A generator of valid templates as lists of one to four specs: a literal
string or (:PARAMETER name). Parameter names are unique."
  (lambda (source)
    (let ((count (funcall (gen-integer 1 4) source)))
      (mapcar (lambda (index)
                (if (funcall (gen-choice '(t nil)) source)
                    (list :parameter
                          (format nil "p~A_~D" (funcall (paths-gen-word) source) index))
                    (funcall (paths-gen-kebab) source)))
              (alexandria:iota count)))))

(defun paths-specs-text (specs &optional (parameter-format "{~A}"))
  "The text of SPECS, with PARAMETER-FORMAT for a parameter's name."
  (with-output-to-string (stream)
    (dolist (spec specs)
      (write-char #\/ stream)
      (if (stringp spec)
          (write-string spec stream)
          (format stream parameter-format (second spec))))))

(define-test every-valid-template-is-accepted-and-reads-back
  (let ((with-parameter 0) (without-parameter 0) (literal 0) (several 0))
    (true (check-property
           'valid-templates-read-back (paths-gen-template-specs)
           (lambda (specs)
             (let* ((text (paths-specs-text specs))
                    (template (parse-route-template text))
                    (names (mapcar #'second (remove-if #'stringp specs))))
               (if names (incf with-parameter) (incf without-parameter))
               (when (some #'stringp specs) (incf literal))
               (when (> (length specs) 1) (incf several))
               (and (string= text (template-string template))
                    (equal specs (template-segments template))
                    (equal names (template-parameter-names template))
                    (string= (paths-specs-text specs "{}") (template-structural-key template))
                    (route-template? template))))
           :cases 500))
    (true (plusp with-parameter))
    (true (plusp without-parameter))
    (true (plusp literal))
    (true (plusp several))))

(defparameter *paths-template-insertions*
  (list (list #\? :query) (list #\# :fragment) (list #\% :percent-escape)
        (list #\\ :backslash) (list #\* :wildcard)
        (list (code-char 233) :not-ascii) (list (code-char #x1F4D3) :not-ascii)
        (list #\{ :bad-parameter) (list #\} :bad-parameter)
        (list #\A :segment) (list #\: :segment) (list #\. :segment)
        (list #\Space :segment) (list #\Tab :segment) (list (code-char 0) :segment)
        (list (code-char 127) :segment) (list #\, :segment))
  "(CHARACTER REASON): inserting CHARACTER anywhere after the first slash
of a valid template gives REASON (an underscore is left out: it can keep a
parameter name valid), or for :SEGMENT :BAD-PARAMETER when it
lands in a parameter's segment and :BAD-LITERAL when it lands in a literal.")

(defun paths-insertion-segment-index (text position)
  "The zero-based index of the segment of TEXT that an insertion before
POSITION lands in."
  (1- (count #\/ text :end position)))

(define-test a-valid-template-with-one-rejected-character-is-refused-for-its-class
  (let ((reasons '()))
    (true (check-property
           'template-with-one-rejected-character
           (gen-tuple (paths-gen-template-specs) (gen-choice *paths-template-insertions*)
                      (gen-integer 0 1000))
           (lambda (tuple)
             (destructuring-bind (specs choice offset) tuple
               (let* ((text (paths-specs-text specs))
                      (position (+ 1 (mod offset (length text))))
                      (broken (paths-insert text position (first choice)))
                      (segment (nth (paths-insertion-segment-index text position) specs))
                      (expected (if (eq :segment (second choice))
                                    (if (stringp segment) :bad-literal :bad-parameter)
                                    (second choice))))
                 (pushnew (if (eq :segment (second choice))
                              (if (stringp segment) :bad-literal :bad-parameter)
                              (second choice))
                          reasons)
                 (eq expected (paths-template-outcome broken)))))
           :cases 2000))
    (dolist (reason '(:query :fragment :percent-escape :backslash :wildcard :not-ascii
                      :bad-parameter :bad-literal))
      (true (member reason reasons) "reason ~S was generated" reason))))

(define-test a-valid-template-with-a-trailing-or-doubled-slash-is-refused
  (true (check-property
         'template-with-a-slash-inserted (paths-gen-template-specs)
         (lambda (specs)
           (let ((text (paths-specs-text specs)))
             (and (eq :trailing-slash (paths-template-outcome (concatenate 'string text "/")))
                  (eq :empty-segment (paths-template-outcome (concatenate 'string text "//x")))
                  (eq :empty-segment (paths-template-outcome (paths-insert text 1 #\/))))))
         :cases 200)))

(define-test a-template-with-a-repeated-parameter-name-is-refused
  (true (check-property
         'template-with-a-repeated-name (paths-gen-template-specs)
         (lambda (specs)
           (let ((repeated (list :parameter "same_1")))
             (eq :duplicate-parameter
                 (paths-template-outcome
                  (paths-specs-text (append (list repeated) specs (list repeated)))))))
         :cases 100)))
