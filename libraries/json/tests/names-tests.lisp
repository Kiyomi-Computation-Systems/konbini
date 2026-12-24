(in-package #:konbini.lib.json.tests)

(defun names-alphabet-string (characters)
  "A fresh string of the list CHARACTERS."
  (coerce characters 'string))

(defun names-reference? (string)
  "An independent statement of the snake_case rule: split at underscores
and demand every word be non-empty ASCII lowercase letters and digits, the
first word starting with a letter."
  (labels ((split (position start words)
             (cond ((= position (length string))
                    (reverse (cons (subseq string start position) words)))
                   ((char= #\_ (char string position))
                    (split (1+ position) (1+ position)
                           (cons (subseq string start position) words)))
                   (t (split (1+ position) start words))))
           (word? (word)
             (and (plusp (length word))
                  (every (lambda (c) (find c "abcdefghijklmnopqrstuvwxyz0123456789")) word))))
    (and (plusp (length string))
         (find (char string 0) "abcdefghijklmnopqrstuvwxyz")
         (every #'word? (split 0 0 '())))))

(define-test snake-case-accepts-the-names-of-the-docstring
  (dolist (name '("created_at" "next_cursor" "api_token" "sha256" "page_2"))
    (is eq t (snake-case-name? name))))

(define-test snake-case-refuses-the-non-names-of-the-docstring
  (dolist (name (list "" "Created_at" "createdAt" "_id" "id_" "a__b" "2fa" "a-b"
                      (format nil "caf~C" (code-char #xe9))
                      (format nil "a~C" (code-char #x430))))
    (is eq nil (snake-case-name? name))))

(define-test snake-case-handles-short-and-digit-words
  (is eq t (snake-case-name? "a"))
  (is eq nil (snake-case-name? "9"))
  (is eq nil (snake-case-name? "_"))
  (is eq t (snake-case-name? "a_9"))
  (is eq t (snake-case-name? "a9_9b_c"))
  (is eq t (snake-case-name? "page_2"))
  (is eq nil (snake-case-name? "page__2"))
  (is eq nil (snake-case-name? "page_2_")))

(define-test snake-case-refuses-uppercase-and-other-characters
  (dolist (name (list "aB" "Ab" "a_B" "A" "a b" " a" "a " "a-b" "a.b"
                      (format nil "a~C" #\Newline) (format nil "a~C" #\Tab)
                      (format nil "a~C" (code-char 0))
                      (format nil "a~C" (code-char #x660))
                      (format nil "a~C" (code-char #xff11))
                      (format nil "a_~C" (code-char #x966))
                      (format nil "a~C" (code-char #x6f0))
                      (format nil "~Ca" (code-char #x660))
                      (format nil "a_~C" (code-char #xff21))))
    (is eq nil (snake-case-name? name))))

(define-test snake-case-never-signals-and-refuses-non-strings
  (dolist (value (list nil t 'abc :abc 1 1.5d0 #\a '() '("a") #(#\a) (vector 1 2)
                       (make-array 1 :element-type 'bit :initial-element 0)
                       (make-hash-table) #'car))
    (is eq nil (snake-case-name? value))))

(define-test snake-case-reads-only-the-active-part-of-a-string
  (let ((good-then-bad (make-array 5 :element-type 'character :fill-pointer 2
                                     :initial-contents "ab-Z!"))
        (bad-active (make-array 5 :element-type 'character :fill-pointer 3
                                  :initial-contents "ab-Z!"))
        (adjustable (make-array 3 :element-type 'character :adjustable t
                                  :initial-contents "a_b"))
        (base (coerce "a_b" 'simple-base-string))
        (empty (make-array 4 :element-type 'character :fill-pointer 0
                             :initial-contents "abcd")))
    (is eq t (snake-case-name? good-then-bad))
    (is eq nil (snake-case-name? bad-active))
    (is eq t (snake-case-name? adjustable))
    (is eq t (snake-case-name? base))
    (is eq nil (snake-case-name? empty))
    (is string= "ab" (coerce good-then-bad 'simple-string))))

(define-test snake-case-agrees-with-an-independent-checker
  (let ((accepted 0) (refused 0))
    (true (check-property
           "snake-case-name? against the reference"
           (gen-list (gen-choice '(#\a #\b #\9 #\_ #\A #\-)) 6)
           (lambda (characters)
             (let* ((string (names-alphabet-string characters))
                    (answer (snake-case-name? string)))
               (if answer (incf accepted) (incf refused))
               (eq (and (names-reference? string) t) answer)))
           :cases 2000))
    (true (> accepted 100))
    (true (> refused 100))))
