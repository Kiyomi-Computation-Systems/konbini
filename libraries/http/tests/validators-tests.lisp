(in-package #:konbini.lib.http.tests)

;;;; Helpers of this file are prefixed VALIDATORS-.
;;;;
;;;; Entity tags, If-None-Match and 304 (ADR 0003, "Validators"; RFC 9110,
;;;; 13.1.2), 201 with Location and 204 (ADR 0003, "Successful statuses").

(defun validators-tag () (make-entity-tag "bookmark" "7" 3))

(define-test validators-a-tag-is-strong-quoted-and-opaque
  (let ((tag (validators-tag)))
    (true (char= #\" (char tag 0)))
    (true (char= #\" (char tag (1- (length tag)))))
    (is = 45 (length tag))
    (false (search "bookmark" tag))
    (is equal tag (validators-tag))
    (false (equal tag (make-entity-tag "bookmark" "7" 4)))
    (false (equal tag (make-entity-tag "bookmark" "73")))
    (false (equal (make-entity-tag "ab" "c") (make-entity-tag "a" "bc")))
    ;; a part cannot spell the boundary of the next one
    (false (equal (make-entity-tag "as:b" "c") (make-entity-tag "a" "bs:c")))
    (false (equal (make-entity-tag "a" "b") (make-entity-tag "asb")))
    (false (equal (make-entity-tag "1") (make-entity-tag 1))))
  (fail (make-entity-tag) type-error)
  (fail (make-entity-tag 1.5d0) type-error))

(defun validators-matches? (&rest values)
  (if-none-match? (mapcar (lambda (value) (cons "if-none-match" value)) values)
                  "\"abc\""))

(define-test validators-if-none-match
  (true (validators-matches? "\"abc\""))
  (true (validators-matches? "\"x\", \"abc\""))
  (true (validators-matches? "\"x\" ,\"abc\",\"y\""))
  (true (validators-matches? "\"x\"" "\"abc\""))
  (true (validators-matches? "*"))
  (true (validators-matches? " * "))
  ;; RFC 9110, 13.1.2: If-None-Match uses the weak comparison
  (true (validators-matches? "W/\"abc\""))
  (false (validators-matches?))
  (false (validators-matches? ""))
  (false (validators-matches? "\"ab\""))
  (false (validators-matches? "\"ABC\""))
  (false (validators-matches? "abc"))
  (false (validators-matches? "w/\"abc\""))
  (false (validators-matches? "\"abc"))
  ;; a comma inside quotes is part of the tag
  (false (validators-matches? "\"x,\"abc\",y\""))
  ;; an element that is no tag is passed over
  (true (validators-matches? "junk, \"abc\""))
  (false (if-none-match? '(("if-match" . "\"abc\"")) "\"abc\"")))

(define-test validators-a-retrieval-answers-304-with-the-tag-and-no-body
  (let ((headers '(:cache-control "private, no-store" :vary "Accept")))
    (is equal (list 304 (list* :etag "\"abc\"" headers) nil)
        (retrieval-response '(("if-none-match" . "\"abc\"")) "\"abc\"" headers "body"))
    (is equal (list 200 (list* :etag "\"abc\"" headers) "body")
        (retrieval-response '(("if-none-match" . "\"z\"")) "\"abc\"" headers "body"))
    (is equal (list 200 (list :etag "\"abc\"") "body")
        (retrieval-response '() "\"abc\"" '() "body"))))

(defun validators-builder (path) (concatenate 'string "/api/v1/things" path))

(define-test validators-creation-is-201-with-a-location-from-the-builder
  (is equal '(201 (:location "/api/v1/things/items/1") "body")
      (created-response #'validators-builder "/items/1" "body"))
  (is equal '(201 (:location "/api/v1/things/items/1" :etag "\"t\"" :cache-control "no-store") "body")
      (created-response #'validators-builder "/items/1" "body"
                        :entity-tag "\"t\"" :headers '(:cache-control "no-store"))))

(define-test validators-no-content-is-204-with-nothing
  (is equal '(204 () nil) (no-content-response)))

(define-test validators-no-content-response-takes-headers
  (is equal '(204 (:etag "\"v2\"") nil) (no-content-response :entity-tag "\"v2\""))
  (is equal '(204 (:etag "\"v2\"" :x-a "b") nil)
      (no-content-response :entity-tag "\"v2\"" :headers '(:x-a "b")))
  (is equal '(204 (:x-a "b") nil) (no-content-response :headers '(:x-a "b")))
  (fail (no-content-response :entity-tag 2) type-error)
  (fail (no-content-response :headers "x") type-error))

(define-test validators-the-first-of-several-if-none-match-lines-counts
  (true (validators-matches? "\"abc\"" "\"x\"")))

(define-test validators-a-tab-is-white-space-in-if-none-match
  (let ((tab (string #\Tab)))
    (true (validators-matches? (concatenate 'string "\"x\"," tab "\"abc\"")))
    (true (validators-matches? (concatenate 'string tab "*" tab)))))

(define-test validators-a-tag-takes-no-surrogate
  (fail (make-entity-tag (string (code-char #xD800))) type-error))

(define-test validators-the-path-of-a-location-is-safe-in-a-uri
  (is equal "/api/v1/things/a-b._~!$&'()*+,;=:@/%2F%c3%a9"
      (second (second (created-response #'validators-builder
                                        "/a-b._~!$&'()*+,;=:@/%2F%c3%a9" nil))))
  (dolist (path (list "/é" "/a%b" "/a%4" "/a%zz" "/a%" "/a b" "/a?b" "/a#b" "/a\"b" "/a<b"
                      (format nil "/a~C~Cb" #\Return #\Linefeed)
                      (format nil "/a~Cb" (code-char 0))))
    (fail (created-response #'validators-builder path nil) type-error))
  (let ((report (handler-case (created-response #'validators-builder "/private-token é" nil)
                  (type-error (condition) (princ-to-string condition)))))
    (true (stringp report))
    (false (search "private-token" (if (stringp report) report "")))))

;;; If-Match (ADR 0003, "Validators"; RFC 9110, 13.1.1; the owner's decision 36
;;; of Phase 2)

(defun validators-if-match? (value &optional (tag "\"abc\""))
  (if-match? (list (cons "if-match" value)) tag))

(define-test validators-if-match-takes-neither-a-star-nor-a-weak-tag
  ;; The starting test of Phase 3, WP8.
  (false (validators-if-match? "*"))
  (false (validators-if-match? "W/\"abc\""))
  (is eq t (validators-if-match? "\"abc\"")))

(define-test validators-if-match-reads-a-list-of-tags
  (dolist (value '("\"x\", \"abc\"" "\"abc\",\"x\"" "\"x\" ,\"abc\" , \"y\"" " \"abc\" "
                   ;; empty elements, which RFC 9110 (5.6.1) has a reader accept
                   ",\"abc\"" "\"x\",, \"abc\"," 
                   ;; a weak tag in the list spoils nothing
                   "W/\"abc\", \"abc\"" "\"abc\", W/\"x\""
                   ;; a comma and a star inside quotes are part of a tag
                   "\"a,*,b\", \"abc\"" "\"\", \"abc\""))
    (is eq t (validators-if-match? value) "If-Match ~S" value))
  (is eq t (validators-if-match? (format nil "\"x\",~C\"abc\"~:*~C" #\Tab)))
  (is eq t (validators-if-match? "\"a,b\"" "\"a,b\""))
  (is eq t (validators-if-match? "\"é!#~\"" "\"é!#~\""))
  (dolist (value '("\"x\"" "\"x\", \"y\"" "\"x,\"" "\"x,abc,y\"" "\"\""))
    (false (validators-if-match? value) "If-Match ~S" value)))

(define-test validators-a-star-in-a-list-spoils-if-match
  (dolist (value '("*, \"abc\"" "\"abc\", *" "\"abc\",*,\"x\"" "\"abc\"*" " * " "*,*"))
    (false (validators-if-match? value) "If-Match ~S" value)))

(define-test validators-if-match-compares-octet-for-octet
  (dolist (value '("\"ABC\"" "\"Abc\"" "\" abc\"" "\"abc \"" "\"abcd\"" "\"ab\"" "abc"))
    (false (validators-if-match? value) "If-Match ~S" value)))

(define-test validators-a-malformed-if-match-matches-nothing
  (dolist (value '("" " " "," "\"" "\"abc" "abc\"" "\"abc\", \"x" "\"x, \"abc\"" "\"abc\" x"
                   "x, \"abc\"" "\"abc\"\"abc\"" "\"abc\" \"x\"" "\"a b\", \"abc\""
                   "\"abc\", \"a b\"" "w/\"x\", \"abc\"" "W/, \"abc\"" "W/ \"x\", \"abc\""
                   "W\"x\", \"abc\"" "\"abc\", W/" "\"abc\"; \"x\""))
    (false (validators-if-match? value) "If-Match ~S" value))
  (dolist (code '(0 9 10 31 127))
    (false (validators-if-match? (format nil "\"a~Cb\", \"abc\"" (code-char code)))
           "a tag with the character ~D" code)))

(define-test validators-a-current-tag-that-is-weak-or-absent-is-never-matched
  (dolist (value '("W/\"abc\"" "\"abc\"" "*" "W/\"abc\", \"abc\""))
    (false (validators-if-match? value "W/\"abc\"") "If-Match ~S" value)
    (false (validators-if-match? value nil) "If-Match ~S, no current tag" value))
  (false (validators-if-match? "" "")))

(define-test validators-several-if-match-lines-are-one-list
  (flet ((match? (&rest values)
           (if-match? (mapcar (lambda (value) (cons "if-match" value)) values) "\"abc\"")))
    (false (match?))
    (true (match? "\"x\"" "\"abc\""))
    (true (match? "\"abc\"" "\"x\""))
    (false (match? "\"abc\"" "*")))
  (false (if-match? '(("if-none-match" . "\"abc\"")) "\"abc\""))
  (fail (if-match? "x" "\"abc\"") type-error)
  (fail (if-match? '() 1) type-error))
