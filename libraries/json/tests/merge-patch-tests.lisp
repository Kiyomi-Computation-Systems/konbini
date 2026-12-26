(in-package #:konbini.lib.json.tests)

;;;; Helpers of this file are prefixed MERGE-.
;;;;
;;;; JSON Merge Patch (RFC 7396; ADR 0003, "Merge Patch") and the equality of
;;;; two transport values that the unchanged-patch check needs.

(defun merge-read (text)
  (parse-json (sb-ext:string-to-octets text :external-format :utf-8)))

(defun merge-applied (target patch)
  (write-json (merge-patch (merge-read target) (merge-read patch))))

(define-test merge-patch-cases-of-rfc-7396
  "The examples of RFC 7396, appendix A, whose patch is an object."
  (dolist (case '(("{\"a\":\"b\"}" "{\"a\":\"c\"}" "{\"a\":\"c\"}")
                  ("{\"a\":\"b\"}" "{\"b\":\"c\"}" "{\"a\":\"b\",\"b\":\"c\"}")
                  ("{\"a\":\"b\"}" "{\"a\":null}" "{}")
                  ("{\"a\":\"b\",\"b\":\"c\"}" "{\"a\":null}" "{\"b\":\"c\"}")
                  ("{\"a\":[\"b\"]}" "{\"a\":\"c\"}" "{\"a\":\"c\"}")
                  ("{\"a\":\"c\"}" "{\"a\":[\"b\"]}" "{\"a\":[\"b\"]}")
                  ("{\"a\":{\"b\":\"c\"}}" "{\"a\":{\"b\":\"d\",\"c\":null}}" "{\"a\":{\"b\":\"d\"}}")
                  ("{\"a\":[{\"b\":\"c\"}]}" "{\"a\":[1]}" "{\"a\":[1]}")
                  ("{\"e\":null}" "{\"a\":1}" "{\"e\":null,\"a\":1}")
                  ("[1,2]" "{\"a\":\"b\",\"c\":null}" "{\"a\":\"b\"}")
                  ("{}" "{\"a\":{\"bb\":{\"ccc\":null}}}" "{\"a\":{\"bb\":{}}}")
                  ("\"text\"" "{\"a\":1}" "{\"a\":1}")
                  ("{\"a\":1,\"b\":2,\"c\":3}" "{\"b\":9}" "{\"a\":1,\"b\":9,\"c\":3}")
                  ("{\"a\":[1,null]}" "{}" "{\"a\":[1,null]}")))
    (destructuring-bind (target patch result) case
      (is string= result (merge-applied target patch)))))

(define-test merge-patch-changes-no-argument
  (let ((target (merge-read "{\"a\":{\"b\":1,\"c\":2}}"))
        (patch (merge-read "{\"a\":{\"b\":null}}")))
    (merge-patch target patch)
    (is string= "{\"a\":{\"b\":1,\"c\":2}}" (write-json target))
    (is string= "{\"a\":{\"b\":null}}" (write-json patch))))

(define-test merge-patch-takes-an-object-as-the-patch
  "ADR 0003: the patch is an object. RFC 7396 would let an array or a scalar
replace the whole resource."
  (dolist (patch (list (json-array) (json-array 1) "a" 1 :null :true))
    (fail (merge-patch (json-object "a" 1) patch) type-error))
  (fail (merge-patch (json-object) nil) type-error)
  (fail (merge-patch nil (json-object)) type-error))

(defun merge-nested (depth leaf)
  "LEAF inside DEPTH objects."
  (let ((value leaf))
    (dotimes (index depth value)
      (setf value (json-object "a" value)))))

(define-test merge-patch-at-the-greatest-depth
  (let ((deepest (merge-nested +json-max-depth+ 1)))
    (true (json-equal? deepest (merge-patch deepest deepest)))
    (true (json-value? (merge-patch (json-object) deepest))))
  ;; one level deeper is no transport value and is refused, not recursed into
  (fail (merge-patch (json-object) (merge-nested (1+ +json-max-depth+) 1)) type-error))

(define-test merge-equality-of-two-values
  (true (json-equal? (merge-read "{\"a\":1,\"b\":[1,2]}") (merge-read "{\"b\":[1,2],\"a\":1}")))
  (true (json-equal? "x" (copy-seq "x")))
  (true (json-equal? 1 1.0d0))
  (true (json-equal? :null :null))
  (false (json-equal? (merge-read "[1,2]") (merge-read "[2,1]")))
  (false (json-equal? (merge-read "[1]") (merge-read "[1,1]")))
  (false (json-equal? (merge-read "{\"a\":1}") (merge-read "{\"a\":1,\"b\":1}")))
  (false (json-equal? (merge-read "{\"a\":1,\"b\":1}") (merge-read "{\"a\":1}")))
  (false (json-equal? (merge-read "{\"a\":null}") (merge-read "{}")))
  (false (json-equal? (merge-read "{\"a\":1}") (merge-read "{\"b\":1}")))
  (false (json-equal? "a" "A"))
  (false (json-equal? :null :false))
  (false (json-equal? "1" 1))
  (false (json-equal? (json-array) (json-object)))
  (false (json-equal? 10000000000000001 1d16)))

(define-test merge-a-patch-that-changes-nothing-is-told
  (let ((target (merge-read "{\"a\":1,\"b\":{\"c\":[1]},\"d\":\"x\"}")))
    (dolist (text '("{}" "{\"a\":1}" "{\"b\":{\"c\":[1]}}" "{\"b\":{}}" "{\"zz\":null}"
                    "{\"d\":\"x\",\"a\":1}"))
      (false (merge-patch-changes? target (merge-read text))))
    (dolist (text '("{\"a\":2}" "{\"a\":null}" "{\"b\":{\"c\":[]}}" "{\"e\":1}" "{\"b\":{\"e\":{}}}"))
      (true (merge-patch-changes? target (merge-read text))))))

(define-test merge-equality-of-a-value-with-itself-does-not-walk-it
  "A value that shares parts has 2 ** 60 paths."
  (let ((value (json-array)))
    (dotimes (index 60)
      (setf value (json-array value value)))
    (is eq :equal (handler-case (sb-ext:with-timeout 5
                                  (and (json-equal? value value) :equal))
                    (sb-ext:timeout () :timed-out)))))
