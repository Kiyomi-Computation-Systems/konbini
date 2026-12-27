(in-package #:konbini.lib.openapi)

;;;; The pinned official OpenAPI schema (libraries/openapi/schema/) and the
;;;; structural check of a document against it (ADR 0008, "Composition and
;;;; boot contract", step 5). The schema's text is compiled into this file:
;;;; the built executable reads no file to have it.

(alexandria:define-constant +official-schema-name+ "oas-3.1-schema-2025-09-15.json"
  :test #'string=
  :documentation "The name of the committed copy, in libraries/openapi/schema/.")

(alexandria:define-constant +official-schema-digest+
    "d0a3955182364c7b5fdebfd0583ecad259a870b4a2fe86a1b0fe8785f8224fed"
  :test #'string=
  :documentation "The SHA-256 of the committed copy's octets, in lower-case
hexadecimal, as libraries/openapi/schema/README.org records it.")

(defmacro %compiled-in-octets (name)
  "The octets of the file NAME of libraries/openapi/schema/, read when this file
is compiled and part of what is compiled."
  (let ((path (merge-pathnames (concatenate 'string "../schema/" (symbol-value name))
                               (or *compile-file-truename* *load-truename*))))
    (with-open-file (in path :element-type '(unsigned-byte 8))
      (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
        (read-sequence octets in)
        `(coerce ,octets '(simple-array (unsigned-byte 8) (*)))))))

(defparameter *official-schema-octets* (%compiled-in-octets +official-schema-name+)
  "The committed copy of the official schema, as it was when this file was
compiled.")

(defparameter *official-schema* (parse-json *official-schema-octets*))

(defun official-schema ()
  "The pinned official schema as a transport value: what PARSE-JSON reads
from the committed copy, whose octets were compiled into this library and
whose SHA-256 is +OFFICIAL-SCHEMA-DIGEST+. Reads no file when called."
  *official-schema*)

(defun check-structure (document)
  "DOCUMENT, a transport value, when it holds to the official schema;
otherwise signal STRUCTURE-INVALID with reason :STRUCTURE, the instance
pointer of the first violation VALIDATE answers as its pointer and that
violation's schema pointer as its detail. DOCUMENT that is no transport
value is a TYPE-ERROR by CHECK-TYPE.

The official schema says nothing of a Schema Object but that it is an object
or a boolean: what a Schema Object may hold is CHECK-SCHEMA's to say, under
the :FRAGMENT profile."
  (check-type document (satisfies json-value?))
  (let ((violations (validate (official-schema) "" document :official)))
    (unless (endp violations)
      (error 'structure-invalid
             :reason :structure
             :pointer (violation-instance-pointer (first violations))
             :detail (violation-schema-pointer (first violations))))
    document))
