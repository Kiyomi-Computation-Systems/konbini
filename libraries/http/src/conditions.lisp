(in-package #:konbini.lib.http)

(define-condition http-surface-error (error) ()
  (:documentation "The parent of every condition this library signals for a
mount, a template, a manifest or a composition that the records refuse. Each
is a fault of configuration or of a provider's code, found before the
listener starts; none is ever the answer to a request."))

(define-condition mount-invalid (http-surface-error)
  ((reason :initarg :reason :initform :unspecified :reader mount-invalid-reason)
   (capability :initarg :capability :initform nil :reader mount-invalid-capability)
   (other-capability :initarg :other-capability :initform nil
                     :reader mount-invalid-other-capability))
  (:report (lambda (condition stream)
             (format stream "The mount of capability ~(~A~) is refused (~(~A~))~@[; the other capability is ~(~A~)~]."
                     (mount-invalid-capability condition)
                     (mount-invalid-reason condition)
                     (mount-invalid-other-capability condition))))
  (:documentation "A configured mount is refused. REASON is one of the
keywords MOUNT-FAULT answers, or :DUPLICATE-CAPABILITY, :DUPLICATE or
:OVERLAP, for which OTHER-CAPABILITY names the second capability. The
report names capabilities and the reason, never the mount's text."))

(define-condition template-invalid (http-surface-error)
  ((reason :initarg :reason :initform :unspecified :reader template-invalid-reason)
   (position :initarg :position :initform nil :reader template-invalid-position))
  (:report (lambda (condition stream)
             (format stream "The route template is refused (~(~A~))~@[ at operation ~D~]."
                     (template-invalid-reason condition)
                     (template-invalid-position condition))))
  (:documentation "A mount-relative route template is refused. REASON is one
of the keywords PARSE-ROUTE-TEMPLATE lists. POSITION is the zero-based index
of the operation whose template it was when READ-ROUTE-MANIFEST found it, and
NIL when PARSE-ROUTE-TEMPLATE was called directly."))

(define-condition manifest-invalid (http-surface-error)
  ((reason :initarg :reason :initform :unspecified :reader manifest-invalid-reason)
   (position :initarg :position :initform nil :reader manifest-invalid-position))
  (:report (lambda (condition stream)
             (format stream "The route manifest is refused (~(~A~))~@[ at operation ~D~]."
                     (manifest-invalid-reason condition)
                     (manifest-invalid-position condition))))
  (:documentation "A route manifest's data is refused. REASON is one of the
keywords READ-ROUTE-MANIFEST lists; POSITION is the zero-based index of the
operation at fault, or NIL when the fault is not in one operation."))

(define-condition composition-invalid (http-surface-error)
  ((reason :initarg :reason :initform :unspecified :reader composition-invalid-reason)
   (operations :initarg :operations :initform '() :reader %composition-invalid-operations)
   (capabilities :initarg :capabilities :initform '()
                 :reader %composition-invalid-capabilities))
  (:report (lambda (condition stream)
             (format stream "The route table is refused (~(~A~))~@[; operations ~{~A~^, ~}~]~@[; capabilities ~{~(~A~)~^, ~}~]."
                     (composition-invalid-reason condition)
                     (composition-invalid-operations condition)
                     (composition-invalid-capabilities condition))))
  (:documentation "Mounts and manifests do not compose into one route
table. REASON is one of the keywords COMPOSE-ROUTE-TABLE lists; OPERATIONS
is a fresh list of the operation identifiers at fault (strings), in
ascending STRING< order, or the empty list when no operation is at fault.
CAPABILITIES is a fresh list of the capabilities at fault, each once, in
ascending order of their names (STRING<): for :DUPLICATE-CAPABILITY those
with two manifests, for :UNMOUNTED-CAPABILITY those with a manifest and no
mount, for :GROUP-WITHOUT-CAPABILITY those with a group and no manifest, and the
empty list for every other reason. The two readers return a
fresh list on every call."))

(defun composition-invalid-operations (condition)
  "The operation identifiers at fault in CONDITION, a COMPOSITION-INVALID, as
a fresh list, in ascending STRING< order."
  (check-type condition composition-invalid)
  (copy-list (%composition-invalid-operations condition)))

(defun composition-invalid-capabilities (condition)
  "The capabilities at fault in CONDITION, a COMPOSITION-INVALID, as a fresh
list, each once, in ascending order of their names."
  (check-type condition composition-invalid)
  (copy-list (%composition-invalid-capabilities condition)))

(define-condition catalog-invalid (http-surface-error)
  ((reason :initarg :reason :initform :unspecified :reader catalog-invalid-reason)
   (position :initarg :position :initform nil :reader catalog-invalid-position)
   (code :initarg :code :initform nil :reader catalog-invalid-code))
  (:report (lambda (condition stream)
             (format stream "The problem catalog is refused (~(~A~))~@[ at entry ~D~]~@[; code ~A~]."
                     (catalog-invalid-reason condition)
                     (catalog-invalid-position condition)
                     (catalog-invalid-code condition))))
  (:documentation "A problem catalog's data is refused. REASON is one of the
keywords READ-PROBLEM-CATALOG lists. POSITION is the zero-based index of the
entry at fault, or NIL when the fault is not in one entry. CODE is the code
at fault when it is a lowercase snake_case name (so that it is safe to
print), and NIL otherwise. The report prints nothing else of the entry."))

(define-condition problem-invalid (error)
  ((reason :initarg :reason :initform :unspecified :reader problem-invalid-reason))
  (:report (lambda (condition stream)
             (format stream "The problem cannot be made (~(~A~))."
                     (problem-invalid-reason condition))))
  (:documentation "A Problem or a validation issue was asked for with an
argument the records refuse. It is a fault of the calling code, not of a
request: a caller that passes text taken from a request has checked it
first. REASON is one of the keywords MAKE-PROBLEM, MAKE-VALIDATION-ISSUE and
OUTCOME-PROBLEM list. The report prints the reason and nothing of the
argument."))
