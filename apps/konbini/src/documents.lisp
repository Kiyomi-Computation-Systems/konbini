;;;; The OpenAPI documents of the application and of a profile's capabilities
;;;; (ADR 0008): the base compiled in, and the checks the build and the start
;;;; share. Pure: the fragment functions only answer compiled-in octets.

(in-package #:konbini.app)

(defun application-base-document ()
  "The application's base document, apps/konbini/openapi/base.yaml, as JSON
octets, the same vector on each call: never modify it. They were compiled in:
nothing is read."
  (embedded-document "apps/konbini/openapi/base.yaml"))

(defun %refuse-documents! (reason service capability detail)
  (error 'profile-documents-invalid
         :reason reason :service service :capability capability :detail detail))

(defun %document-fault (condition)
  "The fault and pointer of CONDITION, a DOCUMENT-INVALID, as one line."
  (format nil "~(~A~) at ~S" (document-invalid-reason condition)
          (document-invalid-pointer condition)))

(defun %json-object-of (octets reason service capability)
  "The JSON object in OCTETS; REASON when they hold none."
  (let ((value (handler-case (parse-json octets)
                 (json-malformed (condition)
                   (%refuse-documents! reason service capability
                                       (format nil "~(~A~)" (json-malformed-reason condition)))))))
    (unless (json-object? value)
      (%refuse-documents! reason service capability "not a JSON object"))
    value))

(defun %require-canonical (value reason service capability)
  "Refuse for REASON a VALUE that has no canonical form, as one that holds a
number the form does not: the composed document could not be written."
  (handler-case (canonical-json value)
    (canonical-unwritable (condition)
      (%refuse-documents! reason service capability
                          (format nil "~(~A~)" (canonical-unwritable-reason condition))))))

(defun %checked-base (octets)
  "The BASE of OCTETS, else PROFILE-DOCUMENTS-INVALID."
  (let ((value (%json-object-of octets :base-unreadable nil nil)))
    (%require-canonical value :base-invalid nil nil)
    (handler-case (check-base value)
      (document-invalid (condition)
        (%refuse-documents! :base-invalid nil nil (%document-fault condition))))))

(defun %checked-fragment (service capability)
  "The FRAGMENT of CAPABILITY, a CAPABILITY-SPEC of SERVICE, a SERVICE-SPEC,
else PROFILE-DOCUMENTS-INVALID. A fragment function that signals an ERROR is
:FRAGMENT-UNREADABLE, and nothing of its condition is kept."
  (let* ((service-name (service-spec-name service))
         (name (capability-spec-name capability))
         (octets (handler-case
                     (let ((answer (funcall (capability-spec-fragment capability))))
                       (check-type answer (vector (unsigned-byte 8)))
                       answer)
                   (error ()
                     (%refuse-documents! :fragment-unreadable service-name name
                                         "the fragment function gave no octets"))))
         (value (%json-object-of octets :fragment-unreadable service-name name))
         (fragment (handler-case (check-fragment value)
                     (document-invalid (condition)
                       (%refuse-documents! :fragment-invalid service-name name
                                           (%document-fault condition))))))
    (%require-canonical value :fragment-invalid service-name name)
    (unless (string= name (fragment-capability fragment))
      (%refuse-documents! :capability-mismatch service-name name
                          (format nil "the fragment declares the capability ~A"
                                  (fragment-capability fragment))))
    fragment))

(defun check-profile-documents (profile &key (base (application-base-document)))
  "PROFILE, when BASE, the octets of a base document, and the fragment of
EVERY capability of PROFILE, enabled or not, are good: CHECK-BASE and
CHECK-FRAGMENT accept them and each fragment declares the capability it was
given for. Else PROFILE-DOCUMENTS-INVALID, of the first at fault: the base,
then each capability in profile order."
  (check-type profile profile)
  (check-type base (vector (unsigned-byte 8)))
  (%checked-base base)
  (mapc (lambda (service)
          (mapc (lambda (capability) (%checked-fragment service capability))
                (service-spec-capabilities service)))
        (profile-services profile))
  profile)
