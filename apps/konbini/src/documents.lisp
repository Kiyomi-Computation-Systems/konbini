;;;; The OpenAPI documents of the application and of a profile's capabilities
;;;; (ADR 0008): the base compiled in, the composition of a profile's document
;;;; and the checks that the build, the start and `make check-openapi` share.
;;;; Pure: the fragment and manifest functions only answer compiled-in data.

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

(defun %call-naming-group (function)
  "What FUNCTION, which checks an administrative fragment, answers; what it refuses is
signalled again with a detail that says which of the two fragments it is of."
  (handler-case (funcall function)
    (profile-documents-invalid (condition)
      (%refuse-documents! (profile-documents-invalid-reason condition)
                          (profile-documents-invalid-service condition)
                          (profile-documents-invalid-capability condition)
                          (format nil "the administrative fragment: ~A"
                                  (profile-documents-invalid-detail condition))))))

(defun %checked-fragment (service capability function)
  "The FRAGMENT that FUNCTION, the fragment function of CAPABILITY or of its
administration group, answers for SERVICE, a SERVICE-SPEC, else
PROFILE-DOCUMENTS-INVALID. A fragment function that signals an ERROR is
:FRAGMENT-UNREADABLE, and nothing of its condition is kept."
  (let* ((service-name (service-spec-name service))
         (name (capability-spec-name capability))
         (octets (handler-case
                     (let ((answer (funcall function)))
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

(defun %checked-fragments (entries &optional (checkpoint (constantly nil)))
  "Two lists for ENTRIES, conses (CAPABILITY-SPEC . SERVICE-SPEC): the FRAGMENT of
each, and the administrative FRAGMENT of each of CONTRIBUTING-CAPABILITIES.
CHECKPOINT is called before each."
  (flet ((checked (entry function)
           (funcall checkpoint)
           (%checked-fragment (cdr entry) (car entry) function)))
    (values (mapcar (lambda (entry) (checked entry (capability-spec-fragment (car entry))))
                    entries)
            (mapcar (lambda (entry)
                      (%call-naming-group
                       (lambda ()
                         (checked entry (administration-group-fragment
                                         (capability-spec-administration (car entry)))))))
                    (contributing-capabilities entries)))))

(defun check-profile-documents (profile &key (base (application-base-document)))
  "PROFILE, when BASE, the octets of a base document, and the fragment of
EVERY capability of PROFILE, and of its administration group, enabled or not, are
good: CHECK-BASE and
CHECK-FRAGMENT accept them and each fragment declares the capability it was
given for. Else PROFILE-DOCUMENTS-INVALID, of the first at fault: the base,
then each capability in profile order, then each group."
  (check-type profile profile)
  (check-type base (vector (unsigned-byte 8)))
  (%checked-base base)
  (%checked-fragments (mounted-capabilities (profile-services profile)))
  profile)

;;; Composition

(defun %composed-document (base entries mounts table version catalog
                           &key (checkpoint (constantly nil)))
  "Two values: the composed document of BASE, the octets of a base document, and the
fragments of ENTRIES, (CAPABILITY-SPEC . SERVICE-SPEC), those of their
administration groups included, under MOUNTS and the
route TABLE composed from them, with VERSION as info.version: check the base and
each fragment (CHECKPOINT is called before each), compose them, and compare the
routes, the application's own included, with the document; and the problem
catalog CATALOG, the shared one, with the problems those services declare
(COMPOSE-PROBLEMS). Signals
PROFILE-DOCUMENTS-INVALID, COMPOSITION-FAILED, COMPARISON-FAILED or
CANONICAL-UNWRITABLE, as each step does. The start and COMPOSE-PROFILE-DOCUMENT
both compose here."
  (let ((checked-base (%checked-base base)))
    (multiple-value-bind (fragments groups) (%checked-fragments entries checkpoint)
      (let ((document (compose checked-base fragments mounts table
                               :version version :groups groups)))
        (flet ((contributions (entries fragments)
                 (mapcar (lambda (entry fragment)
                           (cons (service-spec-name (cdr entry)) fragment))
                         entries fragments)))
          (compare-routes (append (table-triples table) (%operational-triples))
                          (document-triples document))
          (values document
                  (compose-problems
                   catalog
                   (append (contributions entries fragments)
                           (contributions (contributing-capabilities entries) groups)))))))))

(defun %id-list? (value)
  "True when VALUE is a proper list of keywords."
  (and (alexandria:proper-list-p value) (every #'keywordp value)))

(defun %mount-lookup (profile mounts)
  "A function of a capability's mount key that answers its mount: the one MOUNTS,
(CAPABILITY-ID . MOUNT), gives it, else its default."
  (let ((table (make-hash-table :test 'equal)))
    (flet ((keep! (key id default)
             (setf (gethash key table) (or (cdr (assoc id mounts)) default))))
      (mapc (lambda (entry)
              (let ((capability (car entry)))
                (keep! (capability-mount-key (capability-spec-name capability))
                       (capability-spec-id capability)
                       (capability-spec-default-mount capability))))
            (mounted-capabilities (profile-services profile)))
      (keep! (administration-mount-key) +administration-capability+
             +administration-default-mount+))
    (lambda (key) (values (gethash key table)))))

(defun %enablement-settings (profile enabled)
  "The settings MAKE-ACTIVATION-PLAN takes to enable exactly the services of
ENABLED, ids, among PROFILE's; an id the profile lacks is a setting of its own,
which the plan refuses."
  (let ((services (profile-services profile)))
    (append (mapcar (lambda (spec)
                      (cons (service-spec-name spec)
                            (and (member (service-spec-id spec) enabled) t)))
                    services)
            (mapcar (lambda (id) (cons (string-downcase (symbol-name id)) t))
                    (remove-if (lambda (id) (find id services :key #'service-spec-id)) enabled)))))

(defun compose-profile-document (profile enabled version
                                 &key mounts (base (application-base-document)))
  "The composed document, a transport value, that a start of PROFILE with the
services of ENABLED, a list of service ids, and no other enabled would publish
with VERSION, a non-empty string, as its build version. MOUNTS, an alist of
\(CAPABILITY-ID . MOUNT), says another mount than a capability's default, :ADMIN
being the administration capability; BASE
is the octets of the base document. Nothing is constructed.

It signals what the start's steps signal: ACTIVATION-INVALID for an ENABLED
that is no legal enablement, a KONBINI.LIB.HTTP:HTTP-SURFACE-ERROR for a mount
or a manifest, what a manifest function signals, and
PROFILE-DOCUMENTS-INVALID, COMPOSITION-FAILED, COMPARISON-FAILED or
CANONICAL-UNWRITABLE."
  (check-type profile profile)
  (check-type enabled (satisfies %id-list?))
  (check-type version string)
  (check-type mounts list)
  (check-type base (vector (unsigned-byte 8)))
  (let* ((plan (make-activation-plan profile (%enablement-settings profile enabled)))
         (specs (activation-plan-enabled plan))
         (entries (mounted-capabilities specs))
         (mount-map (validate-capability-mounts specs (%mount-lookup profile mounts)))
         (table (flet ((manifests (entries function-of)
                         (mapcar (lambda (entry)
                                   (cons (capability-spec-id (car entry))
                                         (read-route-manifest
                                          (funcall (funcall function-of (car entry))))))
                                 entries)))
                  (compose-route-table
                   mount-map
                   (manifests entries #'capability-spec-manifest)
                   :groups (manifests (contributing-capabilities entries)
                                      #'%group-manifest-function)
                   :administration +administration-capability+))))
    (values (%composed-document base entries mount-map table version
                                (read-application-catalog (application-problems))))))

(defun %legal-enablement? (profile ids)
  (handler-case (progn (make-activation-plan profile (%enablement-settings profile ids)) t)
    (activation-invalid () nil)))

(defun profile-enablements (profile)
  "Every legal enablement of PROFILE, each the list of the enabled service ids
in profile order: every required service, and each subset of the optional ones
that MAKE-ACTIVATION-PLAN accepts."
  (check-type profile profile)
  (remove-if-not (lambda (ids) (%legal-enablement? profile ids))
                 (reduce (lambda (spec subsets)
                           (append (mapcar (lambda (ids) (cons (service-spec-id spec) ids))
                                           subsets)
                                   (if (service-spec-required? spec) '() subsets)))
                         (profile-services profile)
                         :from-end t
                         :initial-value (list '()))))

;;; What `make check-openapi` finds

(defstruct (publication-fault (:constructor %make-publication-fault
                                  (enabled reason pointer detail))
                              (:predicate publication-fault?)
                              (:copier nil))
  "One fault of a profile's document. ENABLED holds the names of the enabled
services, or NIL for a fault of no one enablement; REASON is a keyword or the
name of a condition's type, POINTER a JSON Pointer or the empty string, DETAIL
a string or NIL."
  (enabled '() :read-only t :type list)
  (reason nil :type symbol :read-only t)
  (pointer "" :type string :read-only t)
  (detail nil :type (or null string) :read-only t))

(defun %condition-fault (names condition)
  "The PUBLICATION-FAULT of CONDITION, signalled while the document of the
services NAMES was made."
  (typecase condition
    (composition-failed
     (%make-publication-fault names (composition-failed-reason condition)
                              (composition-failed-pointer condition)
                              (format nil "~@[capability ~A~]~@[ ~A~]"
                                      (composition-failed-capability condition)
                                      (composition-failed-detail condition))))
    (comparison-failed
     (let ((triple (comparison-failed-triple condition)))
       (%make-publication-fault names (comparison-failed-reason condition) ""
                                (and triple (format nil "~A ~A" (triple-method triple)
                                                    (triple-operation-id triple))))))
    (t (%make-publication-fault names (type-of condition) ""
                                (let ((*print-pretty* nil)) (princ-to-string condition))))))

(defun %document-operation-ids (document)
  (mapcar #'triple-operation-id (document-triples document)))

(defun %enablement-faults (profile ids version base exempt)
  "Two values: the faults of the document of PROFILE with IDS enabled, and the
operation identifiers of that document, NIL when it could not be made. EXEMPT
is narrowed to the operations the document has, so that an exemption of a
disabled service's operation is no fault."
  (let ((names (mapcar (lambda (id) (string-downcase (symbol-name id))) ids)))
    (handler-case
        (let* ((document (compose-profile-document profile ids version :base base))
               (present (%document-operation-ids document)))
          (canonical-json document)
          (values (mapcar (lambda (finding)
                            (%make-publication-fault names (finding-reason finding)
                                                     (finding-pointer finding)
                                                     (finding-detail finding)))
                          (publication-findings
                           document
                           :own-response-exempt
                           (remove-if-not (lambda (id) (member id present :test #'string=))
                                          exempt)))
                  present))
      (error (condition)
        (values (list (%condition-fault names condition)) nil)))))

(defun profile-publication-faults (profile version
                                   &key own-response-exempt (base (application-base-document)))
  "The faults of the documents of PROFILE, one PUBLICATION-FAULT each, over
every legal enablement (PROFILE-ENABLEMENTS) in that order: what
COMPOSE-PROFILE-DOCUMENT signals, else the PUBLICATION-FINDINGS of the document.
OWN-RESPONSE-EXEMPT, operation identifiers, is passed on; one that names no
operation of any enablement is an :UNUSED-EXEMPTION of no one enablement, unless
a document could not be made. NIL when there is none."
  (check-type profile profile)
  (check-type version string)
  (check-type own-response-exempt list)
  (check-type base (vector (unsigned-byte 8)))
  (let* ((results (mapcar (lambda (ids)
                            (multiple-value-list
                             (%enablement-faults profile ids version base own-response-exempt)))
                          (profile-enablements profile)))
         (faults (mappend #'first results)))
    (if (every #'second results)
        (let ((present (mappend #'second results)))
          (append faults
                  (mapcar (lambda (id) (%make-publication-fault '() :unused-exemption "" id))
                          (remove-if (lambda (id) (member id present :test #'string=))
                                     own-response-exempt))))
        faults)))
