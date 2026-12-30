;;;; The public mounts of the application's capabilities (ADR 0003, "Mount
;;;; configuration", "Mount validation", "Provider route validation" and
;;;; "Route composition and collision detection"). The pure parts: which
;;;; capabilities are mounted, rule 9, who owns a refusal, and the URL builder.
;;;; The coordinator calls them at startup step 2 and step 6.

(in-package #:konbini.app)

(defstruct (composition (:constructor %make-composition) (:copier nil)
                        (:predicate composition?))
  "What startup step 2 composed: the ROUTE-TABLE of the enabled capabilities,
their MOUNTS (a KONBINI.LIB.HTTP:MOUNT-MAP) and the CAPABILITIES, a list of
(CAPABILITY-SPEC . SERVICE-SPEC) in construction order. Immutable."
  (table nil :read-only t)
  (mounts nil :read-only t)
  (capabilities '() :read-only t :type list))

(defun mounted-capabilities (specs)
  "The capabilities of SPECS, the enabled SERVICE-SPECs in construction order,
as a list of (CAPABILITY-SPEC . SERVICE-SPEC) in that order. A disabled
service is not in SPECS, so its capabilities are not mounted (ADR 0003,
\"Disabled and absent capabilities\")."
  (check-type specs list)
  (mappend (lambda (spec)
             (mapcar (lambda (capability) (cons capability spec))
                     (service-spec-capabilities spec)))
           specs))

(defun contributing-capabilities (entries)
  "Those of ENTRIES, conses (CAPABILITY-SPEC . SERVICE-SPEC), whose capability
contributes a group to the administration capability, in their order."
  (check-type entries list)
  (remove-if-not (lambda (entry) (capability-spec-administration (car entry))) entries))

(defun %group-manifest-function (capability)
  "The function that answers the administrative manifest of CAPABILITY, a
CAPABILITY-SPEC that contributes a group."
  (administration-group-manifest (capability-spec-administration capability)))

(defun check-capability-providers (bindings specs)
  "Rule 9 of ADR 0003, \"Mount validation\": the capability of each of BINDINGS,
conses (CAPABILITY . MOUNT), is enabled and supplied by exactly one provider.
SPECS are the enabled SERVICE-SPECs. The administration capability is provided by the
application, and is enabled when one of SPECS contributes a group. Signals
CAPABILITY-PROVIDER-INVALID, for
the first binding in order that breaks it: :NOT-PROVIDED when no spec of SPECS
has the capability (it is disabled, or no service provides it) and
:MULTIPLE-PROVIDERS when more than one capability of SPECS has its id. A
TYPE-ERROR for arguments that are no lists. Returns no value."
  (check-type bindings list)
  (check-type specs list)
  (let ((counts (make-hash-table :test 'eq)))
    (dolist (entry (mounted-capabilities specs))
      (incf (gethash (capability-spec-id (car entry)) counts 0)))
    (when (some #'%contributing? specs)
      (incf (gethash +administration-capability+ counts 0)))
    (dolist (binding bindings)
      (let ((count (gethash (car binding) counts 0)))
        (cond ((zerop count)
               (error 'capability-provider-invalid :reason :not-provided :capability (car binding)))
              ((> count 1)
               (error 'capability-provider-invalid :reason :multiple-providers
                                                   :capability (car binding)))))))
  (values))

(defun mount-bindings (specs lookup)
  "The conses (CAPABILITY-ID . MOUNT) of every capability of SPECS, the enabled
SERVICE-SPECs: the mount is the value of the capability's key
(CAPABILITY-MOUNT-KEY) that LOOKUP, a function of a key, answers. The
administration capability is last, when one of SPECS contributes a group to it."
  (check-type lookup function)
  (append (mapcar (lambda (entry)
                    (cons (capability-spec-id (car entry))
                          (funcall lookup
                                   (capability-mount-key (capability-spec-name (car entry))))))
                  (mounted-capabilities specs))
          (and (some #'%contributing? specs)
               (list (cons +administration-capability+
                           (funcall lookup (administration-mount-key)))))))

(defun validate-capability-mounts (specs lookup)
  "The MOUNT-MAP of the capabilities of SPECS, the enabled SERVICE-SPECs, with
the mounts that LOOKUP, a function of a key, answers for their mount keys: all
nine rules of ADR 0003, \"Mount validation\". Rule 9 first
(CHECK-CAPABILITY-PROVIDERS), then rules 1 to 8 (KONBINI.LIB.HTTP:VALIDATE-MOUNTS).
Signals a CAPABILITY-PROVIDER-INVALID or a KONBINI.LIB.HTTP:MOUNT-INVALID, both
KONBINI.LIB.HTTP:HTTP-SURFACE-ERRORs, and nothing of a mount in their reports."
  (check-type specs list)
  (check-type lookup function)
  (let ((bindings (mount-bindings specs lookup)))
    (check-capability-providers bindings specs)
    (validate-mounts bindings)))

(defun %capability-service-name (capability-id specs)
  "The name of the service of SPECS that has the capability CAPABILITY-ID, or
\"application\" when none has."
  (let ((entry (find capability-id (mounted-capabilities specs)
                     :key (lambda (entry) (capability-spec-id (car entry))))))
    (if entry (service-spec-name (cdr entry)) "application")))

(defun %capabilities-with-operation (operation-id manifests)
  "The ids of the capabilities of MANIFESTS, conses (CAPABILITY-ID . MANIFEST),
whose manifest has an operation with the identifier OPERATION-ID, a string; NIL
in the list when none has."
  (or (mapcan (lambda (entry)
                (and (find operation-id (konbini.lib.http:manifest-operations (cdr entry))
                           :key #'konbini.lib.http:operation-id :test #'string=)
                     (list (car entry))))
              manifests)
      (list nil)))

(defun %refusal-capabilities (condition manifests)
  "The capabilities that CONDITION is about, as ids; NIL stands for an operation
that no manifest of MANIFESTS has."
  (typecase condition
    (konbini.lib.http:mount-invalid
     (remove nil (list (konbini.lib.http:mount-invalid-capability condition)
                       (konbini.lib.http:mount-invalid-other-capability condition))))
    (capability-provider-invalid
     (list (capability-provider-invalid-capability condition)))
    (konbini.lib.http:composition-invalid
     (append (konbini.lib.http:composition-invalid-capabilities condition)
             (mappend (lambda (operation-id)
                        (%capabilities-with-operation operation-id manifests))
                      (konbini.lib.http:composition-invalid-operations condition))))
    (t '())))

(defun refusal-owner (condition specs &optional manifests)
  "The name of the service that a refusal CONDITION, a
KONBINI.LIB.HTTP:HTTP-SURFACE-ERROR the startup met, is recorded against: the
service of the one capability the condition is about, and \"application\" when
it is about none or about more than one (two mounts that collide, two manifests
that share an identifier). SPECS are the enabled SERVICE-SPECs. MANIFESTS are
the conses (CAPABILITY-ID . ROUTE-MANIFEST) already read, the administrative ones
among them: the capability of an
operation that a composition fault names is the one whose manifest holds it."
  (check-type condition konbini.lib.http:http-surface-error)
  (check-type specs list)
  (let ((ids (remove-duplicates (%refusal-capabilities condition manifests))))
    (if (and (= 1 (length ids)) (first ids))
        (%capability-service-name (first ids) specs)
        "application")))

(defun refusal-mount-key (condition)
  "The name of the configuration key that a mount refusal CONDITION is about:
the mount key of its one capability, a string, or NIL when it is about none or
about more than one (two mounts that collide), or is no mount refusal."
  (let ((ids (remove-duplicates (%refusal-capabilities condition '()))))
    (and (typep condition '(or konbini.lib.http:mount-invalid capability-provider-invalid))
         (= 1 (length ids))
         (first ids)
         (capability-mount-key (string-downcase (symbol-name (first ids)))))))

(defun %template-path? (string)
  "True when STRING could be a route template's: it begins with a slash, does not end with one (so it is not
the slash alone) and holds no empty segment."
  (and (plusp (length string))
       (char= #\/ (char string 0))
       (char/= #\/ (char string (1- (length string))))
       (not (search "//" string))))

(defun make-capability-url-builder (mount)
  "The URL builder of a capability whose mount is MOUNT, a string (ADR 0003,
\"Provider route validation\"): a function of one argument, a path below the
mount, a string that could be a route template's (it begins with \"/\", is not
\"/\" alone, does not end with \"/\" and holds no \"//\"), that answers the
absolute path with the mount in front, a fresh string. It signals a TYPE-ERROR
for any other argument. The builder never reads a request header."
  (check-type mount string)
  (let ((mount (copy-seq mount)))
    (lambda (path)
      (check-type path (and string (satisfies %template-path?)))
      (concatenate 'string mount path))))
