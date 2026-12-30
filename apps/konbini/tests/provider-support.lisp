;;;; Test-local providers of the capability archives, and the full profile with
;;;; one of them in fake-akaibu's place (Phase 2 plan, WP22). A provider is
;;;; either fake-akaibu under another service identifier, or SW-VAULT: a
;;;; service of its own, with its own handlers, over the same operations and the
;;;; same fragment. SW-VAULT can be told to change a path or to leak a name, so
;;;; that the checks are seen to fail.

(in-package #:konbini.app.tests)

;;; The other service

(defclass sw-vault () ()
  (:documentation "A provider of archives that holds nothing: no database."))

(defun sw-make-vault (&key &allow-other-keys)
  (make-instance 'sw-vault))

(defmethod konbini.lib.lifecycle:preflight-service! ((service sw-vault) context)
  (declare (ignore context))
  (values))

(defmethod konbini.lib.lifecycle:start-service! ((service sw-vault) context ledger)
  (declare (ignore context ledger))
  (values))

(defmethod konbini.lib.lifecycle:service-health ((service sw-vault) &optional context)
  (declare (ignore context))
  (konbini.lib.lifecycle:make-health :ready? t))

(defmethod konbini.lib.lifecycle:drain-service! ((service sw-vault))
  (values))

(defmethod konbini.lib.lifecycle:stop-service! ((service sw-vault) context)
  (declare (ignore context))
  (values))

(defun sw-vault-factory (operation headers title)
  "The handler factory of SW-VAULT's OPERATION, the plain data of a manifest. The list
answers HEADERS and one item titled TITLE; every other operation answers not_found, and
one that takes an idempotency key has a gate that finds no record."
  (lambda (service context)
    (declare (ignore service context))
    (konbini.lib.http:make-operation-stages
     :idempotency-gate (and (eq :accepted (getf (getf operation :request) :idempotency-key))
                            (lambda (&rest arguments)
                              (declare (ignore arguments))
                              (values :pass :no-record)))
     :handler
     (lambda (context request input &rest gate-value)
       (declare (ignore context request input gate-value))
       (if (alexandria:ends-with-subseq ".listItems" (getf operation :operation-id))
           (list 200 (copy-list headers)
                 (konbini.lib.http:collection-envelope
                  (list (%json "id" +ct-full-item-id+ "title" title
                               "created_at" "2026-01-01T00:00:00.000Z"))
                  50 nil))
           (konbini.lib.http:make-refusal "not_found"))))))

(defun sw-replaced (text replacements)
  "TEXT with each (OLD . NEW) of REPLACEMENTS done once, in order. An OLD that
is not there is an error: a plant that plants nothing."
  (reduce (lambda (text replacement)
            (destructuring-bind (old . new) replacement
              (let ((start (search old text)))
                (unless start
                  (error 'type-error :datum old :expected-type 'string))
                (concatenate 'string (subseq text 0 start) new
                             (subseq text (+ start (length old)))))))
          replacements
          :initial-value text))

(defun sw-vault-capability (&key paths operation-ids descriptions headers (title "from the vault"))
  "The capability archives as SW-VAULT supplies it. PATHS and OPERATION-IDS are
\(OLD . NEW) strings, changed in the manifest and the fragment alike;
DESCRIPTIONS in the fragment alone. HEADERS and TITLE are what the list
answers. Its administration group is fake-akaibu's, with handlers of its own."
  (flet ((renamed (text replacements)
           (or (cdr (assoc text replacements :test #'string=)) text))
         (quoted (replacements)
           (mapcar (lambda (pair)
                     (cons (format nil "\"~A\"" (car pair)) (format nil "\"~A\"" (cdr pair))))
                   replacements)))
    (konbini.app:make-capability-spec
     :id :archives
     :default-mount "/api/v1/archives"
     :administration
     (konbini.app:make-administration-group
      :manifest
      (lambda ()
        (list :operations
              (mapcar (lambda (operation)
                        (let ((copy (copy-list operation)))
                          (setf (getf copy :handler-factory)
                                (sw-vault-factory operation '() title))
                          copy))
                      (getf (konbini.service.fake-akaibu.http:fake-akaibu-administration-manifest)
                            :operations))))
      :fragment #'konbini.service.fake-akaibu.http:fake-akaibu-administration-fragment)
     :manifest
     (lambda ()
       (list :operations
             (mapcar (lambda (operation)
                       (let ((copy (copy-list operation)))
                         (setf (getf copy :template) (renamed (getf copy :template) paths)
                               (getf copy :operation-id)
                               (renamed (getf copy :operation-id) operation-ids))
                         (setf (getf copy :handler-factory)
                               (sw-vault-factory operation headers title))
                         copy))
                     (getf (konbini.service.fake-akaibu.http:fake-akaibu-manifest)
                           :operations))))
     :fragment
     (lambda ()
       (sb-ext:string-to-octets
        (sw-replaced
         (sb-ext:octets-to-string (konbini.service.fake-akaibu.http:fake-akaibu-fragment)
                                  :external-format :utf-8)
         (append (quoted paths) (quoted operation-ids) descriptions))
        :external-format :utf-8)))))

;;; The profiles

(defun sw-profile-with-archives (spec)
  "The full profile with SPEC in the place of fake-akaibu."
  (let ((full (konbini.app.full:make-full-profile)))
    (konbini.app:make-profile
     :id :full
     :services (mapcar (lambda (service)
                         (if (eq :fake-akaibu (service-spec-id service)) spec service))
                       (profile-services full)))))

(defun sw-renamed-profile (id)
  "The full profile whose archives provider is fake-akaibu's code under the
service identifier ID."
  (let ((name (string-downcase (symbol-name id))))
    (sw-profile-with-archives
     (konbini.app:make-service-spec
      :id id
      :database? t
      :depends-on '(:fake-koseki)
      :migration-registry #'konbini.service.fake-akaibu:fake-akaibu-registry
      :constructor #'konbini.service.fake-akaibu:make-fake-akaibu
      :capabilities (service-spec-capabilities
                     (profile-service (konbini.app.full:make-full-profile) :fake-akaibu))
      :declarations (konbini.service.fake-akaibu:fake-akaibu-declarations name)))))

(defun sw-vault-profile (&rest plants)
  "The full profile whose archives provider is SW-VAULT, with PLANTS, the
arguments of SW-VAULT-CAPABILITY."
  (sw-profile-with-archives
   (konbini.app:make-service-spec
    :id :vault
    :depends-on '(:fake-koseki)
    :constructor #'sw-make-vault
    :capabilities (list (apply #'sw-vault-capability plants)))))

;;; The served surface

(defun sw-call-with-profile (profile archives-name function &key pairs on-event)
  "Call FUNCTION with a started application of PROFILE on a real listener, its
port and the directory of its databases. ARCHIVES-NAME, PAIRS and ON-EVENT are
CTF-CALL-WITH-APPLICATION's."
  (call-with-spine-directory
   (lambda (directory)
     (ctf-call-with-application
      directory pairs
      (lambda (application port) (funcall function application port directory))
      :make-profile (constantly profile)
      :archives-name archives-name
      :on-event on-event))))

(defun sw-routes (application)
  "(METHOD TEMPLATE) of every route of APPLICATION's route table."
  (mapcar (lambda (route)
            (list (konbini.lib.http:route-method route)
                  (konbini.lib.http:route-path-template route)))
          (konbini.lib.http:route-table-routes
           (konbini.app::application-runtime-route-table application))))

(defun sw-operation-ids (application)
  "The identifier of every operation APPLICATION routes, its own included."
  (append (mapcar #'third konbini.app::*operational-routes*)
          (mapcar (lambda (route)
                    (konbini.lib.http:operation-id (konbini.lib.http:route-operation route)))
                  (konbini.lib.http:route-table-routes
                   (konbini.app::application-runtime-route-table application)))))

(defun sw-served-document (port)
  "The octets of the document served at PORT."
  (multiple-value-bind (status headers body) (hc-get port "/openapi.json" :timeout 30)
    (declare (ignore headers))
    (is eql 200 status)
    (sb-ext:string-to-octets body :external-format :utf-8)))

(defun sw-surface-leaks (application port)
  "NS-SURFACE-LEAKS of the served APPLICATION."
  (ns-surface-leaks (append (mapcar #'second konbini.app::*operational-routes*)
                            (mapcar #'second (sw-routes application)))
                    (sw-operation-ids application)
                    (sw-served-document port)))
