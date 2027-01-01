(in-package #:konbini.app.tests)

;;;; Helpers of this file are prefixed ADM-.
;;;;
;;;; The administration capability (Phase 3 plan, WP10; ADR 0003, "Administration
;;;; namespace"; MD-LIF-60, MD-LIF-84, MD-LIF-103): the application's, a group of
;;;; operations from each service that contributes one. First over the full
;;;; profile, two of whose fakes contribute; then over profiles made here.

(defun adm-paths (document)
  "The paths of DOCUMENT below /api/v1/admin, each as often as it is there."
  (remove-if-not (lambda (path) (alexandria:starts-with-subseq "/api/v1/admin" path))
                 (mapcar #'car (konbini.lib.json:json-object-members
                                (oa-at document "paths")))))

(alexandria:define-constant +adm-account-paths+
    '("/api/v1/admin/accounts/subjects" "/api/v1/admin/accounts/subjects/{subject_id}"
      "/api/v1/admin/accounts/subjects/{subject_id}/state"
      "/api/v1/admin/accounts/subjects/{subject_id}/password-setups"
      "/api/v1/admin/accounts/subjects/{subject_id}/sessions"
      "/api/v1/admin/accounts/subjects/{subject_id}/sessions/{session_id}"
      "/api/v1/admin/accounts/subjects/{subject_id}/api-tokens"
      "/api/v1/admin/accounts/subjects/{subject_id}/api-tokens/{token_id}"
      "/api/v1/admin/accounts/audit-events" "/api/v1/admin/accounts/subjects/{subject_id}/deletion"
      "/api/v1/admin/accounts/deletion-operations"
      "/api/v1/admin/accounts/deletion-operations/{operation_id}"
      "/api/v1/admin/accounts/deletion-operations/{operation_id}/resumption")
  :test #'equal)

(define-test two-services-each-contribute-a-group-and-each-operation-is-once-in-the-document
  ;; The starting test of WP10.
  (let ((document (compose-profile-document
                   (konbini.app.full:make-full-profile)
                   '(:koseki :fake-akaibu :fake-shimbun :fake-tenki) "0.0.0-dev")))
    (is equal (sort (cons "/api/v1/admin/archives/item-count" (copy-list +adm-account-paths+))
                    #'string<)
        (sort (copy-list (adm-paths document)) #'string<))
    (dolist (id '("accounts.listSubjects" "accounts.getSubject" "accounts.updateSubject"
                  "accounts.createSubject" "accounts.replaceSubjectState"
                  "accounts.createPasswordSetup" "accounts.listSubjectSessions"
                  "accounts.deleteSubjectSession" "accounts.listSubjectApiTokens"
                  "accounts.deleteSubjectApiToken" "accounts.listAuditEvents"
                  "archives.countItems"))
      (is = 1 (count id (mapcar #'konbini.lib.openapi:triple-operation-id
                                (konbini.lib.openapi:document-triples document))
                     :test #'string=)
          "~A" id))))

(defun adm-routes (application)
  "(METHOD TEMPLATE) of each route of APPLICATION below /api/v1/admin."
  (remove-if-not (lambda (route) (alexandria:starts-with-subseq "/api/v1/admin" (second route)))
                 (sw-routes application)))

;;; The full profile, as it is served

(define-test a-disabled-services-group-is-in-no-route-and-not-in-the-document
  (au-call-with-full
   (lambda (application port events path)
     (declare (ignore events path))
     (let ((templates (remove-duplicates (mapcar #'second (adm-routes application))
                                         :test #'string= :from-end t)))
       (is equal (sort (copy-list +adm-account-paths+) #'string<) (sort templates #'string<)))
     (is = 15 (length (adm-routes application)))
     (is equal (sort (copy-list +adm-account-paths+) #'string<)
         (sort (copy-list (adm-paths (ct-document port))) #'string<))
     (is eql 404 (au-send port :get "/api/v1/admin/archives/item-count" (au-bearer))))
   '(("application.service.fake-akaibu.enabled" . "false"))))

(define-test an-administrative-operation-answers-its-services-code-and-is-given-its-private-value
  (au-call-with-full
   (lambda (application port events path)
     (au-add-account! path "0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c0a" "eve"
                      :admin? t :password-row? t)
     (multiple-value-bind (eve-session eve-csrf)
         (au-add-session! application path "0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c0a"
                          "0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c0b" 11)
       (let* ((eve (au-cookie eve-session))
              (csrf (cons "X-CSRF-Token" eve-csrf))
              (sole "/accounts/subjects/0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c0a"))
         (flet ((ask (method target headers &optional body media-type)
                  (multiple-value-bind (status response-headers response-body)
                      (ks-request port method (concatenate 'string "/api/v1/admin" target)
                                  :headers headers :body body
                                  :media-type (or media-type "application/json"))
                    (list status response-body response-headers)))
                (code (answer) (list (first answer) (bd-member (second answer) "code"))))
           (let ((etag (cdr (assoc "etag" (third (ask :get sole (list eve))) :test #'string=))))
             ;; last_admin is declared in the fragment of accounts; hers is the only account
             ;; that is an active administrator with a password
             (is equal '(409 "last_admin")
                 (code (ask :patch sole
                            (list eve csrf (ct-origin) (cons "If-Match" etag))
                            "{\"permissions\":[]}" "application/merge-patch+json"))))
           (is equal '(200 "{\"item_count\":0}")
               (subseq (ask :get "/archives/item-count" (list eve)) 0 2))
           ;; a session that is no administrator's, and the CSRF check of an unsafe method
           (is equal '(403 "forbidden") (code (ask :get "/archives/item-count" (list (au-cookie)))))
           (is equal '(403 "forbidden")
               (code (ask :delete (concatenate 'string sole "/sessions/" +au-session-id+)
                          (list eve (ct-origin)))))
           (is equal '(401 "unauthorized") (code (ask :get "/archives/item-count" '())))
           ;; the private value names the caller's own session, which alone clears the cookie
           (let ((other (ask :delete
                             (concatenate 'string "/accounts/subjects/" +au-subject+
                                          "/sessions/" +au-session-id+)
                             (list eve csrf (ct-origin)))))
             (is eql 204 (first other))
             (false (assoc "set-cookie" (third other) :test #'string=)))
           (let ((own (ask :delete
                           (concatenate 'string sole
                                        "/sessions/0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c0b")
                           (list eve csrf (ct-origin)))))
             (is eql 204 (first own))
             (true (assoc "set-cookie" (third own) :test #'string=))))
         (is equal '() (bz-events-of events "request_failed")))))))

;;; ADM: GATE, which is required and authenticates, and SHOP, which is optional;
;;; each has one public operation and what group the test gives it

(defun adm-operation (capability id &rest keys)
  "GET /ID of the group of CAPABILITY, for an administrator unless KEYS say other."
  (apply #'bd-operation id :get (concatenate 'string "/" id)
         :capability capability
         (append keys (list :kind :administration :authentication :required
                            :policy '(:permission :admin)
                            :handler (bd-answer (list 200 '() (%json)))))))

(defun adm-spec (id authenticator group)
  "The service ID; GROUP is the list of its administrative operations, or NIL."
  (let ((name (string-downcase (symbol-name id))))
    (make-service-spec
     :id id :required? (and authenticator t) :authenticator authenticator
     :constructor #'dp-make-service
     :capabilities (list (make-test-capability
                          :id id :default-mount (concatenate 'string "/api/v1/" name)
                          :manifest (lambda ()
                                      (list :operations
                                            (list (bd-operation "open" :get "/open"
                                                                :capability name
                                                                :kind :non-json
                                                                :handler (bd-text "open")))))
                          :administration (and group (lambda () (list :operations group))))))))

(defun adm-profile (gate shop)
  "The profile whose services GATE and SHOP contribute those operations."
  (make-profile :id :adm :services (list (adm-spec :gate #'au-taking gate)
                                         (adm-spec :shop nil shop))))

(defun adm-call (profile function &optional pairs)
  "Call FUNCTION with a new application of PROFILE, what its start answered and the
reader of its events, and stop it."
  (setf *au-handled* '() *au-answer* (au-passing :session :admin? t))
  (multiple-value-bind (on-event events) (bz-events-recorder)
    (let ((application
            (make-application
             profile
             (st-assemble-profile-configuration
              profile
              :reader (lambda ()
                        (mapcar (lambda (pair)
                                  (cons (konbini.lib.config:environment-name (car pair))
                                        (cdr pair)))
                                (st-allowing-insecure pairs))))
             :listen-function (dp-null-listen-function) :clock (constantly 5000)
             :on-event on-event)))
      (unwind-protect (funcall function application (start-application! application) events)
        (stop-application! application)))))

(defun adm-refusal (profile &optional pairs)
  "The (SERVICE . REASON) list of the refused start of PROFILE, and the report of its
event."
  (adm-call profile
            (lambda (application state events)
              (is eq :stopped state)
              (values (final-report-failures (application-final-report application))
                      (format nil "~S" (bz-events-of events "startup_refused"))))
            pairs))

(defun adm-get (application path &optional (method :get))
  (handle-request! application method (concatenate 'string "/api/v1" path)
                   :headers (list (cons "cookie" "c")) :peer-address "192.0.2.4"))

(define-test a-profile-with-no-group-has-no-administration-mount
  (let ((profile (adm-profile nil nil)))
    (is equal '() (administration-declarations profile))
    (is equal '() (adm-paths (compose-profile-document profile '(:gate :shop) "0.0.0-dev")))
    (adm-call profile
              (lambda (application state events)
                (declare (ignore events))
                (is eq :running state)
                (is equal '() (adm-routes application))
                (is = 404 (first (adm-get application "/admin/gate/see")))
                (is = 404 (first (adm-get application "/admin")))))
    ;; the key is not one of this profile
    (true (consp (assembly-problems
                  profile :reader (lambda ()
                                    '(("KONBINI_APPLICATION_CAPABILITY_ADMIN_MOUNT"
                                       . "/api/v1/manage"))))))))

(define-test the-administration-mount-is-there-while-a-service-that-contributes-is-enabled
  (let ((profile (adm-profile nil (list (adm-operation "shop" "see"))))
        (mount '("application.capability.admin.mount" . "/api/v1/manage"))
        (off '("application.service.shop.enabled" . "false")))
    (is equal "application.capability.admin.mount" (administration-mount-key))
    (is equal '("/api/v1/admin/shop/see")
        (adm-paths (compose-profile-document profile '(:gate :shop) "0.0.0-dev")))
    (is equal '() (adm-paths (compose-profile-document profile '(:gate) "0.0.0-dev")))
    (adm-call profile (lambda (application state events)
                        (declare (ignore events))
                        (is eq :running state)
                        (is equal '((:get "/api/v1/admin/shop/see")) (adm-routes application))
                        (is = 200 (first (adm-get application "/admin/shop/see")))))
    (adm-call profile (lambda (application state events)
                        (declare (ignore events))
                        (is eq :running state)
                        (is equal '() (adm-routes application))
                        (is = 404 (first (adm-get application "/admin/shop/see"))))
              (list off))
    ;; the mount is configured as any other, and the document says so
    (is equal '("/api/v1/manage/shop/see")
        (mapcar #'car (remove-if-not
                       (lambda (path) (alexandria:starts-with-subseq "/api/v1/manage" (car path)))
                       (konbini.lib.json:json-object-members
                        (oa-at (compose-profile-document profile '(:gate :shop) "0.0.0-dev"
                                                         :mounts '((:admin . "/api/v1/manage")))
                               "paths")))))
    (adm-call profile (lambda (application state events)
                        (declare (ignore events))
                        (is eq :running state)
                        (is equal '() (adm-routes application))
                        (is = 200 (first (adm-get application "/manage/shop/see"))))
              (list mount))
    ;; and its key does not apply while nothing is mounted there
    (flet ((problems (&rest pairs)
             (assembly-problems
              profile
              :reader (lambda ()
                        (mapcar (lambda (pair)
                                  (cons (konbini.lib.config:environment-name (car pair))
                                        (cdr pair)))
                                pairs)))))
      (is eq :assembled (problems mount))
      (true (consp (problems mount off))))))

(define-test an-administrative-route-is-the-contributing-services
  (flet ((group (name private?)
           (list (adm-operation name "see" :stages (au-stages name private?) :kind :administration)
                 (adm-operation name "broken" :handler (lambda (request)
                                                         (declare (ignore request))
                                                         (error 'au-fault))))))
    (adm-call
     (adm-profile (group "gate" t) (group "shop" nil))
     (lambda (application state events)
       (is eq :running state)
       (dolist (name '("gate" "shop"))
         (setf *au-handled* '())
         (adm-get application (format nil "/admin/~A/see" name))
         (is equal (list name (and (string= name "gate") (list :csrf-token +au-csrf+)))
             (list (first (first *au-handled*)) (fifth (first *au-handled*))))
         (is equal '(500 "internal_error")
             (dp-summary (adm-get application (format nil "/admin/~A/broken" name)))))
       (is equal '("gate" "shop")
           (mapcar #'fourth (bz-events-of events "request_failed")))))
    ;; the service that does not authenticate may not ask for the private value
    (multiple-value-bind (failures report)
        (adm-refusal (adm-profile (group "gate" t) (group "shop" t)))
      (is equal '(("shop" . "routes_invalid")) failures)
      (true (search "shop.see: its stages ask for the private value" report) "~A" report))))

(define-test an-administrative-fragment-may-declare-a-code-of-its-own
  ;; the problem and its member are in the group's fragment only
  (flet ((manifest ()
           (list :operations
                 (list (adm-operation
                        "shop" "take"
                        :handler (bd-answer (cp-refusal "shop_taken"
                                                        :members '(("artifact_id" . "a-7")))))))))
    (adm-call
     (make-profile
      :id :adm
      :services
      (list (adm-spec :gate #'au-taking nil)
            (make-service-spec
             :id :shop :constructor #'dp-make-service
             :capabilities
             (list (make-capability-spec
                    :id :shop :default-mount "/api/v1/shop"
                    :manifest (lambda () (adm-manifest :non-json "open"))
                    :fragment (lambda ()
                                (manifest-fragment-octets "shop" (adm-manifest :non-json "open")))
                    :administration
                    (make-administration-group
                     :manifest #'manifest
                     :fragment (lambda ()
                                 (pc-fragment "shop" (manifest) '(("shop_taken" . 409)) '()
                                              '("artifact_id") "shop administration"))))))))
     (lambda (application state events)
       (is eq :running state)
       (let ((response (adm-get application "/admin/shop/take")))
         (is equal '(409 "shop_taken") (dp-summary response))
         (is equal "a-7" (bd-member (third response) "artifact_id")))
       (is equal '() (bz-events-of events "request_failed"))))))

(define-test each-capability-of-one-service-keeps-its-group
  (flet ((capability (id)
           (let ((name (string-downcase (symbol-name id))))
             (make-test-capability
              :id id :default-mount (concatenate 'string "/api/v1/" name)
              :manifest (lambda () (list :operations '()))
              :administration (lambda ()
                                (list :operations (list (adm-operation name "see"))))))))
    (let ((profile (make-profile
                    :id :adm
                    :services (list (make-service-spec
                                     :id :gate :required? t :authenticator #'au-taking
                                     :constructor #'dp-make-service
                                     :capabilities (list (capability :one) (capability :two)))))))
      (is equal '("/api/v1/admin/one/see" "/api/v1/admin/two/see")
          (adm-paths (compose-profile-document profile '(:gate) "0.0.0-dev")))
      (adm-call profile
                (lambda (application state events)
                  (declare (ignore events))
                  (is eq :running state)
                  (dolist (path '("/admin/one/see" "/admin/two/see"))
                    (is = 200 (first (adm-get application path)) "~A" path)))))))

(define-test the-url-builder-of-an-administrative-operation-is-of-its-group
  (let* ((built '())
         (operation (adm-operation "gate" "see"))
         (factory (getf operation :handler-factory)))
    (setf (getf operation :handler-factory)
          (lambda (service context)
            (push (funcall (getf context :url-builder) "/users/7") built)
            (funcall factory service context)))
    (adm-call (adm-profile (list operation) nil)
              (lambda (application state events)
                (declare (ignore application events))
                (is eq :running state)
                (is equal '("/api/v1/admin/gate/users/7") built)))))

(define-test paths-and-methods-below-the-administration-mount-answer-as-elsewhere
  (adm-call
   (adm-profile (list (adm-operation "gate" "see")) (list (adm-operation "shop" "count")))
   (lambda (application state events)
     (declare (ignore events))
     (is eq :running state)
     ;; no group has an operation of another
     (dolist (path '("/admin" "/admin/gate" "/admin/see" "/admin/shop/see" "/admin/gate/count"
                     "/admin/other/see" "/gate/see"))
       (is equal '(404 "not_found") (dp-summary (adm-get application path)) "~A" path))
     (let ((response (adm-get application "/admin/gate/see" :post)))
       (is equal '(405 "method_not_allowed") (dp-summary response))
       (is equal "GET, HEAD" (dp-header response :allow)))
     (dolist (row '((:session nil 403) (:api-token nil 403) (:session t 200) (:api-token t 200)))
       (destructuring-bind (kind admin? status) row
         (setf *au-answer* (au-passing kind :admin? admin?))
         (dolist (path '("/admin/gate/see" "/admin/shop/count"))
           (is = status (first (adm-get application path)) "~S ~A" row path)))))))

(define-test an-operation-in-the-wrong-manifest-or-without-the-permission-ends-the-start
  (dolist (row (list (list "normal-under-administration" :kind :normal)
                     (list "administration-without-admin" :policy '(:authentication))
                     (list "administration-without-admin" :authentication :none
                                                          :policy :public)))
    (multiple-value-bind (failures report)
        (adm-refusal (adm-profile (list (adm-operation "gate" "see"))
                                  (list (apply #'adm-operation "shop" "see" (rest row)))))
      (is equal '(("shop" . "routes_invalid")) failures "~S" row)
      (true (search (first row) report) "~A" report)))
  ;; an administrative operation in the ordinary manifest
  (let ((profile (make-profile
                  :id :adm
                  :services
                  (list (make-service-spec
                         :id :shop :constructor #'dp-make-service
                         :capabilities
                         (list (make-test-capability
                                :id :shop :default-mount "/api/v1/shop"
                                :manifest (lambda ()
                                            (list :operations
                                                  (list (adm-operation "shop" "see")))))))))))
    (multiple-value-bind (failures report) (adm-refusal profile)
      (is equal '(("shop" . "routes_invalid")) failures)
      (true (search "administration-outside-admin" report) "~A" report))))

(define-test no-ordinary-capability-is-mounted-in-the-administration-namespace
  (let ((profile (adm-profile (list (adm-operation "gate" "see"))
                              (list (adm-operation "shop" "open2")))))
    (dolist (mount '("/api/v1/admin" "/api/v1/admin/shop" "/api/v1/admin/gate/see"))
      (is equal '(("application" . "mounts_invalid"))
          (adm-refusal profile (list (cons "application.capability.shop.mount" mount)))
          "~A" mount))))

(define-test the-two-fragments-of-a-service-share-one-namespace
  (flet ((refusal (group-fragment)
           (adm-refusal
            (make-profile
             :id :adm
             :services
             (list (make-service-spec
                    :id :shop :constructor #'dp-make-service
                    :capabilities
                    (list (make-capability-spec
                           :id :shop :default-mount "/api/v1/shop"
                           :manifest (lambda () (adm-manifest :normal "see"))
                           :fragment (lambda ()
                                       (adm-fragment "shop" (adm-manifest :normal "see")))
                           :administration
                           (make-administration-group
                            :manifest (lambda () (adm-manifest :administration "count"))
                            :fragment group-fragment)))))))))
    (dolist (row (list (list "duplicate-component"
                             (lambda ()
                               (adm-fragment "shop administration"
                                             (adm-manifest :administration "count"))))
                       (list "duplicate-tag"
                             (lambda ()
                               (manifest-fragment-octets
                                "shop" (adm-manifest :administration "count"))))
                       ;; a fragment of another capability
                       (list "the administrative fragment: the fragment declares the capability gate"
                             (lambda ()
                               (sb-ext:string-to-octets
                                "{\"x-konbini-fragment\":1,\"capability\":\"gate\",\"tags\":[],\"paths\":{}}")))))
      (multiple-value-bind (failures report) (refusal (second row))
        (is equal '(("shop" . "openapi_invalid")) failures "~A" (first row))
        (true (search (first row) report) "~A" report)))))

(defun adm-manifest (kind id)
  "A manifest of one operation shop.ID of KIND."
  (list :operations (list (adm-operation "shop" id :kind kind))))

(defun adm-fragment (tag manifest)
  "The fragment of MANIFEST, under TAG, with the component shop.Shared."
  (sb-ext:string-to-octets
   (konbini.lib.openapi:canonical-json
    (pc-with-member
     (konbini.lib.json:parse-json (manifest-fragment-octets "shop" manifest tag))
     "components" (%json "schemas" (%json "shop.Shared" (%json "type" "object")))))
   :external-format :utf-8))
