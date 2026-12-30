(in-package #:konbini.app.tests)

;;;; Helpers of this file are prefixed PC-.
;;;;
;;;; The problem codes a service owns (ADR 0003, "Error catalog ownership";
;;;; Phase 3, WP8), from its fragment to the answer: the profile here has two
;;;; capabilities, st and second, each with a fragment that declares codes, of two
;;;; services or of one.

(defun pc-problem (code status &optional members)
  "The Problem CODE, which shows the extension members MEMBERS, names."
  (apply #'%json "type" (concatenate 'string "urn:kcs:konbini:problem:" (substitute #\- #\_ code))
         "code" code "status" status "title" "Taken" "detail" "It is taken."
         (mapcan (lambda (name) (list name "shown")) members)))

(defun pc-schema ()
  "A base Problem that may have the member artifact_id, a string."
  (%json "allOf"
         (%json-list
          (list (%json "$ref" "#/components/schemas/Problem")
                (%json "properties" (%json "artifact_id" (%json "type" "string")))))))

(defun pc-with-member (object name value)
  "The JSON object OBJECT with the member NAME of VALUE in place of its own, or last."
  (konbini.lib.json:json-object-from-alist
   (append (remove name (konbini.lib.json:json-object-members object)
                   :key #'car :test #'string=)
           (list (cons name value)))))

(defun pc-showing (document rows)
  "DOCUMENT, a fragment, with a response for each status of ROWS, (KEY CODE STATUS),
in the first operation of its first path, that shows the examples KEY."
  (let* ((paths (konbini.lib.json:json-object-members (oa-at document "paths")))
         (method (first (konbini.lib.json:json-object-members (cdr (first paths)))))
         (responses
           (reduce (lambda (responses status)
                     (pc-with-member
                      responses (format nil "~D" status)
                      (%json "description" "No."
                             "content"
                             (%json "application/problem+json"
                                    (%json "schema" (pc-schema)
                                           "examples"
                                           (konbini.lib.json:json-object-from-alist
                                            (mapcar (lambda (row)
                                                      (cons (second row)
                                                            (%json "$ref" (format nil "#/components/examples/~A" (first row)))))
                                                    (remove status rows :key #'third
                                                                        :test-not #'=))))))))
                   (remove-duplicates (mapcar #'third rows))
                   :initial-value (oa-at (cdr method) "responses"))))
    (pc-with-member
     document "paths"
     (pc-with-member
      (oa-at document "paths") (car (first paths))
      (pc-with-member (cdr (first paths)) (car method)
                      (pc-with-member (cdr method) "responses" responses))))))

(defun pc-fragment (capability manifest codes &optional shown members (tag capability))
  "The octets of the fragment of MANIFEST that declares and shows CODES, (CODE .
STATUS), each with the extension MEMBERS, and shows too the examples SHOWN,
\(KEY CODE STATUS), it does not declare. Its one tag is TAG."
  (let* ((index 0)
         (rows (mapcar (lambda (row)
                         (list (format nil "~A.P~D" capability (incf index)) (car row) (cdr row)))
                       codes)))
    (sb-ext:string-to-octets
     (konbini.lib.openapi:canonical-json
      (pc-showing
       (pc-with-member
        (konbini.lib.json:parse-json (manifest-fragment-octets capability manifest tag))
        "components"
        (%json "examples"
               (konbini.lib.json:json-object-from-alist
                (mapcar (lambda (row)
                          (cons (first row)
                                (%json "value" (pc-problem (second row) (third row) members))))
                        rows))))
       (append rows shown)))
     :external-format :utf-8)))

(defun pc-capability (id codes operations &optional shown members)
  (let ((manifest (lambda () (list :operations (funcall operations)))))
    (make-capability-spec
     :id id :default-mount (format nil "/api/v1/~(~A~)" id)
     :manifest manifest
     :fragment (lambda () (pc-fragment (string-downcase (symbol-name id)) (funcall manifest)
                                       codes shown members)))))

(defun pc-operations ()
  (list (cp-operation "own" "/own" (cp-refusal "st_taken"))
        (cp-operation "stage" "/stage" (list 200 '() nil) :validate (bd-refuse "st_taken"))
        (cp-operation "shared" "/shared" (cp-refusal "conflict"))
        (cp-operation "undeclared" "/undeclared" (cp-refusal "nobodys"))
        (cp-operation "undeclaredStage" "/undeclared-stage" (list 200 '() nil)
                      :validate (bd-refuse "nobodys"))
        (cp-operation "foreign" "/foreign" (cp-refusal "second_taken"))
        (cp-operation "foreignStage" "/foreign-stage" (list 200 '() nil)
                      :validate (bd-refuse "second_taken"))
        (cp-operation "withMember" "/with-member"
                      (cp-refusal "st_taken" :members '(("artifact_id" . "secret-value"))))
        (cp-operation "withOther" "/with-other"
                      (cp-refusal "st_taken" :members '(("artifact_id" . "a")
                                                        ("other" . "secret-value"))))
        (cp-operation "withShared" "/with-shared"
                      (cp-refusal "conflict" :members '(("artifact_id" . "secret-value"))))))

(defun pc-profile (&key (st '(("st_taken" . 409))) (second '(("second_taken" . 404)))
                     shown members one-service?)
  "The profile, whose capabilities st and second declare the codes ST and SECOND. St
shows SHOWN besides, and its codes declare the extension MEMBERS. The service st
provides st, and the service other second; or st both when ONE-SERVICE?."
  (flet ((service (id &rest capabilities)
           (make-service-spec
            :id id :required? t :default-enabled? t
            :constructor (lambda (&rest arguments &key &allow-other-keys)
                           (apply #'dp-make-service arguments))
            :capabilities capabilities)))
    (let ((st (pc-capability :st st #'pc-operations shown members))
          (second (pc-capability :second second
                                (lambda ()
                                  (list (bd-operation
                                         "ok" :get "/ok" :capability "second"
                                         :kind :non-json :authentication :required
                                         :handler (bd-text "ok")))))))
      (make-profile :id :pc
                    :services (if one-service?
                                  (list (service :st st second))
                                  (list (service :st st) (service :other second)))))))

(define-test problem-code-a-services-own-code-is-answered-as-its-problem
  (bd-with (port world application :profile (pc-profile))
    (dolist (path '("/api/v1/st/own" "/api/v1/st/stage"))
      (multiple-value-bind (headers body) (bd-problem port 409 "st_taken" (bd-target path))
        (declare (ignore headers))
        (is equal "urn:kcs:konbini:problem:st-taken" (bd-member body "type"))
        (is equal "Taken" (bd-member body "title"))
        (is equal "It is taken." (bd-member body "detail"))))
    (bd-problem port 409 "conflict" (bd-target "/api/v1/st/shared"))
    (is = 0 (length (bd-events world "request_failed")))))

(define-test problem-code-a-service-answers-its-code-under-its-other-capability
  (bd-with (port world application :profile (pc-profile :one-service? t))
    (dolist (path '("/api/v1/st/foreign" "/api/v1/st/foreign-stage"))
      (bd-problem port 404 "second_taken" (bd-target path)))
    (is = 0 (length (bd-events world "request_failed")))))

(define-test problem-code-anothers-code-is-the-generic-500
  (bd-with (port world application :profile (pc-profile))
    (dolist (path '("/api/v1/st/foreign" "/api/v1/st/foreign-stage"))
      (multiple-value-bind (headers body) (bd-problem port 500 "internal_error" (bd-target path))
        (declare (ignore headers))
        (false (search "second" body))))
    (is equal '(("foreign" "second_taken") ("foreign" "second_taken"))
        (pc-reported world))))

(defun pc-reported (world)
  "The fault and the code of each request_failed event of WORLD; the Problem's
detail is in none."
  (mapcar (lambda (fields)
            (false (search "It is taken." (format nil "~S" fields)))
            (list (bd-field fields "problem_fault") (bd-field fields "problem_code")))
          (bd-events world "request_failed")))

(define-test problem-code-an-undeclared-code-is-named-in-the-event
  (bd-with (port world application :profile (pc-profile))
    (dolist (path '("/api/v1/st/undeclared" "/api/v1/st/undeclared-stage"))
      (multiple-value-bind (headers body) (bd-problem port 500 "internal_error" (bd-target path))
        (declare (ignore headers))
        (false (search "nobodys" body))))
    (is equal '(("undeclared" "nobodys") ("undeclared" "nobodys")) (pc-reported world))))

(defun pc-faults (profile)
  (mapcar (lambda (fault)
            (list (publication-fault-enabled fault) (publication-fault-reason fault)
                  (publication-fault-pointer fault) (publication-fault-detail fault)))
          (profile-publication-faults profile "0.0.0-dev")))

(define-test problem-code-a-collision-is-a-publication-fault
  ;; what `make check-openapi` prints
  (flet ((collides? (profile fault)
           (true (member fault (pc-faults profile) :test #'equal)
                 "~S" (pc-faults profile))))
    (collides? (pc-profile :st '(("conflict" . 409)))
               '(("st" "other") :shared-problem-code "/components/examples/st.P1"
                 "capability st conflict"))
    (collides? (pc-profile :second '(("other" . 409) ("st_taken" . 404)))
               '(("st" "other") :duplicate-problem-code "/components/examples/st.P1"
                 "capability st st_taken, by the services other and st"))
    (collides? (pc-profile :one-service? t :second '(("st_taken" . 404)))
               '(("st") :duplicate-problem-code "/components/examples/st.P1"
                 "capability st st_taken, twice by the service st"))
    ;; another service's example, by reference
    (collides? (pc-profile :shown '(("second.P1" "second_taken" 404)))
               '(("st" "other") :foreign-reference
                 "/paths/~1foreign/get/responses/404/content/application~1problem+json/examples/second_taken"
                 "capability st #/components/examples/second.P1")))
  ;; and a service's own, in its other fragment
  (false (find :foreign-reference
               (pc-faults (pc-profile :one-service? t :shown '(("second.P1" "second_taken" 404))))
               :key #'second))
  (false (intersection '(:shared-problem-code :duplicate-problem-code :bad-problem
                         :undeclared-problem-code :foreign-reference :unused-problem-code
                         :problem-status-mismatch)
                       (mapcar #'second (pc-faults (pc-profile))))))

(define-test problem-code-a-collision-ends-the-start
  (dolist (row (list (list (pc-profile :st '(("conflict" . 409))) "shared-problem-code")
                     (list (pc-profile :second '(("st_taken" . 409))) "duplicate-problem-code")
                     (list (pc-profile :shown '(("second.P1" "second_taken" 404)))
                           "foreign-reference")))
    (destructuring-bind (profile reason) row
      (let* ((world (make-fk-world))
             (application (make-application
                           profile
                           (st-assemble-profile-configuration
                            profile
                            :reader (lambda () (st-allowing-insecure '())))
                           :authenticator #'st-authenticate
                           :on-event (fk-recording-on-event world))))
        (setf (fk-world-application world) application)
        (unwind-protect
             (progn
               (is eq :stopped (start-application! application))
               (is equal '(("st" . "openapi_invalid"))
                   (final-report-failures (application-final-report application)))
               (true (search reason (format nil "~S" (fk-reported world)))
                     "the event names ~A" reason)
               (is eq (string= reason "duplicate-problem-code")
                   (and (search "st_taken, by the services other and st"
                                (format nil "~S" (fk-reported world)))
                        t)))
          (stop-application! application))))))

;;; Extension members

(defun pc-refused-members (port world expected)
  "Hold each (PATH FAULT CODE) of EXPECTED to the generic 500 that shows nothing of the
member, and to its event."
  (dolist (row expected)
    (multiple-value-bind (headers body)
        (bd-problem port 500 "internal_error" (bd-target (first row)))
      (declare (ignore headers))
      (false (search "artifact_id" body))
      (false (search "secret-value" body))))
  (is equal (mapcar #'rest expected) (pc-reported world))
  (false (search "secret-value" (format nil "~S" (bd-events world "request_failed")))))

(define-test problem-code-a-declared-extension-member-is-sent
  (bd-with (port world application :profile (pc-profile :members '("artifact_id")))
    (multiple-value-bind (headers body)
        (bd-problem port 409 "st_taken" (bd-target "/api/v1/st/with-member"))
      (declare (ignore headers))
      (is equal "secret-value" (bd-member body "artifact_id"))
      (is equal "Taken" (bd-member body "title")))
    (pc-refused-members port world
                        '(("/api/v1/st/with-other" "undeclared_member" "st_taken")
                          ("/api/v1/st/own" "missing_member" "st_taken")
                          ("/api/v1/st/stage" "missing_member" "st_taken")
                          ("/api/v1/st/with-shared" "undeclared_member" "conflict")))))

(define-test problem-code-an-undeclared-extension-member-is-the-generic-500
  (bd-with (port world application :profile (pc-profile))
    (pc-refused-members port world
                        '(("/api/v1/st/with-member" "undeclared_member" "st_taken")
                          ("/api/v1/st/with-shared" "undeclared_member" "conflict")))))

(define-test problem-code-a-member-without-a-schema-is-a-publication-fault
  (false (find :undescribed-problem-member (pc-faults (pc-profile :members '("artifact_id")))
               :key #'second))
  (true (member '(("st" "other") :undescribed-problem-member
                  "/paths/~1foreign/get/responses/409/content/application~1problem+json/examples/st_taken"
                  "capability st other")
                (pc-faults (pc-profile :members '("other"))) :test #'equal)))
